(in-package #:http-server-backend-http2/tests)

(deftest backend-class
  (ok (typep (make-http2-server-backend) 'http2-server-backend)))

(deftest make-server-makes-an-http2-server
  ;; #97: no certificate is cleartext (h2c), so START without one no longer
  ;; signals; a half TLS config does (h2c-half-tls-config-still-refused).
  (let* ((b (make-http2-server-backend))
         (s (http-server-protocol:backend-make-server
             b :host "127.0.0.1" :port 0
             :app (lambda (env) (declare (ignore env)) '(200 nil ("ok"))))))
    (ok (typep s 'http2-server))))

(deftest connect-method-p-accepts-keyword-and-string
  (ok (connect-method-p :connect))
  (ok (connect-method-p "CONNECT"))
  (ok (connect-method-p :CONNECT))
  (ng (connect-method-p :get))
  (ng (connect-method-p "POST")))

(deftest extended-connect-request-p-from-env
  (ok (extended-connect-request-p
       (list :request-method :connect :protocol "websocket")))
  (ok (extended-connect-request-p
       (list :request-method "CONNECT" :protocol "websocket")))
  (ng (extended-connect-request-p
       (list :request-method :connect :protocol "connect-udp")))
  (ng (extended-connect-request-p
       (list :request-method :get :protocol "websocket"))))

(deftest env-connect-protocol-is-the-pseudo-header
  ;; #126: a header field named protocol is the client's, not the pseudo-header.
  (let ((headers (make-hash-table :test 'equal)))
    (setf (gethash "protocol" headers) "websocket")
    (ok (null (env-connect-protocol (list :headers headers))))
    (ng (extended-connect-request-p (list :request-method :connect :headers headers)))
    (ok (equal "websocket"
               (env-connect-protocol (list :protocol "websocket"))))))

(deftest enable-connect-protocol-in-settings
  (let ((conn (make-instance 'http2-connect-connection
                             :app (lambda (env)
                                    (declare (ignore env))
                                    '(200 nil nil)))))
    (ok (eql 1 (cdr (assoc :enable-connect-protocol (http2/core:get-settings conn)))))))

(deftest stream-request-headers
  (let* ((conn (make-instance 'http2-connect-connection :app #'identity))
         (stream (make-instance 'http2-connect-stream :connection conn))
         (headers (http2-stream-request-headers stream)))
    (flet ((add (name value)
             (http2/core:add-header conn stream name value)))
      (add :protocol "websocket")
      (ok (equal "websocket" (http2-stream-protocol stream)))
      (add ":protocol" "websocket")
      (ok (equal "websocket" (http2-stream-protocol stream)))
      (ok (null (gethash "protocol" headers)) "no table entry for the pseudo-header")
      (ok (null (http2-stream-request-header-list stream)))
      (add "x-tag" "2")
      (add "x-id" "a")
      (add "x-tag" "1")
      (ok (equal "1" (gethash "x-tag" headers)))
      (let ((fields '(("x-tag" . "2") ("x-id" . "a") ("x-tag" . "1"))))
        (ok (equal fields (http2-stream-request-header-list stream)))
        (ok (equal fields (http2-stream-request-header-list stream)))))))

(deftest protocol-field-is-an-ordinary-header
  ;; #126: only :protocol is the RFC 8441 pseudo-header.
  (let* ((env nil)
         (conn (make-instance 'http2-connect-connection
                              :network-stream (make-broadcast-stream)
                              :app (lambda (e) (setf env e) (constantly nil))))
         (stream (make-instance 'http2-connect-stream :connection conn
                                                      :stream-id 1 :method "CONNECT")))
    (http2/core:add-header conn stream "protocol" "websocket")
    (ok (null (http2-stream-protocol stream)))
    (ok (equal '(("protocol" . "websocket")) (http2-stream-request-header-list stream)))
    (ok (equal "websocket" (gethash "protocol" (http2-stream-request-headers stream))))
    (http2/core:process-end-headers conn stream)
    (ok (null env) "a plain CONNECT with that field is no WebSocket")))

;;; Response-error contract over HTTP/2 (#19).  HTTP/2 has no "close the
;;; connection mid-body": the protocol equivalent is RST_STREAM.  Late
;;; failure → RST_STREAM INTERNAL_ERROR (no END_STREAM), logged once.
;;; Needs the openssl CLI for a throwaway certificate.

(defun %make-cert (dir)
  "Self-signed localhost pair in DIR, or NIL when openssl is missing."
  (let ((key (merge-pathnames "key.pem" dir))
        (cert (merge-pathnames "cert.pem" dir)))
    (ensure-directories-exist key)
    (handler-case
        (progn
          (uiop:run-program
           (list "openssl" "req" "-new" "-nodes" "-x509" "-days" "2"
                 "-subj" "/CN=localhost"
                 "-keyout" (uiop:native-namestring key)
                 "-out" (uiop:native-namestring cert))
           :output nil :error-output nil)
          (values cert key))
      (error () nil))))

(defun %fetch (port path &rest client-args &key (timeout 10) &allow-other-keys)
  "GET PATH over h2.  (values :ok body code headers) or (values :error condition);
:timeout when the client hangs."
  (let* ((result nil)
         (args (let ((a (copy-list client-args))) (remf a :timeout) a))
         (client #'http2/client:retrieve-url)
         (thread (stack-concurrency:make-thread
                  (lambda ()
                    (setf result
                          (handler-case
                              (multiple-value-bind (body code headers)
                                  (apply client (format nil "https://localhost:~D~A" port path)
                                         args)
                                (list :ok body code headers))
                            (error (e) (list :error e)))))
                  :name "h2 fetch"))
         (deadline (+ (get-internal-real-time)
                      (* timeout internal-time-units-per-second))))
    (loop while (and (stack-concurrency:thread-alive-p thread)
                     (< (get-internal-real-time) deadline))
          do (sleep 0.02))
    (if result (values-list result) :timeout)))

(defvar *h2-log* nil)

(defmacro %with-h2 ((port &rest backend-args) &body body)
  `(let ((dir (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "h2-test-~36R/" (random (expt 36 6)))
                                (uiop:temporary-directory)))))
     (multiple-value-bind (cert key) (%make-cert dir)
       (if (not cert)
           (skip "openssl not available")
           (let* ((,port (http-server-protocol/tests/raw:free-port))
                  (*h2-log* (make-string-output-stream))
                  (server (http-server-protocol:serve
                           #'http-server-protocol/tests/raw:contract-app
                           :host "127.0.0.1" :port ,port
                           :ssl-cert cert :ssl-key key
                           :log *h2-log*
                           :backend (make-http2-server-backend ,@backend-args))))
             (declare (ignorable server))
             (unwind-protect (progn (sleep 0.2) ,@body)
               (http-server-protocol:stop server)
               (uiop:delete-directory-tree dir :validate t
                                               :if-does-not-exist :ignore)))))))

(defun %stream-reset-code (condition)
  (and (typep condition 'http2/core:http-stream-error-received)
       (http2/core:get-code condition)))

(deftest h2-ok-completes
  (%with-h2 (port)
    (multiple-value-bind (status body code) (%fetch port "/ok")
      (ok (eq :ok status))
      (ok (eql 200 code))
      (ok (equal "partial done" body)))))

(deftest h2-late-failure-resets-stream
  (dolist (path '("/late" "/bad-chunk" "/bad-vector"))
    (testing path
      (%with-h2 (port)
        (multiple-value-bind (status condition) (%fetch port path)
          (ok (eq :error status) "client sees a failed stream, not a clean 200")
          (ok (eql 2 (%stream-reset-code condition))
              "RST_STREAM with INTERNAL_ERROR"))
        (multiple-value-bind (status body code) (%fetch port "/ok")
          (ok (and (eq :ok status) (eql 200 code) (equal "partial done" body))
              "server keeps serving"))
        (sleep 0.1)
        (ok (= 1 (http-server-protocol/tests/raw:count-of
                  "after the response head" (get-output-stream-string *h2-log*)))
            "error logged once")))))

(deftest h2-early-failure-is-500
  (dolist (path '("/early" "/bad-list"))
    (testing path
      (%with-h2 (port)
        (multiple-value-bind (status body code) (%fetch port path)
          (declare (ignore body))
          (ok (eq :ok status))
          (ok (eql 500 code)))))))

;;; #111: no Server header naming the software; the app's own goes out.

(deftest h2-no-server-header
  (%with-h2 (port)
    (flet ((server-headers (headers)
             (remove-if-not (lambda (h) (string-equal "server" (string (car h))))
                            headers)))
      (dolist (path '("/ok" "/ignore-body" "/early"))
        (multiple-value-bind (status body code headers) (%fetch port path)
          (declare (ignore body code))
          (ok (eq :ok status) path)
          (ok (null (server-headers headers))
              (format nil "~A: no Server header ~S" path headers))))
      (multiple-value-bind (status body code headers) (%fetch port "/server")
        (declare (ignore body code))
        (ok (eq :ok status))
        (ok (equal '("app/1") (mapcar #'cdr (server-headers headers)))
            (format nil "the app's Server header: ~S" headers))))))

;;; #107: a list body of octet vectors and strings; a string Content-Length.

(deftest h2-body-shapes
  (%with-h2 (port)
    (flet ((octets-of (body)
             (if (stringp body) (map 'list #'char-code body) (coerce body 'list))))
      (multiple-value-bind (status body code) (%fetch port "/octet-list")
        (ok (eq :ok status))
        (ok (eql 200 code) "octet list: 200")
        (ok (equal '(1 2 3 97 98) (octets-of body)) "octet list: the octets, then the string"))
      (multiple-value-bind (status body code headers) (%fetch port "/string-length")
        (ok (eq :ok status))
        (ok (eql 200 code) "string Content-Length: 200")
        (ok (equal "3" (cdr (assoc "content-length" headers :test #'string-equal))))
        (ok (equal '(1 2 3) (octets-of body)) "string Content-Length: the octets")))))

(deftest h2-head-has-no-body
  ;; #123: HEADERS with END_STREAM, no DATA; Content-Length as GET has it.
  (%with-h2 (port)
    (loop for (path length) in '(("/server" "5") ("/octet-list" "5") ("/string-length" "3")
                                 ("/head-length" "10") ("/stream-length" "3") ("/ok" nil))
          do (multiple-value-bind (status body code headers)
                 (%fetch port path :method "HEAD")
               (ok (eq :ok status) (format nil "HEAD ~A completes" path))
               (ok (eql 200 code))
               (ok (zerop (length body)) (format nil "HEAD ~A: no body ~S" path body))
               (ok (equal length (cdr (assoc "content-length" headers
                                             :test #'string-equal)))
                   (format nil "HEAD ~A: Content-Length ~A" path length))))
    (let ((length (with-open-file (in (http-server-protocol/tests/raw:contract-file)
                                      :element-type '(unsigned-byte 8))
                    (file-length in))))
      (multiple-value-bind (status body code headers) (%fetch port "/file" :method "HEAD")
        (ok (eq :ok status))
        (ok (eql 200 code))
        (ok (zerop (length body)))
        (ok (equal (princ-to-string length)
                   (cdr (assoc "content-length" headers :test #'string-equal))))))))

(deftest h2-file-body
  ;; #127: a missing file is a 500 before the head, not a reset 200.
  (%with-h2 (port)
    (multiple-value-bind (status body code) (%fetch port "/file")
      (ok (eq :ok status))
      (ok (eql 200 code))
      (ok (search "MIT License" body) "the file's text"))
    (dolist (method '("GET" "HEAD"))
      (multiple-value-bind (status body code headers)
          (%fetch port "/missing-file" :method method)
        (ok (eq :ok status) (format nil "~A completes" method))
        (ok (eql 500 code) (format nil "~A: 500" method))
        (ok (equal "text/plain" (cdr (assoc "content-type" headers
                                            :test #'string-equal))))
        (when (string= method "GET")
          (ok (equal "Internal Server Error" body)))))))

(deftest h2-odd-replies-and-requests
  ;; #116, the rows that exist without HTTP/1.1 framing.
  (%with-h2 (port)
    (dolist (path '("/status/304" "/status/308" "/status-empty/404"))
      (multiple-value-bind (status body code headers) (%fetch port path)
        (declare (ignore body))
        (ok (eq :ok status) (format nil "~A completes" path))
        (ok (eql code (parse-integer path :start (1+ (position #\/ path :from-end t)))))
        (ok (null (assoc "content-type" headers :test #'string-equal)))))
    (dolist (path '("/status-list/304" "/status-file/304" "/status-file/204"))
      (multiple-value-bind (status body code headers) (%fetch port path)
        (declare (ignore code))
        (ok (eq :ok status) (format nil "~A completes" path))
        (ok (member body '(nil "") :test #'equal) (format nil "~A: no body" path))
        (ok (null (assoc "content-length" headers :test #'string-equal)))))
    (multiple-value-bind (status body code) (%fetch port "/method" :method "get")
      (declare (ignore code))
      (ok (eq :ok status))
      (ok (not (search "method=:GET" body)) (format nil "get is not GET: ~S" body)))))

(deftest h2-path-info-is-decoded
  ;; #114: as the async backend (#98): %XX decoded, + stays.  The other forms
  ;; are in H2-PATH-FORMS.
  (%with-h2 (port)
    (multiple-value-bind (status body) (%fetch port "/path/a%20b/c+d")
      (ok (eq :ok status))
      (ok (equal "path=/path/a b/c+d query=NIL" body)))))

(deftest h2-empty-503-keeps-empty-body
  (%with-h2 (port)
    (multiple-value-bind (status body code headers) (%fetch port "/empty-503")
      (ok (eq :ok status))
      (ok (eql 503 code))
      (ok (equal "1" (cdr (assoc "retry-after" headers :test #'string-equal))))
      (ok (equal "0" (cdr (assoc "content-length" headers :test #'string-equal))))
      (ok (member body '(nil "") :test #'equal) "body stays empty"))))

(deftest h2-server-log-exported
  ;; #25
  (ok (eq :external (nth-value 1 (find-symbol "HTTP2-SERVER-LOG"
                                              :http-server-backend-http2)))))

(deftest h2-connection-lines-go-to-log
  ;; #25: http2's own lines ("starting", "Connected", "Disconnected") went to
  ;; stdout; the server name of the "starting" line went there even when
  ;; http2's log was redirected.
  (%with-h2 (port)
    (ok (eq *h2-log* (http2-server-log server)))
    (multiple-value-bind (status body code) (%fetch port "/ok")
      (declare (ignore body))
      (ok (and (eq :ok status) (eql 200 code))))
    (sleep 0.3)
    (let* ((text (get-output-stream-string *h2-log*))
           (start-line (find-if (lambda (line) (search ": starting" line))
                                (uiop:split-string text :separator '(#\Newline)))))
      (ok (search "detached server named HTTP/2 server" start-line)
          "starting line, server name included")
      (ok (search "Connected, using" text) "connection line"))))

(deftest h2-unread-body-and-connection-close
  ;; #35: streams frame their own bodies, so an unread body cannot leak.
  ;; Connection is an HTTP/1.1 header: never sent on h2 (RFC 9113 8.2.2).
  (%with-h2 (port)
    (multiple-value-bind (status body code)
        (%fetch port "/ignore-body" :method "POST" :content "{\"name\":\"pen\"}"
                                    :content-type "application/json")
      (ok (and (eq :ok status) (eql 200 code) (equal "ignored" body))
          "unread body: 200"))
    (multiple-value-bind (status body code) (%fetch port "/ok")
      (ok (and (eq :ok status) (eql 200 code) (equal "partial done" body))
          "server keeps serving"))
    (dolist (path '("/close" "/close-stream"))
      (testing path
        (multiple-value-bind (status body code headers) (%fetch port path)
          (ok (and (eq :ok status) (eql 200 code) (equal "bye" body)))
          (ok (not (assoc "connection" headers :test #'string-equal))
              "no Connection header on h2"))))))

(defun %octets-of (string)
  (map '(vector (unsigned-byte 8)) #'char-code string))

(deftest h2-request-body-is-readable
  ;; #41: :raw-body is a binary input stream; :content-length,
  ;; :content-type and the peer address are in the env.
  (%with-h2 (port)
    (let ((json "{\"name\":\"pen\"}"))
      (multiple-value-bind (status body code)
          (%fetch port "/echo" :method "POST" :content json
                               :content-type "application/json")
        (ok (and (eq :ok status) (eql 200 code)) "small POST: 200")
        (ok (equal (http-server-protocol/tests/raw:echo-summary
                    json "application/json" (length json))
                   body)
            "app read the body; :content-type, :content-length")))
    ;; Several DATA frames, past the 64 KiB flow-control windows.
    (let* ((size (* 1024 1024))
           (octets (%octets-of (http-server-protocol/tests/raw::%body-text size))))
      (multiple-value-bind (status body code)
          (%fetch port "/echo" :method "POST" :content octets
                               :content-type "application/octet-stream"
                               :timeout 30)
        (ok (and (eq :ok status) (eql 200 code)) "1 MiB POST: 200")
        (ok (equal (http-server-protocol/tests/raw:echo-summary
                    octets "application/octet-stream" size)
                   body)
            "app read all of it"))
      (multiple-value-bind (status body code)
          (%fetch port "/ignore-body" :method "POST" :content octets
                                      :content-type "application/octet-stream"
                                      :timeout 30)
        (ok (and (eq :ok status) (eql 200 code) (equal "ignored" body))
            "1 MiB unread body: 200")))
    (multiple-value-bind (status body code)
        (%fetch port "/echo" :method "POST" :content ""
                             :content-type "text/plain")
      (ok (and (eq :ok status) (eql 200 code)) "empty POST: 200")
      (ok (search "n=0 sum=0" body) "empty body"))
    (multiple-value-bind (status body code) (%fetch port "/echo")
      (ok (and (eq :ok status) (eql 200 code)) "GET: 200")
      (ok (search "n=0 sum=0" body) "no body on a GET"))
    (multiple-value-bind (status body code) (%fetch port "/peer")
      (ok (and (eq :ok status) (eql 200 code)))
      (ok (search "addr=127.0.0.1 port=" body) ":remote-addr")
      (ok (not (search "port=NIL" body)) ":remote-port"))))

;;; #58: the body is counted as DATA frames arrive; past the limit the
;;; stream gets 413 and RST_STREAM, and the app never runs.

(deftest h2-request-body-limit
  (%with-h2 (port :max-request-body-bytes 1000)
    (flet ((post (n)
             (%fetch port "/echo" :method "POST"
                                  :content (make-array n :element-type '(unsigned-byte 8)
                                                         :initial-element 97)
                                  :content-type "application/octet-stream"
                                  :timeout 20)))
      (multiple-value-bind (status body code) (post 1000)
        (ok (and (eq :ok status) (eql 200 code)) "at the limit: 200")
        (ok (search "n=1000 " body) "app read it"))
      (multiple-value-bind (status body code) (post 1001)
        (ok (not (and (eq :ok status) (eql 200 code))) "limit + 1: refused")
        (ok (or (eql 413 code) (eq :error status)) "413 or reset")
        (ok (not (and (stringp body) (search "n=" body))) "app not called"))
      (multiple-value-bind (status body code) (post (* 4 1024 1024))
        (ok (or (eql 413 code) (eq :error status)) "4 MiB: 413 or reset")
        (ok (not (and (stringp body) (search "n=" body))) "app not called"))
      (multiple-value-bind (status body code) (%fetch port "/ok")
        (ok (and (eq :ok status) (eql 200 code) (equal "partial done" body))
            "server still answers")))))

(deftest h2-request-span-and-log-lines
  (%with-h2 (port :max-request-body-bytes 2)
    (flet ((logged () (get-output-stream-string *h2-log*)))
      (http-server-protocol/tests/raw:check-request-log
       (lambda (path) (%fetch port path)) #'logged "HTTP-SERVER-BACKEND-HTTP2")
      (loop for (method content status) in '(("POST" "abc" "status=413")
                                             ("BREW" nil "status=501"))
            do (logged)
               (%fetch port "/echo" :method method :content content)
               (let ((text (http-server-protocol/tests/raw:wait-for-text #'logged status)))
                 (ok (= 1 (http-server-protocol/tests/raw:count-of "request refused" text))
                     text)
                 (ok (search status text) text))))))

(deftest h2-trace-context-needs-trust
  (%with-h2 (port)
    (http-server-protocol/tests/raw:check-trace-context
     server
     (lambda (path headers)
       (nth-value 1 (%fetch port path :additional-headers headers))))))

(deftest h2-refused-streams-leave-the-table
  ;; #62: a client that never ends its refused streams keeps nothing here.
  (let* ((server (make-instance 'http2-server :max-request-body-bytes 2
                                              :log (make-broadcast-stream)))
         (connection (make-instance 'http2-connect-connection
                                    :server server
                                    :network-stream (make-broadcast-stream)
                                    :app (lambda (env) (declare (ignore env))
                                           (error "not called")))))
    (loop for id from 1 by 2 repeat 5
          for stream = (make-instance 'http2-connect-stream
                                      :connection connection :stream-id id
                                      :method "POST" :state 'open)
          do (push stream (http2/core:get-streams connection))
             (http2/core:apply-data-frame stream (%octets-of "abcd") 0 4))
    (ok (null (http2/core:get-streams connection))))
  (%with-h2 (port :max-request-body-bytes 1000)
    ;; the refused frame may also be the last one
    (loop repeat 3
          for (status nil code)
            = (multiple-value-list
               (%fetch port "/echo" :method "POST" :content (%octets-of (make-string 1500 :initial-element #\a))))
          do (ok (or (eql 413 code) (eq :error status))))
    (ok (eql 200 (nth-value 2 (%fetch port "/ok"))) "the server still answers")))

(deftest h2-query-reaches-the-app
  ;; #118: http2's client dropped it.
  (%with-h2 (port)
    (ok (equal "path=/path/x query=q=1&r=%20"
               (nth-value 1 (%fetch port "/path/x?q=1&r=%20"))))))

(deftest h2-tunnel-data-has-no-request-body-limit
  (let* ((tunnel nil)
         (server (make-instance 'http2-server :max-request-body-bytes 2))
         (connection (make-instance 'http2-connect-connection
                                    :server server
                                    :network-stream (make-broadcast-stream)
                                    :app (lambda (env)
                                           (setf tunnel (getf env :raw-body))
                                           (constantly nil))))
         (stream (make-instance 'http2-connect-stream :connection connection
                                                      :stream-id 1 :method "CONNECT"))
         (data (%octets-of "abcd")))
    (http2/core:add-header connection stream :protocol "websocket")
    (http2/core:add-header connection stream :authority "localhost")
    (http2/core:process-end-headers connection stream)
    (ok (eq stream tunnel) "dispatched at the end of headers")
    (http2/core:apply-data-frame stream data 0 2)
    (http2/core:apply-data-frame stream data 2 4)
    (ok (equalp data (http2/core:get-body stream))
        "both DATA frames reach the tunnel")))

;;; #59: the :method pseudo-header is not interned; unknown methods get 501.

(deftest h2-unknown-method-not-interned
  (%with-h2 (port)
    (let ((name (format nil "ZZZ-~36R" (random (expt 36 10)))))
      (multiple-value-bind (status body code) (%fetch port "/ok" :method name)
        (declare (ignore body))
        (ok (and (eq :ok status) (eql 501 code)) "unknown method: 501"))
      (ok (null (find-symbol name :keyword)) "no keyword made"))
    (multiple-value-bind (status body code) (%fetch port "/echo" :method "PUT"
                                                                 :content "abc")
      (ok (and (eq :ok status) (eql 200 code) (search "n=3 " body)) "PUT: 200"))))

;;; #42: optional client certificate at the listener, required per route.
;;; curl presents the client certificate (the http2 Lisp client cannot).

(defun %pki (name)
  (namestring (asdf:system-relative-pathname "http-server-backend-http2"
                                             (format nil "tests/certs/~a" name))))

(defvar *%curl-tls-args* :unknown
  "Extra curl TLS arguments for this host's curl (#91).")

(defun %curl-tls-args ()
  "--tls-max 1.2 for a LibreSSL curl (macOS /usr/bin/curl): LibreSSL 3.3
rejects the TLS 1.3 CertificateRequest that OpenSSL 3.6 sends (decode error
on its default signature algorithms).  NIL for any other curl."
  (when (eq *%curl-tls-args* :unknown)
    (setf *%curl-tls-args*
          (let ((version (uiop:run-program '("curl" "--version")
                                           :output :string :ignore-error-status t)))
            (and (search "LibreSSL" version) '("--tls-max" "1.2")))))
  *%curl-tls-args*)

(defun %curl (port path &rest args)
  "curl --http2 PATH → (values body status), or NIL when curl is missing."
  (handler-case
      (let ((out (uiop:run-program
                  (append (list "curl" "-s" "--http2" "-m" "10"
                                "--cacert" (%pki "ca.crt")
                                "-w" (format nil "~%%{http_code}"))
                          (%curl-tls-args)
                          args
                          (list (format nil "https://localhost:~D~A" port path)))
                  :output :string :ignore-error-status t)))
        (let ((nl (position #\Newline out :from-end t)))
          (values (subseq out 0 nl)
                  (ignore-errors (parse-integer out :start (1+ nl))))))
    (error () nil)))

(defun %mtls-app ()
  (let ((r (http-server-protocol:make-router)))
    (http-server-protocol:add-route r "/" (lambda (env) (declare (ignore env))
                                            '(200 (:content-type "text/plain") ("hello"))))
    (http-server-protocol:add-route r "/mtls" (lambda (env) (declare (ignore env))
                                                '(200 (:content-type "text/plain") ("hello")))
                                    :client-cert :required)
    (http-server-protocol:add-route
     r "/who"
     (lambda (env)
       (list 200 '(:content-type "text/plain")
             (list (format nil "cert=~:[none~;der~] verified=~:[no~;yes~]"
                           (http-server-protocol:env-client-cert env)
                           (getf env :ssl-client-verified))))))
    (http-server-protocol:router-app r)))

(deftest h2-mutual-tls-per-route
  (if (not (nth-value 1 (%curl 1 "/")))
      (skip "curl not available")
      (let* ((port (http-server-protocol/tests/raw:free-port))
             (server (http-server-protocol:serve
                      (%mtls-app) :host "127.0.0.1" :port port
                      :ssl-cert (%pki "server.crt") :ssl-key (%pki "server.key")
                      :log (make-broadcast-stream)
                      :backend (make-http2-server-backend
                                :ssl-client-ca (%pki "ca.crt")
                                :ssl-client-verify :optional)))
             (cert (list "--cert" (%pki "client.crt") "--key" (%pki "client.key"))))
        (unwind-protect
             (progn
               (sleep 0.2)
               (testing "no client certificate"
                 (ok (equal '("hello" 200) (multiple-value-list (%curl port "/")))
                     "open route: 200")
                 (ok (equal "cert=none verified=no" (%curl port "/who")))
                 (multiple-value-bind (body status) (%curl port "/mtls")
                   (ok (eql 403 status) "route that needs one: 403")
                   (ok (search "client certificate" body))))
               (testing "a client certificate from the CA"
                 (ok (equal "cert=der verified=yes" (apply #'%curl port "/who" cert))
                     "peer certificate in the env, verified")
                 (ok (eql 200 (nth-value 1 (apply #'%curl port "/mtls" cert)))
                     "route that needs one: 200")))
          (http-server-protocol:stop server)))))

;;; #75: port 0 lets the OS choose; SERVER-PORT is the bound port.

(deftest h2-port-0-reports-the-bound-port
  (flet ((serve (host)
               (http-server-protocol:serve
                #'http-server-protocol/tests/raw:contract-app
                :host host :port 0
                :ssl-cert (%pki "server.crt") :ssl-key (%pki "server.key")
                :log (make-broadcast-stream)
                :backend (make-http2-server-backend))))
        (let ((server (serve "127.0.0.1")))
          (unwind-protect
               (let ((port (http-server-protocol:server-port server)))
                 (when (ok (plusp port) "SERVER-PORT is the bound port")
                   (multiple-value-bind (status body code) (%fetch port "/ok")
                     (ok (and (eq :ok status) (eql 200 code))
                         (format nil "GET /ok on it: ~A ~A" status (or code body))))))
            (http-server-protocol:stop server)))
        (http-server-protocol/tests/raw:check-bound-address #'serve)))

(deftest h2-bind-failure-signals
  ;; #161: the protocol's condition, cleartext and TLS.
  (let ((first (http-server-protocol:serve #'http-server-protocol/tests/raw:contract-app
                                           :host "127.0.0.1" :port 0
                                           :log (make-broadcast-stream)
                                           :backend (make-http2-server-backend))))
    (unwind-protect
         (dolist (tls (list nil (list :ssl-cert (%pki "server.crt")
                                      :ssl-key (%pki "server.key"))))
           (let ((server (apply #'http-server-protocol:backend-make-server
                                (make-http2-server-backend)
                                :host "127.0.0.1"
                                :port (http-server-protocol:server-port first)
                                :app #'http-server-protocol/tests/raw:contract-app
                                :log (make-broadcast-stream) tls)))
             (ok (signals (http-server-protocol:start server)
                          'http-server-protocol:http-server-bind-error))
             (ng (http-server-protocol:running-p server))))
      (http-server-protocol:stop first))))

(deftest h2-foreground-start-blocks-until-stop
  (http-server-protocol/tests/raw:check-foreground-start
   (http-server-protocol:backend-make-server
    (make-http2-server-backend)
    :host "127.0.0.1" :port 0 :app #'http-server-protocol/tests/raw:contract-app
    :ssl-cert (%pki "server.crt") :ssl-key (%pki "server.key")
    :log (make-broadcast-stream))
   (lambda (port)
     (multiple-value-bind (status body code) (%fetch port "/ok")
       (declare (ignore body))
       (and (eq :ok status) (eql 200 code))))))

;;; #93: STOP right after START must not leave OpenSSL in a bad state (a
;;; listener interrupted inside SSL_CTX_new); the next server still answers.

(deftest h2-stop-right-after-start
  (flet ((serve ()
           (http-server-protocol:serve
            #'http-server-protocol/tests/raw:contract-app
            :host "127.0.0.1" :port 0
            :ssl-cert (%pki "server.crt") :ssl-key (%pki "server.key")
            :log (make-broadcast-stream)
            :backend (make-http2-server-backend))))
    (loop repeat 30 do (http-server-protocol:stop (serve)))
    (let ((server (serve)))
      (unwind-protect
           (multiple-value-bind (status body code)
               (%fetch (http-server-protocol:server-port server) "/ok" :timeout 10)
             (ok (and (eq :ok status) (eql 200 code))
                 (format nil "GET /ok after 30 start/stop: ~A ~A" status (or code body))))
        (http-server-protocol:stop server)))))
