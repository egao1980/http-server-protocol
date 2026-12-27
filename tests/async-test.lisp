;;;; Sealed contract for http-server-backend-async (#49). See the README
;;;; section "Async backend (#49, contract)".

(defpackage #:http-server-backend-async/tests
  (:use #:cl #:rove #:http-server-protocol/tests/raw)
  (:local-nicknames (#:srv #:http-server-protocol)
                    (#:async #:http-server-backend-async)))

(in-package #:http-server-backend-async/tests)

(defvar *log* nil "The server's :log stream during a test.")

(defmacro %with-async ((port &rest serve-args) &body body)
  ;; SERVE-ARGS first: the leftmost of two equal keywords counts.  :APP: the app
  ;; in place of the contract's.
  (let* ((app (getf serve-args :app '#'contract-app))
         (serve-args (loop for (key value) on serve-args by #'cddr
                           unless (eq key :app) append (list key value))))
    `(let ((server nil))
       (setf *log* (make-string-output-stream))
       (unwind-protect
            (let ((,port (progn
                           (setf server (srv:serve ,app
                                                   ,@serve-args
                                                   :host "127.0.0.1" :port 0
                                                   :log *log*
                                                   :backend (async:make-async-backend)))
                           (srv:server-port server))))
              ,@body)
         (when server (srv:stop server))))))

(defun %logged () (get-output-stream-string *log*))

(defun %pki (name)
  (asdf:system-relative-pathname "http-server-protocol"
                                 (concatenate 'string "tests/certs/" name)))

(defun %tls-status-line (port path)
  "GET PATH over TLS (no verification); the first 12 characters of the reply."
  (let ((socket (usocket:socket-connect "127.0.0.1" port
                                        :element-type '(unsigned-byte 8) :timeout 5)))
    (unwind-protect
         (let ((tls (cl+ssl:make-ssl-client-stream (usocket:socket-stream socket)
                                                   :verify nil :hostname "localhost")))
           (write-sequence (map '(vector (unsigned-byte 8)) #'char-code
                                (get-request path :close t))
                           tls)
           (force-output tls)
           (let ((out (make-string 12)))
             (dotimes (i 12 out)
               (setf (char out i) (code-char (read-byte tls))))))
      (usocket:socket-close socket))))

(deftest async-backend-class
  (ok (typep (async:make-async-backend) 'async:async-backend)))

(deftest async-streaming-ok-ends-with-last-chunk
  (%with-async (port)
    (check-streaming-ok port)))

(deftest async-late-failure-aborts-connection
  (dolist (path '("/late" "/bad-chunk" "/bad-vector"))
    (testing path
      (%with-async (port)
        (check-late-abort port path)
        (sleep 0.1)
        (ok (= 1 (count-of "after the response head" (%logged)))
            "error logged once")))))

(deftest async-early-failure-is-500
  (dolist (path '("/early" "/bad-list"))
    (testing path
      (%with-async (port)
        (check-early-500 port path)))))

(deftest async-request-span-and-log-lines
  (%with-async (port)
    (check-request-log (lambda (path) (raw-exchange port (get-request path :close t)))
                       #'%logged "HTTP-SERVER-BACKEND-ASYNC")))

(deftest async-trace-context-needs-trust
  (%with-async (port)
    (check-trace-context server (lambda (path headers)
                                  (raw-exchange port (get-request path :close t :headers headers))))))

(deftest async-refusals-are-logged
  ;; #113: a refused request leaves one line with its status and the peer.
  (dolist (case '(("GARBAGE" "status=400")
                  ("BREW / HTTP/1.1" "status=501")))
    (destructuring-bind (line status) case
      (testing line
        (%with-async (port)
          (raw-exchange port (format nil "~A~C~CHost: x~C~C~C~C" line
                                     #\Return #\Newline #\Return #\Newline
                                     #\Return #\Newline))
          (let ((text ""))
            (loop repeat 100
                  do (setf text (concatenate 'string text (%logged)))
                  until (search status text)
                  do (sleep 0.02))
            (ok (= 1 (count-of "request refused" text)) text)
            (ok (search status text) text)
            (ok (search " HTTP-SERVER-BACKEND-ASYNC - " text)
                (format nil "the logger is the library (#122): ~A" text))
            (ok (search "peer-addr=127.0.0.1" text) text)))))))

(deftest async-refusals-have-no-query
  (%with-async (port)
    (check-refused-query port #'%logged)))

(deftest async-empty-503-keeps-empty-body
  (%with-async (port)
    (check-empty-503 port)))

(deftest async-unread-body-is-dropped
  (%with-async (port)
    (check-unread-body port)
    (check-unread-large-body port)))

(deftest async-request-body-is-readable
  (%with-async (port)
    (check-echo-body port)
    (check-utf8-body port)))

(deftest async-app-connection-close-closes
  (%with-async (port)
    (dolist (path '("/close" "/close-stream"))
      (testing path (check-connection-close port path)))))

(deftest async-client-connection-close-closes
  (%with-async (port) (check-client-close port)))

(deftest async-http-1.0-stream-is-not-chunked
  (%with-async (port) (check-http-1.0-stream port)))

(deftest async-server-name-and-port
  (%with-async (port) (check-server-name port)))

(deftest async-bad-framing-is-400-and-close
  (%with-async (port)
    (check-bad-framing port)))

(deftest async-bad-chunk-is-400-and-logged
  (%with-async (port)
    (check-bad-chunk port #'%logged)))

(deftest async-no-server-header
  (%with-async (port)
    (check-server-header port)))

(deftest async-body-shapes
  (%with-async (port)
    (check-body-shapes port)))

(deftest async-head-has-no-body
  (%with-async (port)
    (check-head-has-no-body port)))

(deftest async-file-body
  (%with-async (port)
    (check-file-body port)))

(deftest async-odd-replies-and-requests
  (%with-async (port)
    (check-short-body port)
    (check-bodyless-status port)
    (check-odd-requests port)))

(deftest async-body-timeout-is-408
  (%with-async (port :backend (async:make-async-backend :read-timeout 0.5))
    (check-body-timeout port #'%logged)))

(deftest async-foreground-start-blocks-until-stop
  (check-foreground-start
   (srv:backend-make-server (async:make-async-backend) :host "127.0.0.1" :port 0
                                                       :app #'contract-app
                                                       :log (make-broadcast-stream))
   #'answers-ok-p))

(defun %idle-connection (port)
  "A socket whose GET /ok was answered; the connection stays open."
  (let* ((socket (usocket:socket-connect "127.0.0.1" port
                                         :element-type '(unsigned-byte 8) :timeout 5))
         (stream (usocket:socket-stream socket)))
    (write-sequence (map '(vector (unsigned-byte 8)) #'char-code (get-request "/ok"))
                    stream)
    (finish-output stream)
    (read-byte stream)
    socket))

(deftest async-stop-during-loop-exit
  ;; #135: the loop owner closed the loop between STOP and WAKE.  It shows with
  ;; idle connections, whose last task wakes the loop just then: 144 of 1000
  ;; stops failed with four of them, none without.
  (let ((failures '()))
    (dotimes (i 120)
      (let* ((server (srv:serve #'contract-app :backend (async:make-async-backend)
                                               :host "127.0.0.1" :port 0
                                               :log (make-broadcast-stream)))
             (sockets (loop repeat 4
                            collect (%idle-connection (srv:server-port server)))))
        (handler-case (srv:stop server)
          (error (e)
            (push (princ-to-string e) failures)))
        (mapc #'usocket:socket-close sockets)))
    (ok (null failures) (format nil "stops that failed: ~S" failures))))

(deftest async-port-0-reports-the-bound-port
  (%with-async (port)
    (ok (plusp port) "SERVER-PORT is the bound port")
    (check-streaming-ok port)))

(deftest async-bound-address-is-reported
  (check-bound-address
   (lambda (host)
     (srv:serve #'contract-app :host host :port 0
                               :log (make-broadcast-stream)
                               :backend (async:make-async-backend)))))

(deftest async-env-has-the-peer-address
  ;; #106: :REMOTE-ADDR and :REMOTE-PORT are the client's.
  (%with-async (port)
    (let* ((socket (usocket:socket-connect "127.0.0.1" port
                                           :element-type '(unsigned-byte 8)
                                           :timeout 5))
           (stream (usocket:socket-stream socket)))
      (unwind-protect
           (progn
             (write-sequence (map '(vector (unsigned-byte 8)) #'char-code
                                  (get-request "/peer" :close t))
                             stream)
             (force-output stream)
             (let* ((reply (with-output-to-string (out)
                             (loop for byte = (read-byte stream nil)
                                   while byte
                                   do (write-char (code-char byte) out))))
                    (body (subseq reply (header-end reply))))
               (ok (string= (format nil "addr=127.0.0.1 port=~D"
                                    (usocket:get-local-port socket))
                            body)
                   body)))
        (usocket:socket-close socket)))))

(defun %path-app (env)
  "Answers :PATH-INFO and :QUERY-STRING."
  (list 200 '(:content-type "text/plain")
        (list (format nil "path=~A query=~A" (getf env :path-info)
                      (getf env :query-string)))))

(deftest async-path-info-is-decoded
  ;; #98: %XX in the path is decoded, + stays (RFC 3986 path, not a form);
  ;; the query string stays raw; a bad escape is kept as it came.
  (let ((server (srv:serve #'%path-app :host "127.0.0.1" :port 0
                                       :log (make-broadcast-stream)
                                       :backend (async:make-async-backend))))
    (unwind-protect
         (flet ((body (target)
                  (let ((reply (raw-exchange (srv:server-port server)
                                             (get-request target :close t))))
                    (subseq reply (header-end reply)))))
           (ok (equal "path=/a b/c+d query=x=%20" (body "/a%20b/c+d?x=%20")))
           (ok (equal "path=/a%zz query=NIL" (body "/a%zz")))
           (ok (equal "path=/p q query=NIL" (body "http://localhost/p%20q"))))
      (srv:stop server))))

(deftest async-target-and-host-forms
  ;; #108, RFC 9112 3.2: the name in an absolute-form target replaces the Host
  ;; field; a target or Host that does not parse is 400.
  (%with-async (port)
    (flet ((ask (line host)
             (raw-exchange port (format nil "~A HTTP/1.1~A~C~CHost: ~A~C~CConnection: close~C~C~C~C"
                                        line "" #\Return #\Newline host #\Return #\Newline
                                        #\Return #\Newline #\Return #\Newline))))
      (loop for (line host answer)
              in '(("GET http://b.test:81/host" "localhost" "name=b.test port=~D host=b.test:81")
                   ("GET /host" "[::1]:81" "name=[::1] port=~D host=[::1]:81")
                   ("GET /host" "" "name=127.0.0.1 port=~D host=")
                   ("GET http://b.test?q" "b.test" "partial ")
                   ("OPTIONS *" "b.test" "partial ")
                   ("GET /path/a://b/c?d?e" "b.test" "path=/path/a://b/c query=d?e"))
            do (let ((reply (ask line host)))
                 (ok (search (format nil answer port) reply) (format nil "~A: ~A" line reply))))
      (loop for (line host) in '(("GET host" "b.test")
                                 ("GET /host#x" "b.test")
                                 ("GET http://user@b.test/host" "b.test")
                                 ("GET /host" "a b")
                                 ("GET /host" "user@b.test")
                                 ("GET /host" "b.test:x"))
            do (ok (eql 0 (search "HTTP/1.1 400" (ask line host)))
                   (format nil "400: ~A, Host: ~A" line host))))))

(defun %endless-app (env)
  "Streams 64 KiB chunks until the write fails (at most 10 s)."
  (declare (ignore env))
  (lambda (responder)
    (let ((w (funcall responder '(200 (:content-type "text/plain"))))
          (chunk (make-string 65536 :initial-element #\x))
          (end (+ (get-internal-real-time) (* 10 internal-time-units-per-second))))
      (funcall w "partial ")
      (loop while (< (get-internal-real-time) end)
            do (funcall w chunk))
      (funcall w "" :close t))))

(deftest async-peer-gone-is-not-an-app-error
  ;; #98: a client that goes away mid-reply is logged as a closed
  ;; connection, not as an app error after the response head.
  (let* ((log (make-string-output-stream))
         (server (srv:serve #'%endless-app :host "127.0.0.1" :port 0 :log log
                                           :backend (async:make-async-backend)))
         (text ""))
    (unwind-protect
         (progn
           (raw-exchange (srv:server-port server) (get-request "/")
                         :until (lambda (reply) (search "partial " reply)))
           (loop repeat 250
                 do (setf text (concatenate 'string text
                                            (get-output-stream-string log)))
                 until (search "connection closed" text)
                 do (sleep 0.02))
           (ok (search "connection closed" text) text)
           (ok (zerop (count-of "after the response head" text)) text))
      (srv:stop server))))

;;; #147: the app asks whether its client hung up.

(defun %asking-app (answers &key (seconds 5) closed)
  "An app that asks REQUEST-PEER-CLOSED-P every 20 ms, for SECONDS at most or
until it is true, and pushes both values of the last answer on (car ANSWERS).
CLOSED, a list, gets the env's reader for a call after the reply."
  (lambda (env)
    (when closed (setf (car closed) env))
    (let ((end (+ (get-internal-real-time) (round (* seconds internal-time-units-per-second))))
          (answer nil))
      (loop
        (setf answer (multiple-value-list (srv:request-peer-closed-p env)))
        (when (or (first answer) (> (get-internal-real-time) end)) (return))
        (sleep 0.02))
      (push answer (car answers))
      '(200 (:content-type "text/plain") ("asked")))))

(defun %hang-up (port &key tls (wait 0.1))
  "Send a GET to PORT and close the connection WAIT seconds later, reply unread."
  (let ((socket (usocket:socket-connect "127.0.0.1" port
                                        :element-type '(unsigned-byte 8) :timeout 5)))
    (unwind-protect
         (let ((stream (if tls
                           (cl+ssl:make-ssl-client-stream (usocket:socket-stream socket)
                                                          :verify nil :hostname "localhost")
                           (usocket:socket-stream socket))))
           (write-sequence (map '(vector (unsigned-byte 8)) #'char-code (get-request "/"))
                           stream)
           (force-output stream)
           (sleep wait))
      (usocket:socket-close socket))))

(defun %wait-for-answer (answers)
  (loop repeat 300 until (car answers) do (sleep 0.02))
  (car answers))

(deftest async-app-sees-that-its-client-hung-up
  (dolist (tls '(nil t))
    (testing (if tls "TLS" "cleartext")
      (let ((answers (list nil)))
        (flet ((run (port)
                 (%hang-up port :tls tls)
                 (ok (equal '((t t)) (%wait-for-answer answers)))))
          (if tls
              (%with-async (port :app (%asking-app answers)
                                 :ssl-cert (%pki "server.crt") :ssl-key (%pki "server.key"))
                (run port))
              (%with-async (port :app (%asking-app answers)) (run port))))))))

(deftest async-a-client-that-waits-has-not-hung-up
  (testing "cleartext, a second request already sent"
    (let* ((answers (list nil))
           (last (list nil)))
      (%with-async (port :app (%asking-app answers :seconds 0.2 :closed last))
        (let ((reply (raw-exchange port (concatenate 'string (get-request "/")
                                                     (get-request "/" :close t)))))
          (ok (= 2 (count-of "asked" reply)) "both requests are answered")
          (ok (equal '((nil t) (nil t)) (car answers)))
          (ok (equal '(nil t) (multiple-value-list (srv:request-peer-closed-p (car last))))
              "after the reply the answer stays NIL")))))
  (testing "TLS"
    (let ((answers (list nil)))
      (%with-async (port :app (%asking-app answers :seconds 0.2)
                         :ssl-cert (%pki "server.crt") :ssl-key (%pki "server.key"))
        (ok (string= "HTTP/1.1 200" (%tls-status-line port "/")))
        (ok (equal '((nil t)) (car answers)))))))

(deftest an-env-without-the-reader-is-not-known
  (ok (equal '(nil nil) (multiple-value-list
                         (srv:request-peer-closed-p '(:request-method :get))))))

(deftest async-bind-failure-signals
  (let ((first (srv:serve #'contract-app :host "127.0.0.1" :port 0
                                         :log (make-broadcast-stream)
                                         :backend (async:make-async-backend))))
    (unwind-protect
         (let ((server (srv:backend-make-server (async:make-async-backend)
                                                :host "127.0.0.1"
                                                :port (srv:server-port first)
                                                :app #'contract-app)))
           (ok (signals (srv:start server) 'srv:http-server-bind-error))
           (ng (srv:running-p server)))
      (srv:stop first))))

(deftest async-tls-half-config-refused
  (ok (signals (srv:serve #'contract-app :host "127.0.0.1" :port 0
                                         :ssl-cert #p"/nonexistent/cert.pem"
                                         :backend (async:make-async-backend))
               'srv:http-server-start-error)))

(deftest async-tls-serves-tls
  (%with-async (port :ssl-cert (%pki "server.crt") :ssl-key (%pki "server.key"))
    (ok (string= "HTTP/1.1 200" (%tls-status-line port "/ok")) "TLS client gets 200")
    (ok (not (search "HTTP/1.1 200"
                     (handler-case (raw-exchange port (get-request "/ok" :close t)
                                                 :timeout 2)
                       (error () ""))))
        "no plaintext answer")))

(deftest async-body-timeout-over-tls-is-408
  ;; #141
  (%with-async (port :ssl-cert (%pki "server.crt") :ssl-key (%pki "server.key")
                     :backend (async:make-async-backend :read-timeout 0.5))
    (check-body-timeout port #'%logged :tls t)
    (check-silent-tls-clients port)))

(deftest async-tls-end
  (%with-async (port :ssl-cert (%pki "server.crt") :ssl-key (%pki "server.key"))
    (check-tls-end port)))

;;; #99: mutual TLS, as the README section "Mutual TLS" and the hunchentoot
;;; suite (hunchentoot-mtls-test.lisp).

(defun %mtls-get (port &key certificate key (path "/") (until "hello"))
  "GET PATH over TLS, verifying the server against tests/certs/ca.crt, with an
optional client CERTIFICATE and KEY → the reply up to the line holding UNTIL."
  (let ((socket (usocket:socket-connect "127.0.0.1" port
                                        :element-type '(unsigned-byte 8) :timeout 5)))
    (unwind-protect
         (let ((ctx (cl+ssl:make-context :verify-location (namestring (%pki "ca.crt")))))
           (unwind-protect
                (cl+ssl:with-global-context (ctx)
                  (let ((tls (cl+ssl:make-ssl-client-stream
                              (usocket:socket-stream socket)
                              :hostname "localhost" :verify :required
                              :certificate certificate :key key
                              :external-format :latin-1)))
                    (unwind-protect
                         (progn
                           (write-string (get-request path :close t) tls)
                           (force-output tls)
                           (with-output-to-string (out)
                             (handler-case
                                 (loop for line = (read-line tls nil)
                                       while line
                                       do (write-line line out)
                                       until (search until line))
                               (cl-stack-ssl:cl+ssl-error () nil))))
                      (close tls))))
             (cl+ssl:ssl-ctx-free ctx)))
      (usocket:socket-close socket))))

(defun %mtls-router ()
  (let ((r (srv:make-router))
        (hello (lambda (env)
                 (declare (ignore env))
                 '(200 (:content-type "text/plain") ("hello")))))
    (srv:add-route r "/" hello)
    (srv:add-route r "/mtls" hello :client-cert :required)
    (srv:add-route r "/who"
                   (lambda (env)
                     (list 200 '(:content-type "text/plain")
                           (list (format nil "cert=~:[none~;der~] verified=~:[no~;yes~] end"
                                         (srv:env-client-cert env)
                                         (srv:client-cert-verified-p env))))))
    (srv:router-app r)))

(defun %serve-mtls (verify)
  (srv:serve (%mtls-router) :host "127.0.0.1" :port 0 :log (make-broadcast-stream)
                            :ssl-cert (%pki "server.crt") :ssl-key (%pki "server.key")
                            :backend (async:make-async-backend :ssl-client-ca (namestring (%pki "ca.crt"))
                                                               :ssl-client-verify verify)))

(deftest async-mutual-tls-session-resumption
  (check-tls-session-resumption
   (lambda (ca) (async:make-async-backend :ssl-client-ca ca))))

(deftest async-mutual-tls-required
  #+windows (skip "TLS test client: Windows")
  #-windows
  (let* ((server (%serve-mtls :required))
         (port (srv:server-port server))
         (client (list :certificate (namestring (%pki "client.crt"))
                       :key (namestring (%pki "client.key")))))
    (unwind-protect
         (progn
           (testing "a client certificate from the CA is accepted"
             (ok (search "cert=der verified=yes"
                         (apply #'%mtls-get port :path "/who" :until "verified=" client))))
           (testing "no client certificate: the handshake fails"
             (ok (not (search "hello" (handler-case (%mtls-get port)
                                        (error () "")))))))
      (srv:stop server))))

(deftest async-mutual-tls-optional-per-route
  #+windows (skip "TLS test client: Windows")
  #-windows
  (let* ((server (%serve-mtls :optional))
         (port (srv:server-port server))
         (client (list :certificate (namestring (%pki "client.crt"))
                       :key (namestring (%pki "client.key")))))
    (unwind-protect
         (progn
           (testing "no client certificate: the handshake works"
             (ok (search "hello" (%mtls-get port)) "open route")
             (ok (search "cert=none verified=no" (%mtls-get port :path "/who" :until "verified=")))
             (ok (search " 403" (%mtls-get port :path "/mtls" :until "HTTP/"))
                 "route that needs one: 403"))
           (testing "a client certificate from the CA"
             (ok (search "hello" (apply #'%mtls-get port :path "/mtls" client))
                 "route that needs one: 200")))
      (srv:stop server))))
