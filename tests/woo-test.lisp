(defpackage #:http-server-backend-woo/tests
  (:use #:cl #:rove #:http-server-protocol/tests/raw)
  (:local-nicknames (#:srv #:http-server-protocol)))

(in-package #:http-server-backend-woo/tests)

;;; Woo backend: the response-error contract (#19).  Unix / libev only.

(defvar *log* nil "The server's :log stream during a test.")

(defmacro %with-woo ((port) &body body)
  `(let* ((,port (free-port))
          (server nil))
     (setf *log* (make-string-output-stream))
     (unwind-protect
          (progn
            (setf server (srv:serve #'contract-app
                                    :host "127.0.0.1" :port ,port
                                    :log *log*
                                    :backend (http-server-backend-woo:make-woo-backend)))
            (sleep 0.3)
            ,@body)
       (when server (srv:stop server)))))

(defun %logged () (get-output-stream-string *log*))

(defun %port-free-p (port)
  (handler-case (progn (usocket:socket-close
                        (usocket:socket-connect "127.0.0.1" port :timeout 1))
                       nil)
    (error () t)))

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

(defun %tls-get (port path)
  "GET PATH over TLS (no verification), Connection: close.  (values reply
seconds): the text up to the end of the connection, and how long it took; 5
seconds without data end it too."
  (let ((socket (usocket:socket-connect "127.0.0.1" port
                                        :element-type '(unsigned-byte 8) :timeout 5))
        (started (get-internal-real-time)))
    (unwind-protect
         (let ((tls (cl+ssl:make-ssl-client-stream (usocket:socket-stream socket)
                                                   :verify nil :hostname "localhost")))
           (write-sequence (map '(vector (unsigned-byte 8)) #'char-code
                                (get-request path :close t))
                           tls)
           (finish-output tls)
           (values
            (with-output-to-string (out)
              ;; Woo closes without a close_notify, which is an error here.
              (loop for byte = (handler-case (read-byte tls nil)
                                 (error () nil))
                    while byte do (write-char (code-char byte) out)))
            (/ (- (get-internal-real-time) started) internal-time-units-per-second)))
      (usocket:socket-close socket))))

#-win32
(progn
  (deftest woo-streaming-ok-ends-with-last-chunk
    (%with-woo (port)
      (check-streaming-ok port)))

  (deftest woo-late-failure-aborts-connection
    (dolist (path '("/late" "/bad-chunk" "/bad-vector"))
      (testing path
        (%with-woo (port)
          (check-late-abort port path)
          (sleep 0.1)
          (ok (= 1 (count-of "after the response head" (%logged)))
              "error logged once")))))

  (deftest woo-request-span-and-log-lines
    (%with-woo (port)
      (check-request-log (lambda (path) (raw-exchange port (get-request path :close t)))
                         #'%logged "HTTP-SERVER-BACKEND-WOO")))
  (deftest woo-early-failure-is-500
    ;; #25: /bad-list got Woo's own 500 with an empty body.
    (dolist (path '("/early" "/bad-list"))
      (testing path
        (%with-woo (port)
          (check-early-500 port path)
          (sleep 0.1)
          (ok (= 1 (count-of (if (string= path "/early") "boom before the head" "is not of type")
                             (%logged)))
              "error logged once in :log")))))

  (deftest woo-empty-503-keeps-empty-body
    (%with-woo (port)
      (check-empty-503 port)))

  ;; #35: unread request body, Connection: close from the app.

  (deftest woo-unread-body-is-dropped
    ;; Chunked + pipelined too: fast-http 0.3.1 (#36).
    (%with-woo (port)
      (check-unread-body port)
      (check-unread-large-body port)))

  ;; #41: the app reads the request body (Content-Length, chunked, large).
  (deftest woo-request-body-is-readable
    (%with-woo (port)
      (check-echo-body port)))

  (deftest woo-app-connection-close-closes
    (%with-woo (port)
      (dolist (path '("/close" "/close-stream"))
        (testing path (check-connection-close port path)))))
  (deftest woo-client-connection-close-closes
    (%with-woo (port) (check-client-close port)))
  (deftest woo-server-name-and-port
    (%with-woo (port) (check-server-name port)))
  ;; #57: fast-http refuses these already; kept as a regression check.
  (deftest woo-bad-framing-is-400-and-close
    (%with-woo (port)
      (check-bad-framing port)))
  (deftest woo-no-server-header
    (%with-woo (port)
      (check-server-header port)))
  (deftest woo-body-shapes
    (%with-woo (port)
      (check-body-shapes port)))
  (deftest woo-head-has-no-body
    (%with-woo (port)
      (check-head-has-no-body port)))
  (deftest woo-file-body
    (%with-woo (port)
      (check-file-body port)))
  (deftest woo-odd-replies-and-requests
    (%with-woo (port)
      (check-short-body port)
      (check-bodyless-status port)
      (check-odd-requests port)))

  ;; #23: TLS settings are honoured or refused, never dropped.

  (deftest woo-tls-half-config-refused
    (let ((port (free-port)))
      (ok (signals (srv:serve #'contract-app :host "127.0.0.1" :port port
                              :ssl-cert #p"/nonexistent/cert.pem"
                              :backend (http-server-backend-woo:make-woo-backend))
                   'srv:http-server-start-error))
      (ok (%port-free-p port) "nothing listens")))

  (deftest woo-tls-serves-tls
    (let ((dir (uiop:ensure-directory-pathname
                (merge-pathnames (format nil "woo-tls-~36R/" (random (expt 36 6)))
                                 (uiop:temporary-directory)))))
      (multiple-value-bind (cert key) (%make-cert dir)
        (if (not cert)
            (skip "openssl CLI not available")
            (let ((server (srv:serve #'contract-app :host "127.0.0.1" :port (free-port)
                                     :ssl-cert cert :ssl-key key
                                     :log (make-broadcast-stream)
                                     :backend (http-server-backend-woo:make-woo-backend))))
              (unwind-protect
                   (let ((port (srv:server-port server)))
                     (sleep 0.2)
                     (multiple-value-bind (reply seconds) (%tls-get port "/ok")
                       (ok (eql 0 (search "HTTP/1.1 200" reply)) "TLS client gets 200")
                       (ok (search +last-chunk+ reply) "the whole streamed body")
                       (ok (< seconds 4) "then closed (#130)"))
                     (ok (not (search "HTTP/1.1 200"
                                      (handler-case
                                          (raw-exchange port (get-request "/ok" :close t)
                                                        :timeout 2)
                                        (error () ""))))
                         "no plaintext answer"))
                (srv:stop server)
                (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))))))

  ;; #24: START reports what the listener did; RUNNING-P follows the loop.

  (deftest woo-bind-failure-signals
    (let* ((taken (usocket:socket-listen "127.0.0.1" 0 :reuse-address nil))
           (port (usocket:get-local-port taken)))
      (unwind-protect
           (let ((server (srv:backend-make-server
                          (http-server-backend-woo:make-woo-backend)
                          :host "127.0.0.1" :port port :app #'contract-app)))
             (ok (signals (srv:start server) 'srv:http-server-bind-error))
             (ng (srv:running-p server)))
        (usocket:socket-close taken))))

  (deftest woo-foreground-start-and-stop
    (let ((server (srv:backend-make-server
                   (http-server-backend-woo:make-woo-backend)
                   :host "127.0.0.1" :port (free-port) :app #'contract-app
                   :log (make-broadcast-stream))))
      (check-foreground-start server #'answers-ok-p)
      (ok (%port-free-p (srv:server-port server)) "listener closed")))

  (deftest woo-loop-exit-clears-running
    (%with-woo (port)
      (ok (srv:running-p server))
      (let ((th (http-server-backend-woo::%thread server)))
        (ok (stack-concurrency:thread-alive-p th) "loop thread alive")
        (stack-concurrency:destroy-thread th))
      (loop repeat 100 while (srv:running-p server) do (sleep 0.01))
      (ng (srv:running-p server) "a dead loop is not running")))

  (deftest woo-burst-above-50-with-backlog
    ;; #26: :backlog reaches Woo (capped at its maximum, 128).
    (let ((server (srv:serve #'contract-app :host "127.0.0.1" :port (free-port)
                             :backlog 256 :log (make-broadcast-stream)
                             :backend (http-server-backend-woo:make-woo-backend))))
      (unwind-protect
           (progn
             (sleep 0.3)
             (multiple-value-bind (answered failed) (burst (srv:server-port server) 80)
               (ok (zerop failed) "every connect succeeds")
               (ok (= 80 answered) "every request answered 200")))
        (srv:stop server)))))

#+win32
(deftest woo-unix-only
  (skip "Woo backend is Unix-only (libev)"))

;;; #42: optional client certificate at the listener, required per route.

(defun %pki (name)
  (namestring (asdf:system-relative-pathname "http-server-backend-woo"
                                             (format nil "tests/certs/~a" name))))

(defun %tls-text (port path until &key certificate key)
  "GET PATH over TLS, optionally with a client certificate; the reply text
up to UNTIL (or end of file)."
  (let ((socket (usocket:socket-connect "127.0.0.1" port
                                        :element-type '(unsigned-byte 8) :timeout 5)))
    (unwind-protect
         (let ((tls (cl+ssl:make-ssl-client-stream (usocket:socket-stream socket)
                                                   :verify nil :hostname "localhost"
                                                   :certificate certificate :key key)))
           (write-sequence (map '(vector (unsigned-byte 8)) #'char-code
                                (get-request path :close t))
                           tls)
           (finish-output tls)
           (let ((text (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))
             (handler-case
                 (loop for byte = (read-byte tls nil)
                       while byte
                       do (vector-push-extend (code-char byte) text)
                       until (search until text))
               (error () nil))
             (coerce text 'simple-string)))
      (usocket:socket-close socket))))

(deftest woo-mutual-tls-session-resumption
  (check-tls-session-resumption
   (lambda (ca) (http-server-backend-woo:make-woo-backend :ssl-client-ca ca))))

#-win32
(deftest woo-mutual-tls-per-route
  (let* ((r (srv:make-router))
         (port (free-port))
         (cert (list :certificate (%pki "client.crt") :key (%pki "client.key"))))
    (srv:add-route r "/" (lambda (env) (declare (ignore env))
                           '(200 (:content-type "text/plain") ("hello"))))
    (srv:add-route r "/mtls" (lambda (env) (declare (ignore env))
                               '(200 (:content-type "text/plain") ("hello")))
                   :client-cert :required)
    (srv:add-route r "/who"
                   (lambda (env)
                     (list 200 '(:content-type "text/plain")
                           (list (format nil "cert=~:[none~;der~] verified=~:[no~;yes~]"
                                         (srv:env-client-cert env)
                                         (getf env :ssl-client-verified))))))
    (let ((server (srv:serve (srv:router-app r) :host "127.0.0.1" :port port
                             :ssl-cert (%pki "server.crt") :ssl-key (%pki "server.key")
                             :log (make-broadcast-stream)
                             :backend (http-server-backend-woo:make-woo-backend
                                       :ssl-client-ca (%pki "ca.crt")
                                       :ssl-client-verify :optional))))
      (unwind-protect
           (progn
             (sleep 0.3)
             (testing "no client certificate"
               (ok (search "hello" (%tls-text port "/" "hello")) "open route: 200")
               (ok (search "cert=none verified=no" (%tls-text port "/who" "verified=no")))
               (ok (search " 403" (%tls-text port "/mtls" "client certificate"))
                   "route that needs one: 403"))
             (testing "a client certificate from the CA"
               (ok (search "cert=der verified=yes"
                           (apply #'%tls-text port "/who" "verified=yes" cert))
                   "peer certificate in the env, verified")
               (ok (search "hello" (apply #'%tls-text port "/mtls" "hello" cert))
                   "route that needs one: 200")))
        (srv:stop server)))))

;;; #75: port 0 lets the OS choose; SERVER-PORT is the bound port.

#-win32
(deftest woo-port-0-reports-the-bound-port
  (let ((server (srv:serve #'contract-app :host "127.0.0.1" :port 0
                                          :log (make-broadcast-stream)
                                          :backend (http-server-backend-woo:make-woo-backend))))
    (unwind-protect
         (let ((port (srv:server-port server)))
           (if (ok (plusp port) "SERVER-PORT is the bound port")
               (check-streaming-ok port)))
      (srv:stop server))))

#-win32
(deftest woo-bound-address-is-reported
  (check-bound-address
   (lambda (host)
     (srv:serve #'contract-app :host host :port 0
                               :log (make-broadcast-stream)
                               :backend (http-server-backend-woo:make-woo-backend)))))
