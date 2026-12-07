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
  "GET PATH over TLS (no verification); the reply text."
  (let ((socket (usocket:socket-connect "127.0.0.1" port
                                        :element-type '(unsigned-byte 8) :timeout 5)))
    (unwind-protect
         (let ((tls (cl+ssl:make-ssl-client-stream (usocket:socket-stream socket)
                                                   :verify nil :hostname "localhost")))
           (write-sequence (map '(vector (unsigned-byte 8)) #'char-code
                                (get-request path :close t))
                           tls)
           (finish-output tls)
           ;; The status line is enough (Woo keeps a chunked body open a while).
           (let ((out (make-string 12)))
             (dotimes (i 12 out)
               (setf (char out i) (code-char (read-byte tls))))))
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
    ;; Chunked + pipelined left out: Woo drops the second request (#36).
    (%with-woo (port)
      (check-unread-body port :modes '((nil nil) (t nil) (nil t)))
      (check-unread-large-body port)))

  (deftest woo-app-connection-close-closes
    (%with-woo (port)
      (dolist (path '("/close" "/close-stream"))
        (testing path (check-connection-close port path)))))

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
                     (ok (eql 0 (search "HTTP/1.1 200" (%tls-get port "/ok")))
                         "TLS client gets 200")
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
    (let* ((server (srv:backend-make-server
                    (http-server-backend-woo:make-woo-backend)
                    :host "127.0.0.1" :port (free-port) :app #'contract-app
                    :log (make-broadcast-stream)))
           (returned nil)
           (thread (bt2:make-thread
                    (lambda ()
                      (srv:start server :background nil)
                      (setf returned t))
                    :name "woo foreground")))
      (loop repeat 100 until (srv:running-p server) do (sleep 0.01))
      (ok (srv:running-p server))
      (sleep 0.1)
      (check-streaming-ok (srv:server-port server))
      (srv:stop server)
      (bt2:join-thread thread)
      (ok returned "START returns after STOP")
      (ng (srv:running-p server))
      (ok (%port-free-p (srv:server-port server)) "listener closed")))

  (deftest woo-loop-exit-clears-running
    (%with-woo (port)
      (ok (srv:running-p server))
      (let ((th (http-server-backend-woo::%thread server)))
        (ok (bordeaux-threads:thread-alive-p th) "loop thread alive")
        (bordeaux-threads:destroy-thread th))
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
