(in-package #:http-server-backend-async/tests)

;;; #153: a client that stops reading, over plain TCP and TLS.

(defun %check-write-timeout (&rest serve-args)
  (let ((log (make-string-output-stream)))
    (check-write-timeout
     (lambda (app)
       (apply #'srv:serve app :host "127.0.0.1" :port 0 :log log
                              :backend (async:make-async-backend :write-timeout 0.5)
                              serve-args))
     (lambda () (get-output-stream-string log))
     :tls (and serve-args t))))

(deftest async-write-timeout
  (%check-write-timeout))

(deftest async-write-timeout-over-tls
  (%check-write-timeout :ssl-cert (%pki "server.crt") :ssl-key (%pki "server.key")))
