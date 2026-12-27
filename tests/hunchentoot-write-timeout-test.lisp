(in-package #:http-server-protocol/tests)

;;; #153: a client that stops reading, over plain TCP and TLS.

(defun %check-write-timeout (&rest serve-args)
  (let ((log (make-string-output-stream)))
    (check-write-timeout
     (lambda (app &optional (seconds 0.5))
       (apply #'srv:serve app :host "127.0.0.1" :port 0 :log log
                              :backend (http-server-backend-hunchentoot:make-hunchentoot-backend
                                        :write-timeout seconds)
              serve-args))
     (lambda () (get-output-stream-string log))
     :tls (and serve-args t))))

(deftest write-timeout
  (%check-write-timeout))

(deftest write-timeout-over-tls
  (%check-write-timeout :ssl-cert (%cert "server.crt") :ssl-key (%cert "server.key")))
