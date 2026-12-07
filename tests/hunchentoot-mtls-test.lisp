(in-package #:http-server-protocol/tests)

;;; Mutual TLS on the Hunchentoot backend: :ssl-client-ca makes the server ask
;;; for a client certificate and refuse a handshake without one from that CA.

(defun %cert (name)
  (namestring (asdf:system-relative-pathname "http-server-protocol"
                                             (format nil "tests/certs/~a" name))))

(defun %tls-get (port &key certificate key)
  "GET / over TLS with cl+ssl → the response text, or signals."
  (let ((socket (usocket:socket-connect "127.0.0.1" port :element-type '(unsigned-byte 8)
                                                         :timeout 5)))
    (unwind-protect
         (let ((ctx (cl+ssl:make-context :verify-location (%cert "ca.crt"))))
           (unwind-protect
                (cl+ssl:with-global-context (ctx)
                  (let ((tls (cl+ssl:make-ssl-client-stream
                              (usocket:socket-stream socket)
                              :hostname "localhost" :verify :required
                              :certificate certificate :key key
                              :external-format :latin-1)))
                    (unwind-protect
                         (progn
                           ;; keep-alive: Hunchentoot loses a TLS response
                           ;; to Connection: close (http-server-protocol#38)
                           (write-string (format nil "GET / HTTP/1.1~c~cHost: localhost~c~c~c~c"
                                                 #\Return #\Newline #\Return #\Newline
                                                 #\Return #\Newline)
                                         tls)
                           (force-output tls)
                           (with-output-to-string (out)
                             (handler-case
                                 (loop for line = (read-line tls nil)
                                       while line
                                       do (write-line line out)
                                       until (search "hello" line))
                               (cl+ssl::ssl-error () nil))))
                      (close tls))))
             (cl+ssl:ssl-ctx-free ctx)))
      (usocket:socket-close socket))))

(defun %hello (env)
  (declare (ignore env))
  '(200 (:content-type "text/plain") ("hello")))

(deftest mutual-tls-client-ca
  ;; the cl+ssl test client over a usocket stream reads nothing on Windows
  #+windows (skip "TLS test client: Windows")
  #-windows
  (let* ((port (free-port))
         (server (srv:serve #'%hello
                            :port port :log (make-broadcast-stream)
                            :ssl-cert (%cert "server.crt") :ssl-key (%cert "server.key")
                            :backend (http-server-backend-hunchentoot:make-hunchentoot-backend
                                      :ssl-client-ca (%cert "ca.crt")))))
    (unwind-protect
         (progn
           (sleep 0.1)
           (testing "a client certificate from the CA is accepted"
             (ok (search "hello" (%tls-get port :certificate (%cert "client.crt")
                                                :key (%cert "client.key")))))
           (testing "no client certificate: the handshake fails"
             (ok (not (search "hello" (handler-case (%tls-get port)
                                        (error () "")))))))
      (srv:stop server)))
  #-windows
  (testing "without :ssl-client-ca no certificate is asked for"
    (let* ((port (free-port))
           (server (srv:serve #'%hello :port port :log (make-broadcast-stream)
                                       :ssl-cert (%cert "server.crt")
                                       :ssl-key (%cert "server.key"))))
      (unwind-protect
           (progn (sleep 0.1)
                  (ok (search "hello" (%tls-get port))))
        (srv:stop server)))))
