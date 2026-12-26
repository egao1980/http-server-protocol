(in-package #:http-server-protocol/tests)

;;; Mutual TLS on the Hunchentoot backend: :ssl-client-ca makes the server ask
;;; for a client certificate and refuse a handshake without one from that CA.

(defun %cert (name)
  (namestring (asdf:system-relative-pathname "http-server-protocol"
                                             (format nil "tests/certs/~a" name))))

(defun %tls-get (port &key certificate key (path "/"))
  "GET PATH over TLS with cl+ssl → the response text (head, then its
Content-Length of body), or signals."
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
                           ;; keep-alive; Connection: close: TLS-CONNECTION-CLOSE
                           (write-string (format nil "GET ~a HTTP/1.1~c~cHost: localhost~c~c~c~c"
                                                 path #\Return #\Newline #\Return #\Newline
                                                 #\Return #\Newline)
                                         tls)
                           (force-output tls)
                           (with-output-to-string (out)
                             (handler-case
                                 (let ((length 0))
                                   (loop for line = (string-right-trim '(#\Return) (read-line tls nil ""))
                                         do (write-line line out)
                                            (when (eql 0 (search "content-length:" line :test #'char-equal))
                                              (setf length (parse-integer line :start 15)))
                                         until (string= line ""))
                                   (loop repeat length
                                         do (write-char (read-char tls) out)))
                               (cl-stack-ssl:cl+ssl-error () nil))))
                      (close tls))))
             (cl+ssl:ssl-ctx-free ctx)))
      (usocket:socket-close socket))))

(defun %hello (env)
  (declare (ignore env))
  '(200 (:content-type "text/plain") ("hello")))

(deftest mutual-tls-session-resumption
  #+windows (skip "TLS test client: Windows")
  #-windows
  (check-tls-session-resumption
   (lambda (ca) (http-server-backend-hunchentoot:make-hunchentoot-backend :ssl-client-ca ca))))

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

;;; #42: optional client certificate at the listener, required per route.

(defun %mtls-router ()
  (let ((r (srv:make-router)))
    (srv:add-route r "/" #'%hello)
    (srv:add-route r "/mtls" #'%hello :client-cert :required)
    (srv:add-route r "/who"
                   (lambda (env)
                     (list 200 '(:content-type "text/plain")
                           (list (format nil "cert=~:[none~;der~] verified=~:[no~;yes~] end"
                                         (srv:env-client-cert env)
                                         (getf env :ssl-client-verified))))))
    (srv:router-app r)))

(deftest mutual-tls-per-route
  #+windows (skip "TLS test client: Windows")
  #-windows
  (let* ((port (free-port))
         (server (srv:serve (%mtls-router)
                            :port port :log (make-broadcast-stream)
                            :ssl-cert (%cert "server.crt") :ssl-key (%cert "server.key")
                            :backend (http-server-backend-hunchentoot:make-hunchentoot-backend
                                      :ssl-client-ca (%cert "ca.crt")
                                      :ssl-client-verify :optional))))
    (unwind-protect
         (progn
           (sleep 0.1)
           (testing "no client certificate: the handshake works"
             (ok (search "hello" (%tls-get port)) "open route")
             (ok (search "cert=none verified=no" (%tls-get port :path "/who")))
             (let ((text (%tls-get port :path "/mtls")))
               (ok (search " 403" text) "route that needs one: 403")
               (ok (search "application/problem+json" text))))
           (testing "a client certificate from the CA"
             (let ((args (list :certificate (%cert "client.crt") :key (%cert "client.key"))))
               (ok (search "cert=der verified=yes"
                           (apply #'%tls-get port :path "/who" args))
                   "peer certificate in the env, verified")
               (ok (search "hello" (apply #'%tls-get port :path "/mtls" args))
                   "route that needs one: 200"))))
      (srv:stop server))))

;;; #38: Connection: close over TLS.  The response ends with a TLS
;;; close_notify, so a client reading to EOF gets all of it and a clean EOF.

(defun %tls-read-to-eof (port)
  "GET / with Connection: close over TLS → (values text clean-eof-p)."
  (let ((socket (usocket:socket-connect "127.0.0.1" port :element-type '(unsigned-byte 8)
                                                         :timeout 5)))
    (unwind-protect
         (let ((ctx (cl+ssl:make-context :verify-location (%cert "ca.crt"))))
           (unwind-protect
                (cl+ssl:with-global-context (ctx)
                  (let ((tls (cl+ssl:make-ssl-client-stream
                              (usocket:socket-stream socket)
                              :hostname "localhost" :verify :required)))
                    (unwind-protect
                         (progn
                           (write-sequence
                            (flex:string-to-octets
                             (format nil "GET / HTTP/1.1~c~cHost: localhost~c~cConnection: close~c~c~c~c"
                                     #\Return #\Newline #\Return #\Newline
                                     #\Return #\Newline #\Return #\Newline)
                             :external-format :latin-1)
                            tls)
                           (force-output tls)
                           (let ((octets (make-array 0 :element-type '(unsigned-byte 8)
                                                       :adjustable t :fill-pointer 0))
                                 (clean t))
                             (handler-case
                                 (loop for b = (read-byte tls nil)
                                       while b do (vector-push-extend b octets))
                               (error () (setf clean nil)))
                             (values (flex:octets-to-string octets :external-format :latin-1)
                                     clean)))
                      (close tls :abort t))))
             (cl+ssl:ssl-ctx-free ctx)))
      (usocket:socket-close socket))))

(deftest tls-connection-close
  #+windows (skip "TLS test client: Windows")
  #-windows
  (let* ((port (free-port))
         (server (srv:serve #'%hello :port port :log (make-broadcast-stream)
                                     :ssl-cert (%cert "server.crt")
                                     :ssl-key (%cert "server.key"))))
    (unwind-protect
         (progn
           (sleep 0.1)
           (multiple-value-bind (text clean) (%tls-read-to-eof port)
             (ok (search "200 OK" text) "status line")
             (ok (search "hello" text) "body")
             (ok clean "EOF after close_notify, no truncation error")))
      (srv:stop server))))

;;; #75: port 0 over TLS.

(deftest tls-port-0-reports-the-bound-port
  (let ((s (srv:serve #'%hello :host "127.0.0.1" :port 0
                               :ssl-cert (%cert "server.crt") :ssl-key (%cert "server.key"))))
    (unwind-protect
         (let ((port (srv:server-port s)))
           (when (ok (plusp port) "SERVER-PORT is the bound port")
             ;; the TLS test client reads nothing on Windows: connect only
             #+windows
             (let ((socket (usocket:socket-connect "127.0.0.1" port :timeout 5)))
               (ok socket "connects to the reported port")
               (usocket:socket-close socket))
             #-windows
             (ok (search "hello" (%tls-get port)))))
      (srv:stop s))))

(defun %nothing-listens-p (port)
  (handler-case (progn (usocket:socket-close (usocket:socket-connect "127.0.0.1" port))
                  nil)
    (error () t)))

(deftest half-tls-config-is-refused
  ;; #124: never a plaintext server when TLS was asked for.
  (loop for (label backend-args serve-args)
          in `((":ssl-cert only" () (:ssl-cert ,(%cert "server.crt")))
               (":ssl-key only" () (:ssl-key ,(%cert "server.key")))
               (":ssl-client-ca only" (:ssl-client-ca ,(%cert "ca.crt")) ()))
        for port = (free-port)
        for server = nil
        do (unwind-protect
                (ok (signals (setf server
                                   (apply #'srv:serve #'contract-app
                                          :host "127.0.0.1" :port port
                                          :backend (apply #'http-server-backend-hunchentoot:make-hunchentoot-backend
                                                          backend-args)
                                          serve-args))
                             'srv:http-server-start-error)
                    label)
             (when server (srv:stop server)))
           (ok (%nothing-listens-p port) (format nil "~A: nothing listens" label))))

;;; #140: read timeout and stop over TLS.

(deftest body-timeout-over-tls-is-408
  (let* ((log (make-string-output-stream))
         (server (srv:serve #'contract-app
                            :host "127.0.0.1" :port 0 :log log
                            :ssl-cert (%cert "server.crt") :ssl-key (%cert "server.key")
                            :backend (http-server-backend-hunchentoot:make-hunchentoot-backend
                                      :read-timeout 0.5)))
         (port (srv:server-port server)))
    (unwind-protect
         (progn
           (check-body-timeout port (lambda () (get-output-stream-string log)) :tls t)
           (check-silent-tls-clients port)
           (let ((log (get-output-stream-string log)))
             (ok (zerop (count-of "Error while" log))
                 (format nil "a silent client is no error: ~S" log))))
      (srv:stop server))))

(deftest tls-end
  (let ((server (srv:serve #'contract-app
                           :host "127.0.0.1" :port 0 :log (make-broadcast-stream)
                           :ssl-cert (%cert "server.crt") :ssl-key (%cert "server.key"))))
    (unwind-protect (check-tls-end (srv:server-port server))
      (srv:stop server))))

(deftest stop-ends-idle-tls-workers
  ;; #80 over TLS
  (let* ((before (stack-concurrency:all-threads))
         (server (srv:serve #'contract-app
                            :host "127.0.0.1" :port 0 :log (make-broadcast-stream)
                            :ssl-cert (%cert "server.crt") :ssl-key (%cert "server.key")))
         (tls (io-socket:tls-connect "127.0.0.1" (srv:server-port server)
                                     :read-timeout 5 :verify nil)))
    (unwind-protect
         (let ((workers (progn (sleep 0.3) (%live-workers before))))
           (ok workers "a worker holds the idle connection")
           (srv:stop server)
           (ok (loop repeat 100
                     thereis (notany #'stack-concurrency:thread-alive-p workers)
                     do (sleep 0.02))
               "no worker outlives STOP"))
      (srv:stop server)
      (close tls :abort t))))

(deftest worker-cap-over-tls-answers-503
  (let ((server (srv:serve #'contract-app
                           :host "127.0.0.1" :port 0 :log (make-broadcast-stream)
                           :ssl-cert (%cert "server.crt") :ssl-key (%cert "server.key")
                           :backend (http-server-backend-hunchentoot:make-hunchentoot-backend
                                     :max-thread-count 2 :max-accept-count 3)))
        (idle '()))
    (unwind-protect
         (progn
           (dotimes (i 2)
             (push (io-socket:tls-connect "127.0.0.1" (srv:server-port server)
                                          :read-timeout 5 :verify nil)
                   idle))
           (let ((text (raw-exchange (srv:server-port server) "" :timeout 4 :tls t)))
             (ok (eql 0 (search "HTTP/1.1 503" text)) (format nil "503: ~S" text))))
      (dolist (tls idle) (close tls :abort t))
      (srv:stop server))))
