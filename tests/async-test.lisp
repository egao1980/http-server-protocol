;;;; Sealed contract for http-server-backend-async (#49). See the README
;;;; section "Async backend (#49, contract)".

(defpackage #:http-server-backend-async/tests
  (:use #:cl #:rove #:http-server-protocol/tests/raw)
  (:local-nicknames (#:srv #:http-server-protocol)
                    (#:async #:http-server-backend-async)))

(in-package #:http-server-backend-async/tests)

(defvar *log* nil "The server's :log stream during a test.")

(defmacro %with-async ((port &rest serve-args) &body body)
  `(let ((server nil))
     (setf *log* (make-string-output-stream))
     (unwind-protect
          (let ((,port (progn
                         (setf server (srv:serve #'contract-app
                                                 :host "127.0.0.1" :port 0
                                                 :log *log*
                                                 :backend (async:make-async-backend)
                                                 ,@serve-args))
                         (srv:server-port server))))
            ,@body)
       (when server (srv:stop server)))))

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

(deftest async-bad-framing-is-400-and-close
  (%with-async (port)
    (check-bad-framing port)))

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
