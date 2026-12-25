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
