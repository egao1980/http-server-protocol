;;;; Contract for #97: h2c (HTTP/2 over cleartext, prior knowledge, RFC 9113
;;;; 3.3) on the http2 backend.  See the README section "h2c (#97,
;;;; contract)".  Raw frames on a plain socket: no TLS, no ALPN.

(in-package #:http-server-backend-http2/tests)

(defparameter +h2c-preface+
  (let ((crlf (coerce '(#\Return #\Linefeed) 'string)))
    (concatenate 'string "PRI * HTTP/2.0" crlf crlf "SM" crlf crlf))
  "The client connection preface, RFC 9113 3.4.")

(defun %h2-frame (type flags stream payload)
  "One frame: 9-octet head (RFC 9113 4.1), then PAYLOAD (octets)."
  (let ((length (length payload)))
    (concatenate '(vector (unsigned-byte 8))
                 (vector (ldb (byte 8 16) length) (ldb (byte 8 8) length)
                         (ldb (byte 8 0) length) type flags
                         (ldb (byte 8 24) stream) (ldb (byte 8 16) stream)
                         (ldb (byte 8 8) stream) (ldb (byte 8 0) stream))
                 payload)))

(defun %hpack-literal (index value)
  "Literal field without indexing, name from static-table INDEX (< 15),
VALUE as plain ASCII octets (RFC 7541 6.2.2)."
  (concatenate '(vector (unsigned-byte 8))
               (vector index (length value))
               (map 'vector #'char-code value)))

(defun %h2c-get-headers (path)
  "HPACK block of GET PATH: :method GET (static 2), :scheme http (6),
:path PATH, :authority localhost."
  (concatenate '(vector (unsigned-byte 8))
               (vector #x82 #x86)
               (%hpack-literal 4 path)
               (%hpack-literal 1 "localhost")))

(defun %read-octets (stream n)
  (let ((buffer (make-array n :element-type '(unsigned-byte 8))))
    (and (= n (read-sequence buffer stream)) buffer)))

(defun %read-h2-frame (stream)
  "(type flags stream-id payload), or NIL at end of input."
  (let ((head (%read-octets stream 9)))
    (when head
      (let ((length (+ (ash (aref head 0) 16) (ash (aref head 1) 8) (aref head 2)))
            (id (logand #x7fffffff
                        (+ (ash (aref head 5) 24) (ash (aref head 6) 16)
                           (ash (aref head 7) 8) (aref head 8)))))
        (list (aref head 3) (aref head 4) id
              (if (zerop length)
                  (make-array 0 :element-type '(unsigned-byte 8))
                  (%read-octets stream length)))))))

(defun %h2c-exchange (port path &key (timeout 5))
  "GET PATH over h2c on PORT.  (values status-seen-p body-text), where
STATUS-SEEN-P is true when a HEADERS frame came on stream 1 and BODY-TEXT
is the DATA of stream 1 up to END_STREAM.  NIL when the reply did not
come within TIMEOUT seconds."
  (let ((socket (usocket:socket-connect "127.0.0.1" port
                                        :element-type '(unsigned-byte 8)
                                        :timeout timeout)))
    (unwind-protect
         (let ((stream (usocket:socket-stream socket))
               (headers-p nil)
               (body (make-string-output-stream))
               (deadline (+ (get-internal-real-time)
                            (* timeout internal-time-units-per-second))))
           (write-sequence (map '(vector (unsigned-byte 8)) #'char-code +h2c-preface+)
                           stream)
           (write-sequence (%h2-frame 4 0 0 #()) stream)
           (write-sequence (%h2-frame 1 #x05 1 (%h2c-get-headers path)) stream)
           (force-output stream)
           (loop
             (when (> (get-internal-real-time) deadline)
               (return nil))
             (unless (usocket:wait-for-input socket :timeout 1 :ready-only t)
               (return nil))
             (destructuring-bind (&optional type flags id payload)
                 (%read-h2-frame stream)
               (cond ((null type) (return nil))
                     ;; SETTINGS from the server: acknowledge it.
                     ((and (= type 4) (zerop (logand flags 1)))
                      (write-sequence (%h2-frame 4 1 0 #()) stream)
                      (force-output stream))
                     ((and (= type 1) (= id 1))
                      (setf headers-p t)
                      (when (logtest flags 1)
                        (return (values t ""))))
                     ((and (= type 0) (= id 1))
                      (write-string (map 'string #'code-char payload) body)
                      (when (logtest flags 1)
                        (return (values headers-p
                                        (get-output-stream-string body)))))
                     ;; RST_STREAM or GOAWAY: no reply.
                     ((member type '(3 7)) (return nil))))))
      (usocket:socket-close socket))))

(defmacro %with-h2c ((port) &body body)
  "Serve CONTRACT-APP on the http2 backend with no certificate: cleartext."
  `(let ((server nil))
     (unwind-protect
          (let ((,port (progn
                         (setf server (http-server-protocol:serve
                                       #'http-server-protocol/tests/raw:contract-app
                                       :host "127.0.0.1" :port 0
                                       :log (make-broadcast-stream)
                                       :backend (make-http2-server-backend)))
                         (http-server-protocol:server-port server))))
            ,@body)
       (when server (http-server-protocol:stop server)))))

(deftest h2c-prior-knowledge-is-served
  (%with-h2c (port)
    (multiple-value-bind (headers-p body) (%h2c-exchange port "/ok")
      (ok headers-p "HEADERS on stream 1")
      (ok (equal "partial done" body) "DATA of stream 1"))))

(deftest h2c-same-port-serves-http1
  (%with-h2c (port)
    (let ((reply (http-server-protocol/tests/raw:raw-exchange
                  port (http-server-protocol/tests/raw:get-request "/ok" :close t))))
      (ok (and reply (eql 0 (search "HTTP/1.1 200" reply))) "HTTP/1.1 status line")
      (ok (search "partial " reply) "HTTP/1.1 body"))
    (multiple-value-bind (headers-p body) (%h2c-exchange port "/ok")
      (ok (and headers-p (equal "partial done" body)) "h2c after HTTP/1.1"))))

(deftest h2c-env-is-cleartext
  ;; :url-scheme "http" and the client's address, as over TLS (#41).
  (%with-h2c (port)
    (multiple-value-bind (headers-p body) (%h2c-exchange port "/peer")
      (ok headers-p)
      (ok (and body (eql 0 (search "addr=127.0.0.1 port=" body))) body))))

(deftest h2c-listener-http1-contract
  ;; The same app contract as the HTTP/1.1 backends.
  (%with-h2c (port)
    (http-server-protocol/tests/raw:check-streaming-ok port)
    (http-server-protocol/tests/raw:check-late-abort port "/late")
    (http-server-protocol/tests/raw:check-early-500 port "/early")
    (http-server-protocol/tests/raw:check-empty-503 port)
    (http-server-protocol/tests/raw:check-unread-body port)
    (http-server-protocol/tests/raw:check-echo-body port)
    (http-server-protocol/tests/raw:check-connection-close port "/close")
    (http-server-protocol/tests/raw:check-bad-framing port)
    (http-server-protocol/tests/raw:check-head-has-no-body port)
    (http-server-protocol/tests/raw:check-odd-requests port)))

(deftest h2c-stop-ends-idle-connections
  (let ((server (http-server-protocol:serve
                 #'http-server-protocol/tests/raw:contract-app
                 :host "127.0.0.1" :port 0 :log (make-broadcast-stream)
                 :backend (make-http2-server-backend))))
    (let ((socket (usocket:socket-connect
                   "127.0.0.1" (http-server-protocol:server-port server)
                   :element-type '(unsigned-byte 8) :timeout 5)))
      (unwind-protect
           (progn
             (write-byte (char-code #\P) (usocket:socket-stream socket))
             (finish-output (usocket:socket-stream socket))
             (sleep 0.2)
             (let ((start (get-internal-real-time)))
               (http-server-protocol:stop server)
               (ok (< (- (get-internal-real-time) start)
                      (* 3 internal-time-units-per-second))
                   "a client that sent one octet does not hold STOP"))
             (ok (handler-case (null (read-byte (usocket:socket-stream socket) nil nil))
                   (stream-error () t))
                 "its connection is closed"))
        (http-server-protocol:stop server)
        (usocket:socket-close socket)))))

(deftest h2c-half-tls-config-still-refused
  ;; Cleartext is the absence of both :ssl-cert and :ssl-key; one alone
  ;; is a mistake and START refuses it.
  (let ((s (http-server-protocol:backend-make-server
            (make-http2-server-backend) :host "127.0.0.1" :port 0
            :ssl-cert #p"/nonexistent/cert.pem"
            :app (lambda (env) (declare (ignore env)) '(200 nil ("ok"))))))
    (ok (signals (http-server-protocol:start s)
                 'http-server-protocol:http-server-start-error))))
