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

(defun %h2c-exchange (port path &key (timeout 5) (headers (%h2c-get-headers path)))
  "GET PATH over h2c on PORT, with the HPACK block HEADERS.  (values
status-seen-p body-text), where STATUS-SEEN-P is true when a HEADERS frame
came on stream 1 and BODY-TEXT is the DATA of stream 1 up to END_STREAM.  NIL
when the reply did not come within TIMEOUT seconds."
  ;; Read the buffered stream itself. A socket readiness probe can miss a
  ;; second frame already buffered by the first read on Windows.
  (handler-case
      (with-open-stream (stream (io-socket:socket-connect "127.0.0.1" port
                                                          :connect-timeout timeout))
        (io-socket:with-io-deadline (timeout)
          (let ((headers-p nil)
                (body (make-string-output-stream)))
            (write-sequence (map '(vector (unsigned-byte 8)) #'char-code +h2c-preface+)
                            stream)
            (write-sequence (%h2-frame 4 0 0 #()) stream)
            (write-sequence (%h2-frame 1 #x05 1 headers) stream)
            (force-output stream)
            (loop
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
                      ((member type '(3 7)) (return nil))))))))
    (io-socket:io-timeout () nil)))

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

(defun %h2c-host-headers (path authority &rest hosts)
  "HPACK block of GET PATH over http with :authority AUTHORITY (or NIL: none)
and a host field for each of HOSTS."
  (apply #'concatenate '(vector (unsigned-byte 8))
         (vector #x82 #x86)
         (%hpack-literal 4 path)
         (if authority (%hpack-literal 1 authority) #())
         (loop for host in hosts
               collect (vector 0 4)
               collect (map 'vector #'char-code "host")
               collect (vector (length host))
               collect (map 'vector #'char-code host))))

(deftest h2-authority-is-the-host
  ;; #134, RFC 9113 8.3.1: :authority stands for Host; a Host naming another
  ;; server, or no name at all, is a malformed request.
  (%with-h2c (port)
    (flet ((ask (authority &rest hosts)
             (nth-value 1 (%h2c-exchange
                           port "/host"
                           :headers (apply #'%h2c-host-headers "/host" authority hosts))))
           (answer (name host)
             (format nil "name=~A port=~D host=~A" name port host)))
      (ok (equal (answer "attacker.example" "attacker.example:81")
                 (ask "attacker.example:81")))
      (ok (equal (answer "[::1]" "[::1]:") (ask "[::1]:")) "empty port (#83)")
      (ok (equal (answer "a.test" "a.test") (ask "a.test" "A.test:80"))
          "the same Host: case and the default port do not matter")
      (ok (equal (answer "a.test" "a.test") (ask nil "a.test"))
          "no :authority: the Host field")
      (loop for (authority . hosts) in '(("attacker.example" "localhost")
                                         ("localhost" "attacker.example")
                                         ("a.test:81" "a.test:82")
                                         ("a.test" "a.test" "b.test")
                                         (nil "a.test" "b.test")
                                         ("user@a.test")
                                         ("a b")
                                         ("")
                                         (nil))
            do (ok (equal "Bad Request" (apply #'ask authority hosts))
                   (format nil "400: ~S ~S" authority hosts))))))

(deftest h2-path-forms
  ;; #108: :path is origin-form (or * on OPTIONS); anything else is malformed.
  (%with-h2c (port)
    (ok (eql 0 (search "path=/path/" (nth-value 1 (%h2c-exchange port "/path/%F4%90%80%80"))))
        "an escape past U+10FFFF reaches the app (#116)")
    (loop for (path answer) in '(("/path/a%20b?x=%20?y" "path=/path/a b query=x=%20?y")
                                 ("/path/a%zz" "path=/path/a%zz query=NIL")
                                 ("/path/a?" "path=/path/a query=")
                                 ("/path/a://b/c" "path=/path/a://b/c query=NIL")
                                 ("http://a.test/path/x" "Bad Request")
                                 ("path" "Bad Request")
                                 ("/path/a#b" "Bad Request")
                                 ("/path/a b" "Bad Request"))
          do (let ((body (nth-value 1 (%h2c-exchange port path))))
               (ok (equal answer body) (format nil "~S: ~S" path body))))))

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
    (http-server-protocol/tests/raw:check-client-close port)
    (http-server-protocol/tests/raw:check-http-1.0-stream port)
    (http-server-protocol/tests/raw:check-server-name port)
    (http-server-protocol/tests/raw:check-bad-framing port)
    (http-server-protocol/tests/raw:check-head-has-no-body port)
    (http-server-protocol/tests/raw:check-bodyless-status port)
    (http-server-protocol/tests/raw:check-odd-requests port)))

(defun %h2c-raw (port function)
  "Call FUNCTION with the stream of an h2c connection after its preface."
  (let ((socket (usocket:socket-connect "127.0.0.1" port
                                        :element-type '(unsigned-byte 8) :timeout 5)))
    (unwind-protect
         (let ((stream (usocket:socket-stream socket)))
           (write-sequence (map '(vector (unsigned-byte 8)) #'char-code +h2c-preface+)
                           stream)
           (write-sequence (%h2-frame 4 0 0 #()) stream)
           (funcall function stream))
      (usocket:socket-close socket))))

(deftest h2-read-timeout
  ;; #62: a client that stops in the middle of a request body.
  (let ((server (http-server-protocol:serve
                 #'http-server-protocol/tests/raw:contract-app
                 :host "127.0.0.1" :port 0 :log (make-broadcast-stream)
                 :backend (make-http2-server-backend :read-timeout 0.4)))
        (post (concatenate '(vector (unsigned-byte 8)) (vector #x83 #x86)
                           (%hpack-literal 4 "/echo") (%hpack-literal 1 "localhost"))))
    (flet ((frame (stream &rest args)
             (write-sequence (apply #'%h2-frame args) stream)
             (force-output stream))
           (next (stream type)
             (handler-case (loop for frame = (%read-h2-frame stream)
                                 while frame
                                 when (= type (first frame)) return frame)
               (stream-error () nil))))
      (unwind-protect
           (let ((port (http-server-protocol:server-port server)))
             (testing "nothing more at all: the connection ends"
               (%h2c-raw port (lambda (stream)
                                (frame stream 1 #x04 1 post)
                                (frame stream 0 0 1 #(1 2 3))
                                (ok (null (next stream 1)) "no reply, end of input"))))
             (testing "another stream goes on: only the stalled one is reset"
               (%h2c-raw port (lambda (stream)
                                (frame stream 1 #x04 1 post)
                                (frame stream 1 #x04 3 post)
                                (loop repeat 6
                                      do (sleep 0.15) (frame stream 0 0 3 #(1)))
                                (let ((reset (next stream 3)))
                                  (ok (eql 1 (third reset)) "RST_STREAM on stream 1")
                                  (ok (equalp #(0 0 0 8) (fourth reset)) "CANCEL"))
                                (frame stream 0 1 3 #(1))
                                (ok (eql 3 (third (next stream 1))) "stream 3 is answered"))))
             (testing "HTTP/1.1 on the same port"
               (multiple-value-bind (text closed)
                   (http-server-protocol/tests/raw:raw-exchange
                    port (http-server-protocol/tests/raw:get-request "/ok") :timeout 3)
                 (ok (search "200" text))
                 (ok closed "an idle connection ends")))
             (ok (null (http-server-backend-http2::%waiting-connections server))
                 "nothing is kept"))
        (http-server-protocol:stop server)))))

(deftest h2-stalled-body-is-logged-without-the-query
  ;; #156: the line for a stalled stream names its target itself.
  (let* ((log (make-string-output-stream))
         (server (http-server-protocol:serve
                  #'http-server-protocol/tests/raw:contract-app
                  :host "127.0.0.1" :port 0 :log log
                  :backend (make-http2-server-backend :read-timeout 0.4)))
         (post (concatenate '(vector (unsigned-byte 8)) (vector #x83 #x86)
                            (%hpack-literal 4 "/echo?key=s3cr3t-query")
                            (%hpack-literal 1 "localhost"))))
    (unwind-protect
         (progn
           (%h2c-raw (http-server-protocol:server-port server)
                     (lambda (stream)
                       (flet ((frame (&rest args)
                                (write-sequence (apply #'%h2-frame args) stream)
                                (force-output stream)))
                         (frame 1 #x04 1 post)
                         (frame 1 #x04 3 post)
                         (loop repeat 6
                               do (sleep 0.15) (frame 0 0 3 #(1))))))
           (let ((text (http-server-protocol/tests/raw:wait-for-text
                        (lambda () (get-output-stream-string log)) "stream reset")))
             (ok (search "target=/echo" text) text)
             (ng (search "s3cr3t" text) text)))
      (http-server-protocol:stop server))))

(deftest h2c-listener-body-timeout-is-408
  (let* ((log (make-string-output-stream))
         (server (http-server-protocol:serve
                  #'http-server-protocol/tests/raw:contract-app
                  :host "127.0.0.1" :port 0 :log log
                  :backend (make-http2-server-backend :read-timeout 0.5))))
    (unwind-protect
         (let ((port (http-server-protocol:server-port server)))
           (http-server-protocol/tests/raw:check-body-timeout
            port (lambda () (get-output-stream-string log)))
           (http-server-protocol/tests/raw:check-bad-chunk
            port (lambda () (get-output-stream-string log))))
      (http-server-protocol:stop server))))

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
