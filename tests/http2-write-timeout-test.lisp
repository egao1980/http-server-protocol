(in-package #:http-server-backend-http2/tests)

;;; #153: a client that takes nothing of a reply does not hold its thread.

(defparameter +wide-window+
  (concatenate '(vector (unsigned-byte 8))
               ;; SETTINGS_INITIAL_WINDOW_SIZE and the connection's: 2^31-1
               (%h2-frame 4 0 0 #(0 4 #x7f #xff #xff #xff))
               (%h2-frame 8 0 0 #(#x7f #xff 0 0)))
  "Frames that leave only the sockets to hold the server back.")

(defun %serve-write-timeout (log &rest args)
  (lambda (app &optional (seconds 0.5))
    (apply #'http-server-protocol:serve app
           :host "127.0.0.1" :port 0 :log log
           :backend (make-http2-server-backend :write-timeout seconds)
           args)))

(defun %start-get (stream &optional (before #()))
  "BEFORE (frames), then GET / on stream 1."
  (write-sequence before stream)
  (write-sequence (%h2-frame 1 #x05 1 (%h2c-get-headers "/")) stream)
  (finish-output stream))

(defun %h2-tls (port function)
  "Call FUNCTION with the stream of an HTTP/2 connection over TLS."
  (let ((stream (io-socket:tls-connect "127.0.0.1" port :read-timeout 10 :verify nil
                                                        :alpn-protocols '("h2"))))
    (unwind-protect
         (progn
           (write-sequence (map '(vector (unsigned-byte 8)) #'char-code +h2c-preface+)
                           stream)
           (write-sequence (%h2-frame 4 0 0 #()) stream)
           (funcall function stream))
      (ignore-errors (close stream :abort t)))))

(defun %check-stalled-h2 (connect &rest serve-args)
  (let ((log (make-string-output-stream)))
    (http-server-protocol/tests/raw:call-with-stalled-app
     (apply #'%serve-write-timeout log serve-args)
     (lambda () (get-output-stream-string log))
     (lambda (port stalled)
       (funcall connect port (lambda (stream)
                               (%start-get stream +wide-window+)
                               (funcall stalled)))))))

(deftest h2c-write-timeout
  (%check-stalled-h2 #'%h2c-raw))

(deftest h2-write-timeout-over-tls
  (%check-stalled-h2 #'%h2-tls :ssl-cert (%pki "server.crt") :ssl-key (%pki "server.key")))

(deftest h2c-write-timeout-spares-a-slow-client
  (let* ((size (* 1024 1024))
         (body (make-array size :element-type '(unsigned-byte 8) :initial-element 120))
         (server (funcall (%serve-write-timeout (make-broadcast-stream))
                          (lambda (env)
                            (declare (ignore env))
                            (list 200 '(:content-type "text/plain") body)))))
    (unwind-protect
         (%h2c-raw (http-server-protocol:server-port server)
                   (lambda (stream)
                     (%start-get stream)
                     (ok (= size
                            (loop for (type flags nil payload) = (%read-h2-frame stream)
                                  while type
                                  when (= type 0)
                                    sum (length payload)
                                    and do (sleep 0.02)
                                           (when (plusp (length payload))
                                             (let ((credit (vector 0 0 (ash (length payload) -8)
                                                                   (logand 255 (length payload)))))
                                               (write-sequence (%h2-frame 8 0 0 credit) stream)
                                               (write-sequence (%h2-frame 8 0 1 credit) stream)
                                               (finish-output stream)))
                                  until (and (= type 0) (logtest 1 flags))))
                         "it gets the whole reply")))
      (http-server-protocol:stop server))))

(deftest h2c-listener-http1-write-timeout
  (let ((log (make-string-output-stream)))
    (http-server-protocol/tests/raw:check-write-timeout
     (%serve-write-timeout log) (lambda () (get-output-stream-string log)))))
