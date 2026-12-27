(in-package #:http-server-backend-http2/tests)

;;; #157: a reply waits for the client's flow-control window (RFC 9113 6.9).

(defun %credit (stream id octets)
  "WINDOW_UPDATE of OCTETS on stream ID; 0 is the connection."
  (write-sequence (%h2-frame 8 0 id (vector 0 (ldb (byte 8 16) octets)
                                            (ldb (byte 8 8) octets) (ldb (byte 8 0) octets)))
                  stream))

(defun %request (stream id path &optional (before #()))
  (write-sequence before stream)
  (write-sequence (%h2-frame 1 #x05 id (%h2c-get-headers path)) stream)
  (finish-output stream))

(defun %read-replies (stream &key (credit t) (streams 1) until)
  "Read frames until STREAMS replies have ended, UNTIL (called with the octets so
far) is true or the input ends.  CREDIT: give the octets of each DATA frame back.
Returns an alist of stream id -> body octets, latest stream first, and the ids of
the replies that ended, in order."
  (let ((sizes '()) (ended '()))
    (loop for (type flags id payload) = (%read-h2-frame stream)
          while type
          when (= type 0)
            do (let ((entry (or (assoc id sizes) (first (push (cons id 0) sizes))))
                     (octets (length payload)))
                 (incf (cdr entry) octets)
                 (when (and credit (plusp octets))
                   (%credit stream 0 octets)
                   (%credit stream id octets)
                   (finish-output stream)))
          when (and (<= type 1) (logtest 1 flags))
            do (push id ended)
          until (or (= (length ended) streams)
                    (and until (funcall until (reduce #'+ sizes :key #'cdr)))))
    (values sizes (reverse ended))))

(defun %call-with-window-server (function app &key tls (write-timeout 10)
                                                (max-concurrent-streams 100))
  "Call FUNCTION with the port of a server of APP and a function that gives its log."
  (let* ((log (make-string-output-stream))
         (server (apply #'http-server-protocol:serve app
                        :host "127.0.0.1" :port 0 :log log
                        :backend (make-http2-server-backend
                                  :write-timeout write-timeout
                                  :max-concurrent-streams max-concurrent-streams)
                        (when tls
                          (list :ssl-cert (%pki "server.crt") :ssl-key (%pki "server.key"))))))
    (unwind-protect
         (funcall function (http-server-protocol:server-port server)
                  (lambda () (get-output-stream-string log)))
      (http-server-protocol:stop server))))

(defun %soon (function)
  "True once FUNCTION is, within 2 s: the log line comes before the app's unwind."
  (loop repeat 100
        thereis (funcall function)
        do (sleep 0.02)))

(defun %pieces (count &optional (shape :stream) (left (constantly nil)))
  (http-server-protocol/tests/raw:piece-app shape count left))

(deftest h2-large-reply-to-a-default-window
  ;; 4 MiB to a client that starts with 65535 octets and credits each frame.
  (dolist (shape '(:stream :list))
    (dolist (tls '(nil t))
      (%call-with-window-server
       (lambda (port log)
         (funcall (if tls #'%h2-tls #'%h2c-raw) port
                  (lambda (stream)
                    (%request stream 1 "/")
                    (ok (equal (list (cons 1 (* 64 65536))) (%read-replies stream))
                        (format nil "~(~a~), ~:[cleartext~;TLS~]: the whole reply" shape tls))))
         (ok (zerop (http-server-protocol/tests/raw:count-of "app error" (funcall log)))))
       (%pieces 64 shape) :tls tls))))

(deftest h2-reply-to-a-small-window
  ;; SETTINGS_INITIAL_WINDOW_SIZE 1000: less than one frame.
  (%call-with-window-server
   (lambda (port log)
     (declare (ignore log))
     (%h2c-raw port (lambda (stream)
                      (%request stream 1 "/" (%h2-frame 4 0 0 #(0 4 0 0 3 #xe8)))
                      (ok (equal '((1 . 65536)) (%read-replies stream))))))
   (%pieces 1)))

(deftest h2-no-tiny-frames
  ;; A window that is no whole number of frames: what is left over goes out with
  ;; the next octets.  Alone, its credit made a tiny frame of every later one, and
  ;; a slow client ran into the write timeout.
  (%call-with-window-server
   (lambda (port log)
     (declare (ignore log))
     (%h2c-raw port
               (lambda (stream)
                 (%request stream 1 "/")
                 (let ((frames 0))
                   (%read-replies stream :until (lambda (n)
                                                  (declare (ignore n))
                                                  (incf frames)
                                                  nil))
                   (ok (<= frames 70) (format nil "~D frames for 64 pieces" frames))))))
   (lambda (env)
     (declare (ignore env))
     (list 200 '() (make-array (* 1024 1024) :element-type '(unsigned-byte 8)
                                             :initial-element 120)))))

(deftest h2-window-never-opened
  (dolist (tls '(nil t))
    (let ((left nil))
      (%call-with-window-server
       (lambda (port log)
         (funcall (if tls #'%h2-tls #'%h2c-raw) port
                  (lambda (stream)
                    (%request stream 1 "/")
                    (ok (equal '((1 . 65535))
                               (handler-case (%read-replies stream :credit nil :until (lambda (n) (= n 65535)))
                                 (stream-error () nil)))
                        "the window's worth")
                    (let ((text (http-server-protocol/tests/raw:wait-for-text
                                 log "connection closed" 5)))
                      (ok (= 1 (http-server-protocol/tests/raw:count-of "connection closed" text)))
                      (ok (zerop (http-server-protocol/tests/raw:count-of "app error" text)))
                      (ok (%soon (lambda () left)) "the app's write ended")))))
       ;; 128 KiB: less than http2 would keep in memory.
       (%pieces 2 :stream (lambda () (setf left t)))
       :tls tls :write-timeout 0.5))))

(deftest h2-reset-while-waiting
  ;; The client no longer wants the reply; the connection goes on.
  (let ((left nil))
    (%call-with-window-server
     (lambda (port log)
       (%h2c-raw port
                 (lambda (stream)
                   (%request stream 1 "/")
                   (%read-replies stream :credit nil :until (lambda (n) (= n 65535)))
                   (%credit stream 0 65535)
                   (%request stream 3 "/" (%h2-frame 3 0 1 #(0 0 0 8)))
                   (ok (equal '((3 . 131072)) (%read-replies stream)) "the next reply is whole")
                   (ok (eql 2 left) "the app's writes ended both times")))
       (ok (zerop (http-server-protocol/tests/raw:count-of "app error" (funcall log)))))
     (%pieces 2 :stream (lambda () (setf left (1+ (or left 0))))))))

(deftest h2-stream-error-closes-the-stream-only
  ;; #165: RST_STREAM with any code, or a WINDOW_UPDATE of 0, in a request.
  (dolist (frame (list (%h2-frame 3 0 1 #(0 0 0 2)) (%h2-frame 3 0 1 #(0 0 0 0))
                       (%h2-frame 8 0 1 #(0 0 0 0))))
    (%call-with-window-server
     (lambda (port log)
       (declare (ignore log))
       (%h2c-raw port
                 (lambda (stream)
                   (write-sequence (%h2-frame 1 #x04 1 (%h2c-get-headers "/")) stream)
                   (%request stream 3 "/" frame)
                   (ok (equal '((3 . 65536)) (%read-replies stream))
                       "the next request is answered"))))
     (%pieces 1))))

(deftest h2-stream-limit
  ;; #167: one open request more than the limit is refused; the others go on.
  (let ((post (concatenate '(vector (unsigned-byte 8)) (vector #x83 #x86)
                           (%hpack-literal 4 "/echo") (%hpack-literal 1 "localhost"))))
    (%call-with-window-server
     (lambda (port log)
       (declare (ignore log))
       (%h2c-raw port
                 (lambda (stream)
                   (write-sequence (%h2-frame 1 #x04 1 post) stream)
                   (write-sequence (%h2-frame 1 #x04 3 post) stream)
                   (%request stream 5 "/")
                   (ok (equalp '(5 #(0 0 0 7))
                               (loop for (type nil id payload) = (%read-h2-frame stream)
                                     while type
                                     when (= type 3) return (list id payload)))
                       "REFUSED_STREAM")
                   (write-sequence (%h2-frame 0 #x01 1 #(1)) stream)
                   (write-sequence (%h2-frame 0 #x01 3 #(1)) stream)
                   (finish-output stream)
                   (ok (equal '(1 3) (nth-value 1 (%read-replies stream :streams 2)))
                       "both are answered")
                   (%request stream 7 "/")
                   (ok (equal '((7 . 65536)) (%read-replies stream))
                       "their places are free again"))))
     (%pieces 1) :max-concurrent-streams 2))
  (ok (signals (make-http2-server-backend :max-concurrent-streams 0) 'type-error)))

(deftest h2-request-while-another-waits
  ;; It is answered after the reply that waits, not inside it.
  (let ((running 0) (nested nil) (pieces (%pieces 2)))
    (%call-with-window-server
     (lambda (port log)
       (declare (ignore log))
       (%h2c-raw port
                 (lambda (stream)
                   (%request stream 1 "/")
                   (%read-replies stream :credit nil :until (lambda (n) (= n 65535)))
                   (%request stream 3 "/")
                   (%request stream 5 "/")
                   ;; RFC 7540 lets a client reset a request nobody has answered.
                   (write-sequence (%h2-frame 3 0 5 #(0 0 0 8)) stream)
                   (%credit stream 0 65535)
                   (%credit stream 1 65535)
                   (finish-output stream)
                   (multiple-value-bind (sizes ended) (%read-replies stream :streams 2)
                     (ok (equal '((3 . 131072) (1 . 65537)) sizes))
                     (ok (equal '(1 3) ended)))))
       (ok (not nested) "one app call at a time"))
     (lambda (env)
       (let ((reply (funcall pieces env)))
         (lambda (responder)
           (when (plusp running) (setf nested t))
           (incf running)
           (unwind-protect (funcall reply responder)
             (decf running))))))))

(deftest h2-hang-up-while-waiting
  (let ((left nil))
    (%call-with-window-server
     (lambda (port log)
       (%h2c-raw port (lambda (stream)
                        (%request stream 1 "/")
                        (%read-replies stream :credit nil :until (lambda (n) (= n 65535)))))
       (let ((text (http-server-protocol/tests/raw:wait-for-text log "connection closed" 5)))
         (ok (= 1 (http-server-protocol/tests/raw:count-of "connection closed" text)))
         (ok (zerop (http-server-protocol/tests/raw:count-of "app error" text)))
         (ok (%soon (lambda () left)) "the app's write ended")))
     (%pieces 2 :stream (lambda () (setf left t))))))

(deftest h2-upload-over-the-limit-while-another-waits
  ;; Its 413 is sent after the reply that waits.
  (let ((post (concatenate '(vector (unsigned-byte 8)) (vector #x83 #x86)
                           (%hpack-literal 4 "/echo") (%hpack-literal 1 "localhost")
                           ;; content-length (static 28)
                           (vector #x0f 13 8) (map 'vector #'char-code "99999999"))))
    (%call-with-window-server
     (lambda (port log)
       (%h2c-raw port
                 (lambda (stream)
                   (%request stream 1 "/")
                   (%read-replies stream :credit nil :until (lambda (n) (= n 65535)))
                   (write-sequence (%h2-frame 1 #x04 3 post) stream)
                   (%credit stream 0 65535)
                   (%credit stream 1 65535)
                   (finish-output stream)
                   (multiple-value-bind (sizes ended) (%read-replies stream :streams 2)
                     (ok (equal (list (cons 3 (length "Payload Too Large")) '(1 . 65537)) sizes))
                     (ok (equal '(1 3) ended)))))
       (let ((text (funcall log)))
         (ok (= 1 (http-server-protocol/tests/raw:count-of "413" text)) text)))
     (%pieces 2))))
