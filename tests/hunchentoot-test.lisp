(in-package #:http-server-protocol/tests)

;;; Hunchentoot backend: late body failures and empty bodies (#16).
;;; Raw loopback socket so we see the bytes on the wire.

(defun %octets->string (octets)
  (map 'string #'code-char octets))

(defun %raw-exchange (port request &key (timeout 5) until)
  "Send REQUEST (a string) on a fresh connection to PORT and read the reply.
Stops at EOF, at TIMEOUT seconds, or when UNTIL (a function of the text
so far) is true.  Returns (values text closed-p).
Blocking reads in a thread: WAIT-FOR-INPUT misses buffered bytes on Windows."
  (let* ((sock (usocket:socket-connect "127.0.0.1" port
                                       :element-type '(unsigned-byte 8)
                                       :timeout timeout))
         (stream (usocket:socket-stream sock))
         (lock (bt2:make-lock))
         (out (make-array 0 :element-type '(unsigned-byte 8)
                            :adjustable t :fill-pointer 0))
         (closed-p nil)
         (deadline (+ (get-internal-real-time)
                      (* timeout internal-time-units-per-second))))
    (flet ((text () (bt2:with-lock-held (lock) (%octets->string out))))
      (unwind-protect
           (progn
             (write-sequence (map '(vector (unsigned-byte 8)) #'char-code request)
                             stream)
             (finish-output stream)
             (let ((reader
                     (bt2:make-thread
                      (lambda ()
                        (loop for byte = (handler-case (read-byte stream nil :eof)
                                           (error () :eof))
                              until (eq byte :eof)
                              do (bt2:with-lock-held (lock)
                                   (vector-push-extend byte out))
                              finally (setf closed-p t)))
                      :name "raw-exchange reader")))
               (loop while (and (bt2:thread-alive-p reader)
                                (< (get-internal-real-time) deadline)
                                (not (and until (funcall until (text)))))
                     do (sleep 0.02))
               (values (text) closed-p)))
        (ignore-errors (usocket:socket-close sock))))))

(defun %get-request (path &key close)
  (let ((crlf (format nil "~c~c" #\return #\linefeed)))
    (concatenate 'string "GET " path " HTTP/1.1" crlf
                 "Host: 127.0.0.1" crlf
                 (if close (concatenate 'string "Connection: close" crlf) "")
                 crlf)))

(defparameter +last-chunk+
  (format nil "~c~c0~c~c~c~c" #\return #\linefeed
          #\return #\linefeed #\return #\linefeed)
  "CRLF ending the previous chunk, then the 0-length chunk.")

(defun %count-of (needle haystack)
  (loop with n = 0
        for start = 0 then (+ pos (length needle))
        for pos = (search needle haystack :start2 start)
        while pos do (incf n)
        finally (return n)))

(defun %streaming-app (env)
  "/late: head + one chunk, then an error.  /early: error before the head.
/ok: two chunks and a clean close.  /empty-503: explicit 503, empty body."
  (let ((path (getf env :path-info)))
    (cond
      ((string= path "/empty-503")
       '(503 (:retry-after "1") ()))
      ((string= path "/early")
       (lambda (responder)
         (declare (ignore responder))
         (error "boom before the head")))
      (t
       (lambda (responder)
         (let ((w (funcall responder '(200 (:content-type "text/plain")))))
           (funcall w "partial ")
           (when (string= path "/late")
             (error "boom after the head"))
           (funcall w "done" :close t)))))))

(defmacro %with-streaming-server ((port log) &body body)
  `(let* ((,port (%free-port))
          (,log (make-string-output-stream))
          (server (srv:serve #'%streaming-app :host "127.0.0.1" :port ,port)))
     (declare (ignorable ,log))
     (unwind-protect
          (progn
            (setf (hunchentoot:acceptor-message-log-destination
                   (http-server-backend-hunchentoot::%acceptor server))
                  ,log)
            (sleep 0.1)
            ,@body)
       (srv:stop server))))

(deftest streaming-ok-ends-with-last-chunk
  (%with-streaming-server (port log)
    (let ((text (%raw-exchange port (%get-request "/ok")
                               :until (lambda (s) (search +last-chunk+ s)))))
      (ok (eql 0 (search "HTTP/1.1 200" text)))
      (ok (search "partial " text))
      (ok (search "done" text))
      (ok (search +last-chunk+ text) "complete body ends with the 0-length chunk"))))

(deftest late-body-failure-aborts-connection
  (%with-streaming-server (port log)
    ;; keep-alive request: only an abort closes the connection
    (multiple-value-bind (text closed-p)
        (%raw-exchange port (%get-request "/late"))
      (ok (eql 0 (search "HTTP/1.1 200" text)) "head was already out")
      (ok (search "partial " text) "data before the failure is delivered")
      (ok (not (search +last-chunk+ text)) "no terminating 0-length chunk")
      (ok closed-p "server closes the connection")
      (ok (= 1 (%count-of "HTTP/1.1" text)) "no second status line"))
    (sleep 0.1)
    (let ((logged (get-output-stream-string log)))
      (ok (= 1 (%count-of "boom after the head" logged)) "error logged once")
      (ok (not (search "is not of type" logged)) "no write-to-NIL noise"))))

(deftest early-body-failure-is-500
  (%with-streaming-server (port log)
    (let ((text (%raw-exchange port (%get-request "/early" :close t))))
      (ok (eql 0 (search "HTTP/1.1 500" text)))
      (ok (= 1 (%count-of "HTTP/1.1" text))))))

(deftest empty-503-keeps-empty-body
  (%with-streaming-server (port log)
    (let* ((text (%raw-exchange port (%get-request "/empty-503" :close t)))
           (sep (format nil "~c~c~c~c" #\return #\linefeed #\return #\linefeed))
           (body-start (search sep text)))
      (ok (eql 0 (search "HTTP/1.1 503" text)))
      (ok (search "Retry-After: 1" text))
      (ok (search "Content-Length: 0" text))
      (ok body-start)
      (ok (and body-start (= (length text) (+ body-start 4)))
          "body stays empty (no Hunchentoot error page)"))))
