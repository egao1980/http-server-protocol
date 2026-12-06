;;;; Raw HTTP/1.1 loopback client shared by the backend test suites.
;;;; Sees the bytes on the wire: last chunk, short body, closed connection.

(defpackage #:http-server-protocol/tests/raw
  (:use #:cl)
  (:export #:free-port #:raw-exchange #:get-request #:+last-chunk+ #:count-of
           #:header-end #:contract-app
           #:check-streaming-ok #:check-late-abort #:check-early-500
           #:check-empty-503 #:burst #:status-line))

(in-package #:http-server-protocol/tests/raw)

(defun free-port ()
  "Ask the OS for an ephemeral port."
  (let* ((sock (usocket:socket-listen "127.0.0.1" 0 :reuseaddress t))
         (port (usocket:get-local-port sock)))
    (usocket:socket-close sock)
    port))

(defun %octets->string (octets)
  (map 'string #'code-char octets))

(defun raw-exchange (port request &key (timeout 5) until)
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

(defun get-request (path &key close)
  (let ((crlf (format nil "~c~c" #\return #\linefeed)))
    (concatenate 'string "GET " path " HTTP/1.1" crlf
                 "Host: 127.0.0.1" crlf
                 (if close (concatenate 'string "Connection: close" crlf) "")
                 crlf)))

(defparameter +last-chunk+
  (format nil "~c~c0~c~c~c~c" #\return #\linefeed
          #\return #\linefeed #\return #\linefeed)
  "CRLF ending the previous chunk, then the 0-length chunk.")

(defun count-of (needle haystack)
  (loop with n = 0
        for start = 0 then (+ pos (length needle))
        for pos = (search needle haystack :start2 start)
        while pos do (incf n)
        finally (return n)))

(defun header-end (text)
  "Index just past the CRLFCRLF ending the head, or NIL."
  (let* ((sep (format nil "~c~c~c~c" #\return #\linefeed #\return #\linefeed))
         (pos (search sep text)))
    (and pos (+ pos 4))))
;;; The response-error contract (README "Response errors"), backend-neutral.

(defun contract-app (env)
  "Clack app exercising the contract, by path:
/ok          head, two chunks, clean close
/late        head, one chunk, then an error
/bad-chunk   head, one chunk, then a non-sequence chunk (42)
/bad-vector  head, one chunk, then a simple-vector chunk
/early       error before the head
/bad-list    list body with a non-string element (fails before the head)
/empty-503   explicit 503, empty body"
  (let ((path (getf env :path-info)))
    (cond
      ((string= path "/empty-503")
       '(503 (:retry-after "1") ()))
      ((string= path "/bad-list")
       '(200 (:content-type "text/plain") ("ok" 42)))
      ((string= path "/early")
       (lambda (responder)
         (declare (ignore responder))
         (error "boom before the head")))
      (t
       (lambda (responder)
         (let ((w (funcall responder '(200 (:content-type "text/plain")))))
           (funcall w "partial ")
           (cond
             ((string= path "/late") (error "boom after the head"))
             ((string= path "/bad-chunk") (funcall w 42))
             ((string= path "/bad-vector") (funcall w (vector 1 2 3))))
           (funcall w "done" :close t)))))))

(defun check-streaming-ok (port)
  (let ((text (raw-exchange port (get-request "/ok")
                            :until (lambda (s) (search +last-chunk+ s)))))
    (rove:ok (eql 0 (search "HTTP/1.1 200" text)))
    (rove:ok (search "partial " text))
    (rove:ok (search "done" text))
    (rove:ok (search +last-chunk+ text) "complete body ends with the 0-length chunk")))

(defun check-late-abort (port path)
  "Keep-alive request to PATH: only an abort closes the connection."
  (multiple-value-bind (text closed-p) (raw-exchange port (get-request path))
    (rove:ok (eql 0 (search "HTTP/1.1 200" text)) "head was already out")
    (rove:ok (search "partial " text) "data before the failure is delivered")
    (rove:ok (not (search +last-chunk+ text)) "no terminating 0-length chunk")
    (rove:ok closed-p "server closes the connection")
    (rove:ok (= 1 (count-of "HTTP/1.1" text)) "no second status line")))

(defun check-early-500 (port path)
  "A 500 with a text/plain \"Internal Server Error\" body, like every backend."
  (let* ((text (raw-exchange port (get-request path :close t)))
         (body-start (header-end text)))
    (rove:ok (eql 0 (search "HTTP/1.1 500" text)) (format nil "~A: 500" path))
    (rove:ok (= 1 (count-of "HTTP/1.1" text)) "one status line")
    (rove:ok (search "content-type: text/plain" (string-downcase text))
             "text/plain")
    (rove:ok (and body-start (search "Internal Server Error" text :start2 body-start))
             "body says Internal Server Error")))

(defun check-empty-503 (port)
  (let* ((text (raw-exchange port (get-request "/empty-503" :close t)))
         (body-start (header-end text)))
    (rove:ok (eql 0 (search "HTTP/1.1 503" text)))
    (rove:ok (search "Retry-After: 1" text))
    (rove:ok (search "Content-Length: 0" text))
    (rove:ok body-start)
    (rove:ok (and body-start (= (length text) body-start))
             "body stays empty (no error page)")))

(defun status-line (socket timeout)
  "First 12 bytes of the reply on SOCKET, or NIL (reset, closed, timeout)."
  (handler-case
      (when (usocket:wait-for-input socket :timeout timeout :ready-only t)
        (let ((stream (usocket:socket-stream socket))
              (out (make-string 12)))
          (dotimes (i 12 out)
            (let ((byte (read-byte stream nil nil)))
              (unless byte (return nil))
              (setf (char out i) (code-char byte))))))
    (error () nil)))

(defun burst (port n &key (path "/ok") (timeout 10))
  "Open N connections at once, then send one request on each.
Returns (values answered-200 failed-connects statuses)."
  (let ((sockets '())
        (failed 0))
    (unwind-protect
         (progn
           (dotimes (i n)
             (handler-case
                 (push (usocket:socket-connect "127.0.0.1" port
                                               :element-type '(unsigned-byte 8)
                                               :timeout 5)
                       sockets)
               (error () (incf failed))))
           (setf sockets (nreverse sockets))
           (let ((request (map '(vector (unsigned-byte 8)) #'char-code
                               (get-request path :close t))))
             (dolist (s sockets)
               (handler-case
                   (progn (write-sequence request (usocket:socket-stream s))
                          (finish-output (usocket:socket-stream s)))
                 (error () nil))))
           (let ((statuses (mapcar (lambda (s) (status-line s timeout)) sockets)))
             (values (count "HTTP/1.1 200" statuses :test #'equal)
                     failed
                     statuses)))
      (dolist (s sockets) (ignore-errors (usocket:socket-close s))))))
