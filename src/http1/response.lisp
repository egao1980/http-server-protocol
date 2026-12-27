(in-package #:http-server-http1)

;;; Clack response -> HTTP/1.1 wire through http-protocol (README "Response
;;; errors", #19).  No socket, task or loop code here: the file can move
;;; into http-server-protocol as it is.

(defparameter +internal-error+
  '(500 (:content-type "text/plain") ("Internal Server Error"))
  "The 500 every backend sends for an app error before the head.")

(defstruct (exchange (:constructor make-exchange (stream version method close log connection-error)))
  "One request's response on a connection."
  (stream nil :read-only t)             ; binary output stream of the connection
  (version nil :read-only t)            ; the request's :HTTP/1.0 or :HTTP/1.1
  (method nil :read-only t)             ; the request method, a string
  (close nil)                           ; true: Connection: close, then close
  (log nil :read-only t)                ; function of (condition late refused-status)
  (connection-error nil :read-only t)
  (head-sent nil)
  (status nil)                          ; the status sent, once the head is out
  (body nil)                            ; streamed body stream, or NIL
  (finished nil)
  (aborted nil)
  (peer-error nil))

(defun %header-name (name)
  (if (symbolp name)
      (string-capitalize (symbol-name name))
      (string name)))

(defun %response-headers (exchange plist)
  "Clack header PLIST as WRITE-RESPONSE-HEAD's alist.  The backend owns the
framing fields: Content-Length, Transfer-Encoding and Connection are left
out; the app's Connection: close closes EXCHANGE."
  (let ((fields '()))
    (loop for (name value) on plist by #'cddr
          for string = (%header-name name)
          do (cond ((string-equal string "connection")
                    (when (srv:connection-close-p value)
                      (setf (exchange-close exchange) t)))
                   ((or (null value)
                        (string-equal string "content-length")
                        (string-equal string "transfer-encoding")))
                   (t (push (cons string value) fields))))
    (nreverse fields)))

(defun %no-body-p (exchange status)
  (or (string= (exchange-method exchange) "HEAD")
      (<= 100 status 199) (= status 204) (= status 304)))

(defun %check-status (status)
  (unless (typep status '(integer 100 999))
    (error 'type-error :datum status :expected-type '(integer 100 999))))

(defun %chunk-octets (chunk)
  (if (typep chunk '(or string (vector (unsigned-byte 8))))
      (hp:coerce-to-octets chunk)
      (error 'type-error :datum chunk
                         :expected-type '(or string (vector (unsigned-byte 8))))))

(defun %on-wire (exchange thunk)
  "Call THUNK, a write to the client.  A connection error in it is the
peer's (#98): noted in EXCHANGE so %RESPOND does not log it as the app's."
  (handler-bind ((error (lambda (e)
                          (when (typep e (exchange-connection-error exchange))
                            (setf (exchange-peer-error exchange) e)))))
    (funcall thunk)))

(defun %write-head (exchange status fields)
  "Status line and FIELDS, plus one Connection: close when EXCHANGE closes."
  (hp:write-response-head (exchange-stream exchange) status
                          (if (exchange-close exchange)
                              (append fields '(("Connection" . "close")))
                              fields))
  (setf (exchange-head-sent exchange) t
        (exchange-status exchange) status))

(defun %length-field (exchange status headers length)
  "The Content-Length field, as an alist, for a body of LENGTH octets and the app's
HEADERS.  None on 1xx and 204.  A 304 says what the 200 would have had, so only
the app's own (#160, RFC 9110 8.6); HEAD prefers that one (#107)."
  (let ((value (cond ((or (<= 100 status 199) (= status 204)) nil)
                     ((= status 304) (%app-content-length headers))
                     ((string= (exchange-method exchange) "HEAD")
                      (or (%app-content-length headers) length))
                     (t length))))
    (and value (list (cons "Content-Length" value)))))

(defun %send-file (exchange status headers fields path)
  (let ((stream (exchange-stream exchange)))
    (with-open-file (in path :element-type '(unsigned-byte 8))
      (%write-head exchange status
                   (append fields (%length-field exchange status headers (file-length in))))
      (unless (%no-body-p exchange status)
        (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8))))
          (loop for n = (read-sequence buffer in)
                while (plusp n)
                do (write-sequence buffer stream :end n)))))))

(defun %app-content-length (plist)
  "The app's Content-Length in header PLIST: an integer, a string of digits
as its integer, or NIL.  Another value is an app error before the head."
  (let ((value (loop for (name value) on plist by #'cddr
                     when (string-equal (%header-name name) "content-length")
                       return value)))
    (etypecase value
      (null nil)
      ((integer 0) value)
      (string (if (and (plusp (length value)) (every #'digit-char-p value))
                  (parse-integer value)
                  (error 'type-error :datum value :expected-type '(integer 0)))))))

(defun %send-list (exchange response)
  "Send RESPONSE, (status headers body), with a Content-Length.  A bad
status or body element fails before any octet is written."
  (destructuring-bind (status &optional headers body) response
    (%check-status status)
    (let ((stream (exchange-stream exchange))
          (fields (%response-headers exchange headers)))
      (if (pathnamep body)
          (%send-file exchange status headers fields body)
          (let ((chunks (if (listp body)
                            (mapcar #'%chunk-octets body)
                            (list (%chunk-octets body)))))
            (%write-head exchange status
                         (append fields
                                 (%length-field exchange status headers
                                                (reduce #'+ chunks :key #'length))))
            (unless (%no-body-p exchange status)
              (dolist (chunk chunks)
                (write-sequence chunk stream)))))
      (finish-output stream)
      (setf (exchange-finished exchange) t))))

(defun %finish (exchange)
  "End a streamed body (the last chunk).  Idempotent."
  (unless (exchange-finished exchange)
    (setf (exchange-finished exchange) t)
    (let ((body (exchange-body exchange)))
      (when (and body (not (eq body (exchange-stream exchange))))
        (close body)))
    (finish-output (exchange-stream exchange))))

(defun %abort (exchange)
  "End a streamed body without its last chunk; the connection closes."
  (setf (exchange-finished exchange) t
        (exchange-aborted exchange) t
        (exchange-close exchange) t)
  (let ((body (exchange-body exchange)))
    (when (and body (not (eq body (exchange-stream exchange))))
      (close body :abort t))))

(defun %write-chunk (exchange data start end close)
  (unless (typep data '(or null string (vector (unsigned-byte 8))))
    (error 'type-error :datum data
                       :expected-type '(or null string (vector (unsigned-byte 8)))))
  (unless (exchange-finished exchange)
    (let ((body (exchange-body exchange)))
      (when (and body data)
        (let ((octets (hp:coerce-to-octets
                       (if (or (/= start 0) end) (subseq data start end) data))))
          (when (plusp (length octets))
            (write-sequence octets body)
            (finish-output body)))))
    (when close
      (%finish exchange)))
  nil)

(defun %start-response (exchange head)
  "The responder of a delayed response.  HEAD (status headers) starts a
streamed body and returns its writer; (status headers body) is sent whole."
  (when (exchange-head-sent exchange)
    (error "The response head was already sent."))
  (when (cddr head)
    (%send-list exchange head)
    (return-from %start-response nil))
  (destructuring-bind (status &optional headers) head
    (%check-status status)
    (let* ((stream (exchange-stream exchange))
           (fields (%response-headers exchange headers))
           (no-body (%no-body-p exchange status))
           (chunked (and (not no-body) (eq (exchange-version exchange) :http/1.1))))
      ;; HTTP/1.0: the body ends when the connection closes.
      (unless (or no-body chunked)
        (setf (exchange-close exchange) t))
      (%write-head exchange status
                   (if chunked
                       (append fields '(("Transfer-Encoding" . "chunked")))
                       fields))
      (finish-output stream)
      (setf (exchange-body exchange)
            (cond (no-body nil)
                  (chunked (hp:make-chunked-output-stream stream))
                  (t stream)))
      (lambda (data &key (start 0) end close &allow-other-keys)
        (%on-wire exchange (lambda () (%write-chunk exchange data start end close)))))))

(defun %fail (exchange condition status)
  "After the head: log once and abort.  Before it: STATUS, logged as an app error
(500) or a refused request (#163)."
  (let ((log (exchange-log exchange)))
    (cond ((exchange-head-sent exchange)
           (funcall log condition t nil)
           (%abort exchange))
          ((= status 500)
           (funcall log condition nil nil)
           (%send-list exchange +internal-error+))
          (t
           (funcall log condition nil status)
           (setf (exchange-close exchange) t)
           (%send-list exchange (list status '(:content-type "text/plain") '()))))))

(defun %respond (exchange app env)
  "Call APP with ENV and send its response on EXCHANGE.  An error before the
head sends one error response; an error after it aborts the connection.  A
peer that went away is no app error: it ends the connection (#98)."
  (handler-case
      (let ((response (funcall app env)))
        (cond ((functionp response)
               (funcall response
                        (lambda (head)
                          (%on-wire exchange (lambda () (%start-response exchange head)))))
               (unless (exchange-head-sent exchange)
                 (error "The delayed response returned without a head."))
               (%on-wire exchange (lambda () (%finish exchange))))
              (t (%on-wire exchange (lambda () (%send-list exchange response))))))
    ;; A bad request body the app read: its status (400), then close.
    (hp:http-request-error (e)
      (%fail exchange e (hp:request-error-status e)))
    ;; The client stopped in the middle of it (#132).
    (srv:request-body-timeout (e)
      (%fail exchange e (srv:request-body-error-status e)))
    (error (e)
      (if (eq e (exchange-peer-error exchange))
          (progn (setf (exchange-close exchange) t)
            (error e))
          (%fail exchange e 500)))))
