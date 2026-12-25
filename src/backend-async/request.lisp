(in-package #:http-server-backend-async)

;;; Request head (from http-protocol's READ-REQUEST-HEAD) -> Clack env, and
;;; the unread-body rule.  No socket, task or loop code here.

(defvar *unread-body-limit* (* 16 1024 1024)
  "Unread request body octets read and dropped to keep a connection open.")

(defparameter +methods+
  '("GET" "HEAD" "POST" "PUT" "DELETE" "PATCH" "OPTIONS" "CONNECT" "TRACE")
  "Methods the env names (keywords); any other gets 501 and is not interned.")

(defun %method-keyword (method)
  (let ((known (find method +methods+ :test #'string=)))
    (and known (intern known :keyword))))

(defun %header (headers name)
  (cdr (assoc name headers :test #'string=)))

(defun %repeated-content-length-p (headers)
  "More than one Content-Length field.  REQUEST-BODY-FRAMING accepts
identical repeats; this backend refuses them like the others (#63, #57)."
  (> (count "content-length" headers :key #'car :test #'string=) 1))

(defun %client-close-p (version headers)
  "The client asked for the connection to end after this exchange."
  (or (eq version :http/1.0)
      (loop for (name . value) in headers
            thereis (and (string= name "connection") (%close-token-p value)))))

(defun %expects-continue-p (version headers)
  (let ((value (%header headers "expect")))
    (and (eq version :http/1.1) value
         (string-equal (string-trim " 	" value) "100-continue"))))

(defun %headers-table (headers)
  "HEADERS (lower-case names) as Clack's :HEADERS table; repeats joined."
  (let ((table (make-hash-table :test 'equal)))
    (loop for (name . value) in headers
          do (multiple-value-bind (old found) (gethash name table)
               (setf (gethash name table)
                     (if found (concatenate 'string old ", " value) value))))
    table))

(defun %target-path (target)
  "The path of TARGET: origin-form as is; absolute-form from its path."
  (let ((scheme-end (and (not (eql 0 (position #\/ target)))
                         (search "://" target))))
    (if scheme-end
        (let ((slash (position #\/ target :start (+ scheme-end 3))))
          (if slash (subseq target slash) "/"))
        target)))

(defun %host-name (host)
  "The Host field without its port."
  (cond ((or (null host) (zerop (length host))) nil)
        ((char= (char host 0) #\[)
         (subseq host 0 (1+ (or (position #\] host) (1- (length host))))))
        (t (subseq host 0 (position #\: host)))))

(defun %make-env (&key method target version headers body length scheme
                    server-name server-port remote-addr remote-port extra)
  "The Clack env of one request.  EXTRA (a plist) comes last."
  (let* ((path (%target-path target))
         (query (position #\? path)))
    (list* :request-method method
           :script-name ""
           :path-info (enc:percent-decode (subseq path 0 query) :lenient t)
           :query-string (and query (subseq path (1+ query)))
           :request-uri target
           :server-name (or (%host-name (%header headers "host")) server-name)
           :server-port server-port
           :server-protocol version
           :url-scheme scheme
           :remote-addr remote-addr
           :remote-port remote-port
           :headers (%headers-table headers)
           :content-type (%header headers "content-type")
           :content-length length
           :raw-body body
           :clack.streaming t
           extra)))

(defun %drain-body (body)
  "Read the rest of BODY, at most *UNREAD-BODY-LIMIT* octets.  True when it
ended within the limit."
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8)))
        (total 0))
    (loop for n = (read-sequence buffer body)
          do (incf total n)
          when (< n (length buffer)) return t
          when (>= total *unread-body-limit*) return nil)))
