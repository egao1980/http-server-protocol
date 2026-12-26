(in-package #:http-server-http1)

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

(defun %client-close-p (version headers)
  "The client asked for the connection to end after this exchange."
  (or (eq version :http/1.0)
      (loop for (name . value) in headers
            thereis (and (string= name "connection") (srv:connection-close-p value)))))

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

(defun %read-target (method target headers)
  "The parts of a request the app gets from its TARGET and Host field, as env
keys, with :HOST the Host the app sees: the authority of an absolute-form target
replaces the field (RFC 9112 3.2.2).  An HP:HTTP-REQUEST-ERROR (400) when one
does not parse, or for a target form METHOD does not have."
  (multiple-value-bind (form path query authority) (hp:parse-request-target target)
    (unless (case form
              (:authority (eq method :connect))
              (:asterisk (eq method :options))
              (t (not (eq method :connect))))
      (error 'hp:bad-request-line :message "the method does not take this target form"))
    (let ((host (or authority (%header headers "host"))))
      (list :path-info (enc:percent-decode (or path target) :lenient t)
            :query-string query
            :server-name (and host (values (hp:parse-host-field host)))
            :host host))))

(defun %make-env (&key method target parts version headers body length scheme
                    server-name server-port remote-addr remote-port extra)
  "The Clack env of one request.  PARTS is from %READ-TARGET; EXTRA (a plist)
comes last."
  (let ((table (%headers-table headers))
        (host (getf parts :host)))
    (when host
      (setf (gethash "host" table) host))
    (list* :request-method method
           :script-name ""
           :path-info (getf parts :path-info)
           :query-string (getf parts :query-string)
           :request-uri target
           :server-name (or (getf parts :server-name) server-name)
           :server-port server-port
           :server-protocol version
           :url-scheme scheme
           :remote-addr remote-addr
           :remote-port remote-port
           :headers table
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
