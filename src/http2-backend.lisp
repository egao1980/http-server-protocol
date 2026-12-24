(in-package #:http-server-backend-http2)

;;; Clack env in, H2 multiplex out via zellerin `http2/server`.
;;; RFC 8441: advertise SETTINGS_ENABLE_CONNECT_PROTOCOL, accept :protocol,
;;; dispatch CONNECT on END_HEADERS (client does not END_STREAM).
;;; Requires TLS certs. http2/server/threaded may fail to load on Windows (grovel).

(defclass http2-server-backend (http-server-protocol:http-server-backend)
  ((ssl-client-ca :initarg :ssl-client-ca :initform nil :reader backend-ssl-client-ca)
   (ssl-client-verify :initarg :ssl-client-verify :initform nil
                      :reader backend-ssl-client-verify)
   (max-request-body-bytes :initarg :max-request-body-bytes :initform nil
                           :reader backend-max-request-body-bytes))
  (:documentation "SSL-CLIENT-CA: PEM file of the CAs a TLS client certificate must
come from.  SSL-CLIENT-VERIFY: :REQUIRED (the default with a CA; a handshake
without one fails) or :OPTIONAL (asked for and verified when sent).
MAX-REQUEST-BODY-BYTES: request body octets a stream may send; past it the
stream gets 413 and RST_STREAM and the app does not run (#58).  NIL: no limit."))

(defclass http2-server (http-server-protocol:http-server)
  ((ssl-cert :initarg :ssl-cert :initform nil :accessor http2-server-ssl-cert)
   (ssl-key :initarg :ssl-key :initform nil :accessor http2-server-ssl-key)
   (ssl-client-ca :initarg :ssl-client-ca :initform nil :reader %ssl-client-ca)
   (ssl-client-verify :initarg :ssl-client-verify :initform nil :reader %ssl-client-verify)
   (max-request-body-bytes :initarg :max-request-body-bytes :initform nil
                           :reader %max-request-body-bytes)
   (handler :initform nil :accessor http2-server-handler)
   (backlog :initarg :backlog :initform nil :reader %backlog)
   (log :initarg :log :initform nil :accessor http2-server-log
        :documentation "Same slot as SERVER-LOG: app errors and http2's own lines
(\"starting\", \"Connected\", \"Disconnected\").  NIL → *ERROR-OUTPUT* at START.")))

(defvar *http2-connect-ready* nil)

(defgeneric http2-connect-app (connection))
(defgeneric http2-connect-server (connection))
(defgeneric http2-stream-protocol (stream))
(defgeneric (setf http2-stream-protocol) (value stream))
(defclass request-header-store ()
  ((request-headers :initarg :request-headers :initform (make-hash-table :test 'equal)
                    :accessor http2-stream-request-headers)
   (reversed-fields :initform nil :accessor reversed-request-fields)))

(defun %record-request-header (stream name value)
  (push (cons name value) (reversed-request-fields stream))
  (setf (gethash name (http2-stream-request-headers stream)) value))

(defun http2-stream-request-header-list (stream)
  "Ordinary request fields as (name . value) pairs in wire order, including
repeats. Pseudo-headers are handled separately. Treat the pairs as read-only."
  (reverse (reversed-request-fields stream)))
(defgeneric http2-stream-connect-dispatched-p (stream))
(defgeneric (setf http2-stream-connect-dispatched-p) (value stream))

(defgeneric http2-stream-body-octets (stream))
(defgeneric (setf http2-stream-body-octets) (value stream))
(defgeneric http2-stream-body-refused-p (stream))
(defgeneric (setf http2-stream-body-refused-p) (value stream))

(defun make-http2-server-backend (&key ssl-client-ca
                                    (ssl-client-verify (and ssl-client-ca :required))
                                    (max-request-body-bytes
                                     http-server-protocol:*max-request-body-bytes*))
  "SSL-CLIENT-CA, SSL-CLIENT-VERIFY: mutual TLS (see HTTP2-SERVER-BACKEND).
MAX-REQUEST-BODY-BYTES: body limit per stream (default
HTTP-SERVER-PROTOCOL:*MAX-REQUEST-BODY-BYTES*), NIL for none."
  (check-type ssl-client-verify (member nil :optional :required))
  (check-type max-request-body-bytes (or null (integer 0)))
  (when (and ssl-client-verify (null ssl-client-ca))
    (error 'http-server-protocol:http-server-start-error
           :message ":SSL-CLIENT-VERIFY needs :SSL-CLIENT-CA"))
  (make-instance 'http2-server-backend
                 :ssl-client-ca (and ssl-client-ca (namestring ssl-client-ca))
                 :ssl-client-verify ssl-client-verify
                 :max-request-body-bytes max-request-body-bytes))

(defun use-http2-server-backend ()
  (setf http-server-protocol:*http-server-backend* (make-http2-server-backend)))

(defun http2-server-available-p ()
  (ignore-errors (asdf:load-system "http2/server/threaded") t))

(defun %method-string (method)
  (cond
    ((null method) "")
    ((symbolp method) (symbol-name method))
    (t (string method))))

(defun connect-method-p (method)
  (string-equal (%method-string method) "CONNECT"))

(defun header-map-get (headers name)
  (when (hash-table-p headers)
    (or (gethash name headers)
        (gethash (string-downcase name) headers)
        (gethash (string-upcase name) headers)
        (gethash (intern (string-upcase name) :keyword) headers))))

(defun env-connect-protocol (env)
  "RFC 8441 :protocol from a Clack ENV plist."
  (or (getf env :protocol)
      (header-map-get (getf env :headers) "protocol")
      (header-map-get (getf env :headers) ":protocol")))

(defun extended-connect-request-p (env)
  "True for Extended CONNECT WebSocket (RFC 8441)."
  (and (connect-method-p (getf env :request-method))
       (string-equal (env-connect-protocol env) "websocket")))

(defun %split-path-query (path)
  (let* ((p (or path "/"))
         (q (position #\? p)))
    (if q
        (values (subseq p 0 q) (subseq p (1+ q)))
        (values p nil))))

(defun %split-authority (authority)
  (let* ((a (or authority ""))
         (colon (position #\: a :from-end t)))
    (if (and colon (plusp colon)
             (every #'digit-char-p (subseq a (1+ colon))))
        (values (subseq a 0 colon) (parse-integer (subseq a (1+ colon))))
        (values a 443))))

(defun %h2-sym (name &rest packages)
  (or (loop for p in packages
            for s = (and (find-package p) (find-symbol name p))
            when s return s)
      (error "http2 symbol ~A not found in ~A" name packages)))

(defun %ensure-http2 ()
  (asdf:load-system "http2/server/threaded")
  t)

(defun ensure-http2-connect-classes ()
  (%ensure-connect-classes))

(defun %ensure-connect-classes ()
  "Define CONNECT-aware connection/stream after http2 is loadable."
  (%ensure-http2)
  (when *http2-connect-ready*
    (return-from %ensure-connect-classes t))
  (let ((vanilla (or (find-symbol "VANILLA-SERVER-CONNECTION" :http2/server)
                     (find-symbol "VANILLA-SERVER-CONNECTION" :http2/server/shared)))
        (server-stream (%h2-sym "SERVER-STREAM" :http2/core))
        (header-m (%h2-sym "HEADER-COLLECTING-MIXIN" :http2/core))
        (body-m (%h2-sym "BODY-COLLECTING-MIXIN" :http2/core))
        (get-settings (%h2-sym "GET-SETTINGS" :http2/core))
        (add-header (%h2-sym "ADD-HEADER" :http2/core))
        (process-end (%h2-sym "PROCESS-END-HEADERS" :http2/core))
        (peer-ends (%h2-sym "PEER-ENDS-HTTP-STREAM" :http2/core))
        (send-headers (%h2-sym "SEND-HEADERS" :http2/core))
        (get-method (%h2-sym "GET-METHOD" :http2/core))
        (get-path (%h2-sym "GET-PATH" :http2/core))
        (get-scheme (%h2-sym "GET-SCHEME" :http2/core))
        (get-authority (%h2-sym "GET-AUTHORITY" :http2/core))
        (get-connection (%h2-sym "GET-CONNECTION" :http2/core))
        (make-out (find-symbol "MAKE-TRANSPORT-OUTPUT-STREAM" :http2/core)))
    (unless vanilla
      (error 'http-server-protocol:http-server-start-error
             :message "http2 missing VANILLA-SERVER-CONNECTION"))
    (unless (find-class 'http2-connect-connection nil)
      (eval `(defclass http2-connect-connection (,vanilla)
               ((app :initarg :app :accessor http2-connect-app)
                (server :initarg :server :initform nil
                        :accessor http2-connect-server))
               (:documentation
                "H2 server connection that advertises ENABLE_CONNECT_PROTOCOL."))))
    (unless (find-class 'http2-connect-stream nil)
      (eval `(defclass http2-connect-stream (,server-stream ,header-m ,body-m request-header-store)
               ((protocol :initform nil :accessor http2-stream-protocol)
                (connect-dispatched-p :initform nil
                                      :accessor http2-stream-connect-dispatched-p)
                (body-octets :initform 0 :accessor http2-stream-body-octets)
                (body-refused-p :initform nil :accessor http2-stream-body-refused-p)))))
    (eval `(defmethod ,get-settings append ((connection http2-connect-connection))
             '((:enable-connect-protocol . 1))))
    (eval `(defmethod ,add-header (connection (stream http2-connect-stream) name value)
             (cond
               ((or (eq name :protocol)
                    (and (stringp name)
                         (or (string-equal name ":protocol")
                             (string-equal name "protocol"))))
                (setf (http2-stream-protocol stream) value)
                (setf (gethash "protocol" (http2-stream-request-headers stream))
                      value))
               ((keywordp name)
                (call-next-method))
               (t
                (%record-request-header stream name value)))))
    (eval `(defmethod ,process-end :after (connection (stream http2-connect-stream))
             (declare (ignore connection))
             (cond
               ((and (connect-method-p (,get-method stream))
                     (string-equal (http2-stream-protocol stream) "websocket")
                     (not (http2-stream-connect-dispatched-p stream)))
                (%dispatch-clack stream :connect-p t))
               ;; A declared length past the limit: refuse before any DATA.
               ((%over-limit-p stream (%declared-length stream))
                (%refuse-body stream)))))
    (eval `(defmethod ,peer-ends ((stream http2-connect-stream))
             (cond
               ((http2-stream-body-refused-p stream)
                (funcall (%h2-sym "CLOSE-HTTP2-STREAM" :http2/core) stream :refused))
               ((http2-stream-connect-dispatched-p stream) nil)
               (t (%dispatch-clack stream :connect-p nil)))))
    (eval `(defmethod ,(%h2-sym "APPLY-DATA-FRAME" :http2/core) :around
             ((stream http2-connect-stream) data start end)
             (declare (ignore data))
             (%apply-body-data stream (- end start) #'call-next-method)))
    (let ((base (symbol-value
                 (or (find-symbol "*VANILLA-SERVER-DISPATCHER*" :http2/server)
                     (find-symbol "*VANILLA-SERVER-DISPATCHER*" :http2/server/shared))))
          (socket-stream (%h2-sym "SERVER-SOCKET-STREAM" :http2/server)))
      (unless (find-class 'http2-stack-dispatcher nil)
        (eval `(defclass http2-stack-dispatcher (,base) ()
                 (:documentation "Notes each client's address (#41)."))))
      (eval `(defmethod ,socket-stream :around (socket (dispatcher http2-stack-dispatcher))
               (let ((tls (call-next-method)))
                 (%note-peer tls socket)
                 tls))))
    (setf *http2-connect-ready* t)
    (values send-headers get-method get-path get-scheme get-authority
            get-connection make-out)))

;;; Request body (#41).  The stream class collects DATA frames (and credits
;;; the flow-control windows as they arrive); the app runs once the client
;;; ends the stream, so :RAW-BODY is an in-memory stream over the whole body.

(defun %request-body (stream)
  "The collected body octets of STREAM, or NIL when no DATA came."
  (funcall (%h2-sym "GET-BODY" :http2/core) stream))

(defun %content-length (body headers)
  (cond
    (body (length body))
    (t (let ((value (header-map-get headers "content-length")))
         (and (stringp value)
              (plusp (length value))
              (every #'digit-char-p value)
              (parse-integer value))))))

(defun %raw-body (body)
  (funcall (%h2-sym "MAKE-IN-MEMORY-INPUT-STREAM" :flexi-streams)
           (or body (make-array 0 :element-type '(unsigned-byte 8)))))

;;; Body limit (#58).  http2's BODY-COLLECTING-MIXIN keeps every DATA frame
;;; and credits the windows for it, and the app runs only at END_STREAM.
;;; Here each stream counts its octets; past the server's limit (or with a
;;; declared Content-Length past it) the stream gets 413 and RST_STREAM
;;; NO_ERROR (RFC 9113 8.1), the app does not run, and later DATA is
;;; dropped, crediting only the connection window.  The stream stays in
;;; http2's table until the client ends or resets it: http2 2.2.0 treats
;;; DATA on a stream it no longer holds as a connection error.

(defun %body-limit (stream)
  (let ((server (http2-connect-server
                 (funcall (%h2-sym "GET-CONNECTION" :http2/core) stream))))
    (and server (%max-request-body-bytes server))))

(defun %declared-length (stream)
  (let ((value (header-map-get (http2-stream-request-headers stream) "content-length")))
    (and (stringp value)
         (plusp (length value))
         (every #'digit-char-p value)
         (parse-integer value))))

(defun %over-limit-p (stream octets)
  (let ((limit (%body-limit stream)))
    (and limit octets (> octets limit))))

(defun %credit-connection (stream octets)
  (when (plusp octets)
    (funcall (%h2-sym "WRITE-WINDOW-UPDATE-FRAME" :http2/core)
             (funcall (%h2-sym "GET-CONNECTION" :http2/core) stream)
             octets)))

(defun %refuse-body (stream)
  "413 and RST_STREAM NO_ERROR, once."
  (unless (http2-stream-body-refused-p stream)
    (setf (http2-stream-body-refused-p stream) t)
    (let ((conn (funcall (%h2-sym "GET-CONNECTION" :http2/core) stream)))
      (handler-case
          (progn
            (%send-full-response stream 413 '(:content-type "text/plain")
                                 '("Payload Too Large") nil (lambda ()))
            (funcall (%h2-sym "WRITE-RST-STREAM-FRAME" :http2/core)
                     stream 0)
            (funcall (%h2-sym "FLUSH-HTTP2-DATA" :http2/core) conn))
        (error (e) (%log-app-error conn e nil))))))

(defun %apply-body-data (stream octets next)
  "Limit request bodies. After CONNECT dispatch, DATA belongs to the tunnel."
  (cond
    ((http2-stream-body-refused-p stream)
     (%credit-connection stream octets))
    ((http2-stream-connect-dispatched-p stream)
     (funcall next))
    ((%over-limit-p stream (+ (http2-stream-body-octets stream) octets))
     (%credit-connection stream octets)
     (%refuse-body stream))
    (t
     (incf (http2-stream-body-octets stream) octets)
     (funcall next))))

;;; Request method (#59).  :method is client text: only the methods below
;;; become keywords; anything else gets 501 and is never interned.

(defparameter +methods+
  '(:get :head :post :put :delete :patch :options :connect :trace)
  "Methods the backend passes to the app (RFC 9110 9, RFC 5789).")

(defun %method-keyword (method)
  "METHOD (http2's string) as one of +METHODS+, or NIL."
  (if (stringp method)
      (find method +methods+ :test #'string=)
      method))

;;; Peer address.  The connection only sees the TLS stream; the accepted
;;; socket is noted per TLS stream when the dispatcher makes it.

(defvar *peers* nil "TLS stream → (address port), weak on the stream.")
(defvar *peers-guard* (stack-concurrency:make-lock :name "http2 peers"))

(defun %peers ()
  (or *peers*
      (setf *peers* (trivial-garbage:make-weak-hash-table :weakness :key :test 'eq))))

(defun %note-peer (tls-stream socket)
  (let ((peer (ignore-errors
                (multiple-value-list (usocket:get-peer-name socket)))))
    (when (first peer)
      (stack-concurrency:with-lock (*peers-guard*)
        (setf (gethash tls-stream (%peers))
              (list (usocket:host-to-hostname (first peer)) (second peer)))))))

(defun %peer (stream)
  "(address port :cert DER :verified FLAG) of the client of the h2 STREAM,
or NIL.  The TLS client certificate (#42) is read once per connection."
  (let* ((conn (funcall (%h2-sym "GET-CONNECTION" :http2/core) stream))
         (net (ignore-errors
                (funcall (%h2-sym "GET-NETWORK-STREAM" :http2/core) conn))))
    (when net
      (stack-concurrency:with-lock (*peers-guard*)
        (let ((entry (gethash net (%peers))))
          (when (and entry (null (cddr entry)))
            (multiple-value-bind (der verified)
                (ignore-errors
                  (cl-stack-ssl:ssl-peer-certificate
                   (cl-stack-ssl:ssl-stream-handle net)))
              (setf entry (list (first entry) (second entry)
                                :cert der :verified (and der verified t))
                    (gethash net (%peers)) entry)))
          entry)))))

(defun %clack-env (stream &key connect-p)
  (let* ((get-method (%h2-sym "GET-METHOD" :http2/core))
         (get-path (%h2-sym "GET-PATH" :http2/core))
         (get-scheme (%h2-sym "GET-SCHEME" :http2/core))
         (get-authority (%h2-sym "GET-AUTHORITY" :http2/core))
         (path (or (funcall get-path stream) "/"))
         (authority (or (funcall get-authority stream) ""))
         (method (funcall get-method stream))
         (headers (http2-stream-request-headers stream))
         (body (and (not connect-p) (%request-body stream)))
         (peer (%peer stream)))
    (multiple-value-bind (path-info query) (%split-path-query path)
      (multiple-value-bind (server-name server-port) (%split-authority authority)
        (list :request-method (%method-keyword method)
              :script-name ""
              :path-info path-info
              :query-string query
              :url-scheme (or (funcall get-scheme stream) "https")
              :server-name server-name
              :server-port server-port
              :server-protocol :http/2
              :request-uri path
              ;; CONNECT keeps the h2 stream (a tunnel, not a body)
              :raw-body (if connect-p stream (%raw-body body))
              :content-length (and (not connect-p) (%content-length body headers))
              :content-type (header-map-get headers "content-type")
              :remote-addr (first peer)
              :remote-port (second peer)
              :ssl-client-cert (getf (cddr peer) :cert)
              :ssl-client-verified (getf (cddr peer) :verified)
              :headers headers
              :protocol (http2-stream-protocol stream)
              :connect-p (and connect-p t))))))

;;; Responses.  README "Response errors" (#19): an app error before the
;;; head → 500; after the head → logged once and the stream is reset
;;; (RST_STREAM INTERNAL_ERROR).  HTTP/2 multiplexes, so the connection and
;;; its other streams stay up: RST_STREAM is the protocol's "abort".

(defun %octets (body start end)
  "BODY (string → UTF-8, or octet vector) from START to END as octets."
  (let ((s (or start 0))
        (e (or end (length body))))
    (etypecase body
      (string
       (funcall (%h2-sym "STRING-TO-OCTETS" :flexi-streams)
                body :start s :end e :external-format :utf-8))
      ((vector (unsigned-byte 8))
       (if (and (zerop s) (= e (length body)))
           body
           (subseq body s e))))))

(defun %check-chunk (chunk)
  (unless (typep chunk '(or null string (vector (unsigned-byte 8))))
    (error 'type-error :datum chunk
                       :expected-type '(or null string (vector (unsigned-byte 8))))))

(defun %check-list-body (body)
  "A list body holds strings only.  Checked before the head goes out."
  (when (listp body)
    (dolist (chunk body)
      (unless (stringp chunk)
        (error 'type-error :datum chunk :expected-type 'string)))))

(defparameter +connection-headers+
  '("connection" "keep-alive" "proxy-connection" "transfer-encoding" "upgrade")
  "HTTP/1.1 connection headers: never sent on HTTP/2 (RFC 9113 8.2.2).
An app's Connection: close (#35) is dropped; the stream ends as usual.")

(defun %header-list (status headers)
  (cons (list :status (format nil "~D" status))
        (loop for (key value) on headers by #'cddr
              for name = (string-downcase
                          (if (symbolp key) (symbol-name key) (string key)))
              unless (member name +connection-headers+ :test #'string=)
                collect (list name (princ-to-string value)))))

(defun %send-status-headers (stream status headers &key end-stream)
  (funcall (%h2-sym "SEND-HEADERS" :http2/core)
           stream (%header-list status headers)
           :end-stream end-stream :end-headers t))

(defun %write-clack-body (stream body)
  "Send BODY (list of strings, octet vector or pathname) and end the stream."
  (with-open-stream (out (funcall (%h2-sym "MAKE-TRANSPORT-OUTPUT-STREAM" :http2/core)
                                  stream nil nil))
    (etypecase body
      (null)
      (cons (dolist (string body) (write-sequence (%octets string 0 nil) out)))
      (vector (write-sequence body out))
      (pathname
       (let ((buffer (make-array 4096 :element-type '(unsigned-byte 8))))
         (with-open-file (in body :element-type '(unsigned-byte 8))
           (loop for len = (read-sequence buffer in)
                 while (plusp len)
                 do (write-sequence buffer out :end len))))))))

(defun %empty-body-p (body)
  (or (null body) (and (consp body) (every (lambda (s) (zerop (length s))) body))))

(defun %send-full-response (stream status headers body connect-p head-sent)
  "Head + whole BODY.  An empty body ends the stream on the HEADERS frame,
with Content-Length: 0 where one is allowed."
  (%check-list-body body)
  (cond
    (connect-p
     (%send-status-headers stream status headers)
     (funcall head-sent))
    ((%empty-body-p body)
     (%send-status-headers
      stream status
      (if (or (getf headers :content-length) (< status 200) (= status 204) (= status 304))
          headers
          (list* :content-length 0 headers))
      :end-stream t)
     (funcall head-sent))
    (t
     (%send-status-headers stream status headers)
     (funcall head-sent)
     (%write-clack-body stream body))))

(defun %connect-responder (stream head-sent)
  (lambda (status-and-headers)
    (%send-status-headers stream (first status-and-headers)
                          (second status-and-headers))
    (funcall head-sent)
    (lambda (body &key (start 0) end &allow-other-keys)
      (%check-chunk body)
      (when body
        (funcall (%h2-sym "WRITE-DATA-FRAME" :http2/core)
                 stream (%octets body start end) :end-stream nil)))))

(defun %http-responder (stream head-sent)
  (lambda (response)
    (destructuring-bind (status headers &optional (body nil body-p)) response
      (if body-p
          (progn (%send-full-response stream status headers body nil head-sent)
                 nil)
          (progn
            (%send-status-headers stream status headers)
            (funcall head-sent)
            (let ((out (funcall (%h2-sym "MAKE-TRANSPORT-OUTPUT-STREAM" :http2/core)
                                stream nil nil)))
              (lambda (chunk &key (start 0) end close &allow-other-keys)
                (%check-chunk chunk)
                (when chunk
                  (write-sequence (%octets chunk start end) out))
                (if close (close out) (force-output out)))))))))

(defun %log-stream-symbol ()
  (%h2-sym "*LOG-STREAM*" :http2/server))

(defun %log-app-error (connection condition late)
  "To the server's log; START binds http2's *LOG-STREAM* to it for the
connection threads."
  (let ((server (http2-connect-server connection)))
    (format (or (and server (http2-server-log server))
                (symbol-value (%log-stream-symbol)))
            "~&[http2] ~A~:[~; (after the response head; stream reset)~]~%"
            condition late)))

(defun %reset-stream (stream)
  "RST_STREAM INTERNAL_ERROR: the peer sees a failed stream, not an end."
  (let ((conn (funcall (%h2-sym "GET-CONNECTION" :http2/core) stream)))
    (funcall (%h2-sym "WRITE-RST-STREAM-FRAME" :http2/core)
             stream (symbol-value (%h2-sym "+INTERNAL-ERROR+" :http2/core)))
    (funcall (%h2-sym "FLUSH-HTTP2-DATA" :http2/core) conn)
    (funcall (%h2-sym "CLOSE-HTTP2-STREAM" :http2/core) stream :reset)))

(defun %dispatch-clack (stream &key connect-p)
  (when connect-p
    (setf (http2-stream-connect-dispatched-p stream) t))
  (let* ((conn (funcall (%h2-sym "GET-CONNECTION" :http2/core) stream))
         (app (http2-connect-app conn))
         (late nil)
         (head-sent (lambda () (setf late t))))
    (handler-case
        (if (null (%method-keyword (funcall (%h2-sym "GET-METHOD" :http2/core) stream)))
            (%send-full-response stream 501 '(:content-type "text/plain")
                                 '("Not Implemented") connect-p head-sent)
            (let ((response (funcall app (%clack-env stream :connect-p connect-p))))
              (etypecase response
                (function
                 (funcall response (if connect-p
                                       (%connect-responder stream head-sent)
                                       (%http-responder stream head-sent))))
                (cons
                 (destructuring-bind (status headers &optional body) response
                   (%send-full-response stream status headers body connect-p head-sent))))))
      (error (e)
        (%log-app-error conn e late)
        (cond
          (late (%reset-stream stream))
          (connect-p (%send-status-headers stream 500 '() :end-stream t))
          (t (%send-full-response stream 500 '(:content-type "text/plain")
                                  '("Internal Server Error") nil (lambda ()))))))))

(defmethod http-server-protocol:backend-make-server
    ((backend http2-server-backend) &key host port app ssl-cert ssl-key backlog log)
  (make-instance 'http2-server
                 :host host :port port :app app :log log :backlog backlog
                 :ssl-cert ssl-cert :ssl-key ssl-key
                 :ssl-client-ca (backend-ssl-client-ca backend)
                 :ssl-client-verify (backend-ssl-client-verify backend)
                 :max-request-body-bytes (backend-max-request-body-bytes backend)))

(defmethod http-server-protocol:start ((server http2-server) &key (background t))
  (declare (ignore background))
  (unless (and (http2-server-ssl-cert server) (http2-server-ssl-key server))
    (error 'http-server-protocol:http-server-start-error
           :message "HTTP/2 server requires :ssl-cert and :ssl-key"))
  (%ensure-connect-classes)
  ;; http2 (>= 2.1.14) server threads keep the *LOG-STREAM* bound here:
  ;; its "starting" / "Connected" / "Disconnected" lines go to the
  ;; server's log, not stdout (#25).
  (progv (list (%log-stream-symbol))
      (list (or (http2-server-log server) *error-output*))
    (%start-http2 server)))

(defun %start-http2 (server)
  ;; CREATE-SERVER, not START: its second value is the listening socket.
  (multiple-value-bind (handler socket)
      (funcall (%h2-sym "CREATE-SERVER" :http2/server)
               (http-server-protocol:server-port server)
               (apply #'make-instance
                      'http2-stack-dispatcher
                      :private-key-file
                      (namestring (http2-server-ssl-key server))
                      :certificate-file
                      (namestring (http2-server-ssl-cert server))
                      :connection-class 'http2-connect-connection
                      :connection-args
                      (list :app (http-server-protocol:server-app server)
                            :server server
                            :stream-class 'http2-connect-stream)
                      ;; http2 >= 2.1.19 (mutual TLS, #42)
                      (and (%ssl-client-verify server)
                           (list :client-verify (%ssl-client-verify server)
                                 :client-ca-file (%ssl-client-ca server))))
               :host (http-server-protocol:server-host server)
               ;; http2 >= 2.1.15; older ones ignore it (backlog 5).
               :backlog (or (%backlog server) 128))
    (setf (http2-server-handler server) handler)
    ;; SERVER-HOST and SERVER-PORT become what the OS bound (#75), as
    ;; Python's server_address.
    (multiple-value-bind (address port) (usocket:get-local-name socket)
      (reinitialize-instance server :host (usocket:host-to-hostname address)
                                    :port port))
    (http-server-protocol:mark-running server t)
    server))

(defmethod http-server-protocol:stop ((server http2-server) &key soft)
  (declare (ignore soft))
  (let ((stop (and (find-package :http2/server)
                   (find-symbol "STOP" :http2/server)))
        (handler (http2-server-handler server)))
    (when (and stop handler)
      (ignore-errors (funcall stop handler))))
  (http-server-protocol:mark-running server nil)
  server)
