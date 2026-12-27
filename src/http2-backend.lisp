(in-package #:http-server-backend-http2)

;;; Clack env in, H2 multiplex out via zellerin `http2/server`.
;;; RFC 8441: advertise SETTINGS_ENABLE_CONNECT_PROTOCOL, accept :protocol,
;;; dispatch CONNECT on END_HEADERS (client does not END_STREAM).
;;; Requires TLS certs.  http2/server/threaded is a dependency (#50): only
;;; its exported symbols are used (#87).

(defparameter +logger+ "HTTP-SERVER-BACKEND-HTTP2" "The logger of this backend's lines.")

(defclass http2-server-backend (http-server-protocol:http-server-backend)
  ((ssl-client-ca :initarg :ssl-client-ca :initform nil :reader backend-ssl-client-ca)
   (ssl-client-verify :initarg :ssl-client-verify :initform nil
                      :reader backend-ssl-client-verify)
   (max-request-body-bytes :initarg :max-request-body-bytes :initform nil
                           :reader backend-max-request-body-bytes)
   (max-concurrent-streams :initarg :max-concurrent-streams :initform 100
                           :reader backend-max-concurrent-streams)
   (read-timeout :initarg :read-timeout :initform nil :reader backend-read-timeout)
   (write-timeout :initarg :write-timeout :initform 20 :reader backend-write-timeout))
  (:documentation "SSL-CLIENT-CA: PEM file of the CAs a TLS client certificate must
come from.  SSL-CLIENT-VERIFY: :REQUIRED (the default with a CA; a handshake
without one fails) or :OPTIONAL (asked for and verified when sent).
MAX-REQUEST-BODY-BYTES: request body octets a stream may send; past it the
stream gets 413 and RST_STREAM and the app does not run (#58).  NIL: no limit.
MAX-CONCURRENT-STREAMS: open requests per connection; one more gets RST_STREAM
REFUSED_STREAM (#167).  NIL: no limit.
READ-TIMEOUT: seconds a client may stay silent in the middle of a request body
(#62).  NIL: no limit."))

(defclass http2-server (http-server-protocol:http-server)
  ((ssl-cert :initarg :ssl-cert :initform nil :accessor http2-server-ssl-cert)
   (ssl-key :initarg :ssl-key :initform nil :accessor http2-server-ssl-key)
   (ssl-client-ca :initarg :ssl-client-ca :initform nil :reader %ssl-client-ca)
   (ssl-client-verify :initarg :ssl-client-verify :initform nil :reader %ssl-client-verify)
   (max-request-body-bytes :initarg :max-request-body-bytes :initform nil
                           :reader %max-request-body-bytes)
   (max-concurrent-streams :initarg :max-concurrent-streams :initform nil
                           :reader %max-concurrent-streams)
   (read-timeout :initarg :read-timeout :initform nil :reader %read-timeout)
   (write-timeout :initarg :write-timeout :initform nil :reader %write-timeout)
   (writes :initform '() :accessor %writes
           :documentation "(connection . start) of each piece of a reply being sent.")
   (waiting :initform '() :accessor %waiting-connections
            :documentation "Connections with a request body still to come.")
   (waiting-lock :initform (stack-concurrency:make-lock :name "http2 waiting")
                 :reader %waiting-lock)
   (watcher-stop :initform nil :accessor %watcher-stop
                 :documentation "Semaphore that ends the watcher thread.")
   (handler :initform nil :accessor http2-server-handler)
   (backlog :initarg :backlog :initform nil :reader %backlog)
   (log :initarg :log :initform nil :accessor http2-server-log
        :documentation "Same slot as SERVER-LOG: app errors and http2's own lines
(\"starting\", \"Connected\", \"Disconnected\").  NIL → *ERROR-OUTPUT* at START.")))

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
(defun make-http2-server-backend (&key ssl-client-ca
                                    (ssl-client-verify (and ssl-client-ca :required))
                                    (max-request-body-bytes
                                     http-server-protocol:*max-request-body-bytes*)
                                    (max-concurrent-streams 100)
                                    (read-timeout 20) (write-timeout 20))
  "SSL-CLIENT-CA, SSL-CLIENT-VERIFY: mutual TLS (see HTTP2-SERVER-BACKEND).
MAX-REQUEST-BODY-BYTES: body limit per stream (default
HTTP-SERVER-PROTOCOL:*MAX-REQUEST-BODY-BYTES*), NIL for none.
MAX-CONCURRENT-STREAMS: open requests per connection, NIL for no limit.
READ-TIMEOUT: seconds without data in the middle of a request body, NIL for no
limit.  WRITE-TIMEOUT: seconds a client may take for one 16 KiB piece of a reply
before its connection is closed, NIL for no limit."
  (check-type ssl-client-verify (member nil :optional :required))
  (check-type max-request-body-bytes (or null (integer 0)))
  (check-type max-concurrent-streams (or null (integer 1 #x7fffffff)))
  (check-type read-timeout (or null (real (0))))
  (check-type write-timeout (or null (real (0))))
  (when (and ssl-client-verify (null ssl-client-ca))
    (error 'http-server-protocol:http-server-start-error
           :message ":SSL-CLIENT-VERIFY needs :SSL-CLIENT-CA"))
  (make-instance 'http2-server-backend
                 :ssl-client-ca (and ssl-client-ca (namestring ssl-client-ca))
                 :ssl-client-verify ssl-client-verify
                 :max-request-body-bytes max-request-body-bytes
                 :max-concurrent-streams max-concurrent-streams
                 :read-timeout read-timeout
                 :write-timeout write-timeout))

(defun use-http2-server-backend ()
  (setf http-server-protocol:*http-server-backend* (make-http2-server-backend)))

(defun http2-server-available-p ()
  "True: http2/server/threaded is a dependency of this system (#50)."
  t)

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
  (getf env :protocol))

(defun extended-connect-request-p (env)
  "True for Extended CONNECT WebSocket (RFC 8441)."
  (and (connect-method-p (getf env :request-method))
       (string-equal (env-connect-protocol env) "websocket")))

(defun %read-path (method path)
  "The :PATH pseudo-header → :PATH-INFO (percent-decoded, lenient: a bad
escape stays as sent, + stays) and the raw query string or NIL, as the async
backend (#98, #114).  An HP:HTTP-REQUEST-ERROR (400) unless PATH is origin-form,
or * on OPTIONS (RFC 9113 8.3.1)."
  (multiple-value-bind (form raw query) (hp:parse-request-target path)
    (unless (or (eq form :origin)
                (and (eq form :asterisk) (equal method "OPTIONS")))
      (error 'hp:bad-request-line :message ":path is not a path"))
    (values (encoding-protocol:percent-decode (or raw path) :lenient t) query)))

(defun %request-host (stream)
  "The Host of STREAM's request and its name without the port.  :AUTHORITY stands
for Host (RFC 9113 8.3.1).  No name, a bad one or a Host field that names
another server is an HP:HTTP-REQUEST-ERROR (400): a Host check in the app must
see what the client asked for (#134)."
  (let* ((default (if (equal (http2/core:get-scheme stream) "http") 80 443))
         (hosts (loop for (name . value) in (http2-stream-request-header-list stream)
                      when (string= name "host") collect value))
         (host (or (http2/core:get-authority stream) (first hosts) "")))
    (flet ((split (field)
             (multiple-value-bind (name port) (hp:parse-host-field field)
               (unless name
                 (error 'hp:bad-header-field :message "no :authority or host"))
               (values name (or port default)))))
      (multiple-value-bind (name port) (split host)
        (dolist (other hosts)
          (multiple-value-bind (other-name other-port) (split other)
            (unless (and (string-equal name other-name) (= port other-port))
              (error 'hp:bad-header-field
                     :message "host does not name the same server as :authority"))))
        (values host name)))))

(defun ensure-http2-connect-classes ()
  "True.  The CONNECT-aware classes are defined when this system loads (#50)."
  t)

(defclass http2-connect-connection (http2/server:vanilla-server-connection)
  ((app :initarg :app :accessor http2-connect-app)
   (server :initarg :server :initform nil :accessor http2-connect-server)
   (waiting :initform '() :accessor %waiting-streams
            :documentation "Streams whose request body has not ended.")
   (busy :initform nil :accessor %busy
         :documentation "The connection's thread while the app runs in it.")
   (deferred :initform '() :accessor %deferred
     :documentation "(stream . thunk) of the answers that wait for the app to return.")
   (lost :initform nil :accessor %lost
         :documentation "The write timeout ended this connection.")
   (reading-since :initform 0 :accessor %reading-since
                  :documentation "When the app last returned."))
  (:documentation "H2 server connection that advertises ENABLE_CONNECT_PROTOCOL."))

(defclass http2-connect-stream (http2/core:server-stream
                                http2/core:header-collecting-mixin
                                http2/core:body-collecting-mixin
                                request-header-store)
  ((protocol :initform nil :accessor http2-stream-protocol)
   (connect-dispatched-p :initform nil :accessor http2-stream-connect-dispatched-p)
   (body-octets :initform 0 :accessor http2-stream-body-octets)
   (body-at :initform 0 :accessor %body-at
            :documentation "When the client last sent a part of this request.")
   (body-refused-p :initform nil :accessor http2-stream-body-refused-p)
   (closed-p :initform nil :accessor %closed-p)))

(define-condition stream-closed (error) ()
  (:report "The HTTP/2 stream was closed before the reply was sent.")
  (:documentation "What the app's write gets when the client reset the stream.  Not
logged as an app error."))

(defmethod http2/core:get-settings append ((connection http2-connect-connection))
  '((:enable-connect-protocol . 1)))

(defmethod http2/core:add-header (connection (stream http2-connect-stream) name value)
  (cond
    ;; Only the pseudo-header: a field named protocol is the client's (#126).
    ((or (eq name :protocol) (equal name ":protocol"))
     (setf (http2-stream-protocol stream) value))
    ((keywordp name)
     (call-next-method))
    (t
     (%record-request-header stream name value))))

(defmethod http2/core:process-end-headers :after (connection (stream http2-connect-stream))
  (declare (ignore connection))
  (cond
    ((and (connect-method-p (http2/core:get-method stream))
          (string-equal (http2-stream-protocol stream) "websocket")
          (not (http2-stream-connect-dispatched-p stream)))
     (%dispatch-clack stream :connect-p t))
    ;; A declared length past the limit: refuse before any DATA.
    ((%over-limit-p stream (%declared-length stream))
     (%refuse-body stream))
    (t (%await-body stream))))

(defmethod http2/core:peer-ends-http-stream ((stream http2-connect-stream))
  (%body-ended stream)
  (cond
    ((http2-stream-body-refused-p stream)
     (unless (%busy (http2/core:get-connection stream)) ; its 413 is still to go
       (http2/core:close-http2-stream stream :refused)))
    ((http2-stream-connect-dispatched-p stream) nil)
    (t (%dispatch-clack stream :connect-p nil))))

(defmethod http2/core:apply-data-frame :around ((stream http2-connect-stream) data start end)
  (declare (ignore data))
  (%apply-body-data stream (- end start) #'call-next-method))

(defclass http2-stack-dispatcher (http2/server:detached-tls-threaded-dispatcher)
  ((server :initarg :server :reader %server))
  (:documentation "http2's default dispatcher (*VANILLA-SERVER-DISPATCHER*) with
io-socket's TLS streams; notes each client's address (#41)."))

(defmethod http2/server:server-socket-stream (socket (dispatcher http2-stack-dispatcher))
  "The TLS side of the connection is io-socket's: the handshake has a time limit,
and %SHUT-DOWN ends a read from another thread on Windows too, where shutdown(2)
does not wake cl+ssl's (#157).  http2 has bound its context (ALPN, mutual TLS)."
  (let* ((server (%server dispatcher))
         (tls (io-socket:wrap-tls-server (io-socket:wrap-socket socket)
                                         :certificate (namestring (http2-server-ssl-cert server))
                                         :key (namestring (http2-server-ssl-key server)))))
    (%note-peer tls socket)
    tls))

(defclass http2-cleartext-dispatcher (http2/server:detached-threaded-dispatcher)
  ((server :initarg :server :reader %server))
  (:documentation "A plain listener (#97): HTTP/2 with prior knowledge (RFC 9113
3.3), and HTTP/1.1 for a client that does not start with the preface."))

(defmethod http2/server:server-socket-stream (socket (dispatcher http2-cleartext-dispatcher))
  "The connection's stream when the client speaks HTTP/2.  An HTTP/1.1 client is
served here, then the connection ends."
  (let ((stream (make-instance 'cleartext-stream
                               :socket socket :stream (io-socket:wrap-socket socket)))
        (http2-p nil))
    (%note-peer stream socket)
    (unwind-protect
         (handler-case
             (if (%http2-preface-p stream)
                 (setf http2-p t)
                 (%serve-http1 (%server dispatcher) stream))
           (stream-error () nil))       ; the client went away
      (unless http2-p (close stream)))
    (if http2-p
        stream
        (invoke-restart 'http2/server:kill-client-connection))))

(defun %socket-timeout-p (condition)
  "True when CONDITION is a read timeout of the cleartext listener's stream."
  (typep condition 'io-socket:io-read-timeout))

(defun %serve-http1 (server stream)
  (let* ((peer (%stream-peer stream))
         (address (first peer))
         (port (second peer))
         (raw (%stream stream)))
    (when (%read-timeout server)
      (setf (io-socket:deadline-stream-read-timeout raw) (%read-timeout server)))
    (setf (io-socket:deadline-stream-write-timeout raw) (%write-timeout server))
    (stack-log:with-context (:peer-addr address :peer-port port)
      (handler-case
          (http-server-http1:serve-connection
           server stream
           :logger +logger+
           :remote-addr address :remote-port port
           :read-timeout-p
           #'%socket-timeout-p
           :stop-p (lambda () (not (http-server-protocol:running-p server))))
        (io-socket:io-write-timeout (e) ; takes nothing of its reply (#153)
          (http-server-protocol:log-server-event server :info +logger+ "connection closed"
                                                 :reason (princ-to-string e))
          (close raw :abort t))))))

;;; Request body (#41).  The stream class collects DATA frames (and credits
;;; the flow-control windows as they arrive); the app runs once the client
;;; ends the stream, so :RAW-BODY is an in-memory stream over the whole body.

(defun %request-body (stream)
  "The collected body octets of STREAM, or NIL when no DATA came."
  (http2/core:get-body stream))

(defun %content-length (body headers)
  (cond
    (body (length body))
    (t (let ((value (header-map-get headers "content-length")))
         (and (stringp value)
              (plusp (length value))
              (every #'digit-char-p value)
              (parse-integer value))))))

(defun %raw-body (body)
  (flex:make-in-memory-input-stream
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
  (let ((server (http2-connect-server (http2/core:get-connection stream))))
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
    (http2/core:write-window-update-frame (http2/core:get-connection stream) octets)))

(defun %refuse-body (stream)
  "413 and RST_STREAM NO_ERROR, once.  The stream leaves http2's table (#62):
http2 drops the DATA still on its way."
  (unless (http2-stream-body-refused-p stream)
    (setf (http2-stream-body-refused-p stream) t)
    (%answer
     stream
     (lambda ()
       (let ((conn (http2/core:get-connection stream)))
         (%log-refused stream 413 "request body over the limit")
         (handler-case
             (progn
               (%send-full-response stream 413 '(:content-type "text/plain")
                                    '("Payload Too Large") nil (lambda ()))
               (http2/core:write-rst-stream-frame stream http2/core:+no-error+)
               (http2/core:flush-http2-data conn))
           (stream-closed () nil)
           (error (e)
             (unless (%lost conn)
               (%log-app-error conn e nil))))
         (http2/core:close-http2-stream stream :reset))))))

(defun %apply-body-data (stream octets next)
  "Limit request bodies. After CONNECT dispatch, DATA belongs to the tunnel."
  (setf (%body-at stream) (%now))
  (%reset-stalled (http2/core:get-connection stream))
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

(defun %stream-peer (net)
  "(address port :socket SOCKET :cert DER :verified FLAG) of the client behind the
network stream NET, or NIL.  The TLS client certificate (#42) is read once."
  (stack-concurrency:with-lock (*peers-guard*)
    (let ((entry (gethash net (%peers))))
      (when (and entry (eq :unread (getf (cddr entry) :cert :unread)))
        (multiple-value-bind (der verified)
            (ignore-errors
              (cl-stack-ssl:ssl-peer-certificate
               (cl-stack-ssl:ssl-stream-handle (io-socket:tls-stream-ssl-stream net))))
          (setf entry (append entry (list :cert der :verified (and der verified t)))
                (gethash net (%peers)) entry)))
      entry)))

(defun %peer (stream)
  "%STREAM-PEER of the h2 STREAM's connection."
  (let ((net (ignore-errors
               (http2/core:get-network-stream (http2/core:get-connection stream)))))
    (and net (%stream-peer net))))

(defun %clack-env (stream &key connect-p)
  "The Clack env of STREAM's request, or an HP:HTTP-REQUEST-ERROR."
  (let* ((path (or (http2/core:get-path stream) "/"))
         (method (http2/core:get-method stream))
         (headers (http2-stream-request-headers stream))
         (body (and (not connect-p) (%request-body stream)))
         (server (http2-connect-server (http2/core:get-connection stream)))
         (peer (%peer stream)))
    (multiple-value-bind (path-info query) (%read-path method path)
      (multiple-value-bind (host server-name) (%request-host stream)
        (setf (gethash "host" headers) host)
        (list :request-method (%method-keyword method)
              :script-name ""
              :path-info path-info
              :query-string query
              :url-scheme (or (http2/core:get-scheme stream) "https")
              :server-name server-name
              :server-port (http-server-protocol:server-port server)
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
       (encoding-protocol:encode-to-octets
        (if (and (zerop s) (= e (length body))) body (subseq body s e))
        :encoding :utf-8))
      ((vector (unsigned-byte 8))
       (if (and (zerop s) (= e (length body)))
           body
           (subseq body s e))))))

(defun %check-chunk (chunk)
  (unless (typep chunk '(or null string (vector (unsigned-byte 8))))
    (error 'type-error :datum chunk
                       :expected-type '(or null string (vector (unsigned-byte 8))))))

(defun %check-list-body (body)
  "A list body holds strings and octet vectors (#107).  Checked before the
head goes out."
  (when (listp body)
    (dolist (chunk body)
      (unless (typep chunk '(or string (vector (unsigned-byte 8))))
        (error 'type-error :datum chunk
                           :expected-type '(or string (vector (unsigned-byte 8))))))))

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
  (http-server-protocol:note-response-status status)
  (let ((fields (%header-list status headers)))
    (%call-on-wire stream
                   (lambda ()
                     (http2/core:send-headers stream fields :end-stream end-stream
                                                            :end-headers t)))))

(defun %write-pieces (stream out octets &key (end (length octets)))
  "OCTETS up to END to OUT, STREAM's output, in pieces the write timeout is for.
Each waits for the client's window (#157); less than a frame may stay queued."
  (loop for start from 0 below end by 16384
        do (let ((start start))
             (%call-on-wire stream
                            (lambda ()
                              (write-sequence octets out
                                              :start start
                                              :end (min end (+ start 16384)))
                              (%drain stream :above 16383))))))

(defun %write-clack-body (stream body)
  "Send BODY (list of strings and octet vectors, octet vector or binary input
stream) and end the stream."
  (let ((out (http2/core:make-transport-output-stream stream nil nil)))
    (etypecase body
      (null)
      (cons (dolist (chunk body) (%write-pieces stream out (%octets chunk 0 nil))))
      (vector (%write-pieces stream out body))
      (stream
       (let ((buffer (make-array 4096 :element-type '(unsigned-byte 8))))
         (loop for len = (read-sequence buffer body)
               while (plusp len)
               do (%write-pieces stream out buffer :end len)))))
    ;; Only a whole body ends the stream; after an error it is reset.
    (%call-on-wire stream (lambda () (close out) (%drain stream)))))

(defun %empty-body-p (body)
  (or (null body) (and (consp body) (every (lambda (s) (zerop (length s))) body))))

(defun %head-request-p (stream)
  (equal (http2/core:get-method stream) "HEAD"))

(defun %bodyless-status-p (status)
  "True when a reply with STATUS has no body (RFC 9110 6.4.1)."
  (or (< status 200) (= status 204) (= status 304)))

(defun %send-full-response (stream status headers body connect-p head-sent)
  "Head + whole BODY.  An empty body, and any body on HEAD (#123), ends the
stream on the HEADERS frame, with BODY's Content-Length where one is allowed."
  (%check-list-body body)
  (cond
    (connect-p
     (%send-status-headers stream status headers)
     (funcall head-sent))
    ((or (%empty-body-p body) (%head-request-p stream) (%bodyless-status-p status))
     (%send-status-headers
      stream status
      (if (or (getf headers :content-length) (%bodyless-status-p status))
          headers
          (list* :content-length (http-server-protocol:response-body-length body)
                 headers))
      :end-stream t)
     (funcall head-sent))
    ((pathnamep body)
     ;; Opened before the head: a missing file is a 500 (#127).
     (with-open-file (in body :element-type '(unsigned-byte 8))
       (%send-status-headers stream status headers)
       (funcall head-sent)
       (%write-clack-body stream in)))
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
        (%call-on-wire stream
                       (lambda ()
                         (http2/core:write-data-frame stream (%octets body start end)
                                                      :end-stream nil)))))))

(defun %http-responder (stream head-sent)
  (lambda (response)
    (destructuring-bind (status headers &optional (body nil body-p)) response
      (cond
        (body-p
         (%send-full-response stream status headers body nil head-sent)
         nil)
        ((%head-request-p stream)
         (%send-status-headers stream status headers :end-stream t)
         (funcall head-sent)
         (lambda (chunk &key &allow-other-keys)
           (%check-chunk chunk)))
        (t
         (%send-status-headers stream status headers)
         (funcall head-sent)
         (let ((out (http2/core:make-transport-output-stream stream nil nil)))
           (lambda (chunk &key (start 0) end close &allow-other-keys)
             (%check-chunk chunk)
             (when chunk
               (%write-pieces stream out (%octets chunk start end)))
             (%call-on-wire stream (lambda ()
                                     (if close (close out) (force-output out))
                                     (%drain stream))))))))))

(defun %log-app-error (connection condition late)
  (http-server-protocol:log-app-error (http2-connect-server connection) +logger+
                                      condition :late late))

(defun %call-in-span (stream thunk)
  "THUNK inside the span of STREAM's request; a CONNECT tunnel: until the head."
  (let ((peer (%peer stream)))
    (http-server-protocol:with-request-span
        (:method (%method-string (http2/core:get-method stream))
         :target (or (http2/core:get-path stream) (http2/core:get-authority stream) "")
         :peer-addr (first peer) :peer-port (second peer)
         :server (http2-connect-server (http2/core:get-connection stream))
         :headers (http2-stream-request-headers stream))
      (funcall thunk))))

(defun %log-refused (stream status reason)
  (http-server-protocol:log-refused-request
   (http2-connect-server (http2/core:get-connection stream))
   +logger+ status reason))

(defun %reset-stream (stream)
  "RST_STREAM INTERNAL_ERROR: the peer sees a failed stream, not an end."
  (let ((conn (http2/core:get-connection stream)))
    (http2/core:write-rst-stream-frame stream http2/core:+internal-error+)
    (http2/core:flush-http2-data conn)
    (http2/core:close-http2-stream stream :reset)))

(defun %refuse-request (stream status text reason)
  "Answer STATUS with TEXT; the app is not called."
  (%log-refused stream status reason)
  (%send-full-response stream status '(:content-type "text/plain") (list text)
                       nil (lambda ())))

(defun %run-app (stream env connect-p head-sent)
  "Call the app with ENV and send its response on STREAM."
  (let* ((app (http2-connect-app (http2/core:get-connection stream)))
         (response (funcall app env)))
    (etypecase response
      (function
       (funcall response (if connect-p
                             (%connect-responder stream head-sent)
                             (%http-responder stream head-sent))))
      (cons
       (destructuring-bind (status headers &optional body) response
         (%send-full-response stream status headers body connect-p head-sent))))))

(defun %answer-clack (stream connect-p)
  (let ((late nil))
    (handler-case
        (multiple-value-bind (env problem)
            (handler-case (%clack-env stream :connect-p connect-p)
              (hp:http-request-error (e) (values nil e)))
          (cond
            ((null (%method-keyword (http2/core:get-method stream)))
             (%refuse-request stream 501 "Not Implemented" "unknown method"))
            (problem
             (%refuse-request stream (hp:request-error-status problem) "Bad Request"
                              (princ-to-string problem)))
            (t (%run-app stream env connect-p (lambda () (setf late t))))))
      (stream-closed () nil)
      (error (e)
        (cond
          ;; The client is gone: nothing more to say, and it is logged.
          ((%lost (http2/core:get-connection stream))
           (http2/core:close-http2-stream stream :reset))
          (t
           (%log-app-error (http2/core:get-connection stream) e late)
           (cond
             ((%closed-p stream) nil)
             (late (%reset-stream stream))
             (connect-p (%send-status-headers stream 500 '() :end-stream t))
             (t (%send-full-response stream 500 '(:content-type "text/plain")
                                     '("Internal Server Error") nil (lambda ()))))))))))

(defun %answer (stream thunk)
  "Call THUNK, which answers STREAM's request, inside its span.  One answer at a
time: a request read while the app waits for a window comes after it returns."
  (let ((connection (http2/core:get-connection stream)))
    (flet ((run (stream thunk)
             (setf (%busy connection) (stack-concurrency:current-thread))
             (unwind-protect (%call-in-span stream thunk)
               (setf (%reading-since connection) (%now)
                     (%busy connection) nil))))
      (cond
        ((%busy connection)
         (setf (%deferred connection)
               (append (%deferred connection) (list (cons stream thunk)))))
        (t
         (run stream thunk)
         (loop for (next . answer) = (pop (%deferred connection))
               while next
               unless (or (%closed-p next) (%lost connection))
                 do (run next answer)))))))

(defun %dispatch-clack (stream &key connect-p)
  (when connect-p
    (setf (http2-stream-connect-dispatched-p stream) t))
  (%answer stream (lambda () (%answer-clack stream connect-p))))

(defmethod http-server-protocol:backend-make-server
    ((backend http2-server-backend) &key host port app ssl-cert ssl-key backlog log)
  (make-instance 'http2-server
                 :host host :port port :app app :log log :backlog backlog
                 :ssl-cert ssl-cert :ssl-key ssl-key
                 :ssl-client-ca (backend-ssl-client-ca backend)
                 :ssl-client-verify (backend-ssl-client-verify backend)
                 :read-timeout
                 (backend-read-timeout backend)
                 :write-timeout
                 (backend-write-timeout backend)
                 :max-concurrent-streams (backend-max-concurrent-streams backend)
                 :max-request-body-bytes (backend-max-request-body-bytes backend)))

(defmethod http-server-protocol:start ((server http2-server) &key (background t))
  (let ((cert (http2-server-ssl-cert server))
        (key (http2-server-ssl-key server)))
    ;; Neither: cleartext (#97).  Never by mistake.
    (unless (eq (null cert) (null key))
      (error 'http-server-protocol:http-server-start-error
             :message "HTTP/2 TLS needs both :ssl-cert and :ssl-key"))
    (when (and (%ssl-client-ca server) (not cert))
      (error 'http-server-protocol:http-server-start-error
             :message "HTTP/2 client certificates need :ssl-cert and :ssl-key")))
  ;; http2 (>= 2.1.14) server threads keep the *LOG-STREAM* bound here:
  ;; its "starting" / "Connected" / "Disconnected" lines go to the
  ;; server's log, not stdout (#25).
  (let ((http2/server:*log-stream* (or (http2-server-log server) *error-output*)))
    (%start-http2 server))
  (%start-watcher server)
  (unless background
    (http-server-protocol:wait-until-stopped server))
  server)

(defun %make-dispatcher (server)
  (let ((args (list :connection-class 'http2-connect-connection
                    :connection-args
                    (list :app (http-server-protocol:server-app server)
                          :server server
                          :max-concurrent-streams (%max-concurrent-streams server)
                          :stream-class 'http2-connect-stream))))
    (if (http2-server-ssl-cert server)
        (apply #'make-instance 'http2-stack-dispatcher
               :server server
               :private-key-file (namestring (http2-server-ssl-key server))
               :certificate-file (namestring (http2-server-ssl-cert server))
               (append args
                       ;; http2 >= 2.1.19 (mutual TLS, #42)
                       (and (%ssl-client-verify server)
                            (list :client-verify (%ssl-client-verify server)
                                  :client-ca-file (%ssl-client-ca server)))))
        (apply #'make-instance 'http2-cleartext-dispatcher :server server args))))

(defun %start-http2 (server)
  ;; CREATE-SERVER, not START: its second value is the listening socket.
  (multiple-value-bind (handler socket)
      (handler-bind (((or usocket:socket-error usocket:ns-error)
                       (lambda (e)
                         (error 'http-server-protocol:http-server-bind-error
                                :message (format nil "HTTP/2: cannot listen on ~A:~A: ~A"
                                                 (http-server-protocol:server-host server)
                                                 (http-server-protocol:server-port server) e)))))
        (http2/server:create-server
         (http-server-protocol:server-port server)
         (%make-dispatcher server)
         :host (http-server-protocol:server-host server)
         ;; http2 >= 2.1.15; older ones ignore it (backlog 5).
         :backlog (or (%backlog server) 128)))
    (setf (http2-server-handler server) handler)
    ;; SERVER-HOST and SERVER-PORT become what the OS bound (#75), as
    ;; Python's server_address.
    (multiple-value-bind (address port) (usocket:get-local-name socket)
      (reinitialize-instance server :host (usocket:host-to-hostname address)
                                    :port port))
    (setf (http-server-protocol:running-p server) t)
    server))

(defmethod http-server-protocol:stop ((server http2-server) &key soft)
  (declare (ignore soft))
  (%stop-watcher server)
  (let ((handler (http2-server-handler server)))
    (when handler
      (ignore-errors (http2/server:stop handler))))
  (setf (http-server-protocol:running-p server) nil)
  server)
