(in-package #:http-server-backend-hunchentoot)

;;; Uses clack.handler.hunchentoot's acceptor class + hunchentoot:start/stop
;;; so BACKGROUND works (clack.handler.hunchentoot:run joins the accept thread).

;;; Internals (#60).  This backend overrides Hunchentoot's accept loop and
;;; request handling, so it needs these non-exported names of Hunchentoot
;;; 1.3.1 and clack-handler-hunchentoot 0.5.0 (the versions the .asd asks
;;; for).  They are all listed here.  An update that drops a function or a
;;; class fails the load with the list; slots and special variables have
;;; no portable check and are listed only.  The way out is the first-party
;;; backend (#49).

(defparameter +internals+
  '(("HUNCHENTOOT" "URI" :slot)                   ; STACK-REQUEST (#29)
    ("HUNCHENTOOT" "QUERY-STRING" :slot)
    ("HUNCHENTOOT" "*CLOSE-HUNCHENTOOT-STREAM*" :variable) ; unread body (#35)
    ("HUNCHENTOOT" "*FINISH-PROCESSING-SOCKET*" :variable)
    ("HUNCHENTOOT" "*HEADERS-SENT*" :variable)      ; response errors (#16)
    ("HUNCHENTOOT" "*HUNCHENTOOT-STREAM*" :variable) ; chunked body end (#41)
    ("HUNCHENTOOT" "INPUT-CHUNKING-P" :function)
    ("HUNCHENTOOT" "ACCEPTOR-LISTEN-SOCKET" :function) ; accept loop (#20)
    ("HUNCHENTOOT" "ACCEPTOR-SHUTDOWN-LOCK" :function)
    ("HUNCHENTOOT" "ACCEPTOR-SHUTDOWN-P" :function)
    ("HUNCHENTOOT" "ACCEPTOR-TASKMASTER" :function)
    ("HUNCHENTOOT" "HANDLE-INCOMING-CONNECTION%" :function)
    ("HUNCHENTOOT" "WITH-LOCK-HELD" :function)
    ("CLACK.HANDLER.HUNCHENTOOT" "CLACK-ACCEPTOR" :class)
    ("CLACK.HANDLER.HUNCHENTOOT" "CLACK-SSL-ACCEPTOR" :class)
    ("CLACK.HANDLER.HUNCHENTOOT" "ACCEPTOR-APP" :function)
    ("CLACK.HANDLER.HUNCHENTOOT" "ACCEPTOR-DEBUG" :function)
    ("CLACK.HANDLER.HUNCHENTOOT" "ACCEPTOR-HANDLE-REQUEST" :function)
    ("CLACK.HANDLER.HUNCHENTOOT" "INITIALIZE" :function))
  "(package name kind) of each Hunchentoot / Clack internal this backend uses.")

(defun %missing-internals ()
  "The +INTERNALS+ entries the loaded Hunchentoot and Clack lack."
  (remove-if (lambda (entry)
               (destructuring-bind (package name kind) entry
                 (multiple-value-bind (symbol status)
                     (and (find-package package) (find-symbol name package))
                   (and status
                        (ecase kind
                          ((:slot :variable) t)
                          (:function (fboundp symbol))
                          (:class (find-class symbol nil)))))))
             +internals+))

(let ((missing (%missing-internals)))
  (when missing
    (cerror "Load the backend anyway."
            "http-server-backend-hunchentoot: this Hunchentoot or Clack lacks ~
~{~{~A::~A~*~}~^, ~} (tested with Hunchentoot 1.3.1, ~
clack-handler-hunchentoot 0.5.0)"
            missing)))

(defclass hunchentoot-backend (http-server-backend)
  ((max-thread-count :initarg :max-thread-count :initform nil
                     :reader backend-max-thread-count)
   (max-accept-count :initarg :max-accept-count :initform nil
                     :reader backend-max-accept-count)
   (read-timeout :initarg :read-timeout :initform 20
                 :reader backend-read-timeout)
   (write-timeout :initarg :write-timeout :initform 20
                  :reader backend-write-timeout)
   (ssl-client-ca :initarg :ssl-client-ca :initform nil
                  :reader backend-ssl-client-ca)
   (ssl-client-verify :initarg :ssl-client-verify :initform nil
                      :reader backend-ssl-client-verify))
  (:documentation "Worker cap (#26): one thread per connection.  Over
MAX-THREAD-COUNT (Hunchentoot default 100) a connection waits for a thread
until MAX-ACCEPT-COUNT connections are open (default MAX-THREAD-COUNT + 20),
then gets 503 \"too many request threads\".  NIL keeps Hunchentoot's default.
SSL-CLIENT-CA: PEM file of the CAs a TLS client certificate must come from;
a handshake without one fails (mutual TLS).  NIL: no client certificate asked.
SSL-CLIENT-VERIFY: :REQUIRED (the default with a CA) or :OPTIONAL (asked for
and verified when sent; a request without one still gets through, and a
router route with :CLIENT-CERT :REQUIRED answers 403)."))

(defclass hunchentoot-server (http-server)
  ((acceptor :initform nil :accessor %acceptor)
   (ssl-cert :initarg :ssl-cert :initform nil :reader %ssl-cert)
   (ssl-key :initarg :ssl-key :initform nil :reader %ssl-key)
   (backlog :initarg :backlog :initform nil :reader %backlog)
   (read-timeout :initarg :read-timeout :initform 20 :reader %read-timeout)
   (write-timeout :initarg :write-timeout :initform 20 :reader %write-timeout)
   (taskmaster-args :initarg :taskmaster-args :initform nil
                    :reader %taskmaster-args)
   (ssl-client-ca :initarg :ssl-client-ca :initform nil :reader %ssl-client-ca)
   (ssl-client-verify :initarg :ssl-client-verify :initform nil
                      :reader %ssl-client-verify)))

(defun make-hunchentoot-backend (&key max-thread-count max-accept-count ssl-client-ca
                                   (ssl-client-verify (and ssl-client-ca :required))
                                   (read-timeout 20) (write-timeout 20))
  "MAX-THREAD-COUNT, MAX-ACCEPT-COUNT: the worker cap (see HUNCHENTOOT-BACKEND).
Hunchentoot counts the new connection too: MAX-ACCEPT-COUNT must exceed
MAX-THREAD-COUNT.  SSL-CLIENT-CA: CA file for mutual TLS (needs :SSL-CERT and
:SSL-KEY on SERVE).  SSL-CLIENT-VERIFY: :REQUIRED or :OPTIONAL (see
HUNCHENTOOT-BACKEND).  READ-TIMEOUT: seconds a client may send nothing, between
requests or inside one; NIL: no limit.  WRITE-TIMEOUT: seconds a client may take
nothing of a reply before its connection is closed; NIL: no limit."
  (check-type max-thread-count (or null (integer 1)))
  (check-type ssl-client-verify (member nil :optional :required))
  (check-type read-timeout (or null (real (0))))
  (check-type write-timeout (or null (real (0))))
  (when (and ssl-client-verify (null ssl-client-ca))
    (error 'http-server-start-error
           :message ":SSL-CLIENT-VERIFY needs :SSL-CLIENT-CA"))
  (check-type max-accept-count (or null (integer 1)))
  (when (and max-thread-count max-accept-count
             (<= max-accept-count max-thread-count))
    (error 'http-server-start-error
           :message "MAX-ACCEPT-COUNT must be greater than MAX-THREAD-COUNT"))
  (make-instance 'hunchentoot-backend
                 :max-thread-count max-thread-count
                 :max-accept-count max-accept-count
                 :read-timeout read-timeout
                 :write-timeout write-timeout
                 :ssl-client-ca (and ssl-client-ca (namestring ssl-client-ca))
                 :ssl-client-verify ssl-client-verify))

(defun use-hunchentoot-backend ()
  "Bind *HTTP-SERVER-BACKEND* to Hunchentoot. Returns the backend."
  (setf *http-server-backend* (make-hunchentoot-backend)))

;;; Response errors (http-server-protocol#16).
;;; Clack's ACCEPTOR-DISPATCH-REQUEST answers any error with a fresh 500.
;;; After the head is out that writes to a NIL stream, and Hunchentoot then
;;; ends the chunked body cleanly: the client sees a complete 200.
;;; Here: before the head → 500; after the head → log once, close the
;;; connection with no last chunk.  An empty body stays empty.

(defparameter +logger+ "HTTP-SERVER-BACKEND-HUNCHENTOOT" "The logger of this backend's lines.")

(defclass stack-acceptor-mixin ()
  ((server :initarg :server :initform nil :reader %server
           :documentation "The HUNCHENTOOT-SERVER, for its log.")
   (connections :initform nil :accessor %connections
                :documentation "The %CONNECTION of each open client connection.")
   (connections-lock :initform (stack-concurrency:make-lock)
                     :reader %connections-lock))
  (:default-initargs :request-class 'stack-request)
  (:documentation "Clack acceptor with http-server-protocol error rules."))

;;; Bad percent escapes (http-server-protocol#29).
;;; Hunchentoot's REQUEST init URL-decodes the path and the query.  A bad
;;; escape ("%ZZ", "a%2") throws to HANDLER-DONE outside any catch: an
;;; ERROR log line, then Hunchentoot's own HTML 400 without the app.
;;; Here the init sees the URI with each bad "%" escaped as "%25"; then the
;;; raw URI and query go back in.  The app gets the raw :REQUEST-URI and
;;; decides (the router answers 400).

(defclass stack-request (hunchentoot:request) ()
  (:documentation "Hunchentoot request that keeps bad percent escapes for the app."))

(defun %hex-run-p (string start n)
  (and (<= (+ start n) (length string))
       (loop for i from start below (+ start n)
             always (digit-char-p (char string i) 16))))

(defun %beyond-unicode-p (uri i)
  "True when the escape at I starts a UTF-8 sequence past U+10FFFF, which
Hunchentoot's decoder fails on (#116)."
  (let ((lead (and (%hex-run-p uri (1+ i) 2)
                   (parse-integer uri :start (1+ i) :end (+ i 3) :radix 16))))
    (and lead (<= #xF4 lead #xF7)
         (< (+ i 3) (length uri))
         (char= (char uri (+ i 3)) #\%)
         (%hex-run-p uri (+ i 4) 2)
         (<= (if (= lead #xF4) #x90 #x80)
             (parse-integer uri :start (+ i 4) :end (+ i 6) :radix 16)
             #xBF))))

(defun %escape-bad-percents (uri)
  "URI with every % that does not start an escape Hunchentoot can decode
(%XX, %uXXXX) written as %25.  URI itself when there is none."
  (flet ((bad-at-p (i)
           (or (%beyond-unicode-p uri i)
               (not (or (%hex-run-p uri (1+ i) 2)
                        (and (< (1+ i) (length uri))
                             (char= (char uri (1+ i)) #\u)
                             (%hex-run-p uri (+ i 2) 4)))))))
    (if (loop for i from 0 below (length uri)
              never (and (char= (char uri i) #\%) (bad-at-p i)))
        uri
        (with-output-to-string (out)
          (loop for i from 0 below (length uri)
                for ch = (char uri i)
                do (if (and (char= ch #\%) (bad-at-p i))
                       (write-string "%25" out)
                       (write-char ch out)))))))

(defmethod initialize-instance :around ((request stack-request)
                                        &rest args &key uri &allow-other-keys)
  (let ((safe (and (stringp uri) (%escape-bad-percents uri))))
    (if (or (null safe) (eq safe uri))
        (call-next-method)
        (progn
          (apply #'call-next-method request :uri safe args)
          (setf (slot-value request 'hunchentoot::uri) uri)
          (let ((q (position #\? uri)))
            (when q
              (setf (slot-value request 'hunchentoot::query-string)
                    (subseq uri (1+ q)))))
          request))))

(defclass stack-acceptor (stack-acceptor-mixin clack.handler.hunchentoot::clack-acceptor) ())

#-hunchentoot-no-ssl
(defclass stack-ssl-acceptor (stack-acceptor-mixin clack.handler.hunchentoot::clack-ssl-acceptor)
  ((client-context :initarg :client-context :initform nil :accessor %client-context
                   :documentation "SSL_CTX that asks for and checks a client
certificate, or NIL.")))

;;; One connection of an acceptor.

(defstruct (%connection (:constructor %make-connection (socket)))
  socket
  (raw nil)                             ; io-socket's stream on SOCKET
  (tls nil)                             ; the TLS stream over RAW
  (busy nil))

(defvar *%connection* nil
  "This worker's %CONNECTION.")

(defvar *%socket* nil
  "The accepted socket this worker is for.  A connection over the worker cap has
no %CONNECTION: its 503 is sent without one.")

;;; Mutual TLS.  Hunchentoot makes each server stream with cl+ssl on the
;;; global context; with a client CA the handshake runs on our own context
;;; (peer verification; with :REQUIRED, fail without a certificate).
;;; Every TLS request's env gets :SSL-CLIENT-CERT (DER or NIL) and
;;; :SSL-CLIENT-VERIFIED (#42).
(defvar *%peer* nil
  "This connection's TLS peer: (:STREAM tls) after the handshake, then
(:CERT der :VERIFIED flag) once read.  NIL on a plain connection.")

#-hunchentoot-no-ssl
(defmethod hunchentoot:initialize-connection-stream ((acceptor stack-ssl-acceptor) stream)
  "The TLS side of the connection is io-socket's (#140): its reads and writes
end at the acceptor's timeouts, which cl+ssl's own stream does not do, and the
server can still answer after a read timeout.  The handshake has the same
limit."
  (declare (ignore stream))
  (let ((raw (%wrap-socket acceptor))
        (ctx (%client-context acceptor)))
    (flet ((handshake ()
             (io:wrap-tls-server
              raw
              :certificate (hunchentoot:acceptor-ssl-certificate-file acceptor)
              :key (hunchentoot:acceptor-ssl-privatekey-file acceptor)
              :password (hunchentoot:acceptor-ssl-privatekey-password acceptor)
              :handshake-timeout (hunchentoot:acceptor-read-timeout acceptor))))
      (let ((tls (if ctx
                     (cl+ssl:with-global-context (ctx) (handshake))
                     (handshake))))
        (setf *%peer* (list :stream (io:tls-stream-ssl-stream tls)))
        (when *%connection*
          (setf (%connection-tls *%connection*) tls))
        tls))))

(defun %peer-env (env)
  "ENV plus the TLS client certificate keys, on a TLS connection."
  (let ((peer *%peer*))
    (cond
      ((null peer) env)
      (t
       (when (getf peer :stream)
         (multiple-value-bind (der verified)
             (ignore-errors
              (cl-stack-ssl:ssl-peer-certificate
               (cl-stack-ssl:ssl-stream-handle (getf peer :stream))))
           (setf peer (list :cert der :verified (and der verified t))
                 *%peer* peer)))
       (list* :ssl-client-cert (getf peer :cert)
              :ssl-client-verified (getf peer :verified)
              env)))))

#-hunchentoot-no-ssl
(defmethod hunchentoot:stop :after ((acceptor stack-ssl-acceptor) &key soft)
  (declare (ignore soft))
  (let ((ctx (%client-context acceptor)))
    (when ctx
      (setf (%client-context acceptor) nil)
      (cl+ssl:ssl-ctx-free ctx))))

(defun %clack-acceptor-class (&key ssl)
  (if ssl
      #-hunchentoot-no-ssl 'stack-ssl-acceptor #+hunchentoot-no-ssl nil
      'stack-acceptor))

(defun %abort-connection (&key (flush t))
  "Leave PROCESS-CONNECTION without finishing the response.
The stream is closed with :ABORT T here, so a chunked body gets no last chunk
and a Content-Length body stays short: Hunchentoot 1.3.1.1 closes without
:ABORT in its cleanup, which would end the chunked body as if complete.
FLUSH NIL: the client takes nothing more, so what is unsent is dropped."
  (let ((stream hunchentoot::*hunchentoot-stream*)
        (raw (and *%connection* (%connection-raw *%connection*))))
    ;; as in Hunchentoot's own cleanup: the peer may be gone already
    (when flush
      (ignore-errors (finish-output stream)))
    (ignore-errors (close stream :abort t))
    (when (and raw (not flush))
      (ignore-errors (close raw :abort t))))
  (throw '%abort-connection nil))

;;; Unread request body, Connection: close (#35).
;;; Hunchentoot reads the next request where the app stopped reading: an
;;; unread body parses as a bad request (400, close).  It also keeps the
;;; connection open when the app says Connection: close.  Here, after each
;;; response:
;;; - a rest up to *UNREAD-BODY-DRAIN-LIMIT* is read and dropped; the
;;;   connection stays open;
;;; - a bigger rest, or Connection: close from the app, closes it.  When
;;;   the rest is known before the head, the head says Connection: close.
;;;   Up to *UNREAD-BODY-DISCARD-LIMIT* of a Content-Length rest is read
;;;   first, so a client still sending gets the reply, not a reset.

(defvar *unread-body-drain-limit* (* 64 1024)
  "Unread request body octets dropped to keep the connection open.")

(defvar *unread-body-discard-limit* (* 16 1024 1024)
  "Unread Content-Length body octets read before closing the connection.")

(defstruct (%exchange (:constructor %make-exchange (body length chunked)))
  body length chunked (close nil)
  (fault nil)                  ; the REQUEST-BODY-ERROR %APP-BODY signalled
  (unsent 0)) ; octets a streamed body still owes its Content-Length (#116)

(defvar *%exchange* nil "The request being answered on this connection.")

(defvar *%request-text* nil
  "A string output stream that gets this connection's request heads, as
HUNCHENTOOT:*HEADER-STREAM*: Hunchentoot itself hands on only the keyword it
found for the method, whatever its case (#116).")

(defun %known-rest (exchange)
  "Unread body octets: an integer, or NIL when unknown (chunked)."
  (let ((body (%exchange-body exchange))
        (length (%exchange-length exchange)))
    (cond ((null body) 0)
          (length (max 0 (- length (flex:flexi-stream-position body))))
          ((%exchange-chunked exchange) nil)
          (t 0))))

(defun %settle-head ()
  "Before the head: note the app's Connection: close; announce one for a
rest over the drain limit and for a client that stopped sending."
  (let ((exchange *%exchange*))
    (when exchange
      (when (connection-close-p (hunchentoot:header-out :connection))
        (setf (%exchange-close exchange) t))
      (let ((rest (%known-rest exchange)))
        (when (and rest (> rest *unread-body-drain-limit*))
          (setf (%exchange-close exchange) t)))
      (when (%exchange-close exchange)
        (setf (hunchentoot:header-out :connection) "close")))))

(defun %drop-octets (stream count)
  "Read and drop up to COUNT octets of STREAM.  True when it ended first."
  (let ((buffer (make-array (min count 8192) :element-type '(unsigned-byte 8))))
    (loop while (plusp count)
          do (let* ((want (min count (length buffer)))
                    (got (read-sequence buffer stream :end want)))
               (decf count got)
               (when (< got want) (return-from %drop-octets t))))
    nil))

(defun %drain-p (exchange)
  "Drop a small rest of EXCHANGE's body.  True when the connection may stay."
  (let ((body (%exchange-body exchange))
        (rest (%known-rest exchange)))
    (handler-case
        (cond ((null rest)
               (%drop-octets body (1+ *unread-body-drain-limit*)))
              ((> rest *unread-body-drain-limit*) nil)
              (t (%drop-octets body rest) t))
      (error () nil))))

(defmethod hunchentoot:reset-connection-stream :around
    ((acceptor stack-acceptor-mixin) stream)
  (declare (ignore stream))
  (let ((exchange *%exchange*))
    (setf *%exchange* nil
          hunchentoot:*header-stream* (or hunchentoot:*header-stream* *%request-text*))
    (if (or (null exchange) (not hunchentoot::*close-hunchentoot-stream*))
        (call-next-method)
        (let ((close (or (%exchange-close exchange)
                         (/= 0 (%exchange-unsent exchange))
                         hunchentoot::*finish-processing-socket*
                         (not (%drain-p exchange))))
              (socket-stream (call-next-method)))
          (when close
            (setf hunchentoot::*finish-processing-socket* t)
            (let ((rest (%known-rest exchange)))
              (when (and rest (plusp rest))
                (ignore-errors
                 (%drop-octets socket-stream
                               (min rest *unread-body-discard-limit*))))))
          socket-stream))))

;;; Connection: close over TLS (#38).  Hunchentoot ends a connection with
;;; CLOSE :ABORT T, and cl+ssl skips SSL_shutdown on abort: no close_notify.
;;; A client that checks for truncation (OpenSSL 3, Python ssl) then fails
;;; with "unexpected eof" and may drop what it read.  Here a TLS connection
;;; that ends after a response is closed normally: flush, close_notify,
;;; then the socket.  Hunchentoot's own close then finds it closed.

#-hunchentoot-no-ssl
(defun %close-tls (stream)
  "Close the TLS STREAM with a close_notify.  Best effort, like Hunchentoot's
own close: a peer already gone is no error here, and Hunchentoot's abort
close frees what is left."
  (handler-case (close stream)
    (error () nil)))

#-hunchentoot-no-ssl
(defmethod hunchentoot:reset-connection-stream :around
  ((acceptor stack-ssl-acceptor) stream)
  (declare (ignore stream))
  (let ((tls (call-next-method)))
    (when (and hunchentoot::*finish-processing-socket*
               hunchentoot::*close-hunchentoot-stream*)
      (%close-tls tls))
    tls))

;;; Idle keep-alive connections on stop (#80).  A worker waits for the
;;; next request until the read timeout or the client closes: STOP alone
;;; left it running.  Each connection is listed on its acceptor; STOP
;;; shuts down the socket of every one not inside a request, so its worker
;;; reads EOF and ends.  A busy one ends after its request, when
;;; Hunchentoot's loop sees SHUTDOWN-P.

(defun %shutdown-connection (connection)
  "Shut down CONNECTION's socket both ways.  The peer may be gone already
(ENOTCONN), which usocket does not map to its own condition types."
  (handler-case (let ((raw (%connection-raw connection)))
                  (if raw
                      (io:deadline-stream-shutdown raw)
                      (usocket:socket-shutdown (%connection-socket connection) :io)))
    (error () nil)))

(defmethod hunchentoot::handle-incoming-connection% :around
  ((taskmaster hunchentoot:one-thread-per-connection-taskmaster) socket)
  (let ((*%socket* socket))
    (call-next-method)))

(defun %wrap-socket (acceptor)
  "This worker's socket as an io-socket stream with ACCEPTOR's timeouts."
  (let* ((connection *%connection*)
         (raw (io:wrap-socket (if connection (%connection-socket connection) *%socket*)
                              :read-timeout (hunchentoot:acceptor-read-timeout acceptor)
                              :write-timeout (hunchentoot:acceptor-write-timeout acceptor))))
    (when connection
      (stack-concurrency:with-lock ((%connections-lock acceptor))
        (setf (%connection-raw connection) raw)
        (when (hunchentoot::acceptor-shutdown-p acceptor)
          (%shutdown-connection connection))))
    raw))

#-lispworks
(defmethod hunchentoot:initialize-connection-stream ((acceptor stack-acceptor) stream)
  "io-socket's stream: Lisp socket streams bound no write (#153), SBCL's on
Windows no read either (#144).  A connection over the worker cap has no worker:
its short 503 goes out on the Lisp's own stream."
  (if *%connection*
      (%wrap-socket acceptor)
      stream))

(defun %shutdown-idle-connections (acceptor)
  (stack-concurrency:with-lock ((%connections-lock acceptor))
    (dolist (connection (%connections acceptor))
      (unless (%connection-busy connection)
        (%shutdown-connection connection)))))

(defmethod hunchentoot:stop :after ((acceptor stack-acceptor-mixin) &key soft)
  (declare (ignore soft))
  (%shutdown-idle-connections acceptor))

(defmethod hunchentoot:process-request :around ((request stack-request))
  (let ((connection *%connection*))
    (if connection
        (progn
          (setf (%connection-busy connection) t)
          (unwind-protect (call-next-method)
            (setf (%connection-busy connection) nil)))
        (call-next-method))))

(defmethod hunchentoot:process-connection :around
  ((acceptor stack-acceptor-mixin) socket)
  (let* ((*%exchange* nil)
         (*%peer* nil)
         (*%request-text* (unless hunchentoot:*header-stream* ; set: the user's own
                            (make-string-output-stream)))
         (hunchentoot:*header-stream* (or hunchentoot:*header-stream* *%request-text*))
         (*%connection* (%make-connection socket)))
    (stack-concurrency:with-lock ((%connections-lock acceptor))
      (push *%connection* (%connections acceptor))
      ;; accepted just before STOP: no request will be served
      (when (hunchentoot::acceptor-shutdown-p acceptor)
        (%shutdown-connection *%connection*)))
    (unwind-protect
         (catch '%abort-connection
           (call-next-method))
      (stack-concurrency:with-lock ((%connections-lock acceptor))
        (setf (%connections acceptor)
              (delete *%connection* (%connections acceptor)))))))

(defun %client-lost-p (condition)
  "True when CONDITION says that this connection's client is gone or takes
nothing (#153), not that the app's own sockets failed."
  (and *%connection*
       (typep condition '(or io:io-write-timeout io:io-socket-error))
       (let ((stream (stream-error-stream condition)))
         (and stream
              (or (eq stream (%connection-raw *%connection*))
                  (eq stream (%connection-tls *%connection*)))))))

(defun %lost-client (acceptor condition)
  "Log the end of a connection whose client is gone, and leave it."
  (log-server-event (%server acceptor) :info +logger+ "connection closed"
                    :reason (princ-to-string condition))
  (%abort-connection :flush nil))

(defmethod hunchentoot:process-connection ((acceptor stack-acceptor-mixin) socket)
  "A client that is silent in the TLS handshake, between requests or in a
request head ends its connection, also when the stream is io-socket's: no
error.  Hunchentoot knows only usocket's timeouts."
  (declare (ignore socket))
  (handler-bind ((error
                   (lambda (e)
                     (when (%client-lost-p e)
                       (%lost-client acceptor e))))
                 (io:io-timeout
                   (lambda (e)
                     (declare (ignore e))
                     (unless (%connection-busy *%connection*)
                       (log-server-event (%server acceptor) :debug +logger+
                                         "connection timed out")
                       (throw '%abort-connection nil)))))
    (call-next-method)))

;;; Request framing (#57, RFC 9112 6.3).  Hunchentoot 1.3.1 serves a
;;; request with both Content-Length and Transfer-Encoding (chunked wins:
;;; the rest runs as a second request), joins duplicate Content-Length
;;; values with ",", passes a negative one on, and keeps a header name with
;;; a space before the colon as another header.  Behind a proxy that reads
;;; the length the other way, that is request smuggling.  Here such a
;;; request gets 400 and the connection closes; the app is not called.

(defun %token-char-p (char)
  (or (alphanumericp char) (find char "!#$%&'*+-.^_`|~")))

(defun %framing-problem (headers)
  "Why HEADERS (Hunchentoot's HEADERS-IN alist) leave the request length
unclear, or NIL."
  (let ((length (cdr (assoc :content-length headers)))
        (te (assoc :transfer-encoding headers)))
    (cond
      ((find-if-not (lambda (name)
                      (let ((s (string name)))
                        (and (plusp (length s)) (every #'%token-char-p s))))
                    headers :key #'car)
       "bad header name")
      ((and length te) "Content-Length with Transfer-Encoding")
      ((null length) nil)
      ((not (and (stringp length)
                 (plusp (length length))
                 (every #'digit-char-p length)))
       "bad or repeated Content-Length"))))

(defun %other-case-method-p (request)
  "True when the client's method is the one REQUEST names in another case: get
is not GET (#116, RFC 9110 9.1).  Stops recording the head."
  (when *%request-text*
    (setf hunchentoot:*header-stream* nil)
    (let ((head (get-output-stream-string *%request-text*))
          (method (symbol-name (hunchentoot:request-method request))))
      (not (eql 0 (search method head :end2 (min (length method) (length head))))))))

(defun %refuse (acceptor status text problem)
  "STATUS with TEXT, Connection: close, without the app."
  (log-refused-request (%server acceptor) +logger+ status problem)
  (setf *%exchange* (%make-exchange nil nil nil)
        (%exchange-close *%exchange*) t
        (hunchentoot:return-code*) status
        (hunchentoot:content-type*) "text/plain"
        (hunchentoot:header-out :connection) "close")
  text)

(defmethod hunchentoot:acceptor-dispatch-request :around
  ((acceptor stack-acceptor-mixin) request)
  (with-request-span (:method (symbol-name (hunchentoot:request-method request))
                      :target (hunchentoot:request-uri request)
                      :peer-addr (hunchentoot:remote-addr request)
                      :peer-port (hunchentoot:remote-port request)
                      :server (%server acceptor)
                      :headers (hunchentoot:headers-in request))
    (call-next-method)))

(defun %octet-raw-body (env)
  "Clack's :RAW-BODY is Hunchentoot's content stream: a flexi-stream of
Latin-1 characters, so the body was read as Latin-1 text (#71). Switch it
to octets; REQUEST-BODY-OCTETS / -TEXT then decode with the request charset,
else UTF-8."
  (let ((raw (getf env :raw-body)))
    (when (typep raw 'flex:flexi-stream)
      (setf (flex:flexi-stream-element-type raw) 'flex:octet))
    env))

(defun %socket-timeout-p (condition)
  "True when CONDITION is a read timeout: io-socket's (TLS) or this Lisp's,
which usocket knows."
  (or (typep condition 'io:io-read-timeout)
      (handler-case (usocket:with-mapped-conditions () (error condition))
        (usocket:timeout-error () t)
        (error () nil))))

(defun %app-body (exchange raw)
  "RAW as the app reads it: a read timeout is REQUEST-BODY-TIMEOUT (#132), broken
chunked framing REQUEST-BODY-ERROR (#162).  Both end the connection.  The rest of
the body is given up, not waited for."
  (flet ((fail (condition)
           (setf (%exchange-close exchange) t
                 (%exchange-body exchange) nil
                 (%exchange-fault exchange) condition)
           (error condition)))
    (make-request-body-stream
     raw
     (lambda (e)
       (cond ((%socket-timeout-p e)
              (fail (make-condition 'request-body-timeout :cause e)))
             ((typep e 'chunga:input-chunking-body-corrupted)
              (fail (make-condition 'request-body-error
                                    :message "malformed chunked request body"
                                    :cause e))))))))

(defmethod hunchentoot:acceptor-dispatch-request
    ((acceptor stack-acceptor-mixin) request)
  (let ((other-case-p (%other-case-method-p request)) ; first: it ends the recording (#151)
        (problem (%framing-problem (hunchentoot:headers-in request))))
    ;; No Server header naming the software (#111): Hunchentoot adds
    ;; "Hunchentoot <version>" unless :SERVER is set to NIL.  The app's
    ;; own :SERVER still goes out.
    (setf (hunchentoot:header-out :server) nil)
    (when problem
      (return-from hunchentoot:acceptor-dispatch-request
        (%refuse acceptor hunchentoot:+http-bad-request+ "Bad Request" problem)))
    (when other-case-p
      (return-from hunchentoot:acceptor-dispatch-request
        (%refuse acceptor hunchentoot:+http-not-implemented+ "Not Implemented"
                 "unknown method"))))
  (let ((app (clack.handler.hunchentoot::acceptor-app acceptor))
        (env (%peer-env
              (clack.handler.hunchentoot::acceptor-handle-request acceptor request)))
        (hunchentoot:*catch-errors-p* nil))
    (%octet-raw-body env)
    ;; Clack takes it from the Host field; it is the port the server listens on
    ;; (#134).
    (setf (getf env :server-port) (server-port (%server acceptor)))
    (setf *%exchange* (%make-exchange (getf env :raw-body)
                                      (getf env :content-length)
                                      (hunchentoot::input-chunking-p)))
    (when (getf env :raw-body)
      (setf (getf env :raw-body) (%app-body *%exchange* (getf env :raw-body))))
    ;; A chunked body ends at its last chunk (#41).  Hunchentoot leaves
    ;; EOF-AFTER-LAST-CHUNK off: a read past the end then read the socket,
    ;; and blocked on the next request's bytes.
    (when (hunchentoot::input-chunking-p)
      (setf (chunga:chunked-input-stream-eof-after-last-chunk
             hunchentoot::*hunchentoot-stream*)
            t))
    (flet ((respond ()
             (%handle-response (funcall app env))
             ;; Nothing sent (empty body): an empty string keeps Hunchentoot
             ;; from substituting its status page.
             (if hunchentoot::*headers-sent* nil ""))
           (error-reply (status text)
             (setf (hunchentoot:return-code*) status
                   (hunchentoot:content-type*) "text/plain")
             (note-response-status status)
             (%settle-head)
             text))
      (if (clack.handler.hunchentoot::acceptor-debug acceptor)
          (respond)
          (handler-case (respond)
            (error (e)
              (when (%client-lost-p e)
                (%lost-client acceptor e))
              (let ((late hunchentoot::*headers-sent*)
                    (client-p (eq e (%exchange-fault *%exchange*))))
                (when (or late (not client-p))
                  (log-app-error (%server acceptor) +logger+ e :late late))
                (cond (late (%abort-connection))
                      (client-p              ; the client's fault, not the app's (#163)
                       (let ((status (request-body-error-status e)))
                         (log-refused-request (%server acceptor) +logger+ status
                                              (princ-to-string e))
                         (error-reply status (if (= status hunchentoot:+http-request-time-out+)
                                                 "Request Timeout"
                                                 "Bad Request"))))
                      (t
                       (error-reply hunchentoot:+http-internal-server-error+
                                    "Internal Server Error"))))))))))

;;; Response writing (#18).  Clack's HANDLE-RESPONSE wraps its writes in
;;; HANDLER-CASE TYPE-ERROR and only prints "Error when writing to socket",
;;; so a bad chunk ended the body cleanly.  Same conversion here, minus
;;; that: a bad chunk signals into ACCEPTOR-DISPATCH-REQUEST above.

(defun %chunk-octets (chunk start end)
  "CHUNK (string or octet vector) as octets.  Anything else is a TYPE-ERROR."
  (etypecase chunk
    (string
     (flex:string-to-octets
      chunk :start start :end end
      :external-format hunchentoot:*hunchentoot-default-external-format*))
    ((vector (unsigned-byte 8))
     (if (and (zerop start) (= end (length chunk)))
         chunk
         (subseq chunk start end)))))

(defun %content-length (value)
  "The app's :CONTENT-LENGTH as an integer: an integer or a string of
digits (#107).  Anything else is an app error before the head."
  (etypecase value
    ((integer 0) value)
    (string (if (and (plusp (length value)) (every #'digit-char-p value))
                (parse-integer value)
                (error 'type-error :datum value
                                   :expected-type '(integer 0))))))

(defun %set-headers (status headers)
  (setf (hunchentoot:return-code*) status
        ;; not Hunchentoot's default text/html: the app's or none (#116)
        (hunchentoot:content-type*) nil)
  (loop for (k v) on headers by #'cddr
        do (cond
             ((eq k :set-cookie)
              (rplacd (last (hunchentoot:headers-out*)) (list (cons k v))))
             ((eq k :content-type) (setf (hunchentoot:content-type*) v))
             ((eq k :content-length) (setf (hunchentoot:content-length*) (%content-length v)))
             ((hunchentoot:header-out k)
              (setf (hunchentoot:header-out k)
                    (format nil "~A, ~A" (hunchentoot:header-out k) v)))
             (t (setf (hunchentoot:header-out k) v))))
  (note-response-status status)
  (%settle-head))

(defun %no-content-p (status)
  (or (<= 100 status 199) (= status 204) (= status 304)))

(defun %streaming-writer (status)
  "Send the head; the writer counts what a Content-Length still asks for:
RESET-CONNECTION-STREAM closes a connection whose body came up short (#116)."
  (let* ((out (hunchentoot:send-headers))
         (exchange *%exchange*)
         (no-content (%no-content-p status))
         (counted (and (hunchentoot:content-length*) (not no-content))))
    (when counted
      (setf (%exchange-unsent exchange) (hunchentoot:content-length*)))
    (lambda (body &key (start 0) end close)
      (when body
        (let ((octets (%chunk-octets body start (or end (length body)))))
          (when counted
            (decf (%exchange-unsent exchange) (length octets)))
          (unless no-content
            (write-sequence octets out))))
      (if close (finish-output out) (force-output out)))))

(defun %send-chunks (status headers chunks)
  "The whole body, octet vectors, with its Content-Length.  HEAD keeps the
app's own: the head says what GET would send (#107, RFC 9110 9.3.2)."
  (unless (or (%no-content-p status)
              (and (eq (hunchentoot:request-method*) :head)
                   (getf headers :content-length)))
    (setf (hunchentoot:content-length*) (reduce #'+ chunks :key #'length)))
  (let ((out (hunchentoot:send-headers)))
    (unless (%no-content-p status)
      (dolist (chunk chunks)
        (write-sequence chunk out)))
    (finish-output out)))

(defun %normal-response (response)
  (destructuring-bind (status headers &optional (body nil body-p)) response
    ;; Fail before the head: the client gets a 500, not a cut body.
    ;; Hunchentoot answers a missing file itself, with its 404 page (#127).
    (let ((chunks (etypecase body
                    (list (mapcar (lambda (chunk) (%chunk-octets chunk 0 (length chunk)))
                                  body))
                    ((vector (unsigned-byte 8)) (list body))
                    (pathname (response-body-length body) nil))))
      (%set-headers status headers)
      (cond
        ((not body-p) (%streaming-writer status))
        ((and (pathnamep body) (not (%no-content-p status))) ; no file on a 304 (#160)
         (hunchentoot:handle-static-file body (getf headers :content-type)))
        (t (%send-chunks status headers chunks))))))

(defun %handle-response (response)
  "Send a Clack RESPONSE (list or streaming function) through Hunchentoot."
  (etypecase response
    (list ;; no body: complete, not the start of a stream (#116)
     (%normal-response (if (cddr response)
                           response
                           (list (first response) (second response) nil))))
    (function (funcall response #'%normal-response)))
  (values))

;;; Stop (#20).  Hunchentoot's ACCEPT-CONNECTIONS closes the listener when
;;; its loop sees SHUTDOWN-P.  A stop soon after start can set SHUTDOWN-P
;;; before the loop's first check: the listener is closed before STOP's
;;; wake-up connect, which is refused and logged as an error.  Here the
;;; loop leaves the listener open on a normal exit; STOP closes it after
;;; joining the loop.  Same loop otherwise.

#-lispworks
(defmethod hunchentoot:accept-connections ((acceptor stack-acceptor-mixin))
  (let ((listener (hunchentoot::acceptor-listen-socket acceptor))
        (done nil))
    (unwind-protect
         (progn
           (loop
             (hunchentoot::with-lock-held
                 ((hunchentoot::acceptor-shutdown-lock acceptor))
               (when (hunchentoot::acceptor-shutdown-p acceptor)
                 (return)))
             (when (usocket:wait-for-input listener :ready-only t)
               (let ((client (handler-case (usocket:socket-accept listener)
                               (usocket:connection-aborted-error () nil))))
                 (when client
                   (hunchentoot:handle-incoming-connection
                    (hunchentoot::acceptor-taskmaster acceptor) client)))))
           (setf done t))
      (unless done
        (usocket:socket-close listener)))))

;;; A port in use (#105).  Hunchentoot listens with SO_REUSEADDR.  On
;;; Windows that lets a second socket bind an address and port another one
;;; listens on: START returned a server and nothing was signalled.  There
;;; the listener is made without it, which usocket 0.9.0.5 turns into
;;; SO_EXCLUSIVEADDRUSE: a port in use, the wildcard address over a specific
;;; one included, fails the bind, an HTTP-SERVER-BIND-ERROR.

#+(or windows win32)
(defmethod hunchentoot:start-listening ((acceptor stack-acceptor-mixin))
  (when (hunchentoot::acceptor-listen-socket acceptor)
    (error "acceptor ~A is already listening" acceptor))
  (setf (hunchentoot::acceptor-listen-socket acceptor)
        (usocket:socket-listen (or (hunchentoot:acceptor-address acceptor)
                                   usocket:*wildcard-host*)
                               (hunchentoot:acceptor-port acceptor)
                               :reuseaddress nil
                               :backlog (hunchentoot:acceptor-listen-backlog acceptor)
                               :element-type '(unsigned-byte 8)))
  (values))

;;; The address asked for (#151).  usocket's CCL listener takes localhost as
;;; ::1, its ABCL one takes 0.0.0.0 as :: and with it IPv6 connections;
;;; io-socket's binds the name's first address, in that address's own family.
#+(and (or ccl abcl) (not (or windows win32)))
(defmethod hunchentoot:start-listening ((acceptor stack-acceptor-mixin))
  (when (hunchentoot::acceptor-listen-socket acceptor)
    (error "acceptor ~A is already listening" acceptor))
  (let ((socket (io:socket-listener-socket
                 (io:socket-listen (or (hunchentoot:acceptor-address acceptor) "0.0.0.0")
                                   (hunchentoot:acceptor-port acceptor)
                                   :backlog (hunchentoot:acceptor-listen-backlog
                                             acceptor)))))
    ;; usocket waits and accepts on the channel's blocking java.net.ServerSocket.
    #+abcl
    (let ((channel (usocket:socket socket)))
      (java:jcall "configureBlocking" channel java:+true+)
      (setf socket (usocket:make-stream-server-socket
                    (java:jcall "socket" channel) :element-type '(unsigned-byte 8))))
    (setf (hunchentoot::acceptor-listen-socket acceptor) socket))
  (values))

(defmethod backend-make-server ((backend hunchentoot-backend)
                                &key (host "127.0.0.1") (port 8080) app
                                  ssl-cert ssl-key backlog log)
  (unless app
    (error 'http-server-start-error :message "APP is required"))
  ;; TLS (#124): both files or neither; never a plaintext listener when TLS
  ;; or client certificates were asked for.
  (unless (eq (null ssl-cert) (null ssl-key))
    (error 'http-server-start-error
           :message "Hunchentoot TLS needs both :ssl-cert and :ssl-key"))
  (when (and (backend-ssl-client-ca backend) (not ssl-cert))
    (error 'http-server-start-error
           :message "Hunchentoot client certificates need :ssl-cert and :ssl-key"))
  (make-instance 'hunchentoot-server
                 :host host :port port :app app :log log :backlog backlog
                 :read-timeout
                 (backend-read-timeout backend)
                 :write-timeout
                 (backend-write-timeout backend)
                 :taskmaster-args
                 (append
                  (let ((n (backend-max-thread-count backend)))
                    (and n (list :max-thread-count n)))
                  (let ((n (backend-max-accept-count backend)))
                    (and n (list :max-accept-count n))))
                 :ssl-cert ssl-cert :ssl-key ssl-key
                 :ssl-client-ca (backend-ssl-client-ca backend)
                 :ssl-client-verify (backend-ssl-client-verify backend)))

(defun %note-bound-address (server acceptor)
  "SERVER-HOST and SERVER-PORT become what the OS bound (#75), as Python's
server_address: port 0 and a host name are resolved now."
  #-lispworks
  (multiple-value-bind (address port)
      (usocket:get-local-name (hunchentoot::acceptor-listen-socket acceptor))
    (reinitialize-instance server :host (usocket:host-to-hostname address)
                                  :port port))
  #+lispworks                           ; no usocket listener there
  (reinitialize-instance server :port (hunchentoot:acceptor-port acceptor)))

(defmethod start ((server hunchentoot-server) &key (background t))
  (when (running-p server)
    (return-from start server))
  (let* ((ssl (and (%ssl-cert server) (%ssl-key server)))
         (class (%clack-acceptor-class :ssl ssl)))
    (unless class
      (error 'http-server-start-error
             :message "Hunchentoot was built without SSL (:hunchentoot-no-ssl)"))
    (clack.handler.hunchentoot::initialize)
    (let ((acceptor
            (apply #'make-instance class
                   :app (server-app server)
                   :server
                   server
                   :address (server-host server)
                   :port (server-port server)
                   :access-log-destination nil
                   :message-log-destination (or (server-log server) *error-output*)
                   :persistent-connections-p t
                   :read-timeout
                   (%read-timeout server)
                   :write-timeout
                   (%write-timeout server)
                   :taskmaster (apply #'make-instance
                                      'hunchentoot:one-thread-per-connection-taskmaster
                                      (%taskmaster-args server))
                   (append
                    (and (%backlog server)
                         (list :listen-backlog (%backlog server)))
                    (if ssl
                        (list* :ssl-certificate-file (%ssl-cert server)
                               :ssl-privatekey-file (%ssl-key server)
                               (and (%ssl-client-ca server)
                                    (list :client-context
                                          (cl-stack-ssl:make-tls-server-context
                                           :client-ca (%ssl-client-ca server)
                                           :client-verify (%ssl-client-verify server)))))
                        (list :error-template-directory nil))))))
      (handler-case
          (progn
            (hunchentoot:start acceptor)
            (setf (%acceptor server) acceptor)
            (%note-bound-address server acceptor)
            (setf (running-p server) t))
        (error (e)
          (error 'http-server-bind-error
                 :message (format nil "hunchentoot start failed: ~a" e))))))
  (unless background
    (wait-until-stopped server))
  server)

(defmethod stop ((server hunchentoot-server) &key soft)
  (let ((acceptor (%acceptor server)))
    (when acceptor
      (handler-case
          (hunchentoot:stop acceptor :soft (not (null soft)))
        (error (e)
          (warn "hunchentoot stop: ~a" e)))
      (setf (%acceptor server) nil)
      (setf (running-p server) nil)))
  server)

(use-hunchentoot-backend)
