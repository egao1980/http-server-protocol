(in-package #:http-server-backend-woo)

;;; Woo runs its libev loop in the calling thread — BACKGROUND starts a BT thread.

(defclass woo-backend (http-server-backend)
  ((ssl-client-ca :initarg :ssl-client-ca :initform nil :reader backend-ssl-client-ca)
   (ssl-client-verify :initarg :ssl-client-verify :initform nil
                      :reader backend-ssl-client-verify))
  (:documentation "SSL-CLIENT-CA: PEM file of the CAs a TLS client certificate must
come from.  SSL-CLIENT-VERIFY: :REQUIRED (the default with a CA; a handshake
without one fails) or :OPTIONAL (asked for and verified when sent)."))

(defclass woo-server (http-server)
  ((backlog :initarg :backlog :initform nil :reader %backlog)
   (ssl-cert :initarg :ssl-cert :initform nil :reader %ssl-cert)
   (ssl-key :initarg :ssl-key :initform nil :reader %ssl-key)
   (ssl-client-ca :initarg :ssl-client-ca :initform nil :reader %ssl-client-ca)
   (ssl-client-verify :initarg :ssl-client-verify :initform nil
                      :reader %ssl-client-verify)
   (thread :initform nil :accessor %thread)
   (failure :initform nil :accessor %failure
            :documentation "The condition that ended the loop, if any.")))

(defun make-woo-backend (&key ssl-client-ca
                           (ssl-client-verify (and ssl-client-ca :required)))
  "SSL-CLIENT-CA, SSL-CLIENT-VERIFY: mutual TLS (see WOO-BACKEND); need
:SSL-CERT and :SSL-KEY on SERVE."
  (check-type ssl-client-verify (member nil :optional :required))
  (when (and ssl-client-verify (null ssl-client-ca))
    (error 'http-server-start-error
           :message ":SSL-CLIENT-VERIFY needs :SSL-CLIENT-CA"))
  (make-instance 'woo-backend
                 :ssl-client-ca (and ssl-client-ca (namestring ssl-client-ca))
                 :ssl-client-verify ssl-client-verify))

(defun use-woo-backend ()
  "Bind *HTTP-SERVER-BACKEND* to Woo. Returns the backend."
  (setf *http-server-backend* (make-woo-backend)))

(defmethod backend-make-server ((backend woo-backend)
                                &key (host "127.0.0.1") (port 8080) app
                                  ssl-cert ssl-key backlog log)
  (unless app
    (error 'http-server-start-error :message "APP is required"))
  #+win32
  (error 'http-server-start-error
         :message "Woo backend is Unix-only (libev)")
  ;; TLS (#23): both files or neither; never a plaintext listener when TLS
  ;; was asked for.
  (when (or ssl-cert ssl-key)
    (unless (and ssl-cert ssl-key)
      (error 'http-server-start-error
             :message "Woo TLS needs both :ssl-cert and :ssl-key"))
    #+woo-no-ssl
    (error 'http-server-start-error
           :message "Woo was built without TLS (:woo-no-ssl)"))
  (when (and (backend-ssl-client-ca backend) (not ssl-cert))
    (error 'http-server-start-error
           :message "Woo client certificates need :ssl-cert and :ssl-key"))
  (make-instance 'woo-server :host host :port port :app app :log log
                             :backlog backlog :ssl-cert ssl-cert :ssl-key ssl-key
                             :ssl-client-ca (backend-ssl-client-ca backend)
                             :ssl-client-verify (backend-ssl-client-verify backend)))

;;; Response errors (README "Response errors", #19).
;;; Woo answers an app error after the head with a second 500 head on the
;;; same connection, and its writer takes any vector (unsafe code).  The
;;; app is wrapped: before the head → 500; after the head → log once, close
;;; the socket once the buffered bytes are out (no last chunk).

(defun %check-chunk (chunk)
  (unless (typep chunk '(or null string (vector (unsigned-byte 8))))
    (error 'type-error :datum chunk
                       :expected-type '(or null string (vector (unsigned-byte 8))))))

(defun %check-response (response)
  "Fail before the head: a list body must hold strings and octet vectors only,
a pathname body must name a file that opens (#127)."
  (when (and (consp response) (cddr response))
    (let ((body (third response)))
      (typecase body
        (list
         (dolist (chunk body)
           (unless (typep chunk '(or string (vector (unsigned-byte 8))))
             (error 'type-error :datum chunk
                                :expected-type '(or string (vector (unsigned-byte 8)))))))
        (pathname (response-body-length body)))))
  response)

;;; Body shapes (#107).  Woo's writer sets :CONTENT-LENGTH in the app's own
;;; header list (a quoted constant in most apps) and counts only the strings
;;; of a list body for an HTTP/1.0 Content-Length.  So Woo gets a fresh header
;;; list, and a list body holding octet vectors as one octet vector.

(defun %list-octets (chunks)
  "CHUNKS (strings, UTF-8, and octet vectors) as one octet vector."
  (let* ((parts (mapcar (lambda (chunk)
                          (if (stringp chunk) (encoding-protocol:encode chunk) chunk))
                        chunks))
         (out (make-array (reduce #'+ parts :key #'length)
                          :element-type '(unsigned-byte 8)))
         (start 0))
    (dolist (part parts out)
      (replace out part :start1 start)
      (incf start (length part)))))

;;; HEAD (#123, RFC 9110 9.3.2): the head only.  An empty octet vector makes
;;; Woo send the head with the given Content-Length and nothing else.  A
;;; streamed body of unknown length gets its chunked head, its chunks are
;;; dropped and the connection closes at the end, as after a streamed GET.

(defun %head-request-p (env)
  (eq (getf env :request-method) :head))

(defun %no-content-p (status)
  "A reply with STATUS never has a body (RFC 9110 6.4.1)."
  (or (<= 100 status 199) (= status 204) (= status 304)))

(defun %head-response (status headers body body-p)
  (let ((length (or (getf headers :content-length)
                    (and body (response-body-length body)))))
    (cond
      (length
       (setf (getf headers :content-length) length)
       (list status headers (make-array 0 :element-type '(unsigned-byte 8))))
      (body-p (list status headers body))
      (t (list status headers)))))

(defun %head-writer (socket writer)
  "Drops the chunks of a streamed HEAD response.  WRITER is Woo's, or NIL
when the response is already complete."
  (lambda (body &key close &allow-other-keys)
    (%check-chunk body)
    (when (and close writer) (%close-socket socket))))

(defun %woo-response (env response)
  "RESPONSE, a checked (status headers [body]), as Woo should get it.  A list
body goes as one octet vector, with a Content-Length: Woo sends a list in
chunks, an empty one too (#116)."
  (destructuring-bind (status headers &optional (body nil body-p)) response
    (let ((headers (copy-list headers)))
      (cond
        ;; No body, whatever the app gave (#160).
        ((%no-content-p status) (list status headers nil))
        ((%head-request-p env) (%head-response status headers body body-p))
        ((not body-p) (list status headers))
        ((consp body)
         (let ((octets (%list-octets body)))
           (cond ((zerop (length octets)) (list status headers nil))
                 (t (setf (getf headers :content-length) (length octets))
                    (list status headers octets)))))
        (t (list status headers body))))))

(defun %complete-response (response)
  "RESPONSE as the app returned it, with a body: without one Woo takes it for
the start of a stream (#116)."
  (if (and (consp response) (null (cddr response)))
      (list (first response) (second response) nil)
      response))

(defun %close-socket (socket &key abort)
  "Close SOCKET after the bytes already queued are written.  ABORT: without a
TLS close_notify, so the client sees that the reply was cut (#137)."
  (when (woo.ev.socket:socket-open-p socket)
    (woo.ev:with-async-writing
        (socket :write-cb (lambda (s) (woo.ev:close-socket s :abort abort))))))

(defparameter +internal-error+
  '(500 (:content-type "text/plain") ("Internal Server Error"))
  "The 500 every backend sends for an app error before the head.")

;;; Connection: close, from the app (#35) or the client (#130).  Woo decides
;;; keep-alive from the request's Connection header alone, and only when it is
;;; the one word close: it sent "Connection: keep-alive" next to the app's
;;; "close" and kept the connection.  Woo reads that header after the app
;;; returns, so the wrapper sets it on the request.  Woo never closes after a
;;; streamed body; the wrapper closes the socket after the last chunk.  (Woo
;;; reads the whole request body before the app runs: nothing is left unread.)

(defun %note-close (env head)
  "True when the connection ends with this reply: HEAD or the request says
Connection: close, or the client speaks HTTP/1.0.  Woo is told through the
request's header."
  (let* ((headers (getf env :headers))
         (close-p (or (eq (getf env :server-protocol) :http/1.0)
                      (connection-close-p (getf (second head) :connection))
                      (connection-close-p (gethash "connection" headers)))))
    (when close-p
      (setf (gethash "connection" headers) "close"))
    close-p))

(defun %closing-writer (writer socket)
  "WRITER that closes SOCKET after the last chunk."
  (lambda (body &rest args &key close &allow-other-keys)
    (apply writer body args)
    (when close (%close-socket socket))))

;;; TLS client certificate (#42): every TLS request's env gets
;;; :SSL-CLIENT-CERT (DER or NIL) and :SSL-CLIENT-VERIFIED.

(defun %peer-env (env)
  (let* ((socket (getf env :clack.io))
         (ssl (and socket (woo.ev.socket:socket-ssl-handle socket))))
    (if (and ssl (not (cffi:null-pointer-p ssl)))
        (multiple-value-bind (der verified)
            (ignore-errors (cl-stack-ssl:ssl-peer-certificate ssl))
          (list* :ssl-client-cert der
                 :ssl-client-verified (and der verified t)
                 env))
        env)))

(defun %request-env (server env)
  "Woo's ENV as the app gets it.  Woo takes :SERVER-PORT from the Host field; it
is the port SERVER listens on (#134)."
  (let ((env (%peer-env env)))
    (setf (getf env :server-port) (server-port server))
    env))

(defun %client-context (server)
  "SSL_CTX that asks for (and with :REQUIRED demands) a client certificate
from SERVER's client CA, or NIL."
  (let ((ca (%ssl-client-ca server)))
    (and ca
         (cl-stack-ssl:make-tls-server-context
          :client-ca ca :client-verify (%ssl-client-verify server)))))

(defparameter +logger+ "HTTP-SERVER-BACKEND-WOO" "The logger of this backend's lines.")

(defun %answer (server env responder)
  "Call SERVER's app with ENV and send its response through RESPONDER, Woo's.
An error before the head is a 500 (Woo's own has an empty body, #25)."
  (let ((socket (getf env :clack.io))
        (head-sent nil))
    (flet ((send (head)
             (setf head (%woo-response env (%check-response head)))
             (note-response-status (first head))
             (let ((close-p (%note-close env head))
                   (writer (funcall responder head)))
               (setf head-sent t)
               (cond
                 ((or (%head-request-p env) (%no-content-p (first head)))
                  (%head-writer socket (and (functionp writer) writer)))
                 ((functionp writer)
                  (when close-p
                    (setf writer (%closing-writer writer socket)))
                  (lambda (body &rest args)
                    (%check-chunk body)
                    (apply writer body args)))))))
      (handler-case
          (let ((response (funcall (server-app server) env)))
            (if (functionp response)
                (funcall response #'send)
                (send (%complete-response response))))
        (error (e)
          (log-app-error server +logger+ e :late head-sent)
          (cond (head-sent (%close-socket socket :abort t))
                (t (note-response-status 500)
                   (funcall responder (%woo-response env +internal-error+)))))))))

(defun %wrap-app (server)
  "SERVER's app as Woo should call it: every response is a delayed one, so one
span covers the app and its reply."
  (lambda (raw-env)
    (lambda (responder)
      (let ((env (%request-env server raw-env)))
        (with-request-span (:method (string (getf env :request-method))
                            :target (getf env :request-uri)
                            :peer-addr (getf env :remote-addr)
                            :peer-port (getf env :remote-port)
                            :server server
                            :headers (getf env :headers))
          (%answer server env responder))))))

;;; Start (#24).  The listening socket is bound here, in the caller: a bind
;;; failure is an HTTP-SERVER-BIND-ERROR from START, and connections queue
;;; in the backlog until the loop takes them.  Woo gets a dup of its fd
;;; (Woo closes what it is given).  RUNNING-P is true while the loop runs
;;; and false after any exit; a loop that fails right away fails START.

(defun %listen (server)
  "Bind and listen; return a dup of the fd for Woo.  SERVER-HOST and
SERVER-PORT become what the OS bound (#75), as Python's server_address."
  (let ((listener
          (handler-case
              (usocket:socket-listen (server-host server) (server-port server)
                                     :reuse-address t
                                     :backlog (min (or (%backlog server) 128) 128)
                                     :element-type '(unsigned-byte 8))
            (error (e)
              (error 'http-server-bind-error
                     :message (format nil "woo: cannot listen on ~A:~A: ~A"
                                      (server-host server) (server-port server) e))))))
    (unwind-protect
         (let ((fd (cffi:foreign-funcall "dup" :int (%socket-fd listener) :int)))
           (when (minusp fd)
             (error 'http-server-bind-error :message "woo: dup of the listening fd failed"))
           (multiple-value-bind (address port) (usocket:get-local-name listener)
             (reinitialize-instance server :host (usocket:host-to-hostname address)
                                           :port port))
           fd)
      (usocket:socket-close listener))))

(defun %socket-fd (listener)
  (let ((socket (usocket:socket listener)))
    #+sbcl (sb-bsd-sockets:socket-file-descriptor socket)
    #+ccl (ccl:socket-os-fd socket)
    #-(or sbcl ccl)
    (error 'http-server-start-error
           :message "Woo backend: no listening fd on this Lisp")))

(defun %run-loop (server fd)
  "Woo's loop in this thread until it ends.  Clears RUNNING-P on every exit."
  (let (;; Woo and the wrapper log through vom from this thread.
        (vom:*log-stream* (or (server-log server) vom:*log-stream*))
        (ctx (%client-context server)))
    (unwind-protect
         (catch '%stop
           (flet ((run-woo ()
                    (apply #'clack.handler.woo:run (%wrap-app server)
                           :address (server-host server) :port (server-port server)
                           :fd fd :debug nil
                           ;; Woo asserts a backlog of at most 128 (its default).
                           :backlog (min (or (%backlog server) 128) 128)
                           (and (%ssl-cert server)
                                (list :ssl-cert-file (namestring (%ssl-cert server))
                                      :ssl-key-file (namestring (%ssl-key server)))))))
             ;; Woo makes each SSL from the global context: ours asks for
             ;; the client certificate (#42).
             (if ctx
                 (cl+ssl:with-global-context (ctx :auto-free-p t) (run-woo))
                 (run-woo))))
      (setf (running-p server) nil)
      (setf (%thread server) nil))))

(defmethod start ((server woo-server) &key (background t))
  (when (running-p server)
    (return-from start server))
  (setf (%failure server) nil)
  (let ((fd (%listen server)))
    (setf (running-p server) t)
    (unless background
      ;; Foreground: errors reach the caller; STOP from another thread ends it.
      (setf (%thread server) (stack-concurrency:current-thread))
      (%run-loop server fd)
      (return-from start server))
    (setf (%thread server)
          (stack-concurrency:make-thread
           (lambda ()
             (handler-case (%run-loop server fd)
               (error (e)
                 (setf (%failure server) e)
                 (log-server-event server :error +logger+ "loop exited"
                                   :error (princ-to-string e)))))
           :name (format nil "woo-~A" (server-port server))))
    ;; A loop that cannot start (TLS files, libev) dies at once.
    (loop repeat 20
          while (running-p server)
          do (sleep 0.01))
    (unless (running-p server)
      (error 'http-server-start-error
             :message (format nil "woo loop exited at start: ~A"
                              (or (%failure server) "no error")))))
  server)

(defmethod stop ((server woo-server) &key soft)
  (declare (ignore soft))
  ;; Woo has no public stop from another thread: unwind the loop out of
  ;; its thread (foreground: START returns).  The unwind closes the
  ;; listener and clears RUNNING-P.
  (let ((th (%thread server)))
    (when (and th (not (eq th (stack-concurrency:current-thread))) (stack-concurrency:thread-alive-p th))
      (ignore-errors (stack-concurrency:interrupt-thread th (lambda () (throw '%stop nil))))
      (loop repeat 500
            while (running-p server)
            do (sleep 0.01)))
    (setf (%thread server) nil)
    (setf (running-p server) nil))
  server)

;; Do not auto-bind — loading Woo must not displace the Hunchentoot default.
;; Call USE-WOO-BACKEND explicitly on Unix.