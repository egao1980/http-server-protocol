(in-package #:http-server-protocol)

;;; App contract = Clack application:
;;;   (lambda (env) → (status headers body))

(defvar *http-server-backend* nil
  "Current HTTP server backend (satisfies BACKEND-MAKE-SERVER).")

(defclass http-server-backend () ()
  (:documentation "Base class for http-server-protocol backends."))

(defclass http-server ()
  ((host :initarg :host :initform nil :reader server-host)
   (port :initarg :port :initform nil :reader server-port)
   (app :initarg :app :reader server-app)
   (log :initarg :log :initform nil :accessor server-log
        :documentation "Stream for the server's log lines (app errors, refused
requests, backend connection lines). NIL: STACK-LOG:*LOG-BACKEND*.")
   (trust-trace-context :initarg :trust-trace-context :initform nil
                        :accessor server-trust-trace-context
                        :documentation "Whose TRACEPARENT the request span
continues: NIL nobody's, T everybody's, or a function (SERVE).")
   (running :initform nil :accessor running-p
            :documentation "True between a successful START and STOP.  Backends
set it with (SETF RUNNING-P); a backend with its own notion of running
specialises RUNNING-P.")
   (changed-lock :initform (concurrency-protocol:make-lock :name "http-server running")
                 :reader %changed-lock)
   (changed :initform (concurrency-protocol:make-condition-variable
                       :name "http-server running")
            :reader %changed
            :documentation "Broadcast when RUNNING-P becomes false.")
   (log-lock :initform (concurrency-protocol:make-lock :name "http-server log")
             :reader %log-lock)
   (log-backend :initform nil :accessor %log-backend
                :documentation "The log-protocol backend on SERVER-LOG, made on first use."))
  (:documentation "Backend listener wrapping a Clack app."))

(defmethod (setf running-p) :around (value (server http-server))
  (concurrency-protocol:with-lock ((%changed-lock server))
    (prog1 (call-next-method)
      (unless value
        (concurrency-protocol:condition-broadcast (%changed server))))))

(defgeneric backend-make-server (backend &key host port app ssl-cert ssl-key backlog log)
  (:documentation "Return a stopped HTTP-SERVER ready to START.
LOG: stream for the server's log (SERVER-LOG); NIL = backend default."))

(defgeneric start (server &key background)
  (:documentation "Bind/listen/accept. BACKGROUND T → return immediately.
BACKGROUND NIL → return SERVER once STOP, from another thread, has ended it."))

(defgeneric stop (server &key soft)
  (:documentation "Stop accepting. SOFT drains when the backend supports it."))

(defun wait-until-stopped (server)
  "Block until SERVER is not RUNNING-P, then return it: START with BACKGROUND
NIL for a backend whose accept loop has its own thread (#125).  Left by a
non-local exit, an interrupt for example, it stops SERVER."
  (let ((stopped nil))
    (unwind-protect
         (concurrency-protocol:with-lock ((%changed-lock server))
           (loop while (running-p server)
                 do (concurrency-protocol:condition-wait (%changed server)
                                                         (%changed-lock server)))
           (setf stopped t))
      (unless stopped (stop server))))
  server)

(defun serve (app &key (host "127.0.0.1") (port 8080) (background t)
                    ssl-cert ssl-key backlog log trust-trace-context
                    (backend *http-server-backend*))
  "Make + start a server for Clack APP. Returns the SERVER.
LOG: stream for app errors and the backend's own log lines (SERVER-LOG).
TRUST-TRACE-CONTEXT: whose TRACEPARENT and TRACESTATE headers the request span
continues (SERVER-TRUST-TRACE-CONTEXT).  NIL, the default: nobody's, each request
is its own trace.  T: every client's.  A function: that of the requests it returns
true for; it gets a plist with :REMOTE-ADDR, :REQUEST-URI and :HEADERS, which
REQUEST-HEADER reads.  An error in it counts as no."
  (check-type trust-trace-context (or symbol function))
  (unless backend
    (error 'http-server-start-error
           :message "*http-server-backend* unbound — load http-server-backend-hunchentoot"))
  (let ((server (backend-make-server backend
                                     :host host :port port :app app
                                     :ssl-cert ssl-cert :ssl-key ssl-key
                                     :backlog backlog :log log)))
    (setf (server-trust-trace-context server) trust-trace-context)
    (start server :background background)
    server))

(defmacro with-server ((var app &rest keys) &body body)
  "Bind SERVER from (SERVE APP …); STOP with unwind-protect."
  `(let ((,var (serve ,app ,@keys)))
     (unwind-protect
          (progn ,@body)
       (ignore-errors (stop ,var)))))
