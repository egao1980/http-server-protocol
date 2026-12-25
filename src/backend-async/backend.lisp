(in-package #:http-server-backend-async)

;;; First-party HTTP/1.1 backend (#49).  One listener (io-socket), one
;;; acceptor thread, one event-backend-libuv loop per server, and one
;;; event-protocol task per connection on a concurrency-protocol thread,
;;; at most MAX-WORKERS at a time; more wait in the listen backlog.

(defvar *stop-timeout* 5
  "Seconds STOP waits for connection tasks, and for the loop.")

(defclass async-backend (http-server-backend)
  ((ssl-client-ca :initarg :ssl-client-ca :initform nil :reader %backend-ssl-client-ca)
   (ssl-client-verify :initarg :ssl-client-verify :initform nil
                      :reader %backend-ssl-client-verify)
   (max-workers :initarg :max-workers :initform 100 :reader %backend-max-workers)
   (read-timeout :initarg :read-timeout :initform 20 :reader %backend-read-timeout))
  (:documentation "HTTP/1.1 on io-socket and event-backend-libuv.  MAX-WORKERS:
connections served at once.  READ-TIMEOUT: seconds a connection may stay
silent (also the write window).  SSL-CLIENT-CA, SSL-CLIENT-VERIFY: mutual
TLS, as on the woo backend."))

(defclass async-server (http-server)
  ((backlog :initarg :backlog :initform nil :reader %backlog)
   (ssl-cert :initarg :ssl-cert :initform nil :reader %ssl-cert)
   (ssl-key :initarg :ssl-key :initform nil :reader %ssl-key)
   (ssl-client-ca :initarg :ssl-client-ca :initform nil :reader %ssl-client-ca)
   (ssl-client-verify :initarg :ssl-client-verify :initform nil
                      :reader %ssl-client-verify)
   (max-workers :initarg :max-workers :reader %max-workers)
   (read-timeout :initarg :read-timeout :reader %read-timeout)
   (lock :initform (cc:make-lock :name "async-server") :reader %lock)
   (changed :initform (cc:make-condition-variable :name "async-server")
            :reader %changed
            :documentation "Broadcast when a connection ends and when the loop ends.")
   (log-lock :initform (cc:make-lock :name "async-server log") :reader %log-lock)
   (log-backend :initform nil :accessor %log-backend
                :documentation "A log-protocol stream backend on SERVE's :LOG, or NIL: the
global STACK-LOG:*LOG-BACKEND*.")
   (stopping :initform nil :accessor %stopping)
   (listener :initform nil :accessor %listener)
   (event-backend :initform nil :accessor %event-backend)
   (event-loop :initform nil :accessor %event-loop)
   (loop-thread :initform nil :accessor %loop-thread)
   (loop-done :initform t :accessor %loop-done)
   (acceptor :initform nil :accessor %acceptor)
   (permits :initform nil :accessor %permits)
   (connections :initform '() :accessor %connections)
   (tls-context :initform nil :accessor %tls-context))
  (:documentation "A server of the async backend (MAKE-ASYNC-BACKEND)."))

(defun make-async-backend (&key ssl-client-ca
                             (ssl-client-verify (and ssl-client-ca :required))
                             max-workers read-timeout)
  "A backend for SERVE's :BACKEND: HTTP/1.1 on the stack's own sockets.
MAX-WORKERS (default 100): connections served at once.  READ-TIMEOUT
(seconds, default 20): how long a connection may stay silent.
SSL-CLIENT-CA, SSL-CLIENT-VERIFY (:REQUIRED, the default with a CA, or
:OPTIONAL): mutual TLS; need :SSL-CERT and :SSL-KEY on SERVE.  A delayed
response is done when its function returns."
  (check-type ssl-client-verify (member nil :optional :required))
  (check-type max-workers (or null (integer 1)))
  (check-type read-timeout (or null (real (0))))
  (when (and ssl-client-verify (null ssl-client-ca))
    (error 'http-server-start-error
           :message ":SSL-CLIENT-VERIFY needs :SSL-CLIENT-CA"))
  (make-instance 'async-backend
                 :ssl-client-ca (and ssl-client-ca (namestring ssl-client-ca))
                 :ssl-client-verify ssl-client-verify
                 :max-workers (or max-workers 100)
                 :read-timeout (or read-timeout 20)))

(defmethod backend-make-server ((backend async-backend)
                                &key (host "127.0.0.1") (port 8080) app
                                  ssl-cert ssl-key backlog log)
  (unless app
    (error 'http-server-start-error :message "APP is required"))
  ;; TLS: both files or neither; never a plaintext listener when TLS was
  ;; asked for.
  (when (and (or ssl-cert ssl-key) (not (and ssl-cert ssl-key)))
    (error 'http-server-start-error
           :message "async TLS needs both :ssl-cert and :ssl-key"))
  (when (and (%backend-ssl-client-ca backend) (not ssl-cert))
    (error 'http-server-start-error
           :message "async client certificates need :ssl-cert and :ssl-key"))
  (make-instance 'async-server
                 :host host :port port :app app :log log :backlog backlog
                 :ssl-cert ssl-cert :ssl-key ssl-key
                 :ssl-client-ca (%backend-ssl-client-ca backend)
                 :ssl-client-verify (%backend-ssl-client-verify backend)
                 :max-workers (%backend-max-workers backend)
                 :read-timeout (%backend-read-timeout backend)))

(defun %log (server level message &rest fields)
  "One log-protocol line at LEVEL (:debug :info :warn :error) with MESSAGE and
FIELDS (a plist) plus the server port.  With SERVE's :LOG stream the line goes
there; otherwise to the global log-protocol backend.  The connection's
context (peer, method, target, trace) comes from STACK-LOG:WITH-CONTEXT."
  (let ((fields (list* :server-port (server-port server) fields))
        (backend (%log-backend server)))
    (flet ((emit ()
             (ecase level
               (:debug (apply #'stack-log:debug message fields))
               (:info (apply #'stack-log:info message fields))
               (:warn (apply #'stack-log:warn message fields))
               (:error (apply #'stack-log:log-error message fields)))))
      (if backend
          (cc:with-lock ((%log-lock server))
            (let ((stack-log:*log-backend* backend))
              (emit)))
          (emit)))))

(defun %ip-text (octets)
  "OCTETS (4 or 16, network order) as text (RFC 5952 for IPv6), or NIL."
  (and octets (ip:ip-string (ip:ip-from-octets octets))))

;;; TLS (cl+ssl as cl-stack-ssl loads it, as the woo and hunchentoot
;;; backends make their contexts).

(defun %verify-args (server)
  (let ((ca (%ssl-client-ca server)))
    (if ca
        (list :verify-mode (if (eq (%ssl-client-verify server) :optional)
                               cl+ssl:+ssl-verify-peer+
                               (logior cl+ssl:+ssl-verify-peer+
                                       cl+ssl:+ssl-verify-fail-if-no-peer-cert+))
              :verify-location ca)
        (list :verify-mode cl+ssl:+ssl-verify-none+))))

(defun %make-tls-context (server)
  "The SSL_CTX for SERVER's :SSL-CERT and :SSL-KEY, or NIL without TLS."
  (let ((cert (%ssl-cert server))
        (key (%ssl-key server)))
    (when cert
      (dolist (file (list cert key))
        (unless (probe-file file)
          (error 'http-server-start-error
                 :message (format nil "async: TLS file not found: ~A" file))))
      (let ((ctx nil))
        (handler-case
            (progn
              (cl+ssl:ensure-initialized)
              (setf ctx (apply #'cl+ssl:make-context
                               :certificate-chain-file (namestring cert)
                               :private-key-file (namestring key)
                               (%verify-args server)))
              (cl-stack-ssl:apply-tls-defaults :context ctx)
              ctx)
          (error (e)
            (when ctx (cl+ssl:ssl-ctx-free ctx))
            (error 'http-server-start-error
                   :message (format nil "async: TLS context: ~A" e))))))))

;;; Start and stop.

(defun %run-loop (server)
  "Run SERVER's loop in this thread until STOP; close it after."
  (let ((backend (%event-backend server))
        (loop (%event-loop server)))
    (unwind-protect (ev:run backend loop :stop-when-idle nil)
      (ev:close-event-loop backend loop)
      (cc:with-lock ((%lock server))
        (setf (%loop-done server) t)
        (cc:condition-broadcast (%changed server)))
      ;; The loop ended without STOP: stop the rest.
      (unless (%stopping server)
        (stop server)))))

(defun %release (server listener ctx)
  "Undo a START that failed after the bind."
  (io:close-listener listener)
  (when ctx (cl+ssl:ssl-ctx-free ctx))
  (let ((backend (%event-backend server))
        (loop (%event-loop server)))
    (when loop (ev:close-event-loop backend loop)))
  (setf (%listener server) nil (%tls-context server) nil
        (%event-loop server) nil (%event-backend server) nil
        (%loop-done server) t)
  (setf (running-p server) nil))

(defun %launch (server listener ctx background)
  (let ((backend (uv:make-libuv-backend)))
    (reinitialize-instance server
                           :host (%ip-text (io:socket-listener-host listener))
                           :port (io:socket-listener-port listener))
    (setf (%tls-context server) ctx
          (%listener server) listener
          (%log-backend server) (and (server-log server)
                                     (stack-log:make-stream-log-backend :stream (server-log server)))
          (%stopping server) nil
          (%connections server) '()
          (%permits server) (cc:make-semaphore :name "async-server workers"
                                               :count (%max-workers server))
          (%event-backend server) backend
          (%event-loop server) (ev:make-event-loop backend)
          (%loop-done server) nil
          (%loop-thread server) nil)
    (setf (running-p server) t)
    (setf (%acceptor server)
          (cc:make-thread (lambda () (%accept-loop server))
                          :name (format nil "async-server ~D accept" (server-port server))))
    (when background
      (setf (%loop-thread server)
            (cc:make-thread (lambda () (%run-loop server))
                            :name (format nil "async-server ~D loop" (server-port server)))))))

(defmethod start ((server async-server) &key (background t))
  (when (running-p server)
    (return-from start server))
  (let* ((ctx (%make-tls-context server))
         (listener
           (handler-case
               (io:socket-listen (server-host server) (server-port server)
                                 :backlog (or (%backlog server) 128))
             (io:io-socket-error (e)
               (when ctx (cl+ssl:ssl-ctx-free ctx))
               (error 'http-server-bind-error
                      :message (format nil "async: cannot listen on ~A:~A: ~A"
                                       (server-host server) (server-port server) e))))))
    (handler-case (%launch server listener ctx background)
      (error (e)
        (%release server listener ctx)
        (error 'http-server-start-error
               :message (format nil "async: cannot start: ~A" e))))
    (unless background
      ;; Foreground: until STOP from another thread.
      (%run-loop server)))
  server)

(defun %wait-for (server seconds done-p)
  "Wait under SERVER's lock until DONE-P is true, SECONDS at most."
  (let ((deadline (+ (get-internal-real-time)
                     (* seconds internal-time-units-per-second))))
    (cc:with-lock ((%lock server))
      (loop
        (when (funcall done-p)
          (return t))
        (let ((left (/ (- deadline (get-internal-real-time))
                       internal-time-units-per-second)))
          (when (<= left 0)
            (return nil))
          (cc:condition-wait (%changed server) (%lock server) :timeout left))))))

(defun %end-connections (server soft)
  "Shut down every connection (SOFT: busy ones finish their reply first) and
wait for their tasks.  The caller's own task, if any, is not waited for."
  (let ((me (cc:current-thread)))
    (flet ((shut (busy-too)
             (dolist (conn (cc:with-lock ((%lock server))
                             (copy-list (%connections server))))
               (when (and (or busy-too (not (connection-busy conn)))
                          (not (eq (connection-thread conn) me)))
                 (%shutdown conn))))
           (drained ()
             (%wait-for server *stop-timeout*
                        (lambda ()
                          (every (lambda (conn) (eq (connection-thread conn) me))
                                 (%connections server))))))
      (when soft
        (shut nil)
        (drained))
      (shut t)
      (unless (drained)
        (%log server :warn "stop: connection tasks still running"
                     :count (length (%connections server)))))))

(defun %end-loop (server)
  "Stop SERVER's loop and wait until it is closed."
  (let ((backend (%event-backend server))
        (loop (%event-loop server))
        (thread (%loop-thread server)))
    (unless (cc:with-lock ((%lock server)) (%loop-done server))
      (ev:stop backend loop)
      (ev:wake backend loop)
      (unless (%wait-for server *stop-timeout* (lambda () (%loop-done server)))
        (%log server :warn "stop: the event loop did not end")))
    (when (and thread (not (eq thread (cc:current-thread))))
      (handler-case (cc:join-thread thread :timeout *stop-timeout*)
        ((or cc:join-timeout cc:thread-failed) (e)
          (%log server :warn "stop: loop thread" :error (princ-to-string e)))))))

(defmethod stop ((server async-server) &key soft)
  (let (listener acceptor)
    (cc:with-lock ((%lock server))
      (when (or (not (running-p server)) (%stopping server))
        (return-from stop server))
      (setf (%stopping server) t
            listener (%listener server)
            acceptor (%acceptor server)))
    (io:close-listener listener)
    (when (and acceptor (not (eq acceptor (cc:current-thread))))
      (handler-case (cc:join-thread acceptor :timeout *stop-timeout*)
        ((or cc:join-timeout cc:thread-failed) (e)
          (%log server :warn "stop: acceptor" :error (princ-to-string e)))))
    (%end-connections server soft)
    (%end-loop server)
    (let ((ctx (%tls-context server)))
      (when ctx (cl+ssl:ssl-ctx-free ctx)))
    (setf (%tls-context server) nil (%listener server) nil (%acceptor server) nil
          (%loop-thread server) nil (%permits server) nil
          (%event-loop server) nil (%event-backend server) nil)
    (setf (running-p server) nil))
  server)
