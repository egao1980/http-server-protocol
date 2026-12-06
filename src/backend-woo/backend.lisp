(in-package #:http-server-backend-woo)

;;; Woo runs its libev loop in the calling thread — BACKGROUND starts a BT thread.

(defclass woo-backend (http-server-backend) ())

(defclass woo-server (http-server)
  ((backlog :initarg :backlog :initform nil :reader %backlog)
   (thread :initform nil :accessor %thread)
   (stop-fn :initform nil :accessor %stop-fn)))

(defun make-woo-backend ()
  (make-instance 'woo-backend))

(defun use-woo-backend ()
  "Bind *HTTP-SERVER-BACKEND* to Woo. Returns the backend."
  (setf *http-server-backend* (make-woo-backend)))

(defmethod backend-make-server ((backend woo-backend)
                                &key (host "127.0.0.1") (port 8080) app
                                  ssl-cert ssl-key backlog log)
  (declare (ignore ssl-cert ssl-key))
  (unless app
    (error 'http-server-start-error :message "APP is required"))
  #+win32
  (error 'http-server-start-error
         :message "Woo backend is Unix-only (libev)")
  (make-instance 'woo-server :host host :port port :app app :log log :backlog backlog))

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
  "A list body must hold strings only: fail before the head."
  (when (and (consp response) (cddr response) (listp (third response)))
    (dolist (chunk (third response))
      (unless (stringp chunk)
        (error 'type-error :datum chunk :expected-type 'string))))
  response)

(defun %abort-socket (socket)
  "Close SOCKET after the bytes already queued are written."
  (when (woo.ev.socket:socket-open-p socket)
    (woo.ev:with-async-writing
        (socket :write-cb (lambda (s) (woo.ev:close-socket s))))))

(defparameter +internal-error+
  '(500 (:content-type "text/plain") ("Internal Server Error"))
  "The 500 every backend sends for an app error before the head.")

(defun %wrap-app (app)
  (lambda (env)
    (handler-case
        (let ((response (funcall app env)))
          (if (functionp response)
              (lambda (responder)
                (let ((head-sent nil))
                  (handler-case
                      (funcall response
                               (lambda (head)
                                 (%check-response head)
                                 (let ((writer (funcall responder head)))
                                   (setf head-sent t)
                                   (when (functionp writer)
                                     (lambda (body &rest args)
                                       (%check-chunk body)
                                       (apply writer body args))))))
                    (error (e)
                      (vom:error "~A~:[~; (after the response head; connection aborted)~]"
                                 e head-sent)
                      (if head-sent
                          (%abort-socket (getf env :clack.io))
                          (funcall responder +internal-error+))))))
              (%check-response response)))
      ;; An app error or a bad list body before any head (#25): Woo's own
      ;; 500 has an empty body.
      (error (e)
        (vom:error "~A" e)
        +internal-error+))))

(defmethod start ((server woo-server) &key (background t))
  (when (server-running-p server)
    (return-from start server))
  (let* ((run (find-symbol "RUN" :clack.handler.woo))
         (app (server-app server))
         (host (server-host server))
         (port (server-port server)))
    (unless run
      (error 'http-server-start-error
             :message "clack.handler.woo:run not found"))
    (flet ((loop-fn ()
             ;; Woo and the wrapper log through vom from this thread.
             (let ((vom:*log-stream* (or (server-log server) vom:*log-stream*)))
               (handler-case
                   (apply run (%wrap-app app) :address host :port port :debug nil
                          ;; Woo asserts a backlog of at most 128 (its default).
                          (and (%backlog server)
                               (list :backlog (min (%backlog server) 128))))
                 (error (e)
                   (warn "woo loop exited: ~a" e))))))
      (if background
          (setf (%thread server)
                (bt:make-thread #'loop-fn :name (format nil "woo-~a" port)))
          (progn
            (mark-running server t)
            (loop-fn)
            (return-from start server)))
      ;; Give the accept loop a moment to bind.
      (sleep 0.1)
      (mark-running server t)))
  server)

(defmethod stop ((server woo-server) &key soft)
  (declare (ignore soft))
  ;; Woo has no clean public stop from another thread in all versions;
  ;; destroy the loop thread as a last resort.
  (let ((th (%thread server)))
    (when (and th (bt:thread-alive-p th))
      (ignore-errors (bt:destroy-thread th)))
    (setf (%thread server) nil)
    (mark-running server nil))
  server)

;; Do not auto-bind — loading Woo must not displace the Hunchentoot default.
;; Call USE-WOO-BACKEND explicitly on Unix.