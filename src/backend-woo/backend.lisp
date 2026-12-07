(in-package #:http-server-backend-woo)

;;; Woo runs its libev loop in the calling thread — BACKGROUND starts a BT thread.

(defclass woo-backend (http-server-backend) ())

(defclass woo-server (http-server)
  ((backlog :initarg :backlog :initform nil :reader %backlog)
   (ssl-cert :initarg :ssl-cert :initform nil :reader %ssl-cert)
   (ssl-key :initarg :ssl-key :initform nil :reader %ssl-key)
   (thread :initform nil :accessor %thread)
   (failure :initform nil :accessor %failure
            :documentation "The condition that ended the loop, if any.")))

(defun make-woo-backend ()
  (make-instance 'woo-backend))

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
  (make-instance 'woo-server :host host :port port :app app :log log
                             :backlog backlog :ssl-cert ssl-cert :ssl-key ssl-key))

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

;;; Connection: close from the app (#35).  Woo decides keep-alive from the
;;; request's Connection header alone: it sent "Connection: keep-alive" next
;;; to the app's "close" and kept the connection.  Woo reads that header
;;; after the app returns, so the wrapper sets it on the request; a
;;; streamed body closes the socket after its last chunk.  (Woo reads the
;;; whole request body before the app runs: nothing is left unread.)

(defun %close-head-p (head)
  (let ((value (getf (second head) :connection)))
    (and (stringp value) (search "close" value :test #'char-equal))))

(defun %note-close (env head)
  "When HEAD says Connection: close, make Woo close after the reply."
  (when (%close-head-p head)
    (let ((headers (getf env :headers)))
      (when (hash-table-p headers)
        (setf (gethash "connection" headers) "close"))))
  head)

(defun %closing-writer (writer socket)
  "WRITER that closes SOCKET after the last chunk."
  (lambda (body &rest args &key close &allow-other-keys)
    (apply writer body args)
    (when close (%abort-socket socket))))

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
                                 (%note-close env head)
                                 (let ((writer (funcall responder head)))
                                   (setf head-sent t)
                                   (when (functionp writer)
                                     (when (%close-head-p head)
                                       (setf writer (%closing-writer
                                                     writer (getf env :clack.io))))
                                     (lambda (body &rest args)
                                       (%check-chunk body)
                                       (apply writer body args))))))
                    (error (e)
                      (vom:error "~A~:[~; (after the response head; connection aborted)~]"
                                 e head-sent)
                      (if head-sent
                          (%abort-socket (getf env :clack.io))
                          (funcall responder +internal-error+))))))
              (%note-close env (%check-response response))))
      ;; An app error or a bad list body before any head (#25): Woo's own
      ;; 500 has an empty body.
      (error (e)
        (vom:error "~A" e)
        +internal-error+))))

;;; Start (#24).  The listening socket is bound here, in the caller: a bind
;;; failure is an HTTP-SERVER-BIND-ERROR from START, and connections queue
;;; in the backlog until the loop takes them.  Woo gets a dup of its fd
;;; (Woo closes what it is given).  RUNNING-P is true while the loop runs
;;; and false after any exit; a loop that fails right away fails START.

(defun %listen (server)
  "Bind and listen; return a dup of the fd for Woo."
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
  (let ((run (find-symbol "RUN" :clack.handler.woo))
        ;; Woo and the wrapper log through vom from this thread.
        (vom:*log-stream* (or (server-log server) vom:*log-stream*)))
    (unwind-protect
         (catch '%stop
           (apply run (%wrap-app (server-app server))
                  :address (server-host server) :port (server-port server)
                  :fd fd :debug nil
                  ;; Woo asserts a backlog of at most 128 (its default).
                  :backlog (min (or (%backlog server) 128) 128)
                  (and (%ssl-cert server)
                       (list :ssl-cert-file (namestring (%ssl-cert server))
                             :ssl-key-file (namestring (%ssl-key server))))))
      (mark-running server nil)
      (setf (%thread server) nil))))

(defmethod start ((server woo-server) &key (background t))
  (when (server-running-p server)
    (return-from start server))
  (unless (find-symbol "RUN" :clack.handler.woo)
    (error 'http-server-start-error :message "clack.handler.woo:run not found"))
  (setf (%failure server) nil)
  (let ((fd (%listen server)))
    (mark-running server t)
    (unless background
      ;; Foreground: errors reach the caller; STOP from another thread ends it.
      (setf (%thread server) (bt:current-thread))
      (%run-loop server fd)
      (return-from start server))
    (setf (%thread server)
          (bt:make-thread
           (lambda ()
             (handler-case (%run-loop server fd)
               (error (e)
                 (setf (%failure server) e)
                 (warn "woo loop exited: ~A" e))))
           :name (format nil "woo-~A" (server-port server))))
    ;; A loop that cannot start (TLS files, libev) dies at once.
    (loop repeat 20
          while (server-running-p server)
          do (sleep 0.01))
    (unless (server-running-p server)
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
    (when (and th (not (eq th (bt:current-thread))) (bt:thread-alive-p th))
      (ignore-errors (bt:interrupt-thread th (lambda () (throw '%stop nil))))
      (loop repeat 500
            while (server-running-p server)
            do (sleep 0.01)))
    (setf (%thread server) nil)
    (mark-running server nil))
  server)

;; Do not auto-bind — loading Woo must not displace the Hunchentoot default.
;; Call USE-WOO-BACKEND explicitly on Unix.