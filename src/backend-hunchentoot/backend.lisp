(in-package #:http-server-backend-hunchentoot)

;;; Uses clack.handler.hunchentoot's acceptor class + hunchentoot:start/stop
;;; so BACKGROUND works (clack.handler.hunchentoot:run joins the accept thread).

(defclass hunchentoot-backend (http-server-backend) ())

(defclass hunchentoot-server (http-server)
  ((acceptor :initform nil :accessor %acceptor)
   (ssl-cert :initarg :ssl-cert :initform nil :reader %ssl-cert)
   (ssl-key :initarg :ssl-key :initform nil :reader %ssl-key)))

(defun make-hunchentoot-backend ()
  (make-instance 'hunchentoot-backend))

(defun use-hunchentoot-backend ()
  "Bind *HTTP-SERVER-BACKEND* to Hunchentoot. Returns the backend."
  (setf *http-server-backend* (make-hunchentoot-backend)))

;;; Response errors (http-server-protocol#16).
;;; Clack's ACCEPTOR-DISPATCH-REQUEST answers any error with a fresh 500.
;;; After the head is out that writes to a NIL stream, and Hunchentoot then
;;; ends the chunked body cleanly: the client sees a complete 200.
;;; Here: before the head → 500; after the head → log once, close the
;;; connection with no last chunk.  An empty body stays empty.

(defclass stack-acceptor-mixin () ()
  (:documentation "Clack acceptor with http-server-protocol error rules."))

(defclass stack-acceptor (stack-acceptor-mixin clack.handler.hunchentoot::clack-acceptor) ())

#-hunchentoot-no-ssl
(defclass stack-ssl-acceptor (stack-acceptor-mixin clack.handler.hunchentoot::clack-ssl-acceptor) ())

(defun %clack-acceptor-class (&key ssl)
  (if ssl
      #-hunchentoot-no-ssl 'stack-ssl-acceptor #+hunchentoot-no-ssl nil
      'stack-acceptor))

(defun %abort-connection ()
  "Leave PROCESS-CONNECTION without finishing the response.
Hunchentoot's cleanup closes the stream with :ABORT T, so a chunked body
gets no last chunk and a Content-Length body stays short."
  (throw '%abort-connection nil))

(defmethod hunchentoot:process-connection :around
    ((acceptor stack-acceptor-mixin) socket)
  (declare (ignore socket))
  (catch '%abort-connection
    (call-next-method)))

(defmethod hunchentoot:acceptor-dispatch-request
    ((acceptor stack-acceptor-mixin) request)
  (let ((app (clack.handler.hunchentoot::acceptor-app acceptor))
        (env (clack.handler.hunchentoot::acceptor-handle-request acceptor request))
        (hunchentoot:*catch-errors-p* nil))
    (flet ((respond ()
             (clack.handler.hunchentoot::handle-response (funcall app env))
             ;; Nothing sent (empty body): an empty string keeps Hunchentoot
             ;; from substituting its status page.
             (if hunchentoot::*headers-sent* nil "")))
      (if (clack.handler.hunchentoot::acceptor-debug acceptor)
          (respond)
          (handler-case (respond)
            (error (e)
              (let ((late hunchentoot::*headers-sent*))
                (hunchentoot:acceptor-log-message
                 acceptor :error "~A~:[~; (after the response head; connection aborted)~]"
                 e late)
                (if late
                    (%abort-connection)
                    (progn
                      (setf (hunchentoot:return-code*) hunchentoot:+http-internal-server-error+
                            (hunchentoot:content-type*) "text/plain")
                      "Internal Server Error")))))))))

(defmethod backend-make-server ((backend hunchentoot-backend)
                                &key (host "127.0.0.1") (port 8080) app
                                  ssl-cert ssl-key backlog)
  (declare (ignore backlog))
  (unless app
    (error 'http-server-start-error :message "APP is required"))
  (make-instance 'hunchentoot-server
                 :host host :port port :app app
                 :ssl-cert ssl-cert :ssl-key ssl-key))

(defmethod start ((server hunchentoot-server) &key (background t))
  (declare (ignore background))
  (when (server-running-p server)
    (return-from start server))
  (let* ((init (find-symbol "INITIALIZE" :clack.handler.hunchentoot))
         (ssl (and (%ssl-cert server) (%ssl-key server)))
         (class (%clack-acceptor-class :ssl ssl)))
    (unless class
      (error 'http-server-start-error
             :message "Hunchentoot was built without SSL (:hunchentoot-no-ssl)"))
    (when init (funcall init))
    (let ((acceptor
            (if ssl
                (make-instance class
                               :app (server-app server)
                               :address (server-host server)
                               :port (server-port server)
                               :ssl-certificate-file (%ssl-cert server)
                               :ssl-privatekey-file (%ssl-key server)
                               :access-log-destination nil
                               :persistent-connections-p t)
                (make-instance class
                               :app (server-app server)
                               :address (server-host server)
                               :port (server-port server)
                               :access-log-destination nil
                               :error-template-directory nil
                               :persistent-connections-p t))))
      (handler-case
          (progn
            (hunchentoot:start acceptor)
            (setf (%acceptor server) acceptor)
            (mark-running server t))
        (error (e)
          (error 'http-server-bind-error
                 :message (format nil "hunchentoot start failed: ~a" e))))))
  server)

(defmethod stop ((server hunchentoot-server) &key soft)
  (let ((acceptor (%acceptor server)))
    (when acceptor
      (handler-case
          (hunchentoot:stop acceptor :soft (not (null soft)))
        (error (e)
          (warn "hunchentoot stop: ~a" e)))
      (setf (%acceptor server) nil)
      (mark-running server nil)))
  server)

(use-hunchentoot-backend)
