(in-package #:http-server-backend-hunchentoot)

;;; Uses clack.handler.hunchentoot's acceptor class + hunchentoot:start/stop
;;; so BACKGROUND works (clack.handler.hunchentoot:run joins the accept thread).

(defclass hunchentoot-backend (http-server-backend)
  ((max-thread-count :initarg :max-thread-count :initform nil
                     :reader backend-max-thread-count)
   (max-accept-count :initarg :max-accept-count :initform nil
                     :reader backend-max-accept-count))
  (:documentation "Worker cap (#26): one thread per connection.  Over
MAX-THREAD-COUNT (Hunchentoot default 100) a connection waits for a thread
until MAX-ACCEPT-COUNT connections are open (default MAX-THREAD-COUNT + 20),
then gets 503 \"too many request threads\".  NIL keeps Hunchentoot's default."))

(defclass hunchentoot-server (http-server)
  ((acceptor :initform nil :accessor %acceptor)
   (ssl-cert :initarg :ssl-cert :initform nil :reader %ssl-cert)
   (ssl-key :initarg :ssl-key :initform nil :reader %ssl-key)
   (backlog :initarg :backlog :initform nil :reader %backlog)
   (taskmaster-args :initarg :taskmaster-args :initform nil
                    :reader %taskmaster-args)))

(defun make-hunchentoot-backend (&key max-thread-count max-accept-count)
  "MAX-THREAD-COUNT, MAX-ACCEPT-COUNT: the worker cap (see HUNCHENTOOT-BACKEND).
Hunchentoot counts the new connection too: MAX-ACCEPT-COUNT must exceed
MAX-THREAD-COUNT."
  (check-type max-thread-count (or null (integer 1)))
  (check-type max-accept-count (or null (integer 1)))
  (when (and max-thread-count max-accept-count
             (<= max-accept-count max-thread-count))
    (error 'http-server-start-error
           :message "MAX-ACCEPT-COUNT must be greater than MAX-THREAD-COUNT"))
  (make-instance 'hunchentoot-backend
                 :max-thread-count max-thread-count
                 :max-accept-count max-accept-count))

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

(defun %escape-bad-percents (uri)
  "URI with every % that does not start an escape Hunchentoot can decode
(%XX, %uXXXX) written as %25.  URI itself when there is none."
  (flet ((bad-at-p (i)
           (not (or (%hex-run-p uri (1+ i) 2)
                    (and (< (1+ i) (length uri))
                         (char= (char uri (1+ i)) #\u)
                         (%hex-run-p uri (+ i 2) 4))))))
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
             (%handle-response (funcall app env))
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

(defun %set-headers (status headers)
  (setf (hunchentoot:return-code*) status)
  (loop for (k v) on headers by #'cddr
        do (cond
             ((eq k :set-cookie)
              (rplacd (last (hunchentoot:headers-out*)) (list (cons k v))))
             ((eq k :content-type) (setf (hunchentoot:content-type*) v))
             ((eq k :content-length) (setf (hunchentoot:content-length*) v))
             ((hunchentoot:header-out k)
              (setf (hunchentoot:header-out k)
                    (format nil "~A, ~A" (hunchentoot:header-out k) v)))
             (t (setf (hunchentoot:header-out k) v)))))

(defun %streaming-writer (out)
  (lambda (body &key (start 0) end close)
    (when body
      (write-sequence (%chunk-octets body start (or end (length body))) out))
    (if close (finish-output out) (force-output out))))

(defun %normal-response (response)
  (destructuring-bind (status headers &optional (body nil body-p)) response
    (when (and body-p (listp body))
      ;; Fail before the head: the client gets a 500, not a cut body.
      (dolist (chunk body)
        (unless (stringp chunk)
          (error 'type-error :datum chunk :expected-type 'string))))
    (%set-headers status headers)
    (unless body-p
      (return-from %normal-response
        (%streaming-writer (hunchentoot:send-headers))))
    (etypecase body
      (null)
      (pathname
       (hunchentoot:handle-static-file body (getf headers :content-type)))
      (list
       (let ((out (hunchentoot:send-headers)))
         (dolist (chunk body)
           (write-sequence (%chunk-octets chunk 0 (length chunk)) out))))
      ((vector (unsigned-byte 8))
       (let ((out (hunchentoot:send-headers)))
         (write-sequence body out)
         (finish-output out))))))

(defun %handle-response (response)
  "Send a Clack RESPONSE (list or streaming function) through Hunchentoot."
  (etypecase response
    (list (%normal-response response))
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
                   (hunchentoot::set-timeouts
                    client
                    (hunchentoot:acceptor-read-timeout acceptor)
                    (hunchentoot:acceptor-write-timeout acceptor))
                   (hunchentoot:handle-incoming-connection
                    (hunchentoot::acceptor-taskmaster acceptor) client)))))
           (setf done t))
      (unless done
        (usocket:socket-close listener)))))

(defmethod backend-make-server ((backend hunchentoot-backend)
                                &key (host "127.0.0.1") (port 8080) app
                                  ssl-cert ssl-key backlog log)
  (unless app
    (error 'http-server-start-error :message "APP is required"))
  (make-instance 'hunchentoot-server
                 :host host :port port :app app :log log :backlog backlog
                 :taskmaster-args
                 (append
                  (let ((n (backend-max-thread-count backend)))
                    (and n (list :max-thread-count n)))
                  (let ((n (backend-max-accept-count backend)))
                    (and n (list :max-accept-count n))))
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
            (apply #'make-instance class
                   :app (server-app server)
                   :address (server-host server)
                   :port (server-port server)
                   :access-log-destination nil
                   :message-log-destination (or (server-log server) *error-output*)
                   :persistent-connections-p t
                   :taskmaster (apply #'make-instance
                                      'hunchentoot:one-thread-per-connection-taskmaster
                                      (%taskmaster-args server))
                   (append
                    (and (%backlog server)
                         (list :listen-backlog (%backlog server)))
                    (if ssl
                        (list :ssl-certificate-file (%ssl-cert server)
                              :ssl-privatekey-file (%ssl-key server))
                        (list :error-template-directory nil))))))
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
