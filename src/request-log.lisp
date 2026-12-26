(in-package #:http-server-protocol)

;;; One server span per request and log-protocol lines (#113, #128), the same
;;; on every backend: WITH-REQUEST-SPAN around the request, NOTE-RESPONSE-STATUS
;;; when the head goes out, LOG-APP-ERROR and LOG-REFUSED-REQUEST.

(defstruct (%request (:constructor %make-request (span)))
  (span nil :read-only t)
  (status nil)
  (failed nil))

(defvar *%request* nil "The request this thread answers, inside WITH-REQUEST-SPAN.")

(defun %call-with-request-span (thunk method target peer-addr peer-port)
  (stack-telemetry:with-span ("http.server.request"
                              :kind :server
                              :attributes (list "http.request.method" method
                                                "url.path" target))
    (let ((*%request* (%make-request (stack-telemetry:current-span)))
          (stack-log:*log-context*
            (append stack-log:*log-context*
                    (and peer-addr (list :peer-addr peer-addr :peer-port peer-port))
                    (list :method method :target target
                          :trace-id (stack-telemetry:current-trace-id)
                          :span-id (stack-telemetry:current-span-id))))
          (returned nil))
      (unwind-protect (multiple-value-prog1 (funcall thunk)
                        (setf returned t))
        ;; Here, not in WITH-SPAN: a backend may leave by a THROW after a
        ;; good reply (Hunchentoot on HEAD), and an error it answered is still
        ;; a failed request.
        (let ((status (%request-status *%request*)))
          (stack-telemetry:end-span
           stack-telemetry:*telemetry-backend* (%request-span *%request*)
           :status (if (or (%request-failed *%request*)
                           (if status (>= status 500) (not returned)))
                       :error
                       :ok)))))))

(defmacro with-request-span ((&key method target peer-addr peer-port) &body body)
  "Run BODY, which answers one request, inside a telemetry-protocol server span
`http.server.request`.  METHOD and TARGET (strings), PEER-ADDR and PEER-PORT
when given, and the trace and span ids are in the log-protocol context of BODY.
Returns BODY's values.  The span has the status of NOTE-RESPONSE-STATUS; it
ends as an error for a 5xx and after LOG-APP-ERROR."
  `(%call-with-request-span (lambda () ,@body) ,method ,target ,peer-addr ,peer-port))

(defun note-response-status (status)
  "The response head with STATUS goes out: put it on the request's span.  Outside
WITH-REQUEST-SPAN it does nothing."
  (when *%request*
    (setf (%request-status *%request*) status)
    (stack-telemetry:set-span-attribute stack-telemetry:*telemetry-backend*
                                        (%request-span *%request*)
                                        "http.response.status_code" status))
  status)

(defun log-server-event (server level logger message &rest fields)
  "One log-protocol line at LEVEL (:debug :info :warn :error ...) from LOGGER, a
string, with MESSAGE and FIELDS (a plist) plus the server's port.  It goes to
SERVER's :LOG stream (SERVER-LOG), else to the global STACK-LOG:*LOG-BACKEND*.
SERVER may be NIL."
  (let ((stream (and server (server-log server)))
        (fields (if server (list* :server-port (server-port server) fields) fields)))
    (if stream
        (concurrency-protocol:with-lock ((%log-lock server))
          (let ((backend (%log-backend server)))
            (unless (and backend (eq stream (stack-log:backend-stream backend)))
              (setf backend (stack-log:make-stream-log-backend :stream stream)
                    (%log-backend server) backend))
            (let ((stack-log:*log-backend* backend))
              (stack-log:log-record level logger message fields))))
        (stack-log:log-record level logger message fields))))

(defun log-app-error (server logger condition &key late)
  "The line for an app error.  LATE: the response head was already out, so the
backend aborts the response."
  (when *%request*
    (setf (%request-failed *%request*) t)
    (stack-telemetry:record-span-exception stack-telemetry:*telemetry-backend*
                                           (%request-span *%request*) condition))
  (log-server-event server :error logger
                    (if late
                        "app error after the response head; response aborted"
                        "app error")
                    :error (princ-to-string condition)))

(defun log-refused-request (server logger status reason)
  "The line for a request the backend answers itself, with STATUS, because of
REASON (a string); the app is not called."
  (note-response-status status)
  (log-server-event server :warn logger "request refused"
                    :status status :reason reason))
