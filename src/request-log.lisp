(in-package #:http-server-protocol)

;;; One server span per request and log-protocol lines (#113, #128), the same
;;; on every backend: WITH-REQUEST-SPAN around the request, NOTE-RESPONSE-STATUS
;;; when the head goes out, LOG-APP-ERROR and LOG-REFUSED-REQUEST.

(defstruct (%request (:constructor %make-request (span)))
  (span nil :read-only t)
  (status nil)
  (failed nil))

(defvar *%request* nil "The request this thread answers, inside WITH-REQUEST-SPAN.")

(defun %condition-type (condition)
  (prin1-to-string (type-of condition)))

(defun %trusted-trace-context (server target remote-addr headers)
  "The TRACE-CONTEXT in the request's headers when SERVER trusts the request with
it, else NIL.  HEADERS is a function of no arguments that returns them."
  (let ((trust (and server (server-trust-trace-context server))))
    (when trust
      (let ((headers (funcall headers)))
        (when (or (eq trust t)
                  (handler-case (funcall trust (list :remote-addr remote-addr
                                                     :request-uri target
                                                     :headers headers))
                    (error (e)
                      (log-server-event server :warn "HTTP-SERVER-PROTOCOL"
                                        "trust-trace-context failed; trace context ignored"
                                               :error (%condition-type e))
                      nil)))
          (values (stack-telemetry:extract-trace-context headers)))))))

(defun target-path (target)
  "TARGET, a request target or NIL, without its query string: what a log line or a
span may hold, as a token can be in the query (#154, #156)."
  (and target (subseq target 0 (position #\? target))))

(defun %call-with-request-span (thunk method target peer-addr peer-port server remote-addr headers)
  (stack-telemetry:with-span ("http.server.request"
                              :kind :server
                              :parent (or (%trusted-trace-context server target (or remote-addr peer-addr) headers)
                                          :none)
                              :attributes (list "http.request.method" method
                                                ;; no query: it can hold a token (#154)
                                                "url.path" (target-path target)))
    (let ((*%request* (%make-request (stack-telemetry:current-span)))
          (stack-log:*log-context*
            (append stack-log:*log-context*
                    (and peer-addr (list :peer-addr peer-addr :peer-port peer-port))
                    (list :method method :target (target-path target)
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

(defmacro with-request-span ((&key method target peer-addr peer-port
                                server remote-addr headers)
                             &body body)
  "Run BODY, which answers one request, inside a telemetry-protocol server span
`http.server.request`.  METHOD and TARGET (strings; the TARGET-PATH of the
second), PEER-ADDR and PEER-PORT when given, and the trace and span ids are in
the log-protocol context of BODY.
Returns BODY's values.  The span has the status of NOTE-RESPONSE-STATUS; it
ends as an error for a 5xx and after LOG-APP-ERROR.

The span continues the trace of HEADERS (an alist or a hash table; the form is
evaluated only when needed) if SERVER trusts the request with it
(SERVER-TRUST-TRACE-CONTEXT).  REMOTE-ADDR, for that decision only: the client's
address when PEER-ADDR is not given."
  `(%call-with-request-span (lambda () ,@body) ,method ,target ,peer-addr ,peer-port
                            ,server ,remote-addr (lambda () ,headers)))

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

(defvar *log-app-error-text* nil
  "True: the line of an app error has the error's text, secrets redacted and at most
1000 characters of it.  NIL (default): its type only, since the text can hold a
token or content of the request (#154).  The span never has the text.  NIL in
STACK-TELEMETRY:*RECORD-EXCEPTION-MESSAGES* wins.  Server threads see the global
value: SETF it, a binding around SERVE is not enough.")

(defparameter +max-error-text+ 1000
  "Characters of an app error's text that *LOG-APP-ERROR-TEXT* lets into the log.")

(defun %app-error-text (condition)
  "The text of CONDITION for the log, redacted, then cut; NIL when it stays out."
  (when (and *log-app-error-text* stack-telemetry:*record-exception-messages*)
    (let ((text (stack-telemetry:redact-text
                 (or stack-telemetry:*redaction-policy*
                     (stack-telemetry:make-default-redaction-policy))
                 (princ-to-string condition))))
      (subseq text 0 (min (length text) +max-error-text+)))))

(defun log-app-error (server logger condition &key late)
  "The line for an app error, with the type of CONDITION; its text is there only when
*LOG-APP-ERROR-TEXT* says so, and never in the span.  LATE: the response head was
already out, so the backend aborts the response."
  (when *%request*
    (setf (%request-failed *%request*) t)
    (let ((stack-telemetry:*record-exception-messages* nil))
      (stack-telemetry:record-span-exception stack-telemetry:*telemetry-backend*
                                             (%request-span *%request*) condition)))
  (let ((text (%app-error-text condition)))
    (apply #'log-server-event server :error logger
           (if late
               "app error after the response head; response aborted"
               "app error")
                                     :error (%condition-type condition)
           (and text (list :text text)))))

(defun log-refused-request (server logger status reason)
  "The line for a request the backend answers itself, with STATUS, because of
REASON (a string); the app is not called."
  (note-response-status status)
  (log-server-event server :warn logger "request refused"
                    :status status :reason reason))
