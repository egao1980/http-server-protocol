(in-package #:http-server-http1)

;;; The requests of one connection, over any binary stream.  Sockets, TLS,
;;; threads and timeouts are the backend's.

(defstruct (link (:constructor make-link (server stream logger scheme remote-addr
                                                 remote-port extra connection-error
                                                 read-timeout-p peer-closed-p)))
  "One client connection."
  (server nil :read-only t)
  (stream nil :read-only t)
  (logger nil :read-only t)
  (scheme nil :read-only t)
  (remote-addr nil :read-only t)
  (remote-port nil :read-only t)
  (extra nil :read-only t)
  (connection-error nil :read-only t)
  (read-timeout-p nil :read-only t)
  (peer-closed-p nil :read-only t)
  (aborted nil))

(defun serve-connection (server stream
                         &key logger (scheme "http") remote-addr remote-port extra
                           (connection-error 'stream-error)
                           (read-timeout-p (constantly nil)) peer-closed-p
                           (stop-p (constantly nil)) (busy (constantly nil)))
  "Answer the HTTP/1.1 requests on STREAM (binary, both ways) with SERVER's app
until the connection should end.  The caller closes STREAM.
→ :ABORTED when the app failed in the middle of a reply, else NIL.  After
:ABORTED a TLS stream must close without a close_notify, so the client sees a
truncated reply also when the reply ends with the connection (HTTP/1.0).
LOGGER: the logger name of the log lines.  SCHEME, REMOTE-ADDR, REMOTE-PORT and
EXTRA (a plist) go into the env.  CONNECTION-ERROR: type specifier of what a
lost or slow client signals from STREAM; such an error leaves this function.
READ-TIMEOUT-P: true of the errors that are STREAM's read timeout; while the app
reads the request body, REQUEST-BODY-TIMEOUT (408) takes its place.
PEER-CLOSED-P: a function of no arguments, true once the client closed STREAM;
it must not wait nor drop input.  It answers the app's REQUEST-PEER-CLOSED-P,
called from any thread but only during a request (0.3.0, #147).
STOP-P is asked before each request.  BUSY is called with T once a request head
is read and with NIL after its reply."
  (let ((link (make-link server stream logger scheme remote-addr remote-port extra
                         connection-error read-timeout-p peer-closed-p)))
    (loop while (and (not (funcall stop-p))
                     (%serve-request link busy)))
    (and (link-aborted link) :aborted)))

(defun %refuse (link status reason)
  "STATUS with an empty body and Connection: close; the app is not called.
Logs one line with STATUS and REASON.  → NIL (the connection closes)."
  (let ((stream (link-stream link)))
    (srv:log-refused-request (link-server link) (link-logger link) status reason)
    (hp:write-response-head stream status '(("Content-Type" . "text/plain")
                                            ("Content-Length" . 0)
                                            ("Connection" . "close")))
    (finish-output stream)
    nil))

(defun %serve-request (link busy)
  "Read one request and answer it.  True when the connection stays open."
  (multiple-value-bind (method target version headers)
      (handler-case (hp:read-request-head (link-stream link))
        (hp:incomplete-request-head ()
          (return-from %serve-request nil))
        (hp:http-request-error (e)
          (return-from %serve-request
            (%refuse link (hp:request-error-status e) (princ-to-string e)))))
    (unless method
      (return-from %serve-request nil))
    (funcall busy t)
    (unwind-protect (%answer link method target version headers)
      (funcall busy nil))))

(defun %answer (link method target version headers)
  "Answer one request inside a server span; its log lines carry the method,
the target and the trace and span ids."
  (srv:with-request-span (:method method :target target
                          :server (link-server link) :remote-addr (link-remote-addr link)
                          :headers headers)
    (multiple-value-bind (keep-open status)
        (%answer-request link method target version headers)
      (when status
        (srv:note-response-status status))
      keep-open)))

(defun %app-body (link exchange body)
  "BODY as the app reads it.  A read timeout is REQUEST-BODY-TIMEOUT and ends
the connection (#132); a lost client is noted in EXCHANGE as a peer error."
  (srv:make-request-body-stream
   body
   (lambda (e)
     (cond ((funcall (link-read-timeout-p link) e)
            (setf (exchange-close exchange) t)
            (error 'srv:request-body-timeout :cause e))
           ((typep e (link-connection-error link))
            (setf (exchange-peer-error exchange) e))))))

(defun %peer-watch (link)
  "→ two functions: LINK's PEER-CLOSED-P for one request's env, and the one that
ends it, after which the first answers NIL and leaves the stream alone.  NIL and
a no-op without a PEER-CLOSED-P."
  (let ((ask (link-peer-closed-p link))
        (lock (cc:make-lock :name "peer watch"))
        (live t))
    (if ask
        (values (lambda () (cc:with-lock (lock) (and live (funcall ask))))
                (lambda () (cc:with-lock (lock) (setf live nil))))
        (values nil (constantly nil)))))

(defun %answer-request (link method target version headers)
  "→ true when the connection stays open, and the status sent (or NIL)."
  (let ((request-method (%method-keyword method))
        (server (link-server link))
        (stream (link-stream link)))
    (unless request-method
      (return-from %answer-request
        (values (%refuse link 501 "unknown method") 501)))
    (multiple-value-bind (kind length parts)
        (handler-case (multiple-value-bind (kind length) (hp:request-body-framing headers)
                        (values kind length (%read-target request-method target headers)))
          (hp:http-request-error (e)
            (let ((status (hp:request-error-status e)))
              (return-from %answer-request
                (values (%refuse link status (princ-to-string e)) status)))))
      (let* ((body (if (eq kind :chunked)
                       (hp:make-chunked-input-stream stream)
                       (hp:make-content-length-input-stream stream (or length 0))))
             (exchange (make-exchange stream version method
                                      (%client-close-p version headers)
                                      (lambda (condition late refused-status)
                                        (if refused-status
                                            (srv:log-refused-request server (link-logger link)
                                                                     refused-status
                                                                     (princ-to-string condition))
                                            (srv:log-app-error server (link-logger link)
                                                               condition :late late)))
                                      (link-connection-error link)))
             (env (%make-env :method request-method :target target :parts parts :version version
                             :headers headers :length length
                             :body (%app-body link exchange body)
                             :scheme (link-scheme link)
                             :server-name (srv:server-host server)
                             :server-port (srv:server-port server)
                             :remote-addr (link-remote-addr link)
                             :remote-port (link-remote-port link)
                             :extra (link-extra link))))
        (when (and (not (eq kind :none)) (%expects-continue-p version headers))
          (hp:write-response-head stream 100 '())
          (finish-output stream))
        (multiple-value-bind (peer-closed-p end-watch) (%peer-watch link)
          (unwind-protect
               (%respond exchange (srv:server-app server)
                         (if peer-closed-p
                             (list* :http-server-protocol.peer-closed-p peer-closed-p env)
                             env))
            (funcall end-watch)))
        (setf (link-aborted link) (exchange-aborted exchange))
        (values (and (not (exchange-close exchange))
                     (handler-case (%drain-body body)
                       (error (e)
                         (unless (typep e `(or hp:http-request-error
                                               ,(link-connection-error link)))
                           (error e)))))
                (exchange-status exchange))))))
