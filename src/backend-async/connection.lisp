(in-package #:http-server-backend-async)

;;; Accept loop and one task per connection.  The task owns its stream:
;;; every exit closes it, forgets it and returns its worker permit.  STOP
;;; only shuts streams down.

(defstruct (connection (:constructor make-connection (raw permits)))
  (raw nil :read-only t)                ; the accepted DEADLINE-STREAM
  (permits nil :read-only t)            ; the semaphore its permit came from
  (stream nil)                          ; RAW, or the TLS stream over it
  (thread nil)                          ; the task's thread
  (busy nil)                            ; between a request head and its reply
  (extra '()))                          ; env keys of the TLS peer

(defun %accept-loop (server)
  "Take connections until the listener closes, one worker permit each."
  (let ((listener (%listener server))
        (permits (%permits server))
        (timeout (%read-timeout server)))
    (loop
      (loop until (or (%stopping server)
                      (cc:wait-on-semaphore permits :timeout 0.2)))
      (when (%stopping server)
        (return))
      (let ((raw (handler-case
                     (io:socket-accept listener :read-timeout timeout
                                                :write-timeout timeout)
                   (io:io-socket-error (e)
                     (unless (%stopping server)
                       (%log server :error "accept failed" :error (princ-to-string e)))
                     :failed))))
        (case raw
          ((nil) (cc:signal-semaphore permits) (return))
          (:failed (cc:signal-semaphore permits) (sleep 0.05))
          (t (%spawn server raw)))))))

(defun %spawn (server raw)
  "Run connection RAW as a task on the server's event loop."
  (let ((conn (make-connection raw (%permits server))))
    (unless (cc:with-lock ((%lock server))
              (unless (%stopping server)
                (push conn (%connections server))))
      (%close-quietly raw)
      (cc:signal-semaphore (connection-permits conn))
      (return-from %spawn nil))
    (handler-case
        (ev:submit (%event-backend server) (%event-loop server)
                   (lambda () (%run-connection server conn))
                   :executor (lambda (thunk)
                               (cc:make-thread thunk :name "async-server connection"))
                   :error-callback (lambda (e)
                                     (%log server :error "connection task failed" :error (princ-to-string e))))
      (ev:event-error (e)
        (%log server :error "cannot start a connection task" :error (princ-to-string e))
        (%close-quietly raw)
        (%forget server conn)))))

(defun %forget (server conn)
  (cc:with-lock ((%lock server))
    (setf (%connections server) (delete conn (%connections server)))
    (cc:condition-broadcast (%changed server)))
  ;; The permit goes back where it came from, even after STOP or a restart.
  (cc:signal-semaphore (connection-permits conn)))

(defun %run-connection (server conn)
  (setf (connection-thread conn) (cc:current-thread))
  (let ((raw (connection-raw conn)))
    (stack-log:with-context (:peer-addr (%ip-text (io:deadline-stream-peer-host raw))
                             :peer-port (io:deadline-stream-peer-port raw))
      (unwind-protect
           (handler-case (%serve-connection server conn)
             (io:io-timeout ()            ; idle or slow peer
               (%log server :debug "connection timed out"))
             (hp:incomplete-request-head () nil)
             (%connection-error (e)
               (unless (%stopping server)
                 (%log server :info "connection closed" :reason (princ-to-string e)))))
        (%close-connection conn)
        (%forget server conn)))))

(defun %serve-connection (server conn)
  "TLS handshake when the server has a context, then every request."
  (let* ((ctx (%tls-context server))
         (raw (connection-raw conn))
         (stream (if ctx
                     (cl+ssl:with-global-context (ctx)
                       (cl+ssl:make-ssl-server-stream raw))
                     raw)))
    (setf (connection-stream conn) stream)
    (when ctx
      (setf (connection-extra conn) (%peer-env stream)))
    (loop while (and (not (%stopping server))
                     (%serve-request server conn stream)))))

(defun %peer-env (tls)
  "Env keys of TLS's client certificate (#42): DER or NIL, and verified."
  (let ((ssl (cl-stack-ssl:ssl-stream-handle tls)))
    (multiple-value-bind (der verified)
        (and ssl (cl-stack-ssl:ssl-peer-certificate ssl))
      (list :ssl-client-cert der
            :ssl-client-verified (and der verified t)))))

(defun %refuse (server stream status reason)
  "STATUS with an empty body and Connection: close; the app is not called.
Logs one line with STATUS and REASON.  → NIL (the connection closes)."
  (%log server :warn "request refused" :status status :reason reason)
  (hp:write-response-head stream status '(("Content-Type" . "text/plain")
                                          ("Content-Length" . 0)
                                          ("Connection" . "close")))
  (finish-output stream)
  nil)

(defun %serve-request (server conn stream)
  "Read one request off STREAM and answer it.  True when the connection
stays open."
  (multiple-value-bind (method target version headers)
      (handler-case (hp:read-request-head stream)
        (hp:incomplete-request-head ()
          (return-from %serve-request nil))
        (hp:http-request-error (e)
          (return-from %serve-request
            (%refuse server stream (hp:request-error-status e) (princ-to-string e)))))
    (unless method
      (return-from %serve-request nil))
    (setf (connection-busy conn) t)
    (unwind-protect (%answer server conn stream method target version headers)
      (setf (connection-busy conn) nil))))

(defun %answer (server conn stream method target version headers)
  "Answer one request inside a server span; its log lines carry the method,
the target and the trace and span ids."
  (stack-telemetry:with-span ("http.server.request"
                              :kind :server
                              :attributes (list "http.request.method" method
                                                "url.path" target))
    (stack-log:with-context (:method method :target target
                             :trace-id (stack-telemetry:current-trace-id)
                             :span-id (stack-telemetry:current-span-id))
      (multiple-value-bind (keep-open status)
          (%answer-request server conn stream method target version headers)
        (when status
          (stack-telemetry:set-span-attribute stack-telemetry:*telemetry-backend*
                                              (stack-telemetry:current-span)
                                              "http.response.status_code" status))
        keep-open))))

(defun %answer-request (server conn stream method target version headers)
  "→ true when the connection stays open, and the status sent (or NIL)."
  (let ((request-method (%method-keyword method)))
    (unless request-method
      (return-from %answer-request
        (values (%refuse server stream 501 "unknown method") 501)))
    (multiple-value-bind (kind length)
        (handler-case (hp:request-body-framing headers)
          (hp:http-request-error (e)
            (let ((status (hp:request-error-status e)))
              (return-from %answer-request
                (values (%refuse server stream status (princ-to-string e)) status)))))
      (let* ((body (if (eq kind :chunked)
                       (hp:make-chunked-input-stream stream)
                       (hp:make-content-length-input-stream stream (or length 0))))
             (exchange (make-exchange stream version method
                                      (%client-close-p version headers)
                                      (lambda (message &rest fields)
                                        (apply #'%log server :error message fields))))
             (env (%make-env :method request-method :target target :version version
                             :headers headers :body body :length length
                             :scheme (if (%tls-context server) "https" "http")
                             :server-name (server-host server)
                             :server-port (server-port server)
                             :remote-addr
                             (%ip-text (io:deadline-stream-peer-host (connection-raw conn)))
                             :remote-port
                             (io:deadline-stream-peer-port (connection-raw conn))
                             :extra (connection-extra conn))))
        (when (and (not (eq kind :none)) (%expects-continue-p version headers))
          (hp:write-response-head stream 100 '())
          (finish-output stream))
        (%respond exchange (server-app server) env)
        (values (and (not (exchange-close exchange))
                     (handler-case (%drain-body body)
                       ((or hp:http-request-error %connection-error) () nil)))
                (exchange-status exchange))))))

(defun %drop-pending (raw)
  "Read and drop what RAW already holds (64 KiB at most, never waits), so
the close does not reset a reply the peer has not read yet."
  (when (open-stream-p raw)
    (handler-case
        (let ((n (min (io:deadline-stream-pending-input raw) 65536)))
          (when (plusp n)
            (read-sequence (make-array n :element-type '(unsigned-byte 8)) raw)))
      (%connection-error () nil))))

(defun %close-quietly (stream)
  "Close STREAM; a peer already gone is no error here."
  (handler-case (close stream)
    (%connection-error () nil)))

(defun %close-connection (conn)
  "Close CONN: close_notify on TLS (best effort), then the socket."
  (let ((raw (connection-raw conn))
        (stream (connection-stream conn)))
    (%drop-pending raw)
    (when (and stream (not (eq stream raw)))
      (%close-quietly stream))
    (%close-quietly raw)))

(defun %shutdown (conn)
  "End CONN's traffic from STOP; its task closes it."
  (handler-case (io:deadline-stream-shutdown (connection-raw conn))
    (%connection-error () nil)))
