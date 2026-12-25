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

(deftype %connection-error ()
  "What ends one connection: its peer, the network, TLS or a timeout."
  '(or stream-error io:io-socket-error cl-stack-ssl:cl+ssl-error))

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
                       (%log server "accept failed: ~A" e))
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
                                     (%log server "connection task failed: ~A" e)))
      (ev:event-error (e)
        (%log server "cannot start a connection task: ~A" e)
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
  (unwind-protect
       (handler-case (%serve-connection server conn)
         (io:io-timeout () nil)         ; idle or slow peer
         (hp:incomplete-request-head () nil)
         (%connection-error (e)
           (unless (%stopping server)
             (%log server "connection closed: ~A" e))))
    (%close-connection conn)
    (%forget server conn)))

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

(defun %refuse (stream status)
  "STATUS with an empty body and Connection: close; the app is not called.
→ NIL (the connection closes)."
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
            (%refuse stream (hp:request-error-status e)))))
    (unless method
      (return-from %serve-request nil))
    (setf (connection-busy conn) t)
    (unwind-protect (%answer server conn stream method target version headers)
      (setf (connection-busy conn) nil))))

(defun %answer (server conn stream method target version headers)
  (let ((request-method (%method-keyword method)))
    (unless request-method
      (return-from %answer (%refuse stream 501)))
    (when (%repeated-content-length-p headers)
      (return-from %answer (%refuse stream 400)))
    (multiple-value-bind (kind length)
        (handler-case (hp:request-body-framing headers)
          (hp:http-request-error (e)
            (return-from %answer (%refuse stream (hp:request-error-status e)))))
      (let* ((body (if (eq kind :chunked)
                       (hp:make-chunked-input-stream stream)
                       (hp:make-content-length-input-stream stream (or length 0))))
             (exchange (make-exchange stream version method
                                      (%client-close-p version headers)
                                      (lambda (control &rest args)
                                        (apply #'%log server control args))))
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
        (and (not (exchange-close exchange))
             (handler-case (%drain-body body)
               ((or hp:http-request-error %connection-error) () nil)))))))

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
