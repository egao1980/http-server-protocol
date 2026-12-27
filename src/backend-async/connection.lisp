(in-package #:http-server-backend-async)

;;; Accept loop and one task per connection.  The task owns its stream:
;;; every exit closes it, forgets it and returns its worker permit.  STOP
;;; only shuts streams down.

(defparameter +logger+ "HTTP-SERVER-BACKEND-ASYNC" "The logger of this backend's lines (#122).")

(deftype %connection-error ()
  "What ends one connection: its peer, the network, TLS or a timeout."
  '(or stream-error io:io-socket-error cl-stack-ssl:cl+ssl-error))

(defstruct (connection (:constructor make-connection (raw permits)))
  (raw nil :read-only t)                ; the accepted DEADLINE-STREAM
  (permits nil :read-only t)            ; the semaphore its permit came from
  (stream nil)                          ; RAW, or the TLS stream over it
  (thread nil)                          ; the task's thread
  (busy nil)                            ; between a request head and its reply
  (stalled nil)                         ; the peer takes no output: do not flush
  (aborted nil)                         ; the app failed in the middle of a reply
  (extra '()))                          ; env keys of the TLS peer

(defun %accept-loop (server)
  "Take connections until the listener closes, one worker permit each."
  (let ((listener (%listener server))
        (permits (%permits server)))
    (loop
      (loop until (or (%stopping server)
                      (cc:wait-on-semaphore permits :timeout 0.2)))
      (when (%stopping server)
        (return))
      (let ((raw (handler-case
                     (io:socket-accept listener :read-timeout (%read-timeout server)
                                                :write-timeout (%write-timeout server))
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
      (flet ((lost (e)
               (unless (%stopping server)
                 (%log server :info "connection closed" :reason (princ-to-string e)))))
        (unwind-protect
             (handler-case (%serve-connection server conn)
               (io:io-write-timeout (e)   ; takes nothing of its reply (#153)
                 (setf (connection-stalled conn) t)
                 (lost e))
               (io:io-timeout ()          ; idle or slow peer
                 (%log server :debug "connection timed out"))
               (%connection-error (e) (lost e)))
          (%close-connection conn)
          (%forget server conn))))))

(defun %peer-closed-p (stream raw)
  "True when the client closed STREAM (RAW, or TLS over it).  Never waits.
An open socket is readable only with octets to read, and LISTEN takes those into
STREAM's buffer: readable with nothing to listen to is the end.  Asked twice, as
a TLS record may come in parts."
  (flet ((ended ()
           (and (not (listen stream))
                (io:wait-readable raw :timeout 0)
                (not (listen stream)))))
    (handler-case (and (ended) (ended))
      (%connection-error () t))))

(defun %serve-connection (server conn)
  "TLS handshake when the server has a context, then every request."
  (let* ((ctx (%tls-context server))
         (raw (connection-raw conn))
         (stream (if ctx
                     (cl+ssl:with-global-context (ctx)
                       (io:wrap-tls-server
                        raw :handshake-timeout (io:deadline-stream-read-timeout raw)))
                     raw)))
    (setf (connection-stream conn) stream)
    (when ctx
      (setf (connection-extra conn) (%peer-env stream)))
    (setf (connection-aborted conn)
          (http-server-http1:serve-connection
           server stream
           :logger +logger+
           :scheme (if ctx "https" "http")
           :remote-addr (%ip-text (io:deadline-stream-peer-host raw))
           :remote-port (io:deadline-stream-peer-port raw)
           :extra (connection-extra conn)
           :connection-error '%connection-error
           :read-timeout-p
           (lambda (e) (typep e 'io:io-read-timeout))
           :peer-closed-p (lambda () (%peer-closed-p stream raw))
           :stop-p (lambda () (%stopping server))
           :busy (lambda (busy) (setf (connection-busy conn) busy))))))

(defun %peer-env (tls)
  "Env keys of TLS's client certificate (#42): DER or NIL, and verified."
  (let ((ssl (cl-stack-ssl:ssl-stream-handle (io:tls-stream-ssl-stream tls))))
    (multiple-value-bind (der verified)
        (and ssl (cl-stack-ssl:ssl-peer-certificate ssl))
      (list :ssl-client-cert der
            :ssl-client-verified (and der verified t)))))

(defun %drop-pending (raw)
  "Read and drop what RAW already holds (64 KiB at most, never waits), so
the close does not reset a reply the peer has not read yet."
  (when (open-stream-p raw)
    (handler-case
        (let ((n (min (io:deadline-stream-pending-input raw) 65536)))
          (when (plusp n)
            (read-sequence (make-array n :element-type '(unsigned-byte 8)) raw)))
      (%connection-error () nil))))

(defun %close-quietly (stream &key abort)
  "Close STREAM; a peer already gone is no error here."
  (handler-case (close stream :abort abort)
    (%connection-error () nil)))

(defun %close-connection (conn)
  "Close CONN: close_notify on TLS (best effort; none after a reply the app
failed in, #137), then the socket.  A stalled peer's output is dropped: a flush
would wait for the write timeout again."
  (let ((raw (connection-raw conn))
        (stream (connection-stream conn))
        (stalled (connection-stalled conn)))
    (%drop-pending raw)
    (when (and stream (not (eq stream raw)))
      (%close-quietly stream :abort (or stalled (connection-aborted conn))))
    (%close-quietly raw :abort stalled)))

(defun %shutdown (conn)
  "End CONN's traffic from STOP; its task closes it."
  (handler-case (io:deadline-stream-shutdown (connection-raw conn))
    (%connection-error () nil)))
