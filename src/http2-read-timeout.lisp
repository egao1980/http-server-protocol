(in-package #:http-server-backend-http2)

;;; Read timeout (#62): a client that goes silent in the middle of a request
;;; body does not hold the stream and its body for ever.  Two places look:
;;;
;;; - the connection's own thread, when a frame comes in, resets the other
;;;   streams that stalled;
;;; - a client that sends nothing at all keeps that thread in a read.  TLS allows
;;;   no write from another thread meanwhile, so the server's watcher thread shuts
;;;   the socket down, and the connection ends as if the client had left.

(defun %now ()
  "Seconds."
  (/ (get-internal-real-time) internal-time-units-per-second))

(defun %await-body (stream)
  "STREAM's head is read: its body may follow."
  (let* ((connection (http2/core:get-connection stream))
         (server (http2-connect-server connection)))
    (when (and server (%read-timeout server))
      (setf (%body-at stream) (%now))
      (push stream (%waiting-streams connection))
      (stack-concurrency:with-lock ((%waiting-lock server))
        (pushnew connection (%waiting-connections server)))
      (%reset-stalled connection))))

(defun %unwatch-connection (server connection)
  (stack-concurrency:with-lock ((%waiting-lock server))
    (setf (%waiting-connections server)
          (remove connection (%waiting-connections server)))))

(defun %body-ended (stream)
  (let* ((connection (http2/core:get-connection stream))
         (server (http2-connect-server connection)))
    (when (member stream (%waiting-streams connection))
      (setf (%waiting-streams connection) (remove stream (%waiting-streams connection)))
      (unless (%waiting-streams connection)
        (%unwatch-connection server connection)))))

(defmethod http2/core:close-http2-stream :before ((stream http2-connect-stream) reason)
  (declare (ignore reason))
  (%body-ended stream))

(defmethod http2/server:cleanup-connection :after
    ((connection http2-connect-connection) &optional error)
  (declare (ignore error))
  (mapc #'%body-ended (%waiting-streams connection)))

(defun %stalled-p (stream)
  "True when the client left STREAM's body alone for the read timeout.  Time in
which the connection ran the app and read nothing does not count."
  (let ((connection (http2/core:get-connection stream)))
    (> (- (%now) (max (%body-at stream) (%reading-since connection)))
       (%read-timeout (http2-connect-server connection)))))

(defun %reset-stalled (connection)
  "RST_STREAM for the stalled streams of CONNECTION, from its own thread."
  (dolist (stream (%waiting-streams connection))
    (when (%stalled-p stream)
      (http-server-protocol:log-server-event
       (http2-connect-server connection) :warn +logger+
       "request body stalled; stream reset"
       :method (%method-string (http2/core:get-method stream))
       :target (http-server-protocol:target-path (http2/core:get-path stream)))
      (http2/core:write-rst-stream-frame stream http2/core:+cancel+)
      (http2/core:flush-http2-data connection)
      (http2/core:close-http2-stream stream :reset))))

(defun %close-if-stalled (server connection)
  "Shut CONNECTION's socket down when all it waits for has stalled.  A connection
that also carries a CONNECT tunnel is left alone."
  (let ((streams (%waiting-streams connection))
        (peer (%stream-peer (http2/core:get-network-stream connection))))
    (when (and streams
               (not (%busy connection))
               (every #'%stalled-p streams)
               (notany #'http2-stream-connect-dispatched-p
                       (http2/core:get-streams connection)))
      (http-server-protocol:log-server-event
       server :warn +logger+ "request body stalled; connection closed"
       :peer-addr (first peer) :peer-port (second peer))
      (handler-case
          (progn
            (usocket:socket-shutdown (getf (cddr peer) :socket) :io)
            ;; The reader may still be unwinding on Windows.
            (%unwatch-connection server connection))
        ((or stream-error usocket:socket-condition) () nil)))))

(defun %start-watcher (server)
  "Start the thread that looks for silent connections, until %STOP-WATCHER."
  (let ((timeout (%read-timeout server)))
    (when timeout
      (let ((stop (stack-concurrency:make-semaphore :name "http2 watcher")))
        (setf (%watcher-stop server) stop)
        (stack-concurrency:make-thread
         (lambda ()
           (loop until (stack-concurrency:wait-on-semaphore
                        stop :timeout (min 1 (/ timeout 4)))
                 do (dolist (connection (stack-concurrency:with-lock ((%waiting-lock server))
                                          (%waiting-connections server)))
                      (%close-if-stalled server connection))))
         :name (format nil "http2 read timeout, port ~D"
                       (http-server-protocol:server-port server)))))))

(defun %stop-watcher (server)
  (let ((stop (shiftf (%watcher-stop server) nil)))
    (when stop
      (stack-concurrency:signal-semaphore stop))))
