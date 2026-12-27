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
  (setf (%closed-p stream) t)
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

(defun %shut-down (connection)
  "End CONNECTION's traffic from another thread; its own thread closes it."
  (let ((net (http2/core:get-network-stream connection)))
    (handler-case
        (if (typep net 'cleartext-stream)
            (io-socket:deadline-stream-shutdown (%stream net))
            (usocket:socket-shutdown (getf (cddr (%stream-peer net)) :socket) :io))
      ((or stream-error usocket:socket-condition) () nil))))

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
      (%shut-down connection)
      ;; The reader may still be unwinding on Windows.
      (%unwatch-connection server connection))))

;;; Write timeout (#153): a client that stops reading, so its socket is full.  A
;;; reply goes out in pieces; one that is under way for the write timeout ends the
;;; connection: the blocked write then fails.  A reply queued in http2 for want of
;;; a flow-control window is not under way (#157).

(defun %call-on-wire (stream thunk)
  "Call THUNK, which sends one piece of STREAM's reply, under the watcher's eye."
  (when (%closed-p stream)
    (error 'stream-closed))
  (let* ((connection (http2/core:get-connection stream))
         (server (http2-connect-server connection)))
    (if (and server (%write-timeout server))
        (let ((write (cons connection (%now))))
          (stack-concurrency:with-lock ((%waiting-lock server))
            (push write (%writes server)))
          (unwind-protect (funcall thunk)
            (stack-concurrency:with-lock ((%waiting-lock server))
              (setf (%writes server) (remove write (%writes server) :test #'eq)))))
        (funcall thunk))))

(defun %lose (connection reason)
  "Note that CONNECTION's client is gone, with one log line for REASON."
  (unless (%lost connection)
    (setf (%lost connection) t)
    (let ((peer (%stream-peer (http2/core:get-network-stream connection))))
      (http-server-protocol:log-server-event
       (http2-connect-server connection) :info +logger+ "connection closed"
       :reason reason :peer-addr (first peer) :peer-port (second peer)))))

;;; Flow control (#157).  The app runs in the thread that reads the connection, so
;;; a write that has no window reads the client's frames itself until there is one.

(defun %drain (stream &key (above 0))
  "Wait until the client's window has let STREAM's queued output through, when it
is more than ABOVE octets.  Called under %CALL-ON-WIRE, so the write timeout is the
limit.  An app that writes from a thread of its own does not wait: the connection's
thread reads then."
  (let ((connection (http2/core:get-connection stream)))
    (when (eq (%busy connection) (stack-concurrency:current-thread))
      ;; Nothing was read while the app worked: no fault of a request body.
      (setf (%reading-since connection) (%now))
      (unless (handler-bind ((error (lambda (e) (%lose connection (princ-to-string e)))))
                (http2/stream-overlay:drain-output stream :above above))
        (error 'stream-closed)))))

(defun %close-untaken (server)
  "End the connections whose client has not taken the piece being sent."
  (let ((timeout (%write-timeout server))
        (now (%now)))
    (when timeout
      (loop for (connection . since)
              in (stack-concurrency:with-lock ((%waiting-lock server))
                   (%writes server))
            when (and (> (- now since) timeout)
                      (not (%lost connection)))
              do (%lose connection (format nil "the client took nothing for ~A s" timeout))
                 (%shut-down connection)))))

(defun %start-watcher (server)
  "Start the thread that looks for silent connections, and for clients that take
nothing, until %STOP-WATCHER."
  (let ((timeouts (remove nil (list (%read-timeout server) (%write-timeout server)))))
    (when timeouts
      (let ((stop (stack-concurrency:make-semaphore :name "http2 watcher")))
        (setf (%watcher-stop server) stop)
        (stack-concurrency:make-thread
         (lambda ()
           (loop until (stack-concurrency:wait-on-semaphore
                        stop :timeout (min 1 (/ (reduce #'min timeouts) 4)))
                 do (dolist (connection (stack-concurrency:with-lock ((%waiting-lock server))
                                          (%waiting-connections server)))
                      (%close-if-stalled server connection))
                    (%close-untaken server)))
         :name (format nil "http2 timeouts, port ~D"
                       (http-server-protocol:server-port server)))))))

(defun %stop-watcher (server)
  (let ((stop (shiftf (%watcher-stop server) nil)))
    (when stop
      (stack-concurrency:signal-semaphore stop))))
