(in-package #:http-server-protocol/tests)

;;; Hunchentoot backend: the response-error contract (#16, #18) and
;;; stop noise (#20).  Raw loopback socket so we see the bytes on the wire.

(defmacro %with-streaming-server ((port log) &body body)
  `(let* ((,port (free-port))
          (,log (make-string-output-stream))
          (server (srv:serve #'contract-app :host "127.0.0.1" :port ,port
                             :log ,log)))
     (declare (ignorable ,log))
     (unwind-protect
          (progn
            (sleep 0.1)
            ,@body)
       (srv:stop server))))

(deftest streaming-ok-ends-with-last-chunk
  (%with-streaming-server (port log)
    (check-streaming-ok port)))

(deftest late-body-failure-aborts-connection
  (%with-streaming-server (port log)
    (check-late-abort port "/late")
    (sleep 0.1)
    (let ((logged (get-output-stream-string log)))
      (ok (= 1 (count-of "after the response head" logged)) "error logged once")
      (ok (not (search "is not of type" logged)) "no write-to-NIL noise"))))

(deftest late-bad-chunk-aborts-connection
  ;; #18: Clack's writer swallowed the type-error; the body ended cleanly.
  (dolist (path '("/bad-chunk" "/bad-vector"))
    (testing path
      (let ((*error-output* (make-string-output-stream)))
        (%with-streaming-server (port log)
          (check-late-abort port path)
          (sleep 0.1)
          (let ((logged (get-output-stream-string log)))
            (ok (= 1 (count-of "after the response head" logged))
                "error logged once")
            (ok (not (search "Error when writing to socket"
                             (get-output-stream-string *error-output*)))
                "not swallowed by Clack's writer")))))))

(deftest early-body-failure-is-500
  (%with-streaming-server (port log)
    (check-early-500 port "/early")))

(deftest bad-list-body-is-500
  ;; #18: a non-string list element fails before the head is sent.
  (%with-streaming-server (port log)
    (check-early-500 port "/bad-list")
    (sleep 0.1)
    ;; not "42" alone: the log timestamp may hold it (#40)
    (ok (= 1 (count-of "app error" (get-output-stream-string log))) "error logged once")))

(deftest empty-503-keeps-empty-body
  (%with-streaming-server (port log)
    (check-empty-503 port)))

;;; #81: a NIL body on a status without a body is no content, not "".

(deftest no-body-status-with-nil-body-does-not-warn
  (dolist (status '(204 304))
    (testing (princ-to-string status)
      (let* ((log (make-string-output-stream))
             (s (srv:serve (lambda (env) (declare (ignore env)) (list status nil nil))
                           :host "127.0.0.1" :port 0 :log log)))
        (unwind-protect
             (let ((reply (raw-exchange (srv:server-port s) (get-request "/" :close t))))
               (ok (search (format nil " ~D " status) reply) "status sent")
               (ok (not (search "chunked" reply)) "no chunked framing"))
          (srv:stop s))
        (ok (not (search "Response body provided" (get-output-stream-string log)))
            "no body warning")))))

(deftest stop-logs-no-wake-failure
  ;; #20: a stop right after start raced the accept loop, which closed the
  ;; listener before Hunchentoot's wake-up connect.
  (let ((log (make-string-output-stream)))
    (dotimes (i 10)
      (let ((s (srv:serve #'contract-app :host "127.0.0.1" :port (free-port)
                          :log log)))
        (srv:stop s)))
    (ok (not (search "Wake-for-shutdown" (get-output-stream-string log))))))

;;; #80: STOP ends the workers of idle keep-alive connections.

(defun %live-workers (before)
  (remove-if-not (lambda (th)
                   (and (not (member th before))
                        (stack-concurrency:thread-alive-p th)
                        (search "hunchentoot-worker" (stack-concurrency:thread-name th))))
                 (stack-concurrency:all-threads)))

(deftest stop-ends-idle-keep-alive-workers
  (let* ((before (stack-concurrency:all-threads))
         (s (srv:serve #'contract-app :host "127.0.0.1" :port 0))
         (sock (usocket:socket-connect "127.0.0.1" (srv:server-port s)
                                       :element-type '(unsigned-byte 8))))
    (unwind-protect
         (let ((stream (usocket:socket-stream sock)))
           (write-sequence (map '(vector (unsigned-byte 8)) #'char-code
                                (get-request "/ok"))
                           stream)
           (finish-output stream)
           (sleep 0.3)
           (let ((workers (%live-workers before)))
             (ok workers "a worker holds the idle connection")
             (srv:stop s)
             (ok (loop repeat 100
                       thereis (notany #'stack-concurrency:thread-alive-p workers)
                       do (sleep 0.02))
                 "no worker outlives STOP")))
      (srv:stop s)
      (usocket:socket-close sock))))

(deftest request-span-and-log-lines
  (%with-streaming-server (port log)
    (check-request-log (lambda (path) (raw-exchange port (get-request path :close t)))
                       (lambda () (get-output-stream-string log))
                       "HTTP-SERVER-BACKEND-HUNCHENTOOT")
    (check-refused-query port (lambda () (get-output-stream-string log)))
    (raw-exchange port (get-request "/method" :close t :method "get"))
    (let ((text (wait-for-text (lambda () (get-output-stream-string log)) "status=501")))
      (ok (search "request refused" text) text))))

(deftest trace-context-needs-trust
  (%with-streaming-server (port log)
    (check-trace-context server (lambda (path headers)
                                  (raw-exchange port (get-request path :close t :headers headers))))
    (ok (search "trust-trace-context failed" (get-output-stream-string log)))))

(deftest serve-trust-trace-context
  (flet ((trust (&rest args)
           (srv:with-server (server (constantly '(204 () ())) :port (free-port)
                                                              :trust-trace-context (first args))
             (srv:server-trust-trace-context server))))
    (ok (null (trust nil)))
    (ok (eq t (trust t)))
    (ok (signals (srv:serve #'contract-app :port (free-port) :trust-trace-context "yes")
                 'type-error))))

(deftest serve-log-option
  ;; #25: one :log stream per server, the same key on every backend.
  (let ((log (make-string-output-stream)))
    (let ((s (srv:serve #'contract-app :host "127.0.0.1" :port (free-port)
                        :log log)))
      (unwind-protect
           (progn
             (ok (eq log (srv:server-log s)))
             (sleep 0.1)
             (check-early-500 (srv:server-port s) "/early")
             (sleep 0.1))
        (srv:stop s)))
    (ok (search "app error" (get-output-stream-string log))
        "app error in the :log stream")))

;;; #75: port 0 lets the OS choose; SERVER-PORT is the bound port.

(deftest foreground-start-blocks-until-stop
  (check-foreground-start
   (srv:backend-make-server srv:*http-server-backend* :host "127.0.0.1" :port 0
                                                      :app #'contract-app
                                                      :log (make-broadcast-stream))
   #'answers-ok-p))

(deftest port-0-reports-the-bound-port
  (let ((s (srv:serve #'contract-app :host "127.0.0.1" :port 0)))
    (unwind-protect
         (let ((port (srv:server-port s)))
           (if (ok (plusp port) "SERVER-PORT is the bound port")
               (check-streaming-ok port)))
      (srv:stop s))))

(deftest bound-address-is-reported
  (check-bound-address
   (lambda (host) (srv:serve #'contract-app :host host :port 0))))

;;; #105: a port this image already listens on is a bind error (Windows let
;;; a second listener bind it).

(deftest port-in-use-is-a-bind-error
  (let ((first (srv:serve #'contract-app :host "127.0.0.1" :port 0
                                         :log (make-broadcast-stream))))
    (unwind-protect
         (let ((server (srv:backend-make-server srv:*http-server-backend*
                                                :host "127.0.0.1"
                                                :port (srv:server-port first)
                                                :app #'contract-app
                                                :log (make-broadcast-stream))))
           (ok (signals (srv:start server) 'srv:http-server-bind-error))
           (ng (srv:running-p server))
           (ok (search "HTTP/1.1 200"
                       (raw-exchange (srv:server-port first)
                                     (get-request "/ignore-body" :close t)))
               "the first server still answers"))
      (srv:stop first))))

;;; Windows only: macOS (BSD) lets a wildcard listener share the port of
;;; a specific one with SO_REUSEADDR, as every server there does.
#+(or windows win32)
(deftest wildcard-over-port-in-use-is-a-bind-error
  (let ((first (srv:serve #'contract-app :host "127.0.0.1" :port 0
                                         :log (make-broadcast-stream))))
    (unwind-protect
         (let ((server (srv:backend-make-server srv:*http-server-backend*
                                                :host "0.0.0.0"
                                                :port (srv:server-port first)
                                                :app #'contract-app
                                                :log (make-broadcast-stream))))
           (ok (signals (srv:start server) 'srv:http-server-bind-error))
           (ng (srv:running-p server)))
      (srv:stop first))))

;;; #26: listen backlog and worker cap.

(defun %restart (server)
  "STOP SERVER within 10 s, then a new server on its port."
  (let ((stopper (stack-concurrency:make-thread (lambda () (srv:stop server))
                                                :name "stop server")))
    (loop repeat 500 while (stack-concurrency:thread-alive-p stopper)
          do (sleep 0.02))
    (ok (not (stack-concurrency:thread-alive-p stopper)) "STOP returns"))
  (srv:serve #'contract-app :host "127.0.0.1" :port (srv:server-port server)
                            :log (make-broadcast-stream)))

(deftest child-process-does-not-keep-the-port
  ;; #121: on Windows a child inherited the listener and the accepted sockets.
  (let* ((server (srv:serve #'contract-app :host "127.0.0.1" :port 0
                                           :log (make-broadcast-stream)))
         (child (progn
                  (ok (answers-ok-p (srv:server-port server)))
                  (uiop:launch-program (if (uiop:os-windows-p)
                                           '("ping" "-n" "20" "127.0.0.1")
                                           '("sleep" "20"))))))
    (unwind-protect
         (progn
           (setf server (%restart server))
           (ok (uiop:process-alive-p child) "the child still runs")
           (ok (answers-ok-p (srv:server-port server)) "the new server answers"))
      (srv:stop server)
      (uiop:terminate-process child)
      (uiop:wait-process child))))

(deftest restart-under-a-redialling-client
  ;; #115: a page redials its server through every restart.
  (let* ((server (srv:serve #'contract-app :host "127.0.0.1" :port 0
                                           :log (make-broadcast-stream)))
         (port (srv:server-port server))
         (done nil)
         (client (stack-concurrency:make-thread
                  (lambda ()
                    (loop until done
                          do (ignore-errors
                               (let ((socket (usocket:socket-connect "127.0.0.1" port
                                                                     :timeout 1)))
                                 (sleep 0.02)
                                 (usocket:socket-close socket)))
                             (sleep 0.005)))
                  :name "redialling client")))
    (unwind-protect
         (loop repeat 5
               do (sleep 0.1)
                  (setf server (%restart server))
                  (ok (answers-ok-p port) "the new server answers"))
      (setf done t)
      (srv:stop server)
      (loop repeat 250 while (stack-concurrency:thread-alive-p client)
            do (sleep 0.02)))))

(deftest backlog-reaches-acceptor
  (let ((s (srv:serve #'contract-app :host "127.0.0.1" :port (free-port)
                      :backlog 256)))
    (unwind-protect
         (ok (eql 256 (hunchentoot:acceptor-listen-backlog
                       (http-server-backend-hunchentoot::%acceptor s))))
      (srv:stop s))))

(deftest burst-above-50-with-backlog
  ;; 80 connections open at once, over Hunchentoot's default backlog of 50.
  (let ((s (srv:serve #'contract-app :host "127.0.0.1" :port (free-port)
                      :backlog 256 :log (make-broadcast-stream))))
    (unwind-protect
         (progn
           (sleep 0.1)
           (multiple-value-bind (answered failed) (burst (srv:server-port s) 80)
             (ok (zerop failed) "every connect succeeds")
             (ok (= 80 answered) "every request answered 200")))
      (srv:stop s))))

(deftest worker-cap-answers-503
  ;; MAX-THREAD-COUNT / MAX-ACCEPT-COUNT on the backend: over the cap a
  ;; connection gets 503 at once, before it sends a request.  (Reading it
  ;; before writing: on Windows a write to the closed socket resets it and
  ;; drops the 503.)
  (let ((s (srv:serve #'contract-app :host "127.0.0.1" :port (free-port)
                      :log (make-broadcast-stream)
                      :backend (http-server-backend-hunchentoot:make-hunchentoot-backend
                                :max-thread-count 2 :max-accept-count 3)))
        (sockets '()))
    (unwind-protect
         (progn
           (sleep 0.1)
           (dotimes (i 3)
             (push (usocket:socket-connect "127.0.0.1" (srv:server-port s)
                                           :element-type '(unsigned-byte 8)
                                           :timeout 5)
                   sockets)
             (sleep 0.2))
           (ok (equal "HTTP/1.1 503" (status-line (first sockets) 5))
               "third connection, over the cap → 503"))
      (dolist (socket sockets) (ignore-errors (usocket:socket-close socket)))
      (srv:stop s))))

;;; #29: a bad percent escape reaches the app (raw :request-uri).

(defun %escape-app ()
  (let ((r (srv:make-router)))
    (srv:add-route r "/users/{name}"
                   (lambda (env) (list 200 '(:content-type "text/plain")
                                       (list (srv:route-param env :name))))
                   :name "user")
    (srv:add-route r "/q"
                   (lambda (env)
                     (list 200 '(:content-type "text/plain")
                           (list (format nil "~A|~A" (getf env :request-uri)
                                         (getf env :query-string)))))
                   :name "q")
    (srv:router-app r)))

(deftest bad-escape-reaches-the-app
  (let* ((log (make-string-output-stream))
         (port (free-port))
         (s (srv:serve (%escape-app) :host "127.0.0.1" :port port :log log)))
    (unwind-protect
         (progn
           (sleep 0.1)
           (dolist (path '("/users/%ZZ" "/users/abc%2" "/users/%"))
             (testing path
               (let ((reply (raw-exchange port (get-request path :close t))))
                 (ok (search "HTTP/1.1 400" reply))
                 (ok (search "text/plain" reply) "the router's 400"))))
           (let ((reply (raw-exchange port (get-request "/q?x=%ZZ&y=1" :close t))))
             (ok (search "HTTP/1.1 200" reply))
             (ok (search "/q?x=%ZZ&y=1|x=%ZZ&y=1" reply) "raw uri and query"))
           (let ((reply (raw-exchange port (get-request "/users/a%20b" :close t))))
             (ok (search "a b" reply) "good escapes still decode"))
           (sleep 0.1)
           (let ((logged (get-output-stream-string log)))
             (ok (not (search "HANDLER-DONE" logged)) "no THROW error")
             (ok (not (search "Error when creating REQUEST" logged)))))
      (srv:stop s))))

;;; #35: an unread request body must not become the next request.

(deftest unread-body-is-dropped
  (%with-streaming-server (port log)
    (check-unread-body port)))

(deftest unread-large-body-closes
  (%with-streaming-server (port log)
    (check-unread-large-body port)))

(deftest app-connection-close-closes
  (%with-streaming-server (port log)
    (dolist (path '("/close" "/close-stream"))
      (testing path (check-connection-close port path)))))

(deftest client-connection-close-closes
  (%with-streaming-server (port log) (check-client-close port)))

(deftest http-1.0-stream-is-not-chunked
  (%with-streaming-server (port log) (check-http-1.0-stream port)))

(deftest server-name-and-port
  (%with-streaming-server (port log) (check-server-name port)))

;;; #41: the app reads the request body (Content-Length, chunked, large).

(deftest request-body-is-readable
  (%with-streaming-server (port log)
    (check-echo-body port)))

(deftest utf-8-request-body
  ;; #71: Hunchentoot's raw body stream decoded the body as Latin-1.
  (%with-streaming-server (port log)
    (check-utf8-body port)))

;;; #57: conflicting or invalid length headers: 400 and close (RFC 9112 6.3).

(deftest bad-framing-is-400-and-close
  (%with-streaming-server (port log)
    (check-bad-framing port)))

(deftest bad-chunk-is-400-and-logged
  (%with-streaming-server (port log)
    (check-bad-chunk port (lambda () (get-output-stream-string log)))))

;;; #111: no Server header naming the software.

(deftest no-server-header
  (%with-streaming-server (port log)
    (check-server-header port)))

;;; #107: list of octet vectors, HEAD Content-Length, string Content-Length.

(deftest body-shapes
  (%with-streaming-server (port log)
    (check-body-shapes port)))

(deftest head-has-no-body
  (%with-streaming-server (port log)
    (check-head-has-no-body port)))

(deftest file-body
  (%with-streaming-server (port log)
    (check-file-body port)))

(deftest odd-replies-and-requests
  (%with-streaming-server (port log)
    (check-short-body port)
    (check-bodyless-status port)
    (check-odd-requests port)))

(deftest body-timeout-is-408
  (let* ((log (make-string-output-stream))
         (server (srv:serve #'contract-app
                            :host "127.0.0.1" :port 0 :log log
                            :backend (http-server-backend-hunchentoot:make-hunchentoot-backend
                                      :read-timeout 0.5))))
    (unwind-protect
         (check-body-timeout (srv:server-port server)
                             (lambda () (get-output-stream-string log)))
      (srv:stop server))))
