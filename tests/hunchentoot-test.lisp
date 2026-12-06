(in-package #:http-server-protocol/tests)

;;; Hunchentoot backend: the response-error contract (#16, #18) and
;;; stop noise (#20).  Raw loopback socket so we see the bytes on the wire.

(defmacro %with-streaming-server ((port log) &body body)
  `(let* ((,port (free-port))
          (,log (make-string-output-stream))
          (server (srv:serve #'contract-app :host "127.0.0.1" :port ,port)))
     (declare (ignorable ,log))
     (unwind-protect
          (progn
            (setf (hunchentoot:acceptor-message-log-destination
                   (http-server-backend-hunchentoot::%acceptor server))
                  ,log)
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
      (ok (= 1 (count-of "boom after the head" logged)) "error logged once")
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
    (ok (= 1 (count-of "42" (get-output-stream-string log))) "error logged once")))

(deftest empty-503-keeps-empty-body
  (%with-streaming-server (port log)
    (check-empty-503 port)))

(deftest stop-logs-no-wake-failure
  ;; #20: a stop right after start raced the accept loop, which closed the
  ;; listener before Hunchentoot's wake-up connect.
  (let ((log (make-string-output-stream)))
    (dotimes (i 10)
      (let ((s (srv:serve #'contract-app :host "127.0.0.1" :port (free-port))))
        (setf (hunchentoot:acceptor-message-log-destination
               (http-server-backend-hunchentoot::%acceptor s))
              log)
        (srv:stop s)))
    (ok (not (search "Wake-for-shutdown" (get-output-stream-string log))))))
