(defpackage #:http-server-backend-woo/tests
  (:use #:cl #:rove #:http-server-protocol/tests/raw)
  (:local-nicknames (#:srv #:http-server-protocol)))

(in-package #:http-server-backend-woo/tests)

;;; Woo backend: the response-error contract (#19).  Unix / libev only.

(defvar *log* nil "The server's :log stream during a test.")

(defmacro %with-woo ((port) &body body)
  `(let* ((,port (free-port))
          (server nil))
     (setf *log* (make-string-output-stream))
     (unwind-protect
          (progn
            (setf server (srv:serve #'contract-app
                                    :host "127.0.0.1" :port ,port
                                    :log *log*
                                    :backend (http-server-backend-woo:make-woo-backend)))
            (sleep 0.3)
            ,@body)
       (when server (srv:stop server)))))

(defun %logged () (get-output-stream-string *log*))

#-win32
(progn
  (deftest woo-streaming-ok-ends-with-last-chunk
    (%with-woo (port)
      (check-streaming-ok port)))

  (deftest woo-late-failure-aborts-connection
    (dolist (path '("/late" "/bad-chunk" "/bad-vector"))
      (testing path
        (%with-woo (port)
          (check-late-abort port path)
          (sleep 0.1)
          (ok (= 1 (count-of "after the response head" (%logged)))
              "error logged once")))))

  (deftest woo-early-failure-is-500
    ;; #25: /bad-list got Woo's own 500 with an empty body.
    (dolist (path '("/early" "/bad-list"))
      (testing path
        (%with-woo (port)
          (check-early-500 port path)
          (sleep 0.1)
          (ok (= 1 (count-of (if (string= path "/early") "boom before the head" "is not of type")
                             (%logged)))
              "error logged once in :log")))))

  (deftest woo-empty-503-keeps-empty-body
    (%with-woo (port)
      (check-empty-503 port)))

  (deftest woo-burst-above-50-with-backlog
    ;; #26: :backlog reaches Woo (capped at its maximum, 128).
    (let ((server (srv:serve #'contract-app :host "127.0.0.1" :port (free-port)
                             :backlog 256 :log (make-broadcast-stream)
                             :backend (http-server-backend-woo:make-woo-backend))))
      (unwind-protect
           (progn
             (sleep 0.3)
             (multiple-value-bind (answered failed) (burst (srv:server-port server) 80)
               (ok (zerop failed) "every connect succeeds")
               (ok (= 80 answered) "every request answered 200")))
        (srv:stop server)))))

#+win32
(deftest woo-unix-only
  (skip "Woo backend is Unix-only (libev)"))
