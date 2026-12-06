(defpackage #:http-server-backend-woo/tests
  (:use #:cl #:rove #:http-server-protocol/tests/raw)
  (:local-nicknames (#:srv #:http-server-protocol)))

(in-package #:http-server-backend-woo/tests)

;;; Woo backend: the response-error contract (#19).  Unix / libev only.

(defvar *log* nil "String stream capturing vom output during a test.")

(defmacro %with-woo ((port) &body body)
  `(let* ((,port (free-port))
          (old-stream vom:*log-stream*)
          (server nil))
     (setf *log* (make-string-output-stream)
           vom:*log-stream* *log*)
     (unwind-protect
          (progn
            (setf server (srv:serve #'contract-app
                                    :host "127.0.0.1" :port ,port
                                    :backend (http-server-backend-woo:make-woo-backend)))
            (sleep 0.3)
            ,@body)
       (when server (srv:stop server))
       (setf vom:*log-stream* old-stream))))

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
    (dolist (path '("/early" "/bad-list"))
      (testing path
        (%with-woo (port)
          (check-early-500 port path)))))

  (deftest woo-empty-503-keeps-empty-body
    (%with-woo (port)
      (check-empty-503 port))))

#+win32
(deftest woo-unix-only
  (skip "Woo backend is Unix-only (libev)"))
