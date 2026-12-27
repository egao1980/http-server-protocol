(in-package #:http-server-protocol/tests)

(defun %http-get (host port path)
  (let* ((sock (usocket:socket-connect host port :element-type 'character
                                       :timeout 5))
         (stream (usocket:socket-stream sock)))
    (unwind-protect
         (progn
           (format stream "GET ~a HTTP/1.0~c~cHost: ~a~c~cConnection: close~c~c~c~c"
                   path #\return #\linefeed host
                   #\return #\linefeed #\return #\linefeed
                   #\return #\linefeed)
           (finish-output stream)
           (with-output-to-string (out)
             (loop for line = (read-line stream nil nil)
                   while line
                   do (write-line line out))))
      (ignore-errors (usocket:socket-close sock)))))

(deftest-parametrize connection-close-token
    ((value expected)
     (nil nil)
     ("" nil)
     ("close" t)
     ("Close" t)
     ("keep-alive, close" t)
     ("x-other ,	CLOSE" t)
     ("not-closed" nil)
     ("keep-alive" nil))
  (ok (eq expected (srv:connection-close-p value))))

(defun %echo-app (env)
  (declare (ignore env))
  '(200 (:content-type "text/plain") ("ok")))

(deftest serve-get-ok
  (let* ((port (free-port))
         (server (srv:serve #'%echo-app :host "127.0.0.1" :port port
                            :background t)))
    (unwind-protect
         (progn
           (ok (srv:running-p server))
           (sleep 0.15)
           (let ((body (%http-get "127.0.0.1" port "/")))
             (ok (search "200" body))
             (ok (search "ok" body))))
      (srv:stop server)
      (ok (not (srv:running-p server))))))

(deftest with-server-stops
  (let ((port (free-port))
        (saw nil))
    (srv:with-server (s #'%echo-app :host "127.0.0.1" :port port)
      (setf saw (srv:running-p s))
      (sleep 0.1)
      (ok (search "ok" (%http-get "127.0.0.1" port "/"))))
    (ok saw)))

(deftest stop-idempotent
  (let* ((port (free-port))
         (s (srv:serve #'%echo-app :host "127.0.0.1" :port port)))
    (srv:stop s)
    (ok (not (srv:running-p s)))
    (srv:stop s)
    (ok (not (srv:running-p s)))))

;;; #88: one name for the running flag, a generic a backend can specialise.

(defclass %always-running-server (srv:http-server) ())

(defmethod srv:running-p ((server %always-running-server)) t)

(deftest running-p-is-the-one-flag
  (let ((s (make-instance 'srv:http-server :host "127.0.0.1" :port 0 :app #'%echo-app)))
    (ng (srv:running-p s))
    (setf (srv:running-p s) t)
    (ok (srv:running-p s))
    (setf (srv:running-p s) nil)
    (ng (srv:running-p s)))
  (ok (srv:running-p (make-instance '%always-running-server))))

(defun %exported-condition-classes ()
  (let (classes)
    (do-external-symbols (s :http-server-protocol)
      (let ((class (find-class s nil)))
        (when (and class (subtypep class 'condition))
          (push s classes))))
    (sort classes #'string< :key #'symbol-name)))

(deftest exported-conditions-print-without-initargs
  ;; #82: the root report printed the condition with ~A, i.e. itself.
  (dolist (name (%exported-condition-classes))
    (let ((text (handler-case (princ-to-string (make-condition name))
                  (storage-condition () nil)
                  (error () nil))))
      (ok (and text (plusp (length text)))
          (format nil "~(~A~) prints" name)))))

;;; #154: what an app error leaves in the span and the log line.

(define-condition %quoting-error (error)
  ((text :initarg :text :reader %quoting-error-text))
  (:report (lambda (c s) (write-string (%quoting-error-text c) s))))

(defun %app-error-traces (text &key late)
  "→ the log text and the printed span events of an app error that says TEXT."
  (let* ((log (make-string-output-stream))
         (stack-telemetry:*telemetry-backend*
           (stack-telemetry:make-recording-telemetry-backend))
         (server (make-instance 'srv:http-server :app #'%echo-app :log log)))
    (srv:with-request-span (:method "GET" :target "/x")
      (srv:log-app-error server "T" (make-condition '%quoting-error :text text)
                         :late late))
    (values (get-output-stream-string log)
            (prin1-to-string
             (mapcan (lambda (span)
                       (mapcar #'stack-telemetry:telemetry-event-attributes
                               (stack-telemetry:telemetry-span-events span)))
                     (stack-telemetry:recorded-spans
                      stack-telemetry:*telemetry-backend*))))))

(deftest-parametrize app-error-text-is-off-by-default
    ((late) (nil) (t))
  (multiple-value-bind (log events) (%app-error-traces "id s3cr3t-arg" :late late)
    (ok (search "%QUOTING-ERROR" log) "the type is in the log")
    (ok (search "%QUOTING-ERROR" events) "and in the span")
    (ng (search "s3cr3t-arg" log))
    (ng (search "s3cr3t-arg" events))))

(deftest app-error-text-can-be-logged
  (let ((srv:*log-app-error-text* t))
    (multiple-value-bind (log events)
        (%app-error-traces "cannot open x, password=hunter2")
      (ok (search "cannot open x" log) "the text")
      (ng (search "hunter2" log) "redacted")
      (ng (search "cannot open x" events) "the span never has it"))
    (ok (< (length (%app-error-traces (make-string 100000 :initial-element #\x))) 2000)
        "capped")
    (let ((stack-telemetry:*record-exception-messages* nil))
      (ng (search "cannot open x" (%app-error-traces "cannot open x"))
          "*record-exception-messages* NIL wins"))))

(deftest target-path-drops-the-query
  (ok (equal "/a" (srv:target-path "/a")))
  (ok (equal "/a" (srv:target-path "/a?b=1?c")))
  (ok (equal "http://x/a" (srv:target-path "http://x/a?b")))
  (ok (equal "" (srv:target-path "?b")))
  (ok (null (srv:target-path nil))))

(deftest a-trust-function-gets-the-whole-target
  (let ((server (make-instance 'srv:http-server :app #'%echo-app))
        (seen nil))
    (setf (srv:server-trust-trace-context server)
          (lambda (request) (setf seen (getf request :request-uri)) nil))
    (srv:with-request-span (:method "GET" :target "/a?b=1" :server server
                            :headers (make-hash-table :test 'equal))
      nil)
    (ok (equal "/a?b=1" seen))))

(deftest a-trust-function-error-is-logged-by-type
  (let* ((log (make-string-output-stream))
         (server (make-instance 'srv:http-server :app #'%echo-app :log log)))
    (setf (srv:server-trust-trace-context server)
          (lambda (request) (error "bad ~A" (getf request :request-uri))))
    (srv:with-request-span (:method "GET" :target "/s3cr3t-target" :server server
                            :headers (make-hash-table :test 'equal))
      nil)
    (let ((line (get-output-stream-string log)))
      (ok (search "trust-trace-context failed" line))
      (ok (search "SIMPLE-ERROR" line))
      (ng (search "bad /s3cr3t-target" line)))))
