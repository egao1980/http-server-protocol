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
