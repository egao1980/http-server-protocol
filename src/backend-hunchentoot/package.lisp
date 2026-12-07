(defpackage #:http-server-backend-hunchentoot
  (:use #:cl #:http-server-protocol)
  (:export #:hunchentoot-backend
           #:make-hunchentoot-backend
           #:use-hunchentoot-backend
           #:*unread-body-drain-limit*
           #:*unread-body-discard-limit*))

(in-package #:http-server-backend-hunchentoot)
