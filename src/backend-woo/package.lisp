(defpackage #:http-server-backend-woo
  (:use #:cl #:http-server-protocol)
  (:export #:woo-backend
           #:make-woo-backend
           #:use-woo-backend))

(in-package #:http-server-backend-woo)
