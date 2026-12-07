(in-package #:http-server-protocol)

(define-condition http-server-error (error)
  ((message :initarg :message :reader http-server-error-message :initform nil))
  (:report (lambda (c s)
             (format s "http-server error: ~a"
                     (or (http-server-error-message c) c)))))

(define-condition http-server-bind-error (http-server-error) ())
(define-condition http-server-start-error (http-server-error) ())
(define-condition http-server-not-running (http-server-error) ())

;;; Routing (router.lisp)

(define-condition routing-error (http-server-error)
  ((path :initarg :path :initform nil :reader route-error-path)
   (method :initarg :method :initform nil :reader route-error-method))
  (:report (lambda (c s)
             (format s "routing: ~A ~A~@[: ~A~]" (route-error-method c)
                     (route-error-path c) (http-server-error-message c))))
  (:documentation "Root of the router's conditions."))

(define-condition route-not-found (routing-error) ()
  (:report (lambda (c s)
             (format s "No route for ~A ~A" (route-error-method c) (route-error-path c)))))

(define-condition route-method-not-allowed (routing-error)
  ((allowed :initarg :allowed :reader route-allowed-methods
            :documentation "Sorted method keywords (GET adds HEAD), or T."))
  (:report (lambda (c s)
             (format s "~A not allowed for ~A; allowed: ~A" (route-error-method c)
                     (route-error-path c) (route-allowed-methods c)))))

(define-condition route-redirect (routing-error)
  ((location :initarg :location :reader route-redirect-location))
  (:report (lambda (c s)
             (format s "~A matches with a trailing slash: ~A" (route-error-path c)
                     (route-redirect-location c)))))

(define-condition route-bad-path (routing-error)
  ((cause :initarg :cause :initform nil :reader route-error-cause)))

(define-condition route-conflict (http-server-error)
  ((router :initarg :router :reader route-conflict-router)
   (route :initarg :route :reader route-conflict-route)
   (existing :initarg :existing :reader route-conflict-existing))
  (:report (lambda (c s)
             (format s "~A conflicts with ~{~A~^, ~}" (route-conflict-route c)
                     (route-conflict-existing c)))))

(define-condition route-template-error (http-server-error)
  ((template :initarg :template :initform nil :reader route-template-error-template))
  (:report (lambda (c s)
             (format s "route template ~S: ~A" (route-template-error-template c)
                     (http-server-error-message c)))))

(define-condition url-build-error (http-server-error)
  ((name :initarg :name :reader url-build-error-name))
  (:report (lambda (c s)
             (format s "url-for ~S: ~A" (url-build-error-name c)
                     (http-server-error-message c)))))

(define-condition route-not-defined (url-build-error) ()
  (:report (lambda (c s)
             (format s "No route named ~S" (url-build-error-name c)))))

(define-condition bad-query-string (routing-error)
  ((query :initarg :query :initform nil :reader bad-query-string-query)
   (cause :initarg :cause :initform nil :reader route-error-cause))
  (:report (lambda (c s)
             (format s "Bad query string ~S~@[: ~A~]" (bad-query-string-query c)
                     (route-error-cause c))))
  (:documentation "QUERY-PARAMS: a bad percent escape or bad UTF-8.
The router app answers 400."))
