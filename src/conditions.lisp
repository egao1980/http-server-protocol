(in-package #:http-server-protocol)

(define-condition http-server-error (error)
  ((message :initarg :message :reader http-server-error-message :initform nil)
   (cause :initarg :cause :reader http-server-error-cause :initform nil
          :documentation "The condition this one was signalled for, or NIL."))
  ;; From slots only: ~A of the condition itself would run this report again
  ;; (#82).
  (:report (lambda (c s)
             (let ((message (http-server-error-message c)))
               (if message
                   (format s "http-server error: ~A" message)
                   (format s "http-server error (~(~A~))" (type-of c)))))))

(define-condition http-server-bind-error (http-server-error) ())
(define-condition http-server-start-error (http-server-error) ())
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
  ((allowed :initarg :allowed :initform nil :reader route-allowed-methods
            :documentation "Sorted method keywords (GET adds HEAD), or T."))
  (:report (lambda (c s)
             (format s "~A not allowed for ~A; allowed: ~A" (route-error-method c)
                     (route-error-path c) (route-allowed-methods c)))))

(define-condition route-redirect (routing-error)
  ((location :initarg :location :initform nil :reader route-redirect-location))
  (:report (lambda (c s)
             (format s "~A matches with a trailing slash: ~A" (route-error-path c)
                     (route-redirect-location c)))))

(define-condition route-bad-path (routing-error) ()
  (:report (lambda (c s)
             (format s "Bad request path ~@[~A ~]~A: ~:[it does not start with /~;~:*~A~]"
                     (route-error-method c) (route-error-path c)
                     (http-server-error-cause c)))))

(define-condition route-conflict (http-server-error)
  ((router :initarg :router :initform nil :reader route-conflict-router)
   (route :initarg :route :initform nil :reader route-conflict-route)
   (existing :initarg :existing :initform nil :reader route-conflict-existing))
  (:report (lambda (c s)
             (format s "~A conflicts with ~{~A~^, ~}" (route-conflict-route c)
                     (route-conflict-existing c)))))

(define-condition route-template-error (http-server-error)
  ((template :initarg :template :initform nil :reader route-template-error-template))
  (:report (lambda (c s)
             (format s "route template ~S: ~A" (route-template-error-template c)
                     (http-server-error-message c)))))

(define-condition url-build-error (http-server-error)
  ((name :initarg :name :initform nil :reader url-build-error-name))
  (:report (lambda (c s)
             (format s "url-for ~S: ~A" (url-build-error-name c)
                     (http-server-error-message c)))))

(define-condition route-not-defined (url-build-error) ()
  (:report (lambda (c s)
             (format s "No route named ~S" (url-build-error-name c)))))

(define-condition bad-query-string (routing-error)
  ((query :initarg :query :initform nil :reader bad-query-string-query))
  (:report (lambda (c s)
             (format s "Bad query string ~S~@[: ~A~]" (bad-query-string-query c)
                     (http-server-error-cause c))))
  (:documentation "QUERY-PARAMS: a bad percent escape or bad UTF-8.
The router app answers 400."))

;;; Request body (body.lisp, #12)

(define-condition request-body-error (http-server-error)
  ((status :initarg :status :initform 400 :reader request-body-error-status
           :documentation "HTTP status to answer with."))
  (:documentation "Root of the request body reader's conditions.
REQUEST-BODY-ERROR-RESPONSE turns one into a Clack response."))

(define-condition request-body-too-large (request-body-error)
  ((limit :initarg :limit :initform nil :reader request-body-limit)
   (length :initarg :length :initform nil :reader request-body-length
           :documentation "The declared :CONTENT-LENGTH, or NIL when chunked."))
  (:default-initargs :status 413)
  (:report (lambda (c s)
             (format s "Request body over ~D octets~@[ (~D declared)~]"
                     (request-body-limit c) (request-body-length c)))))

(define-condition request-body-incomplete (request-body-error)
  ((length :initarg :length :initform nil :reader request-body-length)
   (received :initarg :received :initform nil :reader request-body-received))
  (:report (lambda (c s)
             (format s "Request body ended after ~D of ~D octets"
                     (request-body-received c) (request-body-length c)))))

(define-condition request-body-timeout (request-body-error)
  ()
  (:default-initargs :status 408)
  (:report "The client stopped sending its request body")
  (:documentation "A read of :RAW-BODY ran into the server's read timeout (#132).
The cause is the stream's own condition.  The connection closes after the reply;
an app that does not handle this gets 408 sent for it."))

(define-condition request-body-decode-error (request-body-error)
  ((charset :initarg :charset :initform nil :reader request-body-charset))
  (:report (lambda (c s)
             (format s "Request body is not valid ~A~@[: ~A~]"
                     (request-body-charset c) (http-server-error-cause c)))))

(define-condition request-body-unknown-charset (request-body-decode-error) ()
  (:default-initargs :status 415)
  (:report (lambda (c s)
             (format s "Unknown request charset ~A" (request-body-charset c)))))

(define-condition request-body-unsupported-media-type (request-body-error)
  ((expected :initarg :expected :initform nil
             :reader request-body-expected-media-type
             :documentation "The :REQUIRE-TYPE pattern.")
   (content-type :initarg :content-type :initform nil
                 :reader request-body-content-type
                 :documentation "The request's raw :CONTENT-TYPE, or NIL."))
  (:default-initargs :status 415)
  (:report (lambda (c s)
             (format s "Unsupported request media type~@[ ~A~] (expected ~A)"
                     (request-body-content-type c)
                     (request-body-expected-media-type c)))))
