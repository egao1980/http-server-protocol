(in-package #:http-server-protocol/tests)

;;; Request media type check (#64): REQUEST-MEDIA-TYPE-P and :REQUIRE-TYPE
;;; on REQUEST-BODY-OCTETS / REQUEST-BODY-TEXT.  README "Media type check".

(defun %typed-env (content-type &optional (body "{}"))
  (list :request-method :post
        :raw-body (%body-in (%body-octets body))
        :content-length (length (%body-octets body))
        :content-type content-type))

(deftest-parametrize media-type-p-cases
    ((content-type pattern expected)
     ("application/json" "application/json" t)
     ("application/json; charset=utf-8" "application/json" t)
     ("Application/JSON" "application/json" t)
     ("application/json" "APPLICATION/Json" t)
     ("application/json" "application/*" t)
     ("text/plain" "*/*" t)
     ("text/plain; charset=utf-8" "text/plain; charset=utf-8" t)
     ("text/plain" "text/plain; charset=utf-8" nil)
     ("application/problem+json" "application/json" nil)
     ("text/json" "application/json" nil)
     ("application/jsonx" "application/json" nil)
     (nil "application/json" nil)
     ("" "application/json" nil)
     ("not a media type" "application/json" nil))
  (ok (eq expected (and (srv:request-media-type-p (%typed-env content-type) pattern) t))
      (format nil "~S against ~S" content-type pattern)))

(deftest media-type-p-does-not-read-the-body
  (let* ((env (%typed-env "application/json" "[1]"))
         (in (getf env :raw-body)))
    (srv:request-media-type-p env "application/json")
    (ok (eql (read-byte in) (char-code #\[)) "stream untouched")))

(deftest require-type-match-reads-the-body
  (testing "text"
    (ok (equal (srv:request-body-text (%typed-env "application/json; charset=utf-8" "[1]")
                                      :require-type "application/json")
               "[1]")))
  (testing "octets"
    (ok (equalp (srv:request-body-octets (%typed-env "application/json" "[1]")
                                         :require-type "application/json")
                (%body-octets "[1]"))))
  (testing "NIL :require-type checks nothing"
    (ok (equal (srv:request-body-text (%typed-env "text/plain" "x") :require-type nil) "x"))))

(deftest require-type-mismatch-is-415
  (dolist (reader '(srv:request-body-text srv:request-body-octets))
    (testing (string-downcase reader)
      (let* ((env (%typed-env "text/plain; charset=utf-8" "[1]"))
             (c (handler-case (funcall reader env :require-type "application/json")
                  (srv:request-body-unsupported-media-type (c) c))))
        (ok (typep c 'srv:request-body-unsupported-media-type))
        (ok (typep c 'srv:request-body-error))
        (ok (eql (srv:request-body-error-status c) 415))
        (ok (equal (srv:request-body-expected-media-type c) "application/json"))
        (ok (equal (srv:request-body-content-type c) "text/plain; charset=utf-8"))
        (ok (eql (read-byte (getf env :raw-body)) (char-code #\[))
            "signalled before reading")))))

(deftest require-type-missing-content-type-is-415
  (let ((c (handler-case (srv:request-body-text (%typed-env nil) :require-type "application/json")
             (srv:request-body-unsupported-media-type (c) c))))
    (ok (typep c 'srv:request-body-unsupported-media-type))
    (ok (null (srv:request-body-content-type c)))))

(deftest require-type-continue-reads-anyway
  (ok (equal (handler-bind ((srv:request-body-unsupported-media-type #'continue))
               (srv:request-body-text (%typed-env "text/plain" "[1]")
                                      :require-type "application/json"))
             "[1]")))

(deftest unsupported-media-type-report-and-response
  (let* ((c (make-condition 'srv:request-body-unsupported-media-type
                            :expected "application/json" :content-type "text/plain"))
         (text (princ-to-string c))
         (response (srv:request-body-error-response c)))
    (ok (search "application/json" text) "report names the expected type")
    (ok (search "text/plain" text) "report names the request's type")
    (ok (eql (first response) 415)))
  (let ((text (princ-to-string (make-condition 'srv:request-body-unsupported-media-type
                                               :expected "application/json"))))
    (ok (search "application/json" text) "no content type: still reports")))
