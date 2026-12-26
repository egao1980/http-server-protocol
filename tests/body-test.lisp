(in-package #:http-server-protocol/tests)

;;; Request body reader (#12): REQUEST-BODY-OCTETS / REQUEST-BODY-TEXT.

(defun %body-octets (&rest items)
  "Octets from strings (UTF-8) and integers."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (dolist (item items (coerce out '(simple-array (unsigned-byte 8) (*))))
      (etypecase item
        (string (loop for b across (encoding-protocol:encode-to-octets item :encoding :utf-8)
                      do (vector-push-extend b out)))
        (integer (vector-push-extend item out))))))

(defun %body-in (octets)
  (flexi-streams:make-in-memory-input-stream octets))

(defun %body-env (raw &key content-length content-type)
  (list :request-method :post :raw-body raw
        :content-length content-length :content-type content-type))

(deftest body-content-length
  (testing "reads :content-length octets, leaves the rest"
    (let* ((in (%body-in (%body-octets "hello" "world")))
           (body (srv:request-body-octets (%body-env in :content-length 5))))
      (ok (equalp body (%body-octets "hello")))
      (ok (typep body '(simple-array (unsigned-byte 8) (*))) "simple octet vector")
      (ok (eql (read-byte in) (char-code #\w)) "stream left after the body")))
  (testing "no :content-length (chunked): up to end of file"
    (ok (equalp (srv:request-body-octets (%body-env (%body-in (%body-octets "abc"))))
                (%body-octets "abc"))))
  (testing "a large body arrives whole"
    (let ((big (make-array 300000 :element-type '(unsigned-byte 8) :initial-element 7)))
      (ok (equalp (srv:request-body-octets (%body-env (%body-in big) :content-length 300000)) big))
      (ok (equalp (srv:request-body-octets (%body-env (%body-in big))) big))))
  (testing "no body"
    (ok (equalp (srv:request-body-octets (%body-env nil)) (%body-octets)))
    (ok (equal (srv:request-body-text (%body-env nil)) ""))
    (ok (equalp (srv:request-body-octets (%body-env (%body-in (%body-octets)) :content-length 0))
                (%body-octets)))))

(deftest body-limit
  (testing "Content-Length past the limit: 413 before reading"
    (let* ((in (%body-in (%body-octets "0123456789")))
           (c (handler-case (srv:request-body-octets (%body-env in :content-length 10)
                                                     :max-bytes 4)
                (srv:request-body-too-large (c) c))))
      (ok (typep c 'srv:request-body-too-large))
      (ok (typep c 'srv:request-body-error))
      (ok (typep c 'srv:http-server-error))
      (ok (eql (srv:request-body-error-status c) 413))
      (ok (eql (srv:request-body-limit c) 4))
      (ok (eql (srv:request-body-length c) 10))
      (ok (eql (read-byte in) (char-code #\0)) "nothing read")))
  (testing "chunked past the limit: 413 after limit+1 octets"
    (let ((c (handler-case (srv:request-body-octets (%body-env (%body-in (%body-octets "0123456789")))
                                                    :max-bytes 4)
               (srv:request-body-too-large (c) c))))
      (ok (typep c 'srv:request-body-too-large))
      (ok (null (srv:request-body-length c)) "length unknown")))
  (testing "at the limit is fine"
    (ok (equalp (srv:request-body-octets (%body-env (%body-in (%body-octets "0123")) :content-length 4)
                                         :max-bytes 4)
                (%body-octets "0123")))
    (ok (equalp (srv:request-body-octets (%body-env (%body-in (%body-octets "0123"))) :max-bytes 4)
                (%body-octets "0123"))))
  (testing "default limit is *max-request-body-bytes*; NIL is no limit"
    (let ((srv:*max-request-body-bytes* 3))
      (ok (signals (srv:request-body-octets (%body-env (%body-in (%body-octets "0123"))))
                   'srv:request-body-too-large))
      (ok (equalp (srv:request-body-octets (%body-env (%body-in (%body-octets "0123"))) :max-bytes nil)
                  (%body-octets "0123")))))
  (testing "text: the limit counts octets"
    (ok (signals (srv:request-body-text (%body-env (%body-in (%body-octets "ééé"))) :max-bytes 4)
                 'srv:request-body-too-large))))

(deftest body-incomplete
  (let ((c (handler-case (srv:request-body-octets
                          (%body-env (%body-in (%body-octets "abcd")) :content-length 10))
             (srv:request-body-incomplete (c) c))))
    (ok (typep c 'srv:request-body-incomplete))
    (ok (eql (srv:request-body-error-status c) 400))
    (ok (eql (srv:request-body-length c) 10))
    (ok (eql (srv:request-body-received c) 4))))

(deftest body-text-charset
  (testing "UTF-8 by default"
    (ok (equal (srv:request-body-text (%body-env (%body-in (%body-octets "héllo ✓"))
                                            :content-type "application/json"))
               "héllo ✓")))
  (testing "charset from :content-type"
    (ok (eq (srv:request-charset (%body-env nil :content-type "text/plain; Charset=\"ISO-8859-1\""))
            :iso-8859-1))
    (ok (null (srv:request-charset (%body-env nil :content-type "text/plain"))))
    (ok (null (srv:request-charset (%body-env nil))))
    (ok (null (srv:request-charset (%body-env nil :content-type "not a media type"))))
    (ok (equal (srv:request-body-text (%body-env (%body-in (%body-octets "caf" #xE9))
                                            :content-type "text/plain; charset=iso-8859-1"))
               "café")))
  (testing ":encoding wins over the header; :default-encoding when none"
    (ok (equal (srv:request-body-text (%body-env (%body-in (%body-octets "caf" #xE9))
                                            :content-type "text/plain; charset=utf-8")
                                      :encoding :latin-1)
               "café"))
    (ok (equal (srv:request-body-text (%body-env (%body-in (%body-octets "caf" #xE9)))
                                      :default-encoding :latin-1)
               "café")))
  (testing "bad UTF-8: 400, use-value"
    (let ((c (handler-case (srv:request-body-text (%body-env (%body-in (%body-octets "a" #xFF "b"))))
               (srv:request-body-decode-error (c) c))))
      (ok (typep c 'srv:request-body-decode-error))
      (ok (eql (srv:request-body-error-status c) 400))
      (ok (eq (srv:request-body-charset c) :utf-8))
      (ok (typep (srv:http-server-error-cause c) 'encoding-protocol:encoding-error)))
    (ok (equal (handler-bind ((srv:request-body-decode-error
                                (lambda (c) (use-value "fallback" c))))
                 (srv:request-body-text (%body-env (%body-in (%body-octets #xFF)))))
               "fallback")))
  (testing "unknown charset: 415"
    (let ((c (handler-case (srv:request-body-text
                            (%body-env (%body-in (%body-octets "x"))
                                  :content-type "text/plain; charset=no-such-charset-x"))
               (srv:request-body-unknown-charset (c) c))))
      (ok (typep c 'srv:request-body-unknown-charset))
      (ok (eql (srv:request-body-error-status c) 415)))))

(deftest body-raw-shapes
  (testing "a string :raw-body (test envs) is the text"
    (ok (equal (srv:request-body-text (%body-env "{\"a\":1}")) "{\"a\":1}"))
    (ok (equalp (srv:request-body-octets (%body-env "é")) (%body-octets "é"))))
  (testing "an octet vector :raw-body"
    (ok (equal (srv:request-body-text (%body-env (%body-octets "ok ✓"))) "ok ✓"))
    (ok (signals (srv:request-body-octets (%body-env (%body-octets "12345")) :max-bytes 2)
                 'srv:request-body-too-large)))
  (testing "a character stream :raw-body"
    (ok (equal (srv:request-body-text (%body-env (make-string-input-stream "plain")))
               "plain"))
    (ok (signals (srv:request-body-text (%body-env (make-string-input-stream "plain"))
                                        :max-bytes 2)
                 'srv:request-body-too-large))))

(deftest body-error-response
  (let* ((c (make-condition 'srv:request-body-too-large :limit 4 :length 10))
         (response (srv:request-body-error-response c)))
    (ok (eql (first response) 413))
    (ok (equal (getf (second response) :content-type) "text/plain; charset=utf-8"))
    (ok (stringp (first (third response))))
    (ok (search "4" (first (third response))) "says the limit")))

(deftest request-header-takes-any-case
  (let ((table (make-hash-table :test 'equal)))
    (setf (gethash "x-tag" table) "a")
    (dolist (headers (list table '(("X-Tag" . "a") ("x-tag" . "b"))))
      (let ((env (list :headers headers)))
        (dolist (name '("x-tag" "X-Tag" :x-tag))
          (ok (equal "a" (http-server-protocol:request-header env name))))
        (ok (null (http-server-protocol:request-header env "x-other"))))))
  (ok (null (http-server-protocol:request-header '(:request-method :get) "x-tag"))
      "an env without headers"))

;;; #90: reports come from the slots; the message slot stays empty.

(deftest body-condition-reports
  (flet ((report (condition) (princ-to-string condition))
         (caught (thunk)
           (handler-case (funcall thunk) (srv:request-body-error (c) c))))
    (let ((c (caught (lambda ()
                       (srv:request-body-octets (%body-env (%body-octets "12345"))
                                                :max-bytes 2)))))
      (ok (equal "Request body over 2 octets (5 declared)" (report c)))
      (ng (srv:http-server-error-message c)))
    (let ((c (caught (lambda ()
                       (srv:request-body-octets
                        (%body-env (%body-in (%body-octets "ab")) :content-length 5))))))
      (ok (equal "Request body ended after 2 of 5 octets" (report c)))
      (ng (srv:http-server-error-message c)))
    (let ((c (caught (lambda ()
                       (srv:request-body-text (%body-env (%body-in (%body-octets #xFF))))))))
      (ok (eql 0 (search "Request body is not valid UTF-8: " (report c))) (report c))
      (ng (srv:http-server-error-message c)))
    (let ((c (caught (lambda ()
                       (srv:request-body-text
                        (%body-env (%body-in (%body-octets "x"))
                                   :content-type "text/plain; charset=no-such-charset-x"))))))
      (ok (equal "Unknown request charset NO-SUCH-CHARSET-X" (report c)))
      (ok (srv:http-server-error-cause c))
      (ng (srv:http-server-error-message c)))))
