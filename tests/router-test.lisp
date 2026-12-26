(in-package #:http-server-protocol/tests)

;;;; Router (#15): templates, match order, trailing slashes, percent-encoded
;;;; segments, url-for round trip, mounts, the Clack app, errors + restarts.
;;;; Werkzeug parity: werkzeug-parity-test.lisp.

(defun %named (name)
  "Clack app answering NAME and the route params."
  (lambda (env)
    (list 200 '(:content-type "text/plain")
          (list (format nil "~A ~S" name (srv:route-params env))))))

(defun %sample-router ()
  (let ((r (srv:make-router)))
    (srv:add-route r "/" (%named "index") :name "index")
    (srv:add-route r "/users/" (%named "users") :name "users" :method '(:get :post))
    (srv:add-route r "/users/new" (%named "user-new") :name "user-new")
    (srv:add-route r "/users/{id:int}" (%named "user") :name "user")
    (srv:add-route r "/users/{id:int}" (%named "user-put") :name "user-put" :method :put)
    (srv:add-route r "/users/{name}" (%named "user-by-name") :name "user-by-name")
    (srv:add-route r "/files/{p:path}" (%named "file") :name "file")
    (srv:add-route r "/any" (%named "any") :name "any" :method t)
    (srv:add-route r "/café" (%named "cafe") :name "cafe")
    r))

(defun %match-name (router method path)
  (let ((m (srv:match-route router method path)))
    (values (srv:route-name (srv:match-route-object m)) (srv:match-params m))))

(deftest router-path-of-the-request-uri
  ;; #86: the raw path of any target form; :PATH-INFO when there is none.
  (let ((router (srv:make-router)))
    (srv:add-route router "/a/{x}" (lambda (env)
                                     (list 200 '() (list (srv:route-param env :x)))))
    (loop for (uri body) in '(("/a/b%2Fc" "b/c")
                              ("/a/b?c?d" "b")
                              ("/a/b?" "b")
                              ("http://h.test:81/a/b%2Fc?q" "b/c")
                              ("*" "info")
                              ("not a target" "info"))
          do (ok (equal (list 200 '() (list body))
                        (funcall (srv:router-app router)
                                 (list :request-method :get :script-name ""
                                       :path-info "/a/info" :request-uri uri)))
                 uri))))

;;; Templates

(deftest-parametrize template-errors
    ((template)
     ("users")
     ("/users/{id")
     ("/files/{name}.json")
     ("/a/{x}/{x}")
     ("/a/{x:nope}")
     ("/a/{}"))
  (ok (signals (srv:parse-route-template template) 'srv:route-template-error)))

(deftest template-parameters
  (let ((r (srv:add-route (srv:make-router) "/orgs/{orgId}/repos/{n:int}"
                          (%named "x") :name "repo")))
    (ok (equal (mapcar #'srv:parameter-name (srv:route-parameters r)) '("orgId" "n")))
    (ok (equal (mapcar #'srv:parameter-key (srv:route-parameters r)) '(:orgid :n)))
    (ok (equal (mapcar (lambda (p) (srv:converter-name (srv:parameter-converter p)))
                       (srv:route-parameters r))
               '("string" "int")))))

;;; Match order

(deftest static-before-typed-before-string
  (let ((r (%sample-router)))
    (ok (equal (%match-name r :get "/users/new") "user-new"))
    (ok (equal (multiple-value-list (%match-name r :get "/users/42")) '("user" (:id 42))))
    (ok (equal (multiple-value-list (%match-name r :get "/users/bob"))
               '("user-by-name" (:name "bob"))))
    (ok (equal (%match-name r :put "/users/42") "user-put"))))

(deftest backtracks-past-a-dead-end
  (let ((r (srv:make-router)))
    (srv:add-route r "/u/{id:int}/x" (%named "int-x") :name "int-x")
    (srv:add-route r "/u/{name}/y" (%named "name-y") :name "name-y")
    (ok (equal (multiple-value-list (%match-name r :get "/u/42/y"))
               '("name-y" (:name "42"))))
    (ok (signals (srv:match-route r :get "/u/abc/x") 'srv:route-not-found))))

(deftest path-converter-prefers-a-static-suffix
  (let ((r (srv:make-router)))
    (srv:add-route r "/f/{p:path}" (%named "file") :name "file")
    (srv:add-route r "/f/{p:path}/meta" (%named "meta") :name "meta")
    (ok (equal (multiple-value-list (%match-name r :get "/f/a/b/meta"))
               '("meta" (:p "a/b"))))
    (ok (equal (multiple-value-list (%match-name r :get "/f/a/b"))
               '("file" (:p "a/b"))))))

(deftest method-dispatch
  (let ((r (%sample-router)))
    (ok (equal (%match-name r :head "/") "index") "GET answers HEAD")
    (ok (equal (%match-name r :patch "/any") "any") "method T takes any")
    (let ((c (handler-case (srv:match-route r :delete "/users/42")
               (srv:route-method-not-allowed (c) c))))
      (ok (typep c 'srv:route-method-not-allowed))
      (ok (equal (srv:route-allowed-methods c) '(:get :head :put))))))

;;; Trailing slashes

(deftest trailing-slashes
  (let ((r (%sample-router)))
    (ok (equal (%match-name r :get "/users/") "users"))
    (let ((c (handler-case (srv:match-route r :get "/users")
               (srv:route-redirect (c) c))))
      (ok (typep c 'srv:route-redirect))
      (ok (equal (srv:route-redirect-location c) "/users/")))
    (ok (signals (srv:match-route r :put "/users") 'srv:route-not-found)
        "no redirect when the slash route takes another method")
    (ok (signals (srv:match-route r :get "/users/42/") 'srv:route-not-found))
    (ok (signals (srv:match-route r :get "/files/") 'srv:route-not-found))))

;;; Percent-encoded segments

(deftest percent-encoded-segments
  (let ((r (%sample-router)))
    (ok (equal (multiple-value-list (%match-name r :get "/users/a%20b"))
               '("user-by-name" (:name "a b"))))
    (ok (equal (multiple-value-list (%match-name r :get "/users/a%2Fb"))
               '("user-by-name" (:name "a/b")))
        "%2F stays inside its segment")
    (ok (equal (%match-name r :get "/caf%C3%A9") "cafe"))
    (ok (equal (srv:route-name (srv:match-route-object
                                (srv:match-route r :get "/café" :decode nil)))
               "cafe")
        "already decoded with :decode nil")
    (ok (signals (srv:match-route r :get "/users/%zz") 'srv:route-bad-path))
    (ok (signals (srv:match-route r :get "/users/%C0%AF") 'srv:route-bad-path)
        "overlong UTF-8")))

;;; url-for

(deftest-parametrize url-for-round-trip
    ((name params path)
     ("index" '() "/")
     ("users" '() "/users/")
     ("user" '(:id 42) "/users/42")
     ("user-by-name" '(:name "a b") "/users/a%20b")
     ("user-by-name" '(:name "a/b") "/users/a%2Fb")
     ("user-by-name" '(:name "café") "/users/caf%C3%A9")
     ("user-by-name" '(:name "a:b@c") "/users/a:b@c")
     ("file" '(:p "a/b c") "/files/a/b%20c")
     ("cafe" '() "/caf%C3%A9"))
  (let ((r (%sample-router)))
    (ok (equal (apply #'srv:url-for r name params) path))
    (multiple-value-bind (got got-params) (%match-name r :get path)
      (ok (equal got name))
      (ok (equal got-params params)))))

(deftest url-for-query-string
  (let ((r (%sample-router)))
    (ok (equal (srv:url-for r "user" :id 7 :page 2 :q "x y") "/users/7?page=2&q=x+y"))))

(deftest url-for-errors
  (let ((r (%sample-router)))
    (ok (signals (srv:url-for r "nope") 'srv:route-not-defined))
    (ok (signals (srv:url-for r "user") 'srv:url-build-error) "missing parameter")
    (ok (signals (srv:url-for r "user" :id "x") 'srv:url-build-error) "not an int")
    (ok (signals (srv:url-for r "user" :id -1) 'srv:url-build-error) "negative int")
    (ok (signals (srv:url-for r "user-by-name" :name "") 'srv:url-build-error))
    (ok (equal (handler-bind ((srv:route-not-defined
                                (lambda (c) (use-value "/fallback" c))))
                 (srv:url-for r "nope"))
               "/fallback")
        "use-value restart")))

;;; Conflicts

(deftest route-conflicts
  (let ((r (%sample-router)))
    (ok (signals (srv:add-route r "/other" (%named "x") :name "user")
            'srv:route-conflict)
        "duplicate name")
    (ok (signals (srv:add-route r "/users/{n:int}" (%named "x")) 'srv:route-conflict)
        "same shape, overlapping method")
    (ok (srv:add-route r "/users/{n:int}" (%named "del") :method :delete)
        "same shape, other method")
    (handler-bind ((srv:route-conflict
                     (lambda (c) (invoke-restart (find-restart 'srv:replace-route c)))))
      (srv:add-route r "/people/{id:int}" (%named "user2") :name "user"))
    (ok (equal (srv:url-for r "user" :id 1) "/people/1") "replaced by name")
    (ok (equal (%match-name r :get "/users/1") "user-by-name")
        "old route gone from the trie")
    (ok (signals (srv:add-route r "/x" (%named "x") :name "a:b")
            'srv:route-template-error))))

;;; Mounts

(defun %mounted-router ()
  (let ((admin (srv:make-router))
        (api (srv:make-router))
        (top (%sample-router)))
    (srv:add-route admin "/" (%named "admin-home") :name "home")
    (srv:add-route admin "/users/{id:int}" (%named "admin-user") :name "user")
    (srv:add-route api "/repos/{n:int}" (%named "repo") :name "repo")
    (srv:mount admin "/orgs/{org}" api :namespace "api")
    (srv:mount top "/admin" admin :namespace "admin")
    (srv:mount top "/static" (lambda (env)
                               (list 200 '(:content-type "text/plain")
                                     (list (format nil "~A|~A" (getf env :script-name)
                                                   (getf env :path-info))))))
    top))

(deftest mount-sub-router
  (let ((r (%mounted-router)))
    (ok (equal (multiple-value-list (%match-name r :get "/admin/users/3"))
               '("user" (:id 3))))
    (ok (equal (srv:match-template (srv:match-route r :get "/admin/users/3"))
               "/admin/users/{id:int}"))
    (ok (equal (%match-name r :get "/admin/") "home"))
    (ok (equal (srv:route-redirect-location
                (handler-case (srv:match-route r :get "/admin")
                  (srv:route-redirect (c) c)))
               "/admin/"))
    (ok (equal (multiple-value-list (%match-name r :get "/admin/orgs/acme/repos/9"))
               '("repo" (:org "acme" :n 9))))
    (ok (equal (srv:url-for r "admin:user" :id 3) "/admin/users/3"))
    (ok (equal (srv:url-for r "admin:home") "/admin/"))
    (ok (equal (srv:url-for r "admin:api:repo" :org "acme" :n 9)
               "/admin/orgs/acme/repos/9"))
    (ok (signals (srv:url-for r "admin:nope") 'srv:route-not-defined))
    (ok (signals (srv:url-for r "zzz:user") 'srv:route-not-defined))))

(deftest url-for-distinguishes-keys-from-values
  (let ((r (%mounted-router)))
    (ok (equal (srv:url-for r "user" :id 42 :tab :id)
               (srv:url-for r "user" :tab :id :id 42)))
    (ok (equal (srv:url-for r "admin:api:repo" :org "acme" :n 9 :tab :org)
               (srv:url-for r "admin:api:repo" :tab :org :org "acme" :n 9)))
    (ok (signals (srv:url-for r "admin:api:repo" :tab :org :n 9)
                 'srv:url-build-error))))

(deftest map-routes-lists-full-templates
  (let ((seen '()))
    (srv:map-routes (lambda (route template name)
                      (declare (ignore route))
                      (push (cons name template) seen))
                    (%mounted-router))
    (ok (member '("admin:user" . "/admin/users/{id:int}") seen :test #'equal))
    (ok (member '("admin:home" . "/admin/") seen :test #'equal))
    (ok (member '("admin:api:repo" . "/admin/orgs/{org}/repos/{n:int}") seen :test #'equal))
    (ok (member '("index" . "/") seen :test #'equal))))

;;; Clack app (called directly with an env)

(defun %env (method uri &key (script-name ""))
  (let* ((q (position #\? uri)))
    (list :request-method method :script-name script-name
          :path-info "/ignored-when-request-uri-is-used"
          :query-string (and q (subseq uri (1+ q)))
          :request-uri uri :headers (make-hash-table :test 'equal))))

(deftest router-app-responses
  (let ((app (srv:router-app (%mounted-router))))
    (destructuring-bind (status headers body) (funcall app (%env :get "/users/42"))
      (declare (ignore headers))
      (ok (= status 200))
      (ok (equal (first body) "user (:ID 42)")))
    (ok (= 404 (first (funcall app (%env :get "/nope")))))
    (destructuring-bind (status headers body) (funcall app (%env :delete "/users/42"))
      (declare (ignore body))
      (ok (= status 405))
      (ok (equal (getf headers :allow) "GET, HEAD, PUT")))
    (destructuring-bind (status headers body) (funcall app (%env :get "/users?x=1"))
      (declare (ignore body))
      (ok (= status 308))
      (ok (equal (getf headers :location) "/users/?x=1")))
    (ok (= 400 (first (funcall app (%env :get "/users/%zz")))))
    (ok (equal (third (funcall app (%env :get "/static/css/a%20b.css")))
               '("/static|/css/a b.css"))
        "mounted app gets script-name and path-info")
    (ok (equal (third (funcall app (%env :get "/static")))
               '("/static|")))))

(deftest router-app-env-keys
  (let* ((r (srv:make-router))
         (seen nil)
         (app (srv:router-app r :on-match (lambda (env match)
                                            (declare (ignore env))
                                            (setf seen (srv:match-template match))))))
    (srv:add-route r "/u/{id:int}"
                   (lambda (env)
                     (list 200 '()
                           (list (srv:route-param env :id)
                                 (getf env :route.template)
                                 (srv:route-name (srv:env-route env))
                                 (srv:url-for (getf env :route.router) "u" :id 1))))
                   :name "u")
    (ok (equal (third (funcall app (%env :get "/u/5"))) '(5 "/u/{id:int}" "u" "/u/1")))
    (ok (equal seen "/u/{id:int}"))))

(deftest router-app-not-found-hook-and-path-info
  (let* ((r (srv:make-router))
         (app (srv:router-app r :not-found (lambda (env)
                                             (declare (ignore env))
                                             '(404 () ("custom"))))))
    (srv:add-route r "/a b" (%named "space") :name "space")
    (ok (equal (third (funcall app (%env :get "/zzz"))) '("custom")))
    ;; under a script-name: the raw rest of :request-uri
    (ok (= 200 (first (funcall app (list :request-method :get :script-name "/app"
                                         :path-info "/a b" :request-uri "/app/a%20b")))))))

(deftest match-route-use-value
  (ok (eq :fallback
          (handler-bind ((srv:route-not-found (lambda (c) (use-value :fallback c))))
            (srv:match-route (srv:make-router) :get "/x")))))

;;; Custom converter

(defclass %slug-converter (srv:segment-converter) ()
  (:default-initargs :name "slug" :priority 60))

(defmethod srv:parse-route-value ((c %slug-converter) string)
  (if (and (plusp (length string))
           (every (lambda (ch) (or (lower-case-p ch) (digit-char-p ch) (char= ch #\-))) string))
      (values string t)
      (values nil nil)))

(defmethod srv:format-route-value ((c %slug-converter) value)
  (and (stringp value) value))

(deftest custom-converter
  (srv:register-route-converter (make-instance '%slug-converter))
  (unwind-protect
       (let ((r (srv:make-router)))
         (srv:add-route r "/p/{s:slug}" (%named "slug") :name "slug")
         (srv:add-route r "/p/{s}" (%named "any") :name "any")
         (ok (equal (%match-name r :get "/p/my-post") "slug"))
         (ok (equal (%match-name r :get "/p/My%20Post") "any"))
         (ok (signals (srv:url-for r "slug" :s "Bad Slug") 'srv:url-build-error)))
    (remhash "slug" srv:*route-converters*)))

;;; Live server: the raw request-uri keeps %2F inside a segment

(deftest router-over-hunchentoot
  (let* ((r (%sample-router))
         (port (free-port))
         (server (srv:serve (srv:router-app r) :host "127.0.0.1" :port port)))
    (unwind-protect
         (progn
           (sleep 0.15)
           (let ((reply (%http-get "127.0.0.1" port "/users/a%2Fb")))
             (ok (search "200" reply))
             (ok (search "user-by-name (:NAME \"a/b\")" reply)))
           (let ((reply (%http-get "127.0.0.1" port "/users/42")))
             (ok (search "user (:ID 42)" reply)))
           (let ((reply (%http-get "127.0.0.1" port "/users")))
             (ok (search "308" reply))
             (ok (search "/users/" reply))))
      (srv:stop server))))

;;; #30: a router app mounted as a plain app keeps the %2F rule

(deftest router-app-under-prefix-keeps-raw-segments
  (let* ((legacy (srv:make-router))
         (top (srv:make-router))
         (app (srv:router-app top)))
    (srv:add-route legacy "/n/{name}" (%named "n") :name "n")
    (srv:mount top "/legacy" (srv:router-app legacy))
    (srv:mount top "/p/{x}" (srv:router-app legacy))
    (ok (equal (third (funcall app (%env :get "/legacy/n/a%2Fb")))
               '("n (:NAME \"a/b\")"))
        "%2F stays in its segment under a prefix")
    (ok (equal (third (funcall app (%env :get "/p/x%2Fy/n/a%2Fb")))
               '("n (:NAME \"a/b\")"))
        "a prefix holding %2F too")
    (ok (= 400 (first (funcall (srv:router-app legacy)
                               (list :request-method :get :script-name "/legacy"
                                     :path-info "/n/%ZZ"
                                     :request-uri "/legacy/n/%ZZ"))))
        "bad escape under a prefix → 400")
    (ok (= 200 (first (funcall (srv:router-app legacy)
                               (list :request-method :get :script-name "/other"
                                     :path-info "/n/a"
                                     :request-uri "/legacy/n/x%2Fy"))))
        "request-uri not under script-name: decoded path-info")))

;;; #31: condition reports

(defun %report (thunk)
  (handler-case (progn (funcall thunk) nil)
    (error (c) (princ-to-string c))))

(deftest condition-reports
  (let ((r (%sample-router)))
    (ok (search "\"/a/{x:nope}\""
                (%report (lambda () (srv:parse-route-template "/a/{x:nope}"))))
        "unknown converter names the template")
    (ok (search "GET /users/%ZZ"
                (%report (lambda () (srv:match-route r :get "/users/%ZZ"))))
        "bad path names the method")
    (ok (search "\"abc\" is not a valid value for :ID (converter int)"
                (%report (lambda () (srv:url-for r "user" :id "abc"))))
        "wording")
    (ok (search "not a valid value for :U (converter uuid)"
                (%report (lambda ()
                           (let ((r2 (srv:make-router)))
                             (srv:add-route r2 "/i/{u:uuid}" (%named "i") :name "i")
                             (srv:url-for r2 "i" :u "xyz")))))
        "no article to get wrong")
    (let ((a (srv:make-router)) (b (srv:make-router)))
      (srv:mount r "/one" a :namespace "ns")
      (let ((text (%report (lambda () (srv:mount r "/two" b :namespace "ns")))))
        (ok (and (search "ns" text) (search "/one" text) (search "/two" text))
            "route-mount prints namespace and prefix")))))

;;; Query string (#34)

(deftest query-params-wire-order
  (ok (equal '(("a" . "1") ("b" . "x y") ("a" . "2") ("c" . "") ("d" . "é&="))
             (srv:query-params '(:query-string "a=1&b=x+y&a=2&c&d=%C3%A9%26%3D")))
      "repeated keys kept, + is a space, UTF-8, key without =")
  (ok (equal '(("a" . "1;b=2")) (srv:query-params '(:query-string "a=1;b=2")))
      "; is not a separator")
  (ok (equal '(("a" . "") ("" . "1")) (srv:query-params '(:query-string "&a=&&=1&")))
      "empty pieces dropped")
  (ok (null (srv:query-params '(:query-string ""))))
  (ok (null (srv:query-params '())) "no query string")
  (ok (equal '(("q" . "a=b")) (srv:query-params "q=a=b")) "a string works too"))

(deftest query-params-malformed
  (dolist (qs '("a=%ZZ" "a=%2" "%C3=1" "a=%FF"))
    (testing qs
      (ok (signals (srv:query-params (list :query-string qs)) 'srv:bad-query-string))
      (ok (typep (handler-case (srv:query-params (list :query-string qs))
                   (error (c) c))
                 'srv:routing-error)
          "a routing-error"))
    (ok (equal '(("x" . "y"))
               (handler-bind ((srv:bad-query-string
                                (lambda (c) (declare (ignore c))
                                  (invoke-restart 'use-value '(("x" . "y"))))))
                 (srv:query-params '(:query-string "a=%ZZ"))))
        "use-value restart")
    (ok (search "%ZZ" (princ-to-string
                       (handler-case (srv:query-params '(:query-string "a=%ZZ"))
                         (error (c) c))))
        "report names the query")))

(deftest router-app-bad-query-is-400
  (let ((r (srv:make-router)))
    (srv:add-route r "/q" (lambda (env)
                            (list 200 '(:content-type "text/plain")
                                  (list (format nil "~S" (srv:query-params env)))))
                   :name "q")
    (let ((app (srv:router-app r)))
      (ok (equal "((\"a\" . \"1\"))"
                 (first (third (funcall app '(:request-method :get :path-info "/q"
                                              :request-uri "/q?a=1" :query-string "a=1"))))))
      (ok (eql 400 (first (funcall app '(:request-method :get :path-info "/q"
                                         :request-uri "/q?a=%ZZ" :query-string "a=%ZZ"))))))))

;;; #84: ROUTING-ERROR-RESPONSE is the extension point for router-app answers.

(define-condition %teapot (srv:routing-error) ())

(defmethod srv:routing-error-response ((c %teapot) env)
  (list 418 '(:content-type "text/plain")
        (list (format nil "teapot ~A" (getf env :path-info)))))

(deftest routing-error-response-is-specialisable
  (let ((r (srv:make-router)))
    (srv:add-route r "/tea" (lambda (env) (declare (ignore env)) (error '%teapot)))
    (srv:add-route r "/plain" (lambda (env) (declare (ignore env))
                                (error 'srv:routing-error :path "/plain")))
    (let ((app (srv:router-app r)))
      (ok (equal '(418 (:content-type "text/plain") ("teapot /tea"))
                 (funcall app '(:request-method :get :path-info "/tea"))))
      (ok (eql 404 (first (funcall app '(:request-method :get :path-info "/nope")))))
      (ok (signals (funcall app '(:request-method :get :path-info "/plain"))
                   'srv:routing-error)))))

;;; Per-route client certificates (#42).  Backends put :SSL-CLIENT-CERT (DER)
;;; and :SSL-CLIENT-VERIFIED in the env; the router answers 403 when a route
;;; needs a verified client certificate and the request has none.

(deftest router-client-cert-per-route
  (let* ((r (srv:make-router))
         (app (srv:router-app r))
         (der (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(48 1 2))))
    (srv:add-route r "/open" (%named "open"))
    (srv:add-route r "/mtls" (%named "mtls") :client-cert :required)
    (srv:mount r "/mtls-app" (%named "mtls-app") :client-cert :required)
    (flet ((call (path &rest keys)
             (funcall app (list* :request-method :get :path-info path keys))))
      (ok (= 200 (first (call "/open"))) "open route: no certificate needed")
      (destructuring-bind (status headers body) (call "/mtls")
        (ok (= 403 status) "no certificate: 403")
        (ok (equal "application/problem+json" (getf headers :content-type)))
        (ok (search "\"status\":403" (first body)) "problem details")
        (ok (search "needs a client certificate" (first body))))
      (destructuring-bind (status headers body)
          (call "/mtls" :ssl-client-cert der :ssl-client-verified nil)
        (declare (ignore headers))
        (ok (= 403 status) "unverified certificate: 403")
        (ok (search "not verified" (first body))))
      (ok (= 200 (first (call "/mtls" :ssl-client-cert der :ssl-client-verified t)))
          "verified certificate: the handler runs")
      (ok (= 403 (first (call "/mtls-app/x"))) "mount: 403 without one")
      (ok (= 200 (first (call "/mtls-app/x" :ssl-client-cert der :ssl-client-verified t)))
          "mount: verified")
      (ok (eq :required (srv:route-client-cert (srv:match-route-object
                                                 (srv:match-route r :get "/mtls")))))
      (ok (srv:client-cert-verified-p (list :ssl-client-cert der :ssl-client-verified t)))
      (ng (srv:client-cert-verified-p (list :ssl-client-verified t)) "no DER: not verified")
      (ok (equalp der (srv:env-client-cert (list :ssl-client-cert der)))))
    (ok (signals (srv:add-route r "/bad" (%named "bad") :client-cert :maybe)
                 'type-error))))

(deftest router-client-cert-on-router-mount
  ;; #56: :client-cert :required on a mount of a ROUTER covers every route
  ;; under it, nested mounts included.
  (let* ((outer (srv:make-router))
         (inner (srv:make-router))
         (deep (srv:make-router))
         (app (srv:router-app outer))
         (der (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(48 1 2))))
    (srv:add-route inner "/secret" (%named "secret"))
    (srv:add-route deep "/x" (%named "x"))
    (srv:mount inner "/deep" deep)
    (srv:mount outer "/admin" inner :client-cert :required)
    (srv:add-route outer "/open" (%named "open"))
    (flet ((call (path &rest keys)
             (funcall app (list* :request-method :get :request-uri path
                                 :path-info path keys))))
      (ok (= 403 (first (call "/admin/secret"))) "router mount: 403 without one")
      (ok (= 403 (first (call "/admin/secret" :ssl-client-cert der
                                              :ssl-client-verified nil)))
          "router mount: 403 unverified")
      (ok (= 200 (first (call "/admin/secret" :ssl-client-cert der
                                              :ssl-client-verified t)))
          "router mount: verified")
      (ok (= 403 (first (call "/admin/deep/x"))) "nested mount: 403")
      (ok (= 200 (first (call "/admin/deep/x" :ssl-client-cert der
                                              :ssl-client-verified t))))
      (ok (= 200 (first (call "/open"))) "outside the mount: open")
      (ok (eq :required (srv:match-client-cert (srv:match-route outer :get "/admin/secret"))))
      (ng (srv:match-client-cert (srv:match-route outer :get "/open"))))))
