(in-package #:http-server-protocol)

;;;; Named routes: path templates with typed parameters, URL building,
;;;; method dispatch, mounted sub-routers (#15).
;;;;
;;;; Template: "/users/{id:int}/posts", "/files/{p:path}", "/" .
;;;; A parameter is a whole segment: {name} (string) or {name:converter}.
;;;;
;;;; Matching walks a segment trie. At each node: the static child, then the
;;;; dynamic children by converter priority (int/float/uuid 50, string 100,
;;;; path 200), then mounts. A dead end backtracks. This is the Werkzeug
;;;; order; tests/werkzeug-gold.sexp pins it.
;;;;
;;;; Segments are split on the raw (percent-encoded) path, then each one is
;;;; percent-decoded, so %2F stays inside its segment.

;;; Converters

(defclass route-converter ()
  ((name :initarg :name :reader converter-name)
   (priority :initarg :priority :initform 100 :reader converter-priority))
  (:documentation "Parses one path parameter. Lower priority is tried first."))

(defclass segment-converter (route-converter) ()
  (:documentation "Matches exactly one non-empty segment."))

(defclass path-converter (route-converter) ()
  (:default-initargs :name "path" :priority 200)
  (:documentation "Matches one or more segments, joined with /."))

(defgeneric parse-route-value (converter string)
  (:documentation "→ VALUE, MATCHED-P for the decoded STRING."))

(defgeneric format-route-value (converter value)
  (:documentation "→ the decoded string for VALUE, or NIL when it cannot be one."))

(defclass string-converter (segment-converter) ()
  (:default-initargs :name "string" :priority 100))

(defclass int-converter (segment-converter) ()
  (:default-initargs :name "int" :priority 50))

(defclass float-converter (segment-converter) ()
  (:default-initargs :name "float" :priority 50))

(defclass uuid-converter (segment-converter) ()
  (:default-initargs :name "uuid" :priority 50))

(defun %digits-p (string &key (start 0) (end (length string)))
  (and (< start end)
       (loop for i from start below end always (digit-char-p (char string i)))))

(defmethod parse-route-value ((c string-converter) string)
  ;; A decoded segment may hold / (from %2F): it stays one value.
  (if (plusp (length string))
      (values string t)
      (values nil nil)))

(defmethod format-route-value ((c string-converter) value)
  (and (stringp value) (plusp (length value)) value))

(defmethod parse-route-value ((c int-converter) string)
  (if (%digits-p string)
      (values (parse-integer string) t)
      (values nil nil)))

(defmethod format-route-value ((c int-converter) value)
  (and (integerp value) (>= value 0) (format nil "~D" value)))

(defmethod parse-route-value ((c float-converter) string)
  (let ((dot (position #\. string)))
    (if (and dot (%digits-p string :end dot) (%digits-p string :start (1+ dot)))
        (let ((frac (subseq string (1+ dot))))
          (values (coerce (+ (parse-integer string :end dot)
                             (/ (parse-integer frac) (expt 10 (length frac))))
                          'double-float)
                  t))
        (values nil nil))))

(defmethod format-route-value ((c float-converter) value)
  (and (realp value) (>= value 0)
       (let ((*read-default-float-format* 'double-float))
         (format nil "~F" (coerce value 'double-float)))))

(defun %uuid-string-p (string)
  (and (= (length string) 36)
       (loop for i from 0 below 36
             for ch = (char string i)
             always (if (member i '(8 13 18 23))
                        (char= ch #\-)
                        (digit-char-p ch 16)))))

(defmethod parse-route-value ((c uuid-converter) string)
  (if (%uuid-string-p string)
      (values (string-downcase string) t)
      (values nil nil)))

(defmethod format-route-value ((c uuid-converter) value)
  (and (stringp value) (%uuid-string-p value) (string-downcase value)))

(defmethod parse-route-value ((c path-converter) string)
  ;; At least one segment; the first one non-empty (Werkzeug: [^/].*?).
  (if (and (plusp (length string)) (char/= (char string 0) #\/))
      (values string t)
      (values nil nil)))

(defmethod format-route-value ((c path-converter) value)
  (and (stringp value) (plusp (length value)) (char/= (char value 0) #\/) value))

(defvar *route-converters* (make-hash-table :test 'equal)
  "Converter name (string) → ROUTE-CONVERTER instance.")

(defun register-route-converter (converter)
  "Make CONVERTER usable as {name:<its name>} in templates. Returns it.
Register converters at load time: the registry has no lock, so registering
while other threads compile routes is not safe (#89)."
  (check-type converter route-converter)
  (setf (gethash (converter-name converter) *route-converters*) converter))

(defun find-route-converter (name &key (errorp t) template)
  "The converter registered as NAME.  None: ROUTE-TEMPLATE-ERROR (for
TEMPLATE, when given) if ERRORP, else NIL."
  (or (gethash name *route-converters*)
      (and errorp
           (error 'route-template-error
                  :template template
                  :message (format nil "unknown route converter ~S" name)))))

(dolist (class '(string-converter int-converter float-converter
                 uuid-converter path-converter))
  (register-route-converter (make-instance class)))

;;; Templates

(defclass route-parameter ()
  ((name :initarg :name :reader parameter-name
         :documentation "Name as written in the template (case kept).")
   (key :initarg :key :reader parameter-key
        :documentation "Keyword used in params plists and URL-FOR.")
   (converter :initarg :converter :reader parameter-converter))
  (:documentation "One {name:converter} segment of a route template."))

(defmethod print-object ((p route-parameter) stream)
  (print-unreadable-object (p stream :type t)
    (format stream "~A:~A" (parameter-name p)
            (converter-name (parameter-converter p)))))

(defun %split (string char)
  (loop with start = 0
        for pos = (position char string :start start)
        collect (subseq string start pos)
        while pos
        do (setf start (1+ pos))))

(defun parse-route-template (template)
  "TEMPLATE → list of segments: a string (static, decoded) or a ROUTE-PARAMETER."
  (unless (and (stringp template) (plusp (length template))
               (char= (char template 0) #\/))
    (error 'route-template-error :template template
                                 :message "a template starts with /"))
  (let ((seen '()))
    (mapcar
     (lambda (seg)
       (cond
         ((and (> (length seg) 1)
               (char= (char seg 0) #\{)
               (char= (char seg (1- (length seg))) #\}))
          (let* ((body (subseq seg 1 (1- (length seg))))
                 (colon (position #\: body))
                 (name (subseq body 0 colon))
                 (conv (if colon (subseq body (1+ colon)) "string")))
            (when (or (zerop (length name)) (find-if (lambda (c) (find c "{}/")) name))
              (error 'route-template-error :template template
                                           :message (format nil "bad parameter ~S" seg)))
            (when (member name seen :test #'string=)
              (error 'route-template-error :template template
                                           :message (format nil "parameter ~A used twice" name)))
            (push name seen)
            (make-instance 'route-parameter
                           :name name
                           :key (intern (string-upcase name) :keyword)
                           :converter
                           (find-route-converter conv :template template))))
         ((or (find #\{ seg) (find #\} seg))
          (error 'route-template-error
                 :template template
                 :message (format nil "a parameter must be a whole segment: ~S" seg)))
         (t seg)))
     (%split (subseq template 1) #\/))))

(defun %template-string (segments)
  (format nil "/~{~A~^/~}"
          (mapcar (lambda (s)
                    (if (stringp s)
                        s
                        (format nil "{~A~@[:~A~]}" (parameter-name s)
                                (let ((n (converter-name (parameter-converter s))))
                                  (unless (string= n "string") n)))))
                  segments)))

;;; Routes, mounts, routers

(defclass route ()
  ((name :initarg :name :initform nil :reader route-name)
   (template :initarg :template :reader route-template)
   (segments :initarg :segments :reader route-segments)
   (methods :initarg :methods :reader route-methods
            :documentation "List of method keywords, or T for any method.")
   (handler :initarg :handler :reader route-handler
            :documentation "Clack app called with the env of a matching request.")
   (properties :initarg :properties :initform nil :accessor route-properties
               :documentation "Free plist for layers above (OpenAPI schemas, tags…).")
   (client-cert :initarg :client-cert :initform nil :reader route-client-cert
                :documentation "NIL, or :REQUIRED: the request needs a verified TLS client
certificate (the router answers 403 otherwise)."))
  (:documentation "A named, typed path template bound to a Clack app."))

(defun route-parameters (route)
  "The ROUTE-PARAMETERs of ROUTE, in template order."
  (remove-if #'stringp (route-segments route)))

(defmethod print-object ((r route) stream)
  (print-unreadable-object (r stream :type t)
    (format stream "~@[~S ~]~A ~A" (route-name r)
            (if (eq (route-methods r) t) "*" (route-methods r))
            (route-template r))))

(defclass route-mount ()
  ((prefix :initarg :prefix :reader mount-prefix)
   (segments :initarg :segments :reader mount-segments)
   (namespace :initarg :namespace :initform nil :reader mount-namespace)
   (target :initarg :target :reader mount-target
           :documentation "A ROUTER, or a Clack app that gets the rest of the path.")
   (client-cert :initarg :client-cert :initform nil :reader route-client-cert
                :documentation "NIL, or :REQUIRED (see ROUTE).  Covers everything under the
prefix: a Clack app target, and every route of a ROUTER target (#56)."))
  (:documentation "A sub-router or app under a path prefix."))

(defmethod print-object ((m route-mount) stream)
  (print-unreadable-object (m stream :type t)
    (format stream "~@[~A: ~]~A" (mount-namespace m) (mount-prefix m))))

(defstruct (%node (:constructor %make-node))
  (static (make-hash-table :test 'equal))
  (dynamic '())                         ; ((converter . node) …) by priority
  (routes '())                          ; in definition order
  (mounts '()))

(defclass router ()
  ((name :initarg :name :initform nil :reader router-name)
   (root :initform (%make-node) :reader %router-root)
   (routes :initform '() :accessor %router-routes)
   (mounts :initform '() :accessor %router-mounts)
   (names :initform (make-hash-table :test 'equal) :reader %router-names)
   (namespaces :initform (make-hash-table :test 'equal) :reader %router-namespaces))
  (:documentation "Route table: method + template → Clack app, by name."))

(defun make-router (&key name)
  (make-instance 'router :name name))

(defun %node-for (router segments)
  "The trie node for SEGMENTS, created on the way."
  (let ((node (%router-root router)))
    (dolist (seg segments node)
      (setf node
            (if (stringp seg)
                (or (gethash seg (%node-static node))
                    (setf (gethash seg (%node-static node)) (%make-node)))
                (let* ((conv (parameter-converter seg))
                       (entry (assoc conv (%node-dynamic node))))
                  (if entry
                      (cdr entry)
                      (let ((new (%make-node)))
                        (setf (%node-dynamic node)
                              (stable-sort (append (%node-dynamic node)
                                                   (list (cons conv new)))
                                           #'< :key (lambda (e)
                                                      (converter-priority (car e)))))
                        new))))))))

(defun %normalize-methods (method)
  (cond ((eq method t) t)
        ((keywordp method) (list method))
        ((and (consp method) (every #'keywordp method)) (remove-duplicates method))
        (t (error 'type-error :datum method
                              :expected-type '(or (eql t) keyword list)))))

(defun %methods-overlap-p (a b)
  (or (eq a t) (eq b t) (intersection a b)))

(defun %remove-route (router route node)
  (setf (%node-routes node) (remove route (%node-routes node))
        (%router-routes router) (remove route (%router-routes router)))
  (when (route-name route)
    (remhash (route-name route) (%router-names router))))

(defun add-route (router template handler &key name (method :get) properties client-cert)
  "Add a route. METHOD: a keyword, a list of keywords, or T (any). A GET route
also answers HEAD. NAME (a string) makes it reachable from URL-FOR.
CLIENT-CERT :REQUIRED: only requests with a verified TLS client certificate
reach HANDLER; others get 403 (see CLIENT-CERT-VERIFIED-P).
A duplicate name, or the same path shape with an overlapping method, signals
ROUTE-CONFLICT with restart REPLACE-ROUTE (drop the old ones, add this)."
  (check-type client-cert (member nil :required))
  (check-type name (or null string))
  (when (and name (find #\: name))
    (error 'route-template-error :template template
                                 :message (format nil "route name ~S has a colon (namespace separator)" name)))
  (let* ((segments (parse-route-template template))
         (methods (%normalize-methods method))
         (node (%node-for router segments))
         (route (make-instance 'route :name name :template template
                                      :segments segments :methods methods
                                      :handler handler :properties properties
                                      :client-cert client-cert))
         (clashes (append
                   (let ((old (and name (gethash name (%router-names router)))))
                     (and old (list old)))
                   (remove-if-not (lambda (r) (%methods-overlap-p methods (route-methods r)))
                                  (%node-routes node)))))
    (when clashes
      (restart-case
          (error 'route-conflict :router router :route route
                                 :existing (remove-duplicates clashes))
        (replace-route ()
          :report "Remove the conflicting routes and add the new one."
          (dolist (old (remove-duplicates clashes))
            (%remove-route router old
                           (%node-for router (route-segments old)))))))
    (setf (%node-routes node) (append (%node-routes node) (list route))
          (%router-routes router) (append (%router-routes router) (list route)))
    (when name
      (setf (gethash name (%router-names router)) route))
    route))

(defun mount (router prefix target &key namespace client-cert)
  "Mount TARGET (a ROUTER or a Clack app) under PREFIX (a template, may hold
parameters). A sub-router's named routes are reachable as \"NAMESPACE:name\".
A Clack app gets :SCRIPT-NAME = the prefix and :PATH-INFO = the rest.
CLIENT-CERT :REQUIRED: everything under PREFIX needs a verified client
certificate (a Clack app TARGET, and every route of a ROUTER TARGET)."
  (check-type namespace (or null string))
  (check-type client-cert (member nil :required))
  (let* ((prefix (if (and (> (length prefix) 1)
                          (char= (char prefix (1- (length prefix))) #\/))
                     (subseq prefix 0 (1- (length prefix)))
                     prefix))
         (segments (if (string= prefix "/") '() (parse-route-template prefix)))
         (node (%node-for router segments))
         (m (make-instance 'route-mount :prefix prefix :segments segments
                                        :namespace namespace :target target
                                        :client-cert client-cert)))
    (when (and namespace (gethash namespace (%router-namespaces router)))
      (restart-case
          (error 'route-conflict :router router :route m
                                 :existing (list (gethash namespace (%router-namespaces router))))
        (replace-route ()
          :report "Remove the old mount and add the new one."
          (let ((old (gethash namespace (%router-namespaces router))))
            (setf (%router-mounts router) (remove old (%router-mounts router)))
            (let ((n (%node-for router (mount-segments old))))
              (setf (%node-mounts n) (remove old (%node-mounts n))))))))
    (setf (%node-mounts node) (append (%node-mounts node) (list m))
          (%router-mounts router) (append (%router-mounts router) (list m)))
    (when namespace
      (setf (gethash namespace (%router-namespaces router)) m))
    m))

(defun map-routes (function router)
  "Call FUNCTION with ROUTE, its full template and its qualified name (or NIL)
for every route, mounted sub-routers included, in definition order."
  (labels ((walk (router prefix ns)
             (dolist (r (%router-routes router))
               (funcall function r
                        (%join-template prefix (route-template r))
                        (and (route-name r)
                             (if ns (format nil "~A:~A" ns (route-name r)) (route-name r)))))
             (dolist (m (%router-mounts router))
               (when (typep (mount-target m) 'router)
                 (walk (mount-target m)
                       (%join-template prefix (mount-prefix m))
                       (cond ((and ns (mount-namespace m))
                              (format nil "~A:~A" ns (mount-namespace m)))
                             (t (or (mount-namespace m) ns))))))))
    (walk router "" nil)
    (values)))

(defun %join-template (prefix template)
  (cond ((member prefix '("" "/") :test #'string=) template)
        ((string= template "/") (concatenate 'string prefix "/"))
        (t (concatenate 'string prefix template))))

;;; Matching

(defclass route-match ()
  ((route :initarg :route :reader match-route-object)
   (params :initarg :params :reader match-params
           :documentation "Plist parameter key → converted value.")
   (template :initarg :template :reader match-template
             :documentation "Full template, mount prefixes included.")
   (script-name :initarg :script-name :initform nil :reader match-script-name)
   (path-info :initarg :path-info :initform nil :reader match-path-info)
   (client-cert :initarg :client-cert :initform nil :reader match-client-cert
                :documentation "NIL, or :REQUIRED when the route or any mount on the
way to it needs a verified client certificate."))
  (:documentation "Result of MATCH-ROUTE."))

(defmethod print-object ((m route-match) stream)
  (print-unreadable-object (m stream :type t)
    (format stream "~A ~S" (match-template m) (match-params m))))

(defun %path-segments (path decode &optional method)
  "Raw PATH → list of segments (\"/\" → (\"\")). DECODE: percent-decode each.
METHOD: only for the ROUTE-BAD-PATH report."
  (let ((path (if (zerop (length path)) "/" path)))
    (unless (char= (char path 0) #\/)
      (error 'route-bad-path :path path :method method))
    (let ((raw (%split (subseq path 1) #\/)))
      (if decode
          (handler-case (mapcar #'encoding-protocol:percent-decode raw)
            (encoding-protocol:encoding-error (c)
              (error 'route-bad-path :path path :method method :cause c)))
          raw))))

(defun %method-ok-p (method methods)
  (or (eq methods t)
      (member method methods)
      (and (eq method :head) (member :get methods))))

(defun %walk (node segs acc k)
  "Call K with (route-or-mount params-acc rest-segs) for each path match under
NODE, in precedence order. ACC holds converted values, newest first."
  (if (null segs)
      (dolist (r (%node-routes node))
        (funcall k r acc nil))
      (let ((child (gethash (first segs) (%node-static node))))
        (when child
          (%walk child (rest segs) acc k))
        (loop for (conv . child) in (%node-dynamic node)
              do (if (typep conv 'path-converter)
                     (loop for n from 1 to (length segs)
                           do (multiple-value-bind (value ok)
                                  (parse-route-value
                                   conv (format nil "~{~A~^/~}" (subseq segs 0 n)))
                                (when ok
                                  (%walk child (nthcdr n segs) (cons value acc) k))))
                     (multiple-value-bind (value ok)
                         (parse-route-value conv (first segs))
                       (when ok
                         (%walk child (rest segs) (cons value acc) k)))))))
  (dolist (m (%node-mounts node))
    (funcall k m acc segs)))

(defun %params-plist (segments values)
  (loop for p in (remove-if #'stringp segments)
        for v in values
        append (list (parameter-key p) v)))

(defun %collect-matches (router segs k)
  "Call K with (route params template script-segs path-info-segs client-cert)
for each path match, descending into mounts.  CLIENT-CERT is :REQUIRED when
the target or any mount on the way needs a client certificate (#56)."
  (labels ((walk (router segs params prefix consumed cert)
             (%walk (%router-root router) segs '()
                    (lambda (target acc rest)
                      (let ((vals (reverse acc))
                            (cert (or cert (route-client-cert target))))
                        (etypecase target
                          (route
                           (funcall k target
                                    (append params (%params-plist (route-segments target) vals))
                                    (%join-template prefix (route-template target))
                                    nil nil cert))
                          (route-mount
                           (let ((params (append params
                                                 (%params-plist (mount-segments target) vals)))
                                 (prefix (%join-template prefix (mount-prefix target)))
                                 (used (ldiff segs rest)))
                             (if (typep (mount-target target) 'router)
                                 (walk (mount-target target) rest params prefix
                                       (append consumed used) cert)
                                 (funcall k target params prefix
                                          (append consumed used) rest cert))))))))))
    (walk router segs '() "" '() nil)))

(defun %find-match (router method segs)
  "→ MATCH or NIL, and the allowed methods of the path matches."
  (let ((allowed '()) (any nil))
    (%collect-matches
     router segs
     (lambda (target params template consumed rest cert)
       (let ((methods (if (typep target 'route) (route-methods target) t)))
         (setf any t)
         (if (%method-ok-p method methods)
             (return-from %find-match
               (values
                (if (typep target 'route)
                    (make-instance 'route-match :route target :params params
                                                :template template
                                                :client-cert cert)
                    (make-instance 'route-match
                                   :route target :params params :template template
                                   :script-name (format nil "~{/~A~}" consumed)
                                   :path-info (format nil "~{/~A~}" rest)
                                   :client-cert cert))
                nil t))
             (setf allowed (if (or (eq allowed t) (eq methods t))
                               t
                               (union allowed
                                      (if (member :get methods)
                                          (adjoin :head methods)
                                          methods))))))))
    (values nil allowed any)))

(defun match-route (router method path &key (decode t))
  "Match METHOD (keyword) + PATH (raw, percent-encoded) → ROUTE-MATCH.
DECODE NIL: PATH is already decoded (Clack :PATH-INFO).
Signals ROUTE-NOT-FOUND, ROUTE-METHOD-NOT-ALLOWED (with the allowed methods),
ROUTE-REDIRECT (PATH without its trailing slash), ROUTE-BAD-PATH; each with a
USE-VALUE restart (return the supplied value instead)."
  (restart-case
      (let ((segs (%path-segments path decode method)))
        (multiple-value-bind (match allowed any) (%find-match router method segs)
          (cond
            (match match)
            (any (error 'route-method-not-allowed
                        :path path :method method
                        :allowed (if (eq allowed t) t (%sort-methods allowed))))
            ((and (string/= (car (last segs)) "")
                  (%find-match router method (append segs (list ""))))
             (error 'route-redirect :path path :method method
                                    :location (concatenate 'string path "/")))
            (t (error 'route-not-found :path path :method method)))))
    (use-value (value)
      :report "Return a value instead of a match."
      value)))

(defun %sort-methods (methods)
  (sort (copy-list methods) #'string< :key #'symbol-name))

;;; URL building

(defparameter +pchar-safe+ "!$&'()*+,;=:@"
  "RFC 3986 sub-delims, : and @ stay literal in a path segment.")

(defun %encode-segment (string &optional keep-slash)
  (encoding-protocol:percent-encode
   string :safe (if keep-slash (concatenate 'string +pchar-safe+ "/") +pchar-safe+)))

(defun %build-path (segments params name)
  "SEGMENTS + PARAMS plist → path string; consumed keys as second value."
  (let ((used '()))
    (values
     (format nil "/~{~A~^/~}"
             (mapcar
              (lambda (seg)
                (if (stringp seg)
                    (%encode-segment seg)
                    (let* ((key (parameter-key seg))
                           (conv (parameter-converter seg))
                           (cell (loop for tail on params by #'cddr
                                       when (eq key (car tail)) return tail)))
                      (unless cell
                        (error 'url-build-error :name name
                                                :message (format nil "missing parameter ~S" key)))
                      (push key used)
                      (let ((text (format-route-value conv (second cell))))
                        (unless (and text (nth-value 1 (parse-route-value conv text)))
                          (error 'url-build-error
                                 :name name
                                 :message (format nil "~S is not a valid value for ~S (converter ~A)"
                                                  (second cell) key (converter-name conv))))
                        (%encode-segment text (typep conv 'path-converter))))))
              segments))
     used)))

(defun %query-string (params)
  (format nil "~{~A~^&~}"
          (loop for (k v) on params by #'cddr
                collect (format nil "~A=~A"
                                (encoding-protocol:percent-encode
                                 (string-downcase (symbol-name k)) :space-as-plus t)
                                (encoding-protocol:percent-encode
                                 (if (stringp v) v (princ-to-string v))
                                 :space-as-plus t)))))

(defun %resolve-name (router name)
  "NAME (\"ns:sub:name\") → route, list of mounts on the way."
  (let ((colon (position #\: name)))
    (if colon
        (let ((m (gethash (subseq name 0 colon) (%router-namespaces router))))
          (unless (and m (typep (mount-target m) 'router))
            (error 'route-not-defined :name name))
          (multiple-value-bind (route mounts)
              (%resolve-name (mount-target m) (subseq name (1+ colon)))
            (values route (cons m mounts))))
        (values (or (gethash name (%router-names router))
                    (error 'route-not-defined :name name))
                '()))))

(defun url-for (router name &rest params)
  "Path for the route called NAME (\"ns:name\" through mounts) with PARAMS
(a plist keyed by the parameter keywords). Keys no segment uses become the
query string. Signals ROUTE-NOT-DEFINED / URL-BUILD-ERROR, with USE-VALUE."
  (restart-case
      (multiple-value-bind (route mounts) (%resolve-name router name)
        (let ((path "") (used '()))
          (dolist (m mounts)
            (multiple-value-bind (p u) (%build-path (mount-segments m) params name)
              (setf path (if (mount-segments m) (concatenate 'string path p) path)
                    used (append u used))))
          (multiple-value-bind (p u) (%build-path (route-segments route) params name)
            (setf path (if (string= path "") p (%join-template path p))
                  used (append u used)))
          (let ((extra (loop for (k v) on params by #'cddr
                             unless (member k used) append (list k v))))
            (if extra
                (format nil "~A?~A" path (%query-string extra))
                path))))
    (use-value (value)
      :report "Return a value instead of the URL."
      value)))

;;; Query string (#34)

(defun %split-on (char string)
  (loop with start = 0
        for pos = (position char string :start start)
        collect (subseq string start pos)
        while pos
        do (setf start (1+ pos))))

(defun query-params (env-or-string)
  "Query string of a Clack ENV (its :QUERY-STRING), or a string, as an
alist of (key . value) strings in wire order; repeated keys are kept.
Pairs split on & (not ;), + is a space, escapes decode as UTF-8, a key
without = gets \"\", empty pieces are dropped.  A bad escape or bad UTF-8
signals BAD-QUERY-STRING (the router app answers 400); restart USE-VALUE
returns a given alist."
  (let ((query (if (stringp env-or-string)
                   env-or-string
                   (getf env-or-string :query-string))))
    (restart-case
        (handler-case
            (loop for piece in (and query (%split-on #\& query))
                  for eq = (position #\= piece)
                  unless (zerop (length piece))
                    collect (cons (encoding-protocol:percent-decode
                                   (subseq piece 0 eq) :plus-as-space t)
                                  (if eq
                                      (encoding-protocol:percent-decode
                                       (subseq piece (1+ eq)) :plus-as-space t)
                                      "")))
          (encoding-protocol:encoding-error (c)
            (error 'bad-query-string :query query :cause c)))
      (use-value (alist)
        :report "Return an alist instead of the query params."
        alist))))

;;; Clack app

(defun %uri-path (uri)
  "Raw path of URI (origin- or absolute-form), or NIL."
  (let* ((q (position #\? uri))
         (path (subseq uri 0 q)))
    ;; absolute-form "http://host/path"
    (let ((scheme (search "://" path)))
      (when scheme
        (let ((slash (position #\/ path :start (+ scheme 3))))
          (setf path (if slash (subseq path slash) "/")))))
    (and (plusp (length path)) (char= (char path 0) #\/) path)))

(defun %decode-or-nil (string)
  (handler-case (encoding-protocol:percent-decode string)
    (encoding-protocol:encoding-error () nil)))

(defun %strip-script-name (path script path-info)
  "The raw rest of PATH after the raw segments that decode to SCRIPT, or NIL.
NIL too when the decoded rest is not PATH-INFO (a middleware rewrote it)."
  (let ((pos 0) (decoded ""))
    (loop
      (when (string= decoded script)
        (let* ((rest (subseq path pos))
               (rest-decoded (%decode-or-nil rest)))
          (return
            (and (or (zerop (length rest)) (char= (char rest 0) #\/))
                 ;; a bad escape in the rest: keep the raw path, the
                 ;; router answers 400
                 (or (null rest-decoded) (null path-info)
                     (string= rest-decoded path-info))
                 rest))))
      (when (or (>= pos (length path))
                (> (length decoded) (length script)))
        (return nil))
      ;; one more raw segment "/seg"
      (let* ((end (or (position #\/ path :start (1+ pos)) (length path)))
             (seg (%decode-or-nil (subseq path pos end))))
        (unless seg (return nil))
        (setf decoded (concatenate 'string decoded seg)
              pos end)))))

(defun %raw-path (env)
  "Raw percent-encoded path for the router from :REQUEST-URI, or NIL.
Under a :SCRIPT-NAME (a mount): the raw segments past it, so %2F stays
inside its segment there too.  NIL when they do not line up."
  (let ((uri (getf env :request-uri))
        (script (or (getf env :script-name) "")))
    (let ((path (and (stringp uri) (%uri-path uri))))
      (cond ((null path) nil)
            ((string= script "") path)
            (t (let ((rest (%strip-script-name path script (getf env :path-info))))
                 (and rest (if (string= rest "") "/" rest))))))))

(defun route-params (env)
  "Params plist of the matched route (router app env)."
  (getf env :route.params))

(defun route-param (env key &optional default)
  (getf (getf env :route.params) key default))

(defun env-route (env)
  "The ROUTE (or mount) the router app dispatched ENV to."
  (getf env :route))

;;; TLS client certificates (#42).  TLS backends put the peer's certificate
;;; in the env: :SSL-CLIENT-CERT (DER octets, NIL when none was sent) and
;;; :SSL-CLIENT-VERIFIED (true when it chains to the listener's client CA).

(defun env-client-cert (env)
  "The TLS client certificate of the request ENV (DER octets), or NIL."
  (getf env :ssl-client-cert))

(defun client-cert-verified-p (env)
  "True when the request ENV came with a client certificate the TLS layer verified."
  (and (env-client-cert env) (getf env :ssl-client-verified) t))

(defun %client-cert-problem (env)
  "403 problem details (RFC 9457) when ENV lacks a verified client certificate."
  (format nil "{\"type\":\"about:blank\",\"title\":\"Forbidden\",\"status\":403,~
\"detail\":\"~A\"}"
          (if (env-client-cert env)
              "The client certificate was not verified."
              "This resource needs a client certificate.")))

(defun %text-response (status text &rest headers)
  (list status (list* :content-type "text/plain; charset=utf-8" headers)
        (list text)))

(defgeneric routing-error-response (condition env)
  (:documentation "Clack response ROUTER-APP gives for the routing CONDITION
signalled while it handles ENV.  Specialise it on a condition class for a
response of your own (problem details, a custom 405).  Built in: 404, 405 +
Allow, 308 + Location (query string kept), 400 for a bad path or query string.
A ROUTING-ERROR with no more specific method is signalled again.")
  (:method ((c routing-error) env)
    (declare (ignore env))
    (error c))
  (:method ((c route-not-found) env)
    (declare (ignore env))
    (%text-response 404 "Not Found"))
  (:method ((c route-method-not-allowed) env)
    (declare (ignore env))
    (let ((allowed (route-allowed-methods c)))
      (%text-response 405 "Method Not Allowed"
                      :allow (if (eq allowed t)
                                 "*"
                                 (format nil "~{~A~^, ~}" allowed)))))
  (:method ((c route-redirect) env)
    (let ((query (getf env :query-string))
          (location (concatenate 'string (or (getf env :script-name) "")
                                 (route-redirect-location c))))
      (%text-response 308 "Permanent Redirect"
                      :location (if (and query (plusp (length query)))
                                    (format nil "~A?~A" location query)
                                    location))))
  (:method ((c route-bad-path) env)
    (declare (ignore env))
    (%text-response 400 "Bad Request"))
  (:method ((c bad-query-string) env)
    (declare (ignore env))
    (%text-response 400 "Bad Request")))

(defun %dispatch (router env on-match)
  "Match ENV on ROUTER and call the target.  Routing conditions go up to
ROUTER-APP."
  (let* ((raw (%raw-path env))
         (path (or raw (getf env :path-info) "/"))
         (method (getf env :request-method))
         (match (match-route router method path :decode (and raw t)))
         (target (match-route-object match))
         (env (list* :route target
                     :route.template (match-template match)
                     :route.params (match-params match)
                     :route.router router
                     env)))
    (when on-match (funcall on-match env match))
    (cond ((and (eq (match-client-cert match) :required)
                (not (client-cert-verified-p env)))
           (list 403 '(:content-type "application/problem+json")
                 (list (%client-cert-problem env))))
          ((typep target 'route)
           (funcall (route-handler target) env))
          (t
           (funcall (mount-target target)
                    (list* :script-name (concatenate 'string
                                                     (or (getf env :script-name) "")
                                                     (match-script-name match))
                           :path-info (match-path-info match)
                           env))))))

(defun router-app (router &key on-match not-found)
  "A Clack app dispatching on ROUTER. The handler gets the env plus
:ROUTE (route), :ROUTE.TEMPLATE (full template string), :ROUTE.PARAMS (plist)
and :ROUTE.ROUTER (ROUTER, for URL-FOR). A mounted app gets :SCRIPT-NAME /
:PATH-INFO for its prefix. A ROUTING-ERROR (no route, wrong method, missing
trailing slash, malformed escape, BAD-QUERY-STRING from the handler) answers
with ROUTING-ERROR-RESPONSE. NOT-FOUND: a Clack app used for 404 instead.
A route or mount with :CLIENT-CERT :REQUIRED: 403 (application/problem+json)
without a verified TLS client certificate. ON-MATCH: called with (env match)
before the handler."
  (lambda (env)
    (handler-case (%dispatch router env on-match)
      (routing-error (c)
        (if (and not-found (typep c 'route-not-found))
            (funcall not-found env)
            (routing-error-response c env))))))
