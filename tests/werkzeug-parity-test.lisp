(in-package #:http-server-protocol/tests)

;;;; Parity: the router against Werkzeug's matcher on one route table.
;;;; Gold: tests/werkzeug-gold.sexp from tests/parity/werkzeug_gold.py.
;;;; Known difference, not in the gold: Werkzeug matches on the decoded path,
;;;; so %2F splits a segment there; here it stays inside (router-test.lisp).

(defun %werkzeug-gold ()
  (with-open-file (in (asdf:system-relative-pathname
                       "http-server-protocol/tests" "tests/werkzeug-gold.sexp")
                      :external-format :utf-8)
    (let ((*read-default-float-format* 'double-float)
          (*package* (find-package :keyword)))
      (read in))))

(defun %werkzeug-router ()
  (let ((r (srv:make-router)))
    (loop for (name methods template) in (getf (%werkzeug-gold) :routes)
          do (srv:add-route r template (%named name) :name name :method methods))
    r))

(deftest-parametrize werkzeug-match
    ((method path expected) :rows (getf (%werkzeug-gold) :cases))
  (let ((r (%werkzeug-router)))
    (ecase (first expected)
      (:match
       (multiple-value-bind (name params) (%match-name r method path)
         (ok (equal name (second expected)) (format nil "~A ~A → ~A" method path name))
         (ok (equal params (third expected)))))
      (:redirect
       (let ((c (handler-case (srv:match-route r method path)
                  (srv:route-redirect (c) c))))
         (ok (typep c 'srv:route-redirect))
         (ok (and (typep c 'srv:route-redirect)
                  (equal (srv:route-redirect-location c) (second expected))))))
      (:405
       (let ((c (handler-case (srv:match-route r method path)
                  (srv:route-method-not-allowed (c) c))))
         (ok (typep c 'srv:route-method-not-allowed) (format nil "~A ~A" method path))
         (ok (and (typep c 'srv:route-method-not-allowed)
                  (equal (srv:route-allowed-methods c) (second expected))))))
      (:404
       (ok (signals (srv:match-route r method path) 'srv:route-not-found)
           (format nil "~A ~A" method path))))))

(deftest-parametrize werkzeug-build
    ((name params path) :rows (getf (%werkzeug-gold) :builds))
  (ok (equal (apply #'srv:url-for (%werkzeug-router) name params) path)))
