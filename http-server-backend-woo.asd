(defsystem "http-server-backend-woo"
  :version "0.4.0"
  :description "http-server-protocol backend — Woo (Unix / libev)"
  :author "egao1980"
  :license "MIT"
  :depends-on ("http-server-protocol"
               "clack-handler-woo"
               "woo"
               "vom"
               "bordeaux-threads")
  :properties
  (:cl-repo
   (:ci (:with ("http-server-protocol" "rove" "usocket"))))
  :serial t
  :pathname "src/backend-woo"
  :components ((:file "package")
               (:file "backend"))
  :in-order-to ((test-op (test-op "http-server-backend-woo/tests"))))

(defsystem "http-server-backend-woo/tests"
  :depends-on ("http-server-backend-woo" "rove" "usocket" "bordeaux-threads")
  :pathname "tests"
  :serial t
  :components ((:file "raw-client")
               (:file "woo-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
