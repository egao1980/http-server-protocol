(defsystem "http-server-protocol"
  :version "0.4.0"
  :description "CLOS HTTP server protocol for cl-stack (Clack app contract)"
  :author "egao1980"
  :license "MIT"
  :depends-on ("bordeaux-threads")
  :properties
  (:cl-repo
   (:ci (:with ("http-server-backend-hunchentoot" "rove" "usocket")
         :load-before-test ("http-server-backend-hunchentoot"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "protocol"))
  :in-order-to ((test-op (test-op "http-server-protocol/tests"))))

(defsystem "http-server-protocol/tests"
  :depends-on ("http-server-protocol"
               "http-server-backend-hunchentoot"
               "rove"
               "hunchentoot"
               "bordeaux-threads"
               "usocket")
  :pathname "tests"
  :serial t
  :components ((:file "raw-client")
               (:file "package")
               (:file "protocol-test")
               (:file "hunchentoot-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
