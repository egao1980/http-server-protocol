(defsystem "http-server-backend-woo"
  :version "0.6.1"
  :description "http-server-protocol backend — Woo (Unix / libev)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "http-server-protocol" "0.4.0")
               ;; first: the stack's OpenSSL for Woo's cl+ssl; peer certificates
               (:version "cl-stack-ssl" "3.5.9.10")
               "clack-handler-woo"
               ;; 0.12.1: O_NONBLOCK really set (#43). fast-http 0.3.1 (a request
               ;; pipelined after a chunked body, #36) comes with woo: a pin here
               ;; breaks the publish (cl-repository#370).
               (:version "woo" "0.12.1")
               "vom"
               "usocket"
               "cffi"
               "bordeaux-threads")
  :properties
  (:cl-repo
   (:ci (:with ("rove" "usocket"))))
  :serial t
  :pathname "src/backend-woo"
  :components ((:file "package")
               (:file "backend"))
  :in-order-to ((test-op (test-op "http-server-backend-woo/tests"))))

(defsystem "http-server-backend-woo/tests"
  :depends-on ("http-server-backend-woo" "rove" "usocket" "bordeaux-threads" "cl+ssl")
  :pathname "tests"
  :serial t
  :components ((:file "raw-client")
               (:file "woo-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
