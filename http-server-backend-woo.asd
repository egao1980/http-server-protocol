(defsystem "http-server-backend-woo"
  :version "0.10.1"
  :description "http-server-protocol backend — Woo (Unix / libev)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "http-server-protocol" "0.14.0")
               ;; first: the stack's OpenSSL for Woo's cl+ssl; peer certificates
               (:version "cl-stack-ssl" "3.5.9.30")
               "clack-handler-woo"
               ;; 0.12.2 refuses repeated lengths (#63). fast-http 0.3.1 (a request
               ;; pipelined after a chunked body, #36) comes with woo: a pin here
               ;; breaks the publish (cl-repository#370).
               (:version "woo" "0.12.3")
               (:version "encoding-protocol" "0.3.0")
               "vom"
               "usocket"
               "cffi"
               (:version "concurrency-protocol" "0.1.0"))
  :properties
  (:cl-repo
   (:ci (:with ("rove" "usocket"))))
  :serial t
  :pathname "src/backend-woo"
  :components ((:file "package")
               (:file "backend"))
  :in-order-to ((test-op (test-op "http-server-backend-woo/tests"))))

(defsystem "http-server-backend-woo/tests"
  :depends-on ("http-server-backend-woo" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2") "usocket" "io-socket/tls" "concurrency-protocol" "cl+ssl")
  :pathname "tests"
  :serial t
  :components ((:file "raw-client")
               (:file "woo-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
