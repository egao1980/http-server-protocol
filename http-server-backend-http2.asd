(defsystem "http-server-backend-http2"
  :version "0.6.0"
  :description "HTTP/2 Clack backend (RFC 8441 Extended CONNECT) for http-server-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "http-server-protocol" "0.4.0")
               ;; first: the stack's OpenSSL for http2's cl+ssl; peer certificates
               (:version "cl-stack-ssl" "3.5.9.10")
               "usocket" "trivial-garbage")
  :properties (:cl-repo (:ci (:with ("http2"))))
  :serial t
  :pathname "src"
  :components ((:file "http2-package")
               (:file "http2-backend"))
  :in-order-to ((test-op (test-op "http-server-backend-http2/tests"))))

(defsystem "http-server-backend-http2/tests"
  :depends-on ("http-server-backend-http2" "rove" "usocket" "bordeaux-threads")
  :pathname "tests"
  :serial t
  :components ((:file "raw-client")
               (:file "http2-package")
               (:file "http2-backend-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
