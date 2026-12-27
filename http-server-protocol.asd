(defsystem "http-server-protocol"
  :version "0.19.0"
  :description "CLOS HTTP server protocol for cl-stack (Clack app contract, named routes)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "encoding-protocol" "0.3.0")
               (:version "mime-protocol" "0.4.0")
               (:version "concurrency-protocol" "0.1.0")
               (:version "log-protocol" "0.3.0")
               (:version "telemetry-protocol" "0.9.0")
               "trivial-gray-streams")
  :properties
  (:cl-repo
   (:ci (:with ("http-server-backend-hunchentoot" "rove" "usocket")
         :load-before-test ("http-server-backend-hunchentoot"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "protocol")
               (:file "request-log")
               (:file "router")
               (:file "body"))
  :in-order-to ((test-op (test-op "http-server-protocol/tests"))))

(defsystem "http-server-protocol/tests"
  :depends-on ("http-server-protocol"
               "http-server-backend-hunchentoot"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2")
               "hunchentoot"
               "concurrency-protocol"
               "usocket"
               "io-socket/tls"
               (:version "cl-stack-ssl" "3.5.9.16")
               "flexi-streams")
  :pathname "tests"
  :serial t
  :components ((:file "raw-client")
               (:file "package")
               (:file "protocol-test")
               (:file "router-test")
               (:file "body-test")
               (:file "media-type-test")
               (:file "werkzeug-parity-test")
               (:file "hunchentoot-test")
               (:file "hunchentoot-mtls-test")
               (:file "hunchentoot-write-timeout-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
