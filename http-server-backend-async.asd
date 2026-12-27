(defsystem "http-server-backend-async"
  :version "0.7.1"
  :description "http-server-protocol backend: HTTP/1.1 on io-socket and event-backend-libuv"
  :author "Nikolai Matiushev"
  :license "MIT"
  ;; Contract (#49): see the README section "Async backend (#49, contract)".
  ;; The HTTP/1.1 wire codec comes from http-protocol (http-protocol#108).
  :depends-on ((:version "http-server-protocol" "0.17.0")
               (:version "http-server-http1" "0.4.1")
               (:version "io-socket" "0.18.1")
               "io-socket/tls"
               (:version "ip-protocol" "0.3.0")
               (:version "cl-stack-ssl" "3.5.9.30")
               "event-protocol"
               "event-backend-libuv"
               (:version "concurrency-protocol" "0.1.0")
               (:version "log-protocol" "0.3.0"))
  :serial t
  :pathname "src/backend-async"
  :components ((:file "package")
               (:file "connection")
               (:file "backend"))
  :in-order-to ((test-op (test-op "http-server-backend-async/tests"))))

(defsystem "http-server-backend-async/tests"
  :depends-on ("http-server-backend-async" (:version "rove" "0.15.1") "usocket"
               "concurrency-protocol" "cl+ssl")
  :pathname "tests"
  :serial t
  :components ((:file "raw-client")
               (:file "async-test")
               (:file "async-write-timeout-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
