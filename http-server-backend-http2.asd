(defsystem "http-server-backend-http2"
  :version "0.16.0"
  :description "HTTP/2 Clack backend (RFC 8441 Extended CONNECT) for http-server-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "concurrency-protocol" "0.1.0")
               (:version "http-server-protocol" "0.19.0")
               (:version "http-server-http1" "0.4.1")
               ;; 0.14.0 exports PARSE-REQUEST-TARGET and PARSE-HOST-FIELD (#134, #108)
               (:version "http-protocol" "0.14.0")
               ;; first: the stack's OpenSSL for http2's cl+ssl; peer certificates
               (:version "cl-stack-ssl" "3.5.9.10")
               ;; 2.2.1 exports GET-SETTINGS, VANILLA-SERVER-CONNECTION and the
               ;; error codes (#50, #87)
               (:version "http2/server/threaded" "2.2.10")
               (:version "encoding-protocol" "0.22.0")
               (:version "io-socket" "0.18.1")
               "io-socket/tls"
               "flexi-streams" "usocket" "trivial-garbage" "trivial-gray-streams")
  :properties (:cl-repo (:ci (:with ("mgl-pax" "dref" "autoload"))))
  :serial t
  :pathname "src"
  :components ((:file "http2-package")
               (:file "cleartext-stream")
               (:file "http2-backend")
               (:file "http2-read-timeout"))
  :in-order-to ((test-op (test-op "http-server-backend-http2/tests"))))

(defsystem "http-server-backend-http2/tests"
  :depends-on ("http-server-backend-http2" "http2/client" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2") "usocket" "io-socket/tls" "concurrency-protocol")
  :pathname "tests"
  :serial t
  :components ((:file "raw-client")
               (:file "http2-package")
               (:file "http2-backend-test")
               (:file "h2c-test")
               (:file "http2-write-timeout-test")
               (:file "http2-window-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
