(defsystem "http-server-backend-hunchentoot"
  :version "0.5.0"
  :description "http-server-protocol backend — Hunchentoot via Clack handler"
  :author "egao1980"
  :license "MIT"
  :depends-on ((:version "http-server-protocol" "0.4.0")
               ;; first: the stack's OpenSSL for Hunchentoot's cl+ssl; TLS
               ;; defaults on the mutual TLS context
               "cl-stack-ssl"
               "clack-handler-hunchentoot"
               "hunchentoot"
               "flexi-streams"
               "usocket"
               "bordeaux-threads")
  :serial t
  :pathname "src/backend-hunchentoot"
  :components ((:file "package")
               (:file "backend")))
