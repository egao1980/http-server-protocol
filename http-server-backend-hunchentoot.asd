(defsystem "http-server-backend-hunchentoot"
  :version "0.6.0"
  :description "http-server-protocol backend — Hunchentoot via Clack handler"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "http-server-protocol" "0.4.0")
               ;; first: the stack's OpenSSL for Hunchentoot's cl+ssl; TLS
               ;; defaults on the mutual TLS context
               (:version "cl-stack-ssl" "3.5.9.10")
               "clack-handler-hunchentoot"
               "hunchentoot"
               "chunga"
               "flexi-streams"
               "usocket"
               "bordeaux-threads")
  :serial t
  :pathname "src/backend-hunchentoot"
  :components ((:file "package")
               (:file "backend")))
