(defsystem "http-server-backend-hunchentoot"
  :version "0.10.1"
  :description "http-server-protocol backend — Hunchentoot via Clack handler"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "http-server-protocol" "0.14.0")
               ;; first: the stack's OpenSSL for Hunchentoot's cl+ssl; TLS
               ;; defaults on the mutual TLS context
               (:version "cl-stack-ssl" "3.5.9.30")
               ;; 0.17.0 exports WRAP-TLS-SERVER (#140)
               (:version "io-socket" "0.17.0")
               "io-socket/tls"
               ;; internals listed in src/backend-hunchentoot/backend.lisp (#60);
               ;; cl-repo.lock holds the exact versions
               (:version "clack-handler-hunchentoot" "0.5.0")
               (:version "hunchentoot" "1.3.1")
               "chunga"
               "flexi-streams"
               (:version "usocket" "0.9.0.6")
               (:version "concurrency-protocol" "0.1.0"))
  :serial t
  :pathname "src/backend-hunchentoot"
  :components ((:file "package")
               (:file "backend")))
