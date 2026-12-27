(defsystem "http-server-http1"
  :version "0.4.0"
  :description "HTTP/1.1 connections for http-server-protocol backends: any binary stream, Clack app contract"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "http-server-protocol" "0.17.0")
               (:version "http-protocol" "0.14.0")
               (:version "concurrency-protocol" "0.1.0")
               (:version "encoding-protocol" "0.22.0"))
  :serial t
  :pathname "src/http1"
  :components ((:file "package")
               (:file "response")
               (:file "request")
               (:file "connection")))
