(defsystem "http-server-backend-hunchentoot"
  :version "0.3.0"
  :description "http-server-protocol backend — Hunchentoot via Clack handler"
  :author "egao1980"
  :license "MIT"
  :depends-on ((:version "http-server-protocol" "0.4.0")
               "clack-handler-hunchentoot"
               "hunchentoot"
               "flexi-streams"
               "usocket"
               "bordeaux-threads")
  :serial t
  :pathname "src/backend-hunchentoot"
  :components ((:file "package")
               (:file "backend")))
