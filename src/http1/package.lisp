(defpackage #:http-server-http1
  (:use #:cl)
  (:local-nicknames (#:srv #:http-server-protocol)
                    (#:hp #:http-protocol)
                    (#:enc #:encoding-protocol)
                    (#:cc #:concurrency-protocol))
  (:export #:serve-connection
           #:*unread-body-limit*))
