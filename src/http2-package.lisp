(defpackage #:http-server-backend-http2
  (:use #:cl)
  (:local-nicknames (#:hp #:http-protocol))
  (:export #:http2-server-backend
           #:http2-server
           #:http2-server-log
           #:make-http2-server-backend
           #:use-http2-server-backend
           #:http2-server-available-p
           #:connect-method-p
           #:env-connect-protocol
           #:extended-connect-request-p
           #:ensure-http2-connect-classes
           #:http2-connect-connection
           #:http2-connect-stream
           #:http2-stream-protocol
           #:http2-stream-request-headers
           #:http2-stream-request-header-list))
