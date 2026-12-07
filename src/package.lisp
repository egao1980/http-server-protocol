(defpackage #:http-server-protocol
  (:nicknames #:stack-http-server)
  (:use #:cl)
  (:shadow #:start)
  (:export #:http-server-error
           #:http-server-bind-error
           #:http-server-start-error
           #:http-server-not-running
           #:http-server-error-message
           #:*http-server-backend*
           #:http-server
           #:http-server-backend
           #:backend-make-server
           #:start
           #:stop
           #:running-p
           #:serve
           #:with-server
           #:server-host
           #:server-port
           #:server-app
           #:server-log
           #:server-running-p
           #:mark-running
           ;; router (#15)
           #:routing-error
           #:route-not-found
           #:route-method-not-allowed
           #:route-redirect
           #:route-bad-path
           #:route-conflict
           #:route-template-error
           #:url-build-error
           #:route-not-defined
           #:route-error-path
           #:route-error-method
           #:route-error-cause
           #:route-allowed-methods
           #:route-redirect-location
           #:route-conflict-router
           #:route-conflict-route
           #:route-conflict-existing
           #:route-template-error-template
           #:url-build-error-name
           #:replace-route
           #:route-converter
           #:segment-converter
           #:path-converter
           #:string-converter
           #:int-converter
           #:float-converter
           #:uuid-converter
           #:converter-name
           #:converter-priority
           #:parse-route-value
           #:format-route-value
           #:register-route-converter
           #:find-route-converter
           #:*route-converters*
           #:route-parameter
           #:parameter-name
           #:parameter-key
           #:parameter-converter
           #:parse-route-template
           #:route
           #:route-name
           #:route-template
           #:route-segments
           #:route-methods
           #:route-handler
           #:route-properties
           #:route-parameters
           #:route-mount
           #:mount-prefix
           #:mount-segments
           #:mount-namespace
           #:mount-target
           #:router
           #:router-name
           #:make-router
           #:add-route
           #:mount
           #:map-routes
           #:route-match
           #:match-route-object
           #:match-params
           #:match-template
           #:match-script-name
           #:match-path-info
           #:match-route
           #:url-for
           #:router-app
           #:route-params
           #:route-param
           #:env-route
           ;; TLS client certificates (#42)
           #:route-client-cert
           #:env-client-cert
           #:client-cert-verified-p
           ;; query string (#34)
           #:query-params
           #:bad-query-string
           #:bad-query-string-query))

(in-package #:http-server-protocol)
