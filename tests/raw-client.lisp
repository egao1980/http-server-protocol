;;;; Raw HTTP/1.1 loopback client shared by the backend test suites.
;;;; Sees the bytes on the wire: last chunk, short body, closed connection.

(defpackage #:http-server-protocol/tests/raw
  (:use #:cl)
  (:export #:free-port #:raw-exchange #:get-request #:+last-chunk+ #:count-of
           #:header-end #:contract-app
           #:check-streaming-ok #:check-late-abort #:check-early-500
           #:check-empty-503 #:burst #:status-line
           #:post-request #:check-unread-body #:check-unread-large-body
           #:check-connection-close #:check-client-close #:check-server-name #:check-body-timeout #:check-bad-framing #:check-server-header
           #:check-body-shapes
           #:read-request-body #:echo-summary #:check-echo-body #:check-utf8-body #:check-bound-address #:check-head-has-no-body #:contract-file #:check-foreground-start #:answers-ok-p #:check-file-body #:check-short-body #:check-bodyless-status #:check-odd-requests #:check-request-log #:check-trace-context #:wait-for-text #:check-tls-session-resumption #:check-silent-tls-clients #:check-http-1.0-stream #:check-tls-end #:check-write-timeout #:call-with-stalled-app #:check-refused-query #:piece-app #:check-bad-chunk))

(in-package #:http-server-protocol/tests/raw)

(defun free-port ()
  "Ask the OS for an ephemeral port."
  (let* ((sock (usocket:socket-listen "127.0.0.1" 0 :reuseaddress t))
         (port (usocket:get-local-port sock)))
    (usocket:socket-close sock)
    port))

(defun %octets->string (octets)
  (map 'string #'code-char octets))

(defun raw-exchange (port request &key (timeout 5) until then-send then-when tls)
  "Send REQUEST (a string) on a fresh connection to PORT and read the reply.
The connection is plain, or with TLS a TLS one (no verification).
THEN-SEND (a string) goes out on the same connection once THEN-WHEN (a
function of the text so far) is true.
Stops at EOF, at TIMEOUT seconds, or when UNTIL (a function of the text
so far) is true.  Returns (values text closed-p error); ERROR is what ended
the read other than EOF, over TLS a close without close_notify too.
Blocking reads in a thread: WAIT-FOR-INPUT misses buffered bytes on Windows."
  (let* (
         ;; :TIMEOUT is the read timeout too: past the deadline, or the reader
         ;; would take a silent open connection for a closed one.
         (sock (unless tls
                 (usocket:socket-connect "127.0.0.1" port
                                         :element-type '(unsigned-byte 8)
                                         :timeout (+ timeout 5))))
         (stream (if tls
                     (io-socket:tls-connect "127.0.0.1" port
                                            :read-timeout (+ timeout 5)
                                            :verify nil :strict-eof t)
                     (usocket:socket-stream sock)))
         (lock (stack-concurrency:make-lock))
         (out (make-array 0 :element-type '(unsigned-byte 8)
                            :adjustable t :fill-pointer 0))
         (reader nil)
         (closed-p nil)
         (failure nil)
         (deadline (+ (get-internal-real-time)
                      (* timeout internal-time-units-per-second))))
    (flet ((text () (stack-concurrency:with-lock (lock) (%octets->string out))))
      (unwind-protect
           (progn
             (write-sequence (map '(vector (unsigned-byte 8)) #'char-code request)
                             stream)
             (finish-output stream)
             (setf reader
                   (stack-concurrency:make-thread
                    (lambda ()
                      (loop for byte = (handler-case (read-byte stream nil :eof)
                                         (error (e) (setf failure e) :eof))
                            until (eq byte :eof)
                            do (stack-concurrency:with-lock (lock)
                                 (vector-push-extend byte out))
                            finally (setf closed-p t)))
                    :name "raw-exchange reader"))
             (loop while (and (stack-concurrency:thread-alive-p reader)
                              (< (get-internal-real-time) deadline)
                              (not (and until (funcall until (text)))))
                   do (when (and then-send (funcall then-when (text)))
                        (ignore-errors
                          (write-sequence (map '(vector (unsigned-byte 8)) #'char-code
                                               then-send)
                                          stream)
                          (finish-output stream))
                        (setf then-send nil))
                      (sleep 0.02))
             (values (text) closed-p failure))
        ;; The reader first: one still in its read would go on with the next
        ;; connection that gets the descriptor (#148).
        (when sock
          ;; :INPUT only: after :IO, Linux leaves a server that writes into a full window waiting
          (ignore-errors (usocket:socket-shutdown sock :input))
          (when reader
            (ignore-errors (stack-concurrency:join-thread reader :timeout 5))))
        (ignore-errors (if tls
                           (close stream :abort t)
                           (usocket:socket-close sock)))))))

(defun get-request (path &key close (method "GET") headers)
  (let ((crlf (format nil "~c~c" #\return #\linefeed)))
    (concatenate 'string method " " path " HTTP/1.1" crlf
                 "Host: 127.0.0.1" crlf
                 (format nil "~:{~A: ~A~A~}"
                         (loop for (name . value) in headers collect (list name value crlf)))
                 (if close (concatenate 'string "Connection: close" crlf) "")
                 crlf)))

(defparameter +last-chunk+
  (format nil "~c~c0~c~c~c~c" #\return #\linefeed
          #\return #\linefeed #\return #\linefeed)
  "CRLF ending the previous chunk, then the 0-length chunk.")

(defun count-of (needle haystack)
  (loop with n = 0
        for start = 0 then (+ pos (length needle))
        for pos = (search needle haystack :start2 start)
        while pos do (incf n)
        finally (return n)))

(defun header-end (text)
  "Index just past the CRLFCRLF ending the head, or NIL."
  (let* ((sep (format nil "~c~c~c~c" #\return #\linefeed #\return #\linefeed))
         (pos (search sep text)))
    (and pos (+ pos 4))))
;;; Request bodies (#41), backend-neutral: the app reads :RAW-BODY.

(defun read-request-body (env)
  "The request body of ENV as octets (HTTP-SERVER-PROTOCOL:REQUEST-BODY-OCTETS,
no limit)."
  (http-server-protocol:request-body-octets env :max-bytes nil))

(defun echo-summary (body content-type content-length)
  "What /echo answers for BODY (octets or an ASCII string)."
  (format nil "n=~D sum=~D ct=~A cl=~A"
          (length body)
          (mod (reduce #'+ (if (stringp body) (map 'vector #'char-code body) body))
               (expt 2 32))
          content-type content-length))

;;; The response-error contract (README "Response errors"), backend-neutral.

(defun %octets (&rest bytes)
  (coerce bytes '(simple-array (unsigned-byte 8) (*))))

(defun contract-file ()
  "The file /file serves."
  (asdf:system-relative-pathname "http-server-protocol" "LICENSE"))

(defun wait-for-text (text-fn needle &optional (seconds 2))
  "The text TEXT-FN has given (it hands out new text on each call) once NEEDLE
is in it, or after SECONDS."
  (let ((text ""))
    (loop repeat (* 50 seconds)
          do (setf text (concatenate 'string text (funcall text-fn)))
          until (search needle text)
          do (sleep 0.02))
    text))

(defun call-recording-spans (thunk)
  "Call THUNK with a recording telemetry backend that every thread sees.  →
a function that returns the recorded http.server.request spans."
  (let ((old stack-telemetry:*telemetry-backend*)
        (recorder (stack-telemetry:make-recording-telemetry-backend)))
    (setf stack-telemetry:*telemetry-backend* recorder)
    (unwind-protect
         (funcall thunk
                  (lambda ()
                    (remove "http.server.request" (stack-telemetry:recorded-spans recorder)
                            :key #'stack-telemetry:telemetry-span-name :test-not #'equal)))
      (setf stack-telemetry:*telemetry-backend* old))))

(defvar *seen-trace-id* nil "The trace id /span saw.  Global: set from a server thread.")

(defun %attribute (span key)
  (loop for (k v) on (stack-telemetry:telemetry-span-attributes span) by #'cddr
        when (equal k key) return v))

(defun %span-text (span)
  "The attributes of SPAN and of its events, printed."
  (prin1-to-string
   (cons (stack-telemetry:telemetry-span-attributes span)
         (mapcar #'stack-telemetry:telemetry-event-attributes
                 (stack-telemetry:telemetry-span-events span)))))

(defun check-request-log (get text-fn logger)
  "#128: one span per request, its ids in the app and in the log line of an app
error.  #154: neither has the error's text.  #156: nor the query, a token may be in
it.  GET sends one GET request for a path, TEXT-FN hands out new log text."
  (call-recording-spans
   (lambda (spans)
     (flet ((span (path)
              (loop repeat 100
                    thereis (find-if (lambda (s)
                                       (and (stack-telemetry:telemetry-span-ended-p s)
                                            (equal path (%attribute s "url.path"))))
                                     (funcall spans))
                    do (sleep 0.02))))
       (funcall get "/span")
       (let ((span (span "/span")))
         (rove:ok span "a span")
         (rove:ok (equal "GET" (%attribute span "http.request.method")))
         (rove:ok (eql 200 (%attribute span "http.response.status_code")))
         (rove:ok (eq :ok (stack-telemetry:telemetry-span-status span)))
         (rove:ok (equal *seen-trace-id* (stack-telemetry:telemetry-span-trace-id span))
                  "the app runs inside it"))
       (funcall get "/ok?key=s3cr3t-query")
       (let ((span (span "/ok")))
         (rove:ok span "url.path is the path")
         (rove:ng (and span (search "s3cr3t-query" (%span-text span))) "without the query"))
       (loop for (path status message) in '(("/early" 500 "app error")
                                            ("/late" 200 "after the response head"))
             do (funcall text-fn)
                (ignore-errors (funcall get (format nil "~A?key=s3cr3t-query" path)))
                (let* ((span (span path))
                       (id (stack-telemetry:telemetry-span-trace-id span))
                       (text (wait-for-text text-fn id)))
                  (rove:ok (eql status (%attribute span "http.response.status_code")))
                  (rove:ok (eq :error (stack-telemetry:telemetry-span-status span)) path)
                  (rove:ok (= 1 (count-of "app error" text)) text)
                  (dolist (part (list message id logger "method=GET"
                                      (format nil "target=~A" path)
                                      "peer-addr=127.0.0.1"
                                      "SIMPLE-ERROR"))
                    (rove:ok (search part text) (format nil "~A in ~A" part text)))
                  (rove:ok (search "exception.type" (%span-text span)))
                  (dolist (private '("boom" "s3cr3t-query"))
                    (rove:ng (search private (%span-text span)) "not in the span")
                    (rove:ng (search private text) "nor in the log"))))))))

(defun check-refused-query (port text-fn)
  "#156: a request the backend refuses leaves its query, and a Referer's, out of the
log, whatever is wrong with it.  TEXT-FN hands out new log text."
  (funcall text-fn)
  (dolist (line '("GET /a b?key=s3cr3t-query HTTP/1.1"
                  "GET http://[bad/?key=s3cr3t-query HTTP/1.1"
                  "GET nonsense?key=s3cr3t-query HTTP/1.1"
                  "GET /?key=s3cr3t-query HTTP/9.9"
                  "GET /?key=s3cr3t-query"
                  ;; the last: its line shows that the log has all of them
                  "get /?key=s3cr3t-query HTTP/1.1"))
    (raw-exchange port (format nil "~A~AHost: localhost~AReferer: http://x/?key=s3cr3t-query~A~
                                    Connection: close~A~A"
                               line (%crlf) (%crlf) (%crlf) (%crlf) (%crlf))
                  :timeout 3))
  (let ((text (wait-for-text text-fn "status=501")))
    (rove:ok (search "request refused" text) text)
    (rove:ng (search "s3cr3t" text) text)))

(defun check-trace-context (server get)
  "#150: SERVER continues a client's trace only when told to; the app gets the
baggage either way.  GET sends a GET request for a path with an alist of headers
and returns the reply's text."
  (let* ((trace "4bf92f3577b34da6a3ce929d0e0e4736")
         (headers (list (cons "traceparent" (format nil "00-~A-00f067aa0ba902b7-01" trace))
                        (cons "baggage" "tenant=7")
                        (cons "x-proxy" "yes")))
         (asked nil))
    (call-recording-spans
     (lambda (spans)
       (flet ((continued-p (trust &optional (headers headers))
                (setf (http-server-protocol:server-trust-trace-context server) trust)
                (and (search (format nil "trace=~A " trace) (funcall get "/trace" headers)) t)))
         (rove:ng (http-server-protocol:server-trust-trace-context server) "off by default")
         (rove:ng (continued-p nil))
         (rove:ok (null (stack-telemetry:telemetry-span-parent-id (first (funcall spans))))
                  "a trace of its own")
         (rove:ok (search "baggage=tenant=7." (funcall get "/trace" headers))
                  "the baggage without trust")
         (rove:ok (continued-p t) "T: every client's")
         (rove:ok (find "00f067aa0ba902b7" (funcall spans)
                        :key #'stack-telemetry:telemetry-span-parent-id :test #'equal)
                  "a child of the client's span")
         (rove:ng (continued-p t '(("traceparent" . "00-zz-00f067aa0ba902b7-01"))) "malformed")
         (rove:ng (continued-p t '()) "none")
         (rove:ok (continued-p (lambda (request)
                                 (setf asked request)
                                 (equal "yes" (http-server-protocol:request-header request "X-Proxy"))))
                  "a function: yes")
         (rove:ok (equal '("127.0.0.1" "/trace")
                         (list (getf asked :remote-addr) (getf asked :request-uri))))
         (rove:ng (continued-p (constantly nil)) "a function: no")
         (rove:ng (continued-p (lambda (request) (error "broken ~A" (getf request :request-uri))))
                  "an error in it is a no"))))))

(defun contract-app (env)
  "Clack app exercising the contract, by path:
/ok          head, two chunks, clean close
/late        head, one chunk, then an error
/bad-chunk   head, one chunk, then a non-sequence chunk (42)
/bad-vector  head, one chunk, then a simple-vector chunk
/early       error before the head
/bad-list    list body with a non-string element (fails before the head)
/empty-503   explicit 503, empty body
/server      200 with the app's own Server: app/1
/octet-list  200, a list body: an octet vector (1 2 3), then \"ab\"
/head-length 200, Content-Length 10, an empty list body (for HEAD)
/string-length  200, Content-Length \"3\" (a string), octets 1 2 3
/path/...    200, \"path=PATH-INFO query=QUERY-STRING\"
/ignore-body 200 without reading the request body
/echo        200, the body it read: \"n=LENGTH sum=SUM ct=TYPE cl=LENGTH-KEY\"
/text        200, the char codes of REQUEST-BODY-TEXT: \"codes=C1,C2,...\"
/peer        200, \"addr=REMOTE-ADDR port=REMOTE-PORT\"
/close       200 with Connection: close
/close-stream  streamed 200 with Connection: close"
  (let ((path (getf env :path-info)))
    (cond
      ((string= path "/empty-503")
       '(503 (:retry-after "1") ()))
      ((string= path "/span")
       (setf *seen-trace-id* (and (stack-telemetry:current-span)
                                  (stack-telemetry:current-trace-id)))
       '(200 (:content-type "text/plain") ("span")))
      ((string= path "/trace")
       (list 200 '(:content-type "text/plain")
             (list (format nil "trace=~A baggage=~{~{~A=~A~}~}."
                           (stack-telemetry:current-trace-id)
                           (http-server-protocol:request-baggage env)))))
      ((string= path "/server")
       '(200 (:content-type "text/plain" :server "app/1") ("named")))
      ((string= path "/octet-list")
       (list 200 '(:content-type "application/octet-stream")
             (list (%octets 1 2 3) "ab")))
      ((string= path "/head-length")
       '(200 (:content-type "text/plain" :content-length 10) ()))
      ((string= path "/stream-length")
       (lambda (responder)
         (let ((w (funcall responder '(200 (:content-type "text/plain"
                                            :content-length 3)))))
           (funcall w "abc" :close t))))
      ((string= path "/file")
       (list 200 '(:content-type "text/plain") (contract-file)))
      ((string= path "/missing-file")
       '(200 (:content-type "text/plain") #p"/nonexistent/x.txt"))
      ((string= path "/short")
       (lambda (responder)
         (let ((w (funcall responder '(200 (:content-type "text/plain"
                                            :content-length 10)))))
           (funcall w "abc" :close t))))
      ((string= path "/method")
       (list 200 (list :content-type "text/plain")
             (list (format nil "method=~S" (getf env :request-method)))))
      ((eql 0 (search "/status/" path))
       (list (parse-integer path :start 8) '()))
      ((eql 0 (search "/status-empty/" path))
       (list (parse-integer path :start 14) '() '("")))
      ((eql 0 (search "/status-file/" path))
       (list (parse-integer path :start 13) '() (contract-file)))
      ((eql 0 (search "/status-list/" path))
       (list (parse-integer path :start 13) '() '("no body")))
      ((string= path "/length-304")
       '(304 (:content-length 10) ()))
      ((string= path "/string-length")
       (list 200 '(:content-type "text/plain" :content-length "3")
             (%octets 1 2 3)))
      ((eql 0 (search "/path/" path))
       (list 200 (list :content-type "text/plain")
             (list (format nil "path=~A query=~A" path (getf env :query-string)))))
      ((string= path "/peer")
       (list 200 (list :content-type "text/plain")
             (list (format nil "addr=~A port=~A" (getf env :remote-addr)
                           (getf env :remote-port)))))
      ((string= path "/echo")
       (let ((body (read-request-body env)))
         (list 200 (list :content-type "text/plain")
               (list (echo-summary body (getf env :content-type)
                                   (getf env :content-length))))))
      ((string= path "/own-body-error")
       (handler-case (progn (read-request-body env) '(200 () ("read")))
         (http-server-protocol:request-body-error (c)
           (http-server-protocol:request-body-error-response c))))
      ((string= path "/host")
       (list 200 (list :content-type "text/plain")
             (list (format nil "name=~A port=~A host=~A" (getf env :server-name)
                           (getf env :server-port)
                           (gethash "host" (getf env :headers))))))
      ((string= path "/text")
       (let ((text (http-server-protocol:request-body-text env :max-bytes nil)))
         (list 200 (list :content-type "text/plain")
               (list (format nil "codes=~{~D~^,~}" (map 'list #'char-code text))))))
      ((string= path "/ignore-body")
       '(200 (:content-type "text/plain") ("ignored")))
      ((string= path "/close")
       '(200 (:content-type "text/plain" :connection "close") ("bye")))
      ((string= path "/close-stream")
       (lambda (responder)
         (let ((w (funcall responder '(200 (:content-type "text/plain"
                                            :connection "close")))))
           (funcall w "bye" :close t))))
      ((string= path "/bad-list")
       '(200 (:content-type "text/plain") ("ok" 42)))
      ((string= path "/early")
       (lambda (responder)
         (declare (ignore responder))
         (error "boom before the head")))
      (t
       (lambda (responder)
         (let ((w (funcall responder '(200 (:content-type "text/plain")))))
           (funcall w "partial ")
           (cond
             ((string= path "/late") (error "boom after the head"))
             ((string= path "/bad-chunk") (funcall w 42))
             ((string= path "/bad-vector") (funcall w (vector 1 2 3))))
           (funcall w "done" :close t)))))))

(defun check-streaming-ok (port)
  (let ((text (raw-exchange port (get-request "/ok")
                            :until (lambda (s) (search +last-chunk+ s)))))
    (rove:ok (eql 0 (search "HTTP/1.1 200" text)))
    (rove:ok (search "partial " text))
    (rove:ok (search "done" text))
    (rove:ok (search +last-chunk+ text) "complete body ends with the 0-length chunk")))

(defun check-late-abort (port path)
  "Keep-alive request to PATH: only an abort closes the connection."
  (multiple-value-bind (text closed-p failure) (raw-exchange port (get-request path))
    (rove:ok (eql 0 (search "HTTP/1.1 200" text)) "head was already out")
    (rove:ok (search "partial " text)
             (format nil "data before the failure is delivered (read error: ~A)" failure))
    (rove:ok (not (search +last-chunk+ text)) "no terminating 0-length chunk")
    (rove:ok closed-p "server closes the connection")
    (rove:ok (= 1 (count-of "HTTP/1.1" text)) "no second status line")))

(defun check-early-500 (port path)
  "A 500 with a text/plain \"Internal Server Error\" body, like every backend."
  (let* ((text (raw-exchange port (get-request path :close t)))
         (body-start (header-end text)))
    (rove:ok (eql 0 (search "HTTP/1.1 500" text)) (format nil "~A: 500" path))
    (rove:ok (= 1 (count-of "HTTP/1.1" text)) "one status line")
    (rove:ok (search "content-type: text/plain" (string-downcase text))
             "text/plain")
    (rove:ok (and body-start (search "Internal Server Error" text :start2 body-start))
             "body says Internal Server Error")))

(defun check-empty-503 (port)
  (let* ((text (raw-exchange port (get-request "/empty-503" :close t)))
         (body-start (header-end text)))
    (rove:ok (eql 0 (search "HTTP/1.1 503" text)))
    (rove:ok (search "Retry-After: 1" text))
    (rove:ok (search "Content-Length: 0" text))
    (rove:ok body-start)
    (rove:ok (and body-start (= (length text) body-start))
             "body stays empty (no error page)")))

;;; Unread request body and Connection: close (#35), backend-neutral.

(defun %crlf () (format nil "~c~c" #\return #\linefeed))

(defun post-request (path body &key chunked)
  "POST BODY (a string) to PATH, keep-alive; Content-Length or CHUNKED."
  (let ((crlf (%crlf)))
    (concatenate 'string "POST " path " HTTP/1.1" crlf
                 "Host: 127.0.0.1" crlf
                 "Content-Type: application/json" crlf
                 (if chunked
                     (concatenate 'string "Transfer-Encoding: chunked" crlf crlf
                                  (format nil "~X" (length body)) crlf body crlf
                                  "0" crlf crlf)
                     (concatenate 'string
                                  (format nil "Content-Length: ~D" (length body))
                                  crlf crlf body)))))

(defun %first-reply-done-p (text)
  "The /ignore-body reply is complete in TEXT."
  (let ((p (search "ignored" text)))
    (and p (or (= (length text) (+ p 7))
               (search (format nil "0~c~c~c~c" #\return #\linefeed #\return #\linefeed)
                       text :start2 p)))))

(defun %unread-then-get (port body &key chunked pipelined)
  "POST BODY to /ignore-body, then GET /ok on the same connection:
PIPELINED in one write, else once the first reply is in."
  (raw-exchange port (if pipelined
                         (concatenate 'string
                                      (post-request "/ignore-body" body :chunked chunked)
                                      (get-request "/ok" :close t))
                         (post-request "/ignore-body" body :chunked chunked))
                :then-send (unless pipelined (get-request "/ok" :close t))
                :then-when #'%first-reply-done-p
                :timeout 10
                :until (lambda (s)
                         (let ((p (search "partial " s)))
                           (and p (search +last-chunk+ s :start2 p))))))

(defun check-unread-body (port &key (modes '((nil nil) (t nil) (nil t) (t t))))
  "A small unread body is dropped: the next request on the connection works.
MODES: (chunked pipelined) pairs."
  (loop for (chunked pipelined) in modes
        for text = (%unread-then-get port "{\"name\":\"pen\"}"
                                     :chunked chunked :pipelined pipelined)
        do
      (rove:ok (eql 0 (search "HTTP/1.1 200" text))
               (format nil "first reply 200 (chunked ~A, pipelined ~A)" chunked pipelined))
      (rove:ok (search "ignored" text) "first body")
      (rove:ok (= 2 (count-of "HTTP/1.1 200" text)) "second request answered 200")
      (rove:ok (not (search " 400 " text)) "no 400 from the leftover body")))

(defun check-unread-large-body (port &key (size (* 2 1024 1024)))
  "A large unread body: the reply arrives whole; the connection is kept
only when the body was dropped, else it says Connection: close and closes."
  (multiple-value-bind (text closed-p)
      (%unread-then-get port (make-string size :initial-element #\x))
    (let ((head (subseq text 0 (or (header-end text) (length text)))))
      (rove:ok (eql 0 (search "HTTP/1.1 200" text)) "first reply 200")
      (rove:ok (search "ignored" text) "first body arrives")
      (rove:ok (not (search " 400 " text)) "no 400 from the leftover body")
      (rove:ok (or (= 2 (count-of "HTTP/1.1 200" text))
                   (and closed-p
                        (search "connection: close" (string-downcase head))))
               "second request answered, or Connection: close and closed"))))

(defun %body-text (size)
  "SIZE ASCII characters, not all the same, so the sum checks the order."
  (let ((s (make-string size)))
    (dotimes (i size s)
      (setf (char s i) (code-char (+ 97 (mod (* i 7) 26)))))))

(defun %chunked-pieces (body piece)
  "BODY as a chunked encoding in PIECE-sized chunks, last chunk included."
  (let ((crlf (%crlf)))
    (with-output-to-string (out)
      (loop for start from 0 below (length body) by piece
            for end = (min (length body) (+ start piece))
            do (format out "~X~A~A~A" (- end start) crlf (subseq body start end) crlf))
      (format out "0~A~A" crlf crlf))))

(defun %echo-exchange (port head rest)
  "Send HEAD, then REST in a second write (a body that arrives in parts).
The reply to POST /echo, with Connection: close."
  (raw-exchange port head :then-send rest :then-when (constantly t)
                          :timeout 20
                          :until (lambda (s) (search " cl=" s))))

(defun %echo-head (path &key length (type "application/octet-stream"))
  (let ((crlf (%crlf)))
    (concatenate 'string "POST " path " HTTP/1.1" crlf
                 "Host: 127.0.0.1" crlf
                 "Content-Type: " type crlf
                 "Connection: close" crlf
                 (if length
                     (format nil "Content-Length: ~D~A" length crlf)
                     (concatenate 'string "Transfer-Encoding: chunked" crlf))
                 crlf)))

(defun check-echo-body (port &key (large (* 2 1024 1024)))
  "The app reads the whole body: Content-Length, chunked in many chunks,
sent in two parts, and LARGE octets of each."
  (dolist (size (list 14 large))
    (let ((body (%body-text size)))
      ;; The first write ends at a third, and at exactly 1 MiB when the body
      ;; is larger (smart-buffer's memory limit; Woo hung there before
      ;; woo 0.12.1, #43).
      (dolist (half (if (> size 1048576) (list (floor size 3) 1048576) (list (floor size 3))))
      (rove:testing (format nil "Content-Length body, ~D octets, first write ~D" size half)
        (let ((text (%echo-exchange port
                                    (concatenate 'string
                                                 (%echo-head "/echo" :length size)
                                                 (subseq body 0 half))
                                    (subseq body half))))
          (rove:ok (eql 0 (search "HTTP/1.1 200" text)) "200")
          (rove:ok (search (echo-summary body "application/octet-stream" size) text)
                   "app read the whole body; :content-type, :content-length"))))
      (rove:testing (format nil "chunked body, ~D octets" size)
        (let* ((chunks (%chunked-pieces body 1000))
               (cut (floor (length chunks) 2))
               (text (%echo-exchange port
                                     (concatenate 'string (%echo-head "/echo")
                                                  (subseq chunks 0 cut))
                                     (subseq chunks cut)))
               (full (echo-summary body "application/octet-stream" nil))
               (expect (subseq full 0 (search " cl=" full))))
          (rove:ok (eql 0 (search "HTTP/1.1 200" text)) "200")
          (rove:ok (search expect text) "app read the whole chunked body"))))))

(defun check-utf8-body (port)
  "#71: a UTF-8 body with non-ASCII characters reaches the app intact, as
octets (/echo) and as text (/text), with and without a charset parameter."
  (let* ((codes '(10003 32 215 32 1103))      ; check mark, multiplication sign, Cyrillic ya
         (octets (encoding-protocol:encode-to-octets
                  (map 'string #'code-char codes) :encoding :utf-8))
         ;; RAW-EXCHANGE sends each character's code as one octet.
         (wire (map 'string #'code-char octets))
         (crlf (format nil "~c~c" #\return #\linefeed)))
    (flet ((post (path content-type)
             (raw-exchange port
                           (concatenate 'string "POST " path " HTTP/1.1" crlf
                                        "Host: 127.0.0.1" crlf
                                        "Connection: close" crlf
                                        "Content-Type: " content-type crlf
                                        (format nil "Content-Length: ~D" (length octets)) crlf
                                        crlf wire))))
      (rove:ok (search (echo-summary octets "application/json" (length octets))
                       (post "/echo" "application/json"))
               "octets are the bytes sent")
      (dolist (content-type '("application/json" "application/json; charset=utf-8"))
        (rove:ok (search (format nil "codes=~{~D~^,~}" codes) (post "/text" content-type))
                 (format nil "text decodes as UTF-8 (~A)" content-type))))))

(defun check-connection-close (port path)
  "The app's Connection: close is sent once and the connection closes:
a next request, sent after the reply, gets no answer."
  (multiple-value-bind (text closed-p)
      (raw-exchange port (get-request path)
                    :then-send (get-request "/ok" :close t)
                    :then-when (lambda (s) (search "bye" s)))
    (let ((head (string-downcase (subseq text 0 (or (header-end text) (length text))))))
      (rove:ok (eql 0 (search "HTTP/1.1 200" text)) (format nil "~A: 200" path))
      (rove:ok (search "bye" text) "body")
      (rove:ok (= 1 (count-of "connection:" head)) "one Connection header")
      (rove:ok (search "connection: close" head) "it says close")
      (rove:ok (= 1 (count-of "HTTP/1.1" text)) "second request not served")
      (rove:ok closed-p "server closes the connection"))))

(defun check-client-close (port)
  "#130: the server closes after its reply when the request says Connection:
close (RFC 9112 9.6), alone or in a list of tokens, whether the reply has a
length (/server) or is streamed (/ok); otherwise the connection stays open."
  (flet ((request (path connection)
           (format nil "GET ~A HTTP/1.1~AHost: 127.0.0.1~A~@[Connection: ~A~]~A~A"
                   path (%crlf) (%crlf) connection
                   (if connection (%crlf) "") (%crlf))))
    (loop for (path done) in '(("/ok" "done") ("/server" "named"))
          do (dolist (connection '("close" "x-other, Close"))
               (multiple-value-bind (text closed-p)
                   (raw-exchange port (request path connection) :timeout 4)
                 (rove:ok (search done text)
                          (format nil "~A, Connection: ~A: whole reply" path connection))
                 (rove:ok closed-p "then closed")))
             (let ((text (raw-exchange
                          port (request path nil)
                          :then-send (get-request "/close" :close t)
                          :then-when (lambda (s) (search done s)))))
               (rove:ok (= 2 (count-of "HTTP/1.1 200" text))
                        (format nil "~A: kept open without it" path))))))

(defun check-http-1.0-stream (port)
  "#138: a streamed reply to an HTTP/1.0 client is not chunked (RFC 9112 6.1):
the octets as they are, then the connection closes."
  (loop for (path body) in '(("/ok" "partial done") ("/stream-length" "abc"))
        do (multiple-value-bind (text closed-p)
               (raw-exchange port (format nil "GET ~A HTTP/1.0~A~A" path (%crlf) (%crlf))
                             :timeout 4)
             (rove:testing path
               (rove:ok (search " 200 " text) "200")
               (rove:ok (notany (lambda (line) (search "transfer-encoding" line))
                                (%head-lines text))
                        "no Transfer-Encoding")
               (rove:ok (equal body (and (header-end text) (subseq text (header-end text))))
                        (format nil "the body as it is: ~S" text))
               (rove:ok closed-p "closed")))))

(defun check-tls-end (port)
  "#137: over TLS a reply that ends the connection ends with a close_notify
(RFC 8446 6.1); one the app failed in ends without it, a truncation the client
sees."
  (dolist (path '("/ok" "/server" "/close-stream"))
    (multiple-value-bind (text closed-p failure)
        (raw-exchange port (get-request path :close t) :timeout 4 :tls t)
      (rove:testing path
        (rove:ok (eql 0 (search "HTTP/1.1 200" text)) "200")
        (rove:ok closed-p "closed")
        (rove:ok (null failure) (format nil "a clean TLS end (~A)" failure)))))
  (multiple-value-bind (text closed-p failure)
      (raw-exchange port (get-request "/late") :timeout 4 :tls t)
    (rove:testing "/late"
      (rove:ok (search "partial" text) "the part before the error")
      (rove:ok closed-p "closed")
      (rove:ok (typep failure 'io-socket:tls-ragged-eof-error)
               (format nil "no close_notify (~A)" failure)))))

;;; Request framing (#57, RFC 9112 6.3): a request whose length the server
;;; cannot tell for sure is refused with 400 and the connection is closed;
;;; the app never sees it, nor what follows on the connection.

(defun %framing-request (path headers body)
  (let ((crlf (%crlf)))
    (format nil "POST ~A HTTP/1.1~A~{~A~A~}~A~A"
            path crlf
            (loop for h in (append '("Host: 127.0.0.1") headers) append (list h crlf))
            crlf body)))

(defparameter +bad-framing+
  (let ((crlf (format nil "~c~c" #\return #\linefeed)))
    `(("Content-Length and Transfer-Encoding"
       ("Content-Length: 4" "Transfer-Encoding: chunked")
       ,(format nil "0~A~AGET /ok HTTP/1.1~AHost: 127.0.0.1~AConnection: close~A~A"
                crlf crlf crlf crlf crlf crlf))
      ("two different Content-Length values"
       ("Content-Length: 3" "Content-Length: 5") "abcde")
      ;; Refuse identical lengths consistently on both backends.
      ("the same Content-Length twice"
       ("Content-Length: 3" "Content-Length: 3") "abc")
      ("Content-Length list with different values"
       ("Content-Length: 3, 5") "abcde")
      ("negative Content-Length" ("Content-Length: -5") "")
      ("Content-Length with a sign" ("Content-Length: +3") "abc")
      ("Content-Length not a number" ("Content-Length: 3x") "abc")
      ("whitespace before the colon"
       ("Content-Length: 3" "Transfer-Encoding : chunked") "abc")))
  "(label headers body) requests every backend refuses.")

(defun check-bad-framing (port)
  "Each +BAD-FRAMING+ request to /echo: 400, nothing else served, closed."
  (loop for (label headers body) in +bad-framing+
        do (multiple-value-bind (text closed-p)
               (raw-exchange port (%framing-request "/echo" headers body) :timeout 3)
             (rove:ok (eql 0 (search "HTTP/1.1 400" text)) (format nil "~A: 400" label))
             (rove:ok (and (not (search "n=" text)) (not (search "partial" text)))
                      (format nil "~A: app not called" label))
             (rove:ok (= 1 (count-of "HTTP/1.1" text))
                      (format nil "~A: one response" label))
             (rove:ok closed-p (format nil "~A: connection closed" label)))))

(defun check-bad-chunk (port text-fn &key (logged t))
  "#162: a chunk size that is none, found while the app reads the body, is the
client's fault: 400, closed, no app error.  LOGGED: one line says so (#163).
TEXT-FN gives the new log text."
  (funcall text-fn)
  (multiple-value-bind (text closed-p)
      (raw-exchange port (%framing-request "/echo" '("Transfer-Encoding: chunked")
                                           (format nil "zz~A" (%crlf)))
                    :timeout 3)
    (rove:ok (eql 0 (search "HTTP/1.1 400" text)) (format nil "400: ~S" text))
    (rove:ok (= 1 (count-of "HTTP/1.1" text)) "one reply")
    (rove:ok closed-p "closed"))
  (let ((log (if logged
                 (wait-for-text text-fn "status=400")
                 (funcall text-fn))))
    (rove:ok (zerop (count-of "app error" log)) (format nil "no app error: ~S" log))
    (when logged
      (rove:ok (= 1 (count-of "request refused" log)) (format nil "one line: ~S" log))
      (rove:ok (search "status=400" log)))))

;;; The Server header (#111), backend-neutral: none unless the app sets one.

(defun %head-lines (text)
  "The header lines of the first reply in TEXT, lower case."
  (let ((end (or (header-end text) (length text))))
    (loop with start = 0
          for crlf = (search (format nil "~C~C" #\Return #\Newline) text
                             :start2 start :end2 end)
          while crlf
          collect (string-downcase (subseq text start crlf))
          do (setf start (+ crlf 2)))))

(defun %server-lines (text)
  (remove-if-not (lambda (line) (eql 0 (search "server:" line)))
                 (%head-lines text)))

(defun check-server-header (port)
  "No Server header on app answers, errors and refusals; the app's own one
 goes out once, as set."
  (flet ((check-none (label request)
           (let ((text (raw-exchange port request :timeout 3)))
             (rove:ok (search "HTTP/1.1" text) (format nil "~A: answered" label))
             (rove:ok (null (%server-lines text))
                      (format nil "~A: no Server header ~S" label
                              (%server-lines text))))))
    (check-none "stream 200" (get-request "/ok" :close t))
    (check-none "list 200" (get-request "/ignore-body" :close t))
    (check-none "500" (get-request "/early" :close t))
    (destructuring-bind (label headers body) (first +bad-framing+)
      (check-none (format nil "400 ~A" label)
                  (%framing-request "/echo" headers body))))
  (let ((text (raw-exchange port (get-request "/server" :close t) :timeout 3)))
    (rove:ok (equal '("server: app/1") (%server-lines text))
             (format nil "the app's Server header: ~S" (%server-lines text)))))

;;; Body shapes (#107), backend-neutral: a list of octet vectors and
;;; strings, the app's Content-Length on HEAD with an empty list body, a
;;; Content-Length given as a string of digits.

(defun %dechunk (body)
  "BODY (text after the head) without chunked framing."
  (with-output-to-string (out)
    (loop with start = 0
          for crlf = (search (format nil "~C~C" #\Return #\Newline) body
                             :start2 start)
          for size = (and crlf (parse-integer body :start start :end crlf
                                                   :radix 16 :junk-allowed t))
          while (and size (plusp size))
          do (write-string body out :start (+ crlf 2) :end (+ crlf 2 size))
             (setf start (+ crlf 2 size 2)))))

(defun %reply-body (text)
  "The body of the single reply TEXT, chunked framing removed."
  (let* ((end (header-end text))
         (body (if end (subseq text end) "")))
    (if (find "transfer-encoding: chunked" (%head-lines text) :test #'string=)
        (%dechunk body)
        body)))

(defun check-body-shapes (port)
  "#107: each body shape of the brief, the same answer on every backend."
  (let ((text (raw-exchange port (get-request "/octet-list" :close t))))
    (rove:ok (eql 0 (search "HTTP/1.1 200" text)) "octet list: 200")
    (rove:ok (equal (map 'string #'code-char #(1 2 3 97 98)) (%reply-body text))
             (format nil "octet list: the octets, then the string ~S"
                     (%reply-body text))))
  (let ((text (raw-exchange port (get-request "/head-length" :close t
                                                             :method "HEAD"))))
    (rove:ok (eql 0 (search "HTTP/1.1 200" text)) "HEAD, empty list: 200")
    (rove:ok (find "content-length: 10" (%head-lines text) :test #'string=)
             (format nil "HEAD keeps the app's Content-Length ~S" (%head-lines text)))
    (rove:ok (string= "" (%reply-body text)) "HEAD: no body"))
  (let ((text (raw-exchange port (get-request "/string-length" :close t))))
    (rove:ok (eql 0 (search "HTTP/1.1 200" text)) "string Content-Length: 200")
    (rove:ok (find "content-length: 3" (%head-lines text) :test #'string=)
             (format nil "Content-Length 3 ~S" (%head-lines text)))
    (rove:ok (equal (map 'string #'code-char #(1 2 3)) (%reply-body text))
             "string Content-Length: the octets"))
  (rove:ok (equal '(200 (:content-type "text/plain" :content-length 10) ())
                  (contract-app '(:path-info "/head-length")))
           "the app's response list is not changed"))

(defun check-head-has-no-body (port)
  "#123: HEAD gets the head only, whatever the body the app gives (RFC 9110
9.3.2): a second request on the connection finds its own status line.  A
streamed body may close the connection instead (Woo)."
  (loop for (path streamed) in '(("/server") ("/octet-list") ("/string-length")
                                 ("/file") ("/ok" t) ("/stream-length" t))
        for text = (raw-exchange port
                                 (concatenate 'string
                                              (get-request path :method "HEAD")
                                              (get-request "/server" :close t)))
        for rest = (subseq text (or (header-end text) 0))
        do (rove:ok (eql 0 (search "HTTP/1.1 200" text)) (format nil "HEAD ~A: 200" path))
           (rove:ok (or (eql 0 (search "HTTP/1.1 200" rest))
                        (and streamed (string= "" rest)))
                    (format nil "HEAD ~A: the next reply follows the head ~S" path rest)))
  (let ((text (raw-exchange port (get-request "/stream-length" :close t
                                                               :method "HEAD"))))
    (rove:ok (string= "" (subseq text (or (header-end text) 0)))
             "HEAD, streamed with a Content-Length: no body"))
  (dolist (path '("/early" "/bad-list"))
    (let ((text (raw-exchange port (get-request path :close t :method "HEAD"))))
      (rove:ok (eql 0 (search "HTTP/1.1 500" text)) (format nil "HEAD ~A: 500" path))
      (rove:ok (string= "" (subseq text (or (header-end text) 0)))
               (format nil "HEAD ~A: no body" path)))))

(defun check-file-body (port)
  "#127: a pathname body is the file's octets; a file that is not there is an
app error before the head, like any other."
  (let ((text (raw-exchange port (get-request "/file" :close t))))
    (rove:ok (eql 0 (search "HTTP/1.1 200" text)) "file: 200")
    (rove:ok (search "MIT License" (%reply-body text)) "file: its text"))
  (check-early-500 port "/missing-file")
  (let ((text (raw-exchange port (get-request "/missing-file" :close t))))
    (rove:ok (not (search "hunchentoot" (string-downcase text)))
             "missing file: no software name")))

(defun check-short-body (port)
  "#116: a streamed body shorter than its Content-Length ends the connection:
the next reply must not fill it up."
  (multiple-value-bind (text closed-p)
      (raw-exchange port (concatenate 'string (get-request "/short")
                                      (get-request "/server" :close t)))
    (rove:ok closed-p "short body: the connection closes")
    (if (find "content-length: 10" (%head-lines text) :test #'string=)
        (rove:ok (= 1 (count-of "HTTP/1.1" text)) "short body: no second reply in it")
        (rove:ok (search +last-chunk+ text) "short body: the backend frames it itself"))))

(defun check-bodyless-status (port &key zero-on-204)
  "#116: a reply without a body has no Content-Type the app did not give, and
is not chunked.  #160: a 304 or 204 has no Content-Length the app did not give,
and no body even when the app gives one.  ZERO-ON-204: Content-Length: 0 passes
on a 204 (Woo writes it itself)."
  (flet ((get-lines (path)
           (let ((text (raw-exchange port (get-request path :close t))))
             (rove:ok (string= "" (subseq text (or (header-end text) 0)))
                      (format nil "~A: no body" path))
             (values (%head-lines text) text)))
         (with-field (name lines)
           (remove-if-not (lambda (line) (eql 0 (search name line))) lines)))
    (dolist (status '(304 308 404 405 416))
      (dolist (prefix '("/status/" "/status-empty/"))
        (let ((path (format nil "~A~D" prefix status)))
          (multiple-value-bind (lines text) (get-lines path)
            (rove:ok (eql 0 (search (format nil "HTTP/1.1 ~D" status) text))
                     (format nil "~A: ~D" path status))
            (rove:ok (null (with-field "content-type:" lines))
                     (format nil "~A: no Content-Type ~S" path lines))
            (rove:ok (null (with-field "transfer-encoding:" lines))
                     (format nil "~A: not chunked" path))))))
    (dolist (path '("/status/304" "/status-empty/304" "/status-file/304" "/status-list/304"
                    "/status-file/204" "/status-list/204"))
      (rove:ok (null (remove (if (and zero-on-204 (search "204" path)) "content-length: 0" "")
                             (with-field "content-length:" (get-lines path))
                             :test #'string=))
               (format nil "~A: no Content-Length" path)))
    (rove:ok (equal '("content-length: 10") (with-field "content-length:" (get-lines "/length-304")))
             "a 304 keeps the app's Content-Length")))

(defun check-server-name (port)
  "#134: :SERVER-NAME is the name the client asked for, :SERVER-PORT the port
the server listens on, and the Host field reaches the app as sent."
  (let ((text (raw-exchange port (format nil "GET /host HTTP/1.1~AHost: Example.test:81~AConnection: close~A~A"
                                         (%crlf) (%crlf) (%crlf) (%crlf)))))
    (rove:ok (search (format nil "name=Example.test port=~D host=Example.test:81" port)
                     text)
             text)))

(defun check-odd-requests (port)
  "#116: an escape past U+10FFFF is the app's to judge, in path and query; a
method is case-sensitive (RFC 9110 9.1), so get is not GET."
  (dolist (path '("/path/%F4%90%80%80" "/path/x?q=%F4%90%80%80" "/path/%F7%BF%BF%BF"))
    (let ((text (raw-exchange port (get-request path :close t))))
      (rove:ok (eql 0 (search "HTTP/1.1 200" text)) (format nil "~A: reaches the app" path))
      (rove:ok (search "path=/path/" text) (format nil "~A: the app's body" path))))
  (let ((text (raw-exchange port (get-request "/path/%F4%8F%BF%BF" :close t))))
    (rove:ok (eql 0 (search "HTTP/1.1 200" text)) "U+10FFFF: 200"))
  (let ((text (raw-exchange port (get-request "/method" :close t :method "get"))))
    (rove:ok (eql 0 (search "HTTP/1.1 " text)) "get: an answer")
    (rove:ok (not (search "method=:GET" text)) (format nil "get is not GET: ~S" text))
    (rove:ok (not (search "hunchentoot" (string-downcase text)))
             "get: no software name"))
  (rove:ok (search "method=:GET" (raw-exchange port (get-request "/method" :close t)))
           "GET is :GET"))

(defun %stalled-put (path chunked)
  "The head of a PUT and three octets of its body; the rest never comes."
  (format nil "PUT ~A HTTP/1.1~AHost: 127.0.0.1~A~A~A~A~Aabc"
          path (%crlf) (%crlf)
          (if chunked "Transfer-Encoding: chunked" "Content-Length: 10")
          (%crlf) (%crlf) (if chunked (format nil "A~A" (%crlf)) "")))

(defun check-body-timeout (port text-fn &key tls)
  "#132: a client that stops inside a request body gets 408 (RFC 9110 15.5.9)
and the connection closes; it is no app error.  The server on PORT (TLS: over
TLS, #140, #141) has a read timeout well under 4 s.  TEXT-FN gives the new log
text."
  (funcall text-fn)
  (dolist (path '("/echo" "/own-body-error"))
    (dolist (chunked '(nil t))
      (multiple-value-bind (text closed-p failure)
          (raw-exchange port (%stalled-put path chunked) :timeout 4 :tls tls)
        (rove:testing (format nil "~A, chunked ~A" path chunked)
          (rove:ok (eql 0 (search "HTTP/1.1 408" text)) (format nil "408: ~S" text))
          (rove:ok (= 1 (count-of "HTTP/1.1" text)) "one reply")
          (rove:ok (member "connection: close" (%head-lines text) :test #'string=)
                   "it says close")
          (rove:ok closed-p "closed")
          (when tls
            (rove:ok (null failure) (format nil "with close_notify: ~A" failure)))
          (when (string= path "/own-body-error")
            (rove:ok (search "stopped sending" text) "the app's own answer"))))))
  (let ((log (funcall text-fn)))
    (rove:ok (zerop (count-of "app error" log)) (format nil "no app error: ~S" log))
    ;; #163: the two the server answered, not the two of the app.
    (rove:ok (= 2 (count-of "request refused" log) (count-of "status=408" log))
             (format nil "a line for each: ~S" log))))

(defun check-silent-tls-clients (port)
  "#140: a client that sends no ClientHello, or nothing after the handshake,
does not hold its connection past the read timeout."
  (let ((sock (usocket:socket-connect "127.0.0.1" port
                                      :element-type '(unsigned-byte 8) :timeout 10)))
    (unwind-protect
         (let ((start (get-internal-real-time)))
           ;; EOF or a reset: closed either way
           (loop until (handler-case (eq :eof (read-byte (usocket:socket-stream sock) nil :eof))
                         (error () t)))
           (rove:ok (< (- (get-internal-real-time) start)
                       (* 4 internal-time-units-per-second))
                    "no ClientHello: closed"))
      (usocket:socket-close sock)))
  (multiple-value-bind (text closed-p) (raw-exchange port "" :timeout 4 :tls t)
    (rove:ok (string= "" text) "no request: no reply")
    (rove:ok closed-p "no request: closed")))

;;; Write timeout (#153): a client that stops reading does not hold a thread.

(defun piece-app (shape pieces left)
  "An app that answers with PIECES times 64 KiB: a list body, or (SHAPE
:STREAM) one write each.  LEFT is called when the app is through with it."
  (let ((piece (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 120))
        (head '(200 (:content-type "text/plain"))))
    (lambda (env)
      (declare (ignore env))
      (if (eq shape :list)
          (append head (list (loop repeat pieces collect piece)))
          (lambda (responder)
            (let ((writer (funcall responder head)))
              (unwind-protect
                   (progn (loop repeat pieces do (funcall writer piece))
                     (funcall writer nil :close t))
                (funcall left))))))))

(defun call-with-stalled-app (serve text-fn stall &key (shape :stream))
  "SERVE, called with an app, starts a server whose write timeout is about half a
second; the reply is more than the socket buffers hold.  STALL gets the port and
a function, and calls it while its client has stopped.  The app's write ends,
the connection is closed, and it is logged as a lost client, no app error."
  (let* ((left nil)
         (server (funcall serve (piece-app shape 1024 (lambda () (setf left t))))))
    (unwind-protect
         (funcall stall (http-server-protocol:server-port server)
                  (lambda ()
                    (let ((log (wait-for-text text-fn "connection closed" 5)))
                      (when (eq shape :stream)
                        (rove:ok left "the app's write ended"))
                      (rove:ok (= 1 (count-of "connection closed" log))
                               (format nil "logged once: ~S" log))
                      (rove:ok (zerop (count-of "app error" log)) "no app error"))))
      (http-server-protocol:stop server))))

(defun %connect (port tls)
  "A connection to PORT: its stream, and a function that ends it."
  (if tls
      (let ((stream (io-socket:tls-connect "127.0.0.1" port :read-timeout 10 :verify nil)))
        (values stream (lambda () (ignore-errors (close stream :abort t)))))
      (let ((socket (usocket:socket-connect "127.0.0.1" port
                                            :element-type '(unsigned-byte 8) :timeout 10)))
        (values (usocket:socket-stream socket)
                (lambda () (ignore-errors (usocket:socket-close socket)))))))

(defun %send-get (stream)
  (write-sequence (map '(vector (unsigned-byte 8)) #'char-code (get-request "/" :close t))
                  stream)
  (finish-output stream))

(defun check-write-timeout (serve text-fn &key tls)
  "#153, HTTP/1.1.  SERVE and TEXT-FN as for CALL-WITH-STALLED-APP."
  ;; SERVE takes the write timeout as an optional second argument.
  (dolist (shape '(:stream :list))
    (rove:testing (format nil "~(~A~) body, a client that stops reading" shape)
      (call-with-stalled-app
       serve text-fn
       (lambda (port stalled)
         (multiple-value-bind (stream end) (%connect port tls)
           (unwind-protect
                (progn (%send-get stream)
                  (rove:ok (read-byte stream) "the reply starts")
                  (funcall stalled))
             (funcall end))))
       :shape shape)))
  (rove:testing "a slow client that keeps reading gets it all"
    ;; Takes longer in all than the write timeout.  2 s: a slow machine frees
    ;; the receive buffer in steps of more than half a second.
    (let* ((size (* 128 65536))
           (server (funcall serve (piece-app :list 128 (constantly nil)) 2)))
      (unwind-protect
           (multiple-value-bind (stream end)
               (%connect (http-server-protocol:server-port server) tls)
             (unwind-protect
                  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8))))
                    (%send-get stream)
                    (rove:ok (< size (loop for n = (read-sequence buffer stream)
                                           sum n
                                           while (= n (length buffer))
                                           do (sleep 0.025)))
                             "the whole reply"))
               (funcall end)))
        (http-server-protocol:stop server)))))

(defun wait-readable (socket timeout)
  "SOCKET has input within TIMEOUT seconds. USOCKET:WAIT-FOR-INPUT returns
early with nothing ready when select() gets EINTR (SBCL's GC and thread
interrupts, frequent with many server threads): wait again until the
deadline (#45)."
  (let ((deadline (+ (get-internal-real-time)
                     (round (* timeout internal-time-units-per-second)))))
    (loop
      (let ((left (float (/ (- deadline (get-internal-real-time))
                             internal-time-units-per-second) 1d0)))
        (cond ((not (plusp left)) (return nil))
              ((usocket:wait-for-input socket :timeout left :ready-only t)
               (return t)))))))

(defun status-line (socket timeout)
  "First 12 bytes of the reply on SOCKET, or NIL (reset, closed, timeout)."
  (handler-case
      (when (wait-readable socket timeout)
        (let ((stream (usocket:socket-stream socket))
              (out (make-string 12)))
          (dotimes (i 12 out)
            (let ((byte (read-byte stream nil nil)))
              (unless byte (return nil))
              (setf (char out i) (code-char byte))))))
    (error () nil)))

(defun burst (port n &key (path "/ok") (timeout 10))
  "Open N connections at once, then send one request on each.
Returns (values answered-200 failed-connects statuses)."
  (let ((sockets '())
        (failed 0))
    (unwind-protect
         (progn
           (dotimes (i n)
             (handler-case
                 (push (usocket:socket-connect "127.0.0.1" port
                                               :element-type '(unsigned-byte 8)
                                               :timeout 5)
                       sockets)
               (error () (incf failed))))
           (setf sockets (nreverse sockets))
           (let ((request (map '(vector (unsigned-byte 8)) #'char-code
                               (get-request path :close t))))
             (dolist (s sockets)
               (handler-case
                   (progn (write-sequence request (usocket:socket-stream s))
                          (finish-output (usocket:socket-stream s)))
                 (error () nil))))
           (let ((statuses (mapcar (lambda (s) (status-line s timeout)) sockets)))
             (values (count "HTTP/1.1 200" statuses :test #'equal)
                     failed
                     statuses)))
      (dolist (s sockets) (ignore-errors (usocket:socket-close s))))))

;;; The bound address (#75), backend-neutral.

(defun %s-client (port &rest options)
  "GET /close through `openssl s_client` with a client certificate.  The output."
  (flet ((pki (name)
           (uiop:native-namestring
            (asdf:system-relative-pathname "http-server-protocol"
                                           (concatenate 'string "tests/certs/" name)))))
    (with-input-from-string (in (get-request "/close"))
      (uiop:run-program (append (list "openssl" "s_client" "-connect"
                                      (format nil "127.0.0.1:~D" port)
                                      "-cert" (pki "client.crt") "-key" (pki "client.key")
                                      "-CAfile" (pki "ca.crt") "-ign_eof")
                                options)
                        :input in :output :string :error-output :output
                        :ignore-error-status t))))

(defun check-tls-session-resumption (make-backend)
  "#112: with client certificates asked for, a client that comes back with its
TLS session is served.  MAKE-BACKEND gets the client CA file."
  (if (not (ignore-errors (uiop:run-program '("openssl" "version")) t))
      (rove:skip "openssl not available")
      (flet ((pki (name)
               (asdf:system-relative-pathname "http-server-protocol"
                                              (concatenate 'string "tests/certs/" name))))
        (let ((server (http-server-protocol:serve
                       #'contract-app
                       :host "127.0.0.1" :port 0 :log (make-broadcast-stream)
                       :ssl-cert (pki "server.crt") :ssl-key (pki "server.key")
                       :backend (funcall make-backend (namestring (pki "ca.crt"))))))
          (unwind-protect
               (dolist (version '("-tls1_2" "-tls1_3"))
                 (uiop:with-temporary-file (:pathname session)
                   (let* ((port (http-server-protocol:server-port server))
                          (file (uiop:native-namestring session))
                          (first (%s-client port version "-sess_out" file))
                          (again (%s-client port version "-sess_in" file)))
                     (rove:ok (search "HTTP/1.1 200" first) (format nil "~A: first" version))
                     (rove:ok (search "HTTP/1.1 200" again) (format nil "~A: again" version))
                     (rove:ok (search "Reused, " again) (format nil "~A: resumed" version)))))
            (http-server-protocol:stop server))))))

(defun check-bound-address (serve)
  "SERVE, called with a host, starts a server there on port 0. SERVER-HOST and
SERVER-PORT are the socket's own address when it returns, as Python's
HTTPServer.server_address, and the reported port takes connections."
  (loop for (host bound) in '(("127.0.0.1" "127.0.0.1")
                              ("localhost" "127.0.0.1")
                              ("0.0.0.0" "0.0.0.0"))
        for server = (funcall serve host)
        do (unwind-protect
                (let ((port (http-server-protocol:server-port server)))
                  (rove:ok (equal bound (http-server-protocol:server-host server))
                           (format nil "~A: SERVER-HOST is ~A" host bound))
                  (when (rove:ok (plusp port)
                                 (format nil "~A: SERVER-PORT is the bound port" host))
                    (let ((socket (usocket:socket-connect "127.0.0.1" port :timeout 5)))
                      (rove:ok socket (format nil "~A: the port takes connections" host))
                      (usocket:socket-close socket))))
             (http-server-protocol:stop server))))

;;; START :BACKGROUND NIL (#125), backend-neutral.

(defun check-foreground-start (server answers-p)
  "START SERVER (stopped) with :BACKGROUND NIL blocks its thread while the
server answers (ANSWERS-P, called with the port) and returns SERVER after STOP
from this thread."
  (let* ((returned nil)
         (thread (stack-concurrency:make-thread
                  (lambda ()
                    (setf returned (http-server-protocol:start server :background nil)))
                  :name "foreground start")))
    (unwind-protect
         (progn
           (loop repeat 200 until (http-server-protocol:running-p server)
                 do (sleep 0.02))
           (sleep 0.2)
           (rove:ok (funcall answers-p (http-server-protocol:server-port server))
                    "the server answers")
           (rove:ok (null returned) "START has not returned"))
      (http-server-protocol:stop server))
    (loop repeat 250 while (stack-concurrency:thread-alive-p thread)
          do (sleep 0.02))
    (rove:ok (eq server returned) "START returns the server after STOP")
    (rove:ok (not (http-server-protocol:running-p server)))))

(defun answers-ok-p (port)
  "GET /ok on PORT answers 200 over plain HTTP/1.1."
  (eql 0 (search "HTTP/1.1 200" (raw-exchange port (get-request "/ok" :close t)))))
