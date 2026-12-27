(in-package #:http-server-protocol)

;;; Request body reader (#12). Every backend gives the app :RAW-BODY (a
;;; binary input stream ending with the body) and :CONTENT-LENGTH (NIL when
;;; chunked); see README "Request body". These read it once, with a limit.

(defvar *max-request-body-bytes* (* 8 1024 1024)
  "Default :MAX-BYTES of REQUEST-BODY-OCTETS / REQUEST-BODY-TEXT (8 MiB).
NIL: no limit.")

(defconstant +body-buffer-size+ 8192)

(defun %octet-vector (&optional (length 0))
  (make-array length :element-type '(unsigned-byte 8)))

(defun %too-large (limit length)
  (error 'request-body-too-large :limit limit :length length))

(defun %check-declared-length (length max-bytes)
  (when (and length max-bytes (> length max-bytes))
    (%too-large max-bytes length)))

(defun %read-known-length (stream length)
  "Exactly LENGTH octets of STREAM; REQUEST-BODY-INCOMPLETE when it ends first."
  (let* ((out (%octet-vector length))
         (got (read-sequence out stream)))
    (if (= got length)
        out
        (error 'request-body-incomplete :length length :received got))))

(defun %read-to-end (stream max-bytes element-type)
  "STREAM up to end of file, at most MAX-BYTES elements (NIL: no limit)."
  (let ((chunks '())
        (total 0)
        (buffer (make-array +body-buffer-size+ :element-type element-type)))
    (loop
      (let* ((want (if max-bytes
                       (min +body-buffer-size+ (- (1+ max-bytes) total))
                       +body-buffer-size+))
             (got (read-sequence buffer stream :end want)))
        (when (zerop got) (return))
        (push (subseq buffer 0 got) chunks)
        (incf total got)
        (when (and max-bytes (> total max-bytes))
          (%too-large max-bytes nil))))
    (let ((out (make-array total :element-type element-type))
          (start 0))
      (dolist (chunk (nreverse chunks) out)
        (replace out chunk :start1 start)
        (incf start (length chunk))))))

(defun %character-stream-p (stream)
  (subtypep (stream-element-type stream) 'character))

(defun request-header (env name)
  "The value of request header NAME (any case) in Clack ENV, or NIL (0.15.0).
Every backend's :HEADERS is an EQUAL hash table with lowercase names; an alist,
names in any case, is taken from hand-built envs."
  (let ((headers (getf env :headers)))
    (if (hash-table-p headers)
        (values (gethash (string-downcase name) headers))
        (cdr (assoc name headers :test #'string-equal)))))

(defun request-baggage (env)
  "The W3C baggage of Clack ENV's request as entries (KEY VALUE PROPERTY...).  It is
what the client claims: the server uses it for nothing, whatever
SERVER-TRUST-TRACE-CONTEXT says.  Check it before you rely on it or pass it on."
  (nth-value 1 (stack-telemetry:extract-trace-context (getf env :headers))))

(defun request-peer-closed-p (env)
  "Has the client of Clack ENV's request closed its connection while the app
works (0.16.0, #147)?  → true or NIL; the second value is NIL when the backend
cannot tell.  Never blocks and loses no octet of a next request.  Any thread may
ask, but not while another one reads the request body: read that first.  A client
that only stopped sending (a half close) counts as gone, as in Go's net/http.
After the reply the answer is NIL."
  (let ((ask (getf env :http-server-protocol.peer-closed-p)))
    (if ask
        (values (and (funcall ask) t) t)
        (values nil nil))))

(defun %content-length (env)
  (let ((length (getf env :content-length)))
    (and (typep length '(integer 0)) length)))

;;; Media type check (#64)

(defun %request-media-type (env)
  "ENV's :CONTENT-TYPE as a mime-protocol MEDIA-TYPE; NIL when absent, empty,
not a string or unparsable."
  (let ((content-type (getf env :content-type)))
    (when (and (stringp content-type) (plusp (length content-type)))
      (handler-case (mime-protocol:parse-media-type content-type)
        (mime-protocol:mime-parse-error () nil)))))

(defun request-media-type-p (env pattern)
  "True when ENV's :CONTENT-TYPE parses and matches PATTERN, a media type
pattern (MIME-PROTOCOL:MEDIA-TYPE-MATCH-P): type/subtype case-insensitive,
request parameters ignored, PATTERN's parameters must match, type/* and */*
wildcards, no +json suffix matching. NIL when :CONTENT-TYPE is absent, empty
or unparsable. When :CONTENT-TYPE parses, an unparsable PATTERN signals
MIME-PROTOCOL:MIME-PARSE-ERROR. Does not read the body."
  (let ((media-type (%request-media-type env)))
    (and media-type (mime-protocol:media-type-match-p media-type pattern) t)))

(defun %require-media-type (env pattern)
  "Signal REQUEST-BODY-UNSUPPORTED-MEDIA-TYPE unless PATTERN is NIL or ENV's
:CONTENT-TYPE matches it; CONTINUE returns and the caller reads on."
  (unless (or (null pattern) (request-media-type-p env pattern))
    (restart-case
        (error 'request-body-unsupported-media-type
               :expected pattern :content-type (getf env :content-type))
      (continue ()
        :report "Read the request body anyway."
        nil))))

(defun %raw-body-value (env max-bytes)
  "The body of ENV as read from :RAW-BODY: octets, or a string when the
raw body is a string or a character stream (test envs)."
  (let ((raw (getf env :raw-body))
        (length (%content-length env)))
    (etypecase raw
      (null (%octet-vector))
      (string
       (%check-declared-length (length raw) max-bytes)
       raw)
      ((vector (unsigned-byte 8))
       (%check-declared-length (length raw) max-bytes)
       (coerce raw '(simple-array (unsigned-byte 8) (*))))
      (stream
       (cond
         ((%character-stream-p raw)
          (%read-to-end raw max-bytes 'character))
         (length
          (%check-declared-length length max-bytes)
          (%read-known-length raw length))
         (t (%read-to-end raw max-bytes '(unsigned-byte 8))))))))

(defun request-body-octets (env &key (max-bytes *max-request-body-bytes*)
                                  require-type)
  "The request body of Clack ENV as a simple octet vector.
Reads :CONTENT-LENGTH octets of :RAW-BODY when the length is known, else up
to the end of the stream (chunked). NIL :RAW-BODY → empty vector. A string or
octet vector :RAW-BODY (test envs) is taken as is (a string as UTF-8).
MAX-BYTES (default *MAX-REQUEST-BODY-BYTES*, NIL = no limit): a known length
past it signals REQUEST-BODY-TOO-LARGE before reading; otherwise reading
stops at MAX-BYTES + 1 octets and signals it. A body shorter than
:CONTENT-LENGTH signals REQUEST-BODY-INCOMPLETE. REQUIRE-TYPE (a media type
pattern, NIL = no check): a :CONTENT-TYPE that does not match it
(REQUEST-MEDIA-TYPE-P) signals REQUEST-BODY-UNSUPPORTED-MEDIA-TYPE (415)
before anything is read; CONTINUE reads the body anyway. Read the body once:
the stream is consumed."
  (%require-media-type env require-type)
  (let ((value (%raw-body-value env max-bytes)))
    (if (stringp value)
        (let ((octets (encoding-protocol:encode-to-octets value :encoding :utf-8)))
          (%check-declared-length (length octets) max-bytes)
          (coerce octets '(simple-array (unsigned-byte 8) (*))))
        value)))

(defun request-charset (env)
  "The charset parameter of ENV's :CONTENT-TYPE as an encoding-protocol
keyword (NORMALIZE-ENCODING), or NIL when there is none or the media type
does not parse."
  (let ((content-type (getf env :content-type)))
    (when (and (stringp content-type) (plusp (length content-type)))
      (let ((charset (handler-case
                         (mime-protocol:media-type-charset
                          (mime-protocol:parse-media-type content-type))
                       (mime-protocol:mime-parse-error () nil))))
        (when (and (stringp charset) (plusp (length charset)))
          (handler-case (values (encoding-protocol:normalize-encoding charset))
            (encoding-protocol:encoding-unknown-encoding (c)
              (error 'request-body-unknown-charset :charset charset :cause c))))))))

(defun %decode-body (octets encoding)
  (restart-case
      (handler-case (encoding-protocol:decode-octets octets :encoding encoding)
        (encoding-protocol:encoding-unknown-encoding (c)
          (error 'request-body-unknown-charset :charset encoding :cause c))
        (encoding-protocol:encoding-error (c)
          (error 'request-body-decode-error :charset encoding :cause c)))
    (use-value (text)
      :report "Use another string as the request body"
      :interactive (lambda ()
                     (format *query-io* "Body text: ")
                     (force-output *query-io*)
                     (list (read-line *query-io*)))
      text)))

(defun request-body-text (env &key (max-bytes *max-request-body-bytes*)
                                encoding (default-encoding :utf-8)
                                require-type)
  "The request body of Clack ENV as a string, read as REQUEST-BODY-OCTETS
does (same MAX-BYTES, REQUIRE-TYPE, conditions). Decoded with ENCODING, else
the :CONTENT-TYPE charset (REQUEST-CHARSET), else DEFAULT-ENCODING (UTF-8),
via encoding-protocol. Bad input signals REQUEST-BODY-DECODE-ERROR (400), an
unknown charset REQUEST-BODY-UNKNOWN-CHARSET (415); both offer USE-VALUE
(a string to use as the body). A string :RAW-BODY is returned as is."
  (%require-media-type env require-type)
  (let ((value (%raw-body-value env max-bytes)))
    (if (stringp value)
        value
        (%decode-body value (or encoding (request-charset env) default-encoding)))))

(defun request-body-error-response (condition)
  "Clack response for a REQUEST-BODY-ERROR: its status, plain text."
  (list (request-body-error-status condition)
        '(:content-type "text/plain; charset=utf-8")
        (list (princ-to-string condition))))

;;; :RAW-BODY over a connection (#132), for backends.  A read error there is the
;;; client's, not the app's; only the backend knows its stream's conditions.

(defclass request-body-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((source :initarg :source :reader %source)
   (on-error :initarg :on-error :reader %on-error))
  (:documentation "See MAKE-REQUEST-BODY-STREAM."))

(defun make-request-body-stream (source on-error)
  "A binary input stream for :RAW-BODY that reads SOURCE.  ON-ERROR is called
with an error a read of SOURCE signals: it signals another one in its place
(REQUEST-BODY-TIMEOUT) or returns, and the app sees the error as it is.
Closing the stream leaves SOURCE open."
  (make-instance 'request-body-stream :source source :on-error on-error))

(defmethod stream-element-type ((stream request-body-stream))
  '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-read-byte ((stream request-body-stream))
  (handler-bind ((error (%on-error stream)))
    (read-byte (%source stream) nil :eof)))

(defmethod trivial-gray-streams:stream-read-sequence
    ((stream request-body-stream) sequence start end &key)
  (handler-bind ((error (%on-error stream)))
    (read-sequence sequence (%source stream)
                   :start start :end (or end (length sequence)))))

(defmethod trivial-gray-streams:stream-listen ((stream request-body-stream))
  (listen (%source stream)))

;;; Response body (#123, #127), for backends.

(defun response-body-length (body)
  "The octets a Clack response BODY takes: a list of strings (UTF-8) and octet
vectors, one string or octet vector, or the pathname of a file.  A chunk of
another type is a TYPE-ERROR; a file that cannot be read is the FILE-ERROR of
OPEN.  A backend calls it before the head: HEAD announces this length and
sends no body, and a missing file is an app error while a 500 is possible."
  (flet ((chunk-length (chunk)
           (etypecase chunk
             (string (length (encoding-protocol:encode-to-octets chunk :encoding :utf-8)))
             ((vector (unsigned-byte 8)) (length chunk)))))
    (etypecase body
      (list (reduce #'+ body :key #'chunk-length))
      (vector (chunk-length body))
      (pathname (with-open-file (in body :element-type '(unsigned-byte 8))
                  (file-length in))))))

(defun connection-close-p (value)
  "True when VALUE, a Connection field value or NIL, lists the token close (RFC
9110 7.6.1: comma separated, any case).  For backends, on the request's field
and on the app's."
  (and (stringp value)
       (loop for start = 0 then (1+ end)
             for end = (or (position #\, value :start start) (length value))
             thereis (string-equal "close"
                                   (string-trim '(#\Space #\Tab)
                                                (subseq value start end)))
             while (< end (length value)))))
