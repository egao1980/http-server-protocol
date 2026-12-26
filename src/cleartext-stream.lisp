(in-package #:http-server-backend-http2)

;;; A cleartext listener serves two protocols (#97): the first octets of a
;;; connection say which.  They are read, compared with the HTTP/2 client
;;; preface and given back, so the reader of the connection sees them again.

(defclass cleartext-stream (trivial-gray-streams:fundamental-binary-input-stream
                            trivial-gray-streams:fundamental-binary-output-stream)
  ((socket :initarg :socket :reader %socket)
   (stream :initarg :stream :reader %stream)
   (seen :initform '() :accessor %seen :documentation "Octets to give back first."))
  (:documentation "An accepted socket's stream with its first octets given back.
CLOSE closes the socket."))

(defun %http2-preface-p (stream)
  "True when the client starts with the HTTP/2 preface (RFC 9113 3.4).  Reads up
to the first octet that differs, so a short HTTP/1.1 request is not waited on."
  (let ((seen '()))
    (prog1 (loop for expected across http2/core:+client-preface-start+
                 for octet = (read-byte (%stream stream) nil nil)
                 when octet do (push octet seen)
                 always (eql octet expected))
      (setf (%seen stream) (nreverse seen)))))

(defmethod stream-element-type ((stream cleartext-stream))
  '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-read-byte ((stream cleartext-stream))
  (if (%seen stream)
      (pop (%seen stream))
      (read-byte (%stream stream) nil :eof)))

(defmethod trivial-gray-streams:stream-read-sequence
    ((stream cleartext-stream) sequence start end &key)
  (let ((end (or end (length sequence))))
    (loop while (and (%seen stream) (< start end))
          do (setf (elt sequence start) (pop (%seen stream)))
             (incf start))
    (if (< start end)
        (read-sequence sequence (%stream stream) :start start :end end)
        start)))

(defmethod trivial-gray-streams:stream-listen ((stream cleartext-stream))
  (or (and (%seen stream) t)
      (listen (%stream stream))))

(defmethod trivial-gray-streams:stream-write-byte ((stream cleartext-stream) octet)
  (write-byte octet (%stream stream)))

(defmethod trivial-gray-streams:stream-write-sequence
    ((stream cleartext-stream) sequence start end &key)
  (write-sequence sequence (%stream stream) :start start :end end)
  sequence)

(defmethod trivial-gray-streams:stream-finish-output ((stream cleartext-stream))
  (finish-output (%stream stream)))

(defmethod trivial-gray-streams:stream-force-output ((stream cleartext-stream))
  (force-output (%stream stream)))

(defmethod close ((stream cleartext-stream) &key abort)
  (declare (ignore abort))
  (when (open-stream-p stream)
    ;; A client that hung up first is no error here.
    (handler-case (usocket:socket-close (%socket stream))
      ((or stream-error usocket:socket-condition) () nil)))
  (call-next-method))
