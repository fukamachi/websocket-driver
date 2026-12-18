;; In-process tests for reading frames from a blocking socket.
(defpackage #:websocket-driver-tests/frame-reading
  (:use #:cl #:rove)
  (:local-nicknames (#:gray #:trivial-gray-streams)))
(in-package #:websocket-driver-tests/frame-reading)

(defclass memory-socket ()
  ((stream :initarg :stream :reader clack.socket:socket-stream)
   (sent :initform (flexi-streams:make-in-memory-output-stream) :reader sent)
   (read-callback :accessor clack.socket:read-callback)))

(defmethod clack.socket:socket-async-p ((socket memory-socket)) nil)
(defmethod clack.socket:close-socket ((socket memory-socket))
  (close (clack.socket:socket-stream socket)))
(defmethod clack.socket:write-sequence-to-socket ((socket memory-socket) data &key callback)
  (write-sequence data (sent socket))
  (when callback (funcall callback)))

(defclass idle-stream (gray:fundamental-binary-input-stream)
  ((timeouts :initarg :timeouts :accessor timeouts)
   (bytes :initarg :bytes :reader bytes)))

(defmethod gray:stream-read-sequence ((stream idle-stream) sequence start end &key)
  (when (plusp (timeouts stream))
    (decf (timeouts stream))
    (error 'sb-sys:io-timeout :stream stream :direction :input :seconds 20))
  (read-sequence sequence (bytes stream) :start start :end end))

(defun octets (&rest bytes)
  (coerce bytes '(simple-array (unsigned-byte 8) (*))))

(defun byte-stream (&rest bytes)
  (flexi-streams:make-in-memory-input-stream (apply #'octets bytes)))

(defun handshake-headers ()
  (let ((headers (make-hash-table :test 'equal)))
    (setf (gethash "sec-websocket-version" headers) "13"
          (gethash "sec-websocket-key" headers) "dGhlIHNhbXBsZSBub25jZQ==")
    headers))

(defun serve (stream)
  "Run a server connection on STREAM to its end. Return the messages, the errors and the sent bytes."
  (let* ((socket (make-instance 'memory-socket :stream stream))
         (server (make-instance 'websocket-driver.ws.server:server
                                :socket socket
                                :headers (handshake-headers)))
         (messages '())
         (errors '()))
    (wsd:on :message server (lambda (message) (push message messages)))
    (wsd:on :error server (lambda (reason) (push reason errors)))
    (wsd:start-connection server)
    (values (reverse messages)
            (reverse errors)
            (flexi-streams:get-output-stream-sequence (sent socket)))))

(deftest oversized-frame
  (multiple-value-bind (messages errors sent)
      (serve (byte-stream #x82 #xff #x7f #xff #xff #xff #xff #xff #xff #xff))
    (ok (null messages))
    (ok (= 1 (length errors)))
    (ok (search (octets 3 #xf1) sent) "A close frame with the status 1009 is sent")))

(deftest truncated-frame
  (dolist (bytes '((#x82)
                   (#x82 #xfe 1)
                   (#x82 #xff 0 0 0)
                   (#x81 #x85 0 0)
                   (#x81 #x85 0 0 0 0 72 105)))
    (ok (null (serve (apply #'byte-stream bytes)))
        (format nil "~S gives no message" bytes))))

#+sbcl
(deftest idle-connection
  (ok (equal '("Hi")
             (serve (make-instance 'idle-stream
                                   :timeouts 100
                                   :bytes (byte-stream #x81 #x82 0 0 0 0 72 105))))))
