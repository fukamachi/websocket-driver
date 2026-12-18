;; In-process tests for the opening handshake of the client.
(defpackage #:websocket-driver-tests/handshake
  (:use #:cl #:rove))
(in-package #:websocket-driver-tests/handshake)

(defun closed-by-peer-p (socket)
  "Read SOCKET until the peer closes it. Return nil if it is still open after 10 seconds of silence."
  (handler-case (loop while (usocket:wait-for-input socket :timeout 10 :ready-only t)
                      unless (read-byte (usocket:socket-stream socket) nil nil)
                        do (return t))
    (stream-error () t)))

(defun call-with-server (response function)
  "Call FUNCTION with the URL of a server that sends RESPONSE.
Return whether the client closed the connection."
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :element-type '(unsigned-byte 8)))
         (server (bt2:make-thread
                  (lambda ()
                    (let ((socket (usocket:socket-accept listener)))
                      (write-sequence response (usocket:socket-stream socket))
                      (force-output (usocket:socket-stream socket))
                      socket)))))
    (unwind-protect
         (progn
           (funcall function (format nil "ws://127.0.0.1:~D/" (usocket:get-local-port listener)))
           (let ((socket (bt2:join-thread server)))
             (unwind-protect (closed-by-peer-p socket)
               (usocket:socket-close socket))))
      (usocket:socket-close listener))))

(deftest rejected-handshake
  (dolist (response (list (make-array 65537 :element-type '(unsigned-byte 8) :initial-element 65)
                          (babel:string-to-octets
                           (format nil "HTTP/1.1 404 Not Found~C~C~:*~:*~C~C"
                                   #\Return #\Newline))))
    (ok (call-with-server response
                          (lambda (url)
                            (ok (signals (wsd:start-connection (wsd:make-client url))))))
        "The client closes the connection")))
