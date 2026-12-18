(defsystem "websocket-driver-tests"
  :author "Eitaro Fukamachi"
  :license "BSD 2-Clause"
  :depends-on ("websocket-driver"
               "clack-socket"
               "flexi-streams"
               "trivial-gray-streams"
               "usocket"
               "bordeaux-threads"
               "rove")
  :components ((:module "t"
                :components
                ((:file "frame-reading")
                 (:file "handshake"))))
  :perform (test-op (o c) (symbol-call :rove :run c)))
