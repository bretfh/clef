(require :asdf)
(asdf:load-system "keyway-client")
(in-package #:keyway-user)
(format t "~&Use (setf *live* (start-session ...)) then (keyway.studio:start *live*).~%")
