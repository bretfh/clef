;; Compatibility across saved images and existing keyway-user configurations.
(asdf:defsystem "clef" :depends-on ("keyway")
  :in-order-to ((asdf:test-op (asdf:test-op "keyway"))))
(asdf:defsystem "clef/client" :depends-on ("keyway-client")
  :in-order-to ((asdf:test-op (asdf:test-op "keyway-client"))))
