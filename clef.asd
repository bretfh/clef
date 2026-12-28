;; SBCL loads the remapper without graphics. LGE saves the client under the Clef name.
(asdf:defsystem "clef"
  :depends-on (#-miser "keyway" #+miser "keyway-client")
  :entry-point "clef.studio:start"
  :in-order-to ((asdf:test-op (asdf:test-op "keyway"))))
(asdf:defsystem "clef/client" :depends-on ("keyway-client")
  :in-order-to ((asdf:test-op (asdf:test-op "keyway-client"))))
