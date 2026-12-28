(asdf:load-asd (merge-pathnames "../keyway.asd" *load-truename*))

(asdf:defsystem "keyway-client"
  :description "Clef live input client"
  :depends-on (#-miser "keyway" #-miser "sb-concurrency"
               #+miser "keyway/core" #+miser "cffi" #+miser "babel"
               "lisp-graphics/ui" "lisp-graphics/app"
               "lisp-graphics/canvas" "lisp-graphics/core" "lisp-graphics/resource")
  :entry-point "keyway.studio:start"
  :serial t
  :components (#+miser (:file "devices" :pathname "../src/devices")
               #+miser (:file "wire" :pathname "../src/wire")
               #+miser (:file "miser-client")
               (:file "panel") (:file "theme") (:file "controls") (:file "layouts")
               (:file "trace") (:file "actions") (:file "listener") (:file "console") (:file "board") (:file "view"))
  :in-order-to ((asdf:test-op (asdf:test-op "keyway-client/test"))))

(asdf:defsystem "keyway-client/test"
  :depends-on ("keyway-client" "lisp-graphics/project")
  :components ((:file "test"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :keyway.studio :check-view)))
