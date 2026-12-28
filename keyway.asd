(asdf:defsystem "keyway/core"
  :description "Portable keymaps and a deterministic input engine"
  :serial t
  :components ((:file "src/keys") (:file "src/notation") (:file "src/maps") (:file "src/engine") (:file "src/shortcuts") (:file "src/dispatch")))

(asdf:defsystem "keyway"
  :description "A live, programmable keyboard in Common Lisp"
  :version "0.1.0"
  :depends-on ("keyway/core" "sb-posix" "sb-bsd-sockets")
  :serial t
  :components ((:file "src/focus-linux" :if-feature :linux)
               (:file "src/focus-macos" :if-feature :darwin)
               (:file "src/runtime")
               (:file "src/driverkit")
               (:file "src/devices")
               (:file "src/linux" :if-feature :linux)
               (:file "src/macos" :if-feature :darwin)
               (:file "src/hid-macos" :if-feature :darwin)
               (:file "src/wire")
               (:file "src/control")
               (:file "src/service")
               (:file "src/cli"))
  :in-order-to ((asdf:test-op (asdf:test-op "keyway/tests"))))

(asdf:defsystem "keyway/tests"
  :depends-on ("keyway")
  :serial t
  :components ((:file "tests/suite") (:file "tests/shortcuts") (:file "tests/dispatch") (:file "tests/driverkit") (:file "tests/linux" :if-feature :linux))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :keyway.tests :run)
             (uiop:symbol-call :keyway.tests :test-dispatch)
             (uiop:symbol-call :keyway.tests :test-shortcuts)
             (uiop:symbol-call :keyway.tests :test-hid)
             (uiop:symbol-call :keyway.tests :stress-dispatch)
             #+linux (uiop:symbol-call :keyway.tests :test-linux-loop)))

(asdf:defsystem "keyway/studio"
  :depends-on ("keyway-client"))
