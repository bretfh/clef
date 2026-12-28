(load (merge-pathnames "src/load.lisp" (pathname (miser-sys:getenv "MISERICORDE"))))
(load ".dagger/main.lisp")
(in-package #:clef.build)

(destructuring-bind (action lge image archive destination) (miser-sys:program-arguments)
  (dagger:with-session ()
    (let* ((source (dagger:host-directory "."
                     :include (if (equal action "check")
                                  '("keyway.asd" "src/**" "examples/travel.lisp" ".dagger/check.lisp")
                                  '("*.asd" "project.json" "src/**" "studio/**" "assets/**"))))
           (engine (dagger:host-directory lge
                     :include '("lge" "*.asd" "ocicl.csv" "ocicl/**" "native/**"
                                "src/**" "tools/**" "static/**" "client/**")))
           (inputs (list source (dagger:host-file image) engine (dagger:host-file archive))))
      (if (equal action "check")
          (write-string (apply #'check inputs))
          (dagger:export-directory (apply #'build inputs) destination)))))
