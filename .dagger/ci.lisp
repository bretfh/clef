;; Run with the same SDK, runtime and LGE dependencies as Studio's own CI.
(load (merge-pathnames "src/load.lisp" (pathname (miser-sys:getenv "MISERICORDE"))))
(defparameter *lge* (first (miser-sys:program-arguments)))
(load (merge-pathnames ".dagger/main.lisp" (pathname *lge*)))
(load ".dagger/main.lisp")

(dagger:with-session ()
  (let ((engine (dagger:host-directory *lge*
                  :include '("lge" "*.asd" "ocicl.csv" "native/**" "src/**"
                             "tools/**" "static/**" "client/**")))
        (source (dagger:host-directory "."
                  :include '("*.asd" "project.json" "src/**" "studio/**" "assets/**"
                             "tests/**" "examples/**" "tools/test-client" ".dagger/check.lisp")))
        (runtime (dagger:host-directory (second (miser-sys:program-arguments))
                   :include '("miser" "modules/asdf.tape"))))
    (write-string (clef.build::ci source (lge-workflow::environment engine) engine runtime))))
