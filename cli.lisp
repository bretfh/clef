(require :asdf)
(asdf:load-asd (merge-pathnames "keyway.asd" *load-truename*))
(asdf:load-system :keyway)
(keyway:main)
