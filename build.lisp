(require :asdf)

(asdf:load-asd (truename "cl-physics.asd"))
(asdf:load-system "cl-physics")

(ensure-directories-exist "build/")

(uiop:chdir "build")

(sb-ext:save-lisp-and-die
 "cl-physics"
 :toplevel #'cl-physics:main
 :executable t
 :compression t
 :save-runtime-options t)
