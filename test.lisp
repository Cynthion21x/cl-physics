(require :asdf)

(asdf:load-asd (truename "cl-physics.asd"))
(asdf:load-system "cl-physics-test")

(cl-physics-test:run)
