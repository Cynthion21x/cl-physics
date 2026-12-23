(asdf:defsystem
 "cl-physics"
  :description "graphs n stuff"
  :author "Gabriel Hill (cynth@cynthion21x.co.uk)"
  :version "0.0.0"
  :serial t
  :pathname "src/"
  :components ((:file "package")
	       (:file "util")
	       (:file "units")
	       (:file "math")
	       (:file "tables")
	       (:file "render")
	       (:file "main")))

(asdf:defsystem
 "cl-physics-test"
 :description "Unit tests"
 :depends-on ("cl-physics")
 :serial t
 :pathname "t/"
 :components((:file "main")))
