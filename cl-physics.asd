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
	       (:file "tables")
	       (:file "main")))
