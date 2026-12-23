(defparameter *table*
  (->> (generate-table "dat1.csv")
       
       (append-headers
	`(("Voltage"       . ,(parse-unit "kg m^2 s^-3 A^-1"))
	  ("Current"       . ,(parse-unit "A"))
	  ("Current Error" . ,(parse-unit "A"))))
       
       (insert-col
	`("Voltage Error" . ,(parse-unit "kg m^2 s^-3 A^-1"))
	(uncertainty-filler-c
	 (g-const 0.5 (col-size (find-col "Voltage" <<-))))
	<<-)
       
       (merge-uncertainty "Current" "Current Error")
       (merge-uncertainty "Voltage" "Voltage Error")
       
       (combine-cols
	"Resistance"
	'("Voltage" "Current")
	#'/
	(lambda (res v1 e1 v2 e2)
	  (* res (sqrt (+ (expt (/ e1 v1) 2)
			  (expt (/ e2 v2) 2)))))
	#'/-u)
       
       (insert-col
	`("Resistance Uncert" . ,nil)
	(uncertainty-filler-c
	 (mapcar (lambda (x y) (* (/ x y) 100))
		 (uncertainty (col-values (find-col "Resistance" <<-)))
		 (value (col-values (find-col "Resistance" <<-)))))
	<<-)

       (io (peek <<-) <<-)
       
       ))

(ask "Standard Deviation" #'stdev "Resistance Uncert" *table*)
(ask "Mean" #'mean "Resistance Uncert" *table*)
