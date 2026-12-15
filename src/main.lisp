(in-package :cl-physics)

(defun main ()
  (format t "Hello, world!"))

(render-table-text
 (->> (generate-table "sample_data/dat1.csv")
      (append-headers
       `(("Voltage" . ,(parse-unit "kg m^2 s^-3 A^-1"))
	 ("Current" . ,(parse-unit "A"))
	 ("Current Error" . ,(parse-unit "A"))))
      (insert-col
       `("Voltage Error" . ,(parse-unit "kg m^2 s^-3 A^-1"))
       (g-const 0.5 (col-size (find-col "Voltage" <<-))) <<-)
      (combine-cols
       '("Resistance" "Resistance Error")
       '("Voltage" "Current")
       '("Voltage Error" "Current Error")
       #'/
       (lambda (res v1 e1 v2 e2)
	 (* res (sqrt (+ (expt (/ e1 v1) 2)
			 (expt (/ e2 v2) 2)))))
       #'div-unit)))
