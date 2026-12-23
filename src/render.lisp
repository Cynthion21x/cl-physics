(in-package :cl-physics)

(defun peek (table)
  (format t "~{~A~%~}" (render-table-text table)))

(defun render-table-text (table &optional latex)
  (let* ((rows (transpose table))
         (header (first rows))
         (data (rest rows))
         (header-strings (render-header-text header))
         (data-strings (render-row-text data))
         (widths
           (loop for col from 0 below (length header)
                 collect
                 (apply #'max
                        (mapcar (lambda (row)
                                  (length (nth col row)))
                                (append header-strings data-strings))))))
    (labels ((render-padded-row (row)
               (format nil "|~{ ~A |~}"
                       (loop for cell in row
                             for width in widths
                             collect (pad-cell cell width))))
             (render-separator ()
               (format nil "|~{ ~A |~}"
                       (mapcar (lambda (width)
                                 (make-string width :initial-element #\-))
                               widths))))
      (append
       (mapcar #'render-padded-row header-strings)
       (list (render-separator))
       (mapcar #'render-padded-row data-strings)))))

(defun pad-cell (string width)
  (format nil "~vA" width string))

(defun join-cells (cells)
  (format nil "|~{ ~A |~}" cells))

(defun render-header-text (header)
  (list (mapcar #'car header)
	(loop for (nil . unit) in header
	      collect
	      (if (null unit)
		  (format nil "")
		  (format nil "/ ~A"
			  (render-unit-text unit))))))

(defun render-row-text (data)
  (mapcar (lambda (row)
	    (mapcar (lambda (value)
		      (render-value value))
		    row))
	  data))

(defun format-to-place (x place)
  (if (minusp place)
      (format nil "~,vF" (- place) x)
      (let ((step (expt 10 place)))
        (format nil "~D" (* step (round x step))))))

(defun render-value (value &optional latex)
  (destructuring-bind (x . err) value
    (if (zerop err)
        (format nil (if latex "$~,2F$" "~,2F") x)
        (let* ((unc (round-to-sf err 2))
               (place (1- (floor (+ (log (abs unc) 10) 1d-6)))))
          (format nil
                  (if latex "$~A \\pm ~A$" "~A +/- ~A")
                  (format-to-place x place)
                  (format-to-place unc place))))))

(defun render-unit-text (unit &optional latex)
  (format nil
          (if latex "$\\mathrm{~{~A~^\\,~}}$" "~{~A~^ ~}")
          (loop for (key . power) in unit
                collect (if (= power 1)
                            (unit-symbol key)
                            (format nil (if latex "~A^{~D}" "~A^~D")
                                    (unit-symbol key)
                                    power)))))

(defun join-cells-latex (cells)
  (format nil "~{~A~^ & ~} \\\\" cells))

(defun render-header-latex (header)
  (join-cells-latex
   (loop for (name . unit) in header
         collect (if unit
                     (format nil "~A / ~A" name (render-unit-text unit t))
                     (format nil "~A" name)))))

(defun render-row-latex (row)
  (join-cells-latex
   (loop for value in row
         collect (render-value value t))))

(defun render-table-latex (table)
  (destructuring-bind (header . data) (transpose table)
    (append
     (list (format nil "\\begin{tabular}{|~{~*c|~}}" header)
           "\\hline"
           (render-header-latex header)
           "\\hline")
     (mapcar #'render-row-latex data)
     (list "\\hline"
           "\\end{tabular}"))))

(defun peek-latex (table)
  (format t "~{~A~%~}" (render-table-latex table)))


