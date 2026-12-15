(in-package :cl-physics)

(defun format-unit-str (unit)
  (if
   (null unit) ""
   (format nil "~{~a~^ ~}"
	   (loop for (sym . exp)
		   in unit unless (zerop exp)
		 collect
		 (if (= exp 1)
		     (string-downcase (symbol-name sym))
		     (format nil "~a^~d"
			     (string-downcase (symbol-name sym))
			     exp))))))

(defun trim-zeros (s)
  (if (find #\. s)
      (let ((end (length s)))
        (loop while (and (> end 1) (char= (char s (1- end)) #\0))
              do (decf end))
        (when (char= (char s (1- end)) #\.)
          (incf end))
        (subseq s 0 end))
      s))

(defun format-cell (v digits)
  (cond ((integerp v) (format nil "~d" v))
        ((rationalp v) (format-cell (coerce v 'double-float) digits))
        ((floatp v)
         (let ((a (abs v)))
           (cond ((zerop v) "0.0")
                 ((or (< a 1d-3) (>= a 1d6))
                  (format nil "~,v,2,,,,'eE" digits v))
                 (t (trim-zeros (format nil "~,vF" digits v))))))
        (t (princ-to-string v))))

(defun fit (s width)
  (if (> (length s) width)
      (concatenate 'string (subseq s 0 (1- width)) "~")
      s))

(defun plain-float-p (v)
  (and (realp v)
       (or (zerop v) (<= 1d-3 (abs v) 1d6))))

(defun decimals-needed (v digits)
  (let* ((s (trim-zeros
	     (format nil "~,vF" digits (coerce v 'double-float))))
         (dot (position #\. s)))
    (if dot (- (length s) dot 1) 0)))

(defun format-column (vals digits)
  (if (every #'plain-float-p vals)
      (let ((d (reduce #'max vals
                       :key (lambda (v) (decimals-needed v digits))
                       :initial-value 0)))
        (mapcar
	 (lambda (v) (format nil "~,vF" d (coerce v 'double-float)))
	 vals))
      (mapcar (lambda (v) (format-cell v digits)) vals)))

(defun render-table-text
    (table &key (stream t) (digits 4) (max-width 18)
	     (reverse-columns t) (reverse-rows t))
  (let* ((table (if reverse-columns (reverse table) table))
         (names (mapcar
		 (lambda (col)
		   (princ-to-string (caar col)))
		 table))
         (units (mapcar
		 (lambda (col)
		   (format-unit-str (cdar col)))
		 table))
	 (data-cols (mapcar (lambda (col)
			      (format-column (cdr col) digits))
			    table))
         (rows (apply #'mapcar #'list data-cols))
         (rows (if reverse-rows (reverse rows) rows))
         (widths
	   (loop for name in names
		 for unit in units
		 for col in data-cols
		 collect
		 (min max-width
		      (reduce #'max (mapcar #'length col)
			      :initial-value
			      (max (length name) (length unit)))))))
    (flet ((line (cells)
             (format stream "| ~{~a~^ | ~} |~%"
                     (mapcar
		      (lambda (c w)
			(format nil "~v@a" w (fit c w)))
		      cells widths))))
      (line names)
      (line units)
      (format stream "|-~{~a~^-|-~}-|~%"
              (mapcar
	       (lambda (w)
		 (make-string w :initial-element #\-))
	       widths))
      (dolist (row rows)
        (line row)))))


(defun latex-escape (s)
  "Escape characters that are special in LaTeX text."
  (with-output-to-string (out)
    (loop for c across s
          do (when (find c "_%&#$")
               (write-char #\\ out))
             (write-char c out))))

(defun latex-unit (unit)
  (if
   (null unit)
   ""
   (format nil "$\\mathrm{~{~a~^\\,~}}$"
	   (loop for (sym . exp)
		   in unit unless (zerop exp)
		 collect
		 (let
		     ((name
			(or (cdr (assoc sym +unit-names+)
			    (string-downcase (symbol-name sym)))))
		   (if (= exp 1)
		       name
		       (format nil "~a^{~d}" name exp)))))))

(defun latex-number (s)
  (let ((e (position #\e s)))
    (if e
        (format nil "~a \\times 10^{~d}"
                (subseq s 0 e)
                (parse-integer s :start (1+ e)))
        s)))

(defun latex-column (vals digits)
  (mapcar (lambda (v s)
            (if (realp v)
                (format nil "$~a$" (latex-number s))
                (latex-escape s)))
          vals
          (format-column vals digits)))

(defun render-table-latex
    (table &key (stream t) (digits 4)
             (reverse-columns t) (reverse-rows t)
             caption label)
  (let* ((table (if reverse-columns (reverse table) table))
         (names (mapcar (lambda (col) (latex-escape (princ-to-string (caar col))))
                        table))
         (units (mapcar (lambda (col) (latex-unit (cdar col))) table))
         (data-cols (mapcar (lambda (col) (latex-column (cdr col) digits))
                            table))
         (rows (apply #'mapcar #'list data-cols))
         (rows (if reverse-rows (reverse rows) rows)))
    (flet ((line (cells)
             (format stream "  ~{~a~^ & ~} \\\\~%" cells)))
      (format stream "\\begin{table}[ht]~%\\centering~%")
      (when caption (format stream "\\caption{~a}~%" caption))
      (when label   (format stream "\\label{~a}~%" label))
      (format stream "\\begin{tabular}{~a}~%\\toprule~%"
              (make-string (length names) :initial-element #\r))
      (line names)
      (line units)
      (format stream "\\midrule~%")
      (dolist (row rows)
        (line row))
      (format stream "\\bottomrule~%\\end{tabular}~%\\end{table}~%"))))
