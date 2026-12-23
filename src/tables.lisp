(in-package :cl-physics)

;;; Parsing

(defun read-lines-recursive (stream acc)
  (let ((line (read-line stream nil nil)))
    (if (null line)
        (nreverse acc)
        (read-lines-recursive stream (cons line acc)))))

(defun read-csv (file)
  (with-open-file (stream file)
    (mapcar #'parse-row (read-lines-recursive stream nil))))
    
(defun parse-row (string)
  (mapcar #'(lambda (x)
	      (read-from-string x))
	      (seperate-char string #\,)))

(defun collect-first (n)
  (cons
   (mapcar #'car n)
   (mapcar #'cdr n)))

(defun transpose (n)
  (let ((x (collect-first n)))
    (cond ((null (car (car n))) nil)
          (t (cons (car x) (transpose (cdr x)))))))

(defun strip-head (table)
  (cond ((symbolp (car (car table))) (cdr table))
	(t table)))

(defun uncertainty-filler-t (table)
  (mapcar #'(lambda (x) (uncertainty-filler-c x)) table))

(defun uncertainty-filler-c (col)
  (mapcar #'(lambda (x) (cons x 0)) col))

(defun generate-table (file)
  (uncertainty-filler-t
	  (transpose
	   (strip-head
	    (read-csv file)))))

;;; Management

(defun zip (xs ys)
  (mapcar #'cons xs ys))

(defun uncertainty (col)
  (mapcar #'cdr col))

(defun value (col)
  (mapcar #'car col))

(defun append-headers (headers table)
  (zip headers table))

(defun find-col (name table)
  (find name table :key #'col-name :test #'string=))

(defun col-name (col)
  (caar col))

(defun col-unit (col)
  (cdr (car col)))

(defun col-values (col)
  (cdr col))

(defun combine-cols (out in fn fn-err fn-unit table)
  (let* ((cols (mapcar (lambda (name) (find-col name table)) in))
         (units (mapcar #'col-unit cols))
         (cells (mapcar #'col-values cols))
         (uncertainties (mapcar #'uncertainty cells))
         (numbers (mapcar #'value cells))
         (new-unit (apply fn-unit units))
         (new-values (apply #'mapcar fn numbers))
         (new-uncert (apply #'mapcar fn-err new-values
			    (mapcan #'list
				    numbers uncertainties)))
	 (new-header (cons out new-unit))
	 (new-col (cons new-header (zip new-values new-uncert))))
  (cons new-col table)))

(defun insert-col (header list table)
  (cons
   (cons header list)
   table))

(defun remove-col (name table)
  (remove-if
   (lambda (x)
     (equal name (col-name x)))
   table))

(defun merge-uncertainty (col1 col2 table)
  (let* ((c1 (find-col col1 table))
         (c2 (find-col col2 table))
         (merged
	   (cons
	    (car c1)
	    (mapcar (lambda (x y) (cons (car x) (car y)))
		    (cdr c1) (cdr c2)))))
    (cons
     merged
     (remove-col col2 (remove-col col1 table)))))

(defun col-size (col)
  (length (col-values col)))

;;; Generators

(defun g-linear (start step count)
  (cond ((= count 0) nil)
	(t (cons
	    start
	    (g-linear (+ start step) step (1- count))))))

(defun g-const (num count)
  (make-list count :initial-element num))

(defun g-fun (start count step-func)
  (cond ((<= count 0) nil)
        (t (cons start
                 (g-fun (funcall step-func start)
                        (1- count)
                        step-func)))))

;;

(defun ask (text fn col table)
  (format t "~A: ~a~%" text
	  (funcall fn (value (col-values (find-col col table))))))

(defun ask-e (text fn col table)
  (format t "~A: ~a~%" text
	  (funcall fn (uncertainty (col-values (find-col col table))))))
