(in-package :cl-physics)

;; table
;; (col, col, col) ...

;; column
;; (subc . optional subc)

;; subc
;; (head . values)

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

;;(1 2 3) (3 4 5) (5 6 7)
;; (1 3 5) (2 3) (4 5) (6 7)
;; (1 3 5) (2 4 6) (2) (3) (7)

;;(f x) -> (1 2 3) (3 4 5) (5 6 7)
;; (1) . (f (3 4 5) (4 6 7)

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

(defun generate-table (file)
  (transpose
   (strip-head
    (read-csv file))))


;;; Management

(defun zip (xs ys)
  (mapcar #'cons xs ys))

(defun append-headers (headers table)
  (zip headers table))

(defun pair-columns (values errors)
  (zip values errors))

(defun find-col (name table)
  (find name table :key #'col-name :test #'string=))

(defun col-name (col)
  (caar col))

(defun col-unit (col)
  (cdr (car col)))

(defun col-values (col)
  (cdr col))

(defun combine-cols (out in err fn fn-err fn-unit table)
  (let* ((cols (mapcar (lambda (name) (find-col name table)) in))
         (headers (mapcar #'col-unit cols))
         (vals (mapcar #'col-values cols))
         (row-count (length (first vals)))
         (errs (mapcar (lambda (err-name)
                         (if err-name
                             (col-values (find-col err-name table))
                             (make-list row-count :initial-element 0)))
                       err))
         (new-unit (apply fn-unit headers))
         (val-name (first out))
         (err-name (second out))
         (combined-vals (apply #'mapcar fn vals))
         (err-args (loop for v in vals
                         for e in errs
                         collect v
                         collect e))
         (new-col (cons (cons val-name new-unit) combined-vals))
         (err-col (when (and err-name fn-err)
                    (cons (cons err-name new-unit)
                          (apply #'mapcar fn-err combined-vals err-args)))))
    (if err-col
        (list* new-col err-col table)
        (cons new-col table))))

(defun insert-col (header list table)
  (cons
   (cons header list)
   table))

(defun col-size (col)
  (length (col-values col)))

;;; Rounding

(defun round-to-power (val power)
  (if (or (not (numberp val)) (zerop val))
      val
      (let ((scale (expt 10.0d0 (- power))))
        (/ (round (* val scale)) scale))))

(defun uncertainty-precision-power (err)
  (if (or (not (numberp err)) (zerop err))
      0
      (- (floor (log (abs err) 10.0d0)) 1)))

(defun round-pair-sigfigs (val err)
  (if (or (not (numberp err)) (zerop err))
      (values val err)
      (let* ((power (uncertainty-precision-power err))
             (r-err (round-to-power err power))
             (final-power (uncertainty-precision-power r-err))
             (r-val (round-to-power val final-power)))
        (values r-val r-err))))

(defun update-col-values (name new-vals table)
  (mapcar (lambda (col)
            (if (string= (col-name col) name)
                (cons (car col) new-vals)
                col))
          table))

(defun round-cols (val-name err-name table)
  (let* ((val-col (find-col val-name table))
         (err-col (find-col err-name table))
         (vals (col-values val-col))
         (errs (col-values err-col))
         (pairs (mapcar (lambda (v e)
                          (multiple-value-list (round-pair-sigfigs v e)))
                        vals errs))
         (new-vals (mapcar #'first pairs))
         (new-errs (mapcar #'second pairs)))
    (->> table
         (update-col-values val-name new-vals <<-)
         (update-col-values err-name new-errs <<-))))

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
