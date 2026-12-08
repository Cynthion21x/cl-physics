(in-package :cl-physics)

(defconstant +units+ '(:m :s :kg :A :K :mol :cd))

(defparameter *graph* '())
(defparameter *data* '())

(defun main ()
  (format t "Hello, world!"))

(defun g-linear (start step count)
  (cond ((= count 0) nil)
	(t (cons
	    start
	    (g-linear (+ start step) step (1- count))))))

;; unit-atom: (base . exponent)
;; unit (unit-atom . unit-atom ...)

(defmacro define-unit-sorter ()
  `(progn
     (defun unit-rank (unit)
       (case unit
         ,@(loop for unit in +units+
                 for i from 0
                 collect `(,unit ,i))
         (t (error "Unknown unit: ~S" unit))))

     (defun unit-sort (units)
       (stable-sort
        (copy-list units)
        #'<
        :key #'(lambda (x) (unit-rank (car x)))))))

(defmacro define-unit-parser ()
  `(defun parse-unit-atom (str)
     (cond
       ,@(loop for unit in +units+
               collect `((string-equal str ,(symbol-name unit))
                         ,unit))
       (t (error "Unknown unit: ~A" str)))))

(define-unit-parser)
(define-unit-sorter)

(defun parse-unit (str)
  (mapcar (lambda (x)
	    (let ((p (seperate-char x #\^)))
	      (if (second p)
		  (cons (parse-unit-atom (car p)) (parse-integer (second p)))
		  (cons (parse-unit-atom (first p)) 1))))
	   (seperate-char str #\Space)))

(defun seperate-char (str char)
  (let ((pos (position char str)))
    (if pos
        (cons (subseq str 0 pos)
              (seperate-char (subseq str (1+ pos)) char))
        (list str))))

(defun power-unit (unit pow)
  (mapcar (lambda (x)
	    (cons (car x) (* pow (cdr x))))
	  unit))

;; (reduce (:s . 1) (reduce (:s . 2) (reduce (:m . 2) (reduce (:m . 2) nil)))
;; (reduce (:m . 2)) -> ((:m . 2))
;; (reduce (:m . 2) (:m . 2)) -> (:m . 4)
;; (reduce (:s . 2) (:m . 4)) -> ((:s . 2) . (m . 4))
;; (reduce (:s . 2) ((:s . 2) . (m . 4)) -> ((:s . 4) . (m . 4)

(defun normalize-unit (unit)
  (remove-if (lambda (x) (eq 0 (cdr x)))
	     (reduce (lambda (x y)
		       (cond
			 ((null y) (list x))

			 ((eq (car x) (car (car y)))
			  (cons (cons (car x)
				      (+ (cdr x) (cdr (car y))))
				(cdr y)))

			 (t (cons x y))))
		     (unit-sort unit)
		     :from-end t
		     :initial-value nil)))

(defun multiply-unit (unit1 unit2)
  (normalize-unit (append unit1 unit2)))

(defun div-unit (unit1 unit2)
  (normalize-unit (append unit1 (power-unit unit2 -1))))
