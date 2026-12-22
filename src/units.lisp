(in-package :cl-physics)

(defmacro defconstant* (name value &optional doc)
  `(defconstant ,name
     (if (boundp ',name)
         (let ((current (symbol-value ',name))
               (new ,value))
           (if (equalp current new)
               current
               new))
         ,value)
     ,@(when doc (list doc))))

(defconstant* +units+ '(:m :s :kg :A :K :mol :cd))

(defconstant* +unit-names+
  '((:a . "A")
    (:kg . "kg")
    (:m . "m")
    (:s . "s")
    (:k . "K")
    (:mol . "mol")
    (:cd . "cd")))

;; unit-atom: (base . exponent)
;; unit (unit-atom . unit-atom ...)

(defun unit-symbol (key)
  (or (cdr (assoc key +unit-names+))
      (error "Unknown unit: ~S" key)))

(defun unit-rank (unit)
  (let ((pos (position unit +units+)))
    (if pos
        pos
        (error "Unknown unit: ~S" unit))))

(defun unit-sort (units)
  (stable-sort
   (copy-list units)
   #'<
   :key #'(lambda (x) (unit-rank (car x)))))

(defun parse-unit-atom (str)
  (or (find str +units+ :key #'symbol-name :test #'string-equal)
      (error "Unknown unit: ~A" str)))

(defun parse-unit (str)
  (mapcar (lambda (x)
	    (let ((p (seperate-char x #\^)))
	      (if (second p)
		  (cons (parse-unit-atom (car p)) (parse-integer (second p)))
		  (cons (parse-unit-atom (first p)) 1))))
	  (seperate-char str #\Space)))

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
