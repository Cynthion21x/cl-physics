(in-package :cl-physics)

(defun round-to-dp (number places)
  (let ((factor (expt 10.0 places)))
    (/ (fround (* number factor)) factor)))

(defun round-to-sf (number sf)
  (if (zerop number)
      (float 0 number)
      (let* ((magnitude (floor (log (abs number) 10)))
             (places (- sf magnitude 1)))
        (round-to-dp number places))))

(defun precision (number)
  (if (zerop number)
      0
      (floor (log (abs number) 10))))

(defun sum (xs)
  (reduce #'+ xs))

(defun mean (xs)
  (/ (sum xs)
     (length xs)))

(defun variance (xs)
  (let ((m (mean xs)))
    (/ (sum (mapcar (lambda (x) (expt (- x m) 2)) xs))
       (length xs))))

(defun stdev (xs)
  (sqrt (variance xs)))
