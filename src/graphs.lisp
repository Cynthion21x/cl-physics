(in-package :cl-physics)

;; graph  (one of)
;; :plot   . element . element . element
;; :row    . child . child     (side by side)
;; :column . child . child     (stacked)

;; child
;; weight . graph

;; element types
;; :grid
;; :axis     x-name y-name     (units are added for column names)
;; :function fn :from a :to b :samples n
;; :scatter  x-column y-column
;; :label    text

(defparameter *layers* '(:grid :axis :function :scatter :label))
(defparameter *ticks* 5)

;;; Layout

(defstruct box x y w h)

(defun slice (box dir offset share)
  (with-slots (x y w h) box
    (if (eq dir :row)
        (make-box :x (+ x (* offset w)) :y y :w (* share w) :h h)
        (make-box :x x :y (+ y (* offset h)) :w w :h (* share h)))))

(defun layout (node box)
  "Return a list of (elements . box), one per plot."
  (destructuring-bind (type . children) node
    (ecase type
      (:plot (list (cons children box)))
      ((:row :column)
       (loop with total = (reduce #'+ children :key #'first)
             with offset = 0
             for (weight child) in children
             for share = (/ weight total)
             append (layout child (slice box type offset share))
             do (incf offset share))))))

(defun inset (box m)
  (with-slots (x y w h) box
    (make-box :x (+ x m) :y (+ y m) :w (- w (* 2 m)) :h (- h (* 2 m)))))

;;; Data

(defun plot-column (name table)
  (col-values (or (find-col name table)
                  (error "No column ~S" name))))

(defun points (tag table)
  "Function tags give (x y); scatter tags give (x y dx dy)."
  (destructuring-bind (key . optn) tag
    (case key
      (:function
       (destructuring-bind (fn &key from to (samples 100)) optn
         (loop for i from 0 to samples
               for x = (+ from (* i (/ (- to from) samples)))
               collect (list x (funcall fn x)))))
      (:scatter
       (destructuring-bind (x-name y-name) optn
         (let ((xc (plot-column x-name table))
               (yc (plot-column y-name table)))
           (mapcar #'list
                   (value xc) (value yc)
                   (uncertainty xc) (uncertainty yc))))))))

;;; Text

(defun axis-label (name table)
  "NAME / unit if NAME is a column with a unit, otherwise just NAME."
  (let* ((col (find-col name table))
         (unit (and col (col-unit col))))
    (if unit
        (format nil "~A / ~A" name (render-unit-text unit))
        name)))

(defun tick-labels (lo hi)
  "A list of (value . string) pairs from LO to HI."
  (let* ((step (/ (- hi lo) *ticks*))
         (place (if (zerop step)
                    -2
                    (1- (floor (+ (log (abs step) 10) 1d-6))))))
    (loop for i from 0 to *ticks*
          for v = (+ lo (* i step))
          collect (cons v (format-to-place v place)))))

;;; Drawing

(defun scaler (d0 d1 p0 p1)
  (let ((span (if (= d0 d1) 1 (- d1 d0))))
    (lambda (v) (+ p0 (* (- v d0) (/ (- p1 p0) span))))))

(defun line (s x1 y1 x2 y2 colour)
  (format s "<line x1=\"~,2F\" y1=\"~,2F\" x2=\"~,2F\" y2=\"~,2F\" stroke=\"~A\"/>~%"
          x1 y1 x2 y2 colour))

(defun text (s x y string &key (anchor "middle") (size 12))
  (format s "<text x=\"~,2F\" y=\"~,2F\" font-family=\"monospace\" font-size=\"~D\" text-anchor=\"~A\">~A</text>~%"
          x y size anchor string))

(defun render-tag (tag data box sx sy limits s)
  (destructuring-bind (key . optn) tag
    (with-slots (x y w h) box
      (case key
        (:grid
         (loop for i from 0 to *ticks*
               for gx = (+ x (* w (/ i *ticks*)))
               for gy = (+ y (* h (/ i *ticks*)))
               do (line s gx y gx (+ y h) "#ddd")
                  (line s x gy (+ x w) gy "#ddd")))
        (:axis
         (destructuring-bind (x-name y-name) optn
           (destructuring-bind (x0 x1 y0 y1) limits
             (line s x (+ y h) (+ x w) (+ y h) "black")
             (line s x y x (+ y h) "black")
             (loop for (v . str) in (tick-labels x0 x1)
                   do (text s (funcall sx v) (+ y h 14) str :size 10))
             (loop for (v . str) in (tick-labels y0 y1)
                   do (text s (- x 4) (+ (funcall sy v) 4) str
                            :size 10 :anchor "end"))
             (text s (+ x (/ w 2)) (+ y h 30) (axis-label x-name data))
             (text s x (- y 8) (axis-label y-name data) :anchor "start"))))
        (:function
         (format s "<polyline fill=\"none\" stroke=\"blue\" points=\"")
         (loop for (px py) in (points tag data)
               do (format s "~,2F,~,2F " (funcall sx px) (funcall sy py)))
         (format s "\"/>~%"))
        (:scatter
         (loop for (px py dx dy) in (points tag data)
               for cx = (funcall sx px)
               for cy = (funcall sy py)
               do (line s (funcall sx (- px dx)) cy (funcall sx (+ px dx)) cy "black")
                  (line s cx (funcall sy (- py dy)) cx (funcall sy (+ py dy)) "black")
                  (format s "<circle cx=\"~,2F\" cy=\"~,2F\" r=\"3\"/>~%" cx cy)))
        (:label
         (destructuring-bind (string) optn
           (text s (+ x (/ w 2)) (- y 24) string :size 14)))))))

(defun render-plot (tags data box s)
  (let* ((pts (loop for tag in tags append (points tag data)))
         (xs (or (loop for (px nil dx) in pts
                       collect (- px (or dx 0))
                       collect (+ px (or dx 0)))
                 '(0 1)))
         (ys (or (loop for (nil py nil dy) in pts
                       collect (- py (or dy 0))
                       collect (+ py (or dy 0)))
                 '(0 1)))
         (x0 (reduce #'min xs))
         (x1 (reduce #'max xs))
         (y0 (reduce #'min ys))
         (y1 (reduce #'max ys)))
    (with-slots (x y w h) box
      (let ((sx (scaler x0 x1 x (+ x w)))
            (sy (scaler y0 y1 (+ y h) y)))
        (dolist (tag (stable-sort (copy-list tags) #'<
                                  :key (lambda (tg) (position (car tg) *layers*))))
          (render-tag tag data box sx sy (list x0 x1 y0 y1) s))))))

;;; Main

(defun plot (graph data width height)
  (with-output-to-string (s)
    (format s "<svg width=\"~A\" height=\"~A\" xmlns=\"http://www.w3.org/2000/svg\">~%"
            width height)
    (loop for (tags . box) in (layout graph (make-box :x 0 :y 0 :w width :h height))
          do (render-plot tags data (inset box 45) s))
    (format s "</svg>~%")))
