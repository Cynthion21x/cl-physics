(in-package :cl-physics)

(defun seperate-char (str char)
  (let ((pos (position char str)))
    (if pos
        (cons (subseq str 0 pos)
              (seperate-char (subseq str (1+ pos)) char))
        (list str))))

(defun replace-<<- (tree replacement)
  (cond ((eq tree '<<-) replacement)
        ((atom tree) tree)
        (t (cons (replace-<<- (car tree) replacement)
                 (replace-<<- (cdr tree) replacement)))))

(defun contains-<<--p (tree)
  (cond ((eq tree '<<-) t)
        ((atom tree) nil)
        (t (or (contains-<<--p (car tree))
               (contains-<<--p (cdr tree))))))

(defmacro ->> (val &rest forms)
  (reduce (lambda (acc form)
            (let ((g (gensym "TBL")))
              (cond ((not (listp form))
                     `(let ((,g ,acc))
                        (,form ,g)))
                    ((contains-<<--p form)
                     `(let ((,g ,acc))
                        ,(replace-<<- form g)))
                    (t
                     `(let ((,g ,acc))
                        ,(append form (list g)))))))
          forms
          :initial-value val))

(defmacro io (process table)
  `(progn
     ,process
     ,table))
