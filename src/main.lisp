(in-package :cl-physics)

(defun main ()
  (let ((interactive nil)
        (files '()))
    (dolist (arg (uiop:command-line-arguments))
      (cond ((member arg '("-h" "--help") :test #'string=)
             (print-help)
             (uiop:quit 0))
            ((member arg '("-i" "--interactive") :test #'string=)
             (setf interactive t))
            (t (push arg files))))
    (setf files (nreverse files))

    (when (and (null files) (not (stdin-is-tty-p)))
      (setf files '("-")))

    (dolist (f files)
      (run-script (read-source f)))

    (when interactive
      (repl))))

(defun print-help ()
  (format t	  
"Usage: cl-physics [options] [files]
Runtime options:
  --help             Display this message
  --interactive      Enter interactive mode, after running provided script~%"))

(defun read-stream-contents (stream)
  (with-output-to-string (out)
    (let ((buf (make-string 4096)))
      (loop for n = (read-sequence buf stream)
            while (plusp n)
            do (write-string buf out :end n)))))

(defun read-source (path)
  (if (string= path "-")
      (read-stream-contents *standard-input*)
      (uiop:read-file-string path)))

(defun stdin-is-tty-p ()
  (let ((r (sb-unix:unix-isatty 0)))
    (and r (not (eql r 0)))))

(defun run-script (source-text)
  (with-input-from-string (stream source-text)
    (when (uiop:string-prefix-p "#!" source-text)
      (read-line stream nil))
    (let ((*package* (find-package :cl-physics-user))
          (eof (gensym "EOF")))
      (loop for form = (read stream nil eof)
            until (eq form eof)
            do (eval form)))))
