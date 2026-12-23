(defpackage #:miser-bench/grep
  (:use #:cl)
  (:export #:main))

(in-package #:miser-bench/grep)

(defun main ()
  "Print the lines of standard input that match the regular expression
given as the only argument. Exit with status 1 if none match."
  (let ((arguments (uiop:command-line-arguments)))
    (unless (= 1 (length arguments))
      (format *error-output* "Usage: grep PATTERN~%")
      (return-from main 2))
    (let ((scanner (cl-ppcre:create-scanner (first arguments)))
          (matched nil))
      (loop for line = (read-line *standard-input* nil) while line
            when (cl-ppcre:scan scanner line)
              do (write-line line)
                 (setf matched t))
      (if matched 0 1))))
