(defpackage #:miser-bench/coalton
  (:use #:cl)
  (:export #:main))

(in-package #:miser-bench/coalton)

(defun main ()
  "Translate the Coalton source file named on the command line to Common
Lisp, written to standard output."
  (let ((arguments (uiop:command-line-arguments)))
    (unless (= 1 (length arguments))
      (format *error-output* "Usage: coalton FILE.coal~%")
      (return-from main 2))
    (coalton-impl/entry:compile-to-lisp
     (coalton-impl/source:make-source-file (first arguments))
     *standard-output*)
    0))
