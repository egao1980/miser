(defpackage #:miser-bench/hello
  (:use #:cl)
  (:export #:main))

(in-package #:miser-bench/hello)

(defun main ()
  (write-line "Hello, world!")
  t)
