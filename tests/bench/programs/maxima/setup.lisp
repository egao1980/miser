(defpackage #:miser-bench/maxima/setup
  (:use #:cl))

(in-package #:miser-bench/maxima/setup)

(let ((*default-pathname-defaults* (truename "deps/maxima/")))
  (unless (probe-file "src/autoconf-variables.lisp")
    (load "configure.lisp")
    (funcall (symbol-function 'configure)
             :interactive nil
             :maxima-directory (string-right-trim "/" (namestring *default-pathname-defaults*)))))

(asdf:load-asd (truename "deps/maxima/src/maxima.asd"))

;; Maxima reads floating-point constants as double floats.
(setf *read-default-float-format* 'double-float)
