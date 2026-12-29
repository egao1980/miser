(defpackage #:miser-internal/tests/lisp/threads
  (:use #:cl #:miser-internal/tests/lisp/harness)
  (:documentation "Tests of the on-demand MISER-THREAD module."))

(in-package #:miser-internal/tests/lisp/threads)

(deftest threads-module
  (require "miser-thread")
  (check (null (require :miser-thread)))
  (check-module-package "MISER-THREAD")
  (load "tests/lisp/threads-suite.lisp")
  (funcall (find-symbol "RUN-THREAD-SUITE" "MISER-INTERNAL/TESTS/LISP/THREADS-SUITE")))
