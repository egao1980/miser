(defpackage #:miser-internal/tests/lisp/fibers
  (:use #:cl #:miser-internal/tests/lisp/harness)
  (:documentation "Tests of the on-demand MISER-FIBER module."))

(in-package #:miser-internal/tests/lisp/fibers)

(deftest fibers-module
  (require "miser-fiber")
  (check (null (require :miser-fiber)))
  (check-module-package "MISER-FIBER")
  ;; The suite calls foreign callbacks from fibers.
  (require "miser-ffi")
  (load "tests/lisp/fibers-suite.lisp")
  (funcall (find-symbol "RUN-FIBER-SUITE" "MISER-INTERNAL/TESTS/LISP/FIBERS-SUITE")))
