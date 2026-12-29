(defpackage #:miser-internal/tests/lisp/harness
  (:use #:cl)
  (:export
   #:deftest
   #:check
   #:check-module-package
   #:run-tests)
  (:documentation
   "The harness of the Lisp tests that run on the VM.

tests/lisp/build.lisp cross-compiles this file and the other files of
tests/lisp/ after the target files of the build, and genesis makes a world
whose last action is RUN-TESTS. Each test file defines its own package, which
uses this one, and its tests with DEFTEST; a test makes checks with CHECK.
RUN-TESTS runs the tests in the order they were defined, prints a line for
each, and exits with status 0 if all passed and 1 otherwise."))

(in-package #:miser-internal/tests/lisp/harness)

(defvar *tests* '()
  "The tests, latest first.")

(defvar *failures* '()
  "The failures of the running test, latest first.")

(defmacro deftest (name &body body)
  "Define NAME as a test that evaluates BODY."
  `(progn
     (defun ,name () ,@body)
     (%register ',name)))

(defun %register (name)
  (unless (member name *tests*)
    (push name *tests*))
  name)

(defun %fail (form values)
  (push (cons form values) *failures*)
  nil)

(defmacro check (form)
  "Record a failure of the running test unless FORM is true. If FORM is a call
of a function, its arguments are evaluated once and shown in the failure."
  (cond ((and (consp form) (symbolp (car form)) (not (macro-function (car form)))
              (not (special-operator-p (car form))))
         (let ((arguments (mapcar (lambda (argument)
                                    (declare (ignore argument))
                                    (gensym "ARGUMENT"))
                                  (cdr form))))
           `(let ,(mapcar 'list arguments (cdr form))
              (or (,(car form) ,@arguments)
                  (%fail ',form (list ,@arguments))))))
        (t `(or ,form (%fail ',form '())))))

(defun %run-test (test)
  "Run TEST, print a line for it, and return true if it passed."
  (let ((*failures* '()))
    (handler-case (funcall test)
      (error (condition)
        (push (list ':error (princ-to-string condition)) *failures*)))
    (format t "~:[FAIL~;ok  ~] ~(~A~)~%" (null *failures*) test)
    (dolist (failure (nreconc *failures* nil))
      (cond ((eq (car failure) ':error) (format t "       error: ~A~%" (car (cdr failure))))
            (t (format t "       ~S~@[ with arguments ~{~S~^, ~}~]~%" (car failure)
                       (cdr failure)))))
    (null *failures*)))

(defun check-module-package (name)
  "Check that the package NAME of an on-demand module is locked and
documented, and that each of its external symbols is its own, is defined, and
is documented as what it is defined as."
  (let ((package (find-package name))
        (strays '())
        (missing '()))
    (check (packagep package))
    (check (miser-ext:package-locked-p name))
    (check (documentation package t))
    (do-external-symbols (symbol package)
      (unless (eq (symbol-package symbol) package)
        (push symbol strays))
      (let ((has-fn (fboundp symbol))
            (has-var (or (boundp symbol) (nth-value 1 (macroexpand-1 symbol))))
            (has-type (find-class symbol nil)))
        (unless (or has-fn has-var has-type)
          (push (list symbol ':undefined) missing))
        (when (and has-fn (not (documentation symbol 'function)))
          (push (list symbol 'function) missing))
        (when (and has-var (not (documentation symbol 'variable)))
          (push (list symbol 'variable) missing))
        (when (and has-type (not (documentation symbol 'type)))
          (push (list symbol 'type) missing))))
    (check (null strays))
    (check (null missing))))

(defun run-tests ()
  "Run every test, report the results, and exit."
  (let ((tests (revappend *tests* '()))
        (failed 0))
    (dolist (test tests)
      (unless (%run-test test)
        (setq failed (+ failed 1))))
    (format t "~D of ~D tests failed.~%" failed (list-length tests))
    (finish-output)
    (miser-internal/kernel/primitives:%primitive 'exit (cond ((= failed 0) 0) (t 1)))))
