(defpackage #:miser-internal/compiler/eval
  (:use #:cl)
  (:import-from #:miser-ext #:compile-and-load-string)
  (:import-from #:miser-internal/reader/reader #:*source-positions* #:*source-stream*)
  (:local-nicknames (#:ir #:miser-internal/compiler/ir)
                    (#:env #:miser-internal/compiler/env)
                    (#:convert #:miser-internal/compiler/convert)
                    (#:compile-file #:miser-internal/compiler/compile-file)
                    (#:assemble #:miser-internal/compiler/assemble)
                    (#:load #:miser-internal/compiler/load)
                    (#:prim #:miser-internal/kernel/primitives))
  (:documentation
   "EVAL, COMPILE, and COMPILE-AND-LOAD-STRING.

There is no interpreter: EVAL compiles. Like a top-level form, a form given
to EVAL has the bodies of PROGN, LOCALLY, MACROLET, SYMBOL-MACROLET, and
EVAL-WHEN forms processed one form at a time, so that a macro that one form
defines is defined before the next is expanded. Constants, variables, and
calls of global functions whose arguments are constants or variables are
evaluated without compiling, once it is clear that no symbol among them is a
symbol macro. Other forms are compiled as COMPILE compiles and then called.

COMPILE compiles a lambda expression in memory. Literal objects are used as
they are, and LOAD-TIME-VALUE forms are evaluated at compile time.

COMPILE-AND-LOAD-STRING uses the file compiler instead, then performs its
load operations in memory, sharing objects across operations.

The compiler represents templates, value cells, and function cells by host
objects, which work in the cross-compiler too; Miser's own objects are made
from them only here, when compiled code is about to run. EVAL and COMPILE are
therefore Miser's only; the cross-compiler uses the host's."))

(in-package #:miser-internal/compiler/eval)

(defun %symbol-macro-p (symbol environment)
  "True if SYMBOL is a symbol macro in ENVIRONMENT."
  (nth-value 1 (macroexpand-1 symbol environment)))

(defun %simple-argument-p (form environment)
  "True if FORM is a constant or a variable that is not a symbol macro."
  (cond ((symbolp form) (not (%symbol-macro-p form environment)))
        ((consp form) (eq (first form) 'quote))
        (t t)))

(defun %simple-call-p (form environment)
  "True if FORM, a macroexpanded compound form, is a call of a global function
with constant and variable arguments."
  (and (symbolp (first form))
       (not (special-operator-p (first form)))
       (fboundp (first form))
       (every (lambda (argument) (%simple-argument-p argument environment)) (rest form))))

(defun %eval-forms (forms environment)
  "Evaluate FORMS in order and return the values of the last, or NIL."
  (cond ((null forms) nil)
        ((null (rest forms)) (%eval (first forms) environment))
        (t (%eval (first forms) environment)
           (%eval-forms (rest forms) environment))))

(defun %eval-body (body environment)
  (multiple-value-bind (declarations forms) (convert:parse-body body)
    (%eval-forms forms (convert:add-declarations environment declarations))))

(defun %eval (form environment)
  "Evaluate FORM in ENVIRONMENT, which binds only macros and symbol macros."
  (let* ((prim:*source-position*
           (or (and *source-positions* (gethash form *source-positions*))
               prim:*source-position*))
         (form (macroexpand form environment)))
    (cond ((symbolp form) (symbol-value form))
          ((atom form) form)
          (t (case (first form)
               ((quote) (convert:quoted-object form))
               ((progn) (%eval-forms (rest form) environment))
               ((locally) (%eval-body (rest form) environment))
               ((macrolet)
                (%eval-body (cddr form) (convert:macrolet-environment (second form) environment)))
               ((symbol-macrolet)
                (%eval-body (cddr form)
                            (convert:symbol-macrolet-environment (second form) (cddr form)
                                                                 environment)))
               ((eval-when)
                (cond ((intersection (second form) '(:execute eval))
                       (%eval-forms (cddr form) environment))
                      (t nil)))
               (otherwise
                (compile-file:note-inline-definition form environment)
                (cond ((%simple-call-p form environment)
                       (apply (first form) (mapcar (lambda (argument) (%eval argument environment))
                                                   (rest form))))
                      (t (%call-compiled form environment)))))))))

#-miser-xc-host
(defun %materialize (object table)
  "Return the object of Miser that OBJECT, a constant as the compiler represents
it, stands for: a template, value cell, or function cell for the compiler's,
the string of a cold string, and OBJECT itself otherwise. TABLE holds the
templates and cells already made, so that sharing and cycles survive."
  (cond ((assemble:template-p object)
         (or (gethash object table)
             (let* ((constants (assemble:template-constants object))
                    (template (load:miser-object ':template (assemble:template-name object)
                                                 (assemble:template-frame-size object)
                                                 (make-array (length constants)
                                                             :initial-element nil)
                                                 (assemble:template-bytecode object)
                                                 (assemble:template-debug-info object))))
               (setf (gethash object table) template)
               (dotimes (index (length constants) template)
                 (load:miser-object ':patch template (1+ index)
                                    (%materialize (svref constants index) table))))))
        ((ir:cell-p object)
         (or (gethash object table)
             (let ((cell (setf (gethash object table) (load:miser-object ':cell nil))))
               (load:miser-object ':patch cell 0 (%materialize (ir:cell-value object) table))
               cell)))
        ((ir:function-cell-p object)
         (load:miser-object ':function-cell (ir:function-cell-name object)))
        ((ir:cold-string-p object) (ir:cold-string-text object))
        (t object)))

#-miser-xc-host
(defun %function (template)
  "Return the function of TEMPLATE, as the compiler represents it."
  (%materialize template (make-hash-table :test 'eq)))

#-miser-xc-host
(defun compile-and-load-string (string &key source-name pathname)
  "Compile the top-level forms of STRING as COMPILE-FILE does, then load
them in memory. Return T and the warnings and failure flags of compilation.
An error while reading or compiling prevents loading, but does not undo
compile-time effects.

SOURCE-NAME is a literal string for source locations, with zero-based
character positions in STRING. It defaults to the recorded name of PATHNAME,
or NIL. Only PATHNAME supplies a filename for diagnostics. PATHNAME, if given,
names the file for *COMPILE-FILE-PATHNAME* and *LOAD-PATHNAME* in their
respective phases. The corresponding truenames are NIL if the file does
not exist."
  (check-type string string)
  (check-type source-name (or null string))
  (let* ((path (and pathname (pathname pathname)))
         (truename (and path (probe-file path)))
         (load:*diagnostic-file* (and path (load:record-source-file pathname truename)))
         (source (or source-name load:*diagnostic-file*)))
    (multiple-value-bind (operations warnings-p failure-p)
        ;; An anonymous buffer must not inherit the file loading its caller
        ;; as the source of a deferred warning.
        (let ((*readtable* (copy-readtable))
              (*load-pathname* nil)
              (*load-truename* nil))
          (compile-file:compile-source (lambda () (make-string-input-stream string))
                                       path truename source))
      (let ((*package* *package*)
            (*readtable* (copy-readtable))
            (prim:*policy* prim:*policy*)
            (*compile-file-pathname* nil)
            (*compile-file-truename* nil)
            (*load-pathname* path)
            (*load-truename* truename)
            (prim:*source-file* source)
            (*source-positions* nil)
            (*source-stream* nil)
            (table (make-hash-table :test 'eq)))
        (flet ((materialize (object) (%materialize object table)))
          (dolist (entry operations)
            (let ((prim:*source-position* (car entry)))
              (load:perform-operation (mapcar #'materialize (cdr entry)))))))
      (values t warnings-p failure-p))))

#-miser-xc-host
(defun %call-compiled (form environment)
  "Compile FORM in ENVIRONMENT, as COMPILE does, and call it."
  (let ((convert:*load-time-value-hook* 'compile-file:compile-time-value))
    (funcall (%function (compile-file:template nil '() (list form) environment)))))

#-miser-xc-host
(setq env:*evaluator* '%eval)

#-miser-xc-host
(defun eval (form)
  "Evaluate FORM in the null lexical environment and the current dynamic
environment."
  (%eval form nil))

#-miser-xc-host
(defun compile (name &optional definition)
  "Compile DEFINITION, a lambda expression or a function, or else the definition
of NAME, and make the function NAME's definition if NAME is not NIL. Return
NAME, or the function if NAME is NIL, whether there were warnings, and whether
there were warnings other than style warnings. Compiling is a compilation
unit, unless one is in progress, in which NAME counts as defined."
  (let* ((warnings-p nil)
         (failure-p nil)
         (macrop (and name (symbolp name) (macro-function name)))
         (function
           (let ((miser-internal/conditions/signals:*warning-observers*
                   (cons (lambda (condition)
                           (setf warnings-p t)
                           (unless (typep condition 'style-warning)
                             (setf failure-p t)))
                         miser-internal/conditions/signals:*warning-observers*)))
             (compile-file:call-with-compilation-unit
              (lambda ()
                (unless macrop
                  (convert:note-function-definition name))
                (cond ((functionp definition) definition)
                      (definition
                       (let ((prim:*source-file* nil)
                             (prim:*source-position* nil)
                             (*source-positions* nil)
                             (*source-stream* nil))
                         (%function (compile-file:compile-template definition name macrop))))
                      (macrop (macro-function name))
                      (t (fdefinition name))))))))
    (cond ((null name) nil)
          (macrop (setf (macro-function name) function))
          (t (setf (fdefinition name) function)))
    (values (or name function) warnings-p failure-p)))
