(defpackage #:miser-internal/compiler/compile-file
  (:use #:cl)
  (:import-from #:miser-internal/reader/reader #:*source-positions* #:*source-stream* #:*form-position*)
  (:import-from #:miser-internal/kernel/early-macros #:source-tracking-enabled-p)
  (:import-from #:miser-internal/compiler/load #:record-source-file)
  (:local-nicknames (#:ir #:miser-internal/compiler/ir)
                    (#:env #:miser-internal/compiler/env)
                    (#:convert #:miser-internal/compiler/convert)
                    (#:analyze #:miser-internal/compiler/analyze)
                    (#:codegen #:miser-internal/compiler/codegen)
                    (#:tape #:miser-internal/compiler/tape)
                    (#:prim #:miser-internal/kernel/primitives))
  (:export
   #:template
   #:compile-template
   #:compile-time-value
   #:note-inline-definition
   #:call-with-compilation-unit)
  (:documentation
   "The file compiler and the compilation of functions in memory.

COMPILE-FILE reads and processes one top-level form at a time, following
section 3.2.3.1 of the standard: PROGN, LOCALLY, MACROLET, and
SYMBOL-MACROLET forms have their bodies processed as top-level forms, and
EVAL-WHEN decides, with the compile-time-too mode, which forms are evaluated
at compile time and which are compiled. Compile-time evaluation uses EVAL,
inside forms that give it the local macros and symbol macros of the
enclosing top-level forms, and does not change *GENSYM-COUNTER*.
Top-level forms are expanded in an empty environment rather than NIL, so
that FIND-CLASS, given a macro's environment, also finds the classes that
earlier DEFCLASS forms of the file define at compile time; those classes are
the file's own and are gone when COMPILE-FILE returns.
Each other form becomes a tape operation: a call of a global function with
constant arguments, which may include functions without free variables, or
else a thunk. A LOAD-TIME-VALUE form becomes a thunk that stores the value in
a value cell, run before the form that uses it. The definition of a function
proclaimed INLINE is recorded, at compile time and at load time, as its
inline expansion.

COMPILE-TEMPLATE compiles a lambda expression as COMPILE does: literal
objects are used as they are, and a LOAD-TIME-VALUE form is evaluated at
compile time and its value used as a literal.

COMPILE-FILE-PATHNAME and WITH-COMPILATION-UNIT are Miser's only. COMPILE,
COMPILE-FILE, and WITH-COMPILATION-UNIT each make a compilation unit, unless
one is in progress. At the end of one, each global function that its code
calls or takes, and that is not defined then, nor by a definition that the
unit compiled, nor declared by an FTYPE proclamation, is reported with a
style warning. The cross-compiler makes no compilation units."))

(in-package #:miser-internal/compiler/compile-file)

(defvar *operations* '()
  "The tape operations of the file being compiled, latest first.")

(defun template (name lambda-list body environment)
  "Compile a function with NAME, LAMBDA-LIST, and BODY, in ENVIRONMENT, and return
its template."
  (let ((node (convert:convert-lambda name lambda-list body environment)))
    (analyze:analyze node)
    (codegen:lambda-template node)))

(defun compile-time-value (form environment)
  "Return the node for (load-time-value FORM) in COMPILE and EVAL: the value of
FORM, evaluated now in the null lexical environment, as a literal."
  (declare (ignore environment))
  (ir:make-constant-node (eval form)))

(defun compile-template (lambda-expression &optional name)
  "Compile LAMBDA-EXPRESSION, (lambda lambda-list . body), in the null lexical
environment, as COMPILE does, and return its template, named NAME. Signal a
TYPE-ERROR if LAMBDA-EXPRESSION is not a lambda expression."
  (unless (and (consp lambda-expression)
               (eq (first lambda-expression) 'lambda)
               (consp (rest lambda-expression)))
    (error 'type-error :datum lambda-expression :expected-type '(cons (eql lambda) cons)))
  (let ((convert:*load-time-value-hook* 'compile-time-value))
    (template name (second lambda-expression) (cddr lambda-expression) nil)))

;;;; Top-level forms

(defun %load-time-value (form environment)
  "Compile (load-time-value FORM) in a file: a thunk computes the value into a
new value cell, and the form reads the cell."
  (declare (ignore environment))
  (let ((cell (ir:make-cell nil)))
    (push (list ':thunk (template nil '()
                                  `((prim:%object-set ',cell ':value-cell ':value ,form))
                                  nil))
          *operations*)
    (ir:make-ltv-node cell)))

(defun %load-form-template (form)
  "Compile FORM, a creation or initialization form from MAKE-LOAD-FORM, into a
thunk."
  (let ((convert:*load-time-value-hook* nil))
    (template nil '() (list form) nil)))

(defun %function-form-p (form)
  "True if FORM evaluates to a function given by a lambda expression."
  (and (consp form)
       (or (member (first form) '(lambda prim:named-lambda))
           (and (eq (first form) 'function)
                (consp (second form))
                (member (first (second form)) '(lambda prim:named-lambda))))))

(defun %function-template (form environment)
  (let ((lambda (cond ((eq (first form) 'function) (second form))
                      (t form))))
    (cond ((eq (first lambda) 'lambda) (template nil (second lambda) (cddr lambda) environment))
          (t (template (second lambda) (third lambda) (cdddr lambda) environment)))))

(defun %constant-value (form)
  (cond ((and (consp form) (eq (first form) 'quote)) (second form))
        ((or (convert:cold-string-form-p form) (convert:source-file-form-p form))
         (ir:make-cold-string (second form)))
        ((symbolp form) (values (prim:%global-constant form)))
        (t form)))

(defun %simple-call-p (form environment)
  "True if FORM can be emitted as a tape call without bypassing expansion,
inlining, or open-coding."
  (and (consp form)
       (symbolp (first form))
       (not (special-operator-p (first form)))
       (not (member (first form) '(funcall apply)))
       (not (env:lookup-function environment (first form)))
       (not (macro-function (first form) environment))
       (not (compiler-macro-function (first form) environment))
       (not (and (eq (env:inline-status environment (first form)) 'inline)
                 (prim:%global-inline-expansion (first form))))
       (not (codegen:primitive-function-p (first form) (length (rest form))))
       (every (lambda (argument)
                (or (%function-form-p argument)
                    (convert:cold-string-form-p argument)
                    (convert:source-file-form-p argument)
                    (constantp argument environment)))
              (rest form))))

(defun note-inline-definition (form environment)
  "If FORM, (%defun 'name (named-lambda name lambda-list . body)), defines a
function proclaimed INLINE in the null lexical environment, record its inline
expansion, and return the name and the expansion; else return NIL."
  (when (and (consp form)
             (eq (first form) 'prim:%defun)
             (env:null-lexical-environment-p environment))
    (destructuring-bind (quoted definition) (rest form)
      (when (and (consp quoted)
                 (eq (first quoted) 'quote)
                 (consp definition)
                 (eq (first definition) 'prim:named-lambda)
                 (eq (prim:%global-inline (second quoted)) 'inline))
        (let ((expansion `(lambda ,@(cddr definition))))
          (prim:%set-inline-expansion (second quoted) expansion)
          (values (second quoted) expansion))))))

(defun %compile-toplevel (form environment compile-time-too)
  "Compile FORM, a top-level form that is not processed specially, to a tape
operation, unless it is a constant, which has no effect when loaded."
  (when compile-time-too
    (env:eval-in-environment form environment))
  (multiple-value-bind (name expansion) (note-inline-definition form environment)
    (when name
      (push (list ':call 'prim:%set-inline-expansion name expansion) *operations*)))
  (convert:note-definitions form)
  (unless (constantp form environment)
    (%push-operation form environment)))

(defun %push-operation (form environment)
  (push (cond ((%simple-call-p form environment)
               ;; The call is not converted, so its reference is noted here.
               (convert:note-function-reference (first form) (length (rest form)))
               (list* ':call (first form)
                      (mapcar (lambda (argument)
                                (cond ((%function-form-p argument)
                                       (%function-template argument environment))
                                      (t (%constant-value argument))))
                              (rest form))))
              (t (list ':thunk (template nil '() (list form) environment))))
        *operations*))

(defun %process-body (body environment compile-time-too)
  (multiple-value-bind (declarations forms) (convert:parse-body body)
    (let ((environment (convert:add-declarations environment declarations)))
      (dolist (form forms)
        (%process form environment compile-time-too)))))

(defun %process-eval-when (form environment compile-time-too)
  (let* ((situations (second form))
         (compile (intersection situations '(:compile-toplevel compile)))
         (load (intersection situations '(:load-toplevel load)))
         (execute (intersection situations '(:execute eval))))
    (cond ((and load compile) (%process-body (cddr form) environment t))
          ((and load execute) (%process-body (cddr form) environment compile-time-too))
          (load (%process-body (cddr form) environment nil))
          ((or compile (and execute compile-time-too))
           (dolist (subform (cddr form))
             (env:eval-in-environment subform environment))))))

(defun %process (form environment compile-time-too)
  "Process FORM as a top-level form."
  (let* ((codegen:*source-position*
           (or (and *source-positions* (gethash form *source-positions*))
               codegen:*source-position*))
         (form (macroexpand form environment)))
    (cond ((not (consp form)) (%compile-toplevel form environment compile-time-too))
          (t (case (first form)
               ((progn)
                (dolist (subform (rest form))
                  (%process subform environment compile-time-too)))
               ((locally) (%process-body (rest form) environment compile-time-too))
               ((macrolet)
                (%process-body (cddr form)
                               (convert:macrolet-environment (second form) environment)
                               compile-time-too))
               ((symbol-macrolet)
                (%process-body (cddr form)
                               (convert:symbol-macrolet-environment (second form) (cddr form)
                                                                    environment)
                               compile-time-too))
               ((eval-when) (%process-eval-when form environment compile-time-too))
               (otherwise (%compile-toplevel form environment compile-time-too)))))))

(defun %output-pathname (input-file output-file)
  "Return the pathname of the tape that compiling INPUT-FILE writes: OUTPUT-FILE,
if given, merged with INPUT-FILE with the type tape."
  (let ((defaults (make-pathname :type "tape" :defaults (merge-pathnames input-file))))
    (cond (output-file (merge-pathnames output-file defaults))
          (t defaults))))

#-miser-xc-host
(defun compile-file-pathname (input-file &key output-file &allow-other-keys)
  "Return the pathname of the tape that COMPILE-FILE writes for INPUT-FILE and
OUTPUT-FILE."
  (%output-pathname input-file output-file))

;;;; Compilation units

#+miser-xc-host
(defun call-with-compilation-unit (function &optional override)
  "Call FUNCTION, and return its values. The cross-compiler makes no
compilation unit, since the host does not know which functions the target
defines."
  (declare (ignore override))
  (funcall function))

#-miser-xc-host
(defun call-with-compilation-unit (function &optional override)
  "Call FUNCTION in a compilation unit, and return its values: in the unit in
progress, unless there is none or OVERRIDE is true, or else in a new one, at
whose end, if FUNCTION returns, each function that its code refers to and
that is still undefined is reported with a style warning."
  (cond ((and convert:*compilation-unit* (not override)) (funcall function))
        (t (let ((convert:*compilation-unit* (convert:make-compilation-unit)))
             (multiple-value-prog1 (funcall function)
               (%warn-undefined-functions convert:*compilation-unit*))))))

#-miser-xc-host
(defun %warn-undefined-functions (unit)
  "Signal a style warning for each function that the code of the compilation
unit UNIT refers to that is still undefined: not defined as a function, not
defined by the unit's code, not declared by an FTYPE proclamation, and not
referred to only by calls that are open-coded."
  (dolist (name (reverse (convert:compilation-unit-names unit)))
    (destructuring-bind (uses function file position)
        (gethash name (convert:compilation-unit-references unit))
      (unless (or (gethash name (convert:compilation-unit-definitions unit))
                  (convert:defined-function-p name)
                  (prim:%global-ftype name)
                  (every (lambda (use) (and use (codegen:primitive-function-p name use))) uses))
        (let ((codegen:*source-file* file)
              (codegen:*source-position* position))
          (warn 'ir:undefined-function-warning :name name :user function :file file))))))

#-miser-xc-host
(defmacro with-compilation-unit ((&key override) &body forms)
  "Evaluate FORMS as one compilation unit, and return their values. The
functions that code compiled within it refers to and that are still
undefined are reported at its end, or at the end of the unit in progress
unless OVERRIDE is true."
  `(call-with-compilation-unit (lambda () ,@forms) ,override))

(defun %report-compilation (input-file output start)
  "Print how long compiling INPUT-FILE took and how big its tape OUTPUT is."
  (let ((seconds (/ (- (get-internal-real-time) start)
                    (float internal-time-units-per-second 1d0)))
        (size (with-open-file (stream output :element-type '(unsigned-byte 8))
                (file-length stream))))
    (format t "~&; compiled ~A in ~,3F sec to ~:D bytes~%"
            (namestring input-file) seconds size)))

(defun compile-file (input-file &key output-file (verbose *compile-verbose*)
                                     (print *compile-print*) (external-format ':utf-8))
  "Compile the source file INPUT-FILE to a tape file, by default of the same name
with the type tape. Return the tape's truename, whether there were warnings,
and whether there were warnings other than style warnings. Defining forms and
compiled functions record INPUT-FILE (rewritten through
MISER-EXT:*SOURCE-TRACKING-TRANSLATIONS*) and the file position of each
top-level form according to MISER-EXT:*SOURCE-TRACKING-POLICY*. An optimize
proclamation that the file makes at compile time applies to the rest of the
file, and ends when COMPILE-FILE returns. VERBOSE prints the file's name before
compiling; PRINT prints how long compiling took and the size of the tape."
  (let ((output (%output-pathname input-file output-file))
        (truename (truename input-file))
        (warnings-p nil)
        (failure-p nil)
        (start (get-internal-real-time))
        (*operations* '()))
    (when verbose
      (format t "~&; compiling ~A~%" (namestring input-file)))
    (let ((*package* *package*)
          (*readtable* *readtable*)
          (prim:*policy* prim:*policy*)
          (*gensym-counter* 0)
          (*compile-file-pathname* (pathname input-file))
          (*compile-file-truename* truename)
          (codegen:*source-file* (record-source-file input-file truename))
          (convert:*load-time-value-hook* '%load-time-value)
          (tape:*load-form-compiler* '%load-form-template)
          #-(or miser-xc-host miser-no-clos) (miser-internal/clos/metaobjects:*compile-time-classes* '())
          (environment (env:augment-environment nil)))
      (flet ((observe-warning (condition)
               (setf warnings-p t)
               (unless (typep condition 'style-warning)
                 (setf failure-p t)))
             (run ()
               (call-with-compilation-unit
                (lambda ()
                  (with-open-file (stream input-file :external-format external-format)
                    (loop
                      (cond ((source-tracking-enabled-p)
                             (let* ((*source-positions* (make-hash-table :test 'eq))
                                    (*form-position* nil)
                                    (form (let ((*source-stream* stream)) (read stream nil stream))))
                               (when (eq form stream)
                                 (return))
                               (let ((codegen:*source-position*
                                       (or (gethash form *source-positions*) *form-position*)))
                                 (%process form environment nil))))
                            (t
                             (let ((form (read stream nil stream)))
                               (when (eq form stream)
                                 (return))
                               (let ((codegen:*source-position* nil)
                                     (*source-positions* nil))
                                 (%process form environment nil)))))))
                  (tape:write-tape output (reverse *operations*))))))
        #-miser-xc-host
        (let ((miser-internal/conditions/signals:*warning-observers*
                (cons #'observe-warning miser-internal/conditions/signals:*warning-observers*)))
          (run))
        #+miser-xc-host
        (handler-bind ((warning #'observe-warning))
          (run))))
    (when print
      (%report-compilation input-file output start))
    (values (truename output) warnings-p failure-p)))
