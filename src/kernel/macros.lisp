(defpackage #:miser-internal/kernel/macros
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/kernel/early-macros
                #:parse-body #:macro-expander #:source-location-arguments
                #:*destructuring-error-type*)
  (:documentation
   "More macros of COMMON-LISP for the kernel: iteration, case dispatch on types
and keys, multiple values, and the definers of symbol and compiler macros.

Like early-macros.lisp, this file is loaded into the host and cross-compiled,
so its expanders use only standard functions and functions defined here."))

(in-package #:miser-internal/kernel/macros)

;;;; Definers

(defmacro define-symbol-macro (name expansion &environment env)
  "Define NAME as a global symbol macro that expands to EXPANSION."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (%define-symbol-macro ',name ',expansion ,@(source-location-arguments env))))

(defmacro define-compiler-macro (name lambda-list &body body)
  "Define the compiler macro of the function NAME. Its lambda list receives the
arguments of a call of NAME, or of (funcall #'name ...)."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (%define-compiler-macro ',name ,(macro-expander name lambda-list body t))))

;;;; Assignment and iteration

(defun %symbol-macro-in-p (pairs environment)
  "True if every variable of PAIRS is a symbol and at least one is a symbol
macro in ENVIRONMENT."
  (let ((found nil))
    (loop
      (when (null pairs)
        (return found))
      (unless (symbolp (car pairs))
        (return nil))
      (unless found
        (multiple-value-bind (expansion expandedp) (macroexpand-1 (car pairs) environment)
          (declare (ignore expansion))
          (when expandedp
            (setq found t))))
      (setq pairs (cdr (cdr pairs))))))

(defmacro psetq (&rest pairs &environment environment)
  "Assign the values of the forms to the variables, in parallel."
  ;; The subforms of the places are evaluated in order with the values.
  (when (%symbol-macro-in-p pairs environment)
    (return-from psetq `(psetf ,@pairs)))
  (let ((bindings '())
        (assignments '()))
    (loop
      (when (null pairs)
        (return))
      (let ((temporary (gensym "NEW")))
        (push (list temporary (car (cdr pairs))) bindings)
        (push (car pairs) assignments)
        (push temporary assignments))
      (setq pairs (cdr (cdr pairs))))
    `(let ,(reverse bindings)
       (setq ,@(reverse assignments))
       nil)))

(defun %do-expansion (parallel bindings end body)
  "Return the expansion of DO, if PARALLEL, or else DO*."
  (multiple-value-bind (declarations forms) (parse-body body)
    (let ((top (gensym "TOP"))
          (steps '()))
      (dolist (binding bindings)
        (when (and (consp binding) (cdr (cdr binding)))
          (push (car binding) steps)
          (push (car (cdr (cdr binding))) steps)))
      `(block nil
         (,(if parallel 'let 'let*)
          ,(mapcar (lambda (binding)
                     (cond ((consp binding) (list (car binding) (car (cdr binding))))
                           (t binding)))
                   bindings)
          ,@declarations
          (tagbody
             ,top
             (when ,(car end)
               (return-from nil (progn ,@(cdr end))))
             (tagbody ,@forms)
             (,(if parallel 'psetq 'setq) ,@(reverse steps))
             (go ,top)))))))

(defmacro do (bindings end &body body)
  "Iterate with BINDINGS, stepped in parallel, until the test of END is true."
  (%do-expansion t bindings end body))

(defmacro do* (bindings end &body body)
  "Iterate with BINDINGS, stepped in sequence, until the test of END is true."
  (%do-expansion nil bindings end body))

(defmacro prog (bindings &body body)
  "Bind BINDINGS in parallel around a TAGBODY of BODY, in a block named NIL."
  (multiple-value-bind (declarations forms) (parse-body body)
    `(block nil (let ,bindings ,@declarations (tagbody ,@forms)))))

(defmacro prog* (bindings &body body)
  "Bind BINDINGS in sequence around a TAGBODY of BODY, in a block named NIL."
  (multiple-value-bind (declarations forms) (parse-body body)
    `(block nil (let* ,bindings ,@declarations (tagbody ,@forms)))))

;;;; Multiple values

(defmacro nth-value (n form)
  "Return value number N of FORM."
  (cond ((and (integerp n) (<= 0 n 15))
         ;; Bind the values rather than consing a list of them.
         (let ((variables '()))
           (dotimes (i (+ n 1))
             (push (gensym "VALUE") variables))
           `(multiple-value-bind ,(reverse variables) ,form
              (declare (ignore ,@(rest variables)))
              ,(first variables))))
        (t `(nth ,n (multiple-value-list ,form)))))

(defmacro multiple-value-setq (variables form)
  "Assign the values of FORM to VARIABLES, and return the first value."
  (let ((tail variables))
    (loop
      (when (null tail)
        (return))
      (unless (and (consp tail) (symbolp (car tail)))
        (error (cond ((boundp '*destructuring-error-type*)
                      (symbol-value '*destructuring-error-type*))
                     (t 'simple-error))
               :format-control "~S is not a proper list of symbols."
               :format-arguments (list variables)))
      (setq tail (cdr tail))))
  (cond ((null variables) `(values ,form))
        (t `(values (setf (values ,@variables) ,form)))))

;;;; Dispatch

(defun %case-keys (clauses)
  "Return the keys of CLAUSES, a list of CASE clauses."
  (let ((keys '()))
    (dolist (clause clauses)
      (cond ((listp (car clause)) (setq keys (append keys (car clause))))
            (t (setq keys (append keys (list (car clause)))))))
    keys))

(defmacro ecase (keyform &rest clauses)
  "Like CASE, but signal a TYPE-ERROR if no clause matches. T and OTHERWISE are
keys like any other."
  (let ((key (gensym "KEY")))
    `(let ((,key ,keyform))
       (case ,key
         ,@(mapcar (lambda (clause)
                     (cond ((listp (car clause)) clause)
                           (t (cons (list (car clause)) (cdr clause)))))
                   clauses)
         (otherwise (error 'type-error :datum ,key
                                       :expected-type '(member ,@(%case-keys clauses))))))))

(defun %typecase-clauses (key clauses)
  (mapcar (lambda (clause)
            (cons (cond ((member (car clause) '(t otherwise)) t)
                        (t `(typep ,key ',(car clause))))
                  (or (cdr clause) '(nil))))
          clauses))

(defmacro typecase (keyform &rest clauses)
  "Evaluate the forms of the first clause whose type the value of KEYFORM has."
  (let ((key (gensym "KEY")))
    `(let ((,key ,keyform))
       (cond ,@(%typecase-clauses key clauses)))))

(defmacro etypecase (keyform &rest clauses)
  "Like TYPECASE, but signal a TYPE-ERROR if no clause matches."
  (let ((key (gensym "KEY")))
    `(let ((,key ,keyform))
       (cond ,@(%typecase-clauses key clauses)
             (t (error 'type-error :datum ,key
                                   :expected-type '(or ,@(mapcar 'car clauses))))))))

;;;; Checks

(defmacro check-type (place type &optional type-string)
  "Signal a TYPE-ERROR unless the value of PLACE is of TYPE. This serves the
files before the condition system, whose CHECK-TYPE replaces it with one that
offers a STORE-VALUE restart (src/conditions/signals.lisp)."
  (declare (ignore type-string))
  (let ((value (gensym "VALUE")))
    `(let ((,value ,place))
       (unless (typep ,value ',type)
         (error 'type-error :datum ,value :expected-type ',type))
       nil)))
