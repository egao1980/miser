(defpackage #:miser-internal/compiler/env
  (:use #:cl)
  (:local-nicknames (#:prim #:miser-internal/kernel/primitives))
  (:export
   #:environment
   #:environment-p
   #:environment-variables
   #:augment-environment
   #:lookup-variable
   #:lookup-function
   #:lookup-block
   #:lookup-tag
   #:null-lexical-environment-p
   #:inline-status
   #:policy
   #:policy-environment
   #:macro-binding
   #:make-macro-binding
   #:macro-binding-p
   #:macro-binding-expander
   #:macro-binding-definition
   #:symbol-macro-binding
   #:make-symbol-macro-binding
   #:symbol-macro-binding-p
   #:symbol-macro-binding-expansion
   #:special-binding-p
   #:make-special-binding
   #:special-binding-type
   #:*evaluator*
   #:eval-in-environment)
  (:documentation
   "Lexical environments and macro expansion.

An environment records the lexical variables, symbol macros, and special
declarations in scope, the local functions and macros, and the blocks and
tags. NIL is the null lexical environment. Environments are the &environment
objects that macro functions receive, and this file defines MACRO-FUNCTION,
COMPILER-MACRO-FUNCTION, MACROEXPAND-1, MACROEXPAND, *MACROEXPAND-HOOK*, and
CONSTANTP over them and the global environment."))

(in-package #:miser-internal/compiler/env)

(defstruct (environment (:constructor %make-environment))
  "A lexical environment. Each list holds (name . binding) entries, innermost
first, except INLINE, keyed by global function name or local binding, and
POLICY, whose entries are (quality . value)."
  (variables '())
  (functions '())
  (blocks '())
  (tags '())
  (inline '())
  (policy '()))

(defstruct (macro-binding (:constructor make-macro-binding (expander &optional definition)))
  "A local macro, and the MACROLET definition, (name lambda-list . body), that
made it."
  expander definition)

(defstruct (symbol-macro-binding (:constructor make-symbol-macro-binding (expansion)))
  "A symbol macro."
  expansion)

(defun special-binding-p (binding)
  "True if BINDING is the binding of a special variable, which a special
declaration or the binding of a special variable makes."
  (or (eq binding ':special)
      (and (consp binding) (eq (car binding) ':special))))

(defun make-special-binding (&optional type)
  "Return the binding of a special variable by a form that declares its type to
be TYPE, or declares no type if TYPE is NIL."
  (cond (type (cons ':special type))
        (t ':special)))

(defun special-binding-type (binding)
  "Return the type that the binding of a special variable BINDING declares, or NIL."
  (and (consp binding) (cdr binding)))

(defun augment-environment (environment &key variables functions blocks tags inline policy)
  "Return ENVIRONMENT with the entries VARIABLES, FUNCTIONS, BLOCKS, TAGS,
INLINE, and POLICY added in front."
  (let ((environment (or environment (%make-environment))))
    (%make-environment
     :variables (append variables (environment-variables environment))
     :functions (append functions (environment-functions environment))
     :blocks (append blocks (environment-blocks environment))
     :tags (append tags (environment-tags environment))
     :inline (append inline (environment-inline environment))
     :policy (append policy (environment-policy environment)))))

(defun %lookup (name entries)
  "Return the binding of NAME in ENTRIES, (name . binding) entries innermost
first, and true, or NIL and NIL if there is none."
  (cond ((symbolp name)
         ;; A symbol is EQUAL only to itself.
         (dolist (entry entries (values nil nil))
           (when (eq (car entry) name)
             (return (values (cdr entry) t)))))
        (t (let ((entry (assoc name entries :test 'equal)))
             (values (cdr entry) (and entry t))))))

(defun lookup-variable (environment name)
  "Return the innermost binding of the variable NAME, or NIL."
  (and environment (values (%lookup name (environment-variables environment)))))

(defun lookup-function (environment name)
  "Return the innermost binding of the function NAME, or NIL."
  (and environment (values (%lookup name (environment-functions environment)))))

(defun lookup-block (environment name)
  "Return the innermost block named NAME, or NIL."
  (and environment (values (%lookup name (environment-blocks environment)))))

(defun lookup-tag (environment name)
  "Return the innermost tag named NAME, or NIL."
  (and environment (values (%lookup name (environment-tags environment)))))

(defun null-lexical-environment-p (environment)
  "True if ENVIRONMENT binds no variables, symbol macros, functions, or macros,
though it may have declarations."
  (or (null environment)
      (and (null (environment-variables environment))
           (null (environment-functions environment)))))

(defun inline-status (environment name &optional (binding (lookup-function environment name)))
  "Return INLINE or NOTINLINE for the binding of NAME in ENVIRONMENT, or NIL.
Pass NIL for BINDING for the global function, even where a local one shadows it."
  (or (and environment (%lookup (or binding name) (environment-inline environment)))
      (and (null binding) (prim:%global-inline name))))

(defun policy (environment quality)
  "Return the value, from 0 to 3, of the optimize QUALITY in ENVIRONMENT."
  (let ((entry (or (and environment (assoc quality (environment-policy environment)))
                   (assoc quality (prim:%global-policy)))))
    (cond (entry (cdr entry))
          (t 1))))

(defun policy-environment (environment)
  "Keep the caller's optimization policy, but none of its lexical bindings."
  (when (and environment (environment-policy environment))
    (%make-environment :policy (environment-policy environment))))

(defun %debug-quality (environment)
  (policy (and (environment-p environment) environment) 'debug))

(setq miser-internal/kernel/early-macros:*debug-quality-hook* '%debug-quality)

(defvar *macroexpand-hook* 'funcall
  "The function that calls macro expanders.")

(defun macro-function (symbol &optional environment)
  "Return the expander of the macro SYMBOL in ENVIRONMENT, or NIL."
  (multiple-value-bind (binding foundp)
      (and environment (%lookup symbol (environment-functions environment)))
    (cond ((macro-binding-p binding) (macro-binding-expander binding))
          (foundp nil)
          (t (prim:%global-macro symbol)))))

(defun (setf macro-function) (expander symbol &optional environment)
  "Make EXPANDER the global macro function of SYMBOL, which then no longer names
a function. ENVIRONMENT must be NIL."
  (declare (ignore environment))
  (prim:%defmacro symbol expander)
  expander)

(defun compiler-macro-function (name &optional environment)
  "Return the compiler macro of the function NAME in ENVIRONMENT, or NIL."
  (cond ((and environment (nth-value 1 (%lookup name (environment-functions environment)))) nil)
        (t (prim:%global-compiler-macro name))))

(defun (setf compiler-macro-function) (expander name &optional environment)
  "Make EXPANDER, or NIL for none, the global compiler macro of the function NAME.
ENVIRONMENT must be NIL."
  (declare (ignore environment))
  (prim:%define-compiler-macro name expander)
  expander)

(defun %symbol-expansion (symbol environment)
  "Return the expansion of SYMBOL as a symbol macro and true, or NIL and NIL. A
binding of SYMBOL as a variable, or a special declaration of it, shadows a
global symbol macro, as it does in CONVERT."
  (multiple-value-bind (binding foundp)
      (and environment (%lookup symbol (environment-variables environment)))
    (cond ((symbol-macro-binding-p binding) (values (symbol-macro-binding-expansion binding) t))
          (foundp (values nil nil))
          (t (prim:%global-symbol-macro symbol)))))

(defun %symbol-macro-function (expansion)
  "Return the expansion function of a symbol macro that expands to EXPANSION."
  (lambda (form environment)
    (declare (ignore form environment))
    expansion))

(defun macroexpand-1 (form &optional environment)
  "Expand FORM once if it is a macro form or a symbol macro, by calling its
expansion function through *MACROEXPAND-HOOK*. Return the expansion and true,
or FORM and NIL."
  (cond ((and (symbolp form) form)
         (multiple-value-bind (expansion foundp) (%symbol-expansion form environment)
           (cond (foundp (values (funcall *macroexpand-hook* (%symbol-macro-function expansion)
                                          form environment)
                                 t))
                 (t (values form nil)))))
        ((and (consp form) (symbolp (first form)))
         (let ((expander (macro-function (first form) environment)))
           (cond (expander (values (funcall *macroexpand-hook* expander form environment) t))
                 (t (values form nil)))))
        (t (values form nil))))

(defun macroexpand (form &optional environment)
  "Expand FORM repeatedly until it is not a macro form. Return the expansion and
whether FORM was a macro form."
  (let ((expandedp nil))
    (loop
      (multiple-value-bind (expansion again) (macroexpand-1 form environment)
        (unless again
          (return (values form expandedp)))
        (setf form expansion
              expandedp t)))))

(defun constantp (form &optional environment)
  "True if FORM is a constant form: a self-evaluating object, a quoted object, or
a constant variable that ENVIRONMENT does not shadow."
  (cond ((consp form) (and (eq (first form) 'quote) (consp (rest form)) (null (cddr form))))
        ((not (symbolp form)) t)
        ((or (keywordp form) (eq form t) (eq form nil)) t)
        ;; Only the compiler, which stripping can remove, makes environments.
        ((and environment (lookup-variable environment form)) nil)
        (t (nth-value 1 (prim:%global-constant form)))))

(defun %environment-form (entry form)
  "Return FORM inside a form that makes ENTRY, an entry of a lexical environment,
for evaluation, if it is a local macro or a symbol macro, or else FORM."
  (let ((binding (cdr entry)))
    (cond ((and (macro-binding-p binding) (macro-binding-definition binding))
           `(macrolet (,(macro-binding-definition binding)) ,form))
          ((symbol-macro-binding-p binding)
           `(symbol-macrolet ((,(car entry) ,(symbol-macro-binding-expansion binding))) ,form))
          (t form))))

(defun in-environment (form environment)
  "Return FORM inside forms that give it the local macros and symbol macros of
ENVIRONMENT, for evaluation, as compile-time code and the expanders of local
macros need. Local variables and functions, which such code may not refer
to, are left out, as are special declarations, which make no difference to
it."
  (cond ((null environment) form)
        (t (dolist (entry (environment-functions environment))
             (setf form (%environment-form entry form)))
           (dolist (entry (environment-variables environment) form)
             (setf form (%environment-form entry form))))))

(defvar *evaluator* nil
  "A function of a form and an environment that evaluates the form with the
local macros and symbol macros of the environment, which Miser's EVAL sets,
or NIL to evaluate the form with EVAL inside forms that define them, as the
cross-compiler, which uses its host's EVAL, does.")

(defun %macros-only (environment)
  "Return an environment with the local macros, symbol macros, and optimize
policy of ENVIRONMENT, without its local variables, functions, and other
declarations, which code evaluated at compile time may not refer to."
  (and environment
       (augment-environment
        nil
        :functions (remove-if-not (lambda (entry) (macro-binding-p (cdr entry)))
                                  (environment-functions environment))
        :variables (remove-if-not (lambda (entry) (symbol-macro-binding-p (cdr entry)))
                                  (environment-variables environment))
        :policy (environment-policy environment))))

(defun eval-in-environment (form environment)
  "Evaluate FORM at compile time, with the local macros and symbol macros of
ENVIRONMENT, whose expanders are not compiled again. *GENSYM-COUNTER* is left
as it was, so that the names of the gensyms in the compiled code do not depend
on the host's EVAL and macros."
  (let ((*gensym-counter* *gensym-counter*))
    (cond (*evaluator* (funcall *evaluator* form (%macros-only environment)))
          (t (eval (in-environment form environment))))))
