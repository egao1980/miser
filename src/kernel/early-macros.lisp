(defpackage #:miser-internal/kernel/early-macros
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-ext #:defglobal #:*source-tracking-policy*)
  (:export
   #:parse-body
   #:section-parameters
   #:macro-expander
   #:debug-lambda-list
   #:*package-lock-hook*
   #:check-package-lock
   #:*destructuring-error-type*
   #:*debug-quality-hook*
   #:debug-quality
   #:*definition-sources-enabled*
   #:source-tracking-enabled-p
   #:source-tracking-for-debug-p
   #:source-location-arguments)
  (:documentation
   "The first macros of COMMON-LISP: DEFMACRO, DEFUN, DEFPACKAGE, IN-PACKAGE, and
the macros that the kernel needs.

The build loads this file into the host, which records the macros in the
cross-compiler's environment, and then cross-compiles it, so the same
definitions expand target code at build time and are part of Miser. The
expanders run in the host, so they use only functions defined here or
standard ones."))

(in-package #:miser-internal/kernel/early-macros)

;;; The host compiles the expanders that MACRO-EXPANDER makes, so it must know
;;; their DEBUG-LAMBDA-LIST declarations, which Miser's compiler records.
#+miser-xc-host
(declaim (declaration debug-lambda-list))

;;;; Package locks

(defvar *package-lock-hook* nil
  "A function of a description of a definition and the name it defines, which
signals an error if the definition violates a package lock, or NIL. The
package system sets it.")

(defvar *source-tracking-policy* t
  "Controls whether COMPILE-FILE, COMPILE-AND-LOAD-STRING, LOAD, and EVAL
record source name and position metadata for definitions.

  T           Always record source locations, regardless of DEBUG quality.
  (DEBUG n)   Record only when the effective DEBUG quality is at least n (0..3).
  NIL         Never record source locations, regardless of DEBUG quality.

Set or bind this to NIL or '(DEBUG n) to omit source locations from newly
compiled code, tapes, and definitions to save space and avoid embedding
source pathnames. Lambda lists, docstrings, and DEBUG 2/3 frame information
continue to follow the DEBUG optimize quality. To rewrite recorded source paths
to portable directories, see *SOURCE-TRACKING-TRANSLATIONS* and
*SOURCE-LOOKUP-TRANSLATIONS*. To remove already-recorded source locations when
saving a world or executable, strip :SOURCE-LOCATIONS (level 1 or higher, or
:KEEP-SOURCE-LOCATIONS NIL).")

(defvar *source-file* nil
  "The name of the source being compiled or loaded, or NIL.")

(defvar *source-position* nil
  "The position of the form being compiled or loaded, or NIL.")

(defvar *definition-sources-enabled* t
  "True while definition source metadata is active. Stripping sets it to NIL
when removing :SOURCE-LOCATIONS.")

(defvar *debug-quality-hook* nil
  "A function of a macro environment returning its effective DEBUG optimize
quality, or NIL before the compiler installs it.")

(defun %definition-sources-enabled-p ()
  (or (not (boundp '*definition-sources-enabled*)) *definition-sources-enabled*))

(defun debug-quality (&optional environment)
  "Return the effective DEBUG optimize quality in ENVIRONMENT (default 1)."
  (let ((hook (and (boundp '*debug-quality-hook*) *debug-quality-hook*)))
    (cond (hook (funcall hook environment))
          (t (let ((entry (assoc 'debug (%global-policy))))
               (cond (entry (cdr entry))
                     (t 1)))))))

(defun %source-tracking-threshold ()
  "Validate *SOURCE-TRACKING-POLICY* and return its minimum DEBUG quality
(0 for T, n for (DEBUG n), or NIL for NIL)."
  (let ((policy (cond ((boundp '*source-tracking-policy*) *source-tracking-policy*)
                      (t t))))
    (cond ((eq policy t) 0)
          ((null policy) nil)
          ((and (consp policy)
                (eq (car policy) 'debug)
                (consp (cdr policy))
                (null (cdr (cdr policy)))
                (integerp (car (cdr policy)))
                (<= 0 (car (cdr policy)) 3))
           (car (cdr policy)))
          (t (error 'type-error
                    :datum policy
                    :expected-type '(or boolean (cons (eql debug) (cons (integer 0 3) null))))))))

(defun source-tracking-enabled-p ()
  "Validate *SOURCE-TRACKING-POLICY* and return true unless it is NIL or
definition sources have been stripped."
  (and (%definition-sources-enabled-p)
       (not (null (%source-tracking-threshold)))))

(defun source-tracking-for-debug-p (debug-quality)
  "True if *SOURCE-TRACKING-POLICY* records source locations at DEBUG-QUALITY
and definition sources have not been stripped."
  (and (%definition-sources-enabled-p)
       (let ((threshold (%source-tracking-threshold)))
         (and threshold (>= debug-quality threshold)))))

(defun source-location-arguments (&optional environment)
  "Return ((%source-file file) position) for the form being compiled or loaded,
or NIL when no source file is active, definition sources are disabled, or
*SOURCE-TRACKING-POLICY* disables recording in ENVIRONMENT."
  (let ((file (and (boundp '*source-file*) *source-file*))
        (position (and (boundp '*source-position*) *source-position*))
        (threshold (and (%definition-sources-enabled-p) (%source-tracking-threshold))))
    (cond ((and file threshold
                (or (= threshold 0)
                    (>= (debug-quality environment) threshold)))
           (list `(%source-file ,file) position))
          (t '()))))

(defun source-location-form (name kind &optional environment)
  "Return a form that records NAME's source location as KIND, or clears it when
no source file is active or DEBUG is 0 in ENVIRONMENT."
  (let ((arguments (source-location-arguments environment)))
    `(%set-definition-source ',name ',kind ,(car arguments) ,(car (cdr arguments)))))

(defun check-package-lock (operation name)
  "Call *PACKAGE-LOCK-HOOK*, if it is set, with OPERATION and NAME."
  ;; Definitions run at cold init before the DEFVAR above.
  (let ((hook (and (boundp '*package-lock-hook*) (symbol-value '*package-lock-hook*))))
    (when hook
      (funcall hook operation name))))

;;;; Bodies and destructuring

(defun parse-body (body &optional documentation-allowed)
  "Return the declarations at the start of BODY, as DECLARE forms, the forms
after them, and, if DOCUMENTATION-ALLOWED, the docstring among them."
  (let ((declarations '())
        (documentation nil))
    (loop
      (let ((item (car body)))
        (cond ((and (consp item) (eq (car item) 'declare)) (push item declarations))
              ((and documentation-allowed (stringp item) (cdr body) (null documentation))
               (setq documentation item))
              (t (return))))
      (setq body (cdr body)))
    (values (reverse declarations) body documentation)))

(defvar *destructuring-error-type* 'simple-error
  "The type of the error that a list that does not match a destructuring lambda
list signals: a subtype of SIMPLE-ERROR, which the condition system makes its
SIMPLE-PROGRAM-ERROR.")

(defun %destructuring-error (pattern value)
  ;; Lists are destructured at cold init before the DEFVAR above.
  (error (cond ((boundp '*destructuring-error-type*) (symbol-value '*destructuring-error-type*))
               (t 'simple-error))
         :format-control "~S does not match the lambda list ~S."
         :format-arguments (list value pattern)))

(defun %required (list pattern whole)
  (cond ((consp list) (car list))
        (t (%destructuring-error pattern whole))))

(defun %check-end (list pattern whole)
  (when list
    (%destructuring-error pattern whole))
  nil)

(defun %key-value (plist key default)
  "Return the value of KEY in the property list PLIST, or DEFAULT."
  (loop
    (cond ((atom plist) (return default))
          ((eq (car plist) key) (return (car (cdr plist))))
          (t (setq plist (cdr (cdr plist)))))))

(defun %known-key-p (key keys)
  (loop
    (cond ((atom keys) (return nil))
          ((eq (car keys) key) (return t))
          (t (setq keys (cdr keys))))))

(defun %check-keys (plist keys pattern whole)
  "Signal an error if PLIST is not a property list of KEYS and :ALLOW-OTHER-KEYS,
which is always allowed (section 3.4.1.4.1 of the standard), unless it allows
other keys."
  (let ((tail plist))
    (loop
      (cond ((null tail) (return))
            ((atom (cdr tail)) (%destructuring-error pattern whole))
            (t (setq tail (cdr (cdr tail))))))
    (unless (%key-value plist ':allow-other-keys nil)
      (let ((tail plist))
        (loop
          (cond ((null tail) (return))
                ((not (or (eq (car tail) ':allow-other-keys) (%known-key-p (car tail) keys)))
                 (%destructuring-error pattern whole))
                (t (setq tail (cdr (cdr tail))))))))
    nil))

(defun %parameter (item)
  "Return the variable or pattern, default form, and supplied-p variable of an
&optional or &key ITEM."
  (cond ((consp item) (values (car item) (car (cdr item)) (car (cdr (cdr item)))))
        (t (values item nil nil))))

(defun %bind-pattern (pattern value whole)
  "Return let* bindings that bind PATTERN, a variable or a destructuring lambda
list, to VALUE, a symbol whose value is the list destructured as WHOLE. The
pattern NIL, an empty lambda list, binds nothing and accepts only NIL."
  (cond ((and (symbolp pattern) pattern) (list (list pattern value)))
        ((null pattern)
         (list (list (gensym "CHECK") (list '%check-end value nil whole))))
        (t (%destructure-bindings pattern value whole))))

(defun %end-check (rest keys key-p rest-p allow-other-keys lambda-list whole)
  "Return a let* binding that checks the end of the list REST that LAMBDA-LIST
destructures: its keys, KEYS, if KEY-P and not ALLOW-OTHER-KEYS, or else that
it ended, unless REST-P; or NIL."
  (cond (key-p
         (and (not allow-other-keys)
              (list (gensym "CHECK")
                    (list '%check-keys rest (list 'quote keys) (list 'quote lambda-list) whole))))
        ((not rest-p)
         (list (gensym "CHECK") (list '%check-end rest (list 'quote lambda-list) whole)))
        (t nil)))

(defun %destructure-bindings (lambda-list value whole)
  "Return let* bindings that bind the variables of the destructuring LAMBDA-LIST
to the parts of the value of the symbol VALUE. The end of the list is checked
before the &AUX variables are bound."
  (let ((rest (gensym "REST"))
        (bindings '())
        (state ':required)
        (keys '())
        (rest-p nil)
        (key-p nil)
        (allow-other-keys nil)
        (list lambda-list))
    (flet ((add (binding) (push binding bindings)))
      (add (list rest value))
      (when (eq (car list) '&whole)
        (setq bindings (append (reverse (%bind-pattern (car (cdr list)) value whole)) bindings)
              list (cdr (cdr list))))
      (loop
        (cond ((null list) (return))
              ((atom list)
               (add (list list rest))
               (setq rest-p t)
               (return)))
        (let ((item (car list)))
          (setq list (cdr list))
          (case item
            ((&optional) (setq state ':optional))
            ((&rest &body) (setq state ':rest))
            ((&key) (setq state ':key
                          rest-p t
                          key-p t))
            ((&allow-other-keys) (setq allow-other-keys t))
            ((&aux)
             (let ((check (%end-check rest keys key-p rest-p allow-other-keys lambda-list whole)))
               (when check
                 (add check)))
             (setq state ':aux))
            (otherwise
             (case state
               ((:required)
                (let ((part (gensym "PART")))
                  (add (list part (list '%required rest (list 'quote lambda-list) whole)))
                  (add (list rest (list 'cdr rest)))
                  (setq bindings (append (reverse (%bind-pattern item part whole)) bindings))))
               ((:optional)
                (multiple-value-bind (pattern default supplied) (%parameter item)
                  (let ((part (gensym "PART")))
                    (add (list part (list 'if rest (list 'car rest) default)))
                    (when supplied
                      (add (list supplied (list 'if rest t nil))))
                    (add (list rest (list 'cdr rest)))
                    (setq bindings (append (reverse (%bind-pattern pattern part whole))
                                           bindings)))))
               ((:rest)
                (setq rest-p t)
                (setq bindings (append (reverse (%bind-pattern item rest whole)) bindings)))
               ((:key)
                (multiple-value-bind (spec default supplied) (%parameter item)
                  (let* ((keyword (cond ((consp spec) (car spec))
                                        (t (intern (symbol-name spec) '#:keyword))))
                         (pattern (cond ((consp spec) (car (cdr spec)))
                                        (t spec)))
                         (marker (gensym "MISSING"))
                         (part (gensym "PART")))
                    (push keyword keys)
                    (add (list marker (list 'quote marker)))
                    (add (list part (list '%key-value rest (list 'quote keyword) marker)))
                    (when supplied
                      (add (list supplied (list 'if (list 'eq part marker) nil t))))
                    (add (list part (list 'if (list 'eq part marker) default part)))
                    (setq bindings (append (reverse (%bind-pattern pattern part whole))
                                           bindings)))))
               (otherwise
                (multiple-value-bind (variable init) (%parameter item)
                  (add (list variable init)))))))))
      (unless (eq state ':aux)
        (let ((check (%end-check rest keys key-p rest-p allow-other-keys lambda-list whole)))
          (when check
            (add check)))))
    (reverse bindings)))

(defun destructure (lambda-list value body)
  "Return a form that binds the variables of the destructuring LAMBDA-LIST to the
parts of VALUE, a symbol whose value is the list, around BODY, a list of forms
that may start with declarations."
  (let ((bindings (%destructure-bindings lambda-list value value)))
    (list* 'let* bindings
           (list 'declare (cons 'ignorable (mapcar 'car bindings)))
           body)))

(defun %macro-lambda-list (lambda-list)
  "Return LAMBDA-LIST without &whole and &environment, and their variables."
  (let ((whole nil)
        (environment nil)
        (result '())
        (tail lambda-list))
    (when (eq (car tail) '&whole)
      (setq whole (car (cdr tail))
            tail (cdr (cdr tail))))
    (loop
      (cond ((atom tail) (return))
            ((eq (car tail) '&environment)
             (setq environment (car (cdr tail))
                   tail (cdr (cdr tail))))
            (t (push (car tail) result)
               (setq tail (cdr tail)))))
    (values (nreconc result tail) whole environment)))

(defun %block-name (name)
  (cond ((consp name) (car (cdr name)))
        (t name)))

(defun macro-expander (name lambda-list body &optional compiler-macro-p)
  "Return a NAMED-LAMBDA form for the expander of the macro NAME, with its
docstring, if any, kept in the body, and a DEBUG-LAMBDA-LIST declaration of
LAMBDA-LIST, which debug info records as the expander's lambda list. A &whole
parameter may be a destructuring pattern. The expander of a compiler macro, if
COMPILER-MACRO-P, destructures the arguments of a (funcall #'name ...) form
too."
  (multiple-value-bind (parameters whole environment) (%macro-lambda-list lambda-list)
    (multiple-value-bind (declarations forms documentation) (parse-body body t)
      (let* ((form (cond ((and whole (symbolp whole)) whole)
                         (t (gensym "FORM"))))
             (env (or environment (gensym "ENVIRONMENT")))
             (arguments (gensym "ARGUMENTS"))
             (binding (destructure parameters arguments
                                   (append declarations
                                           (list (list* 'block (%block-name name) forms))))))
        (list* 'named-lambda name (list form env)
               (append (cond (documentation (list documentation)))
                       (list (list 'declare (list 'ignorable form env)
                                   (list 'debug-lambda-list lambda-list))
                             (list 'let (list (list arguments
                                                    (cond (compiler-macro-p
                                                           `(cond ((eq (car ,form) 'funcall)
                                                                   (cdr (cdr ,form)))
                                                                  (t (cdr ,form))))
                                                          (t (list 'cdr form)))))
                                   (cond ((consp whole) (destructure whole form (list binding)))
                                         (t binding))))))))))

;;;; Definitions

(defmacro defmacro (name lambda-list &body body)
  "Define NAME as a macro, at compile time as well as load time."
  (list 'eval-when '(:compile-toplevel :load-toplevel :execute)
        (list '%defmacro (list 'quote name) (macro-expander name lambda-list body))))

(defmacro lambda (&whole form lambda-list &body body)
  "A lambda expression as a form is the function it names."
  (declare (ignore lambda-list body))
  (list 'function form))

(defmacro defun (name lambda-list &body body)
  "Define NAME as a global function."
  (multiple-value-bind (declarations forms documentation) (parse-body body t)
    `(%defun ',name (named-lambda ,name ,lambda-list
                      ,@(cond (documentation (list documentation)))
                      ,@declarations
                      (block ,(%block-name name) ,@forms)))))

(defun %names (designators)
  (mapcar 'string designators))

(defun %package-option (option)
  "Return the normalized form of the defpackage OPTION, a list (key value), or NIL."
  (case (car option)
    ((:nicknames :use :shadow :intern :export) (list (car option) (%names (cdr option))))
    ((:import-from :shadowing-import-from) (list (car option) (%names (cdr option))))
    ((:local-nicknames) (list ':local-nicknames (mapcar '%names (cdr option))))
    ((:documentation :size) (list (car option) (car (cdr option))))
    (otherwise nil)))

(defmacro defpackage (name &rest options &environment env)
  "Define the package NAME."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (%defpackage ,(string name) ',(mapcan '%package-option options)
                  ,@(source-location-arguments env))))

(defmacro in-package (name)
  "Make the package NAME the current package."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (%in-package ,(string name))))

(defmacro declaim (&rest specifications)
  "Proclaim SPECIFICATIONS at compile time as well as load time."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     ,@(mapcar (lambda (specification) `(proclaim ',specification)) specifications)))

(defun %variable-documentation (name documentation)
  "Return the forms that record DOCUMENTATION, a string or NIL, as the
documentation of the variable NAME."
  (cond (documentation
         `((%set-documentation ',name 'variable (%cold-string ,documentation))))
        (t '())))

(defmacro defvar (name &optional (value nil value-p) documentation &environment env)
  "Proclaim NAME special and, if it has no value in the current dynamic
environment, set it to VALUE."
  `(progn
     (declaim (special ,name))
     ,@(when value-p
         `((when (%unboundp (%primitive 'symbol-value ',name))
             (setq ,name ,value))))
     ,@(%variable-documentation name documentation)
     ,(source-location-form name ':variable env)
     ',name))

(defmacro defparameter (name value &optional documentation &environment env)
  "Proclaim NAME special and set it to VALUE."
  `(progn
     (declaim (special ,name))
     (setq ,name ,value)
     ,@(%variable-documentation name documentation)
     ,(source-location-form name ':variable env)
     ',name))

(defmacro defconstant (name value &optional documentation &environment env)
  "Define NAME as a constant with VALUE."
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (%defconstant ',name ,value ,@(source-location-arguments env)))
     ,@(%variable-documentation name documentation)
     ',name))

(defmacro defglobal (name value &optional documentation &environment env)
  "Define NAME as a global variable, shared by all threads and never bound
locally or dynamically, and set it to VALUE if it is not already bound. Global
variables cannot be declared or proclaimed special, defined as constants or
symbol macros, or made unbound."
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (%proclaim-global ',name))
     (%init-global ',name (lambda () ,value))
     ,@(%variable-documentation name documentation)
     ,(source-location-form name ':variable env)
     ',name))

;;;; Control

(defmacro when (test &body forms)
  "Evaluate FORMS if TEST is true."
  (list 'if test (cons 'progn forms) nil))

(defmacro unless (test &body forms)
  "Evaluate FORMS if TEST is false."
  (list 'if test nil (cons 'progn forms)))

(defmacro cond (&rest clauses)
  "Evaluate the forms of the first clause whose test is true."
  (cond ((null clauses) nil)
        ((null (cdr (car clauses)))
         (let ((value (gensym "VALUE")))
           `(let ((,value ,(car (car clauses))))
              (if ,value ,value (cond ,@(cdr clauses))))))
        (t (list 'if (car (car clauses))
                 (cons 'progn (cdr (car clauses)))
                 (cons 'cond (cdr clauses))))))

(defmacro and (&rest forms)
  "Evaluate FORMS until one is false."
  (cond ((null forms) t)
        ((null (cdr forms)) (car forms))
        (t `(if ,(car forms) (and ,@(cdr forms)) nil))))

(defmacro or (&rest forms)
  "Evaluate FORMS until one is true, and return its value."
  (cond ((null forms) nil)
        ((null (cdr forms)) (car forms))
        (t (let ((value (gensym "VALUE")))
             `(let ((,value ,(car forms)))
                (if ,value ,value (or ,@(cdr forms))))))))

(defun %case-test (key keys)
  "Return a form that is true if the value of the variable KEY is one of KEYS,
a list of keys, or a key other than NIL, which designates the empty list."
  (cond ((listp keys) `(or ,@(mapcar (lambda (k) `(eql ,key ',k)) keys)))
        (t `(eql ,key ',keys))))

(defmacro case (keyform &rest clauses)
  "Evaluate the forms of the first clause whose keys include the value of KEYFORM."
  (let ((key (gensym "KEY")))
    `(let ((,key ,keyform))
       (cond ,@(mapcar (lambda (clause)
                         (cons (cond ((member (car clause) '(t otherwise)) t)
                                     (t (%case-test key (car clause))))
                               (or (cdr clause) '(nil))))
                       clauses)))))

(defmacro prog1 (first &body forms)
  "Evaluate FIRST and FORMS, and return the value of FIRST."
  (let ((value (gensym "VALUE")))
    `(let ((,value ,first))
       ,@forms
       ,value)))

(defmacro prog2 (first second &body forms)
  "Evaluate FIRST, SECOND, and FORMS, and return the value of SECOND."
  `(progn ,first (prog1 ,second ,@forms)))

(defmacro return (&optional value)
  "Return the values of VALUE from the block named NIL."
  `(return-from nil ,value))

(defmacro loop (&body forms)
  "Evaluate FORMS repeatedly, in a block named NIL. Only the simple loop, whose
forms are all compound, is supported here."
  (let ((top (gensym "LOOP")))
    (dolist (form forms)
      (when (atom form)
        (error "Only the simple LOOP is supported yet: ~S" forms)))
    `(block nil
       (tagbody
          ,top
          ,@forms
          (go ,top)))))

(defun %special-declarations (declarations)
  "Return the SPECIAL declarations among DECLARATIONS, which are DECLARE forms."
  (let ((specials '()))
    (dolist (declaration declarations)
      (dolist (specifier (cdr declaration))
        (when (and (consp specifier) (eq (car specifier) 'special))
          (push specifier specials))))
    (and specials (list (cons 'declare (reverse specials))))))

(defmacro dolist ((var list &optional result) &body body)
  "Evaluate BODY with VAR bound to each element of LIST, then RESULT."
  (multiple-value-bind (declarations forms) (parse-body body)
    (let ((tail (gensym "TAIL"))
          (top (gensym "TOP")))
      `(block nil
         (let ((,tail ,list))
           (tagbody
              ,top
              (when (consp ,tail)
                (let ((,var (car ,tail)))
                  ,@declarations
                  (tagbody ,@forms))
                (setq ,tail (cdr ,tail))
                (go ,top)))
           (let ((,var nil))
             (declare (ignorable ,var))
             ,@(%special-declarations declarations)
             ,result))))))

(defmacro dotimes ((var count &optional result) &body body)
  "Evaluate BODY with VAR bound to each integer from 0 below COUNT, then RESULT."
  (multiple-value-bind (declarations forms) (parse-body body)
    (let ((limit (gensym "LIMIT"))
          (top (gensym "TOP")))
      `(block nil
         (let ((,limit ,count)
               (,var 0))
           ,@declarations
           (tagbody
              ,top
              (when (< ,var ,limit)
                (tagbody ,@forms)
                (setq ,var (1+ ,var))
                (go ,top)))
           ,result)))))

(defmacro multiple-value-bind (vars form &body body)
  "Evaluate BODY with VARS bound to the values of FORM."
  (let ((rest (gensym "REST")))
    (cond ((null vars) `(progn ,form (locally ,@body)))
          (t `(multiple-value-call (lambda (&optional ,@vars &rest ,rest)
                                     (declare (ignore ,rest))
                                     ,@body)
                ,form)))))

(defmacro multiple-value-list (form)
  "Return a list of the values of FORM."
  `(multiple-value-call (function list) ,form))

(defmacro destructuring-bind (lambda-list expression &body body)
  "Evaluate BODY with the variables of LAMBDA-LIST bound to the parts of the
value of EXPRESSION."
  (let ((value (gensym "VALUE")))
    `(let ((,value ,expression))
       ,(destructure lambda-list value body))))

(defun section-parameters (lambda-list &optional section (collector #'identity))
  "Collect parameters following SECTION, or the required parameters if NIL,
up to the next lambda-list keyword."
  (let ((parameters '()))
    (dolist (parameter (if section (cdr (member section lambda-list)) lambda-list))
      (when (member parameter lambda-list-keywords)
        (return))
      (setq parameters (cons (funcall collector parameter) parameters)))
    (nreverse parameters)))

;;;; Assignment

(defmacro push (item place)
  "Add ITEM to the front of the list in the variable PLACE."
  `(setq ,place (cons ,item ,place)))

(defun %check-symbol (object)
  (unless (symbolp object)
    (error 'type-error :datum object :expected-type 'symbol)))

(defun %set-property (symbol indicator value &optional keep-existing)
  "Set the property INDICATOR of SYMBOL to VALUE, and return VALUE, or the
existing value when KEEP-EXISTING is true."
  (%check-symbol symbol)
  #-miser (let ((existing (get symbol indicator '%absent)))
            (cond ((and keep-existing (not (eq existing '%absent))) existing)
                  (t (setf (get symbol indicator) value))))
  #+miser
  (loop
    (let ((head (%object-ref symbol ':symbol ':plist))
          (prefix nil)
          (next nil))
      (do ((plist head (cdr (cdr plist))))
          ((atom plist)
           (unless (null plist)
             (error 'type-error :datum plist :expected-type 'list))
           (setq next (cons indicator (cons value head))))
        (when (eq (car plist) indicator)
          (when keep-existing
            (return-from %set-property (car (cdr plist))))
          (setq next (nreconc prefix (cons indicator (cons value (cdr (cdr plist))))))
          (return))
        (setq prefix (cons (car (cdr plist)) (cons (car plist) prefix))))
      (when (eq (%primitive 'compare-and-swap symbol 5 head next) head)
        (return-from %set-property value)))))
