(defpackage #:miser-internal/compiler/convert
  (:use #:cl #:miser-internal/compiler/ir #:miser-internal/compiler/env)
  (:import-from #:miser-internal/kernel/early-macros
                #:macro-expander #:debug-lambda-list #:section-parameters)
  (:import-from #:miser-internal/types/deftype #:type-expand-1)
  (:import-from #:miser-ext #:simple-program-error #:defglobal #:macroexpand-all)
  (:import-from #:miser-internal/reader/reader #:*source-positions*)
  (:import-from #:miser-internal/compiler/load #:*diagnostic-file*)
  (:local-nicknames (#:prim #:miser-internal/kernel/primitives)
                    (#:defstruct #:miser-internal/kernel/defstruct)
                    (#:target #:miser-internal/compiler/target))
  (:export
   #:convert
   #:convert-lambda
   #:*load-time-value-hook*
   #:cold-string-form-p
   #:source-file-form-p
   #:quoted-object
   #:parse-body
   #:add-declarations
   #:runtime-check-type
   #:defun-name
   #:proclaimed-function-type
   #:macrolet-environment
   #:symbol-macrolet-environment
   #:*compilation-unit*
   #:make-compilation-unit
   #:compilation-unit-references
   #:compilation-unit-names
   #:compilation-unit-definitions
   #:defined-function-p
   #:note-function-reference
   #:note-function-definition
   #:note-definitions)
  (:documentation
   "Conversion of forms to the intermediate representation.

CONVERT expands macros, symbol macros, and compiler macros through the
compiler's environment and converts the special operators: QUOTE, FUNCTION,
IF, PROGN, LET, LET*, SETQ, FLET, LABELS, MACROLET, SYMBOL-MACROLET, BLOCK,
RETURN-FROM, TAGBODY, GO, CATCH, THROW, UNWIND-PROTECT, MULTIPLE-VALUE-CALL,
MULTIPLE-VALUE-PROG1, THE, LOCALLY, EVAL-WHEN, LOAD-TIME-VALUE, PROGV, and
Miser's NAMED-LAMBDA. Direct calls and FUNCALL of known functions declared
INLINE expand in their defining environment when the arguments can be
matched. A local function is converted once; its inline calls copy that
code, sharing its load-time values. Recursive expansions are left as calls
and reported with style warnings.

MACROEXPAND-ALL uses the same lexical environments to expand source forms
without converting them to the intermediate representation.

Within a compilation unit, conversion records the global functions that code
calls or takes, and that are undefined then, and those that definitions
define, for the unit to report the functions still undefined at its end."))

(in-package #:miser-internal/compiler/convert)

(defvar *lambda* nil
  "The lambda-node whose body is being converted.")

(defvar *inlining* '()
  "The definitions and inline expansions being converted, innermost first.
A global function is identified by its name and a local one by its binding.")

(defvar *recursive-inlines* '()
  "The groups of mutually recursive inline functions in this template.")

(defvar *inline-actions* nil
  "During an inline expansion, a holder for the actions to take only if
the expansion is kept, latest first.")

(defun %after-inlining (action)
  "Run ACTION now, or defer it until the outermost inline expansion succeeds."
  (cond (*inline-actions* (push action (car *inline-actions*)))
        (t (funcall action))))

(defvar *load-time-value-hook* nil
  "A function of a form and an environment that returns the node for
(load-time-value form), or NIL to evaluate the form where it appears.")

;;;; Compilation units

(defstruct (compilation-unit (:constructor make-compilation-unit ()))
  "What a compilation unit has seen of global functions. REFERENCES maps each
function that its code refers to, and that was undefined then, to a list of
its uses, each the number of arguments of a call or NIL for the function
itself, followed by the name of the function that first referred to it,
the filename for diagnostics, and the source name and position of that
reference. NAMES lists those functions, latest first. DEFINITIONS holds
the functions that its code defines."
  (references (make-hash-table :test 'equal))
  (names '())
  (definitions (make-hash-table :test 'equal)))

(defvar *compilation-unit* nil
  "The compilation unit in progress, or NIL. Miser's COMPILE, COMPILE-FILE, and
WITH-COMPILATION-UNIT make one; the cross-compiler makes none, since the host
does not know which functions the target defines.")

(defvar *reference-form* nil
  "The innermost source form being converted, inherited by generated code.
Keep the form rather than its position so a nested compilation looks it up
in its own source table and cannot inherit an offset from another source.")

(defun %form-position (form)
  (and *source-positions* (consp form) (gethash form *source-positions*)))

(defun defined-function-p (name)
  "True if the function name NAME names a global function, not a macro."
  (and (fboundp name)
       (not (and (symbolp name) (macro-function name)))))

(defun %referring-function ()
  "Return the name of the innermost named function whose code is being
converted, or NIL."
  (do ((lambda *lambda* (lambda-node-parent lambda)))
      ((or (null lambda) (lambda-node-name lambda))
       (and lambda (lambda-node-name lambda)))))

(defun %record-reference (unit name use user position)
  (let ((entry (gethash name (compilation-unit-references unit))))
    (cond (entry (pushnew use (car entry)))
          (t (let ((file (cond (prim:*source-file* *diagnostic-file*)
                               (*compile-file-pathname* (namestring *compile-file-pathname*))
                               (*load-pathname* (namestring *load-pathname*)))))
               (setf (gethash name (compilation-unit-references unit))
                     (list (list use) user file (or prim:*source-file* file) position)))
             (push name (compilation-unit-names unit))))))

(defun note-function-reference (name use &optional (form *reference-form*))
  "Record in the compilation unit, if there is one, that code refers to the
global function NAME, unless it is defined: by a call with USE arguments, or
by its function object if USE is NIL. Use the position of FORM if known,
otherwise that of the top-level form."
  (let ((unit *compilation-unit*))
    (when (and unit (not (defined-function-p name)))
      (let ((user (%referring-function))
            (position (or (%form-position form) prim:*source-position*)))
        (%after-inlining (lambda () (%record-reference unit name use user position)))))))

(defun note-function-definition (name)
  "Record in the compilation unit, if there is one, that its code defines the
global function NAME."
  (let ((unit *compilation-unit*))
    (when (and unit (%function-name-p name))
      (%after-inlining (lambda () (setf (gethash name (compilation-unit-definitions unit)) t))))))

(defun %quoted (form)
  "Return the object that FORM, (quote object), quotes, or NIL."
  (and (consp form) (eq (first form) 'quote) (consp (rest form)) (second form)))

(defun defun-name (form)
  "Return the global function named by a %DEFUN of a NAMED-LAMBDA.
The name on a NAMED-LAMBDA alone is only for debugging."
  (and (consp form) (eq (first form) 'prim:%defun)
       (consp (third form)) (eq (first (third form)) 'prim:named-lambda)
       (null (cdddr form))
       (%quoted (second form))))

(defun %list-arguments (form)
  "Return the argument forms of FORM, a call of LIST, or NIL."
  (and (consp form) (eq (first form) 'list) (rest form)))

(defun %keyword-argument (key forms)
  "Return the form that follows KEY among FORMS, keyword argument forms, or NIL."
  (do ((tail forms (cddr tail)))
      ((null (rest tail)) nil)
    (when (eq (first tail) key)
      (return (second tail)))))

(defun %structure-functions (description)
  "Return the accessors, writers, predicate, and copier that %DEFINE-STRUCTURE
defines for the structure DESCRIPTION."
  (let ((names (list (getf description ':predicate) (getf description ':copier))))
    (dolist (slot (getf description ':slots) names)
      (let ((accessor (defstruct:slot-description-accessor slot)))
        (when accessor
          (push accessor names)
          (unless (defstruct:slot-description-read-only slot)
            (push (list 'setf accessor) names)))))))

(defun %slot-functions (slots readers writers)
  "Return the functions named in SLOTS, forms that make slot definitions, by
the quoted lists that READERS and WRITERS, functions of such a form, return."
  (let ((names '()))
    (dolist (slot slots names)
      (dolist (form (list (funcall readers slot) (funcall writers slot)))
        (let ((list (%quoted form)))
          (when (listp list)
            (dolist (name list)
              (push name names))))))))

(defun %defined-functions (form)
  "Return the global functions that FORM defines when it is evaluated, if it is
a call that a definition macro makes, with literal names: %DEFUN; DEFSTRUCT's
%DEFINE-STRUCTURE; DEFGENERIC's and DEFMETHOD's calls, which define generic
functions; or DEFCLASS's and DEFINE-CONDITION's, which define slot readers and
writers. Otherwise return NIL."
  (case (first form)
    ((prim:%defun
      #-miser-no-clos miser-internal/clos/syntax:define-generic
      #-miser-no-clos miser-internal/clos/syntax:install-method)
     (list (%quoted (second form))))
    ((defstruct::%define-structure) (%structure-functions (%quoted (second form))))
    #-miser-no-clos
    ((miser-mop:ensure-class)
     ;; Each slot is made by (list :name 'name :readers 'readers :writers 'writers ...).
     (%slot-functions (%list-arguments (%keyword-argument ':direct-slots (cddr form)))
                      (lambda (slot) (%keyword-argument ':readers (%list-arguments slot)))
                      (lambda (slot) (%keyword-argument ':writers (%list-arguments slot)))))
    #-miser-xc-host
    ((miser-internal/conditions/types::%define-condition)
     ;; Each slot is made by (%make-condition-slot 'name 'initargs 'initform
     ;; initfunction 'readers 'writers ...).
     (flet ((argument (slot index)
              (and (consp slot)
                   (eq (first slot) 'miser-internal/conditions/types::%make-condition-slot)
                   (nth index slot))))
       (%slot-functions (%list-arguments (fourth form))
                        (lambda (slot) (argument slot 5))
                        (lambda (slot) (argument slot 6)))))
    (otherwise '())))

(defun note-definitions (form)
  "Record in the compilation unit, if there is one, the global functions that
FORM, a call, defines when it is evaluated, as %DEFINED-FUNCTIONS finds them,
so that the unit does not report them undefined."
  (when (and *compilation-unit* (consp form))
    (dolist (name (%defined-functions form))
      (note-function-definition name))))

;;;; Bodies and declarations

(defun parse-body (body &key documentation)
  "Return the declaration specifiers at the start of BODY, the forms after them,
and, if DOCUMENTATION is true, the docstring among them."
  (let ((declarations '())
        (docstring nil))
    (loop
      (let ((item (first body)))
        (cond ((and (consp item) (eq (first item) 'declare))
               (setf declarations (append declarations (rest item))))
              ((and documentation (stringp item) (rest body) (null docstring))
               (setf docstring item))
              (t (return))))
      (pop body))
    (values declarations body docstring)))

(defun %declared-specials (declarations)
  (let ((names '()))
    (dolist (declaration declarations (nreverse names))
      (when (and (consp declaration) (eq (first declaration) 'special))
        (dolist (name (rest declaration))
          (when (and (symbolp name) (prim:%global-global-p name))
            (error 'simple-program-error
                   :format-control "The global variable ~S cannot be declared special."
                   :format-arguments (list name)))
          (push name names))))))

(defun %special-p (name declarations)
  (or (member name (%declared-specials declarations)) (prim:%global-special-p name)))

(defun %free-specials (specials bound environment)
  "Return variable entries for the names in SPECIALS that are not in BOUND. A
name that ENVIRONMENT binds as a special variable keeps its binding, and so
the type that the binding declares."
  (let ((entries '()))
    (dolist (name specials (nreverse entries))
      (unless (member name bound)
        (let ((binding (lookup-variable environment name)))
          (push (cons name (cond ((special-binding-p binding) binding)
                                 (t (make-special-binding))))
                entries))))))

(defglobal *declaration-identifiers*
  '(special type ftype inline notinline optimize ignore ignorable dynamic-extent declaration
    values)
  "The declaration identifiers of COMMON-LISP, and VALUES, which declares the
values a function returns, and which Miser ignores. None of them declares the
types of variables.")

(defun %cl-symbol-p (object)
  "True if OBJECT is a symbol of COMMON-LISP."
  (and (symbolp object)
       (symbol-package object)
       (string= (package-name (symbol-package object)) "COMMON-LISP")))

(defun %type-declaration (specifier)
  "Return the type and the names that the declaration SPECIFIER declares, if it is
(type type name...) or (type name...) with a type that is a list or a symbol of
COMMON-LISP other than a declaration identifier, or else NIL and NIL. Other
declarations are ignored, so abbreviated declarations of other types are
not checked."
  (let ((head (first specifier)))
    (cond ((eq head 'type) (values (second specifier) (cddr specifier)))
          ((or (consp head)
               (and (%cl-symbol-p head) (not (member head *declaration-identifiers*))))
           (values head (rest specifier)))
          (t (values nil nil)))))

(defun %declared-type (name declarations)
  "Return the type that DECLARATIONS declare for the variable NAME, or NIL."
  (let ((types '()))
    (dolist (specifier declarations)
      (when (consp specifier)
        (multiple-value-bind (type names) (%type-declaration specifier)
          (when (member name names)
            (push type types)))))
    (cond ((null types) nil)
          ((null (rest types)) (first types))
          (t (cons 'and (nreverse types))))))

(defun %declared-ignore (name declarations)
  "Return IGNORE or IGNORABLE if DECLARATIONS declare the variable NAME so, else NIL."
  (dolist (specifier declarations nil)
    (when (and (consp specifier)
               (member (first specifier) '(ignore ignorable))
               (member name (rest specifier)))
      (return (first specifier)))))

(defun %inline-entries (declarations environment)
  "Return the environment entries of the inline and notinline DECLARATIONS."
  (let ((entries '()))
    (dolist (specifier declarations entries)
      (when (and (consp specifier) (member (first specifier) '(inline notinline)))
        (dolist (name (rest specifier))
          (push (cons (or (lookup-function environment name) name) (first specifier)) entries))))))

(defun %quality (entry)
  "Return the optimize ENTRY, a quality or (quality value), as (quality . value)."
  (cond ((consp entry) (cons (first entry) (second entry)))
        (t (cons entry 3))))

(defun %policy-entries (declarations)
  "Return the environment entries of the optimize DECLARATIONS."
  (let ((entries '()))
    (dolist (specifier declarations entries)
      (when (and (consp specifier) (eq (first specifier) 'optimize))
        (dolist (entry (rest specifier))
          (push (%quality entry) entries))))))

(defun add-declarations (environment declarations &optional bound)
  "Return ENVIRONMENT with the free declarations among DECLARATIONS, those of a
form that binds the names BOUND: special declarations of other names, and
inline, notinline, and optimize declarations. Dynamic-extent declarations are
ignored, as the standard allows."
  (augment-environment environment
                       :variables (%free-specials (%declared-specials declarations) bound
                                                  environment)
                       :inline (%inline-entries declarations environment)
                       :policy (%policy-entries declarations)))

(defun %check-variable (name)
  (unless (and (symbolp name) name (not (keywordp name)) (not (eq name t)))
    (error "~S cannot be a variable." name))
  (when (nth-value 1 (prim:%global-constant name))
    (error "The constant ~S cannot be bound." name)))

(defun %bind (name declarations)
  "Return a new variable for NAME, bound by a form with DECLARATIONS, and its
environment entry."
  (%check-variable name)
  (when (prim:%global-global-p name)
    (error 'simple-program-error
           :format-control "The global variable ~S cannot be bound."
           :format-arguments (list name)))
  (let ((var (make-var name (and (%special-p name declarations) t) *lambda*)))
    (setf (var-type var) (%declared-type name declarations)
          (var-ignore var) (%declared-ignore name declarations))
    (values var (cons name (cond ((var-special-p var) (make-special-binding (var-type var)))
                                 (t var))))))

;;;; Type checks

(defun %expand-type (type environment)
  "Expand derived types in TYPE, stopping if an expansion repeats."
  (let ((seen '()))
    (loop
      (when (member type seen :test #'equal)
        (return type))
      (multiple-value-bind (next expandedp)
          (ignore-errors (type-expand-1 type environment))
        (unless expandedp
          (return type))
        (push type seen)
        (setq type next)))))

(defun %primary-type (type &optional environment)
  "Return the type of the primary value that TYPE, which may be a VALUES type,
specifies, or T. The type * constrains nothing."
  (let ((seen '()))
    (loop
      (cond ((member type '(t *)) (return t))
            ((and (consp type) (eq (first type) 'values))
             (when (or (null (rest type)) (member (second type) lambda-list-keywords))
               (return t))
             (setq type (second type)))
            ((member type seen :test #'equal) (return type))
            (t (let ((expanded (%expand-type type environment)))
                 (cond ((member expanded '(t *)) (return t))
                       ((and (consp expanded) (eq (first expanded) 'values))
                        (push type seen)
                        (setq type expanded))
                       (t (return type)))))))))

(defun %unrestricted-function-type-p (args)
  (and (or (null args) (eq (first args) '*))
       (or (null (rest args))
           (and (eq (second args) '*) (null (cddr args))))))

(defun %combine-checkable (operator types original args)
  (when (every #'eq args types)
    (return-from %combine-checkable original))
  (let ((absorbing (cond ((eq operator 'and) 'nil) (t 't)))
        (identity (cond ((eq operator 'and) 't) (t 'nil))))
    (when (member absorbing types)
      (return-from %combine-checkable absorbing))
    (let ((kept (remove identity types)))
      (cond ((null kept) identity)
            ((null (rest kept)) (first kept))
            (t (cons operator kept))))))

(defun %checkable-cons-element (spec environment positive-p seen)
  (cond ((eq spec '*) '*)
        (t (%checkable-type spec environment positive-p seen))))

(defun %checkable-type (type &optional environment (positive-p t) seen)
  "Rewrite TYPE where TYPEP would reject a compound FUNCTION or VALUES
specifier, including through DEFTYPE: TYPEP cannot test a function's
signature, so positive positions test FUNCTION and negated ones test NIL."
  (when (or (null type) (target:type-specifier-class type))
    (return-from %checkable-type type))
  (unless (member type seen :test #'equal)
    (multiple-value-bind (expansion expandedp)
        (ignore-errors (type-expand-1 type environment))
      (when expandedp
        (let ((rewritten (%checkable-type expansion environment positive-p (cons type seen))))
          (return-from %checkable-type
            (cond ((and positive-p (eq rewritten t)) t)
                  ((eq rewritten expansion) type)
                  (t rewritten)))))))
  (when (eq type 'values)
    (return-from %checkable-type (cond (positive-p t) (t nil))))
  (unless (and (consp type) (listp (cdr type)) (null (cdr (last type))))
    (return-from %checkable-type type))
  (let ((head (first type))
        (args (rest type)))
    (case head
      ((function)
       (cond ((or positive-p (%unrestricted-function-type-p args)) 'function)
             (t nil)))
      ((values)
       (cond (positive-p (%checkable-type (%primary-type type environment) environment t seen))
             (t nil)))
      ((not)
       (cond ((and args (null (rest args)))
              (let* ((sub (first args))
                     (rewritten (%checkable-type sub environment (not positive-p) seen)))
                (cond ((eq rewritten sub) type)
                      ((eq rewritten nil) t)
                      ((eq rewritten t) nil)
                      (t (list 'not rewritten)))))
             (t type)))
      ((and or)
       (%combine-checkable head
                           (mapcar (lambda (sub) (%checkable-type sub environment positive-p seen))
                                   args)
                           type args))
      ((cons)
       (cond ((<= (length args) 2)
              (let* ((car-spec (cond (args (first args)) (t '*)))
                     (cdr-spec (cond ((rest args) (second args)) (t '*)))
                     (car-type (%checkable-cons-element car-spec environment positive-p seen))
                     (cdr-type (%checkable-cons-element cdr-spec environment positive-p seen)))
                (cond ((and (eq car-type car-spec) (eq cdr-type cdr-spec)) type)
                      ((or (eq car-type nil) (eq cdr-type nil)) nil)
                      (t (list 'cons car-type cdr-type)))))
             (t type)))
      (otherwise type))))

(defun runtime-check-type (type &optional environment)
  "Return the type to test on the primary value, both in compiled code
and when the debugger assigns a lexical variable."
  (%checkable-type (%primary-type type environment) environment))

(defun %check (node type environment &optional binding-p variable contract)
  "Return a node for the value of NODE checked to be of TYPE, or NODE if no
check is needed. BINDING-P says that the check verifies a variable's binding,
so that it is never omitted."
  (let* ((type (runtime-check-type type environment))
         (class (target:type-specifier-class type)))
    (cond ((eq type t) node)
          (class (make-the-node node type class binding-p nil variable contract))
          (t (let* ((name (gensym "VALUE"))
                    (var (make-var name nil *lambda*))
                    (check (convert `(if (typep ,name ',type)
                                         ,name
                                         (error 'type-error :datum ,name :expected-type ',type))
                                    (augment-environment environment
                                                         :variables (list (cons name var))))))
               (make-the-node node type check binding-p var variable contract))))))

(defun %binding-check (var type environment &optional function index)
  (%check (cond ((var-special-p var) (make-global-ref-node (var-name var)))
                (t (make-ref-node var)))
          type environment t (or function (var-name var)) (and function index)))

(defun %body (vars forms environment &optional (forms-environment environment))
  "Convert FORMS, the body of a form that binds VARS, in FORMS-ENVIRONMENT,
after checking the values of the variables with declared types in
ENVIRONMENT if the policy is safe; otherwise their types are trusted but not
verified."
  (let ((checks '()))
    (dolist (var vars)
      (when (var-type var)
        (cond ((>= (policy environment 'safety) 1)
               (push (%binding-check var (var-type var) environment) checks))
              (t (setf (var-type-verified-p var) nil)))))
    (let ((body (%progn forms forms-environment)))
      (cond (checks (make-progn-node (append (nreverse checks) (list body))))
            (t body)))))

(defun %assigned-value (var node environment)
  "Return NODE, the value assigned to the lexical variable VAR, checked against
VAR's declared type."
  (let ((type (var-type var)))
    (cond ((null type) node)
          ((>= (policy environment 'safety) 1) (%check node type environment nil (var-name var)))
          (t (setf (var-type-verified-p var) nil)
             node))))

(defun %assigned-special-value (name binding node environment)
  "Return NODE, the value assigned to a special variable whose binding in
ENVIRONMENT is BINDING, checked against the type that the binding declares, if
the policy is safe, as %ASSIGNED-VALUE checks a lexical variable's value."
  (let ((type (special-binding-type binding)))
    (cond ((and type (>= (policy environment 'safety) 1)) (%check node type environment nil name))
          (t node))))

;;;; Conversion

(defun %progn (forms environment)
  (cond ((null forms) (make-constant-node nil))
        ((null (rest forms)) (convert (first forms) environment))
        (t (make-progn-node (mapcar (lambda (form) (convert form environment)) forms)))))

(defun %convert-symbol (symbol environment)
  (let ((binding (lookup-variable environment symbol)))
    (cond ((var-p binding) (make-ref-node binding))
          ((special-binding-p binding) (make-global-ref-node symbol))
          (t (multiple-value-bind (expansion expandedp) (macroexpand-1 symbol environment)
               (cond (expandedp (convert expansion environment))
                     (t (%convert-global-symbol symbol))))))))

(defun %convert-global-symbol (symbol)
  (multiple-value-bind (value constantp) (prim:%global-constant symbol)
    (cond ((and constantp (or (numberp value) (characterp value) (symbolp value)))
           (make-constant-node value))
          ((or constantp (prim:%global-global-p symbol))
           (make-global-ref-node symbol t))
          (t (unless (prim:%global-special-p symbol)
               (%warn-undefined-variable symbol))
             (make-global-ref-node symbol)))))

(defun %warn-undefined-variable (name)
  "Signal a style warning that NAME, an undefined variable, is assumed special.
It is a style warning, as for an undefined function, so that the compilation
does not fail."
  (%after-inlining
   (lambda ()
     (warn 'simple-style-warning :format-control "Undefined variable ~S, assumed special."
                                 :format-arguments (list name)))))

;;;; Calls

(defstruct (local-binding (:constructor %make-local-binding (var expansion)))
  "A function bound by FLET or LABELS. LAMBDA is its expansion converted in
the defining environment. INLINE-CALL-P records a matching inline call;
only an out-of-line use needs VAR."
  var expansion environment lambda inline-call-p referenced-p)

(defun %local-reference (binding)
  (setf (local-binding-referenced-p binding) t)
  (make-ref-node (local-binding-var binding)))

(defun %convert-local-call (binding arguments environment)
  (let ((values (%convert-arguments arguments environment))
        (name (var-name (local-binding-var binding))))
    (or (and (eq (inline-status environment name binding) 'inline)
             (%inline-call binding (local-binding-expansion binding) values
                           (local-binding-environment binding)))
        (make-call-node (%local-reference binding) values))))

(defun %visible-lexicals (environment)
  "Return the lexical variables not shadowed by another binding."
  (when environment
    (loop for (name . binding) in (environment-variables environment)
          when (and (var-p binding) (eq binding (lookup-variable environment name)))
            collect binding)))

(defun convert (form environment)
  "Convert FORM, in the lexical ENVIRONMENT, to a node."
  (let* ((debug (and *lambda* (= 3 (lambda-node-debug *lambda*))))
         (position (and (or *compilation-unit* debug) (%form-position form)))
         (node (cond ((and *compilation-unit* position)
                      (let ((*reference-form* form))
                        (%convert form environment)))
                     (t (%convert form environment)))))
    (when (and debug (consp form) (not (member (car form) '(quote function)))
               (not (lambda-node-p node))
               ;; A single-form PROGN, LOCALLY, etc. returns its child's
               ;; node. Keep the inner scope and the more precise position.
               (not (node-debug-site node))
               ;; Prefer the user's form over code introduced by its macro expansion.
               (or position (not *source-positions*)))
      (setf (node-debug-site node)
            (list* position (if (symbolp (car form)) (car form) 'lambda)
                   (%visible-lexicals environment))))
    node))

(defun %convert (form environment)
  (cond ((symbolp form)
         (cond ((or (keywordp form) (eq form t) (eq form nil)) (make-constant-node form))
               (t (%convert-symbol form environment))))
        ((atom form) (make-constant-node form))
        ((symbolp (first form)) (%convert-operation form environment))
        ((and (consp (first form)) (eq (first (first form)) 'lambda))
         (%convert-lambda-call (first form) (rest form) environment))
        (t (error "Illegal function call: ~S" form))))

(defun %convert-operation (form environment)
  (let* ((operator (first form))
         (binding (lookup-function environment operator)))
    (cond ((local-binding-p binding)
           (%convert-local-call binding (rest form) environment))
          ((macro-binding-p binding)
           (convert (funcall *macroexpand-hook* (macro-binding-expander binding) form environment)
                    environment))
          (t (let ((handler (%special-operator-handler operator)))
               (cond (handler (funcall handler form environment))
                     ((macro-function operator environment)
                      (convert (macroexpand-1 form environment) environment))
                     (t (%convert-global-call form environment))))))))

(defun %convert-arguments (forms environment)
  (mapcar (lambda (form) (convert form environment)) forms))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %unshadowed-p (environment operators)
    (or (null environment)
        (dolist (operator operators t)
          (when (lookup-function environment operator)
            (return nil)))))

  (defun %constant-width-bytespec-p (arguments environment)
    (let ((bytespec (first arguments)))
      (and (= (length arguments) 2)
           (consp bytespec) (eq (first bytespec) 'byte)
           (consp (cdr bytespec)) (consp (cddr bytespec)) (null (cdddr bytespec))
           (integerp (second bytespec))
           (<= 0 (second bytespec) (integer-length most-positive-fixnum))
           (not (lookup-function environment 'byte))
           (not (eq (inline-status environment 'byte) 'notinline))))))

(define-compiler-macro ldb (&whole form &rest arguments &environment environment)
  "Extract a field with a constant fixnum mask without constructing a byte
specifier. Check the position before evaluating INTEGER, as BYTE would."
  (unless (and (%constant-width-bytespec-p arguments environment)
               (%unshadowed-p environment '(logand ash let unless and integerp >= -)))
    (return-from ldb form))
  (let* ((bytespec (first arguments))
         (integer (second arguments))
         (size (second bytespec))
         (mask (1- (ash 1 size)))
         (position (third bytespec)))
    (cond ((eql position 0)
           `(logand ,mask ,integer))
          ((and (integerp position) (> position 0))
           `(logand ,mask (ash ,integer ,(- position))))
          (t (let ((pos (gensym "POSITION")))
               `(let ((,pos ,position))
                  (unless (and (integerp ,pos) (>= ,pos 0))
                    (byte ,size ,pos))
                  (logand ,mask (ash ,integer (- ,pos)))))))))

(define-compiler-macro ldb-test (&whole form &rest arguments &environment environment)
  "Test a field with a constant fixnum mask without constructing a byte specifier."
  (unless (and (%constant-width-bytespec-p arguments environment)
               (%unshadowed-p environment '(not eql logand ash let unless and integerp >= -)))
    (return-from ldb-test form))
  (let* ((bytespec (first arguments))
         (integer (second arguments))
         (size (second bytespec))
         (mask (1- (ash 1 size)))
         (position (third bytespec)))
    (cond ((and (integerp position) (>= position 0)
                (<= (+ size position) (integer-length most-positive-fixnum)))
           `(not (eql 0 (logand ,(ash mask position) ,integer))))
          ((and (integerp position) (> position 0))
           `(not (eql 0 (logand ,mask (ash ,integer ,(- position))))))
          (t (let ((pos (gensym "POSITION")))
               `(let ((,pos ,position))
                  (unless (and (integerp ,pos) (>= ,pos 0))
                    (byte ,size ,pos))
                  (not (eql 0 (logand ,mask (ash ,integer (- ,pos)))))))))))

(define-compiler-macro logbitp (&whole form &rest arguments &environment environment)
  "Open-code LOGBITP with a constant nonnegative bit index."
  (let ((index (first arguments))
        (integer (second arguments)))
    (cond ((not (and (= (length arguments) 2)
                     (integerp index) (>= index 0)
                     (%unshadowed-p environment '(not eql logand ash))))
           form)
          ((< index (integer-length most-positive-fixnum))
           `(not (eql 0 (logand ,(ash 1 index) ,integer))))
          (t
           `(not (eql 0 (logand 1 (ash ,integer ,(- index)))))))))

(define-compiler-macro evenp (&whole form &rest arguments &environment environment)
  "Open-code EVENP as a single low-bit mask."
  (cond ((and (= (length arguments) 1)
              (%unshadowed-p environment '(eql logand)))
         `(eql 0 (logand ,(first arguments) 1)))
        (t form)))

(define-compiler-macro oddp (&whole form &rest arguments &environment environment)
  "Open-code ODDP as a single low-bit mask."
  (cond ((and (= (length arguments) 1)
              (%unshadowed-p environment '(eql logand)))
         `(eql 1 (logand ,(first arguments) 1)))
        (t form)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %lambda-expression-p (form)
    (and (consp form) (eq (first form) 'lambda)))

  (defun %simple-lambda-list-p (lambda-list)
    (every (lambda (item) (and (symbolp item) (not (member item lambda-list-keywords))))
           lambda-list))

  (defun %mapping-lambda (arguments environment)
    "Return the lambda expression that is the function of ARGUMENTS, the
arguments of MAPC or MAPCAR, if it has one required parameter, there is one
list, and the loop of the call would mean the same in ENVIRONMENT. Otherwise
return NIL."
    (let* ((function (first arguments))
           (expression (cond ((and (consp function) (eq (first function) 'function)
                                   (consp (rest function)) (null (cddr function)))
                              (second function))
                             (t function))))
      (and (consp (rest arguments))
           (null (cddr arguments))
           (%lambda-expression-p expression)
           (consp (rest expression))
           (consp (second expression))
           (null (rest (second expression)))
           (%simple-lambda-list-p (second expression))
           (%unshadowed-p environment
                          '(function lambda let tagbody go when if progn setq car cdr cons nreconc))
           expression)))

  (defun %list-loop (tail step)
    "Run STEP on successive tails without introducing a block around the
lambda's exits. STEP reads CAR before invoking the lambda, checking the
tail even when the lambda ignores its argument."
    (let ((next (make-symbol "NEXT")))
      `(tagbody
          ,next
          (when ,tail
            ,step
            (setq ,tail (cdr ,tail))
            (go ,next))))))

(define-compiler-macro mapc (&whole form &rest arguments &environment environment)
  "Call a literal lambda expression of one parameter in place on each element
of one list, without making a closure, binding its parameter afresh for each."
  (let ((expression (%mapping-lambda arguments environment)))
    (cond ((null expression) form)
          (t (let ((list (make-symbol "LIST"))
                   (tail (make-symbol "TAIL")))
               `(let ((,list ,(second arguments)))
                  (let ((,tail ,list))
                    ,(%list-loop tail `(,expression (car ,tail)))
                    ,list)))))))

(define-compiler-macro mapcar (&whole form &rest arguments &environment environment)
  "Use the single-list algorithm of MAPCAR with an immediate lambda call."
  (let ((expression (%mapping-lambda arguments environment)))
    (cond ((null expression) form)
          (t (let* ((tail (make-symbol "TAIL"))
                    (result (make-symbol "RESULT"))
                    (call `(,expression (car ,tail))))
               `(let ((,tail ,(second arguments)) (,result nil))
                  ,(%list-loop tail `(setq ,result (cons ,call ,result)))
                  (nreconc ,result nil)))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %sequence-scan-safe-p (environment)
    (%unshadowed-p environment
                   '(function lambda flet locally let block return-from tagbody go when unless if
                     progn setq car cdr listp funcall))))

(define-compiler-macro find-if (&whole form &rest arguments &environment environment)
  "Open-code 2-argument FIND-IF on lists, avoiding closure and keyword overhead."
  (unless (and (consp arguments) (consp (rest arguments)) (null (cddr arguments))
               (%sequence-scan-safe-p environment))
    (return-from find-if form))
  (let* ((expression (%mapping-lambda arguments environment))
         (seq (make-symbol "SEQ"))
         (tail (make-symbol "TAIL"))
         (elt (make-symbol "ELT"))
         (done (make-symbol "DONE"))
         (next (make-symbol "NEXT")))
    (cond (expression
           (let ((pred (make-symbol "PRED"))
                 (arg (make-symbol "ARG")))
             `(flet ((,pred ,@(rest expression)))
                (declare (inline ,pred))
                (let ((,seq ,(second arguments)))
                  (if (listp ,seq)
                      (block ,done
                        (let ((,tail ,seq))
                          (tagbody
                           ,next
                             (when ,tail
                               (let ((,elt (car ,tail)))
                                 (when (,pred ,elt)
                                   (return-from ,done ,elt)))
                               (setq ,tail (cdr ,tail))
                               (go ,next)))
                          nil))
                      (locally (declare (notinline find-if))
                        (find-if (lambda (,arg) (,pred ,arg)) ,seq)))))))
          (t
           (let ((fn (make-symbol "FN")))
             `(let ((,fn ,(first arguments))
                    (,seq ,(second arguments)))
                (if (listp ,seq)
                    (block ,done
                      (let ((,tail ,seq))
                        (tagbody
                         ,next
                           (when ,tail
                             (let ((,elt (car ,tail)))
                               (when (funcall ,fn ,elt)
                                 (return-from ,done ,elt)))
                             (setq ,tail (cdr ,tail))
                             (go ,next)))
                        nil))
                    (locally (declare (notinline find-if))
                      (find-if ,fn ,seq)))))))))

(define-compiler-macro some (&whole form &rest arguments &environment environment)
  "Open-code 2-argument SOME on lists, avoiding closure and &REST overhead."
  (unless (and (consp arguments) (consp (rest arguments)) (null (cddr arguments))
               (%sequence-scan-safe-p environment))
    (return-from some form))
  (let* ((expression (%mapping-lambda arguments environment))
         (seq (make-symbol "SEQ"))
         (tail (make-symbol "TAIL"))
         (val (make-symbol "VAL"))
         (done (make-symbol "DONE"))
         (next (make-symbol "NEXT")))
    (cond (expression
           (let ((pred (make-symbol "PRED"))
                 (arg (make-symbol "ARG")))
             `(flet ((,pred ,@(rest expression)))
                (declare (inline ,pred))
                (let ((,seq ,(second arguments)))
                  (if (listp ,seq)
                      (block ,done
                        (let ((,tail ,seq))
                          (tagbody
                           ,next
                             (when ,tail
                               (let ((,val (,pred (car ,tail))))
                                 (when ,val
                                   (return-from ,done ,val)))
                               (setq ,tail (cdr ,tail))
                               (go ,next)))
                          nil))
                      (locally (declare (notinline some))
                        (some (lambda (,arg) (,pred ,arg)) ,seq)))))))
          (t
           (let ((fn (make-symbol "FN")))
             `(let ((,fn ,(first arguments))
                    (,seq ,(second arguments)))
                (if (listp ,seq)
                    (block ,done
                      (let ((,tail ,seq))
                        (tagbody
                         ,next
                           (when ,tail
                             (let ((,val (funcall ,fn (car ,tail))))
                               (when ,val
                                 (return-from ,done ,val)))
                             (setq ,tail (cdr ,tail))
                             (go ,next)))
                        nil))
                    (locally (declare (notinline some))
                      (some ,fn ,seq)))))))))

(define-compiler-macro every (&whole form &rest arguments &environment environment)
  "Open-code 2-argument EVERY on lists, avoiding closure and &REST overhead."
  (unless (and (consp arguments) (consp (rest arguments)) (null (cddr arguments))
               (%sequence-scan-safe-p environment))
    (return-from every form))
  (let* ((expression (%mapping-lambda arguments environment))
         (seq (make-symbol "SEQ"))
         (tail (make-symbol "TAIL"))
         (done (make-symbol "DONE"))
         (next (make-symbol "NEXT")))
    (cond (expression
           (let ((pred (make-symbol "PRED"))
                 (arg (make-symbol "ARG")))
             `(flet ((,pred ,@(rest expression)))
                (declare (inline ,pred))
                (let ((,seq ,(second arguments)))
                  (if (listp ,seq)
                      (block ,done
                        (let ((,tail ,seq))
                          (tagbody
                           ,next
                             (when ,tail
                               (unless (,pred (car ,tail))
                                 (return-from ,done nil))
                               (setq ,tail (cdr ,tail))
                               (go ,next)))
                          t))
                      (locally (declare (notinline every))
                        (every (lambda (,arg) (,pred ,arg)) ,seq)))))))
          (t
           (let ((fn (make-symbol "FN")))
             `(let ((,fn ,(first arguments))
                    (,seq ,(second arguments)))
                (if (listp ,seq)
                    (block ,done
                      (let ((,tail ,seq))
                        (tagbody
                         ,next
                           (when ,tail
                             (unless (funcall ,fn (car ,tail))
                               (return-from ,done nil))
                             (setq ,tail (cdr ,tail))
                             (go ,next)))
                        t))
                    (locally (declare (notinline every))
                      (every ,fn ,seq)))))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %list-search-p (arguments environment)
    "True if there are at least two ARGUMENTS and the code of %LIST-SEARCH and its
users would mean the same in ENVIRONMENT."
    (and (consp arguments) (consp (rest arguments))
         (notany (lambda (operator) (lookup-function environment operator))
                 '(let tagbody go when unless if and setq car cdr eq eql))))

  (defun %search-test (arguments)
    "Return EQ or EQL if that is the test of MEMBER or ASSOC with ARGUMENTS and
they give no other option. Otherwise return NIL."
    (let ((options (cddr arguments)))
      (cond ((null options) 'eql)
            ((and (eq (first options) ':test) (consp (rest options)) (null (cddr options)))
             (let ((test (second options)))
               (and (consp test) (member (first test) '(function quote))
                    (consp (rest test)) (null (cddr test))
                    (find (second test) '(eq eql)))))
            (t nil))))

  (defun %list-search (tail found next-tail)
    "Step the variable TAIL to NEXT-TAIL until it is empty or FOUND is true. FOUND
must read the CAR of TAIL, which checks that it is a list."
    (let ((next (make-symbol "NEXT")))
      `(tagbody
          ,next
          (when ,tail
            (unless ,found
              (setq ,tail ,next-tail)
              (go ,next)))))))

(define-compiler-macro member (&whole form &rest arguments &environment environment)
  "Search in place with EQ or EQL. The loop takes about as much code as a call."
  (let ((test (and (%list-search-p arguments environment) (%search-test arguments)))
        (item (make-symbol "ITEM"))
        (tail (make-symbol "TAIL")))
    (cond (test
           `(let ((,item ,(first arguments))
                  (,tail ,(second arguments)))
              ,(%list-search tail `(,test ,item (car ,tail)) `(cdr ,tail))
              ,tail))
          (t form))))

(define-compiler-macro assoc (&whole form &rest arguments &environment environment)
  "Search in place with EQ or EQL. The CAR of an entry that is NIL is NIL too, so
only an entry that matches must be tested for it."
  (let ((test (and (%list-search-p arguments environment) (%search-test arguments)))
        (item (make-symbol "ITEM"))
        (tail (make-symbol "TAIL")))
    (cond (test
           `(let ((,item ,(first arguments))
                  (,tail ,(second arguments)))
              ,(%list-search tail
                             `(and (,test ,item (car (car ,tail))) (car ,tail))
                             `(cdr ,tail))
              (car ,tail)))
          (t form))))

(defun %constant-designator (form)
  "Return FORM if it is a string, a keyword, or a quoted symbol, or else NIL."
  (cond ((stringp form) form)
        ((keywordp form) form)
        ((and (consp form) (eq (car form) 'quote) (consp (cdr form)) (null (cdr (cdr form)))
              (car (cdr form)) (symbolp (car (cdr form))))
         form)
        (t nil)))

(define-compiler-macro find-package (&whole form name)
  "Look up a package named by a constant once."
  (let ((name (%constant-designator name)))
    (cond (name `(prim:%remembered-package (load-time-value (list nil)) ,name))
          (t form))))

(define-compiler-macro find-symbol (&whole form string &optional package)
  (let ((name (%constant-designator package)))
    (cond (name `(find-symbol ,string
                              (prim:%remembered-designator (load-time-value (list nil)) ,name)))
          (t form))))

(define-compiler-macro intern (&whole form string &optional package)
  (let ((name (%constant-designator package)))
    (cond (name `(intern ,string
                         (prim:%remembered-designator (load-time-value (list nil)) ,name)))
          (t form))))

(define-compiler-macro make-array (&whole form &rest arguments)
  "Make most simple vectors without parsing keywords."
  (cond ((or (and (consp arguments) (null (cdr arguments)))
             (and (consp arguments) (consp (cdr arguments))
                  (eq (second arguments) ':initial-element)
                  (consp (cddr arguments)) (null (cdddr arguments))))
         `(prim:%make-simple-vector ,(first arguments) ,(third arguments)))
        (t form)))

(define-compiler-macro getf (&whole form &rest arguments &environment environment)
  "Search the property list in place."
  (let ((tail (make-symbol "TAIL"))
        (indicator (make-symbol "INDICATOR"))
        (default (make-symbol "DEFAULT")))
    (cond ((and (%list-search-p arguments environment) (null (cdddr arguments)))
           `(let ((,tail ,(first arguments))
                  (,indicator ,(second arguments))
                  (,default ,(third arguments)))
              ,(%list-search tail `(eq ,indicator (car ,tail)) `(cdr (cdr ,tail)))
              (if ,tail (car (cdr ,tail)) ,default)))
          (t form))))

(define-compiler-macro equalp (&whole form &rest arguments &environment environment)
  "Open-code EQUALP for identical objects and unequal fixnums."
  (unless (and (consp arguments) (consp (rest arguments)) (null (cddr arguments))
               (%unshadowed-p environment '(let cond eq typep and locally equalp)))
    (return-from equalp form))
  (let ((a (make-symbol "A"))
        (b (make-symbol "B")))
    `(let ((,a ,(first arguments))
           (,b ,(second arguments)))
       (cond ((eq ,a ,b) t)
             ((and (typep ,a 'fixnum) (typep ,b 'fixnum)) nil)
             (t (locally (declare (notinline equalp))
                  (equalp ,a ,b)))))))

(define-compiler-macro equal (&whole form &rest arguments &environment environment)
  "Open-code EQUAL for identical objects and unequal fixnums."
  (unless (and (consp arguments) (consp (rest arguments)) (null (cddr arguments))
               (%unshadowed-p environment '(let cond eq typep and locally equal)))
    (return-from equal form))
  (let ((a (make-symbol "A"))
        (b (make-symbol "B")))
    `(let ((,a ,(first arguments))
           (,b ,(second arguments)))
       (cond ((eq ,a ,b) t)
             ((and (typep ,a 'fixnum) (typep ,b 'fixnum)) nil)
             (t (locally (declare (notinline equal))
                  (equal ,a ,b)))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %proper-count-between-p (list min max)
    (do ((tail list (cdr tail))
         (count 0 (1+ count)))
        ((atom tail) (and (null tail) (<= min count max)))
      (when (> count max)
        (return nil))))

  (defun %extremum-expansion (form arguments op environment)
    (unless (and (%proper-count-between-p arguments 2 8)
                 (not (lookup-function environment op))
                 (%unshadowed-p environment '(let cond)))
      (return-from %extremum-expansion form))
    (let ((vars '())
          (bindings '()))
      (dolist (argument arguments)
        (let ((var (make-symbol "ARG")))
          (push var vars)
          (push (list var argument) bindings)))
      (setq vars (nreverse vars)
            bindings (nreverse bindings))
      (labels ((choose (current rest)
                 (cond ((null (cdr rest))
                        `(cond ((,op ,current ,(car rest)) ,(car rest))
                               (t ,current)))
                       (t (let ((next (make-symbol "EXTREMUM")))
                            `(let ((,next (cond ((,op ,current ,(car rest)) ,(car rest))
                                                (t ,current))))
                               ,(choose next (cdr rest))))))))
        `(let ,bindings
           ,(choose (car vars) (cdr vars)))))))

(define-compiler-macro max (&whole form &rest arguments &environment environment)
  "Open-code fixed-arity MAX with <, keeping the first argument on ties and NaNs."
  (%extremum-expansion form arguments '< environment))

(define-compiler-macro min (&whole form &rest arguments &environment environment)
  "Open-code fixed-arity MIN with >, keeping the first argument on ties and NaNs."
  (%extremum-expansion form arguments '> environment))

(define-compiler-macro abs (&whole form &rest arguments &environment environment)
  "Open-code ABS on fixnums."
  (unless (and (consp arguments) (null (rest arguments))
               (%unshadowed-p environment '(let cond typep < - locally abs)))
    (return-from abs form))
  (let ((n (make-symbol "N")))
    `(let ((,n ,(first arguments)))
       (cond ((typep ,n 'fixnum)
              (cond ((< ,n 0) (- ,n))
                    (t ,n)))
             (t (locally (declare (notinline abs))
                  (abs ,n)))))))

(define-compiler-macro expt (&whole form &rest arguments &environment environment)
  "Open-code (EXPT BASE 2) as (* BASE BASE)."
  (cond ((and (consp arguments) (consp (rest arguments)) (null (cddr arguments))
              (eql (second arguments) 2)
              (%unshadowed-p environment '(let *)))
         (let ((base (make-symbol "BASE")))
           `(let ((,base ,(first arguments)))
              (* ,base ,base))))
        (t form)))

(define-compiler-macro / (&whole form &rest arguments)
  "Divide one or two numbers without parsing optional and rest arguments."
  (cond ((not (%proper-count-between-p arguments 1 2)) form)
        ((null (rest arguments)) `(prim:divide2 1 ,@arguments))
        (t `(prim:divide2 ,@arguments))))

(define-compiler-macro complex (&whole form &rest arguments)
  "Construct a complex without parsing an optional argument."
  (cond ((not (%proper-count-between-p arguments 1 2)) form)
        ((null (rest arguments)) `(prim:%complex1 ,@arguments))
        (t `(prim:%complex2 ,@arguments))))

(defun %expand-compiler-macro (form name environment status)
  "Return the expansion of FORM by the compiler macro of the global function
NAME, and true, or FORM and NIL if there is none, it declines, or NAME is
declared NOTINLINE. STATUS is the INLINE-STATUS of NAME."
  (let ((expander (and (not (eq status 'notinline))
                       (compiler-macro-function name environment))))
    (cond ((null expander) (values form nil))
          (t (let ((expansion (funcall *macroexpand-hook* expander form environment)))
               (values expansion (not (eq expansion form))))))))

(defun proclaimed-function-type (name &optional environment)
  "The explicit FUNCTION signature of NAME, if proclaimed. A bare
FUNCTION declares existence but gives no argument or result facts."
  (let ((type (prim:%global-ftype name)))
    (when type
      (setq type (%expand-type type environment))
      (and (consp type) (eq (car type) 'function)
           (consp (cdr type))
           (or (null (cddr type)) (and (consp (cddr type)) (null (cdddr type))))
           type))))

(defun %fixed-arguments-p (types)
  (and (listp types) (null (cdr (last types)))
       (notany (lambda (type) (member type lambda-list-keywords)) types)))

(defun %warn-arity (name context expected actual)
  (%after-inlining
   (lambda ()
     (warn 'ftype-arity-warning :function name :context context :expected expected :actual actual))))

(defun %ftype-arguments (name types arguments environment)
  "Observe positional arguments at the call, without checking an argument
before later arguments have been evaluated. The definition checks its inputs."
  (loop :for argument :in arguments
        :for raw-type :in types
        :for type := (runtime-check-type raw-type environment)
        :for index :from 1
        :collect (cond ((eq type t) argument)
                       (t (make-argument-assertion argument type name index)))))

(defun %global-call (name arguments status environment &optional (referencep t))
  "Leave a NOTINLINE call indirect. An inline expansion checks its own
parameters and result. Otherwise guard a proclaimed result before using
it: the current definition may predate the proclamation."
  (let* ((type (proclaimed-function-type name environment))
         (fixed (and type (%fixed-arguments-p (second type)))))
    (when (and fixed (/= (length (second type)) (length arguments)))
      (%warn-arity name ':call (length (second type)) (length arguments))
      (setq fixed nil))
    (when (eq status 'inline)
      (let* ((expansion (prim:%global-inline-expansion name))
             (inline (and expansion (%inline-call name expansion arguments
                                                  (policy-environment environment) type))))
        (when inline
          (return-from %global-call inline))))
    (when fixed
      (setq arguments (%ftype-arguments name (second type) arguments environment)))
    (let ((call (cond ((eq status 'notinline)
                       (when referencep (note-function-reference name nil))
                       (make-call-node (make-function-node name) arguments))
                      ((%structure-call name arguments))
                      (t (when referencep (note-function-reference name (length arguments)))
                         (make-call-node name arguments)))))
      (cond ((and (cddr type) (plusp (policy environment 'safety)))
             (%check call (third type) environment))
            (t call)))))

(defun %structure-call (name arguments)
  "Return a call that open-codes the call of the global function NAME with the
nodes ARGUMENTS as STRUCT-REF, STRUCT-SET, or STRUCT-TYPEP, if DEFSTRUCT
recorded NAME as an accessor, writer, or predicate whose slot fits the
instruction, or else NIL. A writer's arguments come in the opposite order of
STRUCT-SET's operands, so they must be simple."
  (let ((record (get (cond ((symbolp name) name) (t (second name)))
                     'defstruct:structure-function)))
    (cond ((null record) nil)
          ((symbolp record)
           (and (symbolp name)
                (= (length arguments) 1)
                (make-call-node 'prim:%struct-typep
                                (list (first arguments) (make-constant-node record)))))
          ((consp record)
           (let ((structure (car record))
                 (index (ash (cdr record) -1)))
             (cond ((>= index 256) nil)
                   ((symbolp name)
                    (and (= (length arguments) 1)
                         (make-call-node 'prim:%struct-ref
                                         (list (first arguments) (make-constant-node structure)
                                               (make-constant-node index)))))
                   ((and (logbitp 0 (cdr record))
                         (= (length arguments) 2)
                         (simple-operand-p (first arguments))
                         (simple-operand-p (second arguments)))
                    (make-call-node 'prim:%struct-set
                                    (list (second arguments) (make-constant-node structure)
                                          (make-constant-node index) (first arguments))))
                   (t nil))))
          (t nil))))

(defun %forget-structure-function (form)
  "If FORM quotes a function name that is being defined, forget what DEFSTRUCT
recorded about it, so that later calls of it are not open-coded."
  (when (and (consp form) (eq (first form) 'quote) (consp (rest form)))
    (let ((name (second form)))
      (cond ((symbolp name) (remprop name 'defstruct:structure-function))
            ((%function-name-p name) (remprop (second name) 'defstruct:structure-function))))))

(defun %convert-global-call (form environment)
  (let* ((name (first form))
         (status (inline-status environment name nil)))
    (note-definitions form)
    (multiple-value-bind (expansion expandedp)
        (%expand-compiler-macro form name environment status)
      (cond (expandedp (convert expansion environment))
            ((eq status 'notinline)
             (%global-call name (%convert-arguments (rest form) environment) status environment))
            (t (case name
                 ((funcall) (%convert-funcall (rest form) environment))
                 ((apply) (%convert-apply (rest form) environment))
                 ((prim:%cold-string) (%convert-cold-string form environment))
                 ((prim:%source-file) (%convert-source-file form environment))
                 ((prim:%defun)
                  (%forget-structure-function (second form))
                  (let ((function (defun-name form)))
                    (make-call-node
                     name (cond (function
                                 (list (convert (second form) environment)
                                       (%convert-named-lambda (third form) environment function)))
                                (t (%convert-arguments (rest form) environment))))))
                 (otherwise
                  (%global-call name (%convert-arguments (rest form) environment) status environment))))))))

(defun cold-string-form-p (form)
  "True if FORM is (%cold-string string), with a literal string."
  (and (consp form)
       (eq (first form) 'prim:%cold-string)
       (consp (rest form))
       (stringp (second form))
       (null (cddr form))))

(defun source-file-form-p (form)
  "True if FORM is (%source-file string), with a literal string."
  (and (consp form)
       (eq (first form) 'prim:%source-file)
       (consp (rest form))
       (stringp (second form))
       (null (cddr form))))

(defun %convert-cold-string (form environment)
  "Convert (%cold-string string): a literal string becomes a constant that the
cold world keeps in its cold section."
  (cond ((cold-string-form-p form) (make-constant-node (make-cold-string (second form))))
        (t (make-call-node (first form) (%convert-arguments (rest form) environment)))))

(defun %convert-source-file (form environment)
  "Convert (%source-file string): a literal filename becomes a load-time handle
that stripping :DEBUG-INFO can clear without retaining the string."
  (cond ((source-file-form-p form)
         (convert `(load-time-value (prim:%intern-source-file (prim:%cold-string ,(second form))))
                  environment))
        (t (make-call-node (first form) (%convert-arguments (rest form) environment)))))

(defun %lambda-body (body)
  "Return BODY, the body of a lambda expression, without its docstring."
  (multiple-value-bind (declarations forms) (parse-body body :documentation t)
    (cons (cons 'declare declarations) forms)))

(defun %inline-name (function)
  (cond ((local-binding-p function) (var-name (local-binding-var function)))
        (t function)))

(defun %recursive-group (function)
  (dolist (group *recursive-inlines*)
    (when (member function group :test 'equal)
      (return group))))

(defun %recursive-inline-p (function)
  "Is FUNCTION recursive? A call back to any member of a known group still
on the stack closes a cycle too. Merge overlapping cycles so no member is
expanded, whichever call was seen first."
  (let* ((group (%recursive-group function))
         (tail (cond (group (member-if (lambda (f) (member f group :test 'equal)) *inlining*))
                     (t (member function *inlining* :test 'equal)))))
    (when (and tail (not (and group (eq tail *inlining*))))
      (let ((cycle (nreverse (ldiff *inlining* (rest tail)))))
        ;; A definition must be on the stack even before a local INLINE
        ;; declaration can name it. Merely defining it is not an inline call.
        (setf cycle (remove-if (lambda (f)
                                 (and (local-binding-p f) (not (local-binding-inline-call-p f))))
                               cycle))
        (dolist (old *recursive-inlines*)
          (when (intersection old cycle :test 'equal)
            (setf *recursive-inlines* (remove old *recursive-inlines*))
            (dolist (other old)
              (pushnew other cycle :test 'equal))))
        (push cycle *recursive-inlines*)))
    (or group tail)))

(defun %inline-local-lambda (binding)
  "Copy BINDING for inlining unless it is recursive or needs a debug
activation the caller does not establish. Converting a forward LABELS
reference may itself find a cycle."
  (setf (local-binding-inline-call-p binding) t)
  (unless (%recursive-inline-p binding)
    (let ((definition (%local-function binding)))
      (unless (or (%recursive-group binding)
                  (and (>= (lambda-node-debug definition) 2)
                       (< (lambda-node-debug *lambda*) 2)))
        (copy-inline-lambda definition *lambda*)))))

(defun %inline-call (function expansion arguments environment &optional ftype)
  "Try to inline FUNCTION's EXPANSION in its defining ENVIRONMENT. FUNCTION
is NIL for an immediate lambda. ARGUMENTS were converted in the caller
before entering the expansion, so (f (f x)) is not recursion."
  (destructuring-bind (lambda-list &rest body) (rest expansion)
    (%check-parameter-count lambda-list)
    (let ((simple (%simple-lambda-list-p lambda-list)))
      ;; &AUX introduces local bindings, not arguments. With optional
      ;; or keyword parameters, leave the contract to ordinary entry.
      (when (and ftype (not simple)
                 (not (eq (find-if (lambda (item) (member item lambda-list-keywords)) lambda-list)
                          '&aux)))
        (return-from %inline-call nil))
      (multiple-value-bind (validp inputs bindings)
          (cond (simple (= (length lambda-list) (length arguments)))
                (t (%match-inline-arguments lambda-list arguments)))
        (unless validp
          (return-from %inline-call nil))
        (when (local-binding-p function)
          (let ((copy (%inline-local-lambda function)))
            (return-from %inline-call
              (cond ((null copy) nil)
                    (simple (make-let-node (lambda-node-required copy) arguments
                                           (lambda-node-body copy)))
                    (t (%inline-local-parameters copy inputs bindings))))))
        (when (and function (%recursive-inline-p function))
          (return-from %inline-call nil))
        (let* ((pending (and function (list nil)))
               (node (let ((*inlining* (if function (cons function *inlining*) *inlining*))
                           (*inline-actions* (or pending *inline-actions*)))
                       (cond (simple (%binding-node lambda-list arguments (%lambda-body body)
                                                    environment ftype function))
                             (t (%inline-parameter-body inputs bindings
                                                        (section-parameters lambda-list '&aux)
                                                        body environment ftype function))))))
          ;; Discard every expansion in a cycle, not just its last call.
          (unless (and function (%recursive-group function))
            (mapc '%after-inlining (nreverse (car pending)))
            node))))))

(defun %function-name-p (object)
  "True if OBJECT is a function name: a symbol or (setf symbol)."
  (or (and (symbolp object) object t)
      (and (consp object)
           (eq (first object) 'setf)
           (consp (rest object))
           (symbolp (second object))
           (null (cddr object)))))

(defun %convert-funcall (arguments environment)
  (let* ((function (first arguments))
         (literal (and (consp function) (consp (rest function)) (null (cddr function))))
         (target (and literal (eq (first function) 'function) (second function)))
         (name (and (%function-name-p target) target))
         (binding (and name (lookup-function environment name))))
    (cond ((and (%lambda-expression-p function) (not (lookup-function environment 'lambda)))
           (%convert-lambda-call function (rest arguments) environment))
          ((%lambda-expression-p target)
           (%convert-lambda-call target (rest arguments) environment))
          ((local-binding-p binding)
           (%convert-local-call binding (rest arguments) environment))
          ((and name (null binding))
           (let ((status (inline-status environment name nil)))
             (multiple-value-bind (expansion expandedp)
                 (%expand-compiler-macro (cons 'funcall arguments) name environment status)
               (cond (expandedp (convert expansion environment))
                     (t (%global-call name (%convert-arguments (rest arguments) environment)
                                      status environment))))))
          ((and literal (eq (first function) 'quote) (symbolp (second function)))
           ;; A quoted symbol always designates the global function.
           (let ((name (second function)))
             (%global-call name (%convert-arguments (rest arguments) environment)
                           (inline-status environment name nil) environment nil)))
          (t (make-call-node (convert function environment)
                             (%convert-arguments (rest arguments) environment))))))

(defun %convert-apply (arguments environment)
  "Convert (apply function argument... list). Without a list, it is an ordinary
call of APPLY, which signals the wrong number of arguments."
  (cond ((null (rest arguments))
         (%global-call 'apply (%convert-arguments arguments environment)
                       (inline-status environment 'apply) environment))
        (t (make-apply-node (convert (first arguments) environment)
                            (%convert-arguments (rest arguments) environment)))))

(defun %convert-lambda-call (lambda arguments environment)
  "Convert ((lambda lambda-list . body) . arguments)."
  (let ((values (%convert-arguments arguments environment)))
    (or (%inline-call nil lambda values environment)
        (make-call-node (%convert-lambda nil (second lambda) (cddr lambda) environment)
                        values))))

;;;; Special operators

(defparameter *special-operators*
  '((quote . %convert-quote) (function . %convert-function) (if . %convert-if)
    (progn . %convert-progn) (let . %convert-let-form) (let* . %convert-let*-form)
    (setq . %convert-setq) (flet . %convert-flet) (labels . %convert-labels)
    (macrolet . %convert-macrolet) (symbol-macrolet . %convert-symbol-macrolet)
    (block . %convert-block) (return-from . %convert-return-from)
    (tagbody . %convert-tagbody) (go . %convert-go) (catch . %convert-catch)
    (throw . %convert-throw) (unwind-protect . %convert-unwind-protect)
    (multiple-value-call . %convert-multiple-value-call)
    (multiple-value-prog1 . %convert-multiple-value-prog1) (the . %convert-the)
    (locally . %convert-locally) (eval-when . %convert-eval-when)
    (load-time-value . %convert-load-time-value) (progv . %convert-progv)
    (prim:named-lambda . %convert-named-lambda) (lambda . %convert-lambda-form))
  "The special operators and the functions that convert them.")

(defglobal *special-operator-buckets*
  (let ((buckets (make-array 32 :initial-element '())))
    (dolist (entry (reverse *special-operators*) buckets)
      (push entry (svref buckets (logand (target:symbol-hash (car entry)) 31)))))
  "The entries of *SPECIAL-OPERATORS* by the TARGET:SYMBOL-HASH of their names,
for conversion, which looks up the operator of every form.")

(defun %special-operator-handler (operator)
  "Return the function that converts the special form whose operator is the
symbol OPERATOR, or NIL if OPERATOR is not a special operator."
  (dolist (entry (svref *special-operator-buckets* (logand (target:symbol-hash operator) 31)) nil)
    (when (eq (car entry) operator)
      (return (cdr entry)))))

#+miser-xc-host
(defun special-operator-p (symbol)
  "True if SYMBOL names a special operator. LAMBDA, which the compiler converts
directly, is a macro. In Miser, the kernel defines SPECIAL-OPERATOR-P, so that
it works without the compiler."
  (and (%special-operator-handler symbol) (not (eq symbol 'lambda))))

(defun %convert-quote (form environment)
  (declare (ignore environment))
  (make-constant-node (quoted-object form)))

(defun %convert-function (form environment)
  (let ((name (second form)))
    (cond ((%function-name-p name)
           (let ((binding (lookup-function environment name)))
             (cond ((local-binding-p binding) (%local-reference binding))
                   ((macro-binding-p binding) (error "~S names a local macro." name))
                   (t (note-function-reference name nil)
                      (make-function-node name)))))
          ((%lambda-expression-p name)
           (%convert-lambda nil (second name) (cddr name) environment))
          ((and (consp name) (eq (first name) 'prim:named-lambda))
           (%convert-lambda (second name) (third name) (cdddr name) environment))
          (t (error "~S is not a function name or lambda expression." name)))))

(defun %convert-lambda-form (form environment)
  (%convert-lambda nil (second form) (cddr form) environment))

(defun %convert-named-lambda (form environment &optional function)
  (%convert-lambda (second form) (third form) (cdddr form) environment function))

(defun %convert-if (form environment)
  (destructuring-bind (test then &optional else) (rest form)
    (make-if-node (convert test environment) (convert then environment)
                  (convert else environment))))

(defun %convert-progn (form environment)
  (%progn (rest form) environment))

(defun %binding-name (binding)
  (cond ((consp binding) (first binding))
        (t binding)))

(defun %binding-value (binding)
  (cond ((consp binding) (second binding))
        (t nil)))

(defun %binding-node (names values body environment &optional ftype function)
  "Bind NAMES in parallel around BODY, converted in ENVIRONMENT. VALUES is
a list of initializer nodes for LET or one node for MULTIPLE-VALUE-BIND.
Binding just one variable needs only the primary value, as in LET."
  (multiple-value-bind (declarations forms) (parse-body body)
    (let ((vars '())
          (entries '()))
      (dolist (name names)
        (multiple-value-bind (var entry) (%bind name declarations)
          (push var vars)
          (push entry entries)))
      (setf vars (nreverse vars))
      (let* ((inner (augment-environment environment :variables entries))
             (body (cond (ftype (%parameter-body vars nil declarations forms inner nil ftype function))
                         (t (%body vars forms (add-declarations inner declarations names))))))
        (cond ((listp values) (make-let-node vars values body))
              ((rest vars) (make-mv-bind-node vars values body))
              (t (make-let-node vars (list values) body)))))))

(defun %convert-let (bindings body environment)
  (%binding-node (mapcar '%binding-name bindings)
                 (mapcar (lambda (binding) (convert (%binding-value binding) environment)) bindings)
                 body environment))

(defun %convert-let-form (form environment)
  (%convert-let (second form) (cddr form) environment))

(defun %specifier-names (specifier)
  "Return the start of the declaration SPECIFIER and the variables it declares
after that, or NIL and NIL if it declares no variables."
  (let ((head (first specifier)))
    (cond ((member head '(special ignore ignorable dynamic-extent))
           (values (list head) (remove-if-not 'symbolp (rest specifier))))
          ((eq head 'type) (values (list head (second specifier)) (cddr specifier)))
          ((%type-declaration specifier) (values (list head) (rest specifier)))
          (t (values nil nil)))))

(defun %split-declarations (declarations name)
  "Return the parts of the declaration specifiers DECLARATIONS that declare the
variable NAME, and the other parts."
  (let ((own '())
        (others '()))
    (dolist (specifier declarations)
      (multiple-value-bind (start names) (%specifier-names specifier)
        (cond ((not (member name names)) (push specifier others))
              (t (push (append start (list name)) own)
                 (let ((rest (remove name (nthcdr (length start) specifier))))
                   (when rest
                     (push (append start rest) others)))))))
    (values (nreverse own) (nreverse others))))

(defun %convert-let*-form (form environment)
  "Convert LET* as nested LETs. A declaration of a variable applies to its last
binding, and the other declarations to the body only."
  (let ((bindings (second form)))
    (cond ((null (rest bindings)) (%convert-let bindings (cddr form) environment))
          (t (multiple-value-bind (declarations forms) (parse-body (cddr form))
               (let ((name (%binding-name (first bindings))))
                 (multiple-value-bind (own others)
                     (cond ((member name (rest bindings) :key '%binding-name)
                            (values '() declarations))
                           (t (%split-declarations declarations name)))
                   (%convert-let (list (first bindings))
                                 `((declare ,@own)
                                   (let* ,(rest bindings) (declare ,@others) ,@forms))
                                 environment))))))))

(defun %setq-pairs (form)
  (let ((pairs (rest form)))
    (when (oddp (length pairs))
      (error "Odd number of arguments to SETQ: ~S" form))
    pairs))

(defun %convert-setq (form environment)
  (let ((nodes '()))
    (do ((tail (%setq-pairs form) (cddr tail)))
        ((null tail))
      (push (%convert-assignment (first tail) (second tail) environment) nodes))
    (cond ((null nodes) (make-constant-node nil))
          ((null (rest nodes)) (first nodes))
          (t (make-progn-node (nreverse nodes))))))

(defun %convert-assignment (name value environment)
  (let ((binding (lookup-variable environment name)))
    (multiple-value-bind (expansion symbol-macro-p)
        (cond ((or (not (symbolp name)) (var-p binding) (special-binding-p binding))
               (values nil nil))
              (t (macroexpand-1 name environment)))
      (cond (symbol-macro-p (convert `(setf ,expansion ,value) environment))
            ((var-p binding)
             (make-set-node binding (%assigned-value binding (convert value environment)
                                                     environment)))
            (t (%check-variable name)
               (let ((globalp (and (prim:%global-global-p name) t)))
                 (unless (or globalp (special-binding-p binding) (prim:%global-special-p name))
                   (%warn-undefined-variable name))
                 (make-global-set-node name (%assigned-special-value
                                             name binding (convert value environment) environment)
                                       globalp)))))))

(defun %local-binding (definition)
  (destructuring-bind (name lambda-list &rest body) definition
    (multiple-value-bind (declarations forms documentation) (parse-body body :documentation t)
      (%make-local-binding
       (make-var name nil *lambda*)
       `(lambda ,lambda-list
          ,@(when documentation (list documentation))
          (declare ,@declarations)
          (block ,(cond ((consp name) (second name)) (t name)) ,@forms))))))

(defun %local-function (binding)
  "Convert BINDING once, possibly on demand from an earlier LABELS sibling.
Its parent is the function that binds it, not necessarily the caller."
  (or (local-binding-lambda binding)
      (let* ((var (local-binding-var binding))
             (*lambda* (var-lambda var))
             (expansion (local-binding-expansion binding)))
        (setf (local-binding-lambda binding)
              (%convert-lambda (var-name var) (second expansion) (cddr expansion)
                               (local-binding-environment binding) binding)))))

(defun %labels-environment (environment bindings declarations)
  "Within LABELS definitions, only the INLINE and NOTINLINE declarations
that concern those particular functions have scope."
  (let ((inline (remove-if-not (lambda (entry) (member (car entry) bindings))
                               (%inline-entries declarations environment))))
    (cond (inline (augment-environment environment :inline inline))
          (t environment))))

(defun %local-function-environments (definitions declarations environment recursive-p)
  "Return the environments of the body and definitions of FLET or LABELS,
and the local function bindings."
  (let* ((bindings (mapcar '%local-binding definitions))
         (entries (mapcar (lambda (binding)
                            (cons (var-name (local-binding-var binding)) binding))
                          bindings))
         (inner (augment-environment environment :functions entries))
         (scope (if recursive-p
                    (%labels-environment inner bindings declarations)
                    environment)))
    (values inner scope bindings)))

(defun %convert-local-functions (form environment recursive-p)
  (multiple-value-bind (declarations forms) (parse-body (cddr form))
    (multiple-value-bind (inner definitions bindings)
        (%local-function-environments (second form) declarations environment recursive-p)
      (dolist (binding bindings)
        (setf (local-binding-environment binding) definitions))
      (mapc '%local-function bindings)
      (let ((body (%progn forms (add-declarations inner declarations)))
            (vars '())
            (values '()))
        (dolist (binding bindings)
          (unless (and (local-binding-inline-call-p binding)
                       (not (local-binding-referenced-p binding)))
            (push (local-binding-var binding) vars)
            (push (local-binding-lambda binding) values)))
        (cond (vars (make-let-node (nreverse vars) (nreverse values) body recursive-p t))
              (t body))))))

(defun %convert-flet (form environment)
  (%convert-local-functions form environment nil))

(defun %convert-labels (form environment)
  (%convert-local-functions form environment t))

(defun %macro-entry (definition environment)
  "Return the environment entry of the MACROLET DEFINITION, whose expander is
compiled with EVAL with the local macros and symbol macros of ENVIRONMENT,
where the MACROLET is. Neither making the expander nor compiling it changes
*GENSYM-COUNTER*."
  (destructuring-bind (name lambda-list &rest body) definition
    (cons name (make-macro-binding
                (let ((*gensym-counter* *gensym-counter*))
                  (eval-in-environment (macro-expander name lambda-list body) environment))
                definition))))

(defun macrolet-environment (definitions environment)
  "Return ENVIRONMENT with the local macros of the MACROLET DEFINITIONS."
  (augment-environment environment
                       :functions (mapcar (lambda (definition) (%macro-entry definition environment))
                                          definitions)))

;;; On the target, MISER-EXT:SIMPLE-PROGRAM-ERROR is defined with the other
;;; conditions; the host, which runs this file too, needs its own.
#+miser-xc-host
(define-condition simple-program-error (program-error simple-condition) ())

(defun quoted-object (form)
  "Return the object that FORM, (quote object), quotes. Signal a PROGRAM-ERROR
if FORM does not have exactly one object."
  (unless (and (consp (rest form)) (null (cddr form)))
    (error 'simple-program-error :format-control "~S does not quote exactly one object."
                                 :format-arguments (list form)))
  (second form))

(defun %symbol-macro-entry (binding)
  "Return the environment entry of the SYMBOL-MACROLET BINDING, (name expansion)."
  (let ((name (first binding)))
    (when (and (symbolp name)
               (or (prim:%global-special-p name)
                   (prim:%global-global-p name)
                   (nth-value 1 (prim:%global-constant name))))
      (error 'simple-program-error :format-control "SYMBOL-MACROLET cannot bind the global variable ~S."
                                   :format-arguments (list name)))
    (%check-variable name)
    (cons name (make-symbol-macro-binding (second binding)))))

(defun symbol-macrolet-environment (bindings body environment)
  "Return ENVIRONMENT with the symbol macros of the SYMBOL-MACROLET BINDINGS,
which its BODY must not declare special."
  (let ((entries (mapcar '%symbol-macro-entry bindings))
        (specials (%declared-specials (parse-body body))))
    (dolist (entry entries)
      (when (member (car entry) specials)
        (error 'simple-program-error
               :format-control "SYMBOL-MACROLET cannot bind ~S, which its body declares special."
               :format-arguments (list (car entry)))))
    (augment-environment environment :variables entries)))

(defun %convert-macrolet (form environment)
  (%convert-locally (cons 'locally (cddr form))
                    (macrolet-environment (second form) environment)))

(defun %convert-symbol-macrolet (form environment)
  (%convert-locally (cons 'locally (cddr form))
                    (symbol-macrolet-environment (second form) (cddr form) environment)))

(defun %convert-locally (form environment)
  (multiple-value-bind (declarations forms) (parse-body (rest form))
    (%progn forms (add-declarations environment declarations))))

(defun %convert-the (form environment)
  "Convert (the type form): the value is checked against the type, except in
tail position, if the policy is safe."
  (destructuring-bind (type value) (rest form)
    (let ((node (convert value environment)))
      (cond ((< (policy environment 'safety) 1) node)
            (t (%check node type environment))))))

(defun %convert-eval-when (form environment)
  (cond ((intersection (second form) '(:execute eval)) (%progn (cddr form) environment))
        (t (make-constant-node nil))))

(defun %convert-load-time-value (form environment)
  (cond ((null *load-time-value-hook*) (convert (second form) nil))
        ((null *inline-actions*) (funcall *load-time-value-hook* (second form) environment))
        (t (let* ((box (list nil))
                  (node (make-ltv-node box)))
             ;; Neither emit a tape operation nor evaluate FORM for an
             ;; expansion that a later recursive call may discard. Share BOX
             ;; across any COPY-STRUCTURE clones made under high DEBUG.
             (%after-inlining
              (lambda ()
                (let ((value (funcall *load-time-value-hook* (second form) environment)))
                  (setf (car box)
                        (etypecase value
                          (ltv-node (let ((cell (ltv-node-cell value)))
                                      (if (consp cell) (car cell) cell)))
                          (constant-node (make-cell (constant-node-value value))))))))
             node))))

(defun %convert-progv (form environment)
  (destructuring-bind (symbols values &rest body) (rest form)
    (make-progv-node (convert `(prim:%check-progv-symbols ,symbols) environment)
                     (convert values environment)
                     (%progn body environment))))

(defun %convert-block (form environment)
  (let* ((name (second form))
         (info (make-block-info *lambda* (make-var (make-symbol "BLOCK") nil *lambda*))))
    (make-block-node info (%progn (cddr form)
                                  (augment-environment environment
                                                       :blocks (list (cons name info)))))))

(defun %convert-return-from (form environment)
  (let ((info (lookup-block environment (second form))))
    (unless info
      (error "RETURN-FROM to an unknown block: ~S" form))
    (make-return-node info (convert (third form) environment))))

(defun %convert-tagbody (form environment)
  (let* ((info (make-tagbody-info *lambda* (make-var (make-symbol "TAGBODY") nil *lambda*)))
         (items (mapcar (lambda (item)
                          (cond ((or (symbolp item) (integerp item)) (make-tag-info item info))
                                (t item)))
                        (rest form)))
         (tags (remove-if-not 'tag-info-p items))
         (environment (augment-environment
                       environment
                       :tags (mapcar (lambda (tag) (cons (tag-info-name tag) tag)) tags))))
    (setf (tagbody-info-tags info) tags)
    (make-tagbody-node info (mapcar (lambda (item)
                                      (cond ((tag-info-p item) item)
                                            (t (convert item environment))))
                                    (remove-if-not (lambda (item)
                                                     (or (consp item) (tag-info-p item)))
                                                   items)))))

(defun %convert-go (form environment)
  (let ((tag (lookup-tag environment (second form))))
    (unless tag
      (error "GO to an unknown tag: ~S" form))
    (make-go-node tag)))

(defun %convert-catch (form environment)
  (make-catch-node (convert (second form) environment) (%progn (cddr form) environment)))

(defun %convert-throw (form environment)
  (make-throw-node (convert (second form) environment) (convert (third form) environment)))

(defun %convert-unwind-protect (form environment)
  (make-protect-node (convert (second form) environment) (%progn (cddr form) environment)))

(defun %convert-multiple-value-prog1 (form environment)
  (make-mv-prog1-node (convert (second form) environment)
                      (%convert-arguments (cddr form) environment)))

(defun %values-list-node (form environment)
  (make-mv-call-node (make-function-node 'list) (convert form environment)))

(defun %bind-variables (lambda)
  "Return the variables of LAMBDA if it has the form
(lambda (&optional var... &rest rest) (declare (ignore rest)) ...), which
MULTIPLE-VALUE-BIND makes and which accepts and ignores extra values, else NIL."
  (let* ((lambda-list (second lambda))
         (tail (member '&rest lambda-list))
         (variables (ldiff (rest lambda-list) tail))
         (rest (and (= (length tail) 2) (second tail))))
    (and (eq (first lambda-list) '&optional)
         variables
         (every (lambda (item)
                  (and (symbolp item) item (not (member item lambda-list-keywords))))
                variables)
         (symbolp rest)
         rest
         (not (keywordp rest))
         (not (eq rest t))
         (not (nth-value 1 (prim:%global-constant rest)))
         (not (prim:%global-global-p rest))
         (not (prim:%global-special-p rest))
         (equal (third lambda) `(declare (ignore ,rest)))
         (not (member rest (%declared-specials (parse-body (cdddr lambda)))))
         variables)))

(defun %convert-multiple-value-call (form environment)
  (destructuring-bind (function &rest forms) (rest form)
    (let* ((lambda (cond ((and (consp function) (eq (first function) 'function)
                               (consp (second function)) (eq (first (second function)) 'lambda))
                          (second function))
                         ((and (consp function) (eq (first function) 'lambda)) function)
                         (t nil)))
           (variables (and lambda (= (length forms) 1) (%bind-variables lambda))))
      (cond (variables
             (%binding-node variables (convert (first forms) environment) (cdddr lambda) environment))
            ((null forms) (make-call-node (convert function environment) '()))
            ((null (rest forms))
             (make-mv-call-node (convert function environment) (convert (first forms) environment)))
            (t (make-apply-node
                (convert function environment)
                (list (make-call-node 'append (mapcar (lambda (form)
                                                        (%values-list-node form environment))
                                                      forms)))))))))

;;;; Lambda lists

(defun %parse-optional (item)
  "Return the name, default form, and supplied-p name of an &optional or &aux ITEM."
  (cond ((consp item) (values (first item) (second item) (third item)))
        (t (values item nil nil))))

(defun %parse-key (item)
  "Return the keyword, name, default form, and supplied-p name of a &key ITEM."
  (multiple-value-bind (spec default supplied) (%parse-optional item)
    (cond ((consp spec) (values (first spec) (second spec) default supplied))
          (t (values (intern (symbol-name spec) '#:keyword) spec default supplied)))))

(defconstant +lambda-parameters-limit+
  #.(miser-internal/layout:constant-value 'miser-internal/layout::lambda-parameters-limit)
  "Miser's LAMBDA-PARAMETERS-LIMIT, in the cross-compiler too.")

(defun %check-parameter-count (lambda-list)
  "Count parameter names, including supplied-p variables but not &AUX bindings.
Signal a PROGRAM-ERROR if there are LAMBDA-PARAMETERS-LIMIT or more."
  (let ((count 0))
    (dolist (item lambda-list)
      (when (eq item '&aux)
        (return))
      (unless (member item lambda-list-keywords)
        (incf count)
        (when (and (consp item) (third item))
          (incf count))))
    (when (>= count +lambda-parameters-limit+)
      (error 'simple-program-error
             :format-control "A lambda list has ~D parameters, but fewer than ~D are allowed."
             :format-arguments (list count +lambda-parameters-limit+)))))

(defun %rest-inputs (node types start environment)
  "Make inputs up to the last constrained position in the rest list.
ENTRY can collect the raw keyword pairs even without a source &REST.
Checking parsed values instead would miss duplicates."
  (let ((last (position-if-not (lambda (type) (eq (runtime-check-type type environment) t))
                               types :start start :from-end t)))
    (when last
      (unless (lambda-node-rest node)
        (setf (lambda-node-rest node) (make-var (make-symbol "KEYWORDS") nil node)))
      (setf (lambda-node-rest-inputs node)
            (loop :for i :from start :to last :collect (make-var (make-symbol "ARG") nil node))))))

(defun %ftype-parameters (node vars types checked contract-environment body-environment inline-name)
  "Match a fixed signature to incoming arguments, not to the variables
of the lambda list. Supplied-p variables and defaults are not inputs,
and keyword arguments occupy their original positions in the rest list."
  (unless (%fixed-arguments-p types) (return-from %ftype-parameters))
  (let* ((required (if node (lambda-node-required node) vars))
         (optional (and node (lambda-node-optional node)))
         (rest (and node (lambda-node-rest node)))
         (keys (and node (lambda-node-key-p node)))
         (fixed (not (or optional rest keys)))
         (count (length types))
         (minimum (length required))
         (limit (+ minimum (length optional)))
         (extra (- count limit)))
    (when (or (< count minimum)
              (and (plusp extra) (if keys (oddp extra) (not rest))))
      ;; An inline call has already reported any arity mismatch.
      (when node
        (%warn-arity (lambda-node-name node) ':definition count
                     (if (plusp extra) limit minimum)))
      (return-from %ftype-parameters))
    (when (or checked inline-name)
      (let ((parameters (if fixed required
                            (append required (mapcar 'first optional)
                                    (when (plusp extra)
                                      (%rest-inputs node types limit contract-environment)))))
            (name (or inline-name (lambda-node-name node))))
        ;; Only for fixed entry can a local declaration check the input
        ;; before a default has a chance to change it.
        (loop :for var :in parameters
              :for raw-type :in types
              :for type := (runtime-check-type raw-type contract-environment)
              :for index :from 1
              :unless (or (eq type t)
                          (and checked fixed (var-type var)
                               (equal type (runtime-check-type (var-type var) body-environment))
                               (plusp (policy body-environment 'safety))))
                :do (setf (var-entry-check var)
                          (if checked
                              (%binding-check var type nil name index)
                              (make-argument-assertion (make-ref-node var) type name index))))))))

(defun %parameter-body (vars aux declarations forms environment &optional node ftype inline-name)
  "Convert the body of an ordinary or inlined function after binding VARS.
The free declarations apply to the body but not to the &AUX init forms."
  (let* ((body-environment (add-declarations environment declarations (mapcar 'var-name vars)))
         ;; A global inline call checks its contract in the caller's policy.
         ;; Declarations inside the expansion govern its body instead.
         (contract-environment (if inline-name environment body-environment))
         (checked (and ftype (plusp (policy contract-environment 'safety)))))
    (when ftype
      (%ftype-parameters node vars (second ftype) checked
                         contract-environment body-environment inline-name))
    (when node
      (setf (lambda-node-debug node) (policy body-environment 'debug)))
    (let ((body (cond (aux
                       (%body vars `((let* ,aux (declare ,@declarations) ,@forms))
                              body-environment environment))
                      (t (%body vars forms body-environment)))))
      (cond ((and checked (cddr ftype))
             (%check body (third ftype) contract-environment nil
                     (or inline-name (lambda-node-name node)) ':result))
            (t body)))))

(defun %inline-keywords (arguments keys allow-other-keys)
  "Match the keyword argument nodes ARGUMENTS to KEYS. Return an alist in
call order, so the first occurrence wins, and true. Leave computed names
and calls that may signal an argument error to the ordinary function entry."
  (let ((entries '())
        (unknown nil))
    (do ((tail arguments (cddr tail)))
        ((null tail))
      (unless (and (rest tail) (constant-node-p (first tail))
                   (symbolp (constant-node-value (first tail))))
        (return-from %inline-keywords (values nil nil)))
      (let ((name (constant-node-value (first tail))))
        (unless (or (eq name ':allow-other-keys) (assoc name keys))
          (setf unknown t))
        (push (cons name (second tail)) entries)))
    (setf entries (nreverse entries))
    (let ((allow (cdr (assoc ':allow-other-keys entries))))
      (values entries (or (not unknown) allow-other-keys
                          (and (constant-node-p allow) (constant-node-value allow)))))))

(defun %match-inline-arguments (lambda-list arguments)
  "Match ARGUMENTS before expanding any code. Return true, the parallel
inputs (parameter-name or temporary . argument node), and the sequential
bindings (name value-node default-form), or NIL to make an ordinary call.
Only keyword values can be reordered, repeated in &REST, or discarded."
  (let* ((required (section-parameters lambda-list))
         (optional (section-parameters lambda-list '&optional))
         (rest (second (or (member '&rest lambda-list) (member '&body lambda-list))))
         (key-p (member '&key lambda-list))
         (count (length arguments))
         (inputs '())
         (bindings '()))
    (when (or (>= count call-arguments-limit)
              (< count (length required))
              (and (not rest) (not key-p) (> count (+ (length required) (length optional)))))
      (return-from %match-inline-arguments nil))
    (labels ((bind (name value parallel-p &optional default)
               (cond (parallel-p (push (cons name value) inputs))
                     (t (push (list name value default) bindings))))
             (save (value)
               (cond ((constant-node-p value) value)
                     (t (let ((var (make-var (make-symbol "ARG") nil *lambda*)))
                          (bind var value t)
                          (make-ref-node var)))))
             (parameter (name default supplied value positional-p)
               (let ((parallel-p (and positional-p value)))
                 (bind name value parallel-p default)
                 (when supplied
                   (bind supplied (make-constant-node (not (null value))) parallel-p)))))
      (dolist (name required)
        (bind name (pop arguments) t))
      (dolist (item optional)
        (multiple-value-bind (name default supplied) (%parse-optional item)
          (parameter name default supplied (pop arguments) t)))
      (when key-p
        (setf arguments (mapcar #'save arguments)))
      (when rest
        (bind rest (make-call-node 'list arguments) (and arguments (not key-p))))
      (when key-p
        (let ((keys (mapcar (lambda (item) (multiple-value-list (%parse-key item)))
                            (section-parameters lambda-list '&key))))
          (multiple-value-bind (entries validp)
              (%inline-keywords arguments keys (member '&allow-other-keys lambda-list))
            (unless validp
              (return-from %match-inline-arguments nil))
            (dolist (key keys)
              (destructuring-bind (keyword name default supplied) key
                (parameter name default supplied (cdr (assoc keyword entries)) nil))))))
      (values t (nreverse inputs) (nreverse bindings)))))

(defun %inline-lets (input-vars inputs lets body)
  "Bind INPUT-VARS in parallel around the sequential LETS, latest first."
  ;; A skipped default form may be the only use of a parameter.
  (flet ((mark-ignorable (var)
           (unless (var-ignore var)
             (setf (var-ignore var) 'ignorable))))
    (mapc #'mark-ignorable input-vars)
    (dolist (binding lets)
      (mark-ignorable (car binding))
      (setf body (make-let-node (list (car binding)) (list (cdr binding)) body))))
  (make-let-node input-vars (mapcar 'cdr inputs) body))

(defun %inline-local-parameters (lambda inputs bindings)
  "Bind the copied parameters of LAMBDA to the matched arguments or to
their already converted defaults. Argument temporaries belong to the caller."
  (let ((parameters (lambda-parameters lambda))
        (defaults (append (lambda-node-optional lambda) (mapcar 'rest (lambda-node-keys lambda))))
        (lets '()))
    (flet ((parameter (name)
             (if (var-p name) name (find name parameters :key 'var-name))))
      (let ((vars (mapcar (lambda (input) (parameter (car input))) inputs)))
        (dolist (binding bindings)
          (let* ((var (parameter (first binding)))
                 (init (or (second binding) (second (assoc var defaults)))))
            (push (cons var init) lets)))
        (%inline-lets vars inputs lets (lambda-node-body lambda))))))

(defun %inline-parameter-body (inputs bindings aux body environment ftype function)
  "Evaluate the inputs once in order, then bind the remaining parameters
in lambda-list order, converting a default before binding its parameter."
  (multiple-value-bind (declarations forms) (parse-body body :documentation t)
    (let ((vars '())
          (lets '()))
      (flet ((bind (name)
               (multiple-value-bind (var entry) (%bind name declarations)
                 (push var vars)
                 (setf environment (augment-environment environment :variables (list entry)))
                 var)))
        (let ((input-vars (mapcar (lambda (input)
                                    (let ((name (car input)))
                                      (if (var-p name) name (bind name))))
                                  inputs)))
          (dolist (binding bindings)
            (destructuring-bind (name value default) binding
              (let ((init (or value (convert default environment))))
                (push (cons (bind name) init) lets))))
          (%inline-lets input-vars inputs lets
                        (%parameter-body (nreverse vars) aux declarations forms environment
                                         nil ftype function)))))))

(defun convert-lambda (name lambda-list body environment &optional function)
  "Convert a function with NAME, LAMBDA-LIST, and BODY, in ENVIRONMENT, to a
lambda-node, with a fresh inlining context for this template. FUNCTION
names the global function being defined, if any."
  (let ((*lambda* nil)
        (*inlining* '())
        (*recursive-inlines* '())
        (*inline-actions* nil))
    (multiple-value-prog1 (%convert-lambda name lambda-list body environment function)
      (dolist (group (reverse *recursive-inlines*))
        (warn 'recursive-inlining-warning :names (mapcar '%inline-name group))))))

(defun %convert-lambda (name lambda-list body environment &optional function)
  "Convert a function within the current template. FUNCTION identifies the
definition for recursion through inline calls. The node records LAMBDA-LIST
for debug info unless BODY has a DEBUG-LAMBDA-LIST declaration."
  (let* ((node (make-lambda-node name *lambda*))
         (*lambda* node)
         (*inlining* (if function (cons function *inlining*) *inlining*)))
    (%check-parameter-count lambda-list)
    (multiple-value-bind (declarations forms documentation) (parse-body body :documentation t)
      (setf (lambda-node-debug node) (policy (add-declarations environment declarations) 'debug))
      (setf (lambda-node-lambda-list node)
            (let ((recorded (find-if (lambda (specifier)
                                       (and (consp specifier)
                                            (eq (first specifier) 'debug-lambda-list)))
                                     declarations)))
              (cond (recorded (second recorded))
                    (t lambda-list)))
            (lambda-node-documentation node) documentation)
      (let ((state ':required)
            (vars '())
            (aux '()))
        (flet ((bind (name)
                 (multiple-value-bind (var entry) (%bind name declarations)
                   (push var vars)
                   (setf environment (augment-environment environment :variables (list entry)))
                   var))
               (default (form)
                 (convert form environment)))
          (dolist (item lambda-list)
            (case item
              ((&optional) (setf state ':optional))
              ((&rest &body) (setf state ':rest))
              ((&key) (setf state ':key
                            (lambda-node-key-p node) t))
              ((&allow-other-keys) (setf (lambda-node-allow-other-keys-p node) t))
              ((&aux) (setf state ':aux))
              (otherwise
               (case state
                 ((:required) (push (bind item) (lambda-node-required node)))
                 ((:optional)
                  (multiple-value-bind (name default supplied) (%parse-optional item)
                    (let* ((default (default default))
                           (var (bind name)))
                      (push (list var default (and supplied (bind supplied)))
                            (lambda-node-optional node)))))
                 ((:rest) (setf (lambda-node-rest node) (bind item)))
                 ((:key)
                  (multiple-value-bind (keyword name default supplied) (%parse-key item)
                    (let* ((default (default default))
                           (var (bind name)))
                      (push (list keyword var default (and supplied (bind supplied)))
                            (lambda-node-keys node)))))
                 (otherwise (push item aux))))))
          (setf (lambda-node-required node) (nreverse (lambda-node-required node))
                (lambda-node-optional node) (nreverse (lambda-node-optional node))
                (lambda-node-keys node) (nreverse (lambda-node-keys node))
                vars (nreverse vars))
          (setf (lambda-node-body node)
                (%parameter-body vars (nreverse aux) declarations forms environment node
                                 (and (%function-name-p function)
                                      (proclaimed-function-type function environment)))))))
    node))

;;;; Recursive macro expansion

(defun %expand-forms (forms environment)
  (mapcar (lambda (form) (macroexpand-all form environment)) forms))

(defun %expand-body (body forms environment declarations &optional bound)
  "Keep the declarations and docstring preceding FORMS in BODY as written."
  (let ((inner (add-declarations environment declarations bound)))
    (nconc (ldiff body forms) (%expand-forms forms inner))))

(defun %expand-locally (body environment)
  (multiple-value-bind (declarations forms) (parse-body body)
    (%expand-body body forms environment declarations)))

(defun %expand-bindings (form environment &optional (kind 'lambda))
  "Expand (name bindings . body) for LET, LET*, a lambda expression, or a
local function definition. Only LET has parallel initializers."
  (destructuring-bind (name bindings &rest body) form
    (multiple-value-bind (declarations forms) (parse-body body :documentation (eq kind 'lambda))
      (let ((inner environment)
            (bound '())
            (expanded '()))
        (flet ((bind (name)
                 (let ((entry (nth-value 1 (%bind name declarations))))
                   (push name bound)
                   (setf inner (augment-environment inner :variables (list entry))))))
          (dolist (item bindings)
            (cond ((and (eq kind 'lambda) (member item lambda-list-keywords))
                   (push item expanded))
                  (t (multiple-value-bind (spec value supplied) (%parse-optional item)
                       (let ((scope (if (eq kind 'let) environment inner)))
                         (push (if (and (consp item) (rest item))
                                   (list* spec (macroexpand-all value scope) (cddr item))
                                   item)
                               expanded))
                       (bind (if (consp spec) (second spec) spec))
                       (when supplied (bind supplied)))))))
        (list* name (nreverse expanded) (%expand-body body forms inner declarations bound))))))

(defun %expand-local-functions (form environment)
  (destructuring-bind (operator definitions &rest body) form
    (multiple-value-bind (declarations forms) (parse-body body)
      (multiple-value-bind (inner scope)
          (%local-function-environments definitions declarations environment
                                        (eq operator 'labels))
        (list* operator
               (mapcar (lambda (definition) (%expand-bindings definition scope)) definitions)
               (%expand-body body forms inner declarations))))))

(defun %expand-setq (form environment)
  "An assignment to a symbol macro is a SETF of its expansion."
  (flet ((assignment (name value)
           (%check-variable name)
           (multiple-value-bind (place expandedp) (macroexpand-1 name environment)
             (if expandedp
                 (macroexpand-all `(setf ,place ,value) environment)
                 `(setq ,name ,(macroexpand-all value environment))))))
    (let ((pairs (%setq-pairs form)))
      (cond ((null pairs) form)
            ((null (cddr pairs)) (assignment (first pairs) (second pairs)))
            (t (cons 'progn (loop :for (name value) :on pairs :by #'cddr
                                  :collect (assignment name value))))))))

(defun %expand-tagbody-item (item environment)
  (cond ((atom item) item)
        (t (let ((form (macroexpand-all item environment)))
             ;; A statement that expands to a symbol or integer is not a tag.
             (if (or (symbolp form) (integerp form)) `(progn ,form) form)))))

(defun macroexpand-all (form &optional environment)
  "Return FORM with macros and symbol macros recursively expanded in their
lexical environments. ENVIRONMENT defaults to the null lexical environment.
As with MACROEXPAND, expanders run through *MACROEXPAND-HOOK*. FORM is
not evaluated and compiler macros are not expanded."
  (let ((form (macroexpand form environment)))
    (when (atom form)
      (return-from macroexpand-all form))
    (let ((operator (first form)))
      (case operator
        ((quote go) form)
        ((function)
         (let ((target (second form)))
           (cond ((%lambda-expression-p target)
                  (list 'function (%expand-bindings target environment)))
                 ((and (consp target) (eq (first target) 'prim:named-lambda))
                  (list 'function (macroexpand-all target environment)))
                 (t form))))
        ((prim:named-lambda) (cons operator (%expand-bindings (rest form) environment)))
        ((let let*) (%expand-bindings form environment operator))
        ((flet labels) (%expand-local-functions form environment))
        ((setq) (%expand-setq form environment))
        ((locally) (cons operator (%expand-locally (rest form) environment)))
        ((macrolet symbol-macrolet)
         (let* ((bindings (second form))
                (body (cddr form))
                (inner (if (eq operator 'macrolet)
                           (macrolet-environment bindings environment)
                           (symbol-macrolet-environment bindings body environment))))
           (list* operator bindings (%expand-locally body inner))))
        ((tagbody)
         (cons operator (mapcar (lambda (item) (%expand-tagbody-item item environment))
                                (rest form))))
        ((block return-from the eval-when)
         (list* operator (second form) (%expand-forms (cddr form) environment)))
        ((load-time-value)
         (list* operator (macroexpand-all (second form)) (cddr form)))
        (otherwise
         (cons (if (%lambda-expression-p operator)
                   (%expand-bindings operator environment)
                   operator)
               (%expand-forms (rest form) environment)))))))
