(defpackage #:miser-internal/kernel/environment
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-ext #:with-compilation-policy)
  (:import-from #:miser-internal/kernel/early-macros
                #:check-package-lock #:%check-symbol #:%set-property
                #:*definition-sources-enabled*)
  (:export
   #:remove-compile-time-properties
   #:inline-expansion
   #:setf-inline-expansion
   #:*pending-documented-symbols*
   #:*documented-symbol-recorder*
   #:note-documented-symbol
   #:*definition-sources-enabled*
   #:*pending-definition-sources*
   #:*definition-source-recorder*
   #:*pending-source-file-handles*
   #:*source-file-interner*
   #:unwrap-source-file
   #:*init-global-hook*)
  (:documentation
   "The global environment of the cold runtime: the definition and query
functions of MISER-INTERNAL/KERNEL/PRIMITIVES, SPECIAL-OPERATOR-P, PROCLAIM, the
constants of the standard that the virtual machine and the compiler
determine, and the variables of the reader, the compiler, and LOAD.

For now, global macros, compiler macros, symbol macros, special
proclamations, and constants are recorded in the property lists of their
names, under symbols of this package, since CLHS 11.1.2.1.1 forbids
indicators of the standard packages on symbols of COMMON-LISP. The cross-compiler keeps the same
information in tables of its own (src/bootstrap/xc-environment.lisp).
Genesis performs %DEFUN, %DEFPACKAGE, and %IN-PACKAGE itself when it loads
the cold world, so their definitions here serve Miser once it runs."))

(in-package #:miser-internal/kernel/environment)

(defun %property (symbol indicator)
  (%check-symbol symbol)
  (let ((plist (%object-ref symbol ':symbol ':plist)))
    (loop
      (cond ((atom plist) (return (values nil nil)))
            ((eq (car plist) indicator) (return (values (car (cdr plist)) t)))
            (t (setq plist (cdr (cdr plist))))))))

(defun %defun (name function)
  (let ((symbol (%name-symbol name)))
    (check-package-lock "Defining the function" name)
    (when (%property symbol 'miser-internal/kernel/defstruct:structure-function)
      (remprop symbol 'miser-internal/kernel/defstruct:structure-function))
    (cond ((symbolp name)
           (when (%property name 'macro)
             (%set-property name 'macro nil))
           (%object-set name ':symbol ':function function))
          (t (%object-set (%function-cell name) ':function-cell ':function function)))
    name))

(defun %defmacro (name expander)
  (check-package-lock "Defining the macro" name)
  (when (%property name 'miser-internal/kernel/defstruct:structure-function)
    (remprop name 'miser-internal/kernel/defstruct:structure-function))
  (%set-property name 'macro expander)
  (%object-set name ':symbol ':function
               (%primitive 'root #.(miser-internal/bootstrap/genesis:root ':undefined-function)))
  name)

(defun %define-compiler-macro (name expander)
  (check-package-lock "Defining the compiler macro" name)
  (%set-property (%name-symbol name)
                 (%name-indicator name 'compiler-macro-expander 'setf-compiler-macro-expander)
                 expander)
  name)

(defun %define-symbol-macro (name expansion &optional source-file source-position)
  (%check-symbol name)
  (when (%global-global-p name)
    (error "~S names a global variable, which cannot be defined as a symbol macro." name))
  (check-package-lock "Defining the symbol macro" name)
  (%set-property name 'symbol-macro expansion)
  (%set-definition-source name ':symbol-macro source-file source-position)
  name)

(defun %defconstant (name value &optional source-file source-position)
  (%check-symbol name)
  (when (%global-global-p name)
    (error "~S names a global variable, which cannot be defined as a constant." name))
  (check-package-lock "Defining the constant" name)
  (%object-set name ':symbol ':value value)
  (%set-property name 'constant t)
  (%set-definition-source name ':constant source-file source-position)
  name)

(defun %proclaim-special (name)
  (%check-symbol name)
  (when (%global-global-p name)
    (error "~S names a global variable, which cannot be proclaimed special." name))
  (check-package-lock "Proclaiming special" name)
  (%set-property name 'proclaimed-special t)
  name)

(defun %proclaim-global (name)
  (%check-symbol name)
  (when (or (null name) (eq name t) (keywordp name) (nth-value 1 (%global-constant name)))
    (error "~S names a constant, which cannot be proclaimed global." name))
  (when (%global-special-p name)
    (error "~S is already proclaimed special, and cannot be proclaimed global." name))
  (when (nth-value 1 (%global-symbol-macro name))
    (error "~S names a symbol macro, which cannot be proclaimed global." name))
  (check-package-lock "Proclaiming global" name)
  (unless (%primitive 'set-symbol-global name t)
    (error "~S has been dynamically bound, and cannot be proclaimed global." name))
  name)

(defvar *init-global-hook* nil
  "A function of a symbol and a zero-argument thunk that initializes a global
variable once across threads, or NIL during early cold init.")

(defun %init-global (name thunk)
  "Initialize the global variable NAME with the result of calling THUNK if NAME
is currently unbound, publishing atomically only if still unbound."
  (%check-symbol name)
  (unless (boundp name)
    (cond ((and (boundp '*init-global-hook*) *init-global-hook*)
           (funcall *init-global-hook* name thunk))
          (t (let ((value (funcall thunk)))
               (%primitive 'cas-symbol-value name (%unbound-marker) value)))))
  name)

(defun %global-macro (name)
  (values (%property name 'macro)))

(defun %global-compiler-macro (name)
  (values (%property (%name-symbol name)
                     (%name-indicator name 'compiler-macro-expander
                                      'setf-compiler-macro-expander))))

(defun %global-symbol-macro (name)
  (%property name 'symbol-macro))

(defun %global-special-p (name)
  (values (%property name 'proclaimed-special)))

(defun %global-global-p (name)
  (%primitive 'symbol-global-p name))

(defun %global-constant (name)
  (cond ((or (keywordp name) (eq name t) (eq name nil)) (values name t))
        ((%property name 'constant) (values (%object-ref name ':symbol ':value) t))
        (t (values nil nil))))

(defun %special-operator-lambda-list (symbol)
  "Return the nonempty lambda list describing the syntax of the standard
special operator SYMBOL, or NIL for any other symbol."
  (case symbol
    ((block) '(name &rest forms))
    ((catch) '(tag &body body))
    ((eval-when) '(situations &rest forms))
    ((flet labels macrolet) '(definitions &body body))
    ((function) '(name))
    ((go) '(tag))
    ((if) '(test then &optional else))
    ((let let* symbol-macrolet) '(bindings &body body))
    ((load-time-value) '(form &optional read-only-p))
    ((locally) '(&body body))
    ((multiple-value-call) '(function-form &rest forms))
    ((multiple-value-prog1) '(first-form &rest forms))
    ((progn) '(&rest forms))
    ((progv) '(symbols values &body body))
    ((quote) '(object))
    ((return-from) '(name &optional result))
    ((setq) '(&rest variable-value-pairs))
    ((tagbody) '(&rest tags-and-forms))
    ((the) '(value-type form))
    ((throw) '(tag result))
    ((unwind-protect) '(protected-form &body cleanup-forms))))

(defun special-operator-p (symbol)
  "True if SYMBOL names a special operator: one of the standard's, or
NAMED-LAMBDA."
  (unless (symbolp symbol)
    (error 'type-error :datum symbol :expected-type 'symbol))
  (or (eq symbol 'named-lambda)
      (and (%special-operator-lambda-list symbol) t)))

(defun %name-symbol (name)
  "Return the symbol of the function name NAME, a symbol or (setf symbol), and
signal a TYPE-ERROR if NAME is neither."
  (cond ((symbolp name) name)
        ((and (consp name) (eq (car name) 'setf) (consp (cdr name))
              (symbolp (car (cdr name))) (null (cdr (cdr name))))
         (car (cdr name)))
        (t (error 'type-error :datum name
                              :expected-type '(or symbol (cons (eql setf) (cons symbol null)))))))

(defun %name-indicator (name indicator setf-indicator)
  "Return INDICATOR if NAME is a symbol, else SETF-INDICATOR."
  (cond ((symbolp name) indicator)
        (t setf-indicator)))

(defun %global-inline (name)
  (values (%property (%name-symbol name) (%name-indicator name 'inline-status 'setf-inline))))

(defun %set-global-inline (name status)
  (%set-property (%name-symbol name) (%name-indicator name 'inline-status 'setf-inline) status)
  name)

(defun %global-inline-expansion (name)
  (values (%property (%name-symbol name)
                     (%name-indicator name 'inline-expansion 'setf-inline-expansion))))

(defvar *pending-documented-symbols* '()
  "Symbols given documentation or inline expansions during cold init before weak
hash tables exist.")

(defvar *documented-symbol-recorder* nil
  "Hook installed by hash-tables.lisp to track symbols holding documentation or
inline expansions.")

(defun note-documented-symbol (symbol)
  "Record SYMBOL as holding documentation or inline-expansion properties."
  (let ((hook (and (boundp '*documented-symbol-recorder*) *documented-symbol-recorder*)))
    (cond (hook (funcall hook symbol))
          (t (setq *pending-documented-symbols*
                   (cons symbol (and (boundp '*pending-documented-symbols*)
                                     *pending-documented-symbols*)))))))

(defun %set-inline-expansion (name expression)
  (let ((symbol (%name-symbol name)))
    (%set-property symbol (%name-indicator name 'inline-expansion 'setf-inline-expansion) expression)
    (when expression
      (note-documented-symbol symbol)))
  name)

(defun %global-ftype (name)
  (values (%property (%name-symbol name) (%name-indicator name 'ftype 'setf-ftype))))

(defun %set-global-ftype (name type)
  (%set-property (%name-symbol name) (%name-indicator name 'ftype 'setf-ftype) type)
  name)

(defvar *pending-definition-sources* '()
  "Definition source updates collected during cold init before weak hash tables exist.")

(defvar *definition-source-recorder* nil
  "Hook installed by hash-tables.lisp to store source records in weak tables.")

(defvar *pending-source-file-handles* '()
  "Source-file handles created during cold init before weak hash tables exist.")

(defvar *source-file-interner* nil
  "Hook installed by hash-tables.lisp to intern mutable source-file handles.")

(defun %source-file (file)
  file)

(defun %pending-handle (file)
  (let ((tail (and (boundp '*pending-source-file-handles*) *pending-source-file-handles*)))
    (loop
      (cond ((null tail) (return nil))
            ((eq (car (car tail)) file) (return (car tail)))
            (t (setq tail (cdr tail)))))))

(defun %intern-source-file (file)
  "Return a mutable (file) handle for FILE (a string or cold-section offset),
cleared when :SOURCE-LOCATIONS is stripped, or NIL when FILE is NIL."
  (cond ((null file) nil)
        ((or (not (boundp '*definition-sources-enabled*)) *definition-sources-enabled*)
         (let ((hook (and (boundp '*source-file-interner*) *source-file-interner*)))
           (cond (hook (funcall hook file))
                 (t (or (%pending-handle file)
                        (let ((handle (cons file nil)))
                          (setq *pending-source-file-handles*
                                (cons handle (and (boundp '*pending-source-file-handles*)
                                                  *pending-source-file-handles*)))
                          handle))))))
        (t (cons nil nil))))

(defun unwrap-source-file (file)
  "Unwrap a source-file handle cell to its string or cold-string offset, or NIL."
  (cond ((consp file) (car file))
        (t file)))

(defun %set-definition-source (name kind file position)
  "Record FILE and POSITION as the source location of NAME as KIND, or clear
it if FILE is NIL. Return NAME."
  (%check-symbol name)
  (when (or (not (boundp '*definition-sources-enabled*)) *definition-sources-enabled*)
    (let ((file (unwrap-source-file file))
          (hook (and (boundp '*definition-source-recorder*) *definition-source-recorder*)))
      (cond (hook (funcall hook ':symbol name kind file position))
            (t (setq *pending-definition-sources*
                     (cons (list ':symbol name kind file position)
                           (and (boundp '*pending-definition-sources*)
                                *pending-definition-sources*)))))))
  name)

(defun %set-object-source (object file position &optional unknown-if-nil)
  "Record FILE and POSITION as the source location of OBJECT, or clear it if
FILE is NIL (recording :UNKNOWN when UNKNOWN-IF-NIL is true so lookup does not
fall back to a shared helper template). Return OBJECT."
  (when (or (not (boundp '*definition-sources-enabled*)) *definition-sources-enabled*)
    (let* ((file (unwrap-source-file file))
           (hook (and (boundp '*definition-source-recorder*) *definition-source-recorder*))
           (value (cond (file (cons file position))
                        (unknown-if-nil ':unknown)
                        (t nil))))
      (cond (hook (funcall hook ':object object nil value nil))
            (t (setq *pending-definition-sources*
                     (cons (list ':object object nil value nil)
                           (and (boundp '*pending-definition-sources*)
                                *pending-definition-sources*)))))))
  object)

(defun remove-compile-time-properties (symbol)
  "Remove from SYMBOL the definitions that only the compiler uses: macros,
compiler macros, symbol macro expansions, inlining, function types, and
open-coded structure functions. Stripping calls it when it removes the
compiler. Special proclamations and the presence of symbol macros are kept so
runtime checks still detect conflicts with DEFGLOBAL and package locks."
  (dolist (indicator '(macro compiler-macro-expander setf-compiler-macro-expander
                       inline-status setf-inline
                       inline-expansion setf-inline-expansion ftype setf-ftype
                       miser-internal/kernel/defstruct:structure-function))
    (remprop symbol indicator))
  (let ((description (%property symbol 'miser-internal/kernel/defstruct::structure-description)))
    (when (and description (not (getf description ':type)) (getf description ':predicate))
      (%set-property symbol 'miser-internal/kernel/defstruct::structure-description
                     (list ':include (getf description ':include)
                           ':slots (getf description ':slots)
                           ':constructor (getf description ':constructor)))))
  (when (nth-value 1 (%property symbol 'symbol-macro))
    (%set-property symbol 'symbol-macro t))
  symbol)

(defvar *policy* '()
  "The proclaimed optimize qualities, as (quality . value) entries. COMPILE-FILE
and LOAD bind it, so that the optimize proclamations of a file end with the
file.")

(defun %global-policy ()
  *policy*)

(defun %set-global-policy (policy)
  (setq *policy* policy))

(defun %extend-policy (policy)
  "Return POLICY followed by the enclosing optimize qualities."
  (unless (list-length policy)
    (error "A compilation policy must not be circular."))
  (let ((type '(cons (member compilation-speed debug safety space speed) (integer 0 3))))
    (dolist (entry policy)
      (unless (typep entry type)
        (error 'type-error :datum entry :expected-type type))))
  (append policy *policy*))

(defmacro with-compilation-policy ((policy) &body forms)
  "Evaluate FORMS with the optimize qualities in POLICY in effect for
compilation, and return their values. POLICY evaluates to an alist of
(quality . value) pairs, with values from 0 to 3. The first entry for a
quality wins. Unspecified qualities keep their enclosing values. Even with
NIL as the policy, optimize proclamations in FORMS end on exit."
  `(let ((*policy* (%extend-policy ,policy)))
     ,@forms))

(defun %quality (entry)
  "Return the optimize ENTRY, a quality or (quality value), as (quality . value)."
  (cond ((consp entry) (cons (car entry) (car (cdr entry))))
        (t (cons entry 3))))

(defun proclaim (specification)
  "Proclaim SPECIFICATION, a declaration specifier. Special, inline, notinline,
and optimize proclamations have effects. An ftype proclamation declares
that its functions exist and supplies their signatures to the compiler.
An optimize proclamation made during COMPILE-FILE or LOAD lasts
until the end of the file. Signal an error if SPECIFICATION is not a proper
list with at least one element."
  (let ((tail specification))
    (loop
      (cond ((consp tail) (setq tail (cdr tail)))
            ((or tail (atom specification))
             (error "~S is not a declaration specifier." specification))
            (t (return)))))
  (case (car specification)
    ((special)
     (dolist (name (cdr specification))
       (%proclaim-special name)))
    ((inline notinline)
     (dolist (name (cdr specification))
       (%set-global-inline name (car specification))))
    ((ftype)
     (dolist (name (cdr (cdr specification)))
       (%set-global-ftype name (car (cdr specification)))))
    ((optimize)
     (dolist (entry (cdr specification))
       (let ((quality (%quality entry)))
         (%set-global-policy (cons quality (remove (car quality) (%global-policy) :key 'car))))))
    (otherwise nil))
  nil)

;;;; Constants

;;; The cross-compiler defines these constants (src/bootstrap/miser-xc.lisp),
;;; and compiles each reference to one as its value.

(defconstant lambda-list-keywords lambda-list-keywords
  "The lambda list keywords.")

(defconstant call-arguments-limit call-arguments-limit
  "The exclusive upper bound on the number of arguments to a function.")

(defconstant lambda-parameters-limit lambda-parameters-limit
  "The exclusive upper bound on the number of parameters of a lambda list.")

(defconstant multiple-values-limit multiple-values-limit
  "The exclusive upper bound on the number of values.")

(defconstant most-positive-fixnum most-positive-fixnum
  "The largest fixnum.")

(defconstant most-negative-fixnum most-negative-fixnum
  "The smallest fixnum.")

(defconstant array-dimension-limit array-dimension-limit
  "The exclusive upper bound on each dimension of an array.")

(defconstant array-total-size-limit array-total-size-limit
  "The exclusive upper bound on the number of elements of an array.")

(defconstant array-rank-limit array-rank-limit
  "The exclusive upper bound on the rank of an array.")

(defconstant boole-clr boole-clr "The BOOLE operation whose result is 0.")
(defconstant boole-set boole-set "The BOOLE operation whose result is -1.")
(defconstant boole-1 boole-1 "The BOOLE operation whose result is its first integer.")
(defconstant boole-2 boole-2 "The BOOLE operation whose result is its second integer.")
(defconstant boole-c1 boole-c1 "The BOOLE operation whose result is the complement of its first integer.")
(defconstant boole-c2 boole-c2 "The BOOLE operation whose result is the complement of its second integer.")
(defconstant boole-and boole-and "The BOOLE operation LOGAND.")
(defconstant boole-ior boole-ior "The BOOLE operation LOGIOR.")
(defconstant boole-xor boole-xor "The BOOLE operation LOGXOR.")
(defconstant boole-eqv boole-eqv "The BOOLE operation LOGEQV.")
(defconstant boole-nand boole-nand "The BOOLE operation LOGNAND.")
(defconstant boole-nor boole-nor "The BOOLE operation LOGNOR.")
(defconstant boole-andc1 boole-andc1 "The BOOLE operation LOGANDC1.")
(defconstant boole-andc2 boole-andc2 "The BOOLE operation LOGANDC2.")
(defconstant boole-orc1 boole-orc1 "The BOOLE operation LOGORC1.")
(defconstant boole-orc2 boole-orc2 "The BOOLE operation LOGORC2.")

;;;; The variables of the reader, the compiler, and LOAD

(defvar *features* '#.(miser-internal/build-order:target-features)
  "The features of this Lisp, which #+ and #- test. The operating system and
architecture are added at startup.")

(defvar *modules* '()
  "The names of the modules that PROVIDE has recorded.")

(defvar *read-base* 10
  "The radix in which the reader reads rationals.")

(defvar *read-default-float-format* 'single-float
  "The format of floats that the reader reads without an exponent marker.")

(defvar *read-eval* t
  "True if the reader evaluates #. forms.")

(defvar *read-suppress* nil
  "True to make the reader read forms without making objects of them.")

(defvar *compile-file-pathname* nil
  "The pathname that COMPILE-FILE is compiling, or NIL.")

(defvar *compile-file-truename* nil
  "The truename of the file that COMPILE-FILE is compiling, or NIL.")

(defvar *compile-print* nil
  "The default of the :PRINT argument of COMPILE-FILE.")

(defvar *compile-verbose* nil
  "The default of the :VERBOSE argument of COMPILE-FILE.")

(defvar *load-pathname* nil
  "The pathname that LOAD is loading, or NIL.")

(defvar *load-truename* nil
  "The truename of the file that LOAD is loading, or NIL.")

(defvar *load-print* nil
  "The default of the :PRINT argument of LOAD.")

(defvar *load-verbose* nil
  "The default of the :VERBOSE argument of LOAD.")
