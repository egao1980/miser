(defpackage #:miser-internal/bootstrap/xc-environment
  (:use #:cl)
  (:local-nicknames (#:prim #:miser-internal/kernel/primitives)
                    (#:host #:miser-internal/bootstrap/host))
  (:export #:target-cl-symbol-p)
  (:documentation
   "The cross-compiler's global environment.

The cross-compiler never consults the host's definitions for target code.
This file keeps target macros, compiler macros, symbol macros, special
proclamations, and constants in tables of its own, and implements the
definition and query functions of MISER-INTERNAL/KERNEL/PRIMITIVES over them. It
also defines MISER-XC's shadowed definers as host macros, so that files
loaded into the host record their definitions here too.

A definition of a symbol that is not one of Miser's COMMON-LISP symbols is
also made in the host, so that the host can evaluate target code that uses
it at compile time."))

(in-package #:miser-internal/bootstrap/xc-environment)

(defvar *macros* (make-hash-table :test 'eq)
  "Global macro expanders, by name.")

(defvar *compiler-macros* (make-hash-table :test 'equal)
  "Global compiler macro expanders, by function name: a symbol or (setf symbol).")

(defvar *symbol-macros* (make-hash-table :test 'eq)
  "Global symbol macro expansions, by name.")

(defvar *specials* (make-hash-table :test 'eq)
  "Symbols proclaimed special.")

(defvar *globals* (make-hash-table :test 'eq)
  "Symbols proclaimed global by MISER-EXT:DEFGLOBAL.")

(defvar *constants* (make-hash-table :test 'eq)
  "Values of constants, by name.")

(defvar *inline* (make-hash-table :test 'equal)
  "INLINE or NOTINLINE, by function name, for functions proclaimed so.")

(defvar *inline-expansions* (make-hash-table :test 'equal)
  "Lambda expressions that inline functions, by function name.")

(defvar *ftypes* (make-hash-table :test 'equal)
  "The types that FTYPE proclamations give functions, by function name.")

(defvar prim:*policy* '()
  "The proclaimed optimize qualities, as (quality . value) entries. COMPILE-FILE
binds it, so that the optimize proclamations of a file end with the file.")

(defun target-cl-symbol-p (symbol)
  "True if SYMBOL is one of Miser's COMMON-LISP symbols in the host: a symbol of
the host's COMMON-LISP or of MISER-XC."
  (let ((package (symbol-package symbol)))
    (and package
         (or (eq package (find-package '#:common-lisp))
             (eq package (find-package '#:miser-xc))))))

(defun %host-symbol-p (name)
  "True if NAME is a symbol that the host may also define."
  (and (symbolp name) (not (target-cl-symbol-p name)) (not (keywordp name))))

;;;; Queries

(defun prim:%global-macro (name)
  (values (gethash name *macros*)))

(defun prim:%global-compiler-macro (name)
  (values (gethash name *compiler-macros*)))

(defun prim:%global-symbol-macro (name)
  (gethash name *symbol-macros*))

(defun %earmuffed-p (symbol)
  (let ((name (symbol-name symbol)))
    (and (> (length name) 2)
         (char= (char name 0) #\*)
         (char= (char name (1- (length name))) #\*))))

(defun prim:%global-special-p (name)
  (or (gethash name *specials*)
      (and (target-cl-symbol-p name) (%earmuffed-p name))))

(defun prim:%global-global-p (name)
  (values (gethash name *globals*)))

(defun prim:%global-constant (name)
  (multiple-value-bind (value foundp) (gethash name *constants*)
    (cond (foundp (values value t))
          ((or (keywordp name) (eq name t) (eq name nil)) (values name t))
          ((and (target-cl-symbol-p name) (constantp name) (boundp name))
           (values (symbol-value name) t))
          (t (values nil nil)))))

(defun prim:%global-inline (name)
  (values (gethash name *inline*)))

(defun prim:%set-global-inline (name status)
  (setf (gethash name *inline*) status)
  name)

(defun prim:%global-inline-expansion (name)
  (values (gethash name *inline-expansions*)))

(defun prim:%set-inline-expansion (name expression)
  (setf (gethash name *inline-expansions*) expression)
  name)

(defun prim:%global-ftype (name)
  (values (gethash name *ftypes*)))

(defun prim:%set-global-ftype (name type)
  (setf (gethash name *ftypes*) type)
  name)

(defun prim:%global-policy ()
  prim:*policy*)

(defun prim:%set-global-policy (policy)
  (setf prim:*policy* policy))

;;;; Definitions

(defun %host-macro (expander)
  "Return a host macro function that expands with EXPANDER in a null environment."
  (lambda (form environment)
    (declare (ignore environment))
    (funcall expander form nil)))

(defun %forget-structure-function (name)
  (let ((package (find-package '#:miser-internal/kernel/defstruct)))
    (when package
      (remprop (cond ((symbolp name) name) (t (second name)))
               (find-symbol "STRUCTURE-FUNCTION" package)))))

(defun prim:%defmacro (name expander)
  (setf (gethash name *macros*) expander)
  (%forget-structure-function name)
  (when (%host-symbol-p name)
    (setf (macro-function name) (%host-macro expander)))
  name)

(defun prim:%define-compiler-macro (name expander)
  (setf (gethash name *compiler-macros*) expander)
  name)

(defun prim:%define-symbol-macro (name expansion &optional source-file source-position)
  (declare (ignore source-file source-position))
  (unless (symbolp name)
    (error 'type-error :datum name :expected-type 'symbol))
  (when (prim:%global-global-p name)
    (error "~S names a global variable, which cannot be defined as a symbol macro." name))
  (setf (gethash name *symbol-macros*) expansion)
  (when (%host-symbol-p name)
    (eval `(define-symbol-macro ,name ,expansion)))
  name)

(defun prim:%defconstant (name value &optional source-file source-position)
  (declare (ignore source-file source-position))
  (unless (symbolp name)
    (error 'type-error :datum name :expected-type 'symbol))
  (when (prim:%global-global-p name)
    (error "~S names a global variable, which cannot be defined as a constant." name))
  (setf (gethash name *constants*) value)
  ;; Read-time evaluation needs the shadowed MISER-XC constants as well.
  (when (and (not (boundp name)) (not (eq (symbol-package name) (find-package '#:common-lisp))))
    (eval `(defconstant ,name ',value)))
  name)

(defun prim:%proclaim-special (name)
  (unless (symbolp name)
    (error 'type-error :datum name :expected-type 'symbol))
  (when (prim:%global-global-p name)
    (error "~S names a global variable, which cannot be proclaimed special." name))
  (setf (gethash name *specials*) t)
  (when (%host-symbol-p name)
    (proclaim `(special ,name)))
  name)

(defun prim:%proclaim-global (name)
  (unless (symbolp name)
    (error 'type-error :datum name :expected-type 'symbol))
  (when (or (null name) (eq name t) (keywordp name) (nth-value 1 (prim:%global-constant name)))
    (error "~S names a constant, which cannot be proclaimed global." name))
  (when (prim:%global-special-p name)
    (error "~S is already proclaimed special, and cannot be proclaimed global." name))
  (when (nth-value 1 (prim:%global-symbol-macro name))
    (error "~S names a symbol macro, which cannot be proclaimed global." name))
  (setf (gethash name *globals*) t)
  (when (%host-symbol-p name)
    (proclaim `(special ,name)))
  name)

(defun prim:%init-global (name thunk)
  (unless (symbolp name)
    (error 'type-error :datum name :expected-type 'symbol))
  (unless (boundp name)
    (set name (funcall thunk)))
  name)

(defun prim:%set-documentation (name doc-type documentation)
  (declare (ignore name doc-type))
  documentation)

(defun prim:%set-definition-source (name kind file position)
  (declare (ignore kind file position))
  name)

(defun prim:%set-object-source (object file position &optional unknown-if-nil)
  (declare (ignore file position unknown-if-nil))
  object)

(defun prim:%source-file (file)
  file)

(defun prim:%intern-source-file (file)
  file)

(defun prim:%cold-string (string)
  string)

(defun prim:%defun (name function)
  (remhash name *macros*)
  (%forget-structure-function name)
  (when (%host-symbol-p name)
    (setf (fdefinition name) function))
  name)

(defun %quality (entry)
  "Return the optimize ENTRY, a quality or (quality value), as (quality . value)."
  (cond ((consp entry) (cons (first entry) (second entry)))
        (t (cons entry 3))))

(defun miser-xc:proclaim (specification)
  "Proclaim SPECIFICATION in the cross-compiler's environment."
  (case (first specification)
    ((special)
     (dolist (name (rest specification))
       (prim:%proclaim-special name)))
    ((inline notinline)
     (dolist (name (rest specification))
       (prim:%set-global-inline name (first specification))))
    ((ftype)
     (dolist (name (cddr specification))
       (prim:%set-global-ftype name (second specification))))
    ((optimize)
     (let ((policy (prim:%global-policy)))
       (dolist (entry (rest specification))
         (let ((quality (%quality entry)))
           (setf policy (cons quality (remove (car quality) policy :key 'car)))))
       (prim:%set-global-policy policy)))
    (otherwise nil))
  nil)

(defun miser-xc:find-package (designator)
  "Return the host package that the target package DESIGNATOR stands for."
  (cond ((packagep designator) designator)
        (t (find-package (host:host-package-name designator)))))

(defun miser-xc:package-name (package)
  "Return the name of the target package that the host PACKAGE stands for."
  (let ((name (package-name (cond ((packagep package) package)
                                   (t (miser-xc:find-package package))))))
    (cond ((string= name "MISER-XC") "COMMON-LISP")
          ((string= name "MISER-XC-USER") "COMMON-LISP-USER")
          (t name))))

(defun prim:%defpackage (name options &optional source-file source-position)
  "Define the host package that stands for the package NAME, unless it exists:
the host has then loaded the same definition, or for a file that the host
loads before MISER-XC exists, such as src/layout.lisp, its own version.
OPTIONS is the plist of normalized options that Miser's DEFPACKAGE makes."
  (declare (ignore source-file source-position))
  (let ((host-name (host:host-package-name name)))
    (unless (find-package host-name)
      (eval (host:rewrite-defpackage
             (list* 'defpackage host-name
                    (loop :for (key value) :on options :by #'cddr
                          :collect (case key
                                     ((:documentation :size) (list key value))
                                     (otherwise (cons key value)))))))))
  name)

(defun prim:%in-package (name)
  (setf *package* (or (miser-xc:find-package name)
                      (error "There is no package named ~S." name)))
  name)

;;;; Host macros for MISER-XC's definers

(defun %expander (name lambda-list body &optional compiler-macro-p)
  "Return the form of the expander of a macro, or of a compiler macro if
COMPILER-MACRO-P, with NAME, LAMBDA-LIST, and BODY, as Miser's own DEFMACRO
makes it. MISER-INTERNAL/KERNEL/EARLY-MACROS, which defines that, is loaded after this
file and before the first definition."
  (funcall (find-symbol "MACRO-EXPANDER" '#:miser-internal/kernel/early-macros)
           name lambda-list body compiler-macro-p))

(defmacro miser-xc:defmacro (name lambda-list &body body)
  "Define NAME as a macro in the cross-compiler's environment, and in the host
if NAME is not a COMMON-LISP symbol."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (prim:%defmacro ',name ,(%expander name lambda-list body))))

(defmacro miser-xc:define-compiler-macro (name lambda-list &body body)
  "Define NAME's compiler macro in the cross-compiler's environment."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (prim:%define-compiler-macro ',name ,(%expander name lambda-list body t))))

(defmacro miser-xc:define-symbol-macro (name expansion)
  "Define NAME as a symbol macro in the cross-compiler's environment, and in the
host if NAME is not a COMMON-LISP symbol."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (prim:%define-symbol-macro ',name ',expansion)))

(defmacro miser-xc:defconstant (name value &optional documentation)
  "Define NAME as a constant in the cross-compiler's environment, and in the
host if NAME is not a COMMON-LISP symbol."
  (declare (ignore documentation))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (prim:%defconstant ',name ,value)))

(defmacro miser-xc:deftype (name lambda-list &body body)
  "Define NAME as a type in the host, if it is not a COMMON-LISP symbol."
  (when (%host-symbol-p name)
    `(deftype ,name ,lambda-list ,@body)))

(defmacro miser-xc:declaim (&rest specifications)
  "Proclaim SPECIFICATIONS in the cross-compiler's environment, forwarding
DECLARATION specifiers to the host."
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       ,@(mapcar (lambda (specification) `(miser-xc:proclaim ',specification))
                 specifications))
     ,@(mapcan (lambda (specification)
                 (when (eq (first specification) 'declaration)
                   `((cl:declaim ,specification))))
               specifications)))

(defmacro miser-xc:defvar (name &optional (value nil value-p) documentation)
  "Proclaim NAME special in the cross-compiler's environment and define it in
the host when it is not a host COMMON-LISP symbol."
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (prim:%proclaim-special ',name))
     ,@(when (or (%host-symbol-p name)
                 (eq (symbol-package name) (find-package '#:miser-xc)))
         `((cl:defvar ,name ,@(when value-p (list value))
             ,@(when documentation (list documentation)))))
     ',name))

(defmacro miser-xc:defparameter (name value &optional documentation)
  "Proclaim NAME special in the cross-compiler's environment and set it in the
host when it is not a host COMMON-LISP symbol."
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (prim:%proclaim-special ',name))
     ,@(when (or (%host-symbol-p name)
                 (eq (symbol-package name) (find-package '#:miser-xc)))
         `((cl:defparameter ,name ,value
             ,@(when documentation (list documentation)))))
     ',name))

(defun %check-progv-globals (symbols)
  (dolist (symbol symbols)
    (when (prim:%global-global-p symbol)
      (error "~S names a global variable, which cannot be bound." symbol))))

(defmacro miser-xc:progv (symbols values &body body)
  "Like CL:PROGV, rejecting Miser global variables."
  (let ((syms (gensym "SYMBOLS"))
        (vals (gensym "VALUES")))
    `(let ((,syms ,symbols)
           (,vals ,values))
       (%check-progv-globals ,syms)
       (cl:progv ,syms ,vals ,@body))))

(defun miser-xc:makunbound (symbol)
  "Like CL:MAKUNBOUND, rejecting Miser global variables."
  (when (prim:%global-global-p symbol)
    (error "~S names a global variable, which cannot be made unbound." symbol))
  (cl:makunbound symbol))

;;;; Host evaluation with global-variable checks

(defun %global-program-error (control &rest arguments)
  (let* ((ext (find-package '#:miser-ext))
         (type (and ext (find-symbol "SIMPLE-PROGRAM-ERROR" ext))))
    (cond ((and type (find-class type nil))
           (error type :format-control control :format-arguments arguments))
          (t (apply #'error control arguments)))))

(defun %check-not-global (name what)
  (when (and (symbolp name) (prim:%global-global-p name))
    (%global-program-error "The global variable ~S cannot be ~A." name what)))

(defun %check-body-globals (body shadowed &optional docstring-allowed)
  "Check declarations and forms of BODY for forbidden bindings or special
declarations of global variables."
  (let ((tail body)
        (seen-doc nil))
    (loop
      (let ((item (first tail)))
        (cond ((and (consp item) (eq (first item) 'declare))
               (dolist (spec (rest item))
                 (when (and (consp spec) (eq (first spec) 'special))
                   (dolist (name (rest spec))
                     (%check-not-global name "declared special")))))
              ((and docstring-allowed (stringp item) (rest tail) (not seen-doc))
               (setq seen-doc t))
              (t (return))))
      (pop tail))
    (dolist (form tail)
      (%check-host-globals form shadowed))))

(defun %check-lambda-list-globals (lambda-list shadowed)
  "Check parameter names and default forms of LAMBDA-LIST for global variables."
  (let ((state ':required))
    (dolist (item lambda-list)
      (cond ((member item '(&optional &rest &body &key &allow-other-keys &aux))
             (setq state item))
            (t (case state
                 ((:required &rest &body)
                  (%check-not-global item "bound"))
                 ((&optional &aux)
                  (cond ((consp item)
                         (%check-not-global (first item) "bound")
                         (when (rest item)
                           (%check-host-globals (second item) shadowed))
                         (when (cddr item)
                           (%check-not-global (third item) "bound")))
                        (t (%check-not-global item "bound"))))
                 ((&key)
                  (cond ((consp item)
                         (let ((var (cond ((consp (first item)) (second (first item)))
                                          (t (first item)))))
                           (%check-not-global var "bound"))
                         (when (rest item)
                           (%check-host-globals (second item) shadowed))
                         (when (cddr item)
                           (%check-not-global (third item) "bound")))
                        (t (%check-not-global item "bound"))))))))))

(defun %check-host-globals (form shadowed)
  "Walk FORM, which the host is about to EVAL, rejecting bindings and special
declarations of Miser global variables."
  (when (consp form)
    (let ((op (first form)))
      (cond ((and (consp op) (eq (first op) 'lambda))
             (%check-lambda-list-globals (second op) shadowed)
             (%check-body-globals (cddr op) shadowed t)
             (dolist (arg (rest form))
               (%check-host-globals arg shadowed)))
            ((not (symbolp op)) nil)
            (t (case op
                 ((quote go declare) nil)
                 ((function)
                  (let ((target (second form)))
                    (when (consp target)
                      (cond ((eq (first target) 'lambda)
                             (%check-lambda-list-globals (second target) shadowed)
                             (%check-body-globals (cddr target) shadowed t))
                            ((or (eq (first target) 'prim:named-lambda)
                                 (and (symbolp (first target))
                                      (string= (symbol-name (first target)) "NAMED-LAMBDA")))
                             (%check-lambda-list-globals (third target) shadowed)
                             (%check-body-globals (cdddr target) shadowed t))))))
                 ((lambda)
                  (%check-lambda-list-globals (second form) shadowed)
                  (%check-body-globals (cddr form) shadowed t))
                 ((prim:named-lambda defun)
                  (%check-lambda-list-globals (third form) shadowed)
                  (%check-body-globals (cdddr form) shadowed t))
                 ((let let*)
                  (dolist (binding (second form))
                    (cond ((consp binding)
                           (%check-not-global (first binding) "bound")
                           (when (rest binding)
                             (%check-host-globals (second binding) shadowed)))
                          (t (%check-not-global binding "bound"))))
                  (%check-body-globals (cddr form) shadowed))
                 ((symbol-macrolet)
                  (dolist (binding (second form))
                    (%check-not-global (first binding) "bound"))
                  (%check-body-globals (cddr form) shadowed))
                 ((locally)
                  (%check-body-globals (rest form) shadowed))
                 ((flet labels)
                  (let ((inner (append (mapcar #'first (second form)) shadowed)))
                    (dolist (def (second form))
                      (%check-lambda-list-globals (second def) (cond ((eq op 'labels) inner)
                                                                     (t shadowed)))
                      (%check-body-globals (cddr def) (cond ((eq op 'labels) inner)
                                                            (t shadowed))
                                           t))
                    (%check-body-globals (cddr form) inner)))
                 ((macrolet)
                  (let ((inner (append (mapcar #'first (second form)) shadowed)))
                    (%check-body-globals (cddr form) inner)))
                 ((block return-from)
                  (dolist (subform (cddr form))
                    (%check-host-globals subform shadowed)))
                 ((the)
                  (%check-host-globals (third form) shadowed))
                 ((eval-when)
                  (dolist (subform (cddr form))
                    (%check-host-globals subform shadowed)))
                 ((tagbody)
                  (dolist (item (rest form))
                    (when (consp item)
                      (%check-host-globals item shadowed))))
                 ((setq)
                  (do ((tail (rest form) (cddr tail)))
                      ((null tail))
                    (when (rest tail)
                      (%check-host-globals (second tail) shadowed))))
                 ((miser-xc:defmacro miser-xc:define-compiler-macro miser-xc:define-symbol-macro
                   miser-xc:deftype miser-xc:declaim)
                  nil)
                 ((miser-xc:defvar miser-xc:defparameter miser-xc:defconstant)
                  (when (cddr form)
                    (%check-host-globals (third form) shadowed)))
                 ((miser-xc:progv cl:progv)
                  (%check-host-globals (second form) shadowed)
                  (%check-host-globals (third form) shadowed)
                  (dolist (subform (cdddr form))
                    (%check-host-globals subform shadowed)))
                 (otherwise
                  (cond ((or (member op shadowed :test #'equal)
                             (cl:special-operator-p op)
                             (not (cl:macro-function op)))
                         (dolist (arg (rest form))
                           (%check-host-globals arg shadowed)))
                        (t (%check-host-globals (cl:macroexpand-1 form) shadowed))))))))))

(defun miser-xc:eval (form)
  "Evaluate FORM on the host while enforcing Miser's global-variable rules."
  (cond ((and (consp form) (eq (first form) 'progn))
         (do ((tail (rest form) (rest tail)))
             ((null tail) nil)
           (when (null (rest tail))
             (return (miser-xc:eval (first tail))))
           (miser-xc:eval (first tail))))
        ((and (consp form) (eq (first form) 'eval-when))
         (cond ((intersection (second form) '(:execute eval))
                (miser-xc:eval (cons 'progn (cddr form))))
               (t nil)))
        (t (when (plusp (hash-table-count *globals*))
             (%check-host-globals form '()))
           (cl:eval form))))

(defmacro prim:named-lambda (name lambda-list &body body)
  "In the host, a lambda expression; NAME names the function in Miser only."
  (declare (ignore name))
  `(lambda ,lambda-list ,@body))
