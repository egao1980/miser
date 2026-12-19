(defpackage #:miser-internal/types/classes
  (:use #:cl)
  (:local-nicknames (#:defstruct #:miser-internal/kernel/defstruct)
                    (#:conditions #:miser-internal/conditions/types))
  (:import-from #:miser-internal/kernel/primitives
                #:%typep
                #:%type-code
                #:%object-ref)
  (:import-from #:miser-internal/kernel/widetags
                #:+widetag-standard-instance+
                #:+widetag-funcallable-instance+)
  (:import-from #:miser-internal/conditions/types
                #:conditionp
                #:condition-class-of
                #:condition-class-name
                #:condition-class-precedence)
  (:import-from #:miser-internal/types/deftype
                #:%symbol-get)
  (:export
   #:*find-class-hook*
   #:*classp-hook*
   #:*class-name-hook*
   #:*subclassp-hook*
   #:*class-typep-hook*
   #:*class-of-name-hook*
   #:register-class-hooks
   #:class-type-name-p
   #:symbol-class-typep
   #:class-specifier-p
   #:normalize-class-specifier
   #:pure-struct-layout
   #:non-structure-layout-p
   #:structure-type-p
   #:class-subtype-p
   #:classes-disjoint-p
   #:class-instance-typep
   #:instance-type-of)
  (:documentation
   "Class and structure-layout protocol for TYPEP, SUBTYPEP, and TYPE-OF.

Structure types participate via MISER-INTERNAL/KERNEL/DEFSTRUCT (LAYOUT-OF, FIND-LAYOUT,
LAYOUT-NAME, LAYOUT-PARENT, LAYOUT-INHERITS, LAYOUT-INCLUDES-P, LAYOUT-CLASS).

CLOS classes participate without coupling the type system to CLOS internals via
six hook variables (or REGISTER-CLASS-HOOKS):
  *FIND-CLASS-HOOK*     (symbol &optional environment) -> class or NIL
  *CLASSP-HOOK*         (object) -> generalized boolean (is OBJECT a class?)
  *CLASS-NAME-HOOK*     (class) -> symbol naming CLASS
  *SUBCLASSP-HOOK*      (sub super) -> generalized boolean
  *CLASS-TYPEP-HOOK*    (object class-or-name) -> generalized boolean
  *CLASS-OF-NAME-HOOK*  (object) -> symbol naming OBJECT's class, or NIL"))

(in-package #:miser-internal/types/classes)

;;;; CLOS Class Protocol Hooks

(defvar *find-class-hook* nil
  "Hook (function (symbol &optional environment) class-or-nil) for CLOS classes.")

(defvar *classp-hook* nil
  "Hook (function (object) boolean) returning true for CLOS class metaobjects.")

(defvar *class-name-hook* nil
  "Hook (function (class) symbol) returning the name of a CLOS class metaobject.")

(defvar *subclassp-hook* nil
  "Hook (function (sub super) boolean) testing CLOS subclass relationships.")

(defvar *class-typep-hook* nil
  "Hook (function (object class-or-name) boolean) testing CLOS instance membership.")

(defvar *class-of-name-hook* nil
  "Hook (function (object) symbol-or-nil) returning the class name of an instance.")

(defun register-class-hooks (&key find-class classp class-name subclassp class-typep class-of-name)
  "Register CLOS class hooks for the type system."
  (when find-class (setq *find-class-hook* find-class))
  (when classp (setq *classp-hook* classp))
  (when class-name (setq *class-name-hook* class-name))
  (when subclassp (setq *subclassp-hook* subclassp))
  (when class-typep (setq *class-typep-hook* class-typep))
  (when class-of-name (setq *class-of-name-hook* class-of-name))
  t)

;;;; Built-in System Class Hierarchy

(defparameter *builtin-class-parents*
  '((structure-object)
    (standard-object)
    (function)
    (package)
    (hash-table)
    (readtable)
    (random-state)
    (miser-ext:weak-pointer)
    (miser-ext:weak-vector)
    (restart)
    (pathname)
    (logical-pathname pathname)
    (stream)
    (broadcast-stream stream)
    (concatenated-stream stream)
    (echo-stream stream)
    (file-stream stream)
    (string-stream stream)
    (synonym-stream stream)
    (two-way-stream stream)
    (condition)
    (serious-condition condition)
    (error serious-condition)
    (warning condition)
    (style-warning warning)
    (storage-condition serious-condition)
    (simple-condition condition)
    (simple-error simple-condition error)
    (simple-warning simple-condition warning)
    (type-error error)
    (simple-type-error simple-condition type-error)
    (control-error error)
    (program-error error)
    (cell-error error)
    (unbound-variable cell-error)
    (undefined-function cell-error)
    (unbound-slot cell-error)
    (arithmetic-error error)
    (division-by-zero arithmetic-error)
    (floating-point-overflow arithmetic-error)
    (floating-point-underflow arithmetic-error)
    (floating-point-inexact arithmetic-error)
    (floating-point-invalid-operation arithmetic-error)
    (file-error error)
    (package-error error)
    (parse-error error)
    (print-not-readable error)
    (stream-error error)
    (reader-error parse-error stream-error)
    (end-of-file stream-error)
    (method standard-object)
    (standard-method method)
    (method-combination standard-object)
    (class standard-object)
    (standard-class class)
    (structure-class class)
    (built-in-class class)
    (generic-function function standard-object)
    (standard-generic-function generic-function))
  "Built-in system classes and their direct superclasses.")

(dolist (entry *builtin-class-parents*)
  (setf (get (car entry) '%builtin-class-parents) entry))

(defun %builtin-class-entry (name)
  (%symbol-get name '%builtin-class-parents))

(defun %memq (item list)
  (let ((cursor list))
    (loop
      (cond ((null cursor) (return nil))
            ((eq (car cursor) item) (return t))
            (t (setq cursor (cdr cursor)))))))

(defun %find-layout (name)
  (%symbol-get name 'defstruct::layout))

(defun %host-struct-desc (name)
  "Return the DEFSTRUCT structure description on NAME if it defines a structure class."
  (let ((desc (%symbol-get name 'defstruct::structure-description)))
    (and (consp desc)
         (null (getf desc ':type))
         desc)))

(defun %find-condition-class (name)
  "Return the description of the condition type NAME, a symbol, or NIL."
  (%symbol-get name 'conditions::condition-class))

(declaim (inline class-type-name-p))
(defun class-type-name-p (name)
  "True if NAME, a nonstandard type name, has no definition that takes
precedence over a class. Most class names have no properties at all."
  (do ((plist (%object-ref name ':symbol ':plist) (cddr plist)))
      ((null plist) t)
    (case (car plist)
      ((defstruct::layout conditions::condition-class miser-internal/types/deftype::%type-expander)
       (return nil)))))

(defun %condition-instance-class (object)
  "Return the description of the type of OBJECT if it is a condition, or NIL."
  (and (conditionp object) (condition-class-of object)))

(defun %layout-of (object)
  (and (%typep object ':structure)
       (%object-ref object ':structure-instance ':layout)))

(defun %layout-sublayout-p (sub-layout super-layout)
  "True if SUB-LAYOUT is EQ to SUPER-LAYOUT or includes SUPER-LAYOUT."
  (or (eq sub-layout super-layout)
      (defstruct:layout-includes-p sub-layout super-layout)))

(defun %structure-layout-typep (object layout)
  "True if OBJECT is a structure instance whose layout is or includes LAYOUT."
  (and (%typep object ':structure)
       (let ((actual (%object-ref object ':structure-instance ':layout)))
         (or (eq actual layout)
             (defstruct:layout-includes-p actual layout)))))

(defun %find-clos-class (name &optional environment)
  (let ((fn *find-class-hook*))
    (cond (fn (funcall fn name environment))
          (t nil))))

(defun %clos-class-p (object)
  (let ((fn *classp-hook*))
    (cond (fn (funcall fn object))
          (t nil))))

(defun %resolve-clos-class (spec &optional environment)
  "Resolve SPEC (a class metaobject or symbol) for *SUBCLASSP-HOOK* / *CLASS-TYPEP-HOOK*."
  (cond ((%clos-class-p spec) spec)
        ((and (symbolp spec) *find-class-hook*)
         (let ((found (funcall *find-class-hook* spec environment)))
           (cond ((and found (%clos-class-p found)) found)
                 (found spec)
                 (t nil))))
        (t nil)))

(defun normalize-class-specifier (spec &optional environment)
  "If SPEC is a class metaobject with a registered name, return its name; else SPEC."
  (let ((fn *class-name-hook*))
    (cond ((and (%clos-class-p spec) fn)
           (let ((name (funcall fn spec)))
             (cond ((and name (symbolp name)
                         (or (null *find-class-hook*)
                             (eq (funcall *find-class-hook* name environment) spec)))
                    name)
                   (t spec))))
          (t spec))))

(defun class-specifier-p (spec &optional environment)
  "Return true if SPEC is a known structure type, system class, or CLOS class."
  (cond ((%clos-class-p spec) t)
        ((not (symbolp spec)) nil)
        ((%builtin-class-entry spec) t)
        ((%find-layout spec) t)
        ((%host-struct-desc spec) t)
        ((%find-condition-class spec) t)
        ((%find-clos-class spec environment) t)
        (t nil)))

(defun %builtin-subclass-p (sub super)
  (cond ((eq sub super) t)
        (t
         (let ((entry (%builtin-class-entry sub)))
           (cond ((null entry) nil)
                 (t
                  (let ((parents (cdr entry)))
                    (loop
                      (cond ((null parents) (return nil))
                            ((%builtin-subclass-p (car parents) super) (return t))
                            (t (setq parents (cdr parents))))))))))))

(defun %non-structure-root-name-p (name)
  (case name
    ((package hash-table readtable random-state restart pathname stream
      miser-ext:weak-pointer miser-ext:weak-vector)
     t)
    (otherwise nil)))

(defun non-structure-layout-p (layout)
  "True if LAYOUT belongs to a non-STRUCTURE-OBJECT system class or condition."
  (loop
    (cond ((null layout) (return nil))
          ((let ((name (defstruct:layout-name layout)))
             (or (eq name 'conditions::%condition) (%non-structure-root-name-p name)))
           (return t))
          (t (setq layout (defstruct:layout-parent layout))))))

(defun pure-struct-layout (symbol)
  "Return SYMBOL's structure layout in a single plist pass if SYMBOL is a plain
DEFSTRUCT class name (not a DEFTYPE, condition, built-in class, or RESTART);
otherwise return NIL."
  (when (and (%typep symbol ':symbol) (not (eq symbol 'restart)))
    (let ((layout nil))
      (do ((plist (%object-ref symbol ':symbol ':plist) (cddr plist)))
          ((null plist) layout)
        (let ((key (car plist)))
          (cond ((eq key 'defstruct::layout) (setq layout (cadr plist)))
                ((or (eq key 'miser-internal/types/deftype::%type-expander)
                     (eq key 'conditions::condition-class)
                     (eq key '%builtin-class-parents))
                 (return nil))))))))

(defun %non-structure-layout-p (layout)
  (non-structure-layout-p layout))

(defun structure-type-p (spec)
  "True if SPEC names STRUCTURE-OBJECT or a known structure type."
  (let ((norm (normalize-class-specifier spec)))
    (cond ((eq norm 'structure-object) t)
          ((and (symbolp norm) (%find-condition-class norm)) nil)
          ((and (symbolp norm)
                (%builtin-class-entry norm))
           (%builtin-subclass-p norm 'structure-object))
          ((and (symbolp norm)
                (let ((layout (%find-layout norm)))
                  (cond (layout (not (%non-structure-layout-p layout)))
                        (t (not (null (%host-struct-desc norm)))))))
           t)
          (t nil))))

(defun class-subtype-p (sub super)
  "Return true if class or structure specifier SUB is a subtype of SUPER."
  (let ((n1 (normalize-class-specifier sub))
        (n2 (normalize-class-specifier super)))
    (cond ((eq n1 n2) t)
          ((eq n2 't) t)
          ((eq n2 'atom) t)
          ((and (symbolp n1) (symbolp n2) (%builtin-subclass-p n1 n2)) t)
          (t
           (let ((cc1 (and (symbolp n1) (%find-condition-class n1))))
             (cond ((and cc1 (symbolp n2) (%memq n2 (condition-class-precedence cc1)))
                    t)
                   (t
                    (let ((l1 (and (symbolp n1) (not (eq n1 'restart)) (%find-layout n1)))
                          (l2 (and (symbolp n2) (not (eq n2 'restart)) (%find-layout n2))))
                      (cond ((and l1 (eq n2 'structure-object))
                             (not (%non-structure-layout-p l1)))
                            ((and l1 l2) (%layout-sublayout-p l1 l2))
                            ((and (symbolp n1) (null (%find-layout n1)) (%host-struct-desc n1))
                             ;; A structure that a DEFSTRUCT being compiled describes, with no
                             ;; layout until it is loaded.
                             (or (eq n2 'structure-object)
                                 (let ((parent (getf (%host-struct-desc n1) ':include)))
                                   (and parent (class-subtype-p parent super)))))
                            (t
                             (let ((c1 (%resolve-clos-class sub))
                                   (c2 (%resolve-clos-class super))
                                   (sub-fn *subclassp-hook*))
                               (cond ((and sub-fn c1 c2
                                           (funcall sub-fn c1 c2))
                                      t)
                                     (t nil)))))))))))))

(defun condition-type-specifier-p (spec)
  "True if SPEC names CONDITION or a known condition type."
  (let ((norm (normalize-class-specifier spec)))
    (cond ((eq norm 'condition) t)
          ((and (symbolp norm)
                (or (%find-condition-class norm)
                    (%builtin-subclass-p norm 'condition)))
           t)
          (t
           (let ((c (%resolve-clos-class spec))
                 (cond-c (%resolve-clos-class 'condition))
                 (sub-fn *subclassp-hook*))
             (and sub-fn c cond-c (funcall sub-fn c cond-c) t))))))

(defun %layout-backed-class-p (norm)
  "True if NORM names a single-inheritance layout-backed class or structure."
  (and (symbolp norm)
       (not (%find-condition-class norm))
       (not (%builtin-subclass-p norm 'condition))
       (or (structure-type-p norm)
           (not (null (%find-layout norm)))
           (%non-structure-root-name-p norm)
           (eq norm 'logical-pathname)
           (%builtin-subclass-p norm 'stream))))

(defun classes-disjoint-p (c1 c2)
  "Return true if classes/structures C1 and C2 are provably disjoint."
  (let ((n1 (normalize-class-specifier c1))
        (n2 (normalize-class-specifier c2)))
    (cond ((or (class-subtype-p c1 c2) (class-subtype-p c2 c1)) nil)
          ;; Single inheritance for layout-backed types: two layout-backed
          ;; types are disjoint unless one includes the other, and layout-backed
          ;; types other than STREAM (which Gray stream classes may subclass)
          ;; are disjoint from non-layout classes.
          ((and (%layout-backed-class-p n1) (%layout-backed-class-p n2)) t)
          ((or (and (%layout-backed-class-p n1) (not (eq n1 'stream)))
               (and (%layout-backed-class-p n2) (not (eq n2 'stream))))
           t)
          ;; Condition types are disjoint from non-condition types, but two
          ;; condition types may share a multiple-inheritance subcondition.
          ((let ((cond1 (condition-type-specifier-p c1))
                 (cond2 (condition-type-specifier-p c2)))
             (not (eq (not cond1) (not cond2))))
           t)
          (t nil))))

(defun class-instance-typep (object class-spec)
  "Return true if OBJECT is an instance of CLASS-SPEC."
  (let ((name (normalize-class-specifier class-spec))
        (cond-class (%condition-instance-class object))
        (typep-fn *class-typep-hook*))
    (cond (cond-class
           (and (symbolp name)
                (not (null (%memq name (condition-class-precedence cond-class))))))
          ((and (symbolp name)
                (or (eq name 'condition)
                    (%find-condition-class name)
                    (%builtin-subclass-p name 'condition)))
           nil)
          ((eq name 'structure-object)
           (let ((obj-layout (%layout-of object)))
             (and obj-layout (not (%non-structure-layout-p obj-layout)))))
          ((eq name 'function)
           (functionp object))
          ((eq name 'standard-object)
           (let ((resolved (%resolve-clos-class class-spec)))
             (cond ((and typep-fn resolved)
                    (funcall typep-fn object resolved))
                   (t (let ((tc (%type-code object)))
                        (or (eq tc +widetag-standard-instance+)
                            (eq tc +widetag-funcallable-instance+)))))))
          (t
           (let ((target-layout (and (symbolp name) (%find-layout name))))
             (cond (target-layout
                    (let ((obj-layout (%layout-of object)))
                      (cond (obj-layout (%layout-sublayout-p obj-layout target-layout))
                            ((eq name 'stream)
                             (let ((resolved (%resolve-clos-class class-spec)))
                               (cond ((and typep-fn resolved)
                                      (funcall typep-fn object resolved))
                                     (t nil))))
                            (t nil))))
                   (t
                    (let ((resolved (%resolve-clos-class class-spec)))
                      (cond ((and typep-fn resolved)
                             (funcall typep-fn object resolved))
                            ((symbolp name)
                             (let ((obj-layout (%layout-of object)))
                               (and obj-layout (eq (defstruct:layout-name obj-layout) name))))
                            (t nil))))))))))

(defun symbol-class-typep (object sym &optional (type-specifier sym) environment)
  "Fast TYPEP dispatch for a non-atomic, non-deftype symbol SYM; ENVIRONMENT is TYPEP's."
  (let ((layout (and (not (eq sym 'structure-object))
                     (not (eq sym 'stream))
                     (%find-layout sym))))
    (cond (layout
           (%structure-layout-typep object layout))
          ((eq sym 'structure-object)
           (and (class-instance-typep object 'structure-object) t))
          ((eq sym 'condition)
           (not (null (%condition-instance-class object))))
          ((eq sym 'function)
           (functionp object))
          (t
           (let ((cc (%find-condition-class sym)))
             (cond (cc
                    (let ((obj-cc (%condition-instance-class object)))
                      (and obj-cc
                           (not (null (%memq sym (condition-class-precedence obj-cc)))))))
                   ((not (eq sym 'stream))
                    ;; FIND-CLASS already returns a class or NIL.
                    (let ((resolved (%find-clos-class sym environment))
                          (typep-fn *class-typep-hook*))
                      (cond ((and resolved typep-fn)
                             (and (funcall typep-fn object resolved) t))
                            ((class-specifier-p sym environment)
                             (and (class-instance-typep object sym) t))
                            (t
                             (error "Unknown type specifier ~S." type-specifier)))))
                   (t
                    (and (class-instance-typep object 'stream) t))))))))

(defun instance-type-of (object)
  "Return the class or structure type name of OBJECT, or NIL."
  (let ((cond-class (%condition-instance-class object))
        (of-fn *class-of-name-hook*))
    (cond (cond-class (condition-class-name cond-class))
          (t
           (let ((layout (%layout-of object)))
             (cond (layout (defstruct:layout-name layout))
                   (of-fn (funcall of-fn object))
                   (t nil)))))))

