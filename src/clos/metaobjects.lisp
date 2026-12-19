(defpackage #:miser-internal/clos/metaobjects
  (:use #:cl #:miser-internal/clos/storage)
  (:import-from #:miser-ext #:make-weak-pointer #:weak-pointer-value #:with-locked-hash-table)
  (:import-from #:miser-internal/kernel/primitives #:%primitive #:%object-ref)
  (:import-from #:miser-internal/kernel/symbols #:*cold-string-decoder*)
  (:import-from #:miser-internal/conditions/types #:conditionp #:condition-class-of
                #:condition-class-clos-class #:condition-class-name)
  (:local-nicknames (#:mop #:miser-mop))
  (:export
   #:wrapper #:make-wrapper #:wrapper-p #:wrapper-class #:wrapper-slots #:wrapper-size
   #:wrapper-successor #:wrapper-hash #:wrapper-initargs
   #:*unbound* #:*booting* #:*classes* #:*compile-time-classes* #:*fixed-layouts* #:*structure-lookup*
   #:*standard-class* #:*slot-epoch* #:*initarg-epoch* #:*dispatch-epoch* #:next-dispatch-epoch
   #:record-generic #:forget-generics #:map-generics #:flush-dispatch-caches
   #:class-for #:subclassp #:instance-of-p #:allocate-raw #:current-wrapper #:notify-dependents
   #:direct-methods #:c-name #:c-supers #:c-subs #:c-direct-slots #:c-wrapper #:c-cpl
   #:c-direct-defaults #:c-defaults #:c-prototype #:c-fast-slots #:c-accessors
   #:s-name #:s-initargs #:s-initform #:s-initfunction #:s-allocation #:s-type #:s-location
   #:s-readers #:s-writers #:s-documentation
   #:g-name #:g-methods #:g-lambda-list #:g-order #:g-indices #:g-combination #:g-method-class
   #:g-declarations #:g-profile #:g-cache #:g-inline-methods
   #:m-code #:m-function #:direct-entry #:call-method-function #:set-method-function
   #:m-specializers #:m-qualifiers #:m-gf #:m-lambda-list #:m-slot
   #:e-object #:mc-name #:mc-options #:has-meta-documentation-p
   #:raw-meta-documentation #:meta-documentation
   #:note-documented-metaobject #:map-documented-metaobjects #:clear-documented-metaobjects)
  (:documentation "The fixed prefix of the kernel metaobjects."))

(in-package #:miser-internal/clos/metaobjects)

(defvar *wrapper-hash* 0 "The hash of the wrapper made last.")

(defstruct (wrapper (:constructor make-wrapper (class slots size)))
  "An immutable instance layout, except for the link to its replacement and the
initialization arguments that MAKE-INSTANCE remembers for its class. Its HASH
spreads wrappers over the buckets of dispatch caches."
  class slots size successor
  (hash (setf *wrapper-hash* (logand (+ *wrapper-hash* 40503) #xFFFFFF)))
  (initargs nil))

(defvar *unbound* (list 'unbound) "Private identity for an unbound instance slot.")
(defvar *booting* t "True until the metaobject protocol can dispatch on itself.")
(defvar *classes* (make-hash-table :test 'eq) "The FIND-CLASS namespace.")
(defvar *standard-class* nil "The kernel STANDARD-CLASS metaclass, set by BOOTSTRAP-CLASSES.")
(defvar *compile-time-classes* '()
  "The classes that the DEFCLASS forms of the file being compiled define at compile
time, as (name . class) entries. COMPILE-FILE binds it for each file.")
(defvar *fixed-layouts* nil "Kernel direct slot names and their reserved instance locations.")
(defvar *structure-lookup* nil "Find or realize a structure class, by name or by instance.")
(defvar *slot-epoch* 0
  "A number that changes whenever a slot location cached for a wrapper may have become wrong.")
(defvar *initarg-epoch* 0
  "A number that changes whenever a method of ALLOCATE-INSTANCE, INITIALIZE-INSTANCE, or
SHARED-INITIALIZE is added or removed, and so the initialization arguments that a
wrapper remembers may have become wrong.")
(defvar *dispatch-epoch* 0
  "A number incremented atomically whenever dispatch caches are invalidated.")
(defvar *updating* nil)

(defun next-dispatch-epoch ()
  "Atomically advance and return *DISPATCH-EPOCH*."
  (loop
    (let* ((old *dispatch-epoch*)
           (new (1+ old)))
      (when (eql (%primitive 'cas-symbol-value '*dispatch-epoch* old new) old)
        (return new)))))

(defun (setf raw-wrapper) (value instance) (replace-wrapper instance value))
(defun (setf raw-slots) (value instance) (replace-slots instance value))

(defmacro define-fields (class start &rest fields)
  (let ((index start)
        (locations nil)
        (definitions nil))
    (dolist (field fields)
      (push `(,field . ,index) locations)
      (push `(defun ,field (object)
               ,(format nil "Read the fixed ~A field of a ~A metaobject." field class)
               (svref (raw-slots object) ,index))
            definitions)
      (push `(defun (setf ,field) (value object)
               (setf (svref (raw-slots object) ,index) value))
            definitions)
      (incf index))
    `(progn
       (push '(,class ,@(reverse locations)) *fixed-layouts*)
       ,@(reverse definitions))))

(define-fields mop:specializer 0 direct-methods)
(define-fields class 1 c-name c-supers c-subs c-direct-slots c-wrapper c-cpl c-direct-defaults
               c-defaults c-prototype c-fast-slots c-accessors c-documentation)
(define-fields mop:eql-specializer 1 e-object)
(define-fields mop:slot-definition 0 s-name s-initargs s-initform s-initfunction s-allocation
               s-type s-location s-documentation)
(define-fields mop:direct-slot-definition 8 s-readers s-writers)
(define-fields generic-function 0 g-name g-methods g-lambda-list g-order g-indices g-combination
               g-method-class g-declarations g-profile g-cache g-inline-methods g-documentation)
(define-fields method 0 m-code m-specializers m-qualifiers m-gf m-lambda-list m-documentation)
(define-fields mop:standard-accessor-method 6 m-slot)
(define-fields method-combination 0 mc-name mc-options mc-documentation)

(defun m-function (method)
  "Return the two-argument MOP function of METHOD."
  (let ((code (m-code method)))
    (cond ((atom code) code)
          ((consp (cdr code)) (cadr code))
          (t (cdr code)))))

(defun direct-entry (method)
  "M-CODE is a public function, (contextual . public), or
(contextual public . direct) for a method with an ordinary entry."
  (let ((code (m-code method)))
    (and (consp code) (consp (cdr code)) (cddr code))))

(defun call-method-function (entry method args next)
  "Enter a compiled method directly from the MOP, outside a prepared effective method."
  (let ((gf (and method (m-gf method))))
    (funcall entry args next method (cons gf (and gf (compute-applicable-methods gf args))))))

(defun set-method-function (method function contextual)
  "Install FUNCTION, keeping ordinary two-argument method functions unchanged."
  (setf (m-code method)
        (cond (contextual
               (cons function (lambda (args next) (call-method-function function method args next))))
              (t function))))

(defvar *generics* nil)
(defvar *until-prune* 64)

(defun map-generics (fn)
  "Visit live generic functions without rooting anonymous or unbound generic functions."
  (setf *generics* (delete-if-not #'weak-pointer-value *generics*))
  (dolist (ref *generics*)
    (let ((gf (weak-pointer-value ref))) (when gf (funcall fn gf)))))

(defun record-generic (gf)
  "Register GF weakly so that class changes can release even dormant dispatch caches."
  (when (zerop (decf *until-prune*))
    (setf *generics* (delete-if-not #'weak-pointer-value *generics*) *until-prune* 64))
  (push (make-weak-pointer gf) *generics*))

(defun forget-generics (predicate)
  "Unregister the generic functions that PREDICATE is true of, and those that died."
  (setf *generics* (delete-if (lambda (ref)
                                (let ((gf (weak-pointer-value ref)))
                                  (or (null gf) (funcall predicate gf))))
                              *generics*)))

(defun flush-dispatch-caches ()
  "Discard derived effective methods, wrapper keys and slot locations after class or
protocol changes. A discriminator shares its cache cell with its generic function."
  (incf *slot-epoch*)
  (let ((epoch (next-dispatch-epoch)))
    (map-generics (lambda (gf)
                    (let ((cell (g-cache gf)))
                      (when cell
                        (setf (car cell) epoch)))))
    (%primitive 'memory-barrier)))

(defun find-class (symbol &optional (errorp t) environment)
  "Return the class named SYMBOL, or NIL if ERRORP is false and none exists. Given
ENVIRONMENT, a macro's environment, it also finds a class that the file being
compiled defines at compile time."
  (unless (symbolp symbol) (error 'type-error :datum symbol :expected-type 'symbol))
  (or (gethash symbol *classes*)
      (and *structure-lookup* (funcall *structure-lookup* symbol nil))
      (and environment (cdr (assoc symbol *compile-time-classes*)))
      (and errorp (error "No class is named ~S." symbol))))

(defun (setf find-class) (value symbol &optional errorp environment)
  (declare (ignore errorp environment))
  (unless (symbolp symbol) (error 'type-error :datum symbol :expected-type 'symbol))
  (prog1 (cond (value (setf (gethash symbol *classes*) value))
               (t (remhash symbol *classes*) nil))
    (incf *constructor-epoch*)))

(defun class-for (designator)
  "Resolve a class name or return an already resolved class."
  (cond ((symbolp designator) (find-class designator))
        ((instance-of-p designator 'class) designator)
        (t (error 'type-error :datum designator :expected-type '(or symbol class)))))

(defun subclassp (class super)
  "Return the tail of CLASS's precedence list starting at SUPER, or NIL."
  (do ((tail (c-cpl class) (cdr tail)))
      ((null tail) nil)
    (when (eq super (car tail))
      (return tail))))

(defun notify-dependents (object args)
  "Notify dependents of a change to OBJECT, once the protocol is live."
  (unless *booting*
    (mop:map-dependents object
      (lambda (dependent) (apply #'mop:update-dependent object dependent args)))))

(defun class-of (object)
  "Return the class of OBJECT without invoking generic dispatch."
  (let ((wrapper (wrapper-of object)))
    (if wrapper (wrapper-class wrapper) (%class-of object))))

(defun %class-of (object)
  ;; Also records the class's wrapper where WRAPPER-OF finds it next time.
  (let ((name (storage-class-name object)))
    (cond ((not (eq name 'structure-object))
           (let ((class (find-class name)))
             (note-built-in-wrapper object (c-wrapper class))
             class))
          ((conditionp object)
           (let ((description (condition-class-of object)))
             (or (condition-class-clos-class description)
                 (find-class (condition-class-name description)))))
          (*structure-lookup* (funcall *structure-lookup* nil object))
          (t (find-class name)))))

(defun instance-of-p (object class-name)
  "True when OBJECT's class includes the named class in its precedence list."
  (subclassp (class-of object) (find-class class-name)))

(defun mop:classp (object)
  "True if OBJECT is a class metaobject."
  (and (instance-kind object)
       (let ((meta (class-of object)))
         (or (eq meta *standard-class*)
             (subclassp meta (find-class 'class))))))

(defun mop:ensure-finalized (class &optional (errorp t))
  "Finalize CLASS if necessary and return it. With ERRORP false, pass nonclasses through."
  (cond ((mop:classp class)
         (unless (mop:class-finalized-p class) (mop:finalize-inheritance class)))
        (errorp (error 'type-error :datum class :expected-type 'class)))
  class)

(defun mop:subclassp (class superclass)
  "True if CLASS is SUPERCLASS or inherits from it. Either may be a class name."
  (let ((cpl (mop:class-precedence-list (mop:ensure-finalized (class-for class)))))
    (not (null (member (class-for superclass) cpl)))))

(defun %doc-field (object)
  (cond ((instance-of-p object 'class) 'c-documentation)
        ((instance-of-p object 'generic-function) 'g-documentation)
        ((instance-of-p object 'method) 'm-documentation)
        ((instance-of-p object 'method-combination) 'mc-documentation)
        ((instance-of-p object 'mop:slot-definition) 's-documentation)
        (t nil)))

(defun has-meta-documentation-p (object)
  "True if OBJECT currently has a CLOS metaobject documentation slot."
  (and (%doc-field object) t))

(defun raw-meta-documentation (object)
  "Return the raw documentation slot of OBJECT (a string, cold-section offset, or NIL)."
  (let ((field (%doc-field object)))
    (and field (funcall field object))))

(defun meta-documentation (object)
  "Read the documentation string of a class, method, generic function, combination or slot.
Miser's own may keep it as the offset of a string record in the image's cold section."
  (let ((documentation (raw-meta-documentation object)))
    (cond ((integerp documentation)
           (and *cold-string-decoder* (funcall *cold-string-decoder* documentation)))
          (t documentation))))

(defvar *documented-metaobjects* (make-hash-table :test 'eq :weakness ':key :synchronized t)
  "Weak table of CLOS metaobjects that have received documentation, so detached
methods, slots, or classes are still found when clearing or materializing docs.")

(defun note-documented-metaobject (object)
  "Record OBJECT weakly in the global *DOCUMENTED-METAOBJECTS* table."
  (let ((table (%object-ref '*documented-metaobjects* ':symbol ':value)))
    (when table
      (with-locked-hash-table (table)
        (setf (gethash object table) t))))
  object)

(defun map-documented-metaobjects (function)
  "Call FUNCTION on each live metaobject recorded in the global *DOCUMENTED-METAOBJECTS*."
  (let ((table (%object-ref '*documented-metaobjects* ':symbol ':value)))
    (when table
      (with-locked-hash-table (table)
        (maphash (lambda (object present)
                   (declare (ignore present))
                   (funcall function object))
                 table)))))

(defun clear-documented-metaobjects ()
  "Clear the global weak table of documented CLOS metaobjects."
  (let ((table (%object-ref '*documented-metaobjects* ':symbol ':value)))
    (when table
      (clrhash table))))

(defun (setf meta-documentation) (value object)
  (let ((field (%doc-field object)))
    (unless field (error "No documentation slot for ~S." object))
    (when value
      (note-documented-metaobject object))
    (funcall (fdefinition (list 'setf field)) value object)))

(defun allocate-raw (class)
  "Allocate uninitialized storage for an instance of the finalized CLASS."
  (unless (c-cpl class) (mop:finalize-inheritance class))
  (let ((wrapper (c-wrapper class)) (meta (class-of class)))
    (unless wrapper (error "Class ~S is not finalized." (c-name class)))
    (raw-instance wrapper (allocate-slots (wrapper-size wrapper) *unbound*)
                  (and (not (eq meta *standard-class*))
                       (subclassp meta (find-class 'mop:funcallable-standard-class))))))

(defun current-wrapper (object)
  "Return the valid dispatch wrapper of OBJECT, updating obsolete instances first."
  (let ((wrapper (wrapper-of object)))
    (cond ((not (instance-kind object))
           (if (and wrapper (not (wrapper-successor wrapper))) wrapper (c-wrapper (%class-of object))))
          (t (unless (c-cpl (wrapper-class wrapper))
               (mop:finalize-inheritance (wrapper-class wrapper)))
             (when (and (wrapper-successor wrapper) (not (member object *updating*)))
               (%update-obsolete object))
             (raw-wrapper object)))))

(defun %update-obsolete (object)
  (loop
    (let* ((old (raw-wrapper object))
           (new (wrapper-successor old)))
      (unless new (return))
      (let ((old-slots (raw-slots object))
            (slots (allocate-slots (wrapper-size new) *unbound*))
            (added nil) (discarded nil) (plist nil))
        (dolist (slot (wrapper-slots new))
          (let ((name (s-name slot)) (to (s-location slot)))
            (when (eq (s-allocation slot) ':instance)
              (let ((from (find name (wrapper-slots old) :key 's-name)))
                (case (and from (s-allocation from))
                  ((:instance) (setf (svref slots to) (svref old-slots (s-location from))))
                  ((:class) (setf (svref slots to) (car (s-location from))))
                  (otherwise (push name added)))))))
        (dolist (slot (wrapper-slots old))
          (let* ((name (s-name slot)) (from (s-location slot))
                 (to (find name (wrapper-slots new) :key 's-name)))
            (when (and (eq (s-allocation slot) ':instance)
                       (not (and to (eq (s-allocation to) ':instance))))
              (push name discarded)
              (unless (eq (svref old-slots from) *unbound*)
                (setf plist (list* name (svref old-slots from) plist))))))
        (setf (raw-slots object) slots
              (raw-wrapper object) new)
        (let ((*updating* (cons object *updating*)))
          (update-instance-for-redefined-class object added discarded plist))))))
