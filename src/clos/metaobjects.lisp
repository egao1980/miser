(defpackage #:miser-internal/clos/metaobjects
  (:use #:cl #:miser-internal/clos/storage)
  (:import-from #:miser-ext #:defglobal #:make-weak-pointer #:weak-pointer-value #:with-locked-hash-table)
  (:import-from #:miser-internal/kernel/hash-tables #:published)
  (:import-from #:miser-internal/kernel/locks
                #:make-lock #:with-lock #:lock-owner #:try-grab-lock #:release-lock
                #:wait-lock-released #:call-with-lock)
  (:import-from #:miser-internal/kernel/primitives #:%primitive #:%object-ref #:%header-info)
  (:import-from #:miser-internal/kernel/symbols #:*cold-string-decoder*)
  (:import-from #:miser-internal/conditions/types #:conditionp #:condition-class-of
                #:condition-class-clos-class #:condition-class-name)
  (:local-nicknames (#:mop #:miser-mop))
  (:export
   #:*clos-lock* #:call-with-clos-lock #:with-clos-lock
   #:wrapper #:make-wrapper #:wrapper-p #:wrapper-class #:wrapper-slots #:wrapper-size
   #:wrapper-successor #:wrapper-hash #:wrapper-initargs
   #:*unbound* #:*booting* #:*finalizing-slots* #:*ensuring-absent-name*
   #:*classes* #:lookup-class #:set-lookup-class #:map-classes #:reset-classes
   #:*compile-time-classes* #:*fixed-layouts* #:*structure-lookup*
   #:*standard-class* #:*slot-epoch* #:next-slot-epoch #:*initarg-epoch* #:next-initarg-epoch
   #:*dispatch-epoch* #:next-dispatch-epoch
   #:record-generic #:forget-generics #:map-generics #:flush-dispatch-caches
   #:publish-constructor-plan #:flush-constructor-caches
   #:class-for #:subclassp #:instance-of-p #:ensure-class-finalized #:allocate-raw
   #:current-wrapper #:await-instance-migration #:notify-dependents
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
   #:note-documented-metaobject #:map-documented-metaobjects #:clear-documented-metaobjects #:wrapper-retired #:wrapper-plans)
  (:documentation "The fixed prefix of the kernel metaobjects."))

(in-package #:miser-internal/clos/metaobjects)

(defglobal *clos-lock* (make-lock)
  "Recursive lock serializing CLOS metaobject and dispatch-table updates.")

(defvar *deferred-notifications* nil
  "Boxed list of (object . args) notifications queued while *CLOS-LOCK* is held.")

(defun %deliver-dependent-notification (object args)
  (mop:map-dependents object
    (lambda (dependent) (apply #'mop:update-dependent object dependent args))))

(defun call-with-clos-lock (thunk)
  "Call THUNK while holding *CLOS-LOCK*, then deliver queued dependent notifications."
  (cond ((eql (lock-owner *clos-lock*) (%primitive 'current-thread))
         (funcall thunk))
        (t
         (let ((box (cons nil nil))
               (normal nil))
           (multiple-value-prog1
               (unwind-protect
                    (let ((*deferred-notifications* box))
                      (multiple-value-prog1 (call-with-lock *clos-lock* thunk)
                        (setq normal t)))
                 (unless normal
                   (dolist (item (nreverse (car box)))
                     (%deliver-dependent-notification (car item) (cdr item)))))
             (dolist (item (nreverse (car box)))
               (%deliver-dependent-notification (car item) (cdr item))))))))

(defmacro with-clos-lock (&body body)
  "Evaluate BODY while holding *CLOS-LOCK*."
  `(call-with-clos-lock (lambda () ,@body)))

(defglobal *wrapper-hash* 0 "The hash of the wrapper made last.")

(defun %next-wrapper-hash ()
  (loop
    (let* ((old *wrapper-hash*)
           (new (logand (+ old 40503) #xFFFFFF)))
      (when (eql (%primitive 'cas-symbol-value '*wrapper-hash* old new) old)
        (return new)))))

(defstruct (wrapper (:constructor make-wrapper (class slots size)))
  "An immutable instance layout, except for the link to its replacement and what
MAKE-INSTANCE remembers for its class: the initialization arguments, and PLANS, a
short list of (keys . constructor cache). Its HASH spreads wrappers over the
buckets of dispatch caches. RETIRED lists the (name . location) pairs of instance
slots that earlier layouts of the class had."
  class slots size successor
  (hash (%next-wrapper-hash))
  (initargs nil)
  (retired nil)
  (plans nil))

(defglobal *unbound* (list 'unbound) "Private identity for an unbound instance slot.")
(defglobal *booting* t "True until the metaobject protocol can dispatch on itself.")
(defvar *finalizing-slots* nil
  "Association list of (class . effective-slots) while COMPUTE-DEFAULT-INITARGS runs.")
(defvar *ensuring-absent-name* nil
  "Name that ENSURE-CLASS or ENSURE-GENERIC-FUNCTION found unbound before calling its MOP hook.")

(defun %make-class-table (capacity)
  (let ((table (make-array (1+ capacity) :initial-element nil)))
    (setf (svref table 0) 0)
    table))

(defglobal *classes* (%make-class-table 128)
  "Open-addressed symbol->class vector #(used entry0 ...), where each bucket is
NIL (empty), T (deleted), or an immutable (symbol . class) cons. Read lock-free
via PUBLISHED and updated under *CLOS-LOCK*.")

(declaim (inline lookup-class))
(defun lookup-class (symbol)
  "Return the class registered for SYMBOL, or NIL."
  (let ((table (published *classes*)))
    (cond ((simple-vector-p table)
           (let* ((mask (- (%header-info table) 2))
                  (slot (logand (%header-info symbol) mask)))
             (loop
               (let ((entry (svref table (1+ slot))))
                 (cond ((consp entry)
                        (when (eq (car entry) symbol)
                          (return (cdr entry))))
                       ((null entry) (return nil)))
                 (setq slot (logand (1+ slot) mask))))))
          (t (values (gethash symbol table))))))

(defun %insert-class-pair (table mask pair)
  (let ((slot (logand (%header-info (car pair)) mask)))
    (loop
      (let ((index (1+ slot)))
        (unless (svref table index)
          (setf (svref table index) pair
                (svref table 0) (1+ (svref table 0)))
          (return))
        (setq slot (logand (1+ slot) mask))))))

(defun set-lookup-class (symbol class)
  "Associate SYMBOL with CLASS (or remove it when CLASS is NIL). Caller holds *CLOS-LOCK*."
  (let ((table *classes*))
    (unless (simple-vector-p table)
      (return-from set-lookup-class
        (cond (class (setf (gethash symbol table) class))
              (t (remhash symbol table) nil))))
    (let* ((capacity (1- (%header-info table)))
           (mask (1- capacity))
           (slot (logand (%header-info symbol) mask))
           (deleted nil))
      (loop
        (let* ((index (1+ slot))
               (entry (svref table index)))
          (cond ((consp entry)
                 (when (eq (car entry) symbol)
                   (setf (svref table index) (if class (cons symbol class) t))
                   (return class)))
                ((eq entry t)
                 (unless deleted (setq deleted index)))
                (t
                 (unless class (return nil))
                 (let ((pair (cons symbol class)))
                   (cond (deleted
                          (setf (svref table deleted) pair))
                         ((< (* 4 (1+ (svref table 0))) (* 3 capacity))
                          (setf (svref table index) pair
                                (svref table 0) (1+ (svref table 0))))
                         (t
                          (let ((live 1) (new-cap 128))
                            (do ((i 1 (1+ i)) (end (length table))) ((>= i end))
                              (when (consp (svref table i))
                                (incf live)))
                            (loop (when (< (* 4 live) (* 3 new-cap)) (return))
                                  (setq new-cap (* 2 new-cap)))
                            (let ((fresh (%make-class-table new-cap))
                                  (fresh-mask (1- new-cap)))
                              (do ((i 1 (1+ i)) (end (length table))) ((>= i end))
                                (let ((item (svref table i)))
                                  (when (consp item)
                                    (%insert-class-pair fresh fresh-mask item))))
                              (%insert-class-pair fresh fresh-mask pair)
                              (setq *classes* fresh)))))
                   (return class))))
          (setq slot (logand (1+ slot) mask)))))))

(defun map-classes (function)
  "Call FUNCTION with each (symbol class) pair in the FIND-CLASS namespace."
  (let ((table (published *classes*)))
    (cond ((simple-vector-p table)
           (do ((i 1 (1+ i))
                (end (length table)))
               ((>= i end))
             (let ((entry (svref table i)))
               (when (consp entry)
                 (funcall function (car entry) (cdr entry))))))
          (t (maphash function table)))))

(defun reset-classes (&optional (capacity 128))
  "Replace *CLASSES* with a fresh empty table of CAPACITY slots."
  (setq *classes* (%make-class-table capacity)))
(defglobal *standard-class* nil "The kernel STANDARD-CLASS metaclass, set by BOOTSTRAP-CLASSES.")
(defvar *compile-time-classes* '()
  "The classes that the DEFCLASS forms of the file being compiled define at compile
time, as (name . class) entries. COMPILE-FILE binds it for each file.")
(defglobal *fixed-layouts* nil "Kernel direct slot names and their reserved instance locations.")
(defglobal *structure-lookup* nil "Find or realize a structure class, by name or by instance.")
(defglobal *slot-epoch* 0
  "A number that changes whenever a slot location cached for a wrapper may have become wrong.")
(defglobal *initarg-epoch* 0
  "A number that changes whenever a method of ALLOCATE-INSTANCE, INITIALIZE-INSTANCE, or
SHARED-INITIALIZE is added or removed, and so the initialization arguments that a
wrapper remembers may have become wrong.")
(defglobal *dispatch-epoch* 0
  "A number incremented atomically whenever dispatch caches are invalidated.")
(defvar *updating* nil)
(defvar *migrating-instances* nil
  "Active per-instance migration locks as (instance . lock) entries.")

(defun next-slot-epoch ()
  "Atomically advance and return *SLOT-EPOCH*."
  (loop
    (let* ((old *slot-epoch*)
           (new (1+ old)))
      (when (eql (%primitive 'cas-symbol-value '*slot-epoch* old new) old)
        (return new)))))

(defun next-initarg-epoch ()
  "Atomically advance and return *INITARG-EPOCH*."
  (loop
    (let* ((old *initarg-epoch*)
           (new (1+ old)))
      (when (eql (%primitive 'cas-symbol-value '*initarg-epoch* old new) old)
        (return new)))))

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
               ,@(when (member field '(c-cpl c-fast-slots e-object g-cache m-code))
                   '((declare (inline instance-slots))))
               (svref (instance-slots object) ,index))
            definitions)
      (push `(defun (setf ,field) (value object)
               (setf (svref (raw-slots object) ,index) value))
            definitions)
      (incf index))
    `(progn
       (push '(,class ,@(reverse locations)) *fixed-layouts*)
       ,@(reverse definitions))))

(declaim (inline direct-entry))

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

(defglobal *generics* nil)
(defglobal *until-prune* 64)

(defun map-generics (fn)
  "Visit live generic functions without rooting anonymous or unbound generic functions."
  (with-clos-lock
    (setf *generics* (delete-if-not #'weak-pointer-value *generics*))
    (dolist (ref *generics*)
      (let ((gf (weak-pointer-value ref))) (when gf (funcall fn gf))))))

(defun record-generic (gf)
  "Register GF weakly so that class changes can release even dormant dispatch caches."
  (when (<= (decf *until-prune*) 0)
    (setf *generics* (delete-if-not #'weak-pointer-value *generics*) *until-prune* 64))
  (push (make-weak-pointer gf) *generics*))

(defun forget-generics (predicate)
  "Unregister the generic functions that PREDICATE is true of, and those that died."
  (setf *generics* (delete-if (lambda (ref)
                                (let ((gf (weak-pointer-value ref)))
                                  (or (null gf) (funcall predicate gf))))
                              *generics*)))

(defvar *constructor-cache-lock* (make-lock))
(defvar *constructor-caches* nil
  "Weak table of active call-site constructor cache cells, detached on invalidation.")

(defun publish-constructor-plan (cache old epoch slot-epoch next)
  "Publish NEXT in CACHE while epochs match, and track CACHE until invalidated."
  (let ((lock (%object-ref '*constructor-cache-lock* ':symbol ':value)))
    (when lock
      (with-lock (lock)
        (when (and (eql epoch *constructor-epoch*)
                   (eql slot-epoch *slot-epoch*))
          (let ((table (or (%object-ref '*constructor-caches* ':symbol ':value)
                           (setf *constructor-caches*
                                 (make-hash-table :test 'eq :weakness ':key)))))
            (setf (gethash cache table) t)
            (unless (eq (%primitive 'compare-and-swap cache 0 old next) old)
              (unless (car cache) (remhash cache table)))))))))

(defun flush-constructor-caches ()
  "Clear and retire cached constructor plans."
  (let ((lock (%object-ref '*constructor-cache-lock* ':symbol ':value)))
    (when lock
      (with-lock (lock)
        (let ((table (%object-ref '*constructor-caches* ':symbol ':value)))
          (when table
            (setf *constructor-caches* nil)
            (maphash (lambda (cache present)
                       (declare (ignore present))
                       (setf (car cache) nil))
                     table)))))))

(setf *constructor-cache-flusher* #'flush-constructor-caches)

(defun flush-dispatch-caches ()
  "Discard derived effective methods, wrapper keys and slot locations after class or
protocol changes. A discriminator shares its cache cell with its generic function."
  (with-clos-lock
    (next-slot-epoch)
    (flush-constructor-caches)
    (let ((epoch (next-dispatch-epoch)))
      (map-generics (lambda (gf)
                      (let ((cell (g-cache gf)))
                        (when cell
                          (setf (car cell) epoch)))))
      (%primitive 'memory-barrier))))

(defun find-class (symbol &optional (errorp t) environment)
  "Return the class named SYMBOL, or NIL if ERRORP is false and none exists. Given
ENVIRONMENT, a macro's environment, it also finds a class that the file being
compiled defines at compile time."
  (unless (symbolp symbol) (error 'type-error :datum symbol :expected-type 'symbol))
  (or (lookup-class symbol)
      (and *structure-lookup* (funcall *structure-lookup* symbol nil))
      (and environment (cdr (assoc symbol *compile-time-classes*)))
      (and errorp (error "No class is named ~S." symbol))))
(declaim (notinline lookup-class))

(defun (setf find-class) (value symbol &optional errorp environment)
  (declare (ignore errorp environment))
  (unless (symbolp symbol) (error 'type-error :datum symbol :expected-type 'symbol))
  (with-clos-lock
    (prog1 (set-lookup-class symbol value)
      (next-constructor-epoch)
      (flush-constructor-caches))))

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
  "Notify dependents of a change to OBJECT, once the protocol is live. When
*CLOS-LOCK* is held, defer delivery until the outermost lock scope exits."
  (unless *booting*
    (cond ((and *deferred-notifications*
                (eql (lock-owner *clos-lock*) (%primitive 'current-thread)))
           (push (cons object args) (car *deferred-notifications*)))
          (t (%deliver-dependent-notification object args)))))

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

(defun %has-unresolved-super-p (class)
  (let ((pending (list class))
        (seen nil))
    (loop
      (unless pending (return nil))
      (let ((next (pop pending)))
        (unless (member next seen)
          (when (instance-of-p next 'mop:forward-referenced-class)
            (return t))
          (push next seen)
          (setq pending (append (c-supers next) pending)))))))

(defun ensure-class-finalized (class)
  "Finalize CLASS under *CLOS-LOCK* if it is not yet finalized."
  (unless (and (c-cpl class) (c-wrapper class))
    (cond ((%has-unresolved-super-p class)
           (mop:finalize-inheritance class))
          (t
           (with-clos-lock
             (unless (c-cpl class)
               (mop:finalize-inheritance class))))))
  class)

(defun mop:ensure-finalized (class &optional (errorp t))
  "Finalize CLASS if necessary and return it. With ERRORP false, pass nonclasses through."
  (cond ((mop:classp class)
         (unless (and (mop:class-finalized-p class) (c-wrapper class))
           (cond ((%has-unresolved-super-p class)
                  (mop:finalize-inheritance class))
                 (t
                  (with-clos-lock
                    (unless (mop:class-finalized-p class)
                      (mop:finalize-inheritance class)))))))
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

(defglobal *documented-metaobjects* (make-hash-table :test 'eq :weakness ':key :synchronized t)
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
  (ensure-class-finalized class)
  (let ((wrapper (c-wrapper class)) (meta (class-of class)))
    (unless wrapper (error "Class ~S is not finalized." (c-name class)))
    (raw-instance wrapper (allocate-slots (wrapper-size wrapper) *unbound*)
                  (and (not (eq meta *standard-class*))
                       (subclassp meta (find-class 'mop:funcallable-standard-class))))))

(defun %interim-wrapper (new)
  "Return a wrapper with the layout of NEW for an instance whose added slots are
being initialized. As NEW succeeds it, every cache misses on it, so that other
threads wait for the migration in CURRENT-WRAPPER and settled instances pay nothing."
  (let ((interim (make-wrapper (wrapper-class new) (wrapper-slots new) (wrapper-size new))))
    (setf (wrapper-successor interim) new)
    interim))

(defun current-wrapper (object)
  "Return the valid dispatch wrapper of OBJECT, updating obsolete instances first."
  (let ((wrapper (wrapper-of object)))
    (cond ((not (instance-kind object))
           (if (and wrapper (not (wrapper-successor wrapper))) wrapper (c-wrapper (%class-of object))))
          (t (ensure-class-finalized (wrapper-class wrapper))
             (when (and (wrapper-successor wrapper) (not (member object *updating*)))
               (%update-obsolete object))
             (let* ((current (raw-wrapper object)) (new (wrapper-successor current)))
               ;; An interim wrapper, which alone shares its successor's slots,
               ;; must not get into the caches.
               (if (and new (eq (wrapper-slots current) (wrapper-slots new))) new current))))))

(defconstant +migration-wait-units+
  (max 1 (truncate internal-time-units-per-second 10))
  "Maximum time (100 ms) to wait for another thread's instance migration.")

(defun await-instance-migration (object)
  "If another thread is initializing added slots of OBJECT during instance
migration, and the current thread neither holds *CLOS-LOCK* nor is itself
migrating an instance, wait briefly for that migration to finish and return
true if it completed."
  (when (and (null *updating*)
             (not (eql (lock-owner *clos-lock*) (%primitive 'current-thread))))
    (let ((lock (and (published *migrating-instances*)
                     (with-clos-lock (cdr (assoc object *migrating-instances*))))))
      (and lock (wait-lock-released lock +migration-wait-units+)))))

(defun %update-obsolete (object)
  (let ((self (%primitive 'current-thread)))
    (loop
      (let ((other-lock nil)
            (mig-entry nil)
            (interim nil)
            (step nil))
        (unwind-protect
             (progn
               (with-clos-lock
                 (let ((active (assoc object *migrating-instances*)))
                   (cond (active
                          (unless (eql (lock-owner (cdr active)) self)
                            (setq other-lock (cdr active))))
                         (t
                          (let* ((old (raw-wrapper object))
                                 (new (wrapper-successor old)))
                            (when new
                              (let ((old-slots (raw-slots object))
                                    (slots (allocate-slots (wrapper-size new) *unbound*))
                                    (lock (make-lock))
                                    (added nil) (discarded nil) (plist nil))
                                (try-grab-lock lock self)
                                (dolist (slot (wrapper-slots new))
                                  (let ((name (s-name slot)) (to (s-location slot)))
                                    (when (eq (s-allocation slot) ':instance)
                                      (let ((from (find name (wrapper-slots old) :key 's-name)))
                                        (case (and from (s-allocation from))
                                          ((:instance)
                                           (setf (svref slots to) (svref old-slots (s-location from))))
                                          ((:class)
                                           (setf (svref slots to) (car (s-location from))))
                                          (otherwise (push name added)))))))
                                (dolist (slot (wrapper-slots old))
                                  (let* ((name (s-name slot)) (from (s-location slot))
                                         (to (find name (wrapper-slots new) :key 's-name)))
                                    (when (and (eq (s-allocation slot) ':instance)
                                               (not (and to (eq (s-allocation to) ':instance))))
                                      (push name discarded)
                                      (unless (eq (svref old-slots from) *unbound*)
                                        (setf plist (list* name (svref old-slots from) plist))))))
                                (setq mig-entry (cons object lock)
                                      interim (%interim-wrapper new)
                                      step (list added discarded plist))
                                (push mig-entry *migrating-instances*)
                                (setf (raw-slots object) slots
                                      (raw-wrapper object) interim))))))))
               (cond (other-lock
                      (unless (and (null *updating*)
                                   (not (eql (lock-owner *clos-lock*) self))
                                   (wait-lock-released other-lock +migration-wait-units+))
                        (return)))
                     ((null step)
                      (return))
                     (t
                      (let ((*updating* (cons object *updating*)))
                        (update-instance-for-redefined-class
                         object (first step) (second step) (third step))))))
          (when mig-entry
            (with-clos-lock
              (setq *migrating-instances*
                    (remove mig-entry *migrating-instances* :test #'eq))
              ;; Unless the update changed the class, the instance is now settled.
              (when (eq (raw-wrapper object) interim)
                (setf (raw-wrapper object) (wrapper-successor interim))))
            (release-lock (cdr mig-entry) self)))))))
