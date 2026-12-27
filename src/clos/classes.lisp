(defpackage #:miser-internal/clos/classes
  (:use #:cl #:miser-internal/clos/storage #:miser-internal/clos/metaobjects)
  (:import-from #:miser-ext #:defglobal)
  (:import-from #:miser-internal/clos/syntax #:clos-program-error #:note-class #:set-class-source)
  (:import-from #:miser-internal/kernel/primitives #:%set-object-source)
  (:local-nicknames (#:mop #:miser-mop))
  (:export #:bootstrap-classes #:standard-cpl #:effective-slot #:effective-slots #:assign-slot-locations
           #:effective-defaults #:finalize-class #:obsolete-class #:ensure-class-definition #:initialize-class
           #:canonical-class-args #:empty-class #:condition-class #:set-class-source
           #:new-slot #:initialize-slot #:refresh-slot-flags #:*slot-overrides*
           #:*accessor-installer* #:*accessor-prechecker*)
  (:documentation "Class finalization, shared slot ownership and the initial class graph."))

(in-package #:miser-internal/clos/classes)

(defglobal *slot-overrides* nil
  "First-argument class specializers (or EQL specializers) overriding slot access.")
(defglobal *accessor-installer* nil "Installs or removes the methods requested by DEFCLASS.")
(defglobal *accessor-prechecker* nil "Checks DEFCLASS accessor targets before taking *CLOS-LOCK*.")

(defun %ancestry (class)
  (let ((pending (list class)) (seen nil))
    (loop
      (unless pending (return seen))
      (let ((next (pop pending)))
        (unless (member next seen)
          (push next seen)
          (setf pending (append (c-supers next) pending)))))))

(defun %tie-break (choices recent)
  ;; Among available classes choose a direct superclass of the most
  ;; recently emitted class. This is ANSI 4.3.5, not C3 linearization.
  (dolist (class recent (car choices))
    (dolist (parent (c-supers class))
      (when (member parent choices) (return-from %tie-break parent)))))

(defun standard-cpl (class)
  "Topologically sort the local precedence orders reachable from CLASS."
  (let* ((pending (%ancestry class))
         (constraints (mapcar (lambda (c) (cons c (c-supers c))) pending))
         (recent nil))
    (loop
      (unless pending (return (reverse recent)))
      (let* ((blocked (mapcan (lambda (order) (copy-list (cdr order))) constraints))
             (choices (remove-if (lambda (c) (member c blocked)) pending)))
        (unless choices (error "Inconsistent precedence constraints for ~S." (c-name class)))
        (let ((next (%tie-break choices recent)))
          (push next recent)
          (setf pending (remove next pending)
                constraints (mapcar (lambda (order)
                                      (if (eq next (car order)) (cdr order) order))
                                    constraints)))))))

(defun initialize-slot (slot initargs)
  "Set up the standard fields of a slot definition from AMOP initargs."
  (setf (s-name slot) (getf initargs ':name)
        (s-type slot) (getf initargs ':type t)
        (s-allocation slot) (getf initargs ':allocation ':instance)
        (s-initargs slot) (getf initargs ':initargs)
        (s-initform slot) (getf initargs ':initform)
        (s-initfunction slot) (getf initargs ':initfunction)
        (s-documentation slot) (getf initargs ':documentation)
        (s-location slot) (getf initargs ':location))
  (when (s-documentation slot)
    (note-documented-metaobject slot))
  slot)

(defun new-slot (class initargs directp)
  "Construct a direct or effective slot definition for CLASS."
  (cond (*booting*
         (let* ((kind (if directp 'mop:standard-direct-slot-definition
                          'mop:standard-effective-slot-definition))
                (slot (raw-instance (c-wrapper (find-class kind))
                                    (make-array (if directp 10 8) :initial-element nil) nil)))
           (initialize-slot slot initargs)
           slot))
        (t (let ((kind (apply (if directp #'mop:direct-slot-definition-class
                                  #'mop:effective-slot-definition-class)
                              class initargs)))
             (apply #'make-instance kind initargs)))))

(defun %group-slots (precedence)
  (let ((groups nil))
    (dolist (class precedence)
      (dolist (slot (c-direct-slots class))
        (let ((group (assoc (s-name slot) groups)))
          (cond (group (push slot (cdr group)))
                (t (push (list (s-name slot) slot) groups))))))
    (nreverse groups)))

(defun effective-slot (class name direct-slots)
  "Combine the DIRECT-SLOTS for NAME in decreasing precedence order."
  (let* ((first (first direct-slots))
         (init (find-if 's-initfunction direct-slots))
         (types (remove-duplicates (remove t (mapcar 's-type direct-slots)) :test 'equal))
         (initargs (remove-duplicates (mapcan (lambda (s) (copy-list (s-initargs s))) direct-slots)))
         (allocation (s-allocation first))
         (args (list ':name name ':type (cond ((null types) t) ((cdr types) (cons 'and types))
                                              (t (car types)))
                     ':allocation allocation ':initargs initargs
                     ':initform (and init (s-initform init))
                     ':initfunction (and init (s-initfunction init))
                     ':documentation (s-documentation first))))
    (let ((slot (new-slot class args nil)))
      (when (eq allocation ':class)
        (setf (s-location slot) (s-location first)))
      slot)))

(defun %known-locations (wrapper)
  "Return the (name . location) pairs of the instance slots of WRAPPER and of
earlier layouts of its class."
  (let ((known (wrapper-retired wrapper)))
    (dolist (slot (wrapper-slots wrapper) known)
      (when (eq (s-allocation slot) ':instance)
        (push (cons (s-name slot) (s-location slot)) known)))))

(defun %slot-order-chosen-p (class)
  "True if a program's primary method of MOP:COMPUTE-SLOTS orders CLASS's slots.
Such a program may rely on consecutive locations in that order."
  (cdr (remove-if #'m-qualifiers
                  (compute-applicable-methods #'mop:compute-slots (list class)))))

(defun assign-slot-locations (class slots)
  "Assign instance indices to the final effective slots, preserving kernel field
indices and those from earlier layouts of CLASS."
  (let ((reserved nil) (next 0))
    (dolist (ancestor (c-cpl class))
      (setf reserved (append (cdr (assoc (c-name ancestor) *fixed-layouts*)) reserved)))
    ;; A thread can look up a location and then load the slot vector of a newer
    ;; layout. It must find the same slot there, never another one.
    (when (and (c-wrapper class) (not *booting*) (not (%slot-order-chosen-p class)))
      (dolist (known (%known-locations (c-wrapper class)))
        (unless (or (assoc (car known) reserved) (rassoc (cdr known) reserved))
          (push known reserved))))
    (dolist (slot slots)
      (when (eq (s-allocation slot) ':instance)
        (let ((fixed (assoc (s-name slot) reserved)))
          (cond (fixed (setf (s-location slot) (cdr fixed)))
                (t (loop (unless (rassoc next reserved) (return)) (incf next))
                   (setf (s-location slot) next)
                   (incf next))))))
    slots))

(defun effective-slots (class)
  "Combine the direct slots in CLASS's precedence list into effective slots."
  (mapcar (lambda (group)
            (funcall (if *booting* #'effective-slot #'mop:compute-effective-slot-definition)
                     class (car group) (nreverse (cdr group))))
          (%group-slots (c-cpl class))))

(defun effective-defaults (class)
  "Merge class default initargs, keeping the most specific definition of each."
  (remove-duplicates
   (mapcan (lambda (c) (copy-list (c-direct-defaults c))) (c-cpl class))
   :key 'car :from-end t))

(defun %size (slots)
  (let ((size 0))
    (dolist (slot slots size)
      (when (eq (s-allocation slot) ':instance)
        (setf size (max size (1+ (s-location slot))))))))

(defun %set-precedence-list (class cpl)
  ;; COMPUTE-SLOTS can call TYPEP before the new wrapper is installed.
  (setf (c-cpl class) cpl)
  (next-constructor-epoch)
  (flush-constructor-caches))

(defun finalize-class (class)
  "Finalize CLASS. Old wrappers retain just enough information for lazy migration."
  (dolist (anc (%ancestry class))
    (when (instance-of-p anc 'mop:forward-referenced-class)
      (error "Unresolved superclass ~S." (c-name anc))))
  (with-clos-lock
    (dolist (super (c-supers class))
      (unless (c-cpl super) (mop:finalize-inheritance super)))
    (let ((old-cpl (c-cpl class))
          (done nil))
      (unwind-protect
           (progn
             (%set-precedence-list class (if *booting* (standard-cpl class)
                                             (mop:compute-class-precedence-list class)))
             (let* ((slots (if *booting* (assign-slot-locations class (effective-slots class))
                               (mop:compute-slots class)))
                    (defaults (cond (*booting* (effective-defaults class))
                                    (t (let ((*finalizing-slots*
                                               (cons (cons class slots) *finalizing-slots*)))
                                         (mop:compute-default-initargs class)))))
                    (old (c-wrapper class))
                    (new (make-wrapper class slots (max (%size slots) (if old (wrapper-size old) 0)))))
               (setf (c-defaults class) defaults
                     (c-prototype class) nil)
               (unless *booting* (setf (c-fast-slots class) (%fast-slots-p class)))
               (when old
                 (setf (wrapper-retired new)
                       (remove-if (lambda (known)
                                    (find-if (lambda (slot)
                                               (and (eq (s-name slot) (car known))
                                                    (eq (s-allocation slot) ':instance)))
                                             slots))
                                  (%known-locations old))
                       (wrapper-successor old) new))
               (setf (c-wrapper class) new)
               (next-slot-epoch)
               (when old (flush-constructor-caches))
               (setq done t)))
        (unless done
          (%set-precedence-list class old-cpl))))
    class))

(defun %overrides-p (meta specializer)
  (cond ((instance-of-p specializer 'mop:eql-specializer)
         (eq meta (class-of (e-object specializer))))
        (t (subclassp meta specializer))))

(defun %fast-slots-p (meta)
  ;; Condition slots live in the condition system, not in a slot vector.
  (and (not (subclassp meta (find-class 'condition-class)))
       (notany (lambda (spec) (%overrides-p meta spec)) *slot-overrides*)))

(defun refresh-slot-flags ()
  "Disable direct slot access whenever a metaclass may have a nonstandard method."
  (map-classes (lambda (name meta)
                 (declare (ignore name))
                 (setf (c-fast-slots meta) (%fast-slots-p meta))))
  (flush-dispatch-caches))

(defglobal *kernel-graph*
  '((t built-in-class)
    (standard-object standard-class t)
    (mop:metaobject standard-class standard-object)
    (mop:specializer standard-class mop:metaobject)
    (class standard-class mop:specializer)
    (standard-class standard-class class)
    (built-in-class standard-class class)
    (structure-class standard-class class)
    (condition-class standard-class class)
    (condition condition-class t)
    (mop:forward-referenced-class standard-class class)
    (mop:funcallable-standard-class standard-class standard-class)
    (structure-object structure-class t)
    (function built-in-class t)
    (compiled-function built-in-class function)
    (mop:funcallable-standard-object mop:funcallable-standard-class standard-object function)
    (generic-function mop:funcallable-standard-class mop:metaobject mop:funcallable-standard-object)
    (standard-generic-function mop:funcallable-standard-class generic-function)
    (method standard-class mop:metaobject)
    (standard-method standard-class method)
    (mop:standard-accessor-method standard-class standard-method)
    (mop:standard-reader-method standard-class mop:standard-accessor-method)
    (mop:standard-writer-method standard-class mop:standard-accessor-method)
    (method-combination standard-class mop:metaobject)
    (mop:eql-specializer standard-class mop:specializer)
    (mop:slot-definition standard-class mop:metaobject)
    (mop:direct-slot-definition standard-class mop:slot-definition)
    (mop:effective-slot-definition standard-class mop:slot-definition)
    (mop:standard-slot-definition standard-class mop:slot-definition)
    (mop:standard-direct-slot-definition standard-class mop:standard-slot-definition mop:direct-slot-definition)
    (mop:standard-effective-slot-definition standard-class mop:standard-slot-definition mop:effective-slot-definition)
    (sequence built-in-class t) (list built-in-class sequence) (symbol built-in-class t)
    (null built-in-class symbol list) (cons built-in-class list)
    (number built-in-class t) (real built-in-class number) (rational built-in-class real)
    (integer built-in-class rational) (ratio built-in-class rational) (complex built-in-class number)
    (float built-in-class real) (double-float built-in-class float) (single-float built-in-class float)
    (character built-in-class t) (array built-in-class t) (vector built-in-class array sequence)
    (string built-in-class vector) (bit-vector built-in-class vector)
    (hash-table built-in-class t) (package built-in-class t) (pathname built-in-class t)
    (logical-pathname built-in-class pathname) (random-state built-in-class t)
    (readtable built-in-class t) (restart built-in-class t) (stream built-in-class t)
    (miser-ext:weak-pointer built-in-class t) (miser-ext:weak-vector built-in-class t))
  "Kernel class, metaclass and direct superclass names, in superclass-first order.")

(defun bootstrap-classes ()
  "Tie the class/metaclass knot without calling any generic function."
  (dolist (entry *kernel-graph*)
    (let ((class (raw-instance nil (make-array 13 :initial-element nil) nil)))
      (setf (find-class (first entry)) class
            (c-name class) (first entry)
            (c-fast-slots class) t)))
  (dolist (entry *kernel-graph*)
    (let ((class (find-class (first entry))))
      (setf (c-supers class) (mapcar 'find-class (cddr entry)))
      (dolist (parent (c-supers class)) (push class (c-subs parent)))
      (dolist (field (cdr (assoc (first entry) *fixed-layouts*)))
        (push (new-slot class (list ':name (car field)) t) (c-direct-slots class)))
      (finalize-class class)))
  (let ((direct (c-wrapper (find-class 'mop:standard-direct-slot-definition)))
        (effective (c-wrapper (find-class 'mop:standard-effective-slot-definition))))
    (dolist (entry *kernel-graph*)
      (let ((class (find-class (first entry))))
        (setf (raw-wrapper class) (c-wrapper (find-class (second entry))))
        (dolist (s (c-direct-slots class)) (setf (raw-wrapper s) direct))
        (dolist (s (wrapper-slots (c-wrapper class))) (setf (raw-wrapper s) effective)))))
  (setf *standard-class* (find-class 'standard-class)
        (c-fast-slots (find-class 'condition-class)) nil))

(defun empty-class (name metaclass)
  "Allocate a class shell, leaving user-defined metaclass slots unbound."
  (let ((class (allocate-raw metaclass)))
    (dotimes (i 13) (setf (mop:standard-instance-access class i) nil))
    (setf (c-name class) name
          (c-fast-slots class) t)
    class))

(defun %resolve-super (super)
  (cond ((not (symbolp super))
         (unless (instance-of-p super 'class)
           (error 'type-error :datum super :expected-type 'class))
         super)
        ((find-class super nil))
        (t (with-clos-lock
             (or (find-class super nil)
                 (setf (find-class super)
                       (empty-class super (find-class 'mop:forward-referenced-class))))))))

(defun note-class (name)
  "Make NAME, which a DEFCLASS form of the file being compiled defines, a class for
the rest of the file: a forward-referenced class that FIND-CLASS finds only
given a macro's environment. It has no slots or accessors, and no other class
refers to it. Return NAME."
  (unless (assoc name *compile-time-classes*)
    (push (cons name (empty-class name (find-class 'mop:forward-referenced-class)))
          *compile-time-classes*))
  name)

(defun %direct-slot (class args)
  (let ((slot (new-slot class args t)))
    (case (s-allocation slot)
      ((:instance))
      ((:class)
       (unless (instance-of-p class 'condition-class)
         (let ((old (find (s-name slot) (c-direct-slots class) :key 's-name)))
           (setf (s-location slot)
                 (cond ((and old (eq (s-allocation old) ':class)) (s-location old))
                       ((consp (s-location slot)) (s-location slot))
                       (t (list (if (s-initfunction slot) (funcall (s-initfunction slot)) *unbound*))))))))
      (otherwise
       (when (member (class-of class) (list (find-class 'standard-class)
                                            (find-class 'mop:funcallable-standard-class)))
         (clos-program-error "Invalid slot allocation ~S." (s-allocation slot)))))
    slot))

(defun %descendants (class)
  (let ((seen nil))
    (labels ((visit (c)
               (unless (member c seen)
                 (push c seen)
                 (mapc #'visit (c-subs c)))))
      (visit class))
    seen))

(defun %refinalize (class)
  (let ((pending (%descendants class)))
    (loop
      (unless pending (return))
      (let ((next (find-if (lambda (c) (not (intersection (c-supers c) pending))) pending)))
        (unless next (error "Circular class graph at ~S." (c-name class)))
        (setf pending (remove next pending))
        (cond ((some (lambda (c) (instance-of-p c 'mop:forward-referenced-class)) (%ancestry next))
               (%set-precedence-list next nil)
               (setf (c-prototype next) nil))
              (t (mop:finalize-inheritance next)))))))

(defun obsolete-class (class)
  "Invalidate instances of CLASS and of every subclass, including multiple-inheritance descendants."
  (with-clos-lock
    (flush-dispatch-caches)
    (%refinalize class)
    (flush-dispatch-caches)
    class))

(defun canonical-class-args (args)
  "Resolve named superclasses and metaclasses before calling ENSURE-CLASS-USING-CLASS."
  (let ((copy (copy-list args)))
    (when (getf args ':metaclass)
      (setf (getf copy ':metaclass) (class-for (getf args ':metaclass))))
    (when (getf args ':direct-superclasses)
      (setf (getf copy ':direct-superclasses) (mapcar #'%resolve-super (getf args ':direct-superclasses))))
    copy))

(defun %check-proposed-cpl (name meta existing supers)
  (let ((effective-supers
          (or supers
              (list (find-class (if (subclassp meta (find-class 'mop:funcallable-standard-class))
                                    'mop:funcallable-standard-object
                                    'standard-object))))))
    (labels ((supers-of (c)
               (if (and existing (eq c existing)) effective-supers (c-supers c)))
             (ancestors (self roots)
               (let ((pending (copy-list roots))
                     (seen nil))
                 (loop
                   (unless pending (return seen))
                   (let ((next (pop pending)))
                     (when (eq next self)
                       (error "Circular class graph at ~S." name))
                     (unless (member next seen)
                       (push next seen)
                       (setq pending (append (supers-of next) pending)))))))
             (check-one (self self-name root-supers)
               (let* ((others (ancestors self root-supers))
                      (pending (cons self others))
                      (constraints
                        (cons (cons self root-supers)
                              (mapcar (lambda (c) (cons c (supers-of c))) others)))
                      (recent nil))
                 (loop
                   (unless pending (return))
                   (let* ((blocked (mapcan (lambda (order) (copy-list (cdr order))) constraints))
                          (choices (remove-if (lambda (c) (member c blocked)) pending)))
                     (unless choices
                       (error "Inconsistent precedence constraints for ~S." self-name))
                     (let ((next (block choose
                                   (dolist (class recent (car choices))
                                     (let ((parents (if (eq class self) root-supers (supers-of class))))
                                       (dolist (parent parents)
                                         (when (member parent choices)
                                           (return-from choose parent))))))))
                       (push next recent)
                       (setq pending (remove next pending)
                             constraints (mapcar (lambda (order)
                                                   (if (eq next (car order)) (cdr order) order))
                                                 constraints))))))))
      (check-one (or existing ':new) name effective-supers)
      (when existing
        (dolist (desc (remove existing (%descendants existing)))
          (check-one desc (c-name desc) (c-supers desc)))))))

(defun %precheck-class-args (name meta existing args)
  (let* ((supers (getf args ':direct-superclasses *unbound*))
         (defs (getf args ':direct-slots *unbound*))
         (names (and (not (eq defs *unbound*)) (mapcar (lambda (s) (getf s ':name)) defs))))
    (when (and (not (eq names nil)) (/= (length names) (length (remove-duplicates names))))
      (clos-program-error "Duplicate direct slot or superclass of ~S." name))
    (unless (eq supers *unbound*)
      (unless (= (length supers) (length (remove-duplicates supers)))
        (clos-program-error "Duplicate direct slot or superclass of ~S." name))
      (when (or (and existing (eq meta (class-of existing)))
                (member meta (list *standard-class*
                                   (find-class 'mop:funcallable-standard-class))))
        (let ((sample (or (and existing (not (instance-of-p existing 'mop:forward-referenced-class))
                               (eq meta (class-of existing))
                               existing)
                          (mop:class-prototype meta))))
          (dolist (super supers)
            (unless (or (instance-of-p super 'mop:forward-referenced-class)
                        (mop:validate-superclass sample super))
              (error "Invalid superclass ~S for ~S." (c-name super) name)))))
      (%check-proposed-cpl name meta existing supers))
    (when (and (not (eq defs *unbound*))
               (member meta (list *standard-class* (find-class 'mop:funcallable-standard-class))))
      (dolist (def defs)
        (let ((alloc (getf def ':allocation ':instance)))
          (unless (member alloc '(:instance :class))
            (clos-program-error "Invalid slot allocation ~S." alloc)))))
    (when (and (not (eq defs *unbound*)) *accessor-prechecker*)
      (dolist (def defs)
        (dolist (r (getf def ':readers))
          (funcall *accessor-prechecker* r nil))
        (dolist (w (getf def ':writers))
          (funcall *accessor-prechecker* w t))))))

(defun %prepare-shared-slots (existing meta args)
  "Evaluate new :ALLOCATION :CLASS initforms outside *CLOS-LOCK*."
  (let ((defs (getf args ':direct-slots *unbound*)))
    (cond ((or (eq defs *unbound*) (subclassp meta (find-class 'condition-class)))
           args)
          (t
           (let ((old-slots (and existing
                                 (not (instance-of-p existing 'mop:forward-referenced-class))
                                 (c-direct-slots existing)))
                 (changed nil)
                 (prepared nil))
             (dolist (def defs)
               (let* ((sname (getf def ':name))
                      (old (and old-slots (find sname old-slots :key 's-name))))
                 (cond ((and (eq (getf def ':allocation) ':class)
                             (not (consp (getf def ':location)))
                             (not (and old (eq (s-allocation old) ':class))))
                        (let* ((initfn (getf def ':initfunction))
                               (cell (list (if initfn (funcall initfn) *unbound*)))
                               (copy (copy-list def)))
                          (setf (getf copy ':location) cell
                                changed t)
                          (push copy prepared)))
                       (t (push def prepared)))))
             (when changed
               (setf (getf args ':direct-slots) (nreverse prepared)))
             args)))))

(defun ensure-class-definition (existing name args)
  "Use the ordinary initialization protocol to create or reinitialize a named class."
  (when (and existing (assoc name *kernel-graph*))
    (error "Cannot redefine kernel class ~S." name))
  (let* ((recheck (and (null existing) name (eq name *ensuring-absent-name*)))
         (*ensuring-absent-name* nil)
         (args (copy-list args))
         (forward (and existing (instance-of-p existing 'mop:forward-referenced-class)))
         (explicit-meta (getf args ':metaclass *unbound*))
         (meta (class-for (cond ((not (eq explicit-meta *unbound*)) explicit-meta)
                                ((and existing (not forward)) (class-of existing))
                                (t 'standard-class)))))
    (remf args ':metaclass)
    (remf args ':environment)
    (%precheck-class-args name meta existing args)
    (setq args (%prepare-shared-slots existing meta args))
    (with-clos-lock
      (when (and recheck (null existing))
        (let ((found (find-class name nil)))
          (when (and found (eq name (c-name found)))
            (setq existing found
                  forward (instance-of-p existing 'mop:forward-referenced-class))
            (when (eq explicit-meta *unbound*)
              (unless forward
                (setq meta (class-of existing)))))))
      (when (and existing (not (eq meta (class-of existing))))
        (cond (forward
               (let ((shell (empty-class name meta)))
                 (setf (c-subs shell) (c-subs existing)
                       (raw-wrapper existing) (raw-wrapper shell)
                       (raw-slots existing) (raw-slots shell))))
              (t (change-class existing meta))))
      (let ((class (cond (existing (apply #'reinitialize-instance existing :name name args) existing)
                         (t (apply #'make-instance meta :name name args)))))
        (unless (or existing (c-cpl class)) (%refinalize class))
        (setf (find-class name) class)
        class))))

(defun initialize-class (class args newp)
  "Complete SHARED-INITIALIZE of CLASS after its metaclass's ordinary slots are initialized."
  (when newp
    (with-clos-lock
      (dotimes (i 13) (setf (mop:standard-instance-access class i) nil))
      (setf (c-fast-slots class) (null *slot-overrides*))))
  (let* ((name (getf args ':name (c-name class)))
         (supers (or (getf args ':direct-superclasses (c-supers class))
                     (list (find-class (if (instance-of-p class 'mop:funcallable-standard-class)
                                           'mop:funcallable-standard-object 'standard-object)))))
         (defs (getf args ':direct-slots *unbound*))
         (names (and (not (eq defs *unbound*)) (mapcar (lambda (s) (getf s ':name)) defs))))
    (unless (and (= (length names) (length (remove-duplicates names)))
                 (= (length supers) (length (remove-duplicates supers))))
      (clos-program-error "Duplicate direct slot or superclass of ~S." name))
    (dolist (super supers)
      (unless (or (instance-of-p super 'mop:forward-referenced-class)
                  (mop:validate-superclass class super))
        (error "Invalid superclass ~S for ~S." (c-name super) name)))
    (let ((prepared-slots (and (not (eq defs *unbound*))
                               (mapcar (lambda (s) (%direct-slot class s)) defs)))
          (bad-cpl nil))
      (with-clos-lock
        (when prepared-slots
          (dolist (slot prepared-slots)
            (when (and (eq (s-allocation slot) ':class)
                       (not (instance-of-p class 'condition-class)))
              (let ((old (find (s-name slot) (c-direct-slots class) :key 's-name)))
                (when (and old (eq (s-allocation old) ':class))
                  (setf (s-location slot) (s-location old)))))))
        (let ((slots (if (eq defs *unbound*) (c-direct-slots class) prepared-slots))
              (old-name (c-name class))
              (old-doc (meta-documentation class))
              (old-supers (c-supers class))
              (valid nil))
          (setf (c-name class) name (c-supers class) supers
                (meta-documentation class) (getf args ':documentation (meta-documentation class)))
          (unwind-protect
               (handler-case
                   (progn
                     (dolist (desc (%descendants class)) (standard-cpl desc))
                     (setf valid t))
                 (error (c)
                   (setq bad-cpl c)))
            (unless valid
              (setf (c-name class) old-name
                    (c-supers class) old-supers
                    (meta-documentation class) old-doc)))
          (when valid
            (dolist (super old-supers) (mop:remove-direct-subclass super class))
            (dolist (super (c-supers class)) (mop:add-direct-subclass super class))
            (setf (c-direct-slots class) slots
                  (c-direct-defaults class) (getf args ':direct-default-initargs (c-direct-defaults class)))
            (when *accessor-installer* (funcall *accessor-installer* class)))))
      (when bad-cpl
        (error bad-cpl))
      class)))

(defun set-class-source (class source-file source-position)
  "Record SOURCE-FILE and SOURCE-POSITION on CLASS and its generated accessor
methods, or clear them when SOURCE-FILE is NIL. Return CLASS."
  (with-clos-lock
    (%set-object-source class source-file source-position)
    (dolist (method (c-accessors class) class)
      (%set-object-source method source-file source-position t))))
