(defpackage #:miser-internal/clos/bootstrap
  (:use #:cl #:miser-internal/clos/metaobjects #:miser-internal/clos/storage)
  (:import-from #:miser-internal/kernel/defstruct #:find-layout)
  (:import-from #:miser-internal/kernel/hash-tables #:published)
  (:import-from #:miser-internal/kernel/symbols #:function-defined-p)
  (:import-from #:miser-internal/kernel/early-macros #:source-location-arguments)
  (:import-from #:miser-internal/kernel/primitives #:%cold-string #:%primitive #:%set-documentation #:%set-object-source)
  (:import-from #:miser-ext #:simple-program-error)
  (:local-nicknames (#:mop #:miser-mop) (#:classes #:miser-internal/clos/classes)
                    (#:dispatch #:miser-internal/clos/dispatch) (#:comb #:miser-internal/clos/combination)
                    (#:instances #:miser-internal/clos/instances) (#:syntax #:miser-internal/clos/syntax)
                    (#:struct #:miser-internal/clos/structures) (#:types #:miser-internal/clos/type-hooks)
                    (#:conditions #:miser-internal/clos/conditions) (#:ct #:miser-internal/conditions/types))
  (:documentation "Cold init: construct class shells, install the protocol, then seed its dispatch caches."))

(in-package #:miser-internal/clos/bootstrap)

(defun mop:ensure-class (name &rest args)
  "Define or redefine the class named NAME using canonical AMOP initargs."
  (with-clos-lock
    (let* ((canonical (classes:canonical-class-args args))
           (found (find-class name nil))
           (existing (and found (eq name (class-name found)) found)))
      (apply #'mop:ensure-class-using-class existing name canonical))))

(defun %existing-generic-or-error (name)
  (let ((existing (and (if *booting* (function-defined-p name) (fboundp name))
                       (fdefinition name))))
    (when (and existing (not (instance-of-p existing 'generic-function)))
      (error 'simple-program-error
             :format-control "The existing definition of ~S is not a generic function."
             :format-arguments (list name)))
    existing))

(defun ensure-generic-function (name &rest args)
  "Return the generic function named NAME, creating or reinitializing it as needed."
  ;; ANSI calls this option :DECLARE; the MOP initarg is :DECLARATIONS.
  (when (get-properties args '(:declare))
    (setf args (copy-list args))
    (loop :for tail :on args :by #'cddr
          :when (eq (car tail) ':declare) :do (setf (car tail) ':declarations)))
  (with-clos-lock
    (let ((existing (%existing-generic-or-error name)))
      (cond (*booting* (dispatch:standard-ensure-generic existing name args))
            (t (apply #'mop:ensure-generic-function-using-class existing name args))))))

(defun %kernel-method (gf ll specializers fn &optional extra)
  (dispatch:install-method-entry gf (g-method-class gf) ll (mapcar 'find-class specializers) fn nil extra))

(defmacro kernel-generic (name ll &body methods &environment env)
  (let* ((gf (gensym "GENERIC")) (forms nil)
         (args (source-location-arguments env))
         (order (and (eq (caar methods) ':argument-precedence-order) (cdr (pop methods))))
         ;; The GF accepts initargs from slots as well as methods; its
         ;; rest-only primary must not itself declare every initarg valid.
         (keys (and (eq (caar methods) ':generic-keys) (cons '&key (cdr (pop methods))))))
    (dolist (method methods)
      (let ((args (gensym "ARGUMENTS")) (next (gensym "NEXT")))
        (push `(%kernel-method ,gf ',ll ',(car method)
                 (lambda (,args ,next)
                   (declare (ignore ,next))
                   ,(syntax:method-body-form ll (cdr method) args :share-rest t)))
              forms)))
    `(let ((,gf (ensure-generic-function ',name :lambda-list ',(append ll keys)
                                         ,@(and order `(:argument-precedence-order ',order)))))
       ,@(reverse forms)
       (%set-object-source ,gf ,(first args) ,(second args)))))

(defmacro kernel-readers (&rest specs)
  `(progn
     ,@(mapcar (lambda (spec)
                 (destructuring-bind (name class reader) spec
                   `(kernel-generic ,name (object) ((,class) (,reader object)))))
               specs)))

(classes:bootstrap-classes)

(dolist (name '(+ and append list max min nconc or progn))
  (syntax:define-short name name (not (eq name 'list))))

(kernel-readers
 (class-name class c-name)
 (mop:class-direct-superclasses class c-supers)
 (mop:class-direct-subclasses class c-subs)
 (mop:class-direct-slots class c-direct-slots)
 (mop:class-direct-default-initargs class c-direct-defaults)
 (mop:slot-definition-name mop:slot-definition s-name)
 (mop:slot-definition-initargs mop:slot-definition s-initargs)
 (mop:slot-definition-initform mop:slot-definition s-initform)
 (mop:slot-definition-initfunction mop:slot-definition s-initfunction)
 (mop:slot-definition-type mop:slot-definition s-type)
 (mop:slot-definition-allocation mop:slot-definition s-allocation)
 (mop:slot-definition-readers mop:direct-slot-definition s-readers)
 (mop:slot-definition-writers mop:direct-slot-definition s-writers)
 (mop:slot-definition-location mop:effective-slot-definition s-location)
 (mop:generic-function-name generic-function g-name)
 (mop:generic-function-methods generic-function g-methods)
 (mop:generic-function-lambda-list generic-function g-lambda-list)
 (mop:generic-function-argument-precedence-order generic-function g-order)
 (mop:generic-function-method-class generic-function g-method-class)
 (mop:generic-function-method-combination generic-function g-combination)
 (mop:generic-function-declarations generic-function g-declarations)
 (mop:method-generic-function method m-gf)
 (mop:method-function method m-function)
 (mop:method-specializers method m-specializers)
 (mop:method-lambda-list method m-lambda-list)
 (method-qualifiers method m-qualifiers)
 (mop:accessor-method-slot-definition mop:standard-accessor-method m-slot)
 (mop:specializer-direct-methods mop:specializer direct-methods)
 (mop:eql-specializer-object mop:eql-specializer e-object))

(kernel-generic (setf class-name) (name class)
  ((t class) (with-clos-lock (prog1 (setf (c-name class) name) (next-constructor-epoch)))))
(kernel-generic (setf mop:generic-function-name) (name gf)
  ((t generic-function) (with-clos-lock (setf (g-name gf) name))))
(defun %require-finalized (class)
  (unless (class-ready-p class)
    (unless (with-clos-lock (not (null (%c-cpl class))))
      (error "Class ~S is not finalized." (let ((n (c-name class)))
                                             (if (eq n *unbound*) nil n)))))
  class)

(kernel-generic mop:class-default-initargs (class)
  ((class) (c-defaults (%require-finalized class))))
(kernel-generic mop:class-precedence-list (class)
  ((class) (%c-cpl (%require-finalized class))))
(kernel-generic mop:class-slots (class)
  ((class) (wrapper-slots (c-wrapper (%require-finalized class)))))
(kernel-generic mop:class-finalized-p (class)
  ((class)
   (and (%c-cpl class)
        (or (class-ready-p class)
            (with-clos-lock (not (null (%c-cpl class))))))))

(defun %builtin-prototype (class)
  ;; A numeric or sequence method must be able to use its ordinary
  ;; operations on the exemplar, not a standard instance with a forged class.
  (let ((name (c-name class)))
    (case name
      ((t symbol) t) ((null list sequence) nil) ((cons) (list nil))
      ((number integer real rational) 0) ((ratio) 1/2) ((complex) (complex 0 1))
      ((float single-float) 0.0f0) ((double-float) 0.0d0) ((character) #\Space)
      ((function compiled-function) #'identity) ((vector array) #()) ((string) "")
      ((bit-vector) (make-array 0 :element-type 'bit))
      ((hash-table) (make-hash-table)) ((package) (find-package '#:common-lisp))
      ((pathname) (make-pathname)) ((logical-pathname) (make-pathname :host "SYS"))
      ((random-state) (make-random-state)) ((readtable) (copy-readtable nil))
      ((stream string-stream) (make-string-input-stream ""))
      ((synonym-stream) (make-synonym-stream '*terminal-io*))
      ((broadcast-stream) (make-broadcast-stream))
      ((concatenated-stream) (make-concatenated-stream))
      ((two-way-stream)
       (make-two-way-stream (make-string-input-stream "") (make-broadcast-stream)))
      ((echo-stream)
       (make-echo-stream (make-string-input-stream "") (make-broadcast-stream)))
      ;; A closed, unbacked structure avoids leaking an OS descriptor.
      ((file-stream restart) (struct:allocate-structure-instance class))
      ((miser-ext:weak-pointer) (miser-ext:make-weak-pointer nil))
      ((miser-ext:weak-vector) (miser-ext:make-weak-vector 0))
      (otherwise
       (cond ((and (symbolp name) (find-layout name))
              (struct:allocate-structure-instance class))
             (t (error "No built-in prototype registered for ~S." name)))))))

(defun %ensure-prototype (class maker)
  (let ((cached (published (c-prototype class))))
    (cond ((eq cached *unbound*) nil)
          (cached cached)
          (t (with-clos-lock
               (let ((cached (c-prototype class)))
                 (cond ((eq cached *unbound*) nil)
                       (cached cached)
                       (t (let ((val (funcall maker class)))
                            (%primitive 'miser-internal/kernel/primitives::memory-barrier)
                            (setf (c-prototype class) (or val *unbound*))
                            val)))))))))

(defun %allocate-condition-prototype (class)
  (ct:allocate-condition (ct:find-condition-class class t)))

(kernel-generic mop:class-prototype (class)
  ((class) (%require-finalized class) (%ensure-prototype class #'allocate-raw))
  ((built-in-class) (%ensure-prototype class #'%builtin-prototype))
  ((structure-class) (%ensure-prototype class #'struct:allocate-structure-instance))
  ((classes:condition-class) (%ensure-prototype class #'%allocate-condition-prototype)))
(kernel-generic mop:compute-class-precedence-list (class)
  ((class) (classes:standard-cpl class)))
(kernel-generic mop:compute-slots (class)
  ((class) (classes:effective-slots class)))
(kernel-generic mop:compute-effective-slot-definition (class name direct-slots)
  ((class t t) (classes:effective-slot class name direct-slots)))
(kernel-generic mop:compute-default-initargs (class)
  ((class) (classes:effective-defaults class)))
(kernel-generic mop:finalize-inheritance (class)
  ((class) (classes:finalize-class class))
  ((mop:forward-referenced-class) (error "Unresolved superclass ~S." (c-name class))))
(kernel-generic mop:ensure-class-using-class (existing name &rest args)
  (:generic-keys direct-default-initargs direct-slots direct-superclasses ((:name class-name)) metaclass
                 &allow-other-keys)
  ((null t) (classes:ensure-class-definition existing name args))
  ((class t) (classes:ensure-class-definition existing name args)))
(kernel-generic mop:validate-superclass (class superclass)
  ((class class)
   (let ((a (class-of class)) (b (class-of superclass))
         (standard (find-class 'standard-class)) (callable (find-class 'mop:funcallable-standard-class)))
     (or (eq a b) (eq superclass (find-class t))
         (and (eq a standard) (eq b callable)) (and (eq a callable) (eq b standard))))))
(kernel-generic mop:add-direct-subclass (class subclass)
  ((class class)
   (with-clos-lock
     (%primitive 'miser-internal/kernel/primitives::memory-barrier)
     (pushnew subclass (c-subs class)))
   nil))
(kernel-generic mop:remove-direct-subclass (class subclass)
  ((class class) (with-clos-lock (setf (c-subs class) (remove subclass (c-subs class)))) nil))
(kernel-generic mop:direct-slot-definition-class (class &rest args)
  ((class) (declare (ignore class args)) (find-class 'mop:standard-direct-slot-definition)))
(kernel-generic mop:effective-slot-definition-class (class &rest args)
  ((class) (declare (ignore class args)) (find-class 'mop:standard-effective-slot-definition)))
(kernel-generic mop:reader-method-class (class slot &rest args)
  ((class mop:direct-slot-definition)
   (declare (ignore class slot args)) (find-class 'mop:standard-reader-method)))
(kernel-generic mop:writer-method-class (class slot &rest args)
  ((class mop:direct-slot-definition)
   (declare (ignore class slot args)) (find-class 'mop:standard-writer-method)))

(kernel-generic mop:ensure-generic-function-using-class (existing name &rest args)
  (:generic-keys argument-precedence-order declarations documentation generic-function-class lambda-list
                 method-class method-combination ((:name function-name)) &allow-other-keys)
  ((null t) (dispatch:standard-ensure-generic existing name args))
  ((generic-function t) (dispatch:standard-ensure-generic existing name args)))
(kernel-generic mop:compute-discriminating-function (gf)
  ((generic-function) (dispatch:discriminator gf)))
(kernel-generic compute-applicable-methods (gf args)
  ((generic-function t) (dispatch:applicable gf args)))
(kernel-generic mop:compute-applicable-methods-using-classes (gf classes)
  ((generic-function t) (dispatch:applicable-classes gf classes)))
(kernel-generic mop:compute-effective-method (gf combination methods)
  ((generic-function method-combination t) (comb:effective-form gf combination methods)))
(kernel-generic mop:compute-effective-method-function (gf form options)
  ((generic-function t t) (dispatch:effective-method-function gf form options)))
(kernel-generic mop:find-method-combination (gf name options)
  ((generic-function t t) (comb:combination-for gf name options)))
(kernel-generic mop:make-method-lambda (gf method expression environment)
  ((generic-function method t t) (syntax:standard-method-lambda gf method expression environment)))
(kernel-generic add-method (gf method)
  ((generic-function method) (dispatch:standard-add gf method)))
(kernel-generic remove-method (gf method)
  ((generic-function method) (dispatch:standard-remove gf method)))
(kernel-generic find-method (gf qualifiers specializers &optional (errorp t))
  ((generic-function t t) (dispatch:standard-find-method gf qualifiers specializers errorp)))
(kernel-generic function-keywords (method)
  ((method) (dispatch:method-keys (m-lambda-list method))))
(kernel-generic mop:add-direct-method (specializer method)
  ((mop:specializer method)
   (with-clos-lock
     (%primitive 'miser-internal/kernel/primitives::memory-barrier)
     (pushnew method (direct-methods specializer)))
   nil))
(kernel-generic mop:remove-direct-method (specializer method)
  ((mop:specializer method)
   (with-clos-lock (setf (direct-methods specializer) (remove method (direct-methods specializer)))) nil))
(kernel-generic mop:specializer-direct-generic-functions (specializer)
  ((mop:specializer) (remove-duplicates (mapcar 'm-gf (published (direct-methods specializer))))))

(defvar *dependents* nil)
(kernel-generic mop:add-dependent (object dependent)
  ((mop:metaobject t)
   (with-clos-lock
     (let ((entry (assoc object *dependents*)))
       (cond (entry (pushnew dependent (cdr entry)))
             (t (push (list object dependent) *dependents*)))))
   nil))
(kernel-generic mop:remove-dependent (object dependent)
  ((mop:metaobject t)
   (with-clos-lock
     (let ((entry (assoc object *dependents*)))
       (when entry
         (setf (cdr entry) (remove dependent (cdr entry)))
         (unless (cdr entry) (setf *dependents* (remove entry *dependents*))))))
   nil))
(kernel-generic mop:map-dependents (object function)
  ((mop:metaobject t)
   (dolist (d (with-clos-lock (copy-list (cdr (assoc object *dependents*)))))
     (funcall function d))
   nil))
(kernel-generic mop:update-dependent (object dependent &rest initargs))

(defun invalid-method-error (method control &rest arguments)
  "Signal a method combination error referring to METHOD."
  (error "Invalid method with qualifiers ~S: ~A" (m-qualifiers method)
         (apply #'format nil control arguments)))

(defun method-combination-error (control &rest arguments)
  "Signal an error while computing an effective method."
  (apply #'error control arguments))
(kernel-generic no-applicable-method (gf &rest args)
  ((t) (declare (ignore args)) (error "No applicable method on ~S." (g-name gf))))
(kernel-generic no-next-method (gf method &rest args)
  ((t t) (declare (ignore method args)) (error "No next method on ~S." (g-name gf))))

(defun %documented-definition (name type)
  (cond ((and (eq type 'type) (symbolp name)) (find-class name nil))
        ((and (eq type 'function) (or (symbolp name) (consp name)) (function-defined-p name))
         (let ((fn (fdefinition name)))
           (and (instance-kind fn) (instance-of-p fn 'generic-function) fn)))))

;; Preserve the early functions themselves, not calls through their cells:
;; calls through those cells must dispatch on the new generic functions.
(let ((reader (fdefinition 'documentation))
      (writer (fdefinition '(setf documentation))))
  (fmakunbound 'documentation)
  (fmakunbound '(setf documentation))
  (kernel-generic documentation (object type)
    (:argument-precedence-order type object)
    ((mop:metaobject t) (declare (ignore type)) (meta-documentation object))
    ((t t) (let ((target (%documented-definition object type)))
             ;; A structure's class, or a generic function that replaced a
             ;; documented function, may have no documentation of its own.
             (or (and target (meta-documentation target)) (funcall reader object type)))))
  (kernel-generic (setf documentation) (value object type)
    (:argument-precedence-order type object value)
    ((t mop:metaobject t) (declare (ignore type)) (setf (meta-documentation object) value))
    ((t t t) (let ((target (%documented-definition object type)))
               (if target (setf (meta-documentation target) value) (funcall writer value object type))))))

(defun %class-load-form (class environment)
  (let ((name (class-name class)))
    (unless (and (symbolp name) (eq class (find-class name nil environment)))
      (error "~S has no proper class name." class))
    `(find-class ',name)))

(defun %standard-slot-load-forms (object names suppliedp environment)
  (let ((wrapper (current-wrapper object)) (stores nil))
    (dolist (slot (wrapper-slots wrapper))
      (let ((name (s-name slot)))
        (when (if suppliedp (member name names) (eq (s-allocation slot) ':instance))
          (push (if (slot-boundp object name)
                    `(setf (slot-value ',object ',name) ',(slot-value object name))
                    `(slot-makunbound ',object ',name))
                stores))))
    (values `(allocate-instance ,(%class-load-form (wrapper-class wrapper) environment))
            `(progn ,@(nreverse stores)))))

;; MAKE-LOAD-FORM-SAVING-SLOTS remains a function. Its kernel implementation
;; already uses ALLOCATE-STRUCTURE and the native slot indices for DEFSTRUCT.
(let ((structure-forms (fdefinition 'make-load-form-saving-slots)))
  (setf (fdefinition 'make-load-form-saving-slots)
        (lambda (object &rest keys &key (slot-names nil suppliedp) environment)
          (cond ((instance-kind object)
                 (%standard-slot-load-forms object slot-names suppliedp environment))
                (t (apply structure-forms object keys))))))

(let ((kernel-forms (fdefinition 'make-load-form)))
  (fmakunbound 'make-load-form)
  (kernel-generic make-load-form (object &optional environment)
    ((class) (%class-load-form object environment))
    ((standard-object) (declare (ignore environment)) (error "~S has no load form." object))
    ((condition) (declare (ignore environment)) (error "~S has no load form." object))
    ((structure-object) (funcall kernel-forms object environment))
    ((hash-table) (funcall kernel-forms object environment))))

(kernel-generic mop:slot-value-using-class (class instance slot)
  ((standard-class standard-object mop:effective-slot-definition) (instances:read-slot class instance slot))
  ((classes:condition-class condition mop:effective-slot-definition)
   (let ((name (s-name slot)))
     (if (ct:condition-slot-boundp instance name) (ct:condition-slot-value instance name)
         (slot-unbound class instance name))))
  ((structure-class structure-object mop:effective-slot-definition) (instances:read-slot class instance slot)))
(kernel-generic (setf mop:slot-value-using-class) (value class instance slot)
  ((t standard-class standard-object mop:effective-slot-definition) (instances:write-slot value class instance slot))
  ((t classes:condition-class condition mop:effective-slot-definition)
   (declare (ignore class)) (setf (ct:condition-slot-value instance (s-name slot)) value))
  ((t structure-class structure-object mop:effective-slot-definition) (instances:write-slot value class instance slot)))
(kernel-generic mop:slot-boundp-using-class (class instance slot)
  ((standard-class standard-object mop:effective-slot-definition) (instances:bound-slot-p class instance slot))
  ((classes:condition-class condition mop:effective-slot-definition)
   (declare (ignore class)) (ct:condition-slot-boundp instance (s-name slot)))
  ((structure-class structure-object mop:effective-slot-definition) (instances:bound-slot-p class instance slot)))
(kernel-generic mop:slot-makunbound-using-class (class instance slot)
  ((standard-class standard-object mop:effective-slot-definition) (instances:unbind-slot class instance slot))
  ((classes:condition-class condition mop:effective-slot-definition)
   (declare (ignore class)) (ct:condition-slot-makunbound instance (s-name slot)))
  ((structure-class structure-object mop:effective-slot-definition) (instances:unbind-slot class instance slot)))
(kernel-generic slot-missing (class instance name operation &optional value)
  ((t t t t) (declare (ignore instance value))
   (error "No slot ~S in ~S for ~S." name (c-name class) operation)))
(kernel-generic slot-unbound (class instance name)
  ((t t t) (declare (ignore class)) (error 'unbound-slot :instance instance :name name)))

(kernel-generic allocate-instance (class &rest args)
  (:generic-keys &allow-other-keys)
  ((standard-class) (declare (ignore args)) (allocate-raw class))
  ((structure-class) (declare (ignore args)) (struct:allocate-structure-instance class)))
(kernel-generic make-instance (class &rest args)
  (:generic-keys &allow-other-keys)
  ((symbol) (apply #'make-instance (find-class class) args))
  ;; Not required by the standard, but programs rely on it: Coalton makes its
  ;; exceptions this way.
  ((classes:condition-class) (apply #'make-condition (class-name class) args))
  ((standard-class) (instances:make-standard class args)))
(kernel-generic initialize-instance (object &rest args)
  (:generic-keys &allow-other-keys)
  ((standard-object) (apply #'shared-initialize object t args)))
(kernel-generic reinitialize-instance (object &rest args)
  (:generic-keys &allow-other-keys)
  ((standard-object)
   (instances:check-operator-initargs 'reinitialize-instance (class-of object) args object)
   (apply #'shared-initialize object nil args)))
(kernel-generic shared-initialize (object names &rest args)
  (:generic-keys &allow-other-keys)
  ((standard-object t) (instances:shared-init object names args)))

;; Remember the kernel primaries before adding the metaobject initializers.
(setf *constructor-generics*
      (mapcar (lambda (gf) (list* gf (callable-function gf) (g-name gf) (g-methods gf)))
              (list #'make-instance #'allocate-instance #'initialize-instance
                    #'shared-initialize #'mop:class-prototype)))

(kernel-generic change-class (object class &rest args)
  (:generic-keys &allow-other-keys)
  ((standard-object symbol) (apply #'change-class object (find-class class) args))
  ((standard-object standard-class) (instances:change-standard object class args)))
(kernel-generic update-instance-for-different-class (previous current &rest args)
  (:generic-keys &allow-other-keys)
  ((standard-object standard-object) (instances:different-init previous current args)))
(kernel-generic update-instance-for-redefined-class (object added discarded plist &rest args)
  (:generic-keys &allow-other-keys)
  ((standard-object t t t)
   (instances:check-initargs (class-of object) args
      (list (list 'update-instance-for-redefined-class object added discarded plist)
            (list 'shared-initialize object added)))
   (apply #'shared-initialize object added args)))
(kernel-generic make-instances-obsolete (class)
  ((symbol) (make-instances-obsolete (find-class class)) class)
  ((standard-class) (classes:obsolete-class class)))

(defun %print-instance (object stream)
  (when *print-readably* (error 'print-not-readable :object object))
  (write-string "#<" stream)
  (princ (c-name (class-of object)) stream)
  (write-char #\> stream)
  object)

(kernel-generic print-object (object stream)
  ((condition t) (ct:print-condition object stream))
  ((structure-object t)
   (miser-internal/kernel/printer:output-structure-default object stream)
   object)
  ((standard-object t) (%print-instance object stream))
  ((t t)
   ;; The kernel prints built-ins directly, but would send a native instance
   ;; whose class inherits directly from T right back to this method.
   (if (instance-kind object)
       (%print-instance object stream)
       #+miser-no-pretty-printer (write object :stream stream :pretty nil)
       #-miser-no-pretty-printer (miser-internal/pprint/pprint:%plain-write stream object))))

;; Only dispatch on STRUCTURE-OBJECTs. Built-ins made by DEFSTRUCT, such as
;; READTABLE, would otherwise reenter the kernel printer via the T method.
(defun %print-structure (structure stream)
  (if (typep structure 'structure-object)
      (print-object structure stream)
      (miser-internal/kernel/printer:output-structure-default structure stream)))
(setq miser-internal/kernel/printer:*structure-printer-function* '%print-structure)
#-miser-no-development-tools
(kernel-generic describe-object (object stream)
  ((standard-object t)
   (format stream "~&~S~%" object)
   (dolist (s (wrapper-slots (current-wrapper object)))
     (format stream "~&  ~S: " (s-name s))
     (cond ((slot-boundp object (s-name s)) (prin1 (slot-value object (s-name s)) stream))
           (t (write-string "<unbound>" stream))))
   (values)))

;; These methods must accept the AMOP initargs before there is a working
;; MAKE-INSTANCE with which DEFMETHOD can construct its own method objects.
(defmacro kernel-initializer (class keywords &body body)
  `(%kernel-method (fdefinition 'shared-initialize)
     '(object names &rest args &key ,@keywords) '(,class t)
     (lambda (all next self context)
       (declare (ignore self))
       (let ((object (car all)) (names (second all)) (args (cddr all)))
         (declare (ignorable names))
         (comb:invoke-method (car next) all (cdr next) context)
         ,@body
         object))
     '(:contextual-function t)))

(kernel-initializer mop:slot-definition
    (name type allocation initargs initform initfunction location documentation readers writers)
  (classes:initialize-slot object args)
  (when (instance-of-p object 'mop:direct-slot-definition)
    (setf (s-readers object) (getf args ':readers) (s-writers object) (getf args ':writers))))
(kernel-initializer method (function contextual-function specializers qualifiers lambda-list slot-definition documentation)
  (unless (eq names t) (error "Method metaobjects cannot be reinitialized."))
  (dispatch:initialize-method object args))
(kernel-initializer class (name direct-slots direct-default-initargs direct-superclasses documentation)
  (classes:initialize-class object args (eq names t)))
(kernel-initializer generic-function
    (name lambda-list argument-precedence-order method-class method-combination declarations documentation)
  (dispatch:initialize-generic object args (eq names t)))

(dolist (gf dispatch:*boot-generics*) (dispatch:warm-dispatch gf))
(setf dispatch:*boot-generics* nil
      classes:*accessor-installer* #'dispatch:accessor-methods
      *structure-lookup* #'struct:structure-class-for
      *booting* nil)
(defmethod mop:compute-discriminating-function :around ((gf (eql #'mop:make-method-lambda)))
  (syntax:method-lambda-protocol (call-next-method)))
(defmethod mop:compute-slots :around ((class class))
  (classes:assign-slot-locations class (call-next-method)))
(defmethod reinitialize-instance :around ((class class) &rest args)
  (with-clos-lock
    (multiple-value-prog1 (call-next-method)
      (classes:obsolete-class class)
      (notify-dependents class args))))
(conditions:install)
(types:install)

;;;; Documentation of the metaobject protocol

(defmacro %document-metaobjects (kind &rest entries)
  "Document the classes, if KIND is CLASS, or else the generic functions named by
ENTRIES, each (name docstring), keeping each docstring in the cold section."
  `(progn
     ,@(mapcar (lambda (entry)
                 `(setf (meta-documentation ,(cond ((eq kind 'class) `(find-class ',(first entry)))
                                                   (t `(fdefinition ',(first entry)))))
                        (%cold-string ,(second entry))))
               entries)))

(%document-metaobjects class
  (standard-object "The superclass of the instances of the classes that DEFCLASS defines.")
  (mop:metaobject "The superclass of classes, generic functions, methods, method
combinations, slot definitions, and EQL specializers.")
  (mop:specializer "The class of what a method can specialize a parameter on: a class or
an EQL specializer.")
  (class "The class of classes.")
  (standard-class "The class of the classes that DEFCLASS defines by default.")
  (built-in-class "The class of the classes of objects that Miser builds in, such as numbers,
conses, and symbols, of which MAKE-INSTANCE cannot make instances.")
  (mop:forward-referenced-class "The class of a class that has been named as a superclass
before it was defined, until it is.")
  (mop:funcallable-standard-class "The class of the classes whose instances can be called as
functions, such as generic functions.")
  (mop:funcallable-standard-object "The superclass of the instances that can be called as
functions, which run the function that SET-FUNCALLABLE-INSTANCE-FUNCTION gives
them.")
  (generic-function "The class of generic functions, which choose the methods to run by
the classes or identities of their arguments.")
  (standard-generic-function "The class of the generic functions that DEFGENERIC and
DEFMETHOD define by default.")
  (method "The class of methods.")
  (standard-method "The class of the methods that DEFMETHOD defines by default.")
  (mop:standard-accessor-method "The class of the methods that read or write a slot, which
DEFCLASS makes for the slot's :READER, :WRITER, and :ACCESSOR options.")
  (mop:standard-reader-method "The class of the methods that read a slot.")
  (mop:standard-writer-method "The class of the methods that write a slot.")
  (method-combination "The class of method combinations, which combine the applicable
methods of a generic function into an effective method.")
  (mop:eql-specializer "The class of the specializers (eql object), which
INTERN-EQL-SPECIALIZER makes.")
  (mop:slot-definition "The class of slot definitions, which describe the slots of a class.")
  (mop:direct-slot-definition "The class of the slot definitions that the definition of a
class gives.")
  (mop:effective-slot-definition "The class of the slot definitions that a class computes from
the direct slot definitions of the classes of its precedence list.")
  (mop:standard-slot-definition "The class of the slot definitions of standard classes.")
  (mop:standard-direct-slot-definition "The class of the direct slot definitions of standard
classes.")
  (mop:standard-effective-slot-definition "The class of the effective slot definitions of
standard classes."))

(%document-metaobjects function
  (mop:class-direct-superclasses "Return the direct superclasses of OBJECT, a class, in the
order that its definition gave them.")
  (mop:class-direct-subclasses "Return the classes of which OBJECT, a class, is a direct
superclass.")
  (mop:class-direct-slots "Return the direct slot definitions of OBJECT, a class.")
  (mop:class-direct-default-initargs "Return the default initargs that the definition of
OBJECT, a class, gave.")
  (mop:class-default-initargs "Return the default initargs of CLASS, a finalized class: its
own and those it inherits.")
  (mop:class-precedence-list "Return the class precedence list of CLASS, a finalized class:
CLASS and its superclasses, most specific first.")
  (mop:class-slots "Return the effective slot definitions of CLASS, a finalized class.")
  (mop:class-finalized-p "True if CLASS is finalized, so that its precedence list, slots,
and default initargs are known.")
  (mop:class-prototype "Return a prototype of CLASS, a finalized class: an instance whose
slots may be unbound, on which methods can be selected.")
  (mop:compute-class-precedence-list "Return the class precedence list of CLASS, computed
from its direct superclasses and theirs.")
  (mop:compute-slots "Return the effective slot definitions of CLASS, computed from the
direct slots of the classes of its precedence list.")
  (mop:compute-effective-slot-definition "Return the effective slot definition of the slot
NAME of CLASS, computed from DIRECT-SLOTS, the direct slot definitions of that
name in the classes of its precedence list, most specific first.")
  (mop:compute-default-initargs "Return the default initargs of CLASS, computed from the
direct default initargs of the classes of its precedence list.")
  (mop:finalize-inheritance "Finalize CLASS: compute its precedence list, slots, and default
initargs. A forward-referenced class cannot be finalized.")
  (mop:ensure-class-using-class "Define the class NAME, or redefine EXISTING, the class of that
name, if it is not NIL, with the initargs ARGS, as DEFCLASS and ENSURE-CLASS do,
and return the class.")
  (mop:validate-superclass "True if CLASS may have SUPERCLASS as a direct superclass: if
their classes are the same or one is STANDARD-CLASS and the other
FUNCALLABLE-STANDARD-CLASS, or if SUPERCLASS is the class T.")
  (mop:add-direct-subclass "Record that SUBCLASS is a direct subclass of CLASS.")
  (mop:remove-direct-subclass "Record that SUBCLASS is no longer a direct subclass of CLASS.")
  (mop:direct-slot-definition-class "Return the class of a direct slot definition of CLASS
with the initargs ARGS, by default STANDARD-DIRECT-SLOT-DEFINITION.")
  (mop:effective-slot-definition-class "Return the class of an effective slot definition of
CLASS with the initargs ARGS, by default STANDARD-EFFECTIVE-SLOT-DEFINITION.")
  (mop:reader-method-class "Return the class of a reader method of SLOT, a direct slot
definition of CLASS, with the initargs ARGS, by default STANDARD-READER-METHOD.")
  (mop:writer-method-class "Return the class of a writer method of SLOT, a direct slot
definition of CLASS, with the initargs ARGS, by default STANDARD-WRITER-METHOD.")
  (mop:slot-definition-name "Return the name of OBJECT, a slot definition.")
  (mop:slot-definition-initargs "Return the initargs of OBJECT, a slot definition.")
  (mop:slot-definition-initform "Return the initform of OBJECT, a slot definition, which
has one only if its initfunction is not NIL.")
  (mop:slot-definition-initfunction "Return the function of no arguments that computes the
initial value of OBJECT, a slot definition, or NIL if it has no initform.")
  (mop:slot-definition-type "Return the type of the values of OBJECT, a slot definition.")
  (mop:slot-definition-allocation "Return the allocation of OBJECT, a slot definition:
:INSTANCE or :CLASS.")
  (mop:slot-definition-readers "Return the names of the readers of OBJECT, a direct slot
definition.")
  (mop:slot-definition-writers "Return the names of the writers of OBJECT, a direct slot
definition.")
  (mop:slot-definition-location "Return the index of the slot of OBJECT, an effective slot
definition of the :INSTANCE allocation, in the instances of its class.")
  (mop:slot-value-using-class "Return the value of the slot of INSTANCE, an instance of
CLASS, that SLOT, an effective slot definition, describes.")
  (mop:slot-boundp-using-class "True if the slot of INSTANCE, an instance of CLASS, that
SLOT, an effective slot definition, describes has a value.")
  (mop:slot-makunbound-using-class "Make the slot of INSTANCE, an instance of CLASS, that
SLOT, an effective slot definition, describes unbound.")
  (mop:generic-function-name "Return the name of OBJECT, a generic function.")
  (mop:generic-function-methods "Return the methods of OBJECT, a generic function.")
  (mop:generic-function-lambda-list "Return the lambda list of OBJECT, a generic function.")
  (mop:generic-function-argument-precedence-order "Return the required parameters of OBJECT,
a generic function, in the order in which they select its methods.")
  (mop:generic-function-method-class "Return the class of the methods that DEFMETHOD makes
for OBJECT, a generic function.")
  (mop:generic-function-method-combination "Return the method combination of OBJECT, a
generic function.")
  (mop:generic-function-declarations "Return the declarations that the definition of
OBJECT, a generic function, gave.")
  (mop:ensure-generic-function-using-class "Define the generic function NAME, or redefine
EXISTING, the generic function of that name, if it is not NIL, with the initargs
ARGS, as DEFGENERIC and ENSURE-GENERIC-FUNCTION do, and return it.")
  (mop:compute-discriminating-function "Return the function that GF runs when it is called,
which selects its applicable methods and runs their effective method.")
  (mop:compute-applicable-methods-using-classes "Return the methods of GF that are applicable
to arguments of the classes CLASSES, most specific first, and true; or a second
value of NIL if an EQL specializer makes that depend on the arguments
themselves.")
  (mop:compute-effective-method "Return the effective method form that COMBINATION, the
method combination of GF, makes of METHODS, its applicable methods, most
specific first, and as a second value its options.")
  (mop:compute-effective-method-function "Return a function of the arguments of GF that runs
FORM, an effective method form, with OPTIONS, the options that
COMPUTE-EFFECTIVE-METHOD returned with it.")
  (mop:find-method-combination "Return the method combination NAME with the options OPTIONS
for GF.")
  (mop:make-method-lambda "Return the lambda expression of the function of a method like
METHOD, a prototype method of GF, from EXPRESSION, the lambda expression of the
method's body, in ENVIRONMENT. The function takes a list of the arguments and a
list of the next methods.")
  (mop:method-generic-function "Return the generic function of OBJECT, a method, or NIL.")
  (mop:method-function "Return the function of OBJECT, a method, which takes a list of the
arguments and a list of the next methods.")
  (mop:method-specializers "Return the specializers of OBJECT, a method: a class or an EQL
specializer for each required parameter.")
  (mop:method-lambda-list "Return the lambda list of OBJECT, a method, without its
specializers.")
  (mop:accessor-method-slot-definition "Return the direct slot definition that OBJECT, a
reader or writer method, accesses.")
  (mop:specializer-direct-methods "Return the methods that specialize a parameter on OBJECT, a
specializer.")
  (mop:specializer-direct-generic-functions "Return the generic functions that have methods
that specialize a parameter on SPECIALIZER.")
  (mop:eql-specializer-object "Return the object of OBJECT, an EQL specializer.")
  (mop:add-direct-method "Record that METHOD specializes a parameter on SPECIALIZER.")
  (mop:remove-direct-method "Record that METHOD no longer specializes a parameter on
SPECIALIZER.")
  (mop:add-dependent "Add DEPENDENT to the dependents of OBJECT, a class or a generic
function, which UPDATE-DEPENDENT tells of each change to OBJECT.")
  (mop:remove-dependent "Remove DEPENDENT from the dependents of OBJECT, a class or a
generic function.")
  (mop:map-dependents "Call FUNCTION with each dependent of OBJECT, a class or a generic
function.")
  (mop:update-dependent "Tell DEPENDENT, a dependent of OBJECT, a class or a generic
function, of a change to OBJECT that INITARGS describe: the initargs that
reinitialized it, or (ADD-METHOD method) or (REMOVE-METHOD method). It has no
methods of its own; those of a dependent's class respond to the change."))

(%set-documentation 'mop:warn-on-defmethod-without-generic-function 'variable
                    (%cold-string "A symbol macro, NIL by default, which DEFMETHOD expands in its
environment: if it is true, DEFMETHOD warns when it defines the generic function
of its method too. Bind it with SYMBOL-MACROLET."))