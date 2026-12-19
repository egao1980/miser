(defpackage #:miser-internal/clos/storage
  (:use #:cl #:miser-internal/kernel/widetags)
  (:local-nicknames (#:prim #:miser-internal/kernel/primitives) (#:st #:miser-internal/kernel/defstruct)
                    (#:mop #:miser-mop))
  (:export #:instance-kind #:raw-instance #:raw-wrapper #:raw-slots #:wrapper-of #:fixnum-wrapper
           #:*built-in-wrappers* #:note-built-in-wrapper #:forget-built-in-wrappers #:allocate-slots
           #:storage-class-name #:replace-wrapper #:replace-slots #:callable-function #:copy-callable-function
           #:*constructor-generics* #:*constructor-epoch* #:constructor-bindings-p)
  (:documentation "The CLOS boundary with the VM. No dispatch or class lookup here."))

(in-package #:miser-internal/clos/storage)

(defun instance-kind (object)
  "Return :STANDARD or :FUNCALLABLE for a native CLOS instance, otherwise NIL."
  (case (prim:%type-code object)
    ((#.+widetag-standard-instance+) ':standard)
    ((#.+widetag-funcallable-instance+) ':funcallable)
    (otherwise nil)))

(defun %callable-storage-p (instance)
  (case (instance-kind instance)
    ((:standard) nil)
    ((:funcallable) t)
    (otherwise (error 'type-error :datum instance :expected-type 'standard-object))))

(defvar *built-in-wrappers* (make-array 256 :initial-element nil)
  "The wrappers of the classes of objects without one of their own, by type code,
with NIL under 0, since its type code is that of symbols.")

(declaim (inline fixnum-wrapper))
(defun fixnum-wrapper ()
  "The built-in wrapper for a known fixnum, or NIL before its first miss."
  (svref *built-in-wrappers* +type-code-fixnum+))

(declaim (inline wrapper-of))
(defun wrapper-of (object)
  "Return the wrapper that OBJECT's storage implies, without checking it: an
instance's own, or one CLOS keeps in a structure's layout or for a type code."
  (let ((code (prim:%type-code object)))
    (case code
      ((#.+widetag-standard-instance+) (prim:%object-ref object ':standard-instance ':wrapper))
      ((#.+widetag-structure-instance+)
       (st:layout-wrapper (prim:%object-ref object ':structure-instance ':layout)))
      ((#.+widetag-funcallable-instance+) (prim:%object-ref object ':funcallable-instance ':wrapper))
      ((#.+widetag-array-header+) nil)
      (otherwise (svref *built-in-wrappers* (if object code 0))))))

(defun note-built-in-wrapper (object wrapper)
  "Record WRAPPER for the objects whose type code is that of OBJECT, a built-in object."
  (let ((code (prim:%type-code object)))
    (unless (eql code +widetag-array-header+)
      (prim:%primitive 'memory-barrier)
      (setf (svref *built-in-wrappers* (if object code 0)) wrapper))))

(defun forget-built-in-wrappers ()
  "Forget the wrappers that NOTE-BUILT-IN-WRAPPER recorded, which CLASS-OF
records again as it needs them."
  (fill *built-in-wrappers* nil))

(defun raw-wrapper (instance)
  "Read INSTANCE's wrapper without checking it for obsolescence."
  (if (%callable-storage-p instance)
      (prim:%object-ref instance ':funcallable-instance ':wrapper)
      (prim:%object-ref instance ':standard-instance ':wrapper)))

(defun replace-wrapper (instance value)
  "Replace the native wrapper pointer of INSTANCE."
  (prim:%primitive 'memory-barrier)
  (cond ((%callable-storage-p instance) (prim:%object-set instance ':funcallable-instance ':wrapper value))
        (t (prim:%object-set instance ':standard-instance ':wrapper value))))

;;; Inline only where a caller declares it so: cached slot accesses.
(declaim (inline raw-slots))
(defun raw-slots (instance)
  "Read INSTANCE's slot vector without entering the slot access protocol."
  (case (prim:%type-code instance)
    ((#.+widetag-standard-instance+) (prim:%object-ref instance ':standard-instance ':slots))
    ((#.+widetag-funcallable-instance+) (prim:%object-ref instance ':funcallable-instance ':slots))
    (otherwise (%callable-storage-p instance))))
(declaim (notinline raw-slots))

(defun replace-slots (instance value)
  "Replace the native slot-vector pointer of INSTANCE."
  (cond ((%callable-storage-p instance) (prim:%object-set instance ':funcallable-instance ':slots value))
        (t (prim:%object-set instance ':standard-instance ':slots value))))

(declaim (inline allocate-slots raw-instance))
(defun allocate-slots (size unbound)
  "Allocate a simple vector of SIZE slots, each holding UNBOUND."
  (prim:%primitive 'fill-vector (prim:%allocate-vector ':simple-vector size) unbound 0 size))

(defun raw-instance (wrapper slots callable)
  "Allocate a native instance with WRAPPER and SLOTS, optionally funcallable."
  (cond (callable
         (let ((object (prim:%allocate ':funcallable-instance 0)))
           (prim:%object-set object ':funcallable-instance ':wrapper wrapper)
           (prim:%object-set object ':funcallable-instance ':slots slots)
           object))
        (t
         (let ((object (prim:%allocate ':standard-instance 0)))
           (prim:%object-set object ':standard-instance ':wrapper wrapper)
           (prim:%object-set object ':standard-instance ':slots slots)
           object))))

(declaim (notinline allocate-slots raw-instance))

(defun %require-callable-instance (instance)
  (unless (eq (instance-kind instance) ':funcallable)
    (error 'type-error :datum instance :expected-type 'mop:funcallable-standard-object))
  instance)

(defvar *constructor-generics* nil
  "The calls a constructor can bypass, as (generic-function discriminator name . kernel-methods).")
(defvar *constructor-epoch* 0
  "Changes when a class name, a class precedence list, or a constructor's
dispatch changes. MAKE-INSTANCE and TYPEP both cache class bindings.")

(defun constructor-bindings-p ()
  "False if a function has been replaced or wrapped, for example by TRACE."
  (dolist (entry *constructor-generics* t)
    (unless (eq (car entry) (prim:%object-ref (third entry) ':symbol ':function))
      (return nil))))

(defun callable-function (instance)
  "Return the function that calls of INSTANCE invoke."
  (prim:%object-ref (%require-callable-instance instance) ':funcallable-instance ':function))

(defun mop:set-funcallable-instance-function (instance function)
  "Make calls to the funcallable INSTANCE invoke FUNCTION, preserving identity."
  (%require-callable-instance instance)
  (unless (functionp function)
    (error 'type-error :datum function :expected-type 'function))
  (prog1 (prim:%object-set instance ':funcallable-instance ':function function)
    (when (assoc instance *constructor-generics*) (incf *constructor-epoch*))))

(defun copy-callable-function (from to)
  "Copy the native call target from one funcallable instance to another."
  (prim:%object-set (%require-callable-instance to) ':funcallable-instance ':function
                    (callable-function from)))

(defun mop:standard-instance-access (instance location)
  "Read an instance slot at a known LOCATION. The caller ensures a current layout."
  (svref (raw-slots instance) location))

(defun (setf mop:standard-instance-access) (value instance location)
  (setf (svref (raw-slots instance) location) value))

(defun mop:funcallable-standard-instance-access (instance location)
  "Read a funcallable instance slot at a known LOCATION."
  (svref (raw-slots instance) location))

(defun (setf mop:funcallable-standard-instance-access) (value instance location)
  (setf (svref (raw-slots instance) location) value))

(defun storage-class-name (object)
  "Identify a non-CLOS object by its VM representation, without calling TYPEP."
  (case (prim:%type-code object)
    ((#.+widetag-symbol+) (if (null object) 'null 'symbol))
    ((#.+type-code-cons+) 'cons)
    ((#.+type-code-character+) 'character)
    ((#.+type-code-fixnum+ #.+widetag-bignum+) 'integer)
    ((#.+widetag-ratio+) 'ratio)
    ((#.+widetag-complex-rational+ #.+widetag-complex-single-float+ #.+widetag-complex-double-float+)
     'complex)
    ((#.+type-code-flonum+ #.+widetag-double-float+) 'double-float)
    ((#.+type-code-single-float+) 'single-float)
    ((#.+widetag-template+ #.+widetag-closure+) 'compiled-function)
    ((#.+widetag-string+) 'string)
    ((#.+widetag-bit-vector+) 'bit-vector)
    ((#.+widetag-simple-vector+ #.+widetag-u8-vector+ #.+widetag-s8-vector+
      #.+widetag-u16-vector+ #.+widetag-s16-vector+ #.+widetag-u32-vector+ #.+widetag-s32-vector+
      #.+widetag-u64-vector+ #.+widetag-s64-vector+ #.+widetag-single-float-vector+
      #.+widetag-double-float-vector+) 'vector)
    ((#.+widetag-array-header+)
     (cond ((/= (prim:%header-info object) 1) 'array)
           ((stringp object) 'string) ((bit-vector-p object) 'bit-vector) (t 'vector)))
    ((#.+widetag-structure-instance+) 'structure-object)
    ((#.+widetag-weak-pointer+) 'miser-ext:weak-pointer)
    ((#.+widetag-weak-vector+) 'miser-ext:weak-vector)
    (otherwise t)))
