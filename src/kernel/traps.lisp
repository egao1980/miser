(defpackage #:miser-internal/kernel/traps
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/kernel/setf)
  (:import-from #:miser-internal/kernel/setf #:%layout-position)
  (:import-from #:miser-ext #:simple-program-error #:simple-control-error #:simple-storage-condition)
  (:import-from #:miser-sys #:control-stack-exhausted #:interactive-interrupt)
  (:import-from #:miser-internal/conditions/signals #:read-evaluated-form)
  (:import-from #:miser-internal/kernel/early-macros #:*destructuring-error-type*)
  (:export
   #:set-trap-handler
   #:trap-handler)
  (:documentation
   "The handlers of the VM's traps, which signal the conditions of the
standard, and their installation in the trap vector, which this file makes at
cold init.

A handler is a function designator; a symbol is resolved at each trap, so
redefining its function changes the handler. The numeric tower installs the
generic arithmetic and comparison handlers (src/numbers/arithmetic.lisp)."))

(in-package #:miser-internal/kernel/traps)

(defparameter *class-types*
  '#.(mapcar (lambda (entry)
               (let ((name (symbol-name (first entry))))
                 (cond ((string= name "STRUCTURE") 'structure-object)
                       ((string= name "U8-VECTOR") '(simple-array (unsigned-byte 8) (*)))
                       ((string= name "U8") '(unsigned-byte 8))
                       ((string= name "U16") '(unsigned-byte 16))
                       ((string= name "U32") '(unsigned-byte 32))
                       ((string= name "U64") '(unsigned-byte 64))
                       ((string= name "S64") '(signed-byte 64))
                       ;; The objects with a header, but for boxed double-floats,
                       ;; which no type tells from immediate ones.
                       ((string= name "HEADERED")
                        '(not (or cons fixnum character single-float double-float)))
                       (t (first entry)))))
             miser-internal/layout:*type-classes*)
  "The types of the type classes, in the order of their numbers.")

(defparameter *operation-names*
  '((quotient . truncate) (remainder . rem) (add . +) (sub . -) (mul . *))
  "The functions that perform some of the instructions that trap with an operation.")

(defun %trap-number (name)
  (or (%layout-position ':traps (string name)) (error "~S is not a trap." name)))

(defun trap-handler (name)
  "Return the handler of the trap NAME, a string designator, or NIL."
  (let ((vector (vm-root trap-vector))
        (number (%trap-number name)))
    (and vector (< number (%header-info vector)) (svref vector number))))

(defun set-trap-handler (name handler)
  "Make HANDLER, a function designator, the handler of the trap NAME, a string
designator. Return HANDLER."
  (let ((vector (vm-root trap-vector))
        (number (%trap-number name)))
    (unless (and vector (< number (%header-info vector)))
      (let ((new (%allocate-vector ':simple-vector #.(length miser-internal/layout:*traps*))))
        (when vector
          (dotimes (i (%header-info vector))
            (%set-svref new i (svref vector i))))
        (setq vector new)
        (set-vm-root trap-vector new)))
    (%set-svref vector number handler)
    handler))

;;;; Conditions of traps

(defun %operation (operation)
  "Return the function or name of the instruction or primitive OPERATION, an
opcode, or -(1 + primitive) for a primitive."
  (let ((name (cond ((>= operation 0)
                     (nth operation '#.(mapcar 'first miser-internal/layout:*opcodes*)))
                    (t (nth (- -1 operation) '#.(mapcar 'first miser-internal/layout:*primitives*))))))
    (or (cdr (assoc (symbol-name name) *operation-names*
                    :test (lambda (name entry) (string= name (symbol-name entry)))))
        name)))

;;;; Handlers

(defun %type-error (datum class)
  (error 'type-error :datum datum :expected-type (nth class *class-types*)))

(defun %wrong-argument-count (function count)
  (error 'simple-program-error :format-control "~S was called with ~D arguments."
                               :format-arguments (list function count)))

(defun %undefined-function (name)
  (error 'undefined-function :name name))

(defun %unbound-variable (symbol)
  (loop
    (restart-case (error 'unbound-variable :name symbol)
      (continue ()
        :report (lambda (stream) (format stream "Retry using ~S." symbol))
        (when (boundp symbol)
          (return (symbol-value symbol))))
      (use-value (value)
        :report (lambda (stream) (format stream "Use a value of ~S this time." symbol))
        :interactive read-evaluated-form
        (return value))
      (store-value (value)
        :report (lambda (stream) (format stream "Set ~S to a value and use it." symbol))
        :interactive read-evaluated-form
        (return (set symbol value))))))

(defun %odd-keyword-arguments (function)
  (error 'simple-program-error :format-control "~S was called with an odd number of keyword arguments."
                               :format-arguments (list function)))

(defun %unknown-keyword-argument (function keyword)
  (error 'simple-program-error :format-control "~S was called with the unknown keyword argument ~S."
                               :format-arguments (list function keyword)))

(defun %invalid-exit (token)
  (error 'simple-control-error :format-control "The exit point ~S is no longer active."
                               :format-arguments (list token)))

(defun %control-stack-exhausted ()
  (error 'control-stack-exhausted))

(defun %heap-exhausted (bytes)
  (error 'simple-storage-condition :format-control "The heap is exhausted allocating ~D bytes."
                                   :format-arguments (list bytes)))

(defun %not-a-function (object)
  (error 'type-error :datum object :expected-type 'function))

(defun %index-out-of-bounds (object index limit)
  (error 'simple-type-error :datum index
                            :expected-type `(integer 0 (,limit))
                            :format-control "The index ~S is out of bounds for ~S."
                            :format-arguments (list index object)))

(defun %division-by-zero (operation a b)
  (error 'division-by-zero :operation (%operation operation) :operands (list a b)))

(defun %floating-point-overflow (operation a b)
  (error 'floating-point-overflow :operation (%operation operation) :operands (list a b)))

(defun %floating-point-invalid-operation (operation a b)
  (error 'floating-point-invalid-operation :operation (%operation operation)
                                           :operands (list a b)))

(defun %interrupt (&optional ctrl-c)
  (declare (ignore ctrl-c))
  (let ((condition (make-condition 'interactive-interrupt)))
    (signal condition)
    (with-simple-restart (continue "Continue from the interrupt.")
      (invoke-debugger condition)))
  nil)

(defun %finalizers-pending ()
  nil)

(defun %too-many-values (list)
  (declare (ignore list))
  (error 'simple-program-error
         :format-control "VALUES-LIST of a list of ~D elements or more, but fewer values than ~
                          MULTIPLE-VALUES-LIMIT, ~D, can be returned."
         :format-arguments (list multiple-values-limit multiple-values-limit)))

(defun %structure-type-error (datum name)
  (error 'type-error :datum datum :expected-type name))

(defun %too-many-arguments (function list)
  (cond ((list-length list)
         (error 'simple-program-error
                :format-control "~S was applied to a list of ~D elements, which with the other ~
                                 arguments are CALL-ARGUMENTS-LIMIT, ~D, or more."
                :format-arguments (list function (list-length list) call-arguments-limit)))
        (t (error 'simple-program-error
                  :format-control "~S was applied to a circular list."
                  :format-arguments (list function)))))

(defun %bind-global-variable (symbol)
  (error 'simple-program-error
         :format-control "The global variable ~S cannot be dynamically bound."
         :format-arguments (list symbol)))

(dolist (entry '((type-error . %type-error) (wrong-argument-count . %wrong-argument-count)
                 (undefined-function . %undefined-function)
                 (unbound-variable . %unbound-variable)
                 (odd-keyword-arguments . %odd-keyword-arguments)
                 (unknown-keyword-argument . %unknown-keyword-argument)
                 (invalid-exit . %invalid-exit)
                 (control-stack-exhausted . %control-stack-exhausted)
                 (heap-exhausted . %heap-exhausted) (not-a-function . %not-a-function)
                 (index-out-of-bounds . %index-out-of-bounds)
                 (division-by-zero . %division-by-zero)
                 (floating-point-overflow . %floating-point-overflow)
                 (floating-point-invalid-operation . %floating-point-invalid-operation)
                 (interrupt . %interrupt)
                 (finalizers-pending . %finalizers-pending)
                 (too-many-values . %too-many-values)
                 (structure-type-error . %structure-type-error)
                 (too-many-arguments . %too-many-arguments)
                 (bind-global-variable . %bind-global-variable)))
  (set-trap-handler (car entry) (cdr entry)))

;;; A list that does not match a destructuring lambda list is a program error,
;;; as a wrong number of arguments is.
(setq *destructuring-error-type* 'simple-program-error)
