(defpackage #:miser-internal/conditions/frames
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/kernel/widetags)
  (:import-from #:miser-debug
                #:call-with-debugging-environment #:compute-backtrace
                #:frame #:frame-p #:frame-function #:frame-name #:frame-pc
                #:frame-source-location #:frame-operator #:frame-arguments
                #:frame-locals #:frame-local-value #:frame-catch-tags #:print-frame
                #:*current-condition* #:eval-in-frame #:frame-restartable-p
                #:return-from-frame #:restart-frame)
  (:import-from #:miser-ext #:definition-source #:simple-control-error)
  (:export #:%function-name #:stack-start #:*stack-hint*
           #:make-activation #:activation-p #:activation-function #:activation-step
           #:activation-break-on-return-p #:site-p #:site-bindings
           #:frame-tags #:live-activation #:*in-debugger*)
  (:documentation
   "An indexed snapshot of the current thread's stack. The VM supplies pairs
of functions and return PCs. Replace the function in each pair by its frame
as the debugger asks for it, so even a deep stack needs few frame objects."))

(in-package #:miser-internal/conditions/frames)

(defstruct (activation (:constructor make-activation (function name arguments step))
                       (:copier nil))
  "A private catch around a function compiled with DEBUG >= 2."
  (function nil :read-only t)
  (name nil :read-only t)
  (arguments nil :read-only t)
  step
  (break-on-return-p nil))

(defstruct (site (:constructor %debug-site (bindings))
                 (:copier nil))
  "An expression's (%debug-site position operator names types) descriptor and cells."
  (bindings nil :read-only t))

(defstruct (frame (:constructor %make-frame (function pc tags index)) (:copier nil)
                  (:print-object %print-frame-object))
  "One invocation on the stack of a debugging environment."
  (function nil :read-only t)
  (pc nil :read-only t)
  (tags nil :read-only t)
  (index nil :read-only t))

(%set-documentation 'frame-p 'function (%cold-string "True if OBJECT is a stack frame."))
(%set-documentation 'frame-function 'function
                    (%cold-string "Return the function running in FRAME, even if since redefined."))
(%set-documentation 'frame-pc 'function
                    (%cold-string "Return the byte offset of the instruction following the one in FRAME."))

(defun %function-name (function)
  "Return the name of FUNCTION's template, or NIL."
  (let ((template (cond ((= (%type-code function) +widetag-closure+)
                         (%object-ref function ':closure ':template))
                        (t function))))
    (when (= (%type-code template) +widetag-template+)
      (let ((name (%object-ref template ':template ':name)))
        (cond ((and (consp name) (eq (car name) ':worker)) (cdr name))
              (t name))))))

(defun frame-name (frame)
  "Return the name of FRAME's function, or NIL for an anonymous function."
  (%function-name (frame-function frame)))

(defun %site (frame)
  (let ((site (find-if 'site-p (frame-tags frame))))
    (and site (site-bindings site))))

(defun frame-source-location (frame)
  "Return the source file and position of the current expression at DEBUG 3,
otherwise of the defining form, or NIL and NIL if unknown. The third value
is true for an expression position."
  (multiple-value-bind (file position) (definition-source (frame-function frame))
    (let ((expression (and file (second (car (%site frame))))))
      (values file (or expression position) (not (null expression))))))

(defun frame-operator (frame)
  "Return the operator of the current expression at DEBUG 3, or NIL."
  (third (car (%site frame))))

(defun frame-arguments (frame)
  "Return the original argument list and true, or NIL and NIL when unavailable.
DEBUG 2 and 3 preserve the actual arguments, before defaulting or assignment."
  (let ((activation (find-if 'activation-p (frame-tags frame))))
    (cond (activation (values (copy-list (activation-arguments activation)) t))
          (t (values nil nil)))))

(defun frame-catch-tags (frame)
  "Return the active catch tags in FRAME, innermost first, excluding the
debugger's own tags and any across a foreign callback boundary."
  (loop for tag in (frame-tags frame)
        unless (or (activation-p tag) (site-p tag)) collect tag))

(defun %local-value (cell &optional type)
  (declare (ignore type))
  (%object-ref cell ':value-cell ':value))

(defun (setf %local-value) (value cell type)
  (when (and type (not (typep value type)))
    (error 'type-error :datum value :expected-type type))
  (%object-set cell ':value-cell ':value value)
  value)

(defun frame-locals (frame)
  "Return the visible lexical variables at the current DEBUG 3 expression as
property lists of :NAME, :ID and :VALUE. IDs are relative to FRAME."
  (let ((site (%site frame)))
    (loop for name in (fourth (car site))
          for cell in (cdr site)
          for id from 0
          collect (list ':name name ':id id ':value (%local-value cell)))))

(defun frame-local-value (frame id)
  "Return the value of local ID in FRAME, as numbered by FRAME-LOCALS."
  (%local-value (elt (cdr (%site frame)) id)))

(defun print-frame (frame &optional (stream *debug-io*))
  "Print FRAME on STREAM without its index or a newline. Return no values."
  (multiple-value-bind (arguments known) (frame-arguments frame)
    (let ((name (or (frame-name frame) '(lambda)))
          (*print-circle* t)
          (*print-length* (or *print-length* 8))
          (*print-level* (or *print-level* 4)))
      (prin1 (if known (cons name arguments) name) stream)))
  (values))

(defun %print-frame-object (frame stream)
  (when *print-readably*
    (error 'print-not-readable :object frame))
  (format stream "#<FRAME ~S ~X>" (frame-name frame) (%primitive 'address frame)))

(defvar *stack* nil)
(defvar *start* 0)
(defvar *tags* nil)
(defvar *current-condition* nil
  "The condition passed to the current INVOKE-DEBUGGER, or NIL outside the debugger.")
(defvar *stack-hint* nil
  "A pair of the stop condition and the activation to display first for it.")
(defvar *in-debugger* nil)

(defun %index-tags (tags)
  "Group the VM's pairs of frame indices and catch tags, keeping stack order."
  (let ((index (make-array (ash (length *stack*) -1) :initial-element nil)))
    (do ((i (- (length tags) 2) (- i 2)))
        ((minusp i) index)
      (push (svref tags (1+ i)) (svref index (svref tags i))))))

(defun stack-start (stack)
  "Return the index of the first frame below INVOKE-DEBUGGER, or zero."
  (do ((i 0 (+ i 2)))
      ((>= i (%header-info stack)) 0)
    (when (eq (svref stack i) #'invoke-debugger)
      (return (1+ (ash i -1))))))

(defun call-with-debugging-environment (function &key skip)
  "Call FUNCTION with no arguments and return its values. During the call,
COMPUTE-BACKTRACE sees the stack starting with the caller of INVOKE-DEBUGGER,
or with the caller of CALL-WITH-DEBUGGING-ENVIRONMENT if not in the debugger.
An explicit SKIP instead skips that many frames starting with the latter
caller, useful for a debugger entered directly by an interrupt."
  (check-type skip (or null (integer 0 *)))
  (let* ((*stack* (%primitive 'frames 1 most-positive-fixnum))
         (*tags* (%index-tags (%primitive 'frame-catches)))
         (*start* (or skip
                      (and *stack-hint* (eq (car *stack-hint*) *current-condition*)
                           (position-if (lambda (tags) (member (cdr *stack-hint*) tags)) *tags*))
                      (stack-start *stack*))))
    (funcall function)))

(defun compute-backtrace (&optional (start 0) end)
  "Return a list of frames from START inclusive to END exclusive, innermost
first and numbered from zero. NIL for END means through the oldest frame.
Successive queries in one debugging environment return the same frame objects."
  (unless *stack*
    (error 'simple-control-error :format-control "No debugging environment is active."))
  (check-type start (integer 0 *))
  (check-type end (or null (integer 0 *)))
  (let ((limit (- (ash (length *stack*) -1) *start*)))
    (loop for i from start below (min limit (or end limit))
          for index = (* 2 (+ *start* i))
          for entry = (svref *stack* index)
          collect (cond ((frame-p entry) entry)
                        (t (setf (svref *stack* index)
                                 (%make-frame entry (svref *stack* (1+ index))
                                              (svref *tags* (+ *start* i)) index)))))))

;;;; Live frames

(defun %live-p (frame)
  "Check identity, not just depth: nested debugger levels have different stacks."
  (and *stack* (< (frame-index frame) (length *stack*))
       (eq frame (svref *stack* (frame-index frame)))))

(defun frame-restartable-p (frame)
  "True when FRAME belongs to the current debugging environment and has a
live DEBUG 2 or 3 activation to which control can transfer."
  (and (%live-p frame) (some 'activation-p (frame-tags frame))))

(defun live-activation (frame)
  (or (and (%live-p frame) (find-if 'activation-p (frame-tags frame)))
      (error 'simple-control-error :format-control "No live debug activation for ~S."
                                   :format-arguments (list frame))))

(defun eval-in-frame (form frame)
  "Evaluate FORM with FRAME's visible lexical variables and the current
dynamic bindings, returning all values. SETQ changes the shared lexical
cells. FRAME must belong to the current debugging environment."
  (unless (%live-p frame)
    (error 'simple-control-error :format-control "The debugging environment of ~S is not active."
                                 :format-arguments (list frame)))
  (let* ((*in-debugger* t)
         (site (%site frame))
         (bindings (loop for name in (fourth (car site))
                         for type in (fifth (car site))
                         for cell in (cdr site)
                         collect `(,name (%local-value ',cell ',type)))))
    (eval `(symbol-macrolet ,bindings ,form))))

(defun return-from-frame (frame form)
  "Evaluate FORM in FRAME and return its values to FRAME's caller, running
intervening UNWIND-PROTECT cleanups. Requires a live DEBUG 2 or 3 frame."
  (let ((activation (live-activation frame))
        (values (multiple-value-list (eval-in-frame form frame))))
    (throw activation (lambda () (values-list values)))))

(defun restart-frame (frame)
  "Unwind FRAME and call its current global definition with its original
arguments. For a local or anonymous function, call the original closure."
  (let* ((activation (live-activation frame))
         (name (activation-name activation))
         (function (activation-function activation))
         (arguments (activation-arguments activation)))
    (throw activation
      (lambda () (apply (if name (fdefinition name) function) arguments)))))
