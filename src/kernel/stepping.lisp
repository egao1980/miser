(defpackage #:miser-internal/kernel/stepping
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/kernel/widetags
        #:miser-internal/conditions/frames #:miser-debug)
  (:import-from #:miser-internal/kernel/symbols #:function-defined-p)
  (:import-from #:miser-internal/kernel/hash-tables #:published)
  (:import-from #:miser-ext #:simple-control-error)
  (:documentation
   "Breakpoints and single stepping. Debug code calls %DEBUG-EVENT on entry,
at each expression and before returning. Step requests belong to individual
activations, not function names or stack depths. This makes recursion and
nonlocal exits indistinguishable from ordinary calls and returns."))

(in-package #:miser-internal/kernel/stepping)

(defvar *debug-activations* '()
  "The current thread's instrumented invocations, innermost first.")

(defvar *start-stepping* nil)
(defvar *returning* nil
  "The activation stopped at its last instruction, if any.")

(defun %debug-activation (arguments)
  "Record the callee before a debugger can redefine it. A local function
may have the same name as a global function."
  (let* ((function (svref (%primitive 'frames 1 1) 0))
         (name (%function-name function))
         (global (and name (or (symbolp name) (and (consp name) (eq 'setf (first name))))
                      (function-defined-p name) (eq function (fdefinition name)) name))
         (parent (first *debug-activations*))
         (step (cond (*start-stepping* (setq *start-stepping* nil) ':into)
                     ((and (not *in-debugger*) parent (eq ':into (activation-step parent)))
                      (setf (activation-step parent) nil)
                      ':into))))
    (make-activation function global arguments step)))

;;;; Breakpoints

(defstruct (breakpoint (:constructor %make-breakpoint (function position test))
                       (:copier nil) (:predicate nil))
  (function nil :read-only t)
  (position nil :read-only t)
  (test nil :read-only t))

(defvar *breakpoints* '())

(defun list-breakpoints ()
  "Return a fresh list of the installed breakpoints, most recent first."
  (copy-list (published *breakpoints*)))

(defun set-breakpoint (function &key position test)
  "Stop at entry to FUNCTION, a function or its name, or at source file
position POSITION within it. Entry requires DEBUG 2 or 3, expressions DEBUG 3.
If supplied, TEST must accept the live frame and return true to stop.
The breakpoint follows this function object, not subsequent redefinitions.
Return the breakpoint for CLEAR-BREAKPOINT."
  (check-type position (or null (integer 0 *)))
  (let* ((function (if (functionp function) function (fdefinition function)))
         (template (if (= (%type-code function) +widetag-closure+)
                       (%object-ref function ':closure ':template)
                       function))
         (breakpoint (%make-breakpoint function position test)))
    (unless (and (= (%type-code template) +widetag-template+)
                 (= (%byte-ref template 0)
                    #.(miser-internal/layout:opcode 'miser-internal/layout::debug-entry)))
      (error 'simple-control-error :format-control "~S was not compiled with DEBUG 2 or 3."
                                   :format-arguments (list function)))
    (when (and position
               (not (loop for i below (%header-info template)
                          for item = (%object-ref-x template (+ 6 i))
                          thereis (and (consp item) (eq (car item) '%debug-site)
                                       (consp (cdr item)) (eql (second item) position)))))
      (error 'simple-control-error :format-control "No debug expression at position ~D in ~S."
                                   :format-arguments (list position function)))
    (loop
      (let ((old (published *breakpoints*)))
        (when (eq old (%primitive 'cas-symbol-value '*breakpoints* old (cons breakpoint old)))
          (return breakpoint))))))

(defun clear-breakpoint (breakpoint)
  "Remove BREAKPOINT. Return true if it was installed."
  (loop
    (let ((old (published *breakpoints*)))
      (unless (member breakpoint old)
        (return nil))
      (when (eq old (%primitive 'cas-symbol-value '*breakpoints* old (remove breakpoint old)))
        (return t)))))

(defun break-on-return (frame)
  "Stop just before FRAME returns normally, preserving all its return values."
  (setf (activation-break-on-return-p (live-activation frame)) t))

;;;; Stepping

(defun %step-caller (activation mode)
  (let ((caller (second (member activation *debug-activations*))))
    (setf (activation-step activation) nil)
    (when caller
      (setf (activation-step caller) mode))))

(defun step-into (frame)
  "Arrange to stop at the next instrumented expression, including in a
callee of FRAME. Resume with a restart after making the request."
  (let ((activation (live-activation frame)))
    (cond ((eq activation *returning*) (%step-caller activation ':into))
          (t (setf (activation-step activation) ':into)))))

(defun step-next (frame)
  "Arrange to stop after the current expression, at the next expression in
FRAME or just before it returns. Resume with a restart after the request."
  (let ((activation (live-activation frame)))
    (cond ((eq activation *returning*) (%step-caller activation ':next))
          (t (setf (activation-step activation)
                   (or (find-if 'site-p (frame-tags frame)) ':next))))))

(defun step-out (frame)
  "Arrange to stop at the next expression or return of FRAME's nearest
instrumented caller. If there is none, finish stepping."
  (%step-caller (live-activation frame) ':next))

(defun %step (function)
  (let ((*start-stepping* t)
        (*debug-activations* '())
        (*in-debugger* nil))
    (funcall function)))

(defmacro step (form)
  "Evaluate FORM with single stepping, stopping at each selected expression.
Use the STEP-INTO, STEP-NEXT, STEP-OUT or CONTINUE restart to proceed."
  `(%step (lambda () (declare (optimize (debug 3))) ,form)))

(define-condition debug-stop (condition)
  ((reason :initarg :reason :reader debug-stop-reason)
   (breakpoint :initarg :breakpoint :reader debug-stop-breakpoint)
   (name :initarg :name :reader %stop-name)
   (operator :initarg :operator :reader %stop-operator))
  (:report (lambda (condition stream)
             (format stream "Stopped at ~A" (debug-stop-reason condition))
             (let ((operator (%stop-operator condition)))
               (when operator (format stream " ~S" operator)))
             (format stream " in ~S." (or (%stop-name condition) '(lambda)))))
  (:documentation "A stop due to a breakpoint or stepping request."))

(%set-documentation 'debug-stop-reason 'function
                    (%cold-string "Return :ENTRY, :EXPRESSION or :RETURN for a DEBUG-STOP."))
(%set-documentation 'debug-stop-breakpoint 'function
                    (%cold-string "Return the installed breakpoint responsible for a DEBUG-STOP, or NIL."))

(defun %stop (frame activation reason breakpoint)
  (let* ((condition (make-condition 'debug-stop :reason reason :breakpoint breakpoint
                                               :name (frame-name frame)
                                               :operator (frame-operator frame)))
         (*stack-hint* (cons condition activation))
         (*returning* (and (eq reason ':return) activation)))
    (setf (activation-step activation) nil)
    (restart-case (progn (signal condition) (invoke-debugger condition))
      (continue () :report "Continue execution." nil)
      (step-into () :report "Step into the next expression." (step-into frame))
      (step-next () :report "Step over this expression." (step-next frame))
      (step-out () :report "Step out of this function." (step-out frame)))))

(defun %matches-p (breakpoint activation event)
  (and (eq (activation-function activation) (breakpoint-function breakpoint))
       (cond ((breakpoint-position breakpoint)
              (and (site-p event)
                   (eql (breakpoint-position breakpoint) (second (car (site-bindings event))))))
             (t (activation-p event)))))

(defun %step-p (activation event)
  (let ((step (activation-step activation)))
    (cond ((not event) (or step (activation-break-on-return-p activation)))
          ((or (null step) (activation-p event)) nil)
          ((site-p step) (not (find step (%primitive 'frame-catches))))
          (t t))))

(defun %debug-event (event)
  (unless *in-debugger*
    (let* ((activation (first *debug-activations*))
           (step (%step-p activation event))
           (points (and event *breakpoints* (published *breakpoints*)))
           (matches (and points
                         (remove-if-not (lambda (point) (%matches-p point activation event))
                                        points))))
      (when (or step matches)
        (let ((*in-debugger* t))
          (call-with-debugging-environment
           (lambda ()
             (let* ((frame (first (compute-backtrace 0 1)))
                    (point (find-if (lambda (point)
                                      (let ((test (breakpoint-test point)))
                                        (or (not test) (funcall test frame))))
                                    matches)))
               (when (or step point)
                 (%stop frame activation (cond ((null event) ':return)
                                               ((site-p event) ':expression)
                                               (t ':entry))
                        point))))
           :skip 1))))))
