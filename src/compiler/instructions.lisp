(defpackage #:miser-internal/compiler/instructions
  (:use #:cl)
  (:local-nicknames (#:target #:miser-internal/compiler/target))
  (:export
   #:make-area #:area-p #:area-slots #:area-gap #:area-base #:area-use
   #:do-operands #:defining-index #:register-roles #:register-occurrences
   #:control-transfer #:branch-targets #:terminator-p #:plain-jump-p
   #:type-note-p #:accumulator-effect #:loaded-register)
  (:documentation
   "The symbolic instructions shared by code generation, analysis, allocation
and assembly. Each is (opcode operand...). Before allocation registers are
numbered from zero, parameters first. A register area replaces a (base count)
operand pair. LABEL names a jump target and AREA-START marks the beginning
of the code filling an area.

These operations disappear before allocation:
  (TYPE-NOTE assertion kind target source) observes an assertion and
    records the kind established by the following CHECK-CLASS, if any.
  (CHECK-START assertion) and (CHECK-END start kind target source)
    enclose one compound check. START is the opening instruction, not
    the source node, which can occur more than once.
    TARGET is a register or :ACC to refine for specialization, or NIL.
    SOURCE identifies the input for diagnostics: a register, a literal
    node for an unchecked inline argument, or NIL for acc.
  (VECTOR-CALL name-index area start context) holds back the last argument
    in acc. START is the AREA-START to cancel if no call is needed.
  (COMPARE-CHARACTERS left scratch comparison) reserves SCRATCH for the
    character code of the right operand, now in acc.

TARGET describes the byte encoding. This package describes the effects of
the instructions before fusion, including the compiler-only operations."))

(in-package #:miser-internal/compiler/instructions)

(defstruct (area (:constructor make-area (slots gap)) (:copier nil))
  "Consecutive virtual registers SLOTS. The allocator records the position
of their USE and places them at BASE. A call with nonzero GAP overwrites
the GAP registers below BASE and all registers above them."
  (slots nil :read-only t)
  (gap 0 :read-only t)
  base use)

(defmacro do-operands ((operand kind instruction &optional index) &body body)
  "Visit the operands of a lowered instruction. An area is one symbolic
operand of kind :AREA, even though it occupies two encoded operands."
  (let ((form (gensym)) (kinds (gensym)))
    `(let* ((,form ,instruction)
            (,kinds (when (rest ,form) (target:opcode-operands (first ,form))))
            ,@(when index `((,index 0))))
       (dolist (,operand (rest ,form))
         (let ((,kind (cond ((area-p ,operand) (setq ,kinds (cddr ,kinds)) ':area)
                            (t (pop ,kinds)))))
           ,@body)
         ,@(when index `((incf ,index)))))))

(defun defining-index (op)
  "The zero-based index of a single register written by OP, if any.
MV-BIND writes an entire area instead."
  (case op
    ((:sta :stld-arg :exit-point :dx-exit-point :dx-save :protect :sta-w :protect-w) 0)
    ((:move :move-w) 1)))

(declaim (inline type-note-p))

(defun type-note-p (op)
  "Only type propagation reads these notes. They impose no liveness requirements."
  (or (eq op ':type-note) (eq op ':check-start) (eq op ':check-end)))

(defun register-roles (instruction)
  "Return the registers read and written by a lowered instruction and
the area used, if any. Only LABEL and AREA-START have no encoding.
The lists can share tails with an area's slots; treat them as read-only."
  (let* ((op (first instruction))
         (defining (defining-index op))
         (uses '()) (defs '()) (area nil))
    (unless (or (eq op ':label) (eq op ':area-start))
      (do-operands (operand kind instruction index)
        (case kind
          ((:area)
           (setq area operand)
           (cond ((or (eq op ':mv-bind) (eq op ':mv-bind-w)) (setq defs (area-slots area)))
                 (t (setq uses (nconc uses (area-slots area))))))
          ((:reg :reg16)
           (cond ((eql index defining) (push operand defs))
                 (t (push operand uses)))))))
    (values uses defs area)))

(defun register-occurrences (instructions vreg-count)
  "Count both reads and writes, including implicit uses in register areas."
  (let ((counts (make-array vreg-count :initial-element 0)))
    (dolist (instruction instructions counts)
      (multiple-value-bind (uses defs) (register-roles instruction)
        (dolist (r uses) (incf (svref counts r)))
        (dolist (r defs) (incf (svref counts r)))))))

(defun accumulator-effect (op)
  "Classify the producer of the next accumulator value on normal return.
Only a plain LOAD can itself be discarded. A lookup can trap. Calls and
APPLY read their arguments from registers, not acc; MV-CALL also consumes
the current values. A transfer can change a register named by an earlier
load, so only PRESERVE lets us look through to the previous producer."
  (case op
    ((:lda :lda-nil :lda-t :lda-fixnum :lda-const :lda-closed
      :lda-w :lda-const-w :lda-closed-w) ':load)
    ((:lda-special :lda-global :lda-function
      :lda-special-w :lda-global-w :lda-function-w) ':lookup)
    ((:call :call-global :tail-call :tail-call-global
      :call-w :call-global-w :tail-call-w :tail-call-global-w) ':call)
    ((:apply :tail-apply :apply-w :tail-apply-w) ':apply)
    ((:sta :area-start :check-class :type-note :check-start :dx-save :dx-restore) ':preserve)
    (otherwise nil)))

(defun loaded-register (instruction)
  (when (eq (first instruction) ':lda) (second instruction)))

(defun control-transfer (op)
  "Return the kind of control transfer, or NIL for straight-line code.
SWITCH falls through on a miss. A LANDING is a possible successor
for liveness, but gets its values from a nonlocal exit, not the setup.
Even a tail call falls through if a trap handler returns."
  (case op
    ((:jump :jump-w) ':jump)
    ((:jump-if-nil :jump-if-not-nil :jump-if-eq :jump-if-not-eq :jump-if-unbound
      :jump-if-nil-w :jump-if-not-nil-w :jump-if-eq-w :jump-if-not-eq-w :jump-if-unbound-w)
     ':conditional)
    ((:switch) ':switch)
    ((:catch :protect :protect-w :exit-point :dx-exit-point) ':landing)
    ((:store-jump :store-jump-w) ':store-jump)
    ((:return :return-mv :throw :exit-to) ':exit)))

(declaim (inline branch-targets terminator-p plain-jump-p))

(defun branch-targets (instruction transfer)
  "The last operand of a branch is its label, or a list of labels for SWITCH."
  (when (and transfer (not (eq transfer ':exit)))
    (if (cddr instruction) (third instruction) (second instruction))))

(defun terminator-p (transfer)
  "True if TRANSFER never falls through."
  (or (eq transfer ':exit) (eq transfer ':jump) (eq transfer ':store-jump)))

(defun plain-jump-p (transfer)
  "Only plain jumps can be threaded or removed without losing side effects."
  (or (eq transfer ':jump) (eq transfer ':conditional)))
