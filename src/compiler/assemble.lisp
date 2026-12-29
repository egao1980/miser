(defpackage #:miser-internal/compiler/assemble
  (:use #:cl)
  (:import-from #:miser-ext #:defglobal)
  (:local-nicknames (#:target #:miser-internal/compiler/target)
                    (#:insn #:miser-internal/compiler/instructions)
                    (#:flow #:miser-internal/compiler/type-propagation)
                    (#:regalloc #:miser-internal/compiler/regalloc))
  (:export
   #:template
   #:make-template
   #:template-p
   #:template-name
   #:template-frame-size
   #:template-constants
   #:template-bytecode
   #:template-debug-info
   #:assemble)
  (:documentation
   "The assembler.

ASSEMBLE simplifies control flow before allocating frame registers and
encodes bytecode as src/layout.lisp specifies. Branches start with 8-bit
displacements and widen to 32 bits as needed. Nonlocal landing offsets
are always 32 bits. ENTRY, which has no wide form, has first claim on
the constant pool, followed by special variables, global functions, and
structures."))

(in-package #:miser-internal/compiler/assemble)

(defstruct (template (:constructor make-template (&optional name)))
  "A code template: the host's representation of a target template. DEBUG-INFO
is the octets of its debug info record, or NIL."
  name
  (frame-size 0)
  (constants #() :type simple-vector)
  (bytecode (make-array 0 :element-type '(unsigned-byte 8)) :type (simple-array (unsigned-byte 8) (*)))
  (debug-info nil))

(defglobal *inverse-jumps*
  '((:jump-if-nil . :jump-if-not-nil) (:jump-if-not-nil . :jump-if-nil)
    (:jump-if-eq . :jump-if-not-eq) (:jump-if-not-eq . :jump-if-eq))
  "Conditional jumps and their inverses.")

(defun %expand-operand (operand)
  (cond ((insn:area-p operand)
         (list (insn:area-base operand) (length (insn:area-slots operand))))
        (t (list operand))))

(defun %operands (instruction)
  "Return the operands of INSTRUCTION with an area expanded to its base and size."
  (mapcan '%expand-operand (rest instruction)))

(defun %prepare (instruction order)
  "Return INSTRUCTION ready to be encoded: with an area operand expanded to
its base and size, constants renumbered by ORDER, and in its narrow form if
its operands fit, or else its wide form."
  (let ((op (first instruction))
        (operands (rest instruction))
        (prepared '())
        (narrow t))
    (dolist (operand operands)
      (when (insn:area-p operand)
        (setq operands (%operands instruction))
        (return)))
    (dolist (spec (nth-value 2 (target:opcode-encoding op)))
      (let* ((kind (first spec))
             (operand (pop operands))
             (value (cond ((or (eq kind ':const) (eq kind ':const16)) (aref order operand))
                          (t operand))))
        (unless (or (target:jump-operand-p kind) (<= (third spec) value (fourth spec)))
          (setq narrow nil))
        (push value prepared)))
    (setq prepared (nreverse prepared))
    (cond (narrow (cons op prepared))
          ((target:wide-form op) (cons (target:wide-form op) prepared))
          (t (error "Operands out of range for ~S: ~S" op prepared)))))

(defun %jump-to (instruction op label)
  "Return INSTRUCTION with opcode OP and its last operand changed to LABEL."
  (cond ((and (eq op (first instruction)) (eql label (car (last instruction)))) instruction)
        ((cddr instruction) (list op (second instruction) label))
        (t (list op label))))

(defun %layout (instructions labels)
  "Record label offsets in LABELS. Return the byte count and the short
branches, each (end-offset . instruction)."
  (let ((end 0) (jumps '()))
    (dolist (instruction instructions (values end jumps))
      (let ((op (first instruction)))
        (cond ((eq op ':label) (setf (svref labels (second instruction)) end))
              (t (multiple-value-bind (size short-jump-p) (target:opcode-size op)
                   (incf end size)
                   (when short-jump-p
                     (push (cons end instruction) jumps)))))))))

(defun %relax (instructions labels tables)
  "Widen branches in place and return the final byte count. Widening a
branch can put another out of range, never back in range. The jumps of
each SWITCH must all have the same width."
  (loop
    (multiple-value-bind (size jumps) (%layout instructions labels)
      (let ((changed nil))
        (loop :for (end . instruction) :in (and (> size 128) jumps)
              :for label := (car (last instruction))
              :unless (<= -128 (- (svref labels label) end) 127)
                :do (setf (first instruction) (target:wide-form (first instruction)))
                    (setq changed t))
        (unless changed
          (return size))
        (dolist (table tables)
          (when (find ':jump-w table :key 'first)
            (dolist (jump table)
              (setf (first jump) ':jump-w))))))))

(defun %encode (instructions labels size)
  "Return the SIZE bytes of bytecode for INSTRUCTIONS."
  (let ((bytes (make-array size :element-type '(unsigned-byte 8)))
        (offset 0))
    (dolist (instruction instructions bytes)
      (unless (eq (first instruction) ':label)
        (multiple-value-bind (number length specs) (target:opcode-encoding (first instruction))
          (let ((end (+ offset length))
                (index (+ offset 1))
                (operands (rest instruction)))
            (target:set-octet bytes offset number)
            (dolist (spec specs)
              (let* ((kind (first spec))
                     (operand (pop operands))
                     (value (cond ((target:jump-operand-p kind)
                                   (- (svref labels operand) end))
                                  (t operand))))
                (unless (<= (third spec) value (fourth spec))
                  (error "Operand ~S does not fit ~S in ~S" value kind instruction))
                (dotimes (i (second spec))
                  (target:set-octet bytes index (logand (ash value (* -8 i)) 255))
                  (incf index))))
            (setq offset end)))))))

(defun %constant-rank (instruction)
  "Return the constant that INSTRUCTION names, if any, and its rank.
ENTRY has no wide form. Give the next indices to frequently used names."
  (case (first instruction)
    ((:entry :debug-entry) (values (second instruction) 0))
    ((:lda-special :sta-special :lda-global :sta-global :lda-function :bind :struct-ref :struct-typep)
     (values (second instruction) 1))
    ((:struct-set :struct-set-w) (values (third instruction) 1))
    ((:switch :lda-const :call-global :tail-call-global :make-closure :dx-make-closure
      :lda-const-w :call-global-w :tail-call-global-w :make-closure-w :dx-make-closure-w
      :lda-special-w :sta-special-w :lda-global-w :sta-global-w
      :lda-function-w :bind-w :struct-ref-w :struct-typep-w)
     (values (second instruction) 2))
    (otherwise nil)))

(defun %constant-order (instructions count)
  "Return the new indices of the constants still used, in rank order, and
their number. Unused constants have no index."
  (let ((ranks (make-array count :initial-element 3))
        (order (make-array count :initial-element nil))
        (next 0))
    (dolist (instruction instructions)
      (multiple-value-bind (constant rank) (%constant-rank instruction)
        (when constant
          (setf (svref ranks constant) (min rank (svref ranks constant))))))
    (dotimes (rank 3)
      (dotimes (index count)
        (when (= (svref ranks index) rank)
          (setf (svref order index) next)
          (incf next))))
    (values order next)))

(defun %label-starts (instructions)
  "Index the tails of INSTRUCTIONS immediately after each label."
  (let ((highest -1))
    (dolist (instruction instructions)
      (when (eq (first instruction) ':label)
        (setq highest (max highest (second instruction)))))
    (let ((starts (make-array (1+ highest) :initial-element nil)))
      (loop :for tail :on instructions
            :for instruction := (first tail)
            :when (eq (first instruction) ':label)
              :do (setf (svref starts (second instruction)) (rest tail)))
      starts)))

(defun %final-label (op label starts)
  "Follow adjacent labels and unconditional jumps from LABEL. On the taken
edge of a test of acc for NIL, the same test must still succeed."
  ;; A longer chain must repeat a label.
  (dotimes (i (length starts) label)
    (let ((next (first (svref starts label))))
      (unless (or (member (first next) '(:label :jump))
                  (and (eq (first next) op) (member op '(:jump-if-nil :jump-if-not-nil))))
        (return label))
      (setf label (second next)))))

(defun %falls-to-p (instructions label)
  "True if LABEL is among the labels that start INSTRUCTIONS."
  (dolist (instruction instructions nil)
    (cond ((not (eq (first instruction) ':label)) (return nil))
          ((eql (second instruction) label) (return t)))))

(defun %thread-jump (tail label starts)
  "Thread the jump at TAIL, inverting a conditional around a jump first.
Neither change moves a label, so STARTS stays valid."
  (let* ((instruction (first tail))
         (op (first instruction))
         (inverse (and (eq (first (second tail)) ':jump) (cdr (assoc op *inverse-jumps*))))
         (after (and inverse (member ':label (cddr tail) :key 'first))))
    (when (and after (%falls-to-p after label))
      (setf op inverse
            label (second (second tail))
            (cdr tail) after))
    (setf label (%final-label op label starts)
          (first tail) (%jump-to instruction op label))
    label))

(defun %next-instruction (instructions)
  "Return the first of INSTRUCTIONS that is not a label, or NIL."
  (dolist (instruction instructions nil)
    (unless (eq (first instruction) ':label)
      (return instruction))))

(defun %register-instruction-p (instruction op register)
  "True if INSTRUCTION is (OP REGISTER)."
  (and (eq (first instruction) op)
       (eql (second instruction) register)
       (null (cddr instruction))))

(defun %useless-p (instruction previous following)
  "True if INSTRUCTION, after the instruction PREVIOUS and before the instructions
FOLLOWING, does nothing: a store of acc in a register already holding it,
a load of the register it was just stored in, a load of acc that the
next instruction replaces."
  (let ((op (first instruction)))
    (cond ((eq op ':sta)
           (or (%register-instruction-p previous ':lda (second instruction))
               (%register-instruction-p previous ':sta (second instruction))))
          ((eq (insn:accumulator-effect op) ':load)
           (or (and (eq op ':lda) (%register-instruction-p previous ':sta (second instruction)))
               (member (insn:accumulator-effect (first (%next-instruction following)))
                       '(:load :call)))))))

(defun %remove-useless (instructions uses)
  "Remove useless instructions, including branches to the next instruction.
A deleted branch can leave its target free to fuse with its predecessor."
  (let ((head (cons nil instructions)))
    (do ((removed t))
        ((not removed) (cdr head))
      (setq removed nil)
      (do ((previous head))
          ((null (cdr previous)))
        (let* ((instruction (second previous))
               (op (first instruction))
               (following (cddr previous))
               (transfer (insn:control-transfer op))
               (target (and (insn:plain-jump-p transfer) (insn:branch-targets instruction transfer))))
          (cond ((and (eq op ':label) (zerop (svref uses (second instruction))))
                 (setf (cdr previous) following))
                ;; RETURN already sets the value count to one. Keep the
                ;; check next to its producer so a successful arithmetic
                ;; instruction can discharge it. A join breaks the match.
                ((and (eq op ':sta)
                      (eq (first (first following)) ':values)
                      (eq (first (second following)) ':check-class)
                      (eq (first (third following)) ':return-mv)
                      (let ((area (second (first following))))
                        (and (insn:area-p area)
                             (= 1 (length (insn:area-slots area)))
                             (eql (second instruction) (insn:area-base area)))))
                 (setf (third following) (list ':return)
                       (cdr previous) (cdr following)
                       removed t))
                ;; A successful check leaves acc unchanged. Remove a
                ;; repeated load and check together, not a load that
                ;; could fuse with the following arithmetic instruction.
                ((and (eq op ':check-class)
                      (equal instruction (second following))
                      (member (first (first previous)) '(:lda :sta))
                      (%register-instruction-p (first following) ':lda (second (first previous))))
                 (setf (cddr previous) (cddr following)
                       removed t))
                ((or (and target (%falls-to-p following target))
                     (%useless-p instruction (first previous) following))
                 (when target
                   (decf (svref uses target)))
                 (setf (cdr previous) following
                       removed t))
                (t (setq previous (cdr previous)))))))))

(defun %prune-blocks (instructions uses)
  "Splice out dead blocks and unused labels from a fresh instruction list."
  (let ((head (cons nil instructions)))
    (do ((previous head))
        ((null (cdr previous)) (cdr head))
      (let* ((instruction (second previous))
             (dead (if (eq (first instruction) ':label)
                       (zerop (or (svref uses (second instruction)) 0))
                       (insn:terminator-p (insn:control-transfer (caar previous))))))
        (cond (dead (setf (cdr previous) (cddr previous)))
              (t (setq previous (cdr previous))))))))

(defun %control-flow (instructions)
  "Thread reachable jumps and count their targets before allocating registers.
NIL means a label has not been reached, zero means only by fall-through.
Schedule the code after each label just once, even on a backward edge."
  (let* ((starts (%label-starts instructions))
         (uses (make-array (length starts) :initial-element nil))
         (work (and (plusp (length starts)) (list instructions))))
    (flet ((visit (label)
             (unless (svref uses label)
               (push (svref starts label) work)
               (setf (svref uses label) 0))
             (incf (svref uses label))))
      (declare (inline visit))
      (do () ((null work))
        (do ((tail (pop work) (rest tail)))
            ((null tail))
          (let* ((transfer (insn:control-transfer (caar tail)))
                 (target (insn:branch-targets (first tail) transfer)))
            (cond ((insn:plain-jump-p transfer) (visit (%thread-jump tail target starts)))
                  ((eq transfer ':switch) (dolist (label target) (visit label)))
                  (target (visit target))
                  ((eq (caar tail) ':label)
                   (let ((label (second (first tail))))
                     (when (svref uses label) (return))
                     (setf (svref uses label) 0))))
            (when (insn:terminator-p transfer)
              (return))))))
    (values (%prune-blocks instructions uses) uses)))

(defun %fused-op (first second following)
  "The opcode for two adjacent narrow instructions, in operand order.
MOVE, unlike LDA followed by STA, leaves the old accumulator intact."
  (case first
    ((:lda)
     (case second
       ((:sta)
        (when (member (insn:accumulator-effect (first (%next-instruction following)))
                      '(:load :lookup :call :apply))
          ':move))
       ((:car) ':ld-car)
       ((:cdr) ':ld-cdr)
       ((:return) ':ld-return)
       ((:typep-class) ':ld-type)
       ((:less) ':ld-less)
       ((:less-eq) ':ld-less-eq)
       ((:add-fixnum) ':ld-addi)
       ((:add) ':ld-add)
       ((:add-fx) ':ld-add-fx)
       ((:add-f32) ':ld-add-f32)
       ((:add-f64) ':ld-add-f64)
       ((:aref1-f32) ':ld-aref1-f32)
       ((:aref1-f64) ':ld-aref1-f64)
       ((:aref1) ':ld-aref1)))
    ((:sta)
     (case second
       ((:lda) ':stld)
       ((:jump) ':store-jump)))))

(defun %compact (instruction)
  "Choose the transfer encoding after fusion, while labels are still symbolic."
  (let ((op (first instruction)))
    (cond ((and (eq op ':sta) (< (second instruction) 16))
           (list (target:opcode-name (+ target:+short-store-base+ (second instruction)))))
          ((and (or (eq op ':move) (eq op ':stld))
                (< (second instruction) 16) (< (third instruction) 16))
           (list (if (eq op ':move) ':move4 ':stld4)
                 (+ (second instruction) (ash (third instruction) 4))))
          (t instruction))))

(defun %fuse (instructions)
  "Fuse after operand widening and before jump relaxation. A label that
could let control enter a pair in the middle keeps the instructions apart."
  (do ((tail instructions (rest tail)))
      ((null tail) instructions)
    (let* ((first (first tail))
           (second (second tail))
           (op (%fused-op (first first) (first second) (cddr tail))))
      ;; A one-byte store followed by a fused load can beat STLD when
      ;; the loaded register does not fit in a packed pair.
      (when (and (eq op ':stld) (< (second first) 16) (>= (second second) 16)
                 (%fused-op ':lda (first (third tail)) (cdddr tail)))
        (setq op nil))
      (when op
        (setf first (list* op (second first) (rest second))
              (cdr tail) (cddr tail)))
      (setf (first tail) (%compact first)))))

(defun assemble (template instructions frame-size constants &key virtual-register-count
                                                             type-flow-p entry-label
                                                             required-inputs)
  "Fill in TEMPLATE with the bytecode of INSTRUCTIONS and its constants.
With VIRTUAL-REGISTER-COUNT, take ownership of the instructions and list
spine. FRAME-SIZE then counts just the parameters. Propagate types on the
reachable code before assigning the rest of the frame."
  (multiple-value-bind (code uses)
      (%control-flow (if virtual-register-count instructions (copy-list instructions)))
    (when virtual-register-count
      (when type-flow-p
        (setq code (flow:specialize code constants (length uses) virtual-register-count
                                    entry-label required-inputs)))
      (multiple-value-setq (code frame-size)
        (regalloc:allocate-registers code virtual-register-count frame-size)))
    (setq code (%remove-useless code uses))
    (multiple-value-bind (order count) (%constant-order code (length constants))
      (let ((final (make-array count))
            (tables '()))
        ;; Until now SWITCH has a list of labels in place of its count.
        ;; Expand it only after the passes that thread and remove jumps.
        (do ((tail code next)
             (next (rest code) (rest next)))
            ((null tail))
          (let* ((instruction (first tail))
                 (op (first instruction)))
            (cond ((eq op ':switch)
                   (let ((jumps (mapcar (lambda (label) (list ':jump label))
                                        (third instruction))))
                     (push jumps tables)
                     (setf (first tail) (list op (svref order (second instruction)) (length jumps))
                           (rest tail) (append jumps next))))
                  ((not (eq op ':label))
                   (setf (first tail) (%prepare instruction order))))))
        (dotimes (index (length constants))
          (when (svref order index)
            (setf (aref final (svref order index)) (aref constants index))))
        ;; The use counts are dead. Reuse their vector for the label offsets.
        (let* ((labels uses)
               (fused (%fuse code))
               (size (%relax fused labels tables)))
          (setf (template-frame-size template) frame-size
                (template-constants template) final
                (template-bytecode template) (%encode fused labels size)))
        template))))
