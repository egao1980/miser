(defpackage #:miser-internal/compiler/regalloc
  (:use #:cl)
  (:local-nicknames (#:target #:miser-internal/compiler/target))
  (:export
   #:area
   #:make-area
   #:area-p
   #:area-slots
   #:area-gap
   #:area-base
   #:allocate-registers)
  (:documentation
   "Register allocation.

Code generation emits instructions, lists (opcode operand...), whose register
operands are virtual registers, numbered from 0, of which the first are the
parameters. A run of consecutive registers that an instruction needs, such as
a call's arguments, is an AREA in place of the instruction's (register count)
operands, and a pseudo-instruction (:area-start area) marks where the code
that fills it begins. (:label n) marks a jump target.

ALLOCATE-REGISTERS computes the live range of every virtual register and
assigns frame registers by a linear scan over the code. In a function with
many virtual registers, only those that may be live on entry to a label
or the function need bits in the liveness masks.

An area takes the lowest registers that are free while its slots are live.
An ordinary call writes the callee's frame header in the three registers
below the area, above every range that reaches the call. A tail call keeps
the current header and needs no gap, since no register outlasts it."))

(in-package #:miser-internal/compiler/regalloc)

(defstruct (area (:constructor make-area (slots gap)))
  "A run of consecutive registers: the virtual registers SLOTS, placed at BASE.
If GAP is not zero, the instruction that uses it writes the GAP registers
below it and those above it."
  slots gap (base nil) (use nil))

(defun %defining-index (op)
  "Return the position among the operands of an instruction with the opcode OP
of the register operand that it writes, or NIL."
  (case op
    ((:sta :exit-point :protect) 0)
    ((:move) 1)
    (otherwise nil)))

(defun %roles (instruction position)
  "Return lists of the virtual registers that INSTRUCTION uses and of those it
defines. Record where each area is used for frame allocation."
  (let ((op (first instruction))
        (uses '())
        (defs '()))
    (unless (or (eq op ':label) (eq op ':area-start))
      (let ((kinds (target:opcode-operands op))
            (defining (%defining-index op))
            (index 0))
        (dolist (operand (rest instruction))
          (cond ((area-p operand)
                 (setf (area-use operand) position)
                 (cond ((eq op ':mv-bind) (setq defs (append (area-slots operand) defs)))
                       (t (setq uses (append (area-slots operand) uses))))
                 (setq kinds (cddr kinds)))
                ((let ((kind (pop kinds)))
                   (or (eq kind ':reg) (eq kind ':reg16)))
                 (cond ((eql index defining) (push operand defs))
                       (t (push operand uses)))))
          (incf index))))
    (values uses defs)))

(defun %mask (registers numbers)
  "Return the mask of the bits of REGISTERS: by the NUMBERS of the registers, a
vector in which a register without a bit has NIL, or by the registers
themselves if NUMBERS is NIL."
  (let ((mask 0))
    (dolist (register registers mask)
      (let ((number (cond (numbers (svref numbers register))
                          (t register))))
        (when number
          (setf mask (logior mask (ash 1 number))))))))

(defun %label-positions (code)
  "Return a vector of the positions in CODE of its labels, by label number."
  (let ((highest 0))
    (dotimes (position (length code))
      (let ((instruction (svref code position)))
        (when (and (eq (first instruction) ':label) (> (second instruction) highest))
          (setq highest (second instruction)))))
    (let ((positions (make-array (1+ highest) :initial-element nil)))
      (dotimes (position (length code) positions)
        (let ((instruction (svref code position)))
          (when (eq (first instruction) ':label)
            (setf (svref positions (second instruction)) position)))))))

(defun %successors (instruction position labels count)
  "Return the positions that control can reach after INSTRUCTION."
  (let ((next (and (< (1+ position) count) (list (1+ position))))
        (op (first instruction)))
    (case op
      ((:jump :jump-w) (list (svref labels (second instruction))))
      ((:jump-if-nil :jump-if-not-nil :jump-if-nil-w :jump-if-not-nil-w)
       (cons (svref labels (second instruction)) next))
      ((:jump-if-eq :jump-if-not-eq :jump-if-unbound :jump-if-eq-w :jump-if-not-eq-w :jump-if-unbound-w
        :catch :protect :exit-point)
       (cons (svref labels (third instruction)) next))
      ((:return :return-mv :throw :exit-to) '())
      (otherwise next))))

(defun %local-intervals (code uses defs starts ends)
  "Record each register's first definition and last occurrence. Return a
vector marking the registers for which these do not suffice.

If a register is written before any use and no label intervenes between its
first and last occurrences, no jump can enter that interval. Its live range
therefore spans just those occurrences. This keeps a long run of independent
temporaries from making every mask a bignum."
  (let ((global-p (make-array (length starts) :initial-element nil))
        (boundary 0))
    (dotimes (i (length code) global-p)
      (when (eq (first (svref code i)) ':label)
        (setq boundary i))
      (dolist (r (svref uses i))
        (when (or (null (svref starts r)) (< (svref starts r) boundary))
          (setf (svref global-p r) t))
        (setf (svref ends r) i))
      (dolist (r (svref defs i))
        (unless (svref starts r)
          (setf (svref starts r) i))
        (when (< (svref starts r) boundary)
          (setf (svref global-p r) t))
        (setf (svref ends r) i)))))

(defun %register-masks (code uses defs starts ends)
  "Replace the register lists in USES and DEFS by masks. Return the register
for each bit, or NIL for the identity mapping. When masks would be bignums,
compute local intervals directly and give bits only to global registers."
  (let ((numbers nil)
        (globals '()))
    (when (> (length starts) (integer-length most-positive-fixnum))
      ;; Reuse the classification vector for the register-to-bit map.
      (setq numbers (%local-intervals code uses defs starts ends))
      (let ((next 0))
        (dotimes (r (length numbers))
          (when (svref numbers r)
            (setf (svref numbers r) next
                  (svref starts r) nil
                  (svref ends r) nil)
            (push r globals)
            (incf next)))))
    (dotimes (i (length code))
      (setf (svref uses i) (%mask (svref uses i) numbers)
            (svref defs i) (%mask (svref defs i) numbers)))
    (and numbers (coerce (nreverse globals) 'simple-vector))))

(defun %liveness (uses defs successors backward-p)
  "Return the mask of registers live on entry to each instruction."
  (let* ((count (length uses))
         (live-in (make-array count :initial-element 0)))
    ;; A pass from the end settles code without backward jumps at once, since
    ;; every successor of an instruction comes after it. Loops take passes
    ;; until nothing changes.
    (do ((changed t))
        ((not changed))
      (setf changed nil)
      (do ((position (1- count) (1- position)))
          ((minusp position))
        (let ((out 0))
          (dolist (next (svref successors position))
            (setf out (logior out (svref live-in next))))
          (let ((in (logior (svref uses position) (logandc2 out (svref defs position)))))
            (unless (= in (svref live-in position))
              (setf (svref live-in position) in
                    changed backward-p))))))
    live-in))

(defun %set-bits (table mask value registers)
  "Store VALUE in TABLE, a simple vector, at the register of each set bit of
MASK: the element of REGISTERS at the bit's number, or if REGISTERS is NIL,
the number itself."
  (do ((rest mask))
      ((zerop rest))
    (let ((bit (1- (integer-length rest))))
      (setf (svref table (cond (registers (svref registers bit))
                               (t bit)))
            value)
      (setq rest (logxor rest (ash 1 bit))))))

(defun %interval-boundaries (table live-in defs globals start limit step)
  "Record the first occurrence of each live or written register in TABLE.
Scan forward for interval starts and backward for ends."
  (let ((seen 0))
    (do ((i start (+ i step)))
        ((= i limit))
      (let ((new (logandc2 (logior (svref live-in i) (svref defs i)) seen)))
        (unless (zerop new)
          (%set-bits table new i globals)
          (setq seen (logior seen new)))))))

(defun %intervals (code vreg-count parameter-count)
  "Return vectors of the first and last positions at which each virtual register
is live or written."
  (let* ((count (length code))
         (labels (%label-positions code))
         (uses (make-array count))
         (defs (make-array count))
         (successors (make-array count))
         (backward-p nil)
         (starts (make-array vreg-count :initial-element nil))
         (ends (make-array vreg-count :initial-element nil)))
    (dotimes (i count)
      (let* ((instruction (svref code i))
             (next (%successors instruction i labels count)))
        (dolist (successor next)
          (when (<= successor i)
            (setq backward-p t)))
        (multiple-value-bind (used defined) (%roles instruction i)
          (setf (svref uses i) used
                (svref defs i) defined
                (svref successors i) next))))
    (let* ((globals (%register-masks code uses defs starts ends))
           (live-in (%liveness uses defs successors backward-p)))
      (%interval-boundaries starts live-in defs globals 0 count 1)
      (%interval-boundaries ends live-in defs globals (1- count) -1 -1))
    (dotimes (vreg parameter-count)
      (setf (svref starts vreg) 0
            (svref ends vreg) (or (svref ends vreg) 0)))
    (values starts ends)))

(defun %drop-ended (ranges position)
  "Return RANGES, conses whose car is where a range ends, destructively, without
those that end before POSITION."
  (let ((head (cons nil ranges)))
    (do ((previous head))
        ((null (cdr previous)) (cdr head))
      (cond ((< (car (cadr previous)) position) (setf (cdr previous) (cddr previous)))
            (t (setq previous (cdr previous)))))))

(defun %free-p (occupancy register start end)
  "True if REGISTER is free from START to END. Ranges that end before START are
dropped, since later ranges start later."
  (let ((ranges (%drop-ended (svref occupancy register) start)))
    (setf (svref occupancy register) ranges)
    (dolist (range ranges t)
      (when (<= (cdr range) end)
        (return nil)))))

(defun %occupy (occupancy register start end)
  (push (cons end start) (svref occupancy register)))

(defun %register-limit (code vreg-count)
  "Return a number of frame registers that the assignments for CODE stay below:
one for each virtual register, and the gaps below its areas."
  (let ((limit (1+ vreg-count)))
    (dotimes (position (length code) limit)
      (let ((instruction (svref code position)))
        (when (eq (first instruction) ':area-start)
          (incf limit (area-gap (second instruction))))))))

(defun %slots-fit-p (area base occupancy starts ends)
  "True if each register from BASE is free while the slot of AREA that it would
hold is live or written, which may be after the current position."
  (do ((slots (area-slots area) (rest slots))
       (register base (1+ register)))
      ((null slots) t)
    (let ((start (svref starts (first slots)))
          (end (svref ends (first slots))))
      ;; Unlike %FREE-P, do not drop ranges: START may be in the future.
      (when start
        (dolist (range (svref occupancy register))
          (when (and (>= (car range) start) (<= (cdr range) end))
            (return-from %slots-fit-p nil)))))))

(defun %area-base (area active occupancy starts ends)
  "Return the lowest base at which the slots of AREA fit. An ordinary call
needs room for its header above every active range reaching the call.
Above all active ranges the only reservations are slots of enclosing
areas that will be filled after this one is used."
  (let ((gap (area-gap area))
        (use (area-use area))
        (highest -1)
        (lasting -1))
    (dolist (range active)
      (setq highest (max highest (cdr range)))
      (when (and use (>= (car range) use))
        (setq lasting (max lasting (cdr range)))))
    (let ((top (+ highest 1 gap)))
      (do ((base (if (zerop gap) 0 (+ lasting 1 gap)) (1+ base)))
          ((or (= base top) (%slots-fit-p area base occupancy starts ends)) base)))))

(defun %assign (code vreg-count parameter-count starts ends &optional fixed)
  "Assign a frame register to every virtual register with a live range, and to
each virtual register of FIXED, a list of (vreg register), its register.
Return the vector of assignments."
  (let ((registers (make-array vreg-count :initial-element nil))
        (occupancy (make-array (%register-limit code vreg-count) :initial-element nil))
        (by-start (make-array (length code) :initial-element '()))
        (active '()))
    (dotimes (vreg parameter-count)
      (setf (svref registers vreg) vreg)
      (%occupy occupancy vreg 0 (svref ends vreg))
      (push (cons (svref ends vreg) vreg) active))
    (dolist (entry fixed)
      (destructuring-bind (vreg register) entry
        (setf (svref registers vreg) register)
        (%occupy occupancy register (svref starts vreg) (svref ends vreg))
        (push (cons (svref ends vreg) register) active)))
    (do ((vreg (1- vreg-count) (1- vreg)))
        ((< vreg parameter-count))
      (when (and (svref starts vreg) (not (svref registers vreg)))
        (push vreg (svref by-start (svref starts vreg)))))
    (dotimes (position (length code))
      (let ((instruction (svref code position)))
        (when (eq (first instruction) ':area-start)
          (setq active (%drop-ended active position))
          (let* ((area (second instruction))
                 (register (%area-base area active occupancy starts ends)))
            (setf (area-base area) register)
            (dolist (slot (area-slots area))
              (setf (svref registers slot) register)
              (when (svref starts slot)
                (%occupy occupancy register (svref starts slot) (svref ends slot)))
              (incf register)))))
      (dolist (vreg (svref by-start position))
        (unless (svref registers vreg)
          (setf (svref registers vreg)
                (do ((register 0 (1+ register)))
                    ((%free-p occupancy register position (svref ends vreg)) register)))
          (%occupy occupancy (svref registers vreg) position (svref ends vreg)))
        (push (cons (svref ends vreg) (svref registers vreg)) active)))
    registers))

(defun %instruction-area (instruction)
  "Return the area among the operands of INSTRUCTION, or NIL."
  (dolist (operand (rest instruction) nil)
    (when (area-p operand)
      (return operand))))

(defun %map-registers (instruction function)
  "Return INSTRUCTION with each register operand outside its areas replaced by
the result of calling FUNCTION on it."
  (let ((op (first instruction)))
    (cond ((or (eq op ':label) (eq op ':area-start)) instruction)
          (t (let ((kinds (target:opcode-operands op))
                   (operands '()))
               (dolist (operand (rest instruction) (cons op (nreverse operands)))
                 (push (cond ((area-p operand) (setq kinds (cddr kinds)) operand)
                             ((let ((kind (pop kinds)))
                                (or (eq kind ':reg) (eq kind ':reg16)))
                              (funcall function operand))
                             (t operand))
                       operands)))))))

(defun %rewrite (instruction registers)
  "Return INSTRUCTION with its register operands replaced by frame registers."
  (%map-registers instruction (lambda (vreg) (svref registers vreg))))

;;;; Distant registers

(defconstant +narrow-limit+ (ash 1 (* 8 (target:operand-size ':reg)))
  "The number of frame registers that a narrow register operand can name.")

(defun %routed-p (instruction)
  "True if INSTRUCTION, with frame registers, has a register operand beyond the
narrow registers and no wide register form, so that a scratch register must
carry the operand. A wide branch widens only its displacement."
  (let* ((op (first instruction))
         (wide (target:wide-form op)))
    (and (not (eq op ':label))
         (not (and wide (member ':reg16 (target:opcode-operands wide))))
         (let ((kinds (target:opcode-operands op)))
           (dolist (operand (rest instruction) nil)
             (cond ((area-p operand) (setq kinds (cddr kinds)))
                   ((and (eq (pop kinds) ':reg) (>= operand +narrow-limit+)) (return t))))))))

(defun %route (instruction scratch)
  "Return instructions that do what INSTRUCTION, with frame registers, does, with
each of its register operands beyond the narrow registers carried by one of
the SCRATCH registers: moved there before INSTRUCTION if it reads it, and
from there after INSTRUCTION if it writes it."
  (let* ((op (first instruction))
         (kinds (target:opcode-operands op))
         (defining (%defining-index op))
         (before '())
         (after '())
         (operands '())
         (index 0))
    (dolist (operand (rest instruction))
      (cond ((area-p operand)
             (setq kinds (cddr kinds))
             (push operand operands))
            ((and (eq (pop kinds) ':reg) (>= operand +narrow-limit+))
             (let ((register (pop scratch)))
               (cond ((eql index defining) (push (list ':move register operand) after))
                     (t (push (list ':move operand register) before)))
               (push register operands)))
            (t (push operand operands)))
      (setq index (+ index 1)))
    (append (nreverse before) (list (cons op (nreverse operands))) (nreverse after))))

(defun %frame-size (registers parameter-count)
  "Return the number of frame registers that the assignments REGISTERS use, at
least PARAMETER-COUNT."
  (let ((size parameter-count))
    (dotimes (vreg (length registers) size)
      (let ((register (svref registers vreg)))
        (when (and register (>= register size))
          (setq size (1+ register)))))))

(defun %scratch-needed-p (code registers)
  "True if, with the assignments REGISTERS, an instruction of CODE needs a scratch
register to carry an operand."
  (dotimes (position (length code) nil)
    (let ((instruction (svref code position)))
      (when (and (not (eq (first instruction) ':area-start))
                 (%routed-p (%rewrite instruction registers)))
        (return t)))))

(defun %assign-with-scratch (code vreg-count parameter-count starts ends fixed-start)
  "Assign frame registers to CODE again with two more virtual registers, for
scratch registers. They get the narrow registers just above the parameters
and span all of CODE, or if FIXED-START, the two highest narrow registers from
the position FIXED-START on. Return the assignments and a list of the scratch
registers, or NIL if a scratch register is not narrow."
  (let ((wide-starts (make-array (+ vreg-count 2) :initial-element (or fixed-start 0)))
        (wide-ends (make-array (+ vreg-count 2) :initial-element (1- (length code)))))
    (replace wide-starts starts)
    (replace wide-ends ends)
    (let* ((registers (%assign code (+ vreg-count 2) parameter-count wide-starts wide-ends
                               (and fixed-start
                                    (list (list vreg-count (- +narrow-limit+ 2))
                                          (list (1+ vreg-count) (1- +narrow-limit+))))))
           (scratch (list (svref registers vreg-count) (svref registers (1+ vreg-count)))))
      (and (< (max (first scratch) (second scratch)) +narrow-limit+)
           (values registers scratch)))))

(defun %relocate-parameters (instructions vreg-count parameter-count)
  "Return INSTRUCTIONS with the parameters in the two highest narrow registers
moved, just after the first instruction, which sets up the frame, to new
virtual registers numbered from VREG-COUNT, which stand for them after that,
so that those registers can be scratch registers. Also return the number of
virtual registers and the position of the first instruction after the moves."
  (let ((renames '())
        (moves '())
        (next vreg-count))
    (dolist (parameter (list (- +narrow-limit+ 2) (1- +narrow-limit+)))
      (when (< parameter parameter-count)
        (push (cons parameter next) renames)
        (push (list ':move parameter next) moves)
        (setq next (+ next 1))))
    (values (cons (first instructions)
                  (append (nreverse moves)
                          (mapcar (lambda (instruction)
                                    (%map-registers instruction
                                                    (lambda (vreg)
                                                      (or (cdr (assoc vreg renames)) vreg))))
                                  (rest instructions))))
            next
            (1+ (length renames)))))

(defun %code-vector (instructions)
  (let ((code (make-array (length instructions)))
        (position 0))
    (dolist (instruction instructions code)
      (setf (svref code position) instruction)
      (setq position (+ position 1)))))

(defun %remove-round-trips (instructions starts ends)
  "Splice out STA R, LDA R when they span R's entire live interval. Use
virtual registers: a later instruction can reuse the same frame register."
  (let ((head (cons nil instructions))
        (position 0))
    (do ((previous head))
        ((null (cdr previous)) (cdr head))
      (let* ((store (second previous))
             (load (third previous))
             (r (second store)))
        (cond ((and (eq (first store) ':sta) (eq (first load) ':lda)
                    (= r (second load))
                    (eql (svref starts r) position)
                    (eql (svref ends r) (1+ position)))
               (setf (cdr previous) (cdddr previous))
               (incf position 2))
              (t (setq previous (cdr previous))
                 (incf position)))))))

(defun %assign-registers (instructions vreg-count parameter-count &optional relocated)
  "Assign frame registers to INSTRUCTIONS with %ASSIGN, and if an operand then
needs a scratch register, assign them again with scratch registers. If the
parameters leave no narrow register for them, as in a function with hundreds
of parameters, the two highest narrow registers become scratch registers once
%RELOCATE-PARAMETERS moves the parameters in them; RELOCATED is the position
after the moves once it has. Return the instructions, the assignments, and a
list of the scratch registers, if any."
  (let ((code (%code-vector instructions)))
    (multiple-value-bind (starts ends) (%intervals code vreg-count parameter-count)
      (let ((registers (%assign code vreg-count parameter-count starts ends)))
        (cond ((not (and (> (%frame-size registers parameter-count) +narrow-limit+)
                         (%scratch-needed-p code registers)))
               (values (%remove-round-trips instructions starts ends) registers '()))
              (t (multiple-value-bind (registers scratch)
                     (%assign-with-scratch code vreg-count parameter-count starts ends relocated)
                   (cond (scratch (values (%remove-round-trips instructions starts ends)
                                          registers scratch))
                         (t (multiple-value-bind (relocated count after)
                                (%relocate-parameters instructions vreg-count parameter-count)
                              (%assign-registers relocated count parameter-count after)))))))))))

(defun allocate-registers (instructions vreg-count parameter-count)
  "Assign frame registers to the virtual registers of INSTRUCTIONS, a list, whose
first PARAMETER-COUNT virtual registers are the parameters. Return the
instructions with frame registers and without :area-start, and the frame size."
  (multiple-value-bind (instructions registers scratch)
      (%assign-registers instructions vreg-count parameter-count)
    (let ((frame-size (%frame-size registers parameter-count))
          (result '()))
      (dolist (instruction instructions)
        (let ((area (%instruction-area instruction)))
          (when area
            (let ((top (+ (area-base area) (length (area-slots area)))))
              (when (> top frame-size)
                (setq frame-size top)))))
        (unless (eq (first instruction) ':area-start)
          (let ((rewritten (%rewrite instruction registers)))
            (cond ((and scratch (%routed-p rewritten))
                   (dolist (each (%route rewritten scratch))
                     (push each result)))
                  (t (push rewritten result))))))
      (values (nreverse result) frame-size))))