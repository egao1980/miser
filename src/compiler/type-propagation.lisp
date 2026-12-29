(defpackage #:miser-internal/compiler/type-propagation
  (:use #:cl #:miser-internal/compiler/type-facts)
  (:import-from #:miser-ext #:defglobal)
  (:local-nicknames (#:insn #:miser-internal/compiler/instructions)
                    (#:conflict #:miser-internal/compiler/type-conflicts)
                    (#:target #:miser-internal/compiler/target))
  (:export #:specialize)
  (:documentation
   "Forward propagation on virtual registers, before frame allocation.
The ordinary pass follows every edge and records operand kinds and
possible conflicts. Only a possible conflict warrants checking which
edges are feasible. That second pass can veto warnings but has no say
in instruction selection: even a dead arm needs its virtual operations
lowered and its checks intact. Neither pass changes the instructions."))

(in-package #:miser-internal/compiler/type-propagation)

;;;; Label entries and convergence

(defstruct (entry (:constructor make-entry (acc facts guard)) (:copier nil) (:predicate nil))
  "The accumulator, sparse register facts and, during confirmation only,
the earliest point at which an incoming path is no longer conditional."
  acc facts guard)

(defstruct (flow (:constructor make-flow (instructions entries visited vreg-count candidates
                                          &optional entry-label required-inputs))
                 (:copier nil) (:predicate nil))
  "One entry per label, NIL until reached. A back edge that changes an
already visited entry requires another pass over the instructions."
  (instructions nil :read-only t)
  (entries nil :read-only t)
  (visited nil :read-only t)
  (vreg-count 0 :read-only t)
  (candidates nil :read-only t)
  (entry-label nil :read-only t)
  (required-inputs nil :read-only t)
  scratch changed rejoins)

(defun %merge-facts (flow old incoming)
  "Merge in linear time, returning OLD itself when unchanged. Use one
scratch vector for all labels, clearing only the registers touched."
  (when (or (null old) (null incoming)) (return-from %merge-facts nil))
  (when (eq old incoming) (return-from %merge-facts old))
  (let ((confirm (flow-candidates flow))
        (scratch (or (flow-scratch flow)
                     (setf (flow-scratch flow)
                           (make-array (flow-vreg-count flow) :initial-element nil))))
        (changed nil))
    (dolist (pair incoming)
      (setf (svref scratch (car pair)) (cdr pair)))
    (dolist (pair old)
      (let* ((r (car pair)) (a (cdr pair)) (b (svref scratch r)))
        (unless (eq a b)
          (let ((common (if confirm (conflict:merge-result a b) (common-kind a b))))
            (setf (svref scratch r) common)
            (unless (eq common a) (setq changed t))))))
    (let ((result (if changed
                      (loop :for pair :in old
                            :for common := (svref scratch (car pair))
                            :when common
                              :collect (if (eq common (cdr pair)) pair (cons (car pair) common)))
                      old)))
      (dolist (pair incoming result)
        (setf (svref scratch (car pair)) nil)))))

(defun %join (flow label acc facts guard)
  "Merge this edge into LABEL. A value chosen under a guard still
depends on it at the join, even when control no longer does."
  (let* ((entries (flow-entries flow))
         (entry (svref entries label)))
    ;; During confirmation, an external call always reaches a function-entry
    ;; label directly with free inputs; back edges cannot make it less reachable.
    (when (and entry (eql label (flow-entry-label flow)))
      (return-from %join))
    (when guard (setq acc (conflict:dependent acc)))
    (cond ((null entry)
           (setf (svref entries label) (make-entry acc facts guard)))
          (t (unless (eq acc (entry-acc entry))
               (setq acc (if (flow-candidates flow)
                             (conflict:merge-result (entry-acc entry) acc)
                             (common-kind (entry-acc entry) acc))))
             (setq facts (%merge-facts flow (entry-facts entry) facts))
             (when guard
               (setq guard (conflict:merge-guards (entry-guard entry) guard)))
             (when (and (eq acc (entry-acc entry)) (eq facts (entry-facts entry))
                        (eq (entry-guard entry) guard))
               (return-from %join))
             (setf (entry-acc entry) acc (entry-facts entry) facts (entry-guard entry) guard)))
    (when (svref (flow-visited flow) label)
      (setf (flow-changed flow) t))))

;;;; Transfers

(defun %value-kinds (instruction constants acc facts)
  "Return the ordinary result kind and, separately, the vector or common
numeric operand kind. A fixnum product can be a bignum. Conversely a
byte load yields a fixnum without needing a different instruction."
  (let ((op (first instruction)) (arg (second instruction)))
    (case op
      ((:lda-const) (constant-kind (aref constants arg)))
      ((:lda-t) ':symbol)
      ((:vector-length :byte-ref :byte-length :char-code :header-info :type-code)
       ':fixnum)
      ((:values) (register-fact (first (insn:area-slots arg)) facts))
      ((:allocate-vector :dx-allocate-vector) (vector-kind arg))
      ((:schar :code-char) ':character)
      ((:vector-call)
       (ecase (aref constants arg)
         ((length) (and (direct-vector-p (conflict:kind acc)) ':fixnum))
         ((char)
          (let ((vector (first (insn:area-slots (third instruction)))))
            (and (eq (conflict:kind (register-fact vector facts)) ':simple-string) ':character)))))
      ((:aref1)
       (let ((vector (conflict:kind (register-fact arg facts))))
         (values (element-kind vector) vector)))
      ((:add :sub :mul :logand :logior :logxor)
       (let ((kind (conflict:kind acc)))
         (when (and kind (eq kind (conflict:kind (register-fact arg facts))))
           (values (case op
                     ((:add :sub :mul) (when (member kind '(:single-float :double-float)) kind))
                     (otherwise (when (member kind '(:fixnum :s64 :u64)) kind)))
                   kind)))))))

(defglobal *typed-ops*
  '((:fixnum (:add . :add-fx) (:sub . :sub-fx) (:mul . :mul-fx))
    (:single-float (:add . :add-f32) (:sub . :sub-f32) (:mul . :mul-f32))
    (:double-float (:add . :add-f64) (:sub . :sub-f64) (:mul . :mul-f64))
    (:word (:add . :add-word) (:sub . :sub-word) (:mul . :mul-word)
           (:logand . :logand-word) (:logior . :logior-word) (:logxor . :logxor-word))
    (:simple-string (:aref1 . :schar))
    (:simple-vector (:aref1 . :svref))
    (:single-float-vector (:aref1 . :aref1-f32))
    (:double-float-vector (:aref1 . :aref1-f64)))
  "Opcodes selected by operand kind. WORD takes an additional class
operand that distinguishes signed and unsigned inputs.")

(defun %record-site (sites tail result operand acc facts)
  "Record (tail . replacement) without editing the instruction stream.
Only virtual operations need an entry when the replacement is NIL:
they must expand to their generic implementations."
  (let* ((instruction (first tail)) (op (first instruction)) (arg (second instruction)))
    (case op
      ((:vector-call)
       (acons tail (case result
                     ((:character) (list ':schar (first (insn:area-slots (third instruction)))))
                     ((:fixnum) (list ':vector-length)))
              sites))
      ((:compare-characters)
       (acons tail (when (and (eq (fourth instruction) ':num-eq) (eq acc ':character)
                              (eq (register-fact arg facts) ':character))
                     (list ':eq arg))
              sites))
      ((:eql)
       (if (or (identity-kind-p acc) (identity-kind-p (register-fact arg facts)))
           (acons tail (list ':eq arg) sites)
           sites))
      (otherwise
       (let* ((word (member operand '(:s64 :u64)))
              (ops (cdr (assoc (if word ':word operand) *typed-ops*)))
              (new (cdr (assoc op ops))))
         (if new
             (acons tail (if word (list new arg (target:type-class operand)) (list new arg)) sites)
             sites))))))

(defun %structure-access (tail before constants sites facts)
  "Note that the STRUCT-REF or STRUCT-SET at TAIL, on normal completion,
has accepted its instance as one of its structure. If another has done
so on every path here, record the replacement that tests only what
keeps the access within the instance. STRUCT-REF names its instance only
through the load at BEFORE, which the replacement absorbs."
  (destructuring-bind (op . operands) (first tail)
    (let* ((set (eq op ':struct-set))
           (register (cond (set (first operands))
                           (before (insn:loaded-register (first before)))))
           (name (aref constants (if set (second operands) (first operands))))
           (index (if set (third operands) (second operands)))
           (known (and register (register-fact register facts))))
      (cond ((null register))
            ((checked-instance-p known name)
             (setq sites (acons (if set tail before)
                                (list (if set ':instance-set ':instance-ref) register index)
                                sites)))
            (t (setq facts (assign register (checked-instance name known) facts))))
      (values sites facts))))

(defun %store (instruction producer acc facts confirm guard)
  (flet ((store (register value source)
           (cond (confirm
                  (multiple-value-setq (acc facts)
                    (conflict:store register value acc facts guard source)))
                 (t (setq facts (assign register value facts))))))
    (declare (inline store))
    (let ((arg (second instruction)))
      (ecase (first instruction)
        ((:sta) (store arg acc (and confirm (insn:loaded-register producer))))
        ((:move) (store (third instruction) (register-fact arg facts) arg))
        ((:mv-bind)
         ;; Forward each explicit value, including ownership of a saved
         ;; test. An unknown producer tells us nothing about secondaries.
         (let* ((explicit (and confirm (eq (first producer) ':values)))
                (sources (and explicit (insn:area-slots (second producer))))
                (primary (and confirm acc)))
           (setq acc nil)
           (loop :for r :in (insn:area-slots arg)
                 :for source := (pop sources)
                 :for value := primary :then (cond (source (register-fact source facts))
                                                   (explicit ':null))
                 :do (store r value source))))))
    (values acc facts)))

(defun %note (instruction acc facts)
  "Observe the input before learning what normal completion establishes.
A trusted unchecked note at SAFETY 0 is ignored if it conflicts with the
inferred input type, and never weakens a more specific inferred type."
  (let* ((kind (third instruction))
         (target (fourth instruction))
         (trusted (sixth instruction))
         (conflict (unless (eq (first instruction) ':check-end)
                     (conflict:observe instruction acc facts))))
    (when (and kind (not (and trusted conflict)))
      (let ((prior (cond ((eq target ':acc) acc)
                         (target (register-fact target facts)))))
        (unless (and trusted prior (target:subclass-p prior kind))
          (cond ((eq target ':acc) (setq acc kind))
                (target (setq facts (assign target kind facts)))))))
    (values acc facts conflict)))

(defun %test (tail constants producer acc confirm)
  "Return a branch and the (register . kind) its success establishes.
For a widetag test, confirmation can follow (comparison . outcome)
through a temporary even if no branch immediately follows it."
  (let ((r (insn:loaded-register producer)))
    (case (caar tail)
      ((:typep-class)
       (when (and (not confirm) r (member (caadr tail) '(:jump-if-nil :jump-if-not-nil)))
         (let* ((class (target:type-class-name (second (first tail))))
                (kind (refinement acc class)))
           (when kind
             (values (second tail) (cons r kind))))))
      ((:type-code)
       (let* ((store (second tail)) (load (third tail)) (test (fourth tail))
              (tag (case (first load)
                     ((:lda-fixnum) (second load))
                     ((:lda-const) (aref constants (second load))))))
         (when (and (integerp tag) (eq (first store) ':sta) (not (eql (second store) r))
                    (eql (second store) (second test))
                    (member (first test) '(:eq :num-eq :jump-if-eq :jump-if-not-eq)))
           (let* ((kind (and (not confirm) r (vector-kind tag)))
                  (branch (cond ((member (first test) '(:jump-if-eq :jump-if-not-eq)) test)
                                ((member (first (fifth tail)) '(:jump-if-nil :jump-if-not-nil))
                                 (fifth tail)))))
             (values branch (and kind (cons r kind))
                     (when confirm (cons test (conflict:widetag-result acc tag r)))))))))))

(defun %branch (flow instruction transfer result refinement acc facts guard)
  "Visit the taken edges and return the state of the fall-through edge."
  (let ((target (insn:branch-targets instruction transfer)))
    (cond ((insn:terminator-p transfer)
           (when target (%join flow target acc facts guard))
           (return-from %branch (values nil nil nil nil)))
          ((eq transfer ':landing)
           ;; An exit can replace all the values, but it cannot land
           ;; here without first reaching the setup.
           (%join flow target nil nil guard)
           (let ((index (insn:defining-index (first instruction))))
             (when index (setq facts (assign (nth index (rest instruction)) nil facts)))))
          ((eq transfer ':switch)
           (unless (eq result ':null)
             (dolist (label target) (%join flow label acc facts guard))))
          ((eq result ':opaque) (%join flow target acc facts guard))
          (result
           (multiple-value-bind (taken next) (conflict:test-paths result (first instruction) acc facts)
             (when taken (%join flow target (car taken) (cdr taken) guard))
             (return-from %branch (values next (car next) (cdr next) guard))))
          (refinement
           (let ((success (assign (car refinement) (cdr refinement) facts)))
             (cond ((member (first instruction) '(:jump-if-nil :jump-if-not-eq))
                    (%join flow target acc facts guard)
                    (setq facts success))
                   (t (%join flow target acc success guard)))))
          (t (%join flow target acc facts guard))))
  (values t acc facts guard))

(defun %rejoins (flow constants)
  (or (flow-rejoins flow)
      (setf (flow-rejoins flow)
            (conflict:rejoins (flow-instructions flow) constants (length (flow-entries flow))))))

(defun %enter (flow label reachable acc facts guard)
  (when reachable (%join flow label acc facts guard))
  (let ((entry (svref (flow-entries flow) label)))
    (setf (svref (flow-visited flow) label) t)
    (when entry
      (let ((guard (entry-guard entry)))
        (values t (entry-acc entry) (entry-facts entry)
                (and guard (not (conflict:rejoined-p guard label)) guard))))))

(defun %scan (instructions constants &optional flow)
  "Walk the instructions once. Straight-line code needs no label state."
  (let* ((candidates (and flow (flow-candidates flow)))
         (facts (and candidates (conflict:inputs (first instructions) constants
                                                 (flow-required-inputs flow))))
         (reachable t) (acc nil) (guard nil) (checks '())
         (branch nil) (refinement nil) (comparison nil)
         (sites '()) (conflicts '()))
    (do ((tail instructions (rest tail))
         (before nil tail)
         ;; Only confirmation follows the producer through intervening
         ;; instructions. Specialization requires an adjacent load.
         (producer nil (if (and candidates (eq (insn:accumulator-effect (caar tail)) ':preserve))
                           producer
                           (first tail))))
        ((null tail) (values conflicts sites))
      (let* ((instruction (first tail)) (op (first instruction)) (arg (second instruction))
             (transfer (cond (candidates (conflict:control-transfer instruction constants))
                             (flow (insn:control-transfer op)))))
        (cond ((eq op ':label)
               (multiple-value-setq (reachable acc facts guard)
                 (%enter flow arg reachable acc facts guard)))
              ((not reachable))
              (transfer
               (multiple-value-bind (result consumed)
                   (when candidates
                     (conflict:branch-result instruction constants producer acc facts comparison))
                 (when consumed
                   (setq facts (conflict:consume consumed facts)
                         acc (conflict:dependent acc)))
                 (when (eq result ':opaque)
                   (setq guard (conflict:guard guard instruction (%rejoins flow constants))))
                 (multiple-value-setq (reachable acc facts guard)
                   (%branch flow instruction transfer result
                            (and (eq instruction branch) refinement) acc facts guard))))
              ((eq op ':lda) (setq acc (register-fact arg facts)))
              ((eq op ':lda-nil) (setq acc ':null))
              ((eq op ':lda-fixnum)
               (setq acc (if candidates (conflict:literal-fact arg ':fixnum) ':fixnum)))
              ((or (eq op ':area-start) (eq op ':dx-save) (eq op ':dx-restore)))
              ((eq op ':check-class)
               (when candidates
                 (multiple-value-setq (acc facts)
                   (conflict:check-class (target:type-class-name arg) acc facts producer))
                 (when (eq acc ':impossible) (setq reachable nil))))
              ((or (eq op ':sta) (eq op ':move) (eq op ':mv-bind))
               (multiple-value-setq (acc facts)
                 (%store instruction producer acc facts candidates guard)))
              ((insn:type-note-p op)
               (multiple-value-bind (value updated conflict active open)
                   (if candidates
                       (conflict:confirm-note instruction acc facts candidates guard checks)
                       (%note instruction acc facts))
                 (when conflict (push conflict conflicts))
                 (setq acc value facts updated guard active checks open)
                 (when (eq acc ':impossible) (setq reachable nil))))
              ((and (not candidates) (or (eq op ':struct-ref) (eq op ':struct-set)))
               (multiple-value-setq (sites facts)
                 (%structure-access tail before constants sites facts))
               (setq acc nil))
              (t
               (when (or (eq op ':typep-class) (eq op ':type-code))
                 (multiple-value-setq (branch refinement comparison)
                   (%test tail constants producer acc candidates)))
               (multiple-value-bind (result operand) (%value-kinds instruction constants acc facts)
                 (cond (candidates
                        (multiple-value-bind (value consumed)
                            (conflict:value-result instruction constants producer
                                                   acc facts result comparison)
                          (when consumed (setq facts (conflict:consume consumed facts)))
                          (setq acc value)))
                       (t
                        (when (or operand (eq op ':vector-call)
                                  (eq op ':compare-characters) (eq op ':eql))
                          (setq sites (%record-site sites tail result operand acc facts)))
                        (setq acc result))))))))))

(defun %infer (instructions constants label-count vreg-count
               &optional candidates entry-label required-inputs)
  "Keep only the conclusions of a scan with stable label entries. In
particular the first trip around a loop cannot justify a rewrite."
  (when (and (zerop label-count) (not candidates))
    (return-from %infer (%scan instructions constants)))
  (let ((flow (make-flow instructions (make-array label-count :initial-element nil)
                         (make-array label-count :initial-element nil) vreg-count candidates
                         (and candidates entry-label) required-inputs)))
    (loop
      (multiple-value-bind (conflicts sites) (%scan instructions constants flow)
        (unless (flow-changed flow) (return (values conflicts sites)))
        (fill (flow-visited flow) nil)
        (setf (flow-changed flow) nil)))))

;;;; Lowering

(defun %lower-vector-call (tail replacement)
  "Replace a call by a single-value operation if possible. Otherwise
complete its original argument area, preserving tail calls."
  (destructuring-bind (op index area start context) (first tail)
    (declare (ignore op))
    (let* ((slots (insn:area-slots area))
           (last (car (last slots))))
      (cond ((null replacement)
             (setf (first tail) (list ':sta last))
             (push (list (if (eq context ':tail) ':tail-call-global ':call-global) index area)
                   (rest tail)))
            (t
             ;; The first argument of CHAR is now an ordinary virtual
             ;; register, still saved before the index was evaluated.
             (setf (second start) nil
                   (first tail) replacement)
             (case context
               ;; An assertion on the result can precede the return.
               ((:tail) (setf (first (find ':return-mv (rest tail) :key 'first)) ':return))
               ((:mv)
                (let ((result (insn:make-area (list last) 0)))
                  (setf (rest tail) (list* (list ':area-start result) (list ':sta last)
                                           (list ':values result) (rest tail)))))))))))

(defun %lower-character-comparison (tail)
  "Check both arguments in the usual order before comparing their codes."
  (destructuring-bind (op left code comparison) (first tail)
    (declare (ignore op))
    (setf (first tail) (list ':char-code)
          (rest tail) (list* (list ':sta code) (list ':lda left)
                             (list ':char-code) (list comparison code) (rest tail)))))

(defun %word-op-p (op)
  (rassoc op (cdr (assoc ':word *typed-ops*))))

(defun %right-op (op)
  (case op
    ((:add-f32) ':add-right-f32)
    ((:sub-f32) ':sub-right-f32)
    ((:mul-f32) ':mul-right-f32)
    ((:add-f64) ':add-right-f64)
    ((:sub-f64) ':sub-right-f64)
    ((:mul-f64) ':mul-right-f64)))

(defun %combine-operands (instructions vreg-count words floats)
  "Expose single-use intermediates before allocation. Count occurrences
only on the first match. Pairing word loads preserves the counts, and
eliminating a float temporary changes only its own count."
  (let ((counts nil))
    (flet ((single-use-p (store use)
             (when (eql (second store) (second use))
               (unless counts
                 (setq counts (insn:register-occurrences instructions vreg-count)))
               (= 2 (svref counts (second store))))))
      (declare (inline single-use-p))
      ;; The engines may omit the store only when consuming the entire pair.
      (when words
        (loop :for tail :on instructions
              :for (left store index right use) := tail
              :when (and (eq (first left) ':aref1) (eq (first store) ':sta)
                         (eq (first index) ':lda) (eq (first right) ':aref1)
                         (%word-op-p (first use)) (single-use-p store use))
                :do (setf (second tail) (list ':stld-arg (second store) (second index))
                          (cddr tail) (cdddr tail))))
      ;; Keep the left operand in acc. For a literal right operand, use
      ;; the temporary to hold the literal before the left expression.
      (when floats
        (loop :for tail :on instructions
              :for (start producer store load use) := tail
              :for right := (and (eq (first store) ':sta) (%right-op (first use)))
              :when (and right (member (first load) '(:lda :lda-const)) (single-use-p store use))
                :do (cond ((eq (first load) ':lda)
                           (setf (first use) right
                                 (second use) (second load)
                                 (cddr tail) (cddddr tail)))
                          ((and (member (first start) '(:lda :lda-const))
                                (%right-op (first producer)))
                           (setf (first tail) load
                                 (second tail) store
                                 (third tail) start
                                 (fourth tail) producer
                                 (first use) right))))))))

(defun %obsolete-p (instruction)
  "Remove type notes and the area markers of calls replaced by direct operations."
  (or (insn:type-note-p (first instruction))
      (and (eq (first instruction) ':area-start) (null (second instruction)))))

(defun %lower (instructions sites vreg-count)
  (let ((floats nil) (words nil))
    (dolist (site sites)
      (let ((tail (car site)) (replacement (cdr site)))
        (case (caar tail)
          ((:vector-call) (%lower-vector-call tail replacement))
          ((:compare-characters)
           (if replacement (setf (first tail) replacement) (%lower-character-comparison tail)))
          ((:lda)
           ;; INSTANCE-REF reads the register that this load put in acc
           ;; for the STRUCT-REF after it.
           (setf (first tail) replacement
                 (rest tail) (cddr tail)))
          (otherwise
           (setf (first tail) replacement)
           (cond ((%right-op (first replacement)) (setq floats t))
                 ((%word-op-p (first replacement)) (setq words t)))))))
    (setq instructions (delete-if #'%obsolete-p instructions))
    (when (or words floats)
      (%combine-operands instructions vreg-count words floats))
    instructions))

(defun specialize (instructions constants label-count vreg-count
                   &optional entry-label required-inputs)
  "Select operations in the virtual INSTRUCTIONS and remove compiler notes
before allocation."
  (multiple-value-bind (conflicts sites) (%infer instructions constants label-count vreg-count)
    (when conflicts
      (conflict:warn-conflicts (%infer instructions constants label-count vreg-count
                                       conflicts entry-label required-inputs)))
    (%lower instructions sites vreg-count)))
