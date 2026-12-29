(defpackage #:miser-internal/compiler/type-conflicts
  (:use #:cl #:miser-internal/kernel/widetags #:miser-internal/compiler/type-facts)
  (:import-from #:miser-ext #:defglobal #:type-conflict-warning)
  (:import-from #:miser-internal/kernel/primitives #:*source-file* #:*source-position*)
  (:local-nicknames (#:ir #:miser-internal/compiler/ir)
                    (#:insn #:miser-internal/compiler/instructions)
                    (#:target #:miser-internal/compiler/target))
  (:export
   #:observe #:confirm-note #:warn-conflicts
   #:inputs #:kind #:dependent #:literal-fact #:check-class #:consume #:store #:merge-result
   #:value-result #:widetag-result #:branch-result #:test-paths
   #:control-transfer #:rejoins #:guard #:merge-guards #:rejoined-p)
  (:documentation
   "Confirming type conflicts. Ordinary propagation supplies the two
conflicting types. To warn, we must also be able to reach that assertion.
An exhaustive type dispatch can rule out an arm, and a predicate we
don't understand is not evidence that either arm can actually run.

Only confirmation needs to distinguish a free input (:ANY) from a
missing fact (NIL). A free input can take either side of a type test.
Losing information about a value cannot establish that either side is
possible. :IMPOSSIBLE excludes an edge; :OPAQUE is a test outcome we
cannot decide. None of this evidence selects instructions."))

(in-package #:miser-internal/compiler/type-conflicts)

(defglobal *kind-types*
  (let* ((u8 '(:u8))
         (u16 (cons ':rest-u16 u8))
         (u32 (cons ':rest-u32 u16))
         (nonnegative (cons ':rest-nonnegative-fixnum u32))
         (fixnums (cons ':negative-fixnum nonnegative))
         (bignums '(:negative-s64 :positive-s64 :high-u64 :outside-word))
         (integers (append bignums fixnums))
         (vectors (list* ':string-header ':vector-header
                         (remove-duplicates (mapcar 'third *vector-types*)))))
    `((:u8 (unsigned-byte 8) . ,u8)
      (:u16 (unsigned-byte 16) . ,u16)
      (:u32 (unsigned-byte 32) . ,u32)
      (:fixnum fixnum . ,fixnums)
      (:bignum bignum . ,bignums)
      (:s64 (signed-byte 64) :negative-s64 :positive-s64 . ,fixnums)
      (:u64 (unsigned-byte 64) :positive-s64 :high-u64 . ,nonnegative)
      (:integer integer . ,integers)
      (:single-float single-float #.+type-code-single-float+)
      (:double-float double-float #.+type-code-flonum+ #.+widetag-double-float+)
      (:float float #.+type-code-single-float+ #.+type-code-flonum+ #.+widetag-double-float+)
      (:number number #.+widetag-ratio+ #.+type-code-single-float+
               #.+type-code-flonum+ #.+widetag-double-float+ #.+widetag-complex-rational+
               #.+widetag-complex-single-float+ #.+widetag-complex-double-float+ . ,integers)
      (:character character #.+type-code-character+)
      (:string string #.+widetag-string+ :string-header)
      (:vector vector . ,vectors)
      (:array array :array-header . ,vectors)
      (:symbol symbol #.+widetag-symbol+ :null)
      (:non-null-symbol symbol #.+widetag-symbol+)
      (:null null :null)
      (:cons cons #.+type-code-cons+)
      (:list list #.+type-code-cons+ :null)
      (:function function #.+widetag-template+ #.+widetag-closure+ #.+widetag-funcallable-instance+)
      (:structure structure-object #.+widetag-structure-instance+)
      ,@*vector-types*))
  "Each entry gives a kind, its Lisp type and the disjoint parts it covers.
Most parts are type codes. Split symbols at NIL, array headers by rank
and element type, and integers at the limits of the VM's range checks.")

(defglobal *all-parts*
  (cons ':other (remove-duplicates (loop :for entry :in *kind-types* :append (cddr entry))))
  "The complement of a test on a free input includes unmodeled types.")

(defun inputs (entry constants &optional required-inputs)
  "Only the required parameters are unconditional inputs. A rest list,
an unsupplied parameter and a debugger's argument copy are not."
  (let ((count (or required-inputs
                   (ecase (first entry)
                     ((:entry-exact) (second entry))
                     ((:entry :debug-entry) (svref (aref constants (second entry)) 0))))))
    (loop :for r :below count :collect (cons r ':any))))

(defstruct (evidence (:constructor make-evidence (kind parts &optional dependent-p)) (:copier nil))
  "PARTS bound the possible values of KIND. DEPENDENT-P means that
something outside this model can restrict the value further. Knowing
that a length is a fixnum doesn't make every fixnum a possible length."
  (kind nil :read-only t)
  (parts nil :read-only t)
  (dependent-p nil :read-only t))

(defstruct (test (:constructor make-test (register yes no)) (:copier nil))
  "Facts about REGISTER implied by a predicate returning T or NIL.
:IMPOSSIBLE excludes an outcome. Keep these facts with the result:
OR can save it in a temporary, and NOT swaps them."
  (register nil :read-only t)
  (yes nil :read-only t)
  (no nil :read-only t))

(defun kind (fact)
  (cond ((symbolp fact) fact)
        ;; Ordinary propagation's checked structure instance.
        ((consp fact) ':structure)
        ((evidence-p fact) (evidence-kind fact))
        ((eq (test-yes fact) ':impossible) ':null)
        ((eq (test-no fact) ':impossible) ':non-null-symbol)
        (t ':symbol)))

(defun %parts (fact)
  (cond ((evidence-p fact) (evidence-parts fact))
        ((eq fact ':any) *all-parts*)
        (t (cddr (assoc (kind fact) *kind-types*)))))

(defun dependent-p (fact)
  (or (null fact) (and (evidence-p fact) (evidence-dependent-p fact))))

(defun dependent (fact)
  "Keep the upper bound, not a claim that every part can occur."
  (if (dependent-p fact) fact (make-evidence (kind fact) (%parts fact) t)))

(defun literal-fact (value kind)
  "An integer literal occupies just one part of its ordinary kind.
CONSTANT-KIND chooses the narrowest of FIXNUM, S64, U64 and INTEGER."
  (case kind
    ((:fixnum)
     (make-evidence kind (cond ((minusp value) '(:negative-fixnum))
                               ((typep value '(unsigned-byte 8)) '(:u8))
                               ((typep value '(unsigned-byte 16)) '(:rest-u16))
                               ((typep value '(unsigned-byte 32)) '(:rest-u32))
                               (t '(:rest-nonnegative-fixnum)))))
    ((:s64) (make-evidence kind (if (minusp value) '(:negative-s64) '(:positive-s64))))
    ((:u64) (make-evidence kind '(:high-u64)))
    ((:integer) (make-evidence kind '(:outside-word)))
    ((:symbol) ':non-null-symbol)
    ;; The compiler knows the format, not the immediate/boxed encoding.
    ((:double-float) (dependent kind))
    (otherwise kind)))

(defun %disjoint-p (a b)
  (let ((left (%parts a)) (right (%parts b)))
    (and left right (loop :for part :in left :never (member part right)))))

(defun observe (instruction acc facts)
  "Observe an assertion before refining the value, even when an inline
argument was substituted by a literal or shares a register. Keep the
instruction: the same source assertion can occur on different paths."
  (let* ((node (second instruction))
         (source (fifth instruction))
         (input (cond ((null source) acc)
                      ((integerp source) (register-fact source facts))
                      (t (constant-kind (ir:constant-node-value source))))))
    (when (and input (not (eq input (third instruction))))
      (let* ((type (ir:the-node-type node))
             (check (or (ir:the-node-check node) (target:type-specifier-class type))))
        (when (%disjoint-p input (checked-kind type check))
          (cons instruction input))))))

(defun warn-conflicts (conflicts)
  "Diagnose each conflicting assertion once, in source order."
  (let ((warned '()))
    (dolist (observation (nreverse conflicts))
      (let* ((node (second (car observation)))
             (contract (ir:the-node-contract node)))
        (unless (member node warned)
          (push node warned)
          (warn 'type-conflict-warning
                :declared-type (ir:the-node-type node)
                :derived-type (second (assoc (cdr observation) *kind-types*))
                :variable (unless contract (ir:the-node-name node))
                :function (and contract (ir:the-node-name node))
                :argument (and (integerp contract) contract)
                :context (cond ((eq contract ':result) ':result)
                               (contract ':argument)
                               ((ir:the-node-binding-p node) ':binding)
                               ((ir:the-node-name node) ':assignment)
                               (t ':the))
                :file *source-file* :position *source-position*))))))

;;;; Dependence and assignment

(defun %tests-register-p (fact register)
  (and (test-p fact) (eql (test-register fact) register)))

(defun %detach (test prior independent)
  "Keep the truth value, but no implication about the next value
of the subject. Only an independent result can justify both arms."
  (cond ((%disjoint-p prior (test-yes test)) ':null)
        ((%disjoint-p prior (test-no test)) ':non-null-symbol)
        (independent (kind test))
        (t (dependent test))))

(defun %replace-register (register value facts &optional overwrite)
  "Retire every test that relied on REGISTER's old possibilities.
On an overwrite, a lone saved predicate can inherit those possibilities.
Neither copying the subject nor saving several predicates about it
makes their outcomes independent."
  (let* ((prior (register-fact register facts))
         (tests (loop :for pair :in facts
                      :when (%tests-register-p (cdr pair) register) :collect pair))
         (independent (and overwrite (not (dependent-p prior)) (null (rest tests)))))
    (dolist (pair tests)
      (setq facts (assign (car pair) (%detach (cdr pair) prior independent) facts)))
    (assign register value facts)))

(defun consume (register facts)
  "A copy or a comparison takes the free choice away from REGISTER."
  (%replace-register register (dependent (register-fact register facts)) facts))

(defun store (register value acc facts guard source)
  "Transfer the possibilities to the destination, not to every copy.
ACC can also retain a test as long as it refers to the same subject.
A guarded store still depends on the guard after control rejoins."
  (when (eql source register)
    (return-from store (values acc facts)))
  (when source (setq facts (consume source facts)))
  (when (and (eq value acc) (not (test-p acc))) (setq acc (dependent acc)))
  (flet ((forget (fact)
           (if (%tests-register-p fact register)
               (%detach fact (register-fact register facts) nil)
               fact)))
    (values (forget acc)
            (%replace-register register (if guard (dependent value) (forget value)) facts t))))

;;;; Predicate results

(defun %restricted-fact (known subset &optional kind)
  "Restrict KNOWN to SUBSET, retaining any more specific result KIND."
  (cond ((null subset) ':impossible)
        ((= (length subset) (length (%parts known))) known)
        ((and kind (not (dependent-p known)) (= (length subset) (length (%parts kind)))) kind)
        (t (make-evidence (or kind (kind known)) subset (dependent-p known)))))

(defun %test-parts (known parts register &optional kind)
  "Partition KNOWN on the two outcomes of a test. Even a decided test
on a narrowed value can carry information to a join, as in
(or (integerp x) (floatp x))."
  (let ((possible (%parts known)))
    (cond ((and possible parts)
           (let ((yes (%restricted-fact known (intersection possible parts) kind))
                 (no (%restricted-fact known (set-difference possible parts))))
             (cond ((and register (evidence-p known) (not (dependent-p known)))
                    (make-test register yes no))
                   ((eq yes ':impossible) ':null)
                   ((eq no ':impossible) ':true)
                   ((dependent-p known) ':opaque)
                   (register (make-test register yes no)))))
          (t ':opaque))))

(defun widetag-result (known tag register)
  (%test-parts known (case tag
                       ((#.+widetag-symbol+) (%parts ':symbol))
                       ((#.+type-code-fixnum+) (%parts ':fixnum))
                       ((#.+widetag-bignum+) (%parts ':bignum))
                       ((#.+widetag-array-header+) '(:string-header :vector-header :array-header))
                       (otherwise (when (member tag *all-parts*) (list tag))))
               register (vector-kind tag)))

(defun %negate (result)
  (case result
    ((:true) ':null)
    ((:null) ':true)
    ((:opaque) ':opaque)
    (otherwise (when (test-p result)
                 (make-test (test-register result) (test-no result) (test-yes result))))))

(defun %truth (fact facts register)
  "NIL means either outcome is possible. :OPAQUE means we cannot tell."
  ;; A link cannot outlive its subject at a join.
  (when (and (test-p fact) (null (register-fact (test-register fact) facts)))
    (setq fact (dependent fact)))
  (cond ((null fact) ':opaque)
        ((test-p fact) fact)
        ((member ':null (%parts fact)) (%negate (%test-parts fact '(:null) register)))
        (t ':true)))

(defun %assume-test (test yes facts)
  "A branch or successful check can settle a saved predicate. Intersect
its implication with anything learned about the subject since the test."
  (let* ((r (test-register test))
         (prior (register-fact r facts))
         (fact (if yes (test-yes test) (test-no test))))
    (cond ((eq fact ':impossible) (values fact facts))
          ((null prior) (values (dependent fact) facts))
          (t (setq fact (%restricted-fact prior (intersection (%parts prior) (%parts fact))
                                         (kind fact)))
             (values fact (if (eq fact ':impossible) facts (assign r fact facts)))))))

(defun %checked-fact (known kind &optional check)
  "Intersect the possible values with those accepted by a successful
check. CHECK can be more precise than KIND, e.g. U8 rather than FIXNUM.
An empty intersection precludes normal return, unlike an unknown input."
  (let ((accepted (or (%parts check) (%parts kind)))
        (prior (%parts known)))
    (cond ((null accepted) known)
          ((test-p known)
           ;; The value of a saved predicate is T or NIL, not an
           ;; arbitrary object with the same truth value.
           (let ((yes (if (member +widetag-symbol+ accepted) (test-yes known) ':impossible))
                 (no (if (member ':null accepted) (test-no known) ':impossible)))
             (cond ((and (eq yes ':impossible) (eq no ':impossible)) ':impossible)
                   ((and (eq yes (test-yes known)) (eq no (test-no known))) known)
                   (t (make-test (test-register known) yes no)))))
          (t (%restricted-fact known (if prior (intersection prior accepted) accepted) kind)))))

(defun check-class (class acc facts producer)
  "CHECK-CLASS tests acc. When it came from a register that still
holds the value, the same restriction applies there."
  (let* ((register (insn:loaded-register producer))
         (value (%checked-fact acc (checked-kind nil class) class)))
    (when (and (test-p value)
               (or (eq (test-yes value) ':impossible) (eq (test-no value) ':impossible)))
      (multiple-value-bind (subject refined)
          (%assume-test value (eq (test-no value) ':impossible) facts)
        (when (eq subject ':impossible) (return-from check-class (values ':impossible facts)))
        (setq facts refined)))
    (values value (if (and register (not (eq value ':impossible)))
                      (assign register value facts)
                      facts))))

(defun %compound-result (node known kind)
  "The implementation of a compound check can be more restrictive than
its result kind. Even a check with no known kind constrains the value."
  (cond ((not kind) (dependent known))
        (t (let ((value (%checked-fact known kind)))
             (if (or (eq value ':impossible)
                     (equal (ir:the-node-type node) (second (assoc kind *kind-types*))))
                 value
                 (dependent value))))))

(defun confirm-note (instruction acc facts candidates guard checks)
  "Only the assertion observes the input. A class check filters the
path at CHECK-CLASS. A compound check returns the checked input, not
the last intermediate of its expansion, which can be a predicate."
  (unless (eq (first instruction) ':check-end)
    (when (eq (first instruction) ':check-start)
      (push (list* instruction acc guard) checks))
    (let ((conflict (unless guard (assoc instruction candidates)))
          (kind (third instruction))
          (target (fourth instruction))
          (trusted (sixth instruction)))
      (when (and trusted (not conflict) kind target)
        (let* ((class (target:type-specifier-class (ir:the-node-type (second instruction))))
               (prior (if (eq target ':acc) acc (register-fact target facts)))
               (refined (%checked-fact prior kind class)))
          (unless (eq refined ':impossible)
            (cond ((eq target ':acc) (setq acc refined))
                  (t (setq facts (assign target refined facts)))))))
      (return-from confirm-note
        (values acc facts conflict guard checks))))
  ;; A check on a path that did not return can have no closing
  ;; note. Match the exact opening instruction, not the IR node.
  (destructuring-bind (op start kind target source) instruction
    (declare (ignore op))
    (let ((open (member start checks :key 'first)))
      (destructuring-bind (input . outer) (rest (first open))
        (let ((value (%compound-result (second start) input kind)))
          ;; With no prior type restriction the internal branches
          ;; constrain the value, not the rest of the body.
          (when (or (null input) (eq input ':any)) (setq guard outer))
          (when (and source (not (eq value ':impossible)))
            (setq facts (assign source value facts)))
          (values (when (or (eq value ':impossible) (eq target ':acc)) value)
                  facts nil guard (rest open)))))))

(defun %comparison-result (instruction acc facts producer comparison)
  "A free input such as a loop bound can vary independently of a known
operand. Return that register as a second value: after the comparison
it is no longer free on either path. This says nothing about which
outcome was stored in a boolean variable."
  (let* ((op (first instruction))
         (register (second instruction))
         (left (register-fact register facts))
         (identity (member op '(:eq :eql :jump-if-eq :jump-if-not-eq))))
    (cond ((eq instruction (car comparison)) (cdr comparison))
          ((and identity (eq acc ':null)) (%negate (%truth left facts register)))
          ((and identity (eq left ':null)) (%negate (%truth acc facts (insn:loaded-register producer))))
          ((and identity (%disjoint-p left acc)) ':null)
          ((or (dependent-p left) (dependent-p acc)) ':opaque)
          (t (let ((free (cond ((eq left ':any) register)
                               ((eq acc ':any) (insn:loaded-register producer))))
                   (other (if (eq left ':any) acc left))
                   (domain (if (eq op ':compare-characters) ':character ':number)))
               (if (and free (not (eq other ':any))
                        (or identity (subsetp (%parts other) (%parts domain))))
                   (values nil free)
                   ':opaque))))))

(defun %class-result (known class &optional register)
  (cond ((eq class ':t) ':true)
        ((test-p known)
         (case class
           ((:symbol :headered) ':true)
           ((:list :null) (%negate known))
           (otherwise ':null)))
        (t (%test-parts known (%parts class) register (checked-kind nil class)))))

(defun %predicate-value (result)
  "As a value, a predicate returns a symbol even when we can't decide
the outcome. Keep any implications for a subsequent branch."
  (case result
    ((:true) ':non-null-symbol)
    ((:opaque) (dependent ':symbol))
    ((nil) ':symbol)
    (otherwise result)))

(defun %call-result (instruction constants facts producer)
  "Only recognized predicates provide evidence. The last argument
of a global call is still in acc when its area has been filled."
  (let* ((slots (insn:area-slots (third instruction)))
         (input (register-fact (first slots) facts))
         (name (aref constants (second instruction)))
         (unary (and slots (null (rest slots))))
         (type (cond (unary (case name
                              ((stringp miser-internal/types/deftype:string-array-p) 'string)
                              ((floatp) 'float)))
                     ((and (eq name 'typep) (second slots) (null (cddr slots))
                           (eq (first producer) ':lda-const))
                      (aref constants (second producer)))))
         (class (and type (target:type-specifier-class type))))
    (cond (class (%predicate-value (%class-result input class)))
          ((member type '(string base-string float))
           (let ((tested (checked-kind type nil)))
             (%predicate-value (%test-parts input (%parts tested)
                                            (and unary (insn:loaded-register producer)) tested)))))))

(defun value-result (instruction constants producer acc facts result comparison)
  "A literal or a copy can establish which parts are attainable. For
other computations RESULT is only an upper bound, even on free inputs.
The second value, if any, names a consumed free input."
  (case (first instruction)
    ((:lda-t) ':non-null-symbol)
    ((:lda-const) (literal-fact (aref constants (second instruction)) result))
    ((:values) (if (insn:area-slots (second instruction)) result ':null))
    ((:typep-class)
     (%predicate-value (%class-result acc (target:type-class-name (second instruction))
                                      (insn:loaded-register producer))))
    ((:struct-typep) (if (%disjoint-p acc ':structure) ':null (dependent ':symbol)))
    ((:eq :eql :num-eq :less :greater :less-eq :greater-eq :compare-characters)
     (multiple-value-bind (outcome consumed)
         (%comparison-result instruction acc facts producer comparison)
       (values (%predicate-value outcome) consumed)))
    ((:not) (%predicate-value (%negate (%truth acc facts (insn:loaded-register producer)))))
    ((:call-global) (%call-result instruction constants facts producer))
    ((:cons) ':cons)
    (otherwise (dependent result))))

(defun %switch-hit (key selector)
  "A matching key must have the selector's type, but even a key of
that type can miss the table."
  (let ((class (typecase selector
                 (integer ':fixnum)
                 (character ':character)
                 (simple-vector (if (svref selector 0) ':structure ':symbol)))))
    (if (%disjoint-p key class) ':null ':opaque)))

(defun branch-result (instruction constants producer acc facts comparison)
  "Return the outcome and, as for VALUE-RESULT, any consumed input."
  (case (first instruction)
    ((:switch) (%switch-hit acc (aref constants (second instruction))))
    ((:jump-if-nil :jump-if-not-nil) (%truth acc facts (insn:loaded-register producer)))
    ((:jump-if-eq :jump-if-not-eq) (%comparison-result instruction acc facts producer comparison))))

;;;; Splitting and rejoining paths

(defun %test-edge (test truth tests-acc acc facts)
  (let ((yes (eq truth ':true)))
    (multiple-value-bind (fact refined) (%assume-test test yes facts)
      (unless (eq fact ':impossible)
        ;; Testing a list or symbol directly leaves that value in
        ;; acc. Only a predicate produces a boolean.
        (cons (cond ((not tests-acc) acc)
                    ((not (test-p acc)) fact)
                    (yes (make-test (test-register test) fact ':impossible))
                    (t (make-test (test-register test) ':impossible fact)))
              refined)))))

(defun test-paths (result op acc facts)
  "Return entries for the taken and fall-through edges, NIL if unreachable.
An EQ branch leaves its right operand in the accumulator, not a boolean."
  (let ((positive (member op '(:jump-if-not-nil :jump-if-eq)))
        (tests-acc (member op '(:jump-if-nil :jump-if-not-nil))))
    (flet ((edge (truth)
             (cond ((eq result truth) (cons acc facts))
                   ((test-p result) (%test-edge result truth tests-acc acc facts)))))
      (values (edge (if positive ':true ':null))
              (edge (if positive ':null ':true))))))

(defun %merge-fact (a b)
  "Union the possible parts. If they differ, which part is attainable
depends on the incoming edge. Return A itself when it didn't change."
  (cond ((eq a b) a)
        ((eq a ':impossible) b)
        ((eq b ':impossible) a)
        ((or (null a) (null b)) nil)
        (t (let* ((left (%parts a))
                  (right (%parts b))
                  (kind (or (common-kind (kind a) (kind b)) ':any))
                  (covers (subsetp right left))
                  (dependent (or (dependent-p a) (dependent-p b)
                                 (not covers) (not (subsetp left right)))))
             (if (and covers (eq kind (kind a)) (eq dependent (dependent-p a)))
                 a
                 (make-evidence kind (union left right) dependent))))))

(defun merge-result (a b)
  "Two predicates on the same subject can be joined outcome by
outcome. Otherwise the value can still have a known type, but we
lost the relation that justified a particular outcome."
  (cond ((eq a b) a)
        ((and (test-p a) (%tests-register-p b (test-register a)))
         (let ((yes (%merge-fact (test-yes a) (test-yes b)))
               (no (%merge-fact (test-no a) (test-no b))))
           (cond ((and (eq yes (test-yes a)) (eq no (test-no a))) a)
                 ((or (eq yes ':impossible) (eq no ':impossible) (%disjoint-p yes no))
                  (make-test (test-register a) yes no))
                 (t (dependent ':symbol)))))
        (t (%merge-fact (if (test-p a) (dependent a) a)
                        (if (test-p b) (dependent b) b)))))

(defun %common-tail (a b)
  "Find the common suffix of two chains of (reverse-order label . tail)."
  (loop :until (eq a b)
        :do (cond ((or (null a) (null b)) (return nil))
                  ((> (car a) (car b)) (setq a (cddr a)))
                  (t (setq b (cddr b))))
        :finally (return a)))

(defun control-transfer (instruction constants)
  "Only for confirming a warning: a standard non-returning call
cannot lead to a later assertion or rejoin an opaque branch."
  (let ((op (first instruction)))
    (if (and (member op '(:call-global :tail-call-global))
             (member (aref constants (second instruction)) '(error abort invoke-debugger)))
        ':exit
        (insn:control-transfer op))))

(defun rejoins (instructions constants label-count)
  "Map branches to the chain of labels every successor must reach. Walking
backwards, each label prepends itself to the chain of labels that must
follow it. A branch keeps only the suffix common to all its destinations,
including fall-through. Treat a back edge as a possible exit: the loop
need not finish."
  (let ((chains (make-array label-count :initial-element nil))
        (joins (make-hash-table :test 'eq))
        (checks '())
        (next nil)
        (order 0))
    (dolist (instruction (reverse instructions) joins)
      (let* ((transfer (control-transfer instruction constants))
             (target (insn:branch-targets instruction transfer)))
        (cond ((eq (first instruction) ':check-end)
               (push (cons (second instruction) next) checks))
              ;; A generated error arm is not an exit from a surrounding
              ;; source conditional. Keep it local to the check.
              ((eq instruction (caar checks)) (setq next (cdr (pop checks))))
              ((eq (first instruction) ':label)
               (setq next (list* (incf order) (second instruction) next))
               (setf (svref chains (second instruction)) next))
              ((insn:terminator-p transfer)
               (setq next (and target (svref chains target))))
              (target
               (cond ((eq transfer ':switch)
                      (dolist (label target)
                        (setq next (%common-tail next (svref chains label)))))
                     (t (setq next (%common-tail next (svref chains target)))))
               (when next (setf (gethash instruction joins) next))))))))

(defun guard (outer instruction rejoins)
  "A path remains conditional until the last outstanding rejoin.
Chains are numbered backwards, with zero for no rejoin."
  (let ((end (gethash instruction rejoins '(0 :exit))))
    (if (and outer (< (first outer) (first end))) outer end)))

(defun merge-guards (a b)
  "One unguarded path suffices. If both are guarded, the first
rejoin releases one path, even when the other never rejoins."
  (and a b (if (>= (first a) (first b)) a b)))

(defun rejoined-p (guard label)
  (eql (second guard) label))
