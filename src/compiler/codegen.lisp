(defpackage #:miser-internal/compiler/codegen
  (:use #:cl #:miser-internal/compiler/ir)
  (:import-from #:miser-internal/compiler/convert #:runtime-check-type)
  (:import-from #:miser-internal/compiler/type-facts #:checked-kind)
  (:import-from #:miser-internal/kernel/early-macros #:source-tracking-for-debug-p)
  (:import-from #:miser-internal/kernel/primitives #:*source-file* #:*source-position*)
  (:import-from #:miser-ext #:defglobal)
  (:local-nicknames (#:target #:miser-internal/compiler/target)
                    (#:insn #:miser-internal/compiler/instructions)
                    (#:assemble #:miser-internal/compiler/assemble)
                    (#:tape #:miser-internal/compiler/tape)
                    (#:prim #:miser-internal/kernel/primitives))
  (:export
   #:lambda-template
   #:primitive-function-p
   #:*source-file*
   #:*source-position*)
  (:documentation
   "Code generation.

LAMBDA-TEMPLATE compiles an analyzed lambda-node, and the functions in it,
into templates. Each node is compiled for one of four contexts: :effect, for
its side effects; :value, its value in acc; :mv, all its values; and :tail,
returning its values from the function. Calls in :tail context become tail
calls; the body of a binding of special variables, a PROGV, a catch, an
unwind-protect, a block or tagbody with an exit point, the first form of
MULTIPLE-VALUE-PROG1, and arguments are not tail contexts. Primitive
functions are open-coded.

A local function that analysis chose to compile as code in its parent is
entered by jumps that first assign its parameters. Its code follows the body
of its FLET or LABELS if its group returns from the frame, or else takes the
place of the group's only call from outside."))

(in-package #:miser-internal/compiler/codegen)

(defstruct (fstate (:constructor %make-fstate ()))
  "The state of the code generation of one function."
  (code '())
  (vregs 0)
  (labels 0)
  (type-flow-p nil)
  (constants (make-array 8 :adjustable t :fill-pointer 0))
  ;; constant -> its index in CONSTANTS
  (constant-indexes (make-hash-table :test 'eql))
  ;; var -> (:register . vreg) or (:closed . index)
  (locations (make-hash-table :test 'eq))
  ;; Dynamic state around the current code, innermost first: (:bind . count),
  ;; (:dx . vreg), (:exit-point . vreg), (:catch), (:protect cleanup-node pending-vreg),
  ;; (:progv count-vreg), or (:cleanup pending-vreg) in the cleanup of an
  ;; unwind-protect.
  (contours '())
  ;; block-info or tag-info -> (context label contours), made by %EXITS
  (exits nil)
  ;; The lambda-node of a local function compiled as code in this function ->
  ;; (entry-label . registers of its parameters), made by %ENTRIES
  (entries nil)
  ;; The loop header label of a self-jump or contified split worker, if any.
  (entry-label nil))

(defvar *fs* nil
  "The fstate of the function being compiled.")

(defvar *call-dx-p* nil
  "True while open-coding a CALL-NODE whose own allocation uses DX opcodes.")

(defun %emit (&rest instruction)
  (push instruction (fstate-code *fs*)))

(defun %vreg ()
  (prog1 (fstate-vregs *fs*)
    (incf (fstate-vregs *fs*))))

(defun %acc-register ()
  "Store acc in a new virtual register and return the register."
  (let ((vreg (%vreg)))
    (%emit ':sta vreg)
    vreg))

(defun %label ()
  (incf (fstate-labels *fs*)))

(defun %exits ()
  "Return the exits table of the function being compiled, making it if needed."
  (or (fstate-exits *fs*)
      (setf (fstate-exits *fs*) (make-hash-table :test 'eq))))

(defun %entries ()
  "Return the entries table of the function being compiled, making it if needed."
  (or (fstate-entries *fs*)
      (setf (fstate-entries *fs*) (make-hash-table :test 'eq))))

(defun %constant (object)
  "Return the index of OBJECT among the constants, adding it if needed. Numbers
and characters are the same constant when EQL, other objects when EQ."
  (let ((table (fstate-constant-indexes *fs*)))
    (or (gethash object table)
        (setf (gethash object table)
              (vector-push-extend object (fstate-constants *fs*))))))

(defun %vregs (count)
  "Return a list of COUNT fresh virtual registers."
  (let ((vregs '()))
    (dotimes (i count (nreverse vregs))
      (push (%vreg) vregs))))

(defun %area (count gap)
  "Make an area of COUNT fresh virtual registers and mark where it starts."
  (let ((area (insn:make-area (%vregs count) gap)))
    (%emit ':area-start area)
    area))

;;;; Contexts

(defun %single-value-done (context)
  "Finish code that leaves one value in acc, in CONTEXT."
  (case context
    ((:tail) (%emit ':return))
    ((:mv) (let ((area (%area 1 0)))
             (%emit ':sta (first (insn:area-slots area)))
             (%emit ':values area)))
    (otherwise nil)))

(defun %values-done (context)
  "Finish code that leaves its values current, in CONTEXT."
  (when (eq context ':tail)
    (%emit ':return-mv)))

(defun %inner-context (context)
  "Return the context for the body of a construct that must do work after the
body, when the construct is in CONTEXT."
  (case context
    ((:tail :mv) ':mv)
    (otherwise context)))

(defun %load-constant (value)
  (cond ((null value) (%emit ':lda-nil))
        ((eq value t) (%emit ':lda-t))
        ((and (integerp value) (<= -128 value 127)) (%emit ':lda-fixnum value))
        (t (%emit ':lda-const (%constant value)))))

;;;; Variables

(defun %location (var)
  (or (gethash var (fstate-locations *fs*))
      (error "No location for the variable ~S." (var-name var))))

(defun %load-location (var)
  "Load the contents of VAR's location, its value or its cell, into acc."
  (let ((location (%location var)))
    (case (car location)
      ((:register) (%emit ':lda (cdr location)))
      (otherwise (%emit ':lda-closed (cdr location))))))

(defun %bind-lexical (var)
  "Give the lexical variable VAR a new register, and store acc, its initial
value, there, in a new cell if VAR needs one."
  (when (var-cell-p var)
    (%emit (if (var-cell-dx-p var) ':dx-make-cell ':make-cell)))
  (setf (gethash var (fstate-locations *fs*)) (cons ':register (%acc-register))))

(defun %store-var (var)
  "Store acc in the lexical variable VAR, keeping it in acc."
  (let ((location (%location var)))
    (cond ((not (var-cell-p var)) (%emit ':sta (cdr location)))
          ((eq (car location) ':register) (%emit ':cell-set (cdr location)))
          (t (let ((value (%vreg))
                   (cell (%vreg)))
               (%emit ':sta value)
               (%emit ':lda-closed (cdr location))
               (%emit ':sta cell)
               (%emit ':lda value)
               (%emit ':cell-set cell))))))

(defun %register-of (node &optional next)
  "Return a virtual register that holds the value of NODE, computing it into a
new one unless its register stays current until use. NEXT, if given, is the
only expression evaluated before the instruction reads the register."
  (let ((location (and (ref-node-p node)
                       (gethash (ref-node-var node) (fstate-locations *fs*)))))
    (cond ((and (eq (car location) ':register)
                (or (not (var-assigned-p (ref-node-var node)))
                    (and (not (var-cell-p (ref-node-var node)))
                         (or (simple-operand-p next)
                             ;; In (setq s (+ s (aref v i))) neither
                             ;; reading v and i nor AREF can assign s.
                             (and (call-node-p next)
                                  (member (call-node-function next) '(aref prim:%aref1))
                                  (= 2 (length (call-node-args next)))
                                  (every 'simple-operand-p (call-node-args next)))))))
           (cdr location))
          (t (%gen node ':value)
             (%acc-register)))))

(defun %binary-operands (arguments)
  "Leave the second operand in acc and return the register of the first."
  (let ((first (%register-of (first arguments) (second arguments))))
    (%gen (second arguments) ':value)
    first))

;;;; Nodes

(defun %debug-event (register)
  "Notify the debugger of an entry or expression, or with NIL, a return."
  (let ((area (%area 1 3)))
    (cond (register (%emit ':lda register))
          (t (%emit ':lda-nil)))
    (%emit ':sta (first (insn:area-slots area)))
    (%emit ':call-global (%constant 'prim:%debug-event) area)))

(defun %debug-tag (constructor)
  "Call CONSTRUCTOR with the value in acc and establish a catch for its
result. The normal unwinder removes the tag on every nonlocal exit."
  (let ((area (%area 1 3))
        (landing (%label)))
    (%emit ':sta (first (insn:area-slots area)))
    (%emit ':call-global (%constant constructor) area)
    (let ((tag (%acc-register)))
      (%emit ':catch tag landing)
      (push (list ':catch) (fstate-contours *fs*))
      (when (eq constructor 'prim:%debug-activation)
        (%emit ':lda-special (%constant 'prim:*debug-activations*))
        (%emit ':cons tag)
        (%emit ':bind (%constant 'prim:*debug-activations*)))
      (%debug-event tag))
    landing))

(defun %end-debug-tag (landing)
  (pop (fstate-contours *fs*))
  (%emit ':label landing)
  (%emit ':uncatch))

(defun %gen-debug-site (site)
  "Build a source descriptor paired with the live cells of its lexicals.
The innermost tag identifies the executing expression, including after
return from a nested argument expression."
  (destructuring-bind (position operator &rest vars) site
    (%load-constant (list 'prim:%debug-site position operator (mapcar 'var-name vars)
                          (mapcar (lambda (var)
                                    (when (var-type var)
                                      (let ((type (runtime-check-type (var-type var))))
                                        (unless (eq type t) type))))
                                  vars)))
    (let ((descriptor (%acc-register))
          (cells '()))
      (dolist (var vars)
        (%load-location var)
        (push (%acc-register) cells))
      (%emit ':lda-nil)
      (dolist (cell cells)
        (%emit ':cons cell))
      (%emit ':cons descriptor))
    (%debug-tag 'prim:%debug-site)))

(defun %gen (node context)
  "Generate code for NODE in CONTEXT."
  (cond ((node-debug-site node)
         (let ((landing (%gen-debug-site (node-debug-site node))))
           (%gen-node node (%inner-context context))
           (%end-debug-tag landing)
           (%values-done context)))
        (t (%gen-node node context))))

(defun %gen-node (node context)
  (etypecase node
    (constant-node
     (unless (eq context ':effect)
       (%load-constant (constant-node-value node))
       (%single-value-done context)))
    (ref-node
     (unless (eq context ':effect)
       (let* ((var (ref-node-var node))
              (constant (var-constant var)))
         (cond (constant (%gen constant context))
               (t (%load-location var)
                  (when (var-cell-p var)
                    (%emit ':cell-ref))
                  (%single-value-done context))))))
    (set-node
     (%gen (set-node-value node) ':value)
     (%store-var (set-node-var node))
     (%single-value-done context))
    (global-ref-node
     (%emit (cond ((global-ref-node-global-p node) ':lda-global)
                  (t ':lda-special))
            (%constant (global-ref-node-symbol node)))
     (%single-value-done context))
    (global-set-node
     (%gen (global-set-node-value node) ':value)
     (%emit (cond ((global-set-node-global-p node) ':sta-global)
                  (t ':sta-special))
            (%constant (global-set-node-symbol node)))
     (%single-value-done context))
    (function-node
     (%emit ':lda-function (%constant (%function-constant (function-node-name node))))
     (%single-value-done context))
    (if-node (%gen-if node context))
    (progn-node
     (do ((forms (progn-node-forms node) (rest forms)))
         ((null forms))
       (%gen (first forms) (cond ((rest forms) ':effect) (t context)))))
    (let-node (%gen-let node context))
    (lambda-node (%gen-closure node context))
    (call-node (%gen-call node context))
    (apply-node (%gen-apply node context))
    (mv-call-node (%gen-mv-call node context))
    (mv-prog1-node (%gen-preserving node context nil))
    (mv-bind-node (%gen-mv-bind node context))
    (block-node (%gen-block node context))
    (return-node (%gen-return node))
    (tagbody-node (%gen-tagbody node context))
    (go-node (%gen-go node))
    (catch-node (%gen-catch node context))
    (throw-node (%gen-throw node))
    (protect-node (%gen-protect node context))
    (progv-node (%gen-progv node context))
    (the-node (%gen-the node context))
    (ltv-node
     (let ((cell (ltv-node-cell node)))
       (%emit ':lda-const (%constant (if (consp cell) (car cell) cell)))
       (%emit ':cell-ref)
       (%single-value-done context)))))

(defun %global-call-p (node name count)
  (and (call-node-p node)
       (eq (call-node-function node) name)
       (= (length (call-node-args node)) count)
       (not (node-debug-site node))))

(defun %tested-value-p (test then)
  "True if THEN reads the same immutable lexical binding as TEST."
  (and (ref-node-p test) (ref-node-p then)
       (eq (ref-node-var test) (ref-node-var then))
       (not (node-debug-site then))
       (not (var-assigned-p (ref-node-var test)))))

(defun %literal (node)
  "Return the literal that can replace NODE without skipping a debug site."
  (let ((value (if (ref-node-p node) (var-constant (ref-node-var node)) node)))
    (and (constant-node-p value) (not (node-debug-site node)) value)))

(defun %eq-constant-p (node)
  "True if EQL with NODE can compare words. Characters and target fixnums
have a unique immediate representation; other numbers can be boxed."
  (let ((literal (%literal node)))
    (and literal
         (let ((value (constant-node-value literal)))
           (or (symbolp value) (characterp value) (typep value 'fixnum))))))

(defun %nil-node-p (node)
  (and (constant-node-p node) (null (constant-node-value node)) (not (node-debug-site node))))

(defun %negation-p (node)
  (or (%global-call-p node 'not 1) (%global-call-p node 'null 1)))

(defun %gen-test (test failure)
  "Branch to FAILURE if TEST is false. Return true if every such branch
leaves NIL in acc. A failed negation leaves a true value, and an EQ
branch leaves the second operand."
  (let ((literal (%literal test)))
    (cond (literal
           (when (null (constant-node-value literal))
             (%emit ':jump failure))
           nil)
          ((and (if-node-p test) (not (node-debug-site test)) (%nil-node-p (if-node-else test)))
           ;; Generate both sides of AND, even if the first cannot promise NIL.
           (let ((left (%gen-test (if-node-test test) failure))
                 (right (%gen-test (if-node-then test) failure)))
             (and left right)))
          ((%negation-p test)
           (%gen (first (call-node-args test)) ':value)
           (%emit ':jump-if-not-nil failure)
           nil)
          ((or (%global-call-p test 'eq 2)
               (and (%global-call-p test 'eql 2) (some '%eq-constant-p (call-node-args test))))
           (%emit ':jump-if-not-eq (%binary-operands (call-node-args test)) failure)
           nil)
          (t (%gen test ':value)
             (%emit ':jump-if-nil failure)
             t))))

(defun %gen-if (node context)
  (let* ((test (if-node-test node))
         (literal (%literal test))
         (then (if-node-then node))
         (else (if-node-else node))
         (atom-test (%global-call-p test 'atom 1))
         (end (%label)))
    (when literal
      (return-from %gen-if (%gen (if (constant-node-value literal) then else) context)))
    ;; Swapping the arms lets us test the positive predicate directly.
    (when (or atom-test (%negation-p test))
      (setq test (first (call-node-args test)))
      (rotatef then else))
    (let* ((failure (%label))
           (nil-on-failure
             (cond (atom-test
                    (%gen test ':value)
                    (%emit ':typep-class (target:type-class ':cons))
                    (%emit ':jump-if-nil failure)
                    t)
                   (t (%gen-test test failure)))))
      (cond ((and (not atom-test) (%tested-value-p test then))
             (%single-value-done context))
            (t (%gen then context)))
      (unless (eq context ':tail)
        (%emit ':jump end))
      (%emit ':label failure)
      (cond ((and nil-on-failure (%nil-node-p else)) (%single-value-done context))
            (t (%gen else context)))
      (unless (eq context ':tail)
        (%emit ':label end)))))

;;;; Multiway branches

(defconstant +switch-min-keys+ 6)

(defun %plain-binding (node)
  "The single immutable lexical binding of NODE, if safe to look through."
  (when (and (let-node-p node) (not (node-debug-site node))
             (not (let-node-functions-p node))
             (not (let-node-dx-p node))
             (null (rest (let-node-vars node))))
    (let ((var (first (let-node-vars node))))
      (and var (not (var-special-p var)) (not (var-assigned-p var))
           (not (var-type var)) (not (var-entry-check var)) (not (var-constant var)) var))))

(defun %refers-to-p (node var)
  (and (ref-node-p node) (not (node-debug-site node)) (eq var (ref-node-var node))))

(defun %switch-keys (test key structures)
  "Recognize one CASE or TYPECASE test after expansion. Only accept calls
on the same binding, including the ORs for a group of keys. The compiler
macro of TYPEP binds the object once around its structure tests."
  (when structures
    (let ((object (%plain-binding test)))
      (unless (and object (%refers-to-p (first (let-node-values test)) key))
        (return-from %switch-keys nil))
      (setq key object test (let-node-body test))))
  (let ((keys '()))
    (loop
      (let* ((var (%plain-binding test))
             (part (if var (first (let-node-values test)) test)))
        (unless (and (%global-call-p part (if structures 'prim:%struct-typep 'eql) 2)
                     (%refers-to-p (first (call-node-args part)) key)
                     (constant-node-p (second (call-node-args part)))
                     (not (node-debug-site (second (call-node-args part)))))
          (return nil))
        (push (constant-node-value (second (call-node-args part))) keys)
        (unless var (return (nreverse keys)))
        ;; OR expands to (let ((v part)) (if v v rest)).
        (let ((body (let-node-body test)))
          (unless (and (if-node-p body) (not (node-debug-site body))
                       (%refers-to-p (if-node-test body) var)
                       (%refers-to-p (if-node-then body) var))
            (return nil))
          (setq test (if-node-else body)))))))

(defun %symbol-switch (entries structures)
  "Keep the keys packed. An integer vector holds the open-addressed index,
then one arm number per key. Insert in source order for repeated keys."
  (let* ((count (length entries))
         ;; Keep at least a quarter of the slots empty for misses.
         (size (ash 1 (integer-length (1- (ceiling (* 4 count) 3)))))
         (width (if (<= count 255) 8 16))
         (slots (make-array (+ size count) :element-type `(unsigned-byte ,width) :initial-element 0))
         (table (make-array (+ 2 count))))
    (setf (svref table 0) structures
          (svref table 1) slots)
    (loop :for (key . arm) :in entries
          :for index :from 1
          :for hash := #+miser (target:symbol-hash key)
                       #-miser (tape:fnv-1a (symbol-name key))
          :for slot := (logand hash (1- size))
          :do (do () ((zerop (aref slots slot)))
                (setq slot (logand (1+ slot) (1- size))))
              (setf (svref table (1+ index)) key
                    (aref slots slot) index
                    (aref slots (+ (1- size) index)) arm))
    table))

(defun %dense-switch (entries count)
  "For a dense range of fixnums or characters return its base and arm
indices, with NIL at holes. Fill backwards so the earliest clause wins."
  (let ((chars (characterp (caar entries))) (low nil) (high nil))
    (dolist (entry entries)
      (let ((key (car entry)))
        (unless (if chars (characterp key) (typep key 'fixnum))
          (return-from %dense-switch nil))
        (when chars
          (setq key (char-code key))
          (setf (car entry) key))
        (when (or (not low) (< key low)) (setq low key))
        (when (or (not high) (> key high)) (setq high key))))
    (let ((span (1+ (- high low))))
      (when (and (<= span #xffff) (<= span (+ count (floor count 2))))
        (let ((arms (make-array span :initial-element nil)))
          (dolist (entry entries)
            (setf (svref arms (- (car entry) low)) (cdr entry)))
          (values (if chars (code-char low) low) arms))))))

(defun %switch-selector (entries structures arms)
  "Select a table for (key . arm) pairs in reverse order, or NIL to
keep the tests. Single symbol keys already compile to direct EQ jumps;
require a longer chain before paying for an index in that case."
  (let ((count (length entries)))
    (when (>= count +switch-min-keys+)
      (cond ((symbolp (caar entries))
             (and (<= count #xffff) (or structures (> count arms) (>= count 12))
                  (every (lambda (e) (symbolp (car e))) entries)
                  (%symbol-switch (nreverse entries) structures)))
            ((not structures) (%dense-switch entries count))))))

(defun %gen-switch (binding node context)
  "Try a jump table for a chain of tests on BINDING. A miss falls through
to the rest of the chain, including any ECASE or ETYPECASE error."
  (let* ((key (%plain-binding binding))
         (test (if-node-test node))
         (structures (and (let-node-p test) (%refers-to-p (first (let-node-values test)) key)))
         (entries '())
         (bodies '()))
    ;; A single TYPEP can test several structure names with just one read.
    (unless (and key (or structures (>= (var-uses key) +switch-min-keys+)))
      (return-from %gen-switch nil))
    (loop :for arm :from 0
          :for keys := (and (if-node-p node) (not (node-debug-site node))
                            (%switch-keys (if-node-test node) key structures))
          :while keys
          :do (dolist (k keys) (push (cons k arm) entries))
              (push (if-node-then node) bodies)
              (setq node (if-node-else node)))
    (multiple-value-bind (selector indices) (%switch-selector entries structures (length bodies))
      (when selector
        (let* ((labels (make-array (length bodies)))
               (miss (%label))
               (end (%label)))
          (dotimes (i (length labels)) (setf (svref labels i) (%label)))
          (%load-location key)
          (%emit ':switch (%constant selector)
                 (cond (indices (map 'list (lambda (i) (if i (svref labels i) miss)) indices))
                       (t (coerce labels 'list))))
          (%emit ':label miss)
          (%gen node context)
          (loop :for body :in (nreverse bodies) :for label :across labels
                :do (unless (eq context ':tail) (%emit ':jump end))
                    (%emit ':label label)
                    (%gen body context))
          (unless (eq context ':tail) (%emit ':label end))
          t)))))

;;;; Bindings

(defun %gen-body-with-bindings (count body context)
  "Generate BODY inside COUNT special bindings, which it then undoes."
  (cond ((zerop count) (%gen body context))
        (t (push (cons ':bind count) (fstate-contours *fs*))
           (%gen body (%inner-context context))
           (pop (fstate-contours *fs*))
           (%unbind count)
           (%values-done context))))

(defun %unbind (count)
  (do ((count count (- count (min count 255))))
      ((zerop count))
    (%emit ':unbind (min count 255))))

(defun %bind-special (var vreg)
  (%emit ':lda vreg)
  (%emit ':bind (%constant (var-name var))))

(defun %observe-input (check var value)
  "Observe an unchecked inline argument without forcing a load or keeping
an unused parameter live. A substituted literal or shared register can
have no code at all. A special's value is still in acc before binding.
When CHECK is trusted (SAFETY 0), establish its type on VAR's register."
  (let* ((origin (if (ref-node-p value) (ref-node-var value) var))
         (location (unless (var-cell-p origin) (gethash origin (fstate-locations *fs*))))
         (source (or (%literal value) (and (eq (car location) ':register) (cdr location))))
         (trusted (the-node-trusted-p check))
         (type (the-node-type check))
         (kind (and trusted (checked-kind type (target:type-specifier-class type))))
         (var-location (and trusted (not (var-cell-p var))
                            (gethash var (fstate-locations *fs*))))
         (target (and (eq (car var-location) ':register) (cdr var-location))))
    (when (or source (var-special-p var) target)
      (setf (fstate-type-flow-p *fs*) t)
      (%emit ':type-note check kind target source trusted))))

(defun %gen-let (node context)
  (cond ((let-node-recursive-p node) (%gen-labels node context))
        (t (let ((dx-mark (when (let-node-dx-p node)
                            (let ((m (%vreg)))
                              (%emit ':dx-save m)
                              m)))
                 (specials '()))
             (when dx-mark
               (push (cons ':dx dx-mark) (fstate-contours *fs*)))
             (mapc (lambda (var value)
                     (cond ((or (var-constant var) (var-local-function var)) nil)
                           ;; A local function that nothing refers to needs no closure.
                           ((and (let-node-functions-p node) (zerop (var-uses var))) nil)
                           ((var-special-p var)
                            (%gen value ':value)
                            (push (cons var (%acc-register)) specials))
                           ((and (zerop (var-uses var)) (not (var-cell-p var))
                                 (null (var-type var))
                                 (or (null (var-entry-check var))
                                     (null (the-node-check (var-entry-check var)))))
                            (%gen value ':effect))
                           ;; SETF and type checks often give a value another
                           ;; name. Share its location if neither name can change.
                           ((and (ref-node-p value)
                                 (not (var-assigned-p var))
                                 (not (var-assigned-p (ref-node-var value)))
                                 (not (var-constant (ref-node-var value))))
                            (setf (gethash var (fstate-locations *fs*))
                                  (%location (ref-node-var value))))
                           (t (%gen value ':value)
                              (%bind-lexical var)))
                     (let ((check (var-entry-check var)))
                       (when (and check (null (the-node-check check)))
                         (%observe-input check var value))))
                   (let-node-vars node) (let-node-values node))
             (dolist (entry (reverse specials))
               (%bind-special (car entry) (cdr entry)))
             ;; An inlined call has to evaluate every argument before checking any.
             (map-entry-checks (lambda (check) (%gen check ':effect)) (let-node-vars node))
             (let ((body (let-node-body node))
                   (inner (if dx-mark (%inner-context context) context)))
               (cond ((let-node-functions-p node) (%gen-local-functions-body node inner))
                     ((and (if-node-p body) (%gen-switch node body inner)))
                     (t (%gen-body-with-bindings (length specials) body inner))))
             (when dx-mark
               (pop (fstate-contours *fs*))
               (%emit ':dx-restore dx-mark)
               (%values-done context))))))

(defun %gen-labels (node context)
  (let ((dx-mark (when (let-node-dx-p node)
                   (let ((m (%vreg)))
                     (%emit ':dx-save m)
                     m))))
    (when dx-mark
      (push (cons ':dx dx-mark) (fstate-contours *fs*)))
    (dolist (var (let-node-vars node))
      (unless (or (var-constant var) (var-local-function var))
        (let ((vreg (%vreg)))
          (setf (gethash var (fstate-locations *fs*)) (cons ':register vreg))
          (when (var-cell-p var)
            (%emit ':lda-nil)
            (%emit (if (var-cell-dx-p var) ':dx-make-cell ':make-cell))
            (%emit ':sta vreg)))))
    (mapc (lambda (var value)
            (unless (or (var-constant var) (var-local-function var))
              (%gen value ':value)
              (%store-var var)))
          (let-node-vars node) (let-node-values node))
    (%gen-local-functions-body node (if dx-mark (%inner-context context) context))
    (when dx-mark
      (pop (fstate-contours *fs*))
      (%emit ':dx-restore dx-mark)
      (%values-done context))))

;;;; Local functions compiled as code

(defun %return-groups (node)
  "Return the local groups of the functions that NODE, a let-node of FLET or
LABELS, binds and that return from this function's frame."
  (let ((groups '()))
    (dolist (var (let-node-vars node) (nreverse groups))
      (let ((lambda (var-local-function var)))
        (when (and lambda (eq (local-group-mode (lambda-node-group lambda)) ':return))
          (pushnew (lambda-node-group lambda) groups))))))

(defun %prepare-group (group)
  "Give each function of GROUP, a local-group, an entry label and registers for
its parameters."
  (dolist (lambda (local-group-lambdas group))
    (let ((vregs '()))
      (dolist (var (lambda-node-required lambda))
        (let ((vreg (%vreg)))
          (setf (gethash var (fstate-locations *fs*)) (cons ':register vreg))
          (push vreg vregs)))
      (setf (gethash lambda (%entries)) (cons (%label) (nreverse vregs))))))

(defun %gen-member (lambda context)
  "Generate the code of LAMBDA, a local function compiled as code in this
function, in CONTEXT. Each entry gives a parameter that lives in a cell a new
cell."
  (let ((label (car (gethash lambda (%entries)))))
    (when (worker-name-p (lambda-node-name lambda))
      (setf (fstate-entry-label *fs*) label))
    (%emit ':label label))
  (dolist (var (lambda-node-required lambda))
    (when (var-cell-p var)
      (let ((vreg (cdr (%location var))))
        (%emit ':lda vreg)
        (%emit ':make-cell)
        (%emit ':sta vreg))))
  (%gen (lambda-node-body lambda) context))

(defun %gen-local-functions-body (node context)
  "Generate the body of NODE, a let-node of FLET or LABELS, followed by the code
of the local functions it binds that return from this function's frame. When
NODE is not in tail position, their calls reach them through RETURN-FROM, and
the body jumps over their code when it finishes."
  (let ((groups (%return-groups node))
        (end nil))
    (mapc '%prepare-group groups)
    (%gen (let-node-body node) context)
    (when (and groups (not (eq context ':tail)))
      (setq end (%label))
      (%emit ':jump end))
    (let ((outer-dx (%outermost-dx-mark (fstate-contours *fs*) nil)))
      (dolist (group groups)
        (dolist (lambda (local-group-lambdas group))
          (cond (outer-dx
                 (%gen-member lambda ':mv)
                 (%emit ':dx-restore outer-dx)
                 (%emit ':return-mv))
                (t (%gen-member lambda ':tail))))))
    (when end
      (%emit ':label end))))

(defun %pass-through-p (argument var)
  "True if the node ARGUMENT passes the parameter VAR on unchanged. VAR must never
be assigned, since a later argument could assign it before the jump, and the
call must pass the value VAR had when ARGUMENT was evaluated."
  (cond ((and (the-node-p argument) (null (the-node-check argument))
              (not (node-debug-site argument))
              (var-entry-check var)
              (equal (the-node-type argument) (the-node-type (var-entry-check var))))
         (%pass-through-p (the-node-form argument) var))
        (t (and (ref-node-p argument) (eq (ref-node-var argument) var)
                (not (var-assigned-p var))))))

(defun %assign-parameters (lambda arguments)
  "Store the values of the nodes ARGUMENTS in the parameter registers of LAMBDA, a
local function compiled as code, all at once: every argument is computed
before any parameter changes."
  (let ((stores '())
        (moves '()))
    (mapc (lambda (argument var vreg)
            (unless (%pass-through-p argument var)
              (push (cons argument vreg) stores)))
          arguments (lambda-node-required lambda) (cdr (gethash lambda (%entries))))
    (do ((tail (nreverse stores) (rest tail)))
        ((null tail))
      (%gen (car (first tail)) ':value)
      (cond ((rest tail)
             (let ((temporary (%vreg)))
               (%emit ':sta temporary)
               (push (cons temporary (cdr (first tail))) moves)))
            (t (%emit ':sta (cdr (first tail))))))
    (dolist (move moves)
      (%emit ':lda (car move))
      (%emit ':sta (cdr move)))))

(defun %gen-site (group lambda arguments context)
  "Generate the only call from outside GROUP, a call of LAMBDA with ARGUMENTS in
CONTEXT, followed by the code of the group's functions, which continue after
it."
  (let ((end (%label)))
    (%prepare-group group)
    (%assign-parameters lambda arguments)
    (dolist (member (cons lambda (remove lambda (local-group-lambdas group))))
      (%gen-member member context)
      (unless (eq context ':tail)
        (%emit ':jump end)))
    (%emit ':label end)))

(defun %gen-jump (node context)
  "Generate NODE, a jump to a local function compiled as code in this function
or a tail self-call back to the function's entry."
  (let ((self (call-node-self node)))
    (cond (self
           (%assign-parameters self (call-node-args node))
           (let ((dx-mark (%outermost-dx-mark (fstate-contours *fs*) nil)))
             (when dx-mark
               (%emit ':dx-restore dx-mark)))
           (%emit ':jump (car (gethash self (%entries)))))
          (t (let* ((lambda (var-local-function (ref-node-var (call-node-function node))))
                    (group (lambda-node-group lambda)))
               (cond ((eq (local-group-continuation group) node)
                      (%gen-site group lambda (call-node-args node) context))
                     (t (%assign-parameters lambda (call-node-args node))
                        (%emit ':jump (car (gethash lambda (%entries)))))))))))

(defun %gen-closure (node context)
  (unless (eq context ':effect)
    (let ((template (lambda-template node))
          (free (lambda-node-free-vars node)))
      (cond ((null free) (%emit ':lda-const (%constant template)))
            (t (let ((area (%area (length free) 0)))
                 (mapc (lambda (var slot)
                         (%load-location var)
                         (%emit ':sta slot))
                       free (insn:area-slots area))
                 (%emit (if (lambda-node-dx-p node) ':dx-make-closure ':make-closure)
                        (%constant template) area)))))
    (%single-value-done context)))

;;;; Calls

(defconstant +count-limit+ (1- (ash 1 (* 8 (target:operand-size ':count))))
  "The greatest count operand, and so the most arguments or values that one
instruction passes. Calls that pass more apply the function to a list.")

(defun %fill-area (arguments gap)
  "Make an area with GAP and store the values of the nodes ARGUMENTS in it."
  (let ((area (%area (length arguments) gap)))
    (mapc (lambda (argument slot)
            (%gen argument ':value)
            (%emit ':sta slot))
          arguments (insn:area-slots area))
    area))

(defun %gen-spread-list (arguments tail &optional dx-p)
  "Leave in acc a fresh list of the values of the nodes ARGUMENTS, evaluated in
order, followed by the value of the node TAIL, or by NIL if TAIL is NIL. The
list grows from a dummy first cons as the arguments are evaluated, so that
it takes three registers, however many ARGUMENTS there are."
  (let ((head (%vreg))
        (last (%vreg))
        (value (%vreg))
        (cons-op (if dx-p ':dx-cons ':cons)))
    (%emit ':lda-nil)
    (%emit ':sta value)
    (%emit cons-op value)
    (%emit ':sta head)
    (%emit ':sta last)
    (dolist (argument arguments)
      (%gen argument ':value)
      (%emit ':sta value)
      (%emit ':lda-nil)
      (%emit cons-op value)
      (%emit ':set-cdr last)
      (%emit ':sta last))
    (when tail
      (%gen tail ':value)
      (%emit ':set-cdr last))
    (%emit ':lda head)
    (%emit ':cdr)))

(defun %function-constant (name)
  "Return the constant that names the global function NAME: NAME itself if it is
a symbol, or else the function cell of (setf symbol)."
  (cond ((symbolp name) name)
        (t (function-cell name))))

(defun %global-function-register (name)
  "Load the global function NAME into a new register."
  (%emit ':lda-function (%constant (%function-constant name)))
  (%acc-register))

(defun %function-register (node)
  "Return a register holding the function that NODE, a call's function, denotes."
  (cond ((function-node-p node) (%global-function-register (function-node-name node)))
        (t (%register-of node))))

(defun %call-gap (context)
  "Return the gap below the area of a call in CONTEXT: the three registers of
the callee's frame header, or none for a tail call, which moves its arguments
down to the first register under the frame's own header."
  (if (eq context ':tail) 0 3))

(defun %emit-call (context op tail-op &rest operands)
  "Emit a call with OP, or in CONTEXT :tail a tail call with TAIL-OP. A tail call
is followed by RETURN-MV, which runs if a trap in the tail call returns."
  (cond ((eq context ':tail)
         (apply '%emit tail-op operands)
         (%emit ':return-mv))
        (t (apply '%emit op operands))))

(defun %gen-vector-call (function arguments context)
  "Leave the final argument of CHAR or LENGTH in acc. Type propagation
can use SCHAR or VECTOR-LENGTH directly, or finish the ordinary call."
  (let* ((area (%area (length arguments) (%call-gap context)))
         (start (first (fstate-code *fs*))))
    (when (eq function 'char)
      (%gen (pop arguments) ':value)
      (%emit ':sta (first (insn:area-slots area))))
    (%gen (first arguments) ':value)
    (setf (fstate-type-flow-p *fs*) t)
    (%emit ':vector-call (%constant function) area start context)
    (when (eq context ':tail)
      (%emit ':return-mv))))

(defun %gen-call (node context)
  (when (call-node-dx-wrap-p node)
    (let ((dx-mark (%vreg))
          (inner (%inner-context context)))
      (%emit ':dx-save dx-mark)
      (push (cons ':dx dx-mark) (fstate-contours *fs*))
      (%gen-call-body node inner)
      (pop (fstate-contours *fs*))
      (%emit ':dx-restore dx-mark)
      (%values-done context)
      (return-from %gen-call)))
  (%gen-call-body node context))

(defun %gen-call-body (node context)
  (let* ((function (call-node-function node))
         (arguments (call-node-args node))
         (count (length arguments))
         (generator (%primitive function count)))
    (cond ((call-node-jump-p node) (%gen-jump node context))
          ((and (eq context ':effect) generator (member function '(cons list list* vector)))
           (dolist (argument arguments)
             (%gen argument ':effect)))
          ((> count +count-limit+)
           (%gen-long-call function arguments context (call-node-dx-p node)))
          (generator
           (let ((*call-dx-p* (call-node-dx-p node)))
             (funcall generator arguments context)))
          ((or (and (eq function 'length) (= count 1))
               (and (eq function 'char) (= count 2)))
           (%gen-vector-call function arguments context))
          ((not (node-p function))
           (let ((area (%fill-area arguments (%call-gap context))))
             (%emit-call context ':call-global ':tail-call-global
                         (%constant (%function-constant function)) area)))
          (t (let* ((register (%function-register function))
                    (area (%fill-area arguments (%call-gap context))))
               (%emit-call context ':call ':tail-call register area))))))

(defun %gen-long-call (function arguments context &optional dx-p)
  "Generate a call of FUNCTION, a node or the name of a global function, with
more ARGUMENTS than an instruction passes. LIST, LIST*, and VALUES use a list
built as the arguments are evaluated, and other functions are applied to
one."
  (case function
    ((list)
     (%gen-spread-list arguments nil dx-p)
     (%single-value-done context))
    ((list*)
     (%gen-spread-list (butlast arguments) (car (last arguments)) dx-p)
     (%single-value-done context))
    ((values)
     (case context
       ((:effect :value) (%gen-values arguments context))
       (otherwise
        (%gen-spread-list arguments nil)
        (%emit ':values-list)
        (%values-done context))))
    (otherwise (%gen-spread-call function arguments nil context))))

(defun %gen-spread-call (function arguments tail context)
  "Generate a call of FUNCTION, a node or the name of a global function, with
the values of the nodes ARGUMENTS followed by the elements of the value of
the node TAIL, or by none if TAIL is NIL, by APPLY of a list of them, which
passes any number of arguments. As in other calls, a function node is
evaluated first and a global function is found last."
  (let ((early (and (node-p function) (%function-register function)))
        (list (%vreg)))
    (%gen-spread-list arguments tail)
    (%emit ':sta list)
    (let* ((register (or early (%global-function-register function)))
           (area (%area 1 (%call-gap context))))
      (%emit ':lda list)
      (%emit ':sta (first (insn:area-slots area)))
      (%emit-call context ':apply ':tail-apply register area))))

(defun %gen-apply (node context)
  (let ((arguments (apply-node-args node)))
    (cond ((> (length arguments) +count-limit+)
           (%gen-spread-call (apply-node-function node) (butlast arguments)
                             (car (last arguments)) context))
          (t (let* ((register (%function-register (apply-node-function node)))
                    (area (%fill-area arguments (%call-gap context))))
               (%emit-call context ':apply ':tail-apply register area))))))

(defun %gen-mv-call (node context)
  (let ((function (mv-call-node-function node)))
    (cond ((and (function-node-p function) (eq (function-node-name function) 'list))
           (cond ((eq context ':effect) (%gen (mv-call-node-form node) ':effect))
                 (t (%gen (mv-call-node-form node) ':mv)
                    (%emit (if (mv-call-node-dx-p node) ':dx-mv-list ':mv-list))
                    (%single-value-done context))))
          (t (let ((register (%function-register function)))
               (%gen (mv-call-node-form node) ':mv)
               (%emit-call context ':mv-call ':tail-mv-call register
                           (%area 0 (%call-gap context))))))))

(defun %call-preserving (context function &optional dx-mark (dx-p t))
  "Call FUNCTION, which generates code, and keep the values that CONTEXT needs,
current before that code, current after it. In :MV context FUNCTION
starts with the saved list of values in acc. If DX-MARK is supplied, the
caller already emitted :DX-SAVE into it. When DX-P is NIL, use heap
:MV-LIST with no DX contour so tail calls in FUNCTION stay tail."
  (let ((saved (%vreg))
        (mark (when (and dx-p (eq context ':mv)) (or dx-mark (%vreg)))))
    (case context
      ((:mv)
       (cond (mark
              (unless dx-mark
                (%emit ':dx-save mark))
              (%emit ':dx-mv-list)
              (%emit ':sta saved)
              (push (cons ':dx mark) (fstate-contours *fs*)))
             (t (%emit ':mv-list)
                (%emit ':sta saved))))
      ((:value) (%emit ':sta saved)))
    (funcall function)
    (case context
      ((:mv)
       (when mark
         (pop (fstate-contours *fs*)))
       (%emit ':lda saved)
       (%emit ':values-list)
       (when mark
         (%emit ':dx-restore mark)))
      ((:value) (%emit ':lda saved)))))

(defun %gen-preserving (node context after &optional dx-mark (dx-p t))
  "Generate NODE in CONTEXT, then call AFTER to generate code for effect.
If NODE is a MULTIPLE-VALUE-PROG1, save its values just once across its
remaining forms and AFTER. A nested debug site must go through %GEN first.
When AFTER is NIL, %GEN has already entered the site for NODE."
  (cond ((and (mv-prog1-node-p node) (or (null after) (not (node-debug-site node))))
         (%gen-preserving (mv-prog1-node-first node) context
                          (lambda ()
                            (dolist (form (mv-prog1-node-forms node))
                              (%gen form ':effect))
                            (when after (funcall after)))
                          dx-mark
                          (and dx-p (or (not (null dx-mark)) (mv-prog1-node-dx-p node)))))
        (t (let ((inner (%inner-context context)))
             (%gen node inner)
             (%call-preserving inner after dx-mark dx-p)
             (%values-done context)))))

(defun %spread-values (count)
  "Store the first COUNT current values, padded with NIL, in COUNT new registers
that are not an area, and return the registers. Unlike MV-BIND, this works
for more values than an instruction counts."
  (let ((dx-mark (%vreg))
        (list (%vreg))
        (registers '()))
    (%emit ':dx-save dx-mark)
    (%emit ':dx-mv-list)
    (%emit ':sta list)
    (dotimes (i count)
      (let ((register (%vreg)))
        (%emit ':lda list)
        (%emit ':car)
        (%emit ':sta register)
        (%emit ':lda list)
        (%emit ':cdr)
        (%emit ':sta list)
        (push register registers)))
    (%emit ':dx-restore dx-mark)
    (nreverse registers)))

(defun %gen-mv-bind (node context)
  (let ((vars (mv-bind-node-vars node))
        (dx-mark (when (mv-bind-node-dx-p node)
                   (let ((m (%vreg)))
                     (%emit ':dx-save m)
                     m)))
        (specials '()))
    (when dx-mark
      (push (cons ':dx dx-mark) (fstate-contours *fs*)))
    (%gen (mv-bind-node-form node) ':mv)
    (let ((slots (cond ((> (length vars) +count-limit+) (%spread-values (length vars)))
                       (t (let ((area (%area (length vars) 0)))
                            (%emit ':mv-bind area)
                            (insn:area-slots area))))))
      (mapc (lambda (var slot)
              (cond ((var-special-p var) (push (cons var slot) specials))
                    ((var-cell-p var) (%emit ':lda slot) (%bind-lexical var))
                    (t (setf (gethash var (fstate-locations *fs*)) (cons ':register slot)))))
            vars slots))
    (dolist (entry (reverse specials))
      (%bind-special (car entry) (cdr entry)))
    (%gen-body-with-bindings (length specials) (mv-bind-node-body node)
                             (if dx-mark (%inner-context context) context))
    (when dx-mark
      (pop (fstate-contours *fs*))
      (%emit ':dx-restore dx-mark)
      (%values-done context))))

;;;; Exits

(defun %gen-cleanup (cleanup pending)
  "Generate CLEANUP, the cleanup of an unwind-protect whose pending exit is in
the register PENDING, inside a (:CLEANUP pending) contour, so that an exit from
it abandons it as %UNWIND says."
  (push (list ':cleanup pending) (fstate-contours *fs*))
  (%gen cleanup ':effect)
  (pop (fstate-contours *fs*)))

(defun %unwind (contours &optional preserve-dx)
  "Undo, for an exit within the function, the dynamic state between the current
code and CONTOURS, a tail of the current contours: undo special bindings,
remove exit points and catches, and run the cleanups of unwind-protects. A
cleanup or the undoing of a PROGV's bindings can change the values. A
cleanup ends with CLEANUP-END, as when it runs on the way out of its form,
so that the VM's cleanup depth, which UNPROTECT raises, falls again. An exit
from a cleanup abandons it, and the exit that it was running for: it clears
that exit and ends the cleanup with CLEANUP-END too.
When PRESERVE-DX is true, the top (:DX . mark) contour belongs to an enclosing
%CALL-PRESERVING whose saved values must stay live until %UNWIND returns,
while still being restored if a cleanup itself exits."
  (let* ((start (fstate-contours *fs*))
         (kept (when (and preserve-dx (eq (first (first start)) ':dx))
                 (prog1 (first start) (setq start (rest start))))))
    (do ((tail start (rest tail)))
        ((eq tail contours))
      (let ((contour (first tail)))
        (case (first contour)
          ((:bind) (%unbind (rest contour)))
          ((:dx) (cond (preserve-dx (setq kept contour))
                       (t (%emit ':dx-restore (rest contour)))))
          ((:exit-point) (%emit ':exit-point-end (cdr contour)))
          ((:catch) (%emit ':uncatch))
          ((:progv) (%unbind-dynamic (second contour)))
          ((:cleanup)
           (%emit ':lda-nil)
           (%emit ':sta (second contour))
           (%emit ':cleanup-end (second contour)))
          (otherwise
           (%emit ':unprotect)
           (let ((saved (fstate-contours *fs*)))
             (setf (fstate-contours *fs*) (if kept (cons kept (rest tail)) (rest tail)))
             (%gen-cleanup (second contour) (third contour))
             (setf (fstate-contours *fs*) saved))
           (%emit ':lda-nil)
           (%emit ':sta (third contour))
           (%emit ':cleanup-end (third contour))))))))

(defun %unwind-clobbers-values-p (contours)
  "True if undoing the dynamic state between the current code and CONTOURS can
change the values: a cleanup, the end of one, or a PROGV lies between them."
  (do ((tail (fstate-contours *fs*) (rest tail)))
      ((eq tail contours) nil)
    (when (member (first (first tail)) '(:protect :progv :cleanup))
      (return t))))

(defun %local-exit-state (info)
  "Return the state of an exit to INFO, a block-info or tag-info, if INFO is in the
current function, or NIL if the exit must go through an exit point."
  (let ((exits (fstate-exits *fs*)))
    (and exits (values (gethash info exits)))))

(defun %token-register (token)
  "Load the exit point token in the variable TOKEN into a new register."
  (%load-location token)
  (%acc-register))

(defun %gen-block (node context)
  (let ((info (block-node-block node))
        (label (%label)))
    (cond ((block-info-escapes-p info)
           (let ((token (%vreg))
                 (dx-mark (when (block-info-dx-p info)
                            (let ((m (%vreg)))
                              (%emit ':dx-save m)
                              m)))
                 (inner (%inner-context context)))
             (when dx-mark
               (push (cons ':dx dx-mark) (fstate-contours *fs*)))
             (setf (gethash (block-info-token info) (fstate-locations *fs*)) (cons ':register token))
             (%emit (if dx-mark ':dx-exit-point ':exit-point) token label)
             (push (cons ':exit-point token) (fstate-contours *fs*))
             (setf (gethash info (%exits)) (list inner label (fstate-contours *fs*)))
             (%gen (block-node-body node) inner)
             (pop (fstate-contours *fs*))
             (%emit ':label label)
             (%emit ':exit-point-end token)
             (when dx-mark
               (pop (fstate-contours *fs*))
               (%emit ':dx-restore dx-mark))
             (%values-done context)))
          (t (setf (gethash info (%exits)) (list context label (fstate-contours *fs*)))
             (%gen (block-node-body node) context)
             (%emit ':label label)))))

(defun %outermost-dx-mark (start contours)
  "Return the mark register of the outermost (:DX . mark) contour between
START and CONTOURS, or NIL if there is none."
  (let ((outermost nil))
    (do ((tail start (rest tail)))
        ((eq tail contours) outermost)
      (when (eq (first (first tail)) ':dx)
        (setq outermost (rest (first tail)))))))

(defun %gen-return (node)
  (let* ((info (return-node-block node))
         (value (return-node-value node))
         (state (%local-exit-state info)))
    (cond ((null state)
           (let ((token (%token-register (block-info-token info))))
             (%gen value ':mv)
             (%emit ':exit-to token)))
          (t (destructuring-bind (context label contours) state
               (cond ((eq contours (fstate-contours *fs*))
                      (%gen value context))
                     ((%unwind-clobbers-values-p contours)
                      (let* ((inner (%inner-context context))
                             (mv-p (eq inner ':mv))
                             (outer-dx (and mv-p (%outermost-dx-mark (fstate-contours *fs*) contours))))
                        (%gen-preserving value inner (lambda () (%unwind contours mv-p)))
                        (when outer-dx
                          (%emit ':dx-restore outer-dx))
                        (%values-done context)))
                     (t (%gen value (%inner-context context))
                        (%unwind contours)
                        (%values-done context)))
               (unless (eq context ':tail)
                 (%emit ':jump label)))))))

(defun %gen-tagbody (node context)
  (let* ((info (tagbody-node-info node))
         (escaping (tagbody-info-escapes-p info))
         (dx-mark (when (and escaping (tagbody-info-dx-p info))
                    (let ((m (%vreg)))
                      (%emit ':dx-save m)
                      m)))
         (token (and escaping (%vreg)))
         (dispatch (%label))
         (end (%label)))
    (when dx-mark
      (push (cons ':dx dx-mark) (fstate-contours *fs*)))
    (when escaping
      (setf (gethash (tagbody-info-token info) (fstate-locations *fs*)) (cons ':register token))
      (%emit (if dx-mark ':dx-exit-point ':exit-point) token dispatch)
      (push (cons ':exit-point token) (fstate-contours *fs*)))
    (dolist (tag (tagbody-info-tags info))
      (setf (gethash tag (%exits)) (list nil (%label) (fstate-contours *fs*))))
    (dolist (item (tagbody-node-items node))
      (cond ((tag-info-p item) (%emit ':label (second (gethash item (%exits)))))
            (t (%gen item ':effect))))
    (when escaping
      (%emit ':exit-point-end token)
      (%emit ':jump end)
      (%emit ':label dispatch)
      (let ((index (%vreg))
            (tags (sort (remove-if-not 'tag-info-escapes-p (copy-list (tagbody-info-tags info)))
                        '< :key 'tag-info-index)))
        (%emit ':sta index)
        (dolist (tag tags)
          (%load-constant (tag-info-index tag))
          (%emit ':jump-if-eq index (second (gethash tag (%exits))))))
      (pop (fstate-contours *fs*))
      (%emit ':label end))
    (when dx-mark
      (pop (fstate-contours *fs*))
      (%emit ':dx-restore dx-mark))
    (%gen (make-constant-node nil) context)))

(defun %gen-go (node)
  (let* ((tag (go-node-tag node))
         (state (%local-exit-state tag)))
    (cond ((null state)
           (let ((token (%token-register (tagbody-info-token (tag-info-tagbody tag)))))
             (%load-constant (tag-info-index tag))
             (%single-value-done ':mv)
             (%emit ':exit-to token)))
          (t (%unwind (third state))
             (%emit ':jump (second state))))))

(defun %gen-catch (node context)
  (let ((tag (%register-of (catch-node-tag node)))
        (landing (%label)))
    (%emit ':catch tag landing)
    (push (list ':catch) (fstate-contours *fs*))
    (%gen (catch-node-body node) (%inner-context context))
    (pop (fstate-contours *fs*))
    (%emit ':label landing)
    (%emit ':uncatch)
    (%values-done context)))

(defun %gen-throw (node)
  (let ((tag (%register-of (throw-node-tag node))))
    (%gen (throw-node-value node) ':mv)
    (%emit ':throw tag)))

(defun %remove-contour (contour contours)
  "Return CONTOURS without the first occurrence of CONTOUR, sharing the tail."
  (cond ((null contours) '())
        ((eq (first contours) contour) (rest contours))
        (t (cons (first contours) (%remove-contour contour (rest contours))))))

(defun %gen-protect (node context)
  (let* ((pending (%vreg))
         (cleanup (%label))
         (dx-mark (when (member context '(:mv :tail))
                    (let ((m (%vreg)))
                      (%emit ':dx-save m)
                      m)))
         (contour (list ':protect (protect-node-cleanup node) pending)))
    (%emit ':protect pending cleanup)
    (push contour (fstate-contours *fs*))
    (%gen-preserving (protect-node-form node) context
                     (lambda ()
                       (setf (fstate-contours *fs*)
                             (%remove-contour contour (fstate-contours *fs*)))
                       (%emit ':unprotect)
                       (%emit ':lda-nil)
                       (%emit ':sta pending)
                       (%emit ':label cleanup)
                       (%gen-cleanup (protect-node-cleanup node) pending)
                       (%emit ':cleanup-end pending))
                     dx-mark)))

(defun %unbind-dynamic (count)
  "Undo as many special bindings as the register COUNT says, counting it down."
  (let ((top (%label))
        (done (%label)))
    (%emit ':label top)
    (%emit ':lda-fixnum 0)
    (%emit ':jump-if-eq count done)
    (%emit ':unbind 1)
    (%emit ':lda count)
    (%emit ':add-fixnum -1)
    (%emit ':sta count)
    (%emit ':jump top)
    (%emit ':label done)))

(defun %gen-progv (node context)
  "Bind each symbol to the next value, or make it unbound if the values have run
out, counting the bindings, then run the body and undo them."
  (let ((symbols (%vreg))
        (values (%vreg))
        (value (%vreg))
        (symbol (%vreg))
        (count (%vreg))
        (top (%label))
        (unbound (%label))
        (bind (%label))
        (body (%label)))
    (%gen (progv-node-symbols node) ':value)
    (%emit ':sta symbols)
    (%gen (progv-node-values node) ':value)
    (%emit ':sta values)
    (%emit ':lda-fixnum 0)
    (%emit ':sta count)
    (%emit ':label top)
    (%emit ':lda symbols)
    (%emit ':jump-if-nil body)
    (%emit ':lda values)
    (%emit ':jump-if-nil unbound)
    (%emit ':car)
    (%emit ':sta value)
    (%emit ':lda values)
    (%emit ':cdr)
    (%emit ':sta values)
    (%emit ':jump bind)
    (%emit ':label unbound)
    (%load-constant (target:unbound-marker))
    (%emit ':sta value)
    (%emit ':label bind)
    (%emit ':lda symbols)
    (%emit ':car)
    (%emit ':sta symbol)
    (%emit ':lda symbols)
    (%emit ':cdr)
    (%emit ':sta symbols)
    (%emit ':lda value)
    (%emit ':bind-x symbol)
    (%emit ':lda count)
    (%emit ':add-fixnum 1)
    (%emit ':sta count)
    (%emit ':jump top)
    (%emit ':label body)
    (let ((contour (list ':progv count)))
      (push contour (fstate-contours *fs*))
      (%gen-preserving (progv-node-body node) context
                       (lambda ()
                         (setf (fstate-contours *fs*)
                               (%remove-contour contour (fstate-contours *fs*)))
                         (%unbind-dynamic count))))))

;;;; Type checks

(defun %note-type (node context &optional start)
  "Record the fact established by a check, at CHECK-CLASS or at the end
of a compound check. A binding check can leave an arbitrary value in
acc. A check for effect still constrains a lexical input on success."
  (let* ((form (the-node-form node))
         (kind (checked-kind (the-node-type node) (the-node-check node)))
         (var (and (ref-node-p form) (ref-node-var form)))
         (location (and var (not (var-cell-p var))
                        (gethash var (fstate-locations *fs*))))
         (register (and (eq (car location) ':register) (cdr location)))
         (target (cond ((the-node-binding-p node) (and register (var-type-verified-p var) register))
                       ((not (eq context ':effect)) ':acc))))
    (when (or start kind)
      (setf (fstate-type-flow-p *fs*) t)
      (cond (start (%emit ':check-end start kind target register))
            (t (%emit ':type-note node kind target))))))

(defun %note-assertion (node)
  "Observe acc without establishing a type."
  (setf (fstate-type-flow-p *fs*) t)
  (%emit ':type-note node))

(defun %note-trusted (node context)
  "Record a trusted unchecked assertion at SAFETY 0. Type propagation
establishes KIND unless it can prove a conflict with the inferred input."
  (let* ((form (the-node-form node))
         (type (the-node-type node))
         (kind (checked-kind type (target:type-specifier-class type))))
    (cond ((the-node-binding-p node)
           (let* ((var (and (ref-node-p form) (ref-node-var form)))
                  (location (and var (not (var-cell-p var))
                                 (gethash var (fstate-locations *fs*))))
                  (register (and (eq (car location) ':register) (cdr location))))
             (when register
               (setf (fstate-type-flow-p *fs*) t)
               (%emit ':type-note node kind register register t))))
          ((not (eq context ':effect))
           (setf (fstate-type-flow-p *fs*) t)
           (%emit ':type-note node kind ':acc nil t))
          (t (%note-assertion node)))))

(defun %known-type-p (node type)
  "True if the value of NODE is known to be of TYPE by the verified-type rule:
NODE is a variable whose declared type is verified, or a checked THE, and that
type is TYPE or its type class is included in the type class of TYPE."
  (let ((known (cond ((and (ref-node-p node) (var-type-verified-p (ref-node-var node)))
                      (var-type (ref-node-var node)))
                     ((and (the-node-p node) (the-node-check node)) (the-node-type node))
                     (t nil))))
    (and known
         (or (equal known type)
             (let ((class (target:type-specifier-class known))
                   (superclass (target:type-specifier-class type)))
               (and class superclass (target:subclass-p class superclass)))))))

(defun %check-primary (node context)
  "Check the primary value already in acc. A supplied optional argument
is still in its entry register, before special binding or cell creation."
  (let ((check (the-node-check node)))
    (cond ((keywordp check)
           (%note-type node context)
           (%emit ':check-class (target:type-class check))
           (unless (eq context ':mv)
             (%single-value-done context)))
          (t (let ((start (list ':check-start node)))
               (push start (fstate-code *fs*))
               (flet ((check-value (context)
                        (%bind-lexical (the-node-var node))
                        (%gen check context)))
                 (declare (inline check-value))
                 (cond ((eq context ':mv)
                        (%call-preserving ':mv (lambda () (%emit ':car) (check-value ':effect))))
                       (t (check-value context))))
               (%note-type node context start))))))

(defun %gen-the (node context)
  "Generate THE, which checks the primary value unless it is in tail position or
already known to be of the type, or trusts it unchecked at SAFETY 0."
  (let ((form (the-node-form node))
        (check (the-node-check node)))
    (cond ((null check)
           (cond ((and (the-node-trusted-p node) (the-node-binding-p node))
                  (%note-trusted node context))
                 ((the-node-trusted-p node)
                  (%gen form context)
                  (cond ((eq context ':tail)
                         (when (and (or (constant-node-p form) (ref-node-p form) (set-node-p form)
                                        (and (call-node-p form) (not (call-node-jump-p form))))
                                    (member (caar (fstate-code *fs*)) '(:return :return-mv)))
                           (setf (fstate-type-flow-p *fs*) t)
                           (push (list ':type-note node) (rest (fstate-code *fs*)))))
                        (t (%note-trusted node context))))
                 (t (%gen form context)
                    (when (eq context ':value) (%note-assertion node)))))
          ((and (eq (the-node-contract node) ':result) (eq context ':tail))
           (%gen-the node ':mv)
           (%values-done context))
          ((and (not (the-node-binding-p node)) (%known-type-p form (the-node-type node)))
           (%gen form context))
          ((eq context ':tail)
           ;; Observe a direct result without turning a tail call into a
           ;; call and return. A return in a control form can bypass THE.
           (%gen form context)
           (when (and (or (constant-node-p form) (ref-node-p form) (set-node-p form)
                          (and (call-node-p form) (not (call-node-jump-p form))))
                      (member (caar (fstate-code *fs*)) '(:return :return-mv)))
             (setf (fstate-type-flow-p *fs*) t)
             (push (list ':type-note node) (rest (fstate-code *fs*)))))
          (t (%gen form (if (eq context ':mv) ':mv ':value))
             (%check-primary node context)))))

;;;; Primitives

(defun %constant-argument (node)
  (unless (constant-node-p node)
    (error "A primitive needs a constant argument, not ~S." node))
  (constant-node-value node))

(defun %gen-unary (op)
  (lambda (arguments context)
    (%gen (first arguments) ':value)
    (%emit op)
    (%single-value-done context)))

(defun %gen-binary (op)
  (lambda (arguments context)
    (%emit op (%binary-operands arguments))
    (%single-value-done context)))

(defun %gen-eql (arguments context)
  ;; CASE with several keys also uses EQL in value position.
  (let ((direct (some '%eq-constant-p arguments)))
    (unless direct
      (setf (fstate-type-flow-p *fs*) t))
    (%emit (if direct ':eq ':eql) (%binary-operands arguments)))
  (%single-value-done context))

(defun %gen-endp (arguments context)
  (%gen (first arguments) ':value)
  (%emit ':check-class (target:type-class ':list))
  (%emit ':not)
  (%single-value-done context))

(defun %gen-lognot (arguments context)
  (let ((integer (%register-of (first arguments))))
    (%emit ':lda-fixnum -1)
    (%emit ':logxor integer)
    (%single-value-done context)))

(defun %gen-aref (arguments context)
  (setf (fstate-type-flow-p *fs*) t)
  (%emit ':aref1 (%binary-operands arguments))
  (%single-value-done context))

(defun %gen-class (class)
  (lambda (arguments context)
    (%gen (first arguments) ':value)
    (%emit ':typep-class (target:type-class class))
    (%single-value-done context)))

(defun %gen-comparison (op)
  "Open-code a comparison of two or more numbers with OP, a binary instruction
that compares a register with acc. Every argument is evaluated first. Then
each number is compared with the next, from the last pair to the first,
until a pair fails; the numbers before it are then compared only to check
their types, and the result is NIL. A real constant needs no such check:
the number after it is known to have the right type by then, and comparing
numbers of the right type cannot signal."
  (lambda (arguments context)
    (let* ((prefix (and (cddr arguments) (butlast arguments)))
           (registers (cond (prefix
                             (prog1 (nreverse (mapcar '%register-of prefix))
                               (%gen (car (last arguments)) ':value)))
                            (t (list (%binary-operands arguments))))))
      (%emit op (first registers))
      (when (rest registers)
        (let ((end (%label))
              (failures '()))
          (do ((tail registers (rest tail))
               (nodes (rest (nreverse prefix)) (rest nodes)))
              ((null (rest tail)))
            (let ((failure (%label))
                  (literal (%literal (first nodes))))
              (%emit ':jump-if-nil failure)
              (push (cons failure
                          (unless (and literal (realp (constant-node-value literal)))
                            tail))
                    failures)
              (%emit ':lda (first tail))
              (%emit op (second tail))))
          (let ((checks (some 'cdr failures)))
            (when checks
              (%emit ':jump end))
            (dolist (failure (nreverse failures))
              (%emit ':label (car failure))
              (when (cdr failure)
                (%emit ':lda (first (cdr failure)))
                (%emit op (second (cdr failure)))))
            (when checks
              (%emit ':lda-nil)))
          (%emit ':label end)))
      (%single-value-done context))))

(defun %gen-not-equal (arguments context)
  "Open-code /= of two numbers."
  (%emit ':num-eq (%binary-operands arguments))
  (%emit ':not)
  (%single-value-done context))

(defun %gen-sign-test (op)
  "Open-code ZEROP, PLUSP, or MINUSP as the comparison OP of the number with 0."
  (lambda (arguments context)
    (let ((number (%register-of (first arguments))))
      (%emit ':lda-fixnum 0)
      (%emit op number)
      (%single-value-done context))))

(defun %reversed-comparison (op)
  "Return the comparison of a register with acc that OP is of acc with the
register."
  (case op
    ((:less) ':greater)
    ((:greater) ':less)
    ((:less-eq) ':greater-eq)
    ((:greater-eq) ':less-eq)
    (otherwise op)))

(defun %gen-char-comparison (op &optional negate)
  "Evaluate both arguments before checking either character. Only equality
can compare the immediate representations without extracting their codes."
  (lambda (arguments context)
    (let ((first (%binary-operands arguments))
          (code (%vreg)))
      (setf (fstate-type-flow-p *fs*) t)
      (%emit ':compare-characters first code (%reversed-comparison op))
      (when negate
        (%emit ':not))
      (%single-value-done context))))

(defun %gen-atom (arguments context)
  (%gen (first arguments) ':value)
  (%emit ':typep-class (target:type-class ':cons))
  (%emit ':not)
  (%single-value-done context))

(defun %gen-chain (&rest ops)
  (lambda (arguments context)
    (%gen (first arguments) ':value)
    (dolist (op ops)
      (%emit op))
    (%single-value-done context)))

(defun %gen-add-fixnum (delta)
  (lambda (arguments context)
    (%gen (first arguments) ':value)
    (%emit ':add-fixnum delta)
    (%single-value-done context)))

(defun %small-constant (node)
  "Return the integer value of NODE if it and its negation fit an immediate."
  (let* ((literal (%literal node))
         (value (and literal (constant-node-value literal))))
    (and (integerp value) (<= -127 value 127) value)))

(defun %quiet-p (node)
  "True if evaluating NODE has no effect and gives the same value whenever it
happens: NODE is a constant, or a reference to a lexical variable that is
never assigned."
  (or (constant-node-p node)
      (and (ref-node-p node) (not (var-assigned-p (ref-node-var node))))))

(defun %gen-arithmetic (op)
  "Open-code unary - and calls of +, -, *, LOGAND, LOGIOR, or LOGXOR of two
or more arguments. Unary - and subtraction from integer zero need distinct
instructions: only the former turns 0d0 into -0d0.
Every argument is evaluated before the first operation, which can signal an
error; the operations go along with the arguments only if those after the
second are quiet, so that no one can tell."
  (lambda (arguments context)
    (let* ((unary (null (rest arguments)))
           (short (and (null (cddr arguments)) (member op '(:add :sub))))
           (left (and short (%small-constant (first arguments))))
           (right (and short (not unary) (%small-constant (second arguments)))))
      (when (and (not unary) (not left) (not right))
        (setf (fstate-type-flow-p *fs*) t))
      (cond ((and left (or unary right))
             (unless (eq context ':effect)
               (%load-constant (cond (unary (- left))
                                     ((eq op ':add) (+ left right))
                                     (t (- left right))))))
            (unary
             (%gen (first arguments) ':value)
             (%emit ':negate))
            ((and (eq op ':sub) (eql left 0))
             (%gen (second arguments) ':value)
             (%emit ':sub-from-zero))
            ;; A small integer is exact in every float format. Keep the
            ;; addition even for zero: the other argument need not be an integer.
            ((and (eq op ':add) (or left right))
             (%gen (if left (second arguments) (first arguments)) ':value)
             (%emit ':add-fixnum (or left right)))
            ;; x - 0 is not x + 0 for -0.0. Don't extend this shortcut to
            ;; propagated offsets: even x - 1 can have an imaginary -0.0.
            ((and (eq op ':sub) right (constant-node-p (second arguments)) (not (zerop right)))
             (%gen (first arguments) ':value)
             (%emit ':add-fixnum (- right)))
            ((every '%quiet-p (cddr arguments))
             (%emit op (%binary-operands arguments))
             (dolist (argument (cddr arguments))
               (let ((accumulated (%acc-register)))
                 (%gen argument ':value)
                 (%emit op accumulated))))
            (t (let ((registers (mapcar '%register-of arguments)))
                 (%emit ':lda (second registers))
                 (%emit op (first registers))
                 (dolist (register (cddr registers))
                   (let ((accumulated (%acc-register)))
                     (%emit ':lda register)
                     (%emit op accumulated))))))
      (%single-value-done context))))

(defun %gen-cons (arguments context)
  (let ((dx *call-dx-p*) (*call-dx-p* nil))
    (%emit (if dx ':dx-cons ':cons) (%binary-operands arguments))
    (%single-value-done context)))

(defun %gen-list (arguments context)
  (let ((dx *call-dx-p*) (*call-dx-p* nil))
    (cond ((null arguments) (%gen (make-constant-node nil) context))
          (t (let ((registers (mapcar '%register-of arguments))
                   (op (if dx ':dx-cons ':cons)))
               (%emit ':lda-nil)
               (dolist (register (reverse registers))
                 (%emit op register))
               (%single-value-done context))))))

(defun %gen-list* (arguments context)
  (let ((dx *call-dx-p*) (*call-dx-p* nil))
    (let ((registers (mapcar '%register-of (butlast arguments)))
          (op (if dx ':dx-cons ':cons)))
      (%gen (car (last arguments)) ':value)
      (dolist (register (reverse registers))
        (%emit op register))
      (%single-value-done context))))

(defun %gen-vector (arguments context)
  (let ((dx *call-dx-p*) (*call-dx-p* nil))
    (let ((registers (mapcar '%register-of arguments)))
      (%load-constant (length registers))
      (%emit (if dx ':dx-allocate-vector ':allocate-vector) (target:widetag ':simple-vector))
      (when registers
        (let ((vec (%acc-register))
              (index 0))
          (dolist (register registers)
            (let ((idx (%vreg)))
              (%load-constant index)
              (%emit ':sta idx)
              (%emit ':lda register)
              (%emit ':set-svref vec idx))
            (incf index))
          (%emit ':lda vec)))
      (%single-value-done context))))

(defun %gen-values (arguments context)
  (case context
    ((:effect) (dolist (argument arguments) (%gen argument ':effect)))
    ((:value) (cond ((null arguments) (%emit ':lda-nil))
                    (t (let ((first (%register-of (first arguments))))
                         (dolist (argument (rest arguments))
                           (%gen argument ':effect))
                         (%emit ':lda first)))))
    (otherwise
     (cond ((and arguments (null (rest arguments)))
            (%gen (first arguments) ':value)
            (%single-value-done context))
           (t (%emit ':values (%fill-area arguments 0))
              (%values-done context))))))

(defun %gen-values-list (arguments context)
  (%gen (first arguments) ':value)
  (%emit ':values-list)
  (%values-done context))

(defun %gen-set-cons (op)
  (lambda (arguments context)
    (let ((cons (%binary-operands arguments)))
      (%emit op cons)
      (unless (eq context ':effect)
        (%emit ':lda cons)
        (%single-value-done context)))))

(defun %gen-object-ref (arguments context)
  (let ((object (%register-of (first arguments))))
    (%emit ':object-ref object (target:slot-index (%constant-argument (second arguments))
                                                  (%constant-argument (third arguments))))
    (%single-value-done context)))

(defun %gen-object-set (arguments context)
  (let ((object (%register-of (first arguments))))
    (%gen (fourth arguments) ':value)
    (%emit ':object-set object (target:slot-index (%constant-argument (second arguments))
                                                  (%constant-argument (third arguments))))
    (%single-value-done context)))

(defun %gen-typep (arguments context)
  (%gen (first arguments) ':value)
  (%emit ':typep-class (target:type-class (%constant-argument (second arguments))))
  (%single-value-done context))

;;; Type propagation lets a later access of the same instance skip the
;;; test of its structure.
(defun %gen-struct-ref (arguments context)
  (%gen (first arguments) ':value)
  (setf (fstate-type-flow-p *fs*) t)
  (%emit ':struct-ref (%constant (%constant-argument (second arguments)))
         (%constant-argument (third arguments)))
  (%single-value-done context))

(defun %gen-struct-set (arguments context)
  (let ((instance (%register-of (first arguments))))
    (%gen (fourth arguments) ':value)
    (setf (fstate-type-flow-p *fs*) t)
    (%emit ':struct-set instance (%constant (%constant-argument (second arguments)))
           (%constant-argument (third arguments)))
    (%single-value-done context)))

(defun %gen-struct-typep (arguments context)
  (%gen (first arguments) ':value)
  (%emit ':struct-typep (%constant (%constant-argument (second arguments))))
  (%single-value-done context))

(defun %gen-allocate (op dx-op)
  (lambda (arguments context)
    (let ((dx *call-dx-p*) (*call-dx-p* nil))
      (%gen (second arguments) ':value)
      (%emit (if dx dx-op op) (target:widetag (%constant-argument (first arguments))))
      (%single-value-done context))))

(defun %gen-unboundp (arguments context)
  (let ((object (%register-of (first arguments)))
        (end (%label)))
    (%emit ':lda-t)
    (%emit ':jump-if-unbound object end)
    (%emit ':lda-nil)
    (%emit ':label end)
    (%single-value-done context)))

(defun %gen-unbound-marker (arguments context)
  (declare (ignore arguments))
  (%emit ':lda-const (%constant (target:unbound-marker)))
  (%single-value-done context))

(defun %gen-primitive (arguments context)
  "Open-code (prim:%primitive 'name argument...) as a call of the C primitive NAME."
  (%emit ':call-prim (target:primitive (%constant-argument (first arguments)))
         (%fill-area (rest arguments) 0))
  (%single-value-done context))

(defun %gen-ternary (op)
  "Open-code a store with OP, which takes the object and an index in registers and
the value in acc."
  (lambda (arguments context)
    (let ((object (%register-of (first arguments)))
          (index (%register-of (second arguments))))
      (%gen (third arguments) ':value)
      (%emit op object index)
      (%single-value-done context))))

(defun %gen-indexed-word (op variable-index)
  "Use OBJECT-REF or OBJECT-SET when the word index fits in the instruction.
Otherwise generate the indexed operation with VARIABLE-INDEX."
  (lambda (arguments context)
    (let ((index (second arguments)))
      (cond ((and (constant-node-p index) (typep (constant-node-value index) '(integer 1 255)))
             (let ((object (%register-of (first arguments))))
               (when (eq op ':object-set)
                 (%gen (third arguments) ':value))
               (%emit op object (constant-node-value index))
               (%single-value-done context)))
            (t (funcall variable-index arguments context))))))

(defparameter *primitives*
  (list (list 'car 1 (%gen-unary ':car)) (list 'cdr 1 (%gen-unary ':cdr))
        (list 'first 1 (%gen-unary ':car)) (list 'rest 1 (%gen-unary ':cdr))
        (list 'caar 1 (%gen-chain ':car ':car)) (list 'cadr 1 (%gen-chain ':cdr ':car))
        (list 'cdar 1 (%gen-chain ':car ':cdr)) (list 'cddr 1 (%gen-chain ':cdr ':cdr))
        (list 'second 1 (%gen-chain ':cdr ':car))
        (list 'third 1 (%gen-chain ':cdr ':cdr ':car))
        (list 'fourth 1 (%gen-chain ':cdr ':cdr ':cdr ':car))
        (list 'caddr 1 (%gen-chain ':cdr ':cdr ':car))
        (list 'cdddr 1 (%gen-chain ':cdr ':cdr ':cdr))
        (list 'cadddr 1 (%gen-chain ':cdr ':cdr ':cdr ':car))
        (list 'cddddr 1 (%gen-chain ':cdr ':cdr ':cdr ':cdr))
        (list 'not 1 (%gen-unary ':not)) (list 'null 1 (%gen-unary ':not))
        (list 'endp 1 '%gen-endp)
        (list 'cons 2 '%gen-cons) (list 'eq 2 (%gen-binary ':eq))
        (list 'eql 2 '%gen-eql)
        (list '< '(2) (%gen-comparison ':less)) (list '> '(2) (%gen-comparison ':greater))
        (list '<= '(2) (%gen-comparison ':less-eq)) (list '>= '(2) (%gen-comparison ':greater-eq))
        (list '= '(2) (%gen-comparison ':num-eq)) (list '/= 2 '%gen-not-equal)
        (list 'zerop 1 (%gen-sign-test ':num-eq)) (list 'plusp 1 (%gen-sign-test ':greater))
        (list 'minusp 1 (%gen-sign-test ':less))
        (list 'char= 2 (%gen-char-comparison ':num-eq))
        (list 'char/= 2 (%gen-char-comparison ':num-eq t))
        (list 'char< 2 (%gen-char-comparison ':less))
        (list 'char> 2 (%gen-char-comparison ':greater))
        (list 'char<= 2 (%gen-char-comparison ':less-eq))
        (list 'char>= 2 (%gen-char-comparison ':greater-eq))
        (list 'svref 2 (%gen-binary ':svref)) (list 'schar 2 (%gen-binary ':schar))
        (list '+ '(2) (%gen-arithmetic ':add)) (list '- '(1) (%gen-arithmetic ':sub))
        (list '* '(2) (%gen-arithmetic ':mul))
        (list '1+ 1 (%gen-add-fixnum 1)) (list '1- 1 (%gen-add-fixnum -1))
        (list 'consp 1 (%gen-class ':cons)) (list 'listp 1 (%gen-class ':list))
        (list 'symbolp 1 (%gen-class ':symbol)) (list 'functionp 1 (%gen-class ':function))
        (list 'characterp 1 (%gen-class ':character))
        (list 'integerp 1 (%gen-class ':integer))
        (list 'numberp 1 (%gen-class ':number))
        (list 'arrayp 1 (%gen-class ':array))
        (list 'vectorp 1 (%gen-class ':vector))
        (list 'simple-vector-p 1 (%gen-class ':simple-vector))
        (list 'simple-string-p 1 (%gen-class ':simple-string))
        (list 'atom 1 '%gen-atom)
        (list 'list nil '%gen-list) (list 'list* '(1) '%gen-list*)
        (list 'vector nil '%gen-vector)
        (list 'values nil '%gen-values) (list 'values-list 1 '%gen-values-list)
        (list 'rplaca 2 (%gen-set-cons ':set-car)) (list 'rplacd 2 (%gen-set-cons ':set-cdr))
        (list 'prim:%object-ref 3 '%gen-object-ref) (list 'prim:%object-set 4 '%gen-object-set)
        (list 'prim:%header-info 1 (%gen-unary ':header-info))
        (list 'prim:%type-code 1 (%gen-unary ':type-code))
        (list 'prim:%typep 2 '%gen-typep)
        (list 'prim:%allocate 2 (%gen-allocate ':allocate ':dx-allocate))
        (list 'prim:%allocate-vector 2 (%gen-allocate ':allocate-vector ':dx-allocate-vector))
        (list 'prim:%unboundp 1 '%gen-unboundp)
        (list 'char-code 1 (%gen-unary ':char-code)) (list 'char-int 1 (%gen-unary ':char-code))
        (list 'code-char 1 (%gen-unary ':code-char))
        (list 'logand '(2) (%gen-arithmetic ':logand)) (list 'logior '(2) (%gen-arithmetic ':logior))
        (list 'logxor '(2) (%gen-arithmetic ':logxor)) (list 'lognot 1 '%gen-lognot)
        (list 'ash 2 (%gen-binary ':ash))
        (list 'rem 2 (%gen-binary ':remainder)) (list 'prim:%quotient 2 (%gen-binary ':quotient))
        (list 'prim:%byte-ref 2 (%gen-binary ':byte-ref))
        (list 'prim:%byte-set 3 (%gen-ternary ':byte-set))
        (list 'prim:%byte-length 1 (%gen-unary ':byte-length))
        (list 'prim:%set-svref 3 (%gen-ternary ':set-svref))
        (list 'prim:%object-ref-x 2 (%gen-indexed-word ':object-ref (%gen-binary ':object-ref-x)))
        (list 'prim:%object-set-x 3 (%gen-indexed-word ':object-set (%gen-ternary ':object-set-x)))
        (list 'prim:%unbound-marker 0 '%gen-unbound-marker)
        (list 'prim:%aref1 2 '%gen-aref) (list 'aref 2 '%gen-aref)
        (list 'prim:%set-aref1 3 (%gen-ternary ':set-aref1))
        (list 'prim:%struct-ref 3 '%gen-struct-ref)
        (list 'prim:%struct-set 4 '%gen-struct-set)
        (list 'prim:%struct-typep 2 '%gen-struct-typep)
        (list 'prim:%primitive '(1) '%gen-primitive))
  "Open-coded functions, as (name arity generator). An arity of NIL means any
number of arguments, and (n) at least n.")

(defglobal *primitive-buckets*
  (let ((buckets (make-array 64 :initial-element '())))
    (dolist (entry (reverse *primitives*) buckets)
      (push entry (svref buckets (logand (target:symbol-hash (first entry)) 63)))))
  "The entries of *PRIMITIVES* by the TARGET:SYMBOL-HASH of their names, for
%PRIMITIVE, which code generation calls for every call of a global function.")

(defun %primitive (name count)
  "Return the generator that open-codes a call of NAME with COUNT arguments, or NIL."
  (let ((entry (and (symbolp name)
                    (do ((tail (svref *primitive-buckets* (logand (target:symbol-hash name) 63))
                               (rest tail)))
                        ((or (null tail) (eq (first (first tail)) name)) (first tail))))))
    (and entry
         (let ((arity (second entry)))
           (cond ((null arity) t)
                 ((consp arity) (>= count (first arity)))
                 (t (= count arity))))
         (third entry))))

(defun primitive-function-p (name count)
  "True if a call of NAME with COUNT arguments is open-coded."
  (and (%primitive name count) t))

(setq miser-internal/compiler/convert:*primitive-function-p* 'primitive-function-p)

;;;; Functions

(defun %constant-default-p (var default supplied)
  "ENTRY may substitute a default only if the prologue need not
distinguish it from a supplied argument."
  (and (null supplied) (null (var-entry-check var)) (constant-node-p default)))

(defun %optional-default (entry)
  (destructuring-bind (var default supplied) entry
    (cond ((%constant-default-p var default supplied) (constant-node-value default))
          (t (target:unbound-marker)))))

(defun %key-defaults (entry)
  (list (first entry) (%optional-default (rest entry))))

(defun %descriptor (node)
  "Return the ENTRY descriptor of NODE's lambda list."
  (let* ((required (length (lambda-node-required node)))
         (optional (length (lambda-node-optional node)))
         (rest-var (lambda-node-rest node))
         ;; LIST returns its rest list and LIST* splices it. Both need fresh
         ;; conses. Keyword parsing needs the individual arguments in registers.
         ;; A negative fixnum allocates the rest list on the DX stack.
         (rest (cond ((null rest-var) nil)
                     ((and (var-dx-p rest-var) (< (lambda-node-debug node) 2))
                      (cond ((or (lambda-node-key-p node)
                                 (member (lambda-node-name node) '(list list*)))
                             -1)
                            (t (- (+ required optional 2)))))
                     ((or (lambda-node-key-p node) (member (lambda-node-name node) '(list list*))) t)
                     (t (+ required optional))))
         (items (append (list required optional rest (lambda-node-key-p node)
                              (lambda-node-allow-other-keys-p node))
                        (mapcar '%optional-default (lambda-node-optional node))
                        (mapcan '%key-defaults (lambda-node-keys node)))))
    (make-array (length items) :initial-contents items)))

(defun %finish-parameter (var)
  "Bind VAR, a parameter whose register holds its value, as a special variable or
put it in a cell if needed. Return the number of special bindings made."
  (let ((vreg (cdr (%location var))))
    (cond ((var-special-p var) (%bind-special var vreg) 1)
          ((var-cell-p var)
           (%emit ':lda vreg)
           (%emit (if (var-cell-dx-p var) ':dx-make-cell ':make-cell))
           (%emit ':sta vreg)
           0)
          (t 0))))

(defun %default (var default supplied)
  "Compute the default of the optional or key parameter VAR if it is missing, and
set its supplied-p variable SUPPLIED. Return the number of special bindings."
  (let ((vreg (cdr (%location var))))
    (cond ((%constant-default-p var default supplied) 0)
          (t (let ((missing (%label))
                   (done (%label))
                   (flag (and supplied (%vreg))))
               (when supplied
                 (setf (gethash supplied (fstate-locations *fs*)) (cons ':register flag)))
               (%emit ':jump-if-unbound vreg missing)
               (let ((check (var-entry-check var)))
                 (when check
                   (cond ((the-node-check check)
                          (%emit ':lda vreg)
                          (%check-primary check ':effect))
                         ((the-node-trusted-p check)
                          (%note-trusted check ':effect)))))
               (when supplied
                 (%emit ':lda-t)
                 (%emit ':sta flag))
               (%emit ':jump done)
               (%emit ':label missing)
               (%gen default ':value)
               (%emit ':sta vreg)
               (when supplied
                 (%emit ':lda-nil)
                 (%emit ':sta flag))
               (%emit ':label done)
               (cond (supplied (%finish-parameter supplied))
                     (t 0)))))))

(defun %check-rest-inputs (rest inputs)
  "Check supplied positions beyond the last optional argument, without
changing the rest list or checking a keyword's default."
  (let ((cursor (cdr (%location rest))) (done (%label)))
    (loop :for (var . more) :on inputs
          :do (%emit ':lda cursor)
              (%emit ':jump-if-nil done)
              (when (var-entry-check var)
                (%emit ':car)
                (%bind-lexical var)
                (%gen (var-entry-check var) ':effect))
              (when more
                (%emit ':lda cursor)
                (%emit ':cdr)
                (setq cursor (%acc-register))))
    (%emit ':label done)))

(defun %prologue (node)
  "Generate the entry of NODE and bind its parameters. Return the number of
special bindings made, the fixed parameter register count, the debug
activation landing (if any), and the frame DX mark register (if any)."
  (let* ((optional (lambda-node-optional node))
         (keys (lambda-node-keys node))
         (rest (lambda-node-rest node))
         (parameters (append (lambda-node-required node) (mapcar 'first optional)
                             (and rest (list rest)) (mapcar 'second keys)))
         (dx-rest-p (and rest (var-dx-p rest) (< (lambda-node-debug node) 2)))
         (specials 0)
         (activation nil)
         (dx-mark nil)
         (vreg 0))
    (dolist (var parameters)
      (setf (gethash var (fstate-locations *fs*)) (cons ':register vreg))
      (incf vreg))
    (setf (fstate-vregs *fs*) (length parameters))
    (let ((index 0))
      (dolist (var (lambda-node-free-vars node))
        (setf (gethash var (fstate-locations *fs*)) (cons ':closed index))
        (incf index)))
    (cond ((>= (lambda-node-debug node) 2)
           (%emit ':debug-entry (%constant (%descriptor node)))
           (%emit ':lda (%vreg))
           (setf activation (%debug-tag 'prim:%debug-activation)))
          ((and (null optional) (null rest) (not (lambda-node-key-p node))
                (<= (length parameters) +count-limit+))
           (%emit ':entry-exact (length parameters)))
          (t (%emit ':entry (%constant (%descriptor node)))))
    (when (lambda-node-self-jump-p node)
      (let ((label (%label)))
        (setf (fstate-entry-label *fs*) label
              (gethash node (%entries))
              (cons label (loop :for var :in (lambda-node-required node)
                                :collect (cdr (gethash var (fstate-locations *fs*))))))
        (%emit ':label label)))
    (cond (dx-rest-p
           ;; ENTRY saved the pre-entry DX stack offset right after PARAMETERS.
           (setf dx-mark (%vreg)))
          ((and (lambda-node-dx-contour-p node) (< (lambda-node-debug node) 2))
           (setf dx-mark (%vreg))
           (%emit ':dx-save dx-mark)))
    (when dx-mark
      (push (cons ':dx dx-mark) (fstate-contours *fs*)))
    (dolist (var (lambda-node-required node))
      (incf specials (%finish-parameter var)))
    ;; Optional and keyword defaults can already assign required parameters.
    (dolist (var (lambda-node-required node))
      (let ((check (var-entry-check var)))
        (when (and check (or (the-node-check check) (the-node-trusted-p check)))
          (%gen check ':effect))))
    (dolist (entry optional)
      (destructuring-bind (var default supplied) entry
        (incf specials (%default var default supplied))
        (incf specials (%finish-parameter var))))
    (when rest
      (when (lambda-node-rest-inputs node)
        (%check-rest-inputs rest (lambda-node-rest-inputs node)))
      (incf specials (%finish-parameter rest)))
    (dolist (entry keys)
      (destructuring-bind (keyword var default supplied) entry
        (declare (ignore keyword))
        (incf specials (%default var default supplied))
        (incf specials (%finish-parameter var))))
    (values specials (+ (length parameters) (if (or activation dx-rest-p) 1 0))
            activation dx-mark)))

(defun %compile-function (node template)
  "Compile the lambda-node NODE into TEMPLATE."
  (let ((*fs* (%make-fstate)))
    (multiple-value-bind (specials parameter-count activation dx-mark) (%prologue node)
      (%gen-body-with-bindings specials (lambda-node-body node)
                               (if (or activation dx-mark) ':mv ':tail))
      (when dx-mark
        (pop (fstate-contours *fs*))
        (%emit ':dx-restore dx-mark)
        (unless activation
          (%emit ':return-mv)))
      (when activation
        (%call-preserving ':mv (lambda () (%debug-event nil)))
        (%emit ':unbind 1)
        (%emit ':uncatch)
        (%emit ':return-mv)
        ;; A debugger transfer carries a thunk. Run it only after THROW
        ;; has unwound all the callee's bindings, catches and cleanups.
        (%end-debug-tag activation)
        (let ((thunk (%acc-register)))
          (%emit-call ':tail ':call ':tail-call thunk (%area 0 3))))
      (assemble:assemble template (nreverse (fstate-code *fs*)) parameter-count
                         (subseq (fstate-constants *fs*) 0)
                         :type-flow-p (fstate-type-flow-p *fs*)
                         :virtual-register-count (fstate-vregs *fs*)
                         :entry-label (fstate-entry-label *fs*)
                         :required-inputs (lambda-node-required-inputs node)))))

(defun lambda-template (node)
  "Return the template of the analyzed lambda-node NODE, compiling it first if
needed. When NODE's DEBUG quality is positive, the template gets a debug info
record with its name, lambda list, and docstring, plus the top-level form's
source file and position when MISER-EXT:*SOURCE-TRACKING-POLICY* enables
recording. When DEBUG is 0 but source tracking is active, the record holds
only the name and source location, with :UNAVAILABLE for the lambda list."
  (or (lambda-node-template node)
      (let ((template (assemble:make-template (lambda-node-name node))))
        (setf (lambda-node-template node) template)
        (%compile-function node template)
        (let* ((debug (lambda-node-debug node))
               (keep-debug (plusp debug))
               (keep-source (and *source-file* (source-tracking-for-debug-p debug)))
               (name (lambda-node-name node)))
          (when (or keep-debug keep-source)
            (setf (assemble:template-debug-info template)
                  (tape:encode-debug-info (cond ((worker-name-p name) (cdr name))
                                                (t name))
                                          (and keep-source *source-file*)
                                          (and keep-source *source-position*)
                                          (cond (keep-debug (lambda-node-lambda-list node))
                                                (t ':unavailable))
                                          (and keep-debug (lambda-node-documentation node))))))
        template)))
