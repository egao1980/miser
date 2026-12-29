(defpackage #:miser-internal/compiler/dx
  (:use #:cl #:miser-internal/compiler/ir)
  (:import-from #:miser-ext #:defglobal)
  (:local-nicknames (#:prim #:miser-internal/kernel/primitives)
                    (#:target #:miser-internal/compiler/target))
  (:export #:analyze-dx)
  (:documentation
   "Dynamic-extent (DX) escape analysis and allocation selection.

Runs after capture and contification analysis. Three sources authorize
stack allocation onto a thread's DX stack:
  (a) User DYNAMIC-EXTENT declarations at SAFETY 0, unless the compiler
      can prove the object escapes its dynamic extent.
  (b) Automatic non-escape proofs at all safety levels (preserving tail
      calls and contified jumps).
  (c) Internal %TRUSTED-DYNAMIC-EXTENT declarations used by Miser's own
      library macros and functions, also subject to escape disproof.

Once DX closures are settled, any value cell or exit-point token captured
exclusively by DX closures within its binding scope is also DX-allocated."))

(in-package #:miser-internal/compiler/dx)

;;;; Eligibility tables

(defglobal *ineligible-widetags*
  '(:weak-pointer :weak-vector :template :symbol :function-cell :stack)
  "Widetags that must always live on the heap.")

(defglobal *total-consumers*
  '(not null eq eql equal equalp
    consp listp atom symbolp functionp characterp integerp numberp
    arrayp vectorp simple-vector-p simple-string-p
    prim:%typep prim:%type-code prim:%unboundp prim:%struct-typep)
  "Global CL/primitive functions that never retain, return, or signal an
error containing any of their arguments.")

(defglobal *proper-list-consumers*
  '(cadr second caddr third cadddr fourth
    length list-length copy-list copy-seq reverse values-list)
  "Operations that never retain, return, or trap with the list on a finite proper list.")

(defglobal *proper-list-cdrs*
  '(cddr cdddr cddddr)
  "Multi-step CDR accessors that are trap-free on a finite proper list and
return a tail of its spine.")

(defglobal *key-accepting-functions*
  '(sort stable-sort merge
    remove remove-if remove-if-not delete delete-if delete-if-not
    remove-duplicates delete-duplicates
    count count-if count-if-not find find-if find-if-not
    position position-if position-if-not
    substitute substitute-if substitute-if-not nsubstitute nsubstitute-if nsubstitute-if-not
    mismatch search
    member member-if member-if-not assoc assoc-if assoc-if-not rassoc rassoc-if rassoc-if-not
    adjoin union nunion intersection nintersection
    set-difference nset-difference set-exclusive-or nset-exclusive-or subsetp
    sublis nsublis subst subst-if subst-if-not nsubst nsubst-if nsubst-if-not)
  "Standard CL functions whose :KEY keyword argument is strictly downward
and called with one argument.")

(defglobal *test-accepting-functions*
  '(remove delete remove-duplicates delete-duplicates
    count find position substitute nsubstitute mismatch search
    member assoc rassoc adjoin union nunion intersection nintersection
    set-difference nset-difference set-exclusive-or nset-exclusive-or subsetp
    sublis nsublis subst nsubst tree-equal)
  "Standard CL functions whose :TEST and :TEST-NOT keyword arguments are
strictly downward and called with two arguments.")

(defglobal *open-coded-names*
  '(car cdr first rest caar cadr cdar cddr second third fourth caddr cdddr cadddr cddddr
    not null endp cons eq eql < > <= >= = /= zerop plusp minusp
    char= char/= char< char> char<= char>= svref schar + - * 1+ 1-
    consp listp symbolp functionp characterp integerp numberp
    arrayp vectorp simple-vector-p simple-string-p atom list list* vector
    values values-list rplaca rplacd
    prim:%object-ref prim:%object-set prim:%header-info prim:%type-code prim:%typep
    prim:%allocate prim:%allocate-vector prim:%unboundp
    char-code char-int code-char logand logior logxor lognot ash rem prim:%quotient
    prim:%byte-ref prim:%byte-set prim:%byte-length prim:%set-svref
    prim:%object-ref-x prim:%object-set-x prim:%unbound-marker
    prim:%aref1 aref prim:%set-aref1 prim:%struct-ref prim:%struct-set
    prim:%struct-typep prim:%primitive)
  "Global functions open-coded by codegen (not real calls in tail position).")

(defconstant +vector-open-limit+ (1- (ash 1 (* 8 (target:operand-size ':count))))
  "Maximum number of elements for an open-coded VECTOR call.")

;;;; Per-pass state

(defvar *current-lambda* nil)
(defvar *merged-lets* nil
  "Inner LET-NODEs whose returned allocation was lifted into an enclosing DX
contour, mapped to that enclosing owner node.")
(defvar *shape-cache* nil
  "Memo table mapping already-visited AST nodes to (%ALLOCATION-SHAPE node).")

;;;; Helpers

(defun %constant-symbol (node)
  (and (constant-node-p node) (symbolp (constant-node-value node))
       (constant-node-value node)))

(defun %nil-constant-p (node)
  (and (constant-node-p node) (null (constant-node-value node))))

(defun %mv-list-node-p (node)
  (and (mv-call-node-p node)
       (function-node-p (mv-call-node-function node))
       (eq (function-node-name (mv-call-node-function node)) 'list)))

(defun %eligible-closure-p (node)
  (and (lambda-node-p node)
       (not (null (lambda-node-free-vars node)))
       (null (lambda-node-group node))
       (< (lambda-node-debug node) 2)))

(defun %lambda-accepts-arity-p (lambda-node arity)
  "True if calling LAMBDA-NODE with ARITY arguments cannot signal an
argument-count or keyword error."
  (and (lambda-node-p lambda-node)
       (not (lambda-node-key-p lambda-node))
       (let ((min (length (lambda-node-required lambda-node))))
         (and (>= arity min)
              (or (lambda-node-rest lambda-node)
                  (<= arity (+ min (length (lambda-node-optional lambda-node)))))))))

(defun %downward-call-slots (fn args)
  "Return a list of (ARG-INDEX . EXPECTED-ARITY) pairs for every argument of
(FN . ARGS) that FN invokes strictly downward with a known exact arity and
never stores in an error condition."
  (let* ((n (length args))
         (slots
           (case fn
             ((funcall) (when (>= n 1) (list (cons 0 (1- n)))))
             ((maphash) (when (= n 2) (list (cons 0 2))))
             ((sort stable-sort) (when (>= n 2) (list (cons 1 2))))
             ((merge) (when (>= n 4) (list (cons 3 2))))
             ((map) (when (>= n 3) (list (cons 1 (- n 2)))))
             ((map-into) (when (>= n 2) (list (cons 1 (- n 2)))))
             ((mapc mapcar mapcan mapl maplist mapcon every some notevery notany)
              (when (>= n 2) (list (cons 0 (1- n)))))
             ((remove-if remove-if-not delete-if delete-if-not
               count-if count-if-not find-if find-if-not position-if position-if-not
               member-if member-if-not assoc-if assoc-if-not rassoc-if rassoc-if-not)
              (when (>= n 2) (list (cons 0 1))))
             ((substitute-if substitute-if-not nsubstitute-if nsubstitute-if-not
               subst-if subst-if-not nsubst-if nsubst-if-not)
              (when (>= n 3) (list (cons 1 1))))
             (otherwise nil)))
         (key-p (member fn *key-accepting-functions*))
         (test-p (member fn *test-accepting-functions*)))
    (when (or key-p test-p)
      (let ((start (case fn
                     ((remove-duplicates delete-duplicates) 1)
                     ((merge) 4)
                     ((substitute substitute-if substitute-if-not
                       nsubstitute nsubstitute-if nsubstitute-if-not
                       subst subst-if subst-if-not nsubst nsubst-if nsubst-if-not) 3)
                     (otherwise 2))))
        (loop :for tail :on (nthcdr start args) :by #'cddr
              :for idx :from start :by 2
              :when (rest tail)
                :do (let ((kw (%constant-symbol (first tail))))
                      (cond ((and key-p (eq kw ':key))
                             (push (cons (1+ idx) 1) slots))
                            ((and test-p (or (eq kw ':test) (eq kw ':test-not)))
                             (push (cons (1+ idx) 2) slots)))))))
    slots))

(defun %primitive-kind (node)
  "If NODE is a (PRIM:%PRIMITIVE 'name ...) call, return :FILL-VECTOR or
:REPLACE-VECTOR if NAME matches by symbol-name, else NIL."
  (when (and (call-node-p node)
             (eq (call-node-function node) 'prim:%primitive)
             (consp (call-node-args node)))
    (let ((sym (%constant-symbol (first (call-node-args node)))))
      (when sym
        (let ((name (symbol-name sym)))
          (cond ((string= name "FILL-VECTOR") ':fill-vector)
                ((string= name "REPLACE-VECTOR") ':replace-vector)))))))

(defun %same-length-expr-p (a b)
  "True if A and B necessarily evaluate to the same non-negative fixnum length."
  (or (and (constant-node-p a) (constant-node-p b)
           (eql (constant-node-value a) (constant-node-value b)))
      (and (ref-node-p a) (ref-node-p b)
           (eq (ref-node-var a) (ref-node-var b))
           (not (var-special-p (ref-node-var a)))
           (not (var-assigned-p (ref-node-var a))))))

(defun %safe-wrapper-fill-p (call-node alloc-node)
  "True if CALL-NODE is a (PRIM:%PRIMITIVE 'fill-vector v init 0 len) whose
bounds 0..LEN match ALLOC-NODE's (%ALLOCATE-VECTOR tag len), so check_range
cannot fail and %ELEMENT-TYPE-ERROR never retains V."
  (and (eq (%primitive-kind call-node) ':fill-vector)
       (= (length (call-node-args call-node)) 5)
       (call-node-p alloc-node)
       (eq (call-node-function alloc-node) 'prim:%allocate-vector)
       (= (length (call-node-args alloc-node)) 2)
       (let ((start (fourth (call-node-args call-node)))
             (end (fifth (call-node-args call-node)))
             (len (second (call-node-args alloc-node))))
         (and (constant-node-p start) (eql (constant-node-value start) 0)
              (%same-length-expr-p end len)))))

(defun %returned-var (node vars)
  "If NODE's result is the lexical variable V from VARS (possibly through
THE, PROGN, or FILL-VECTOR), return V, else NIL."
  (typecase node
    (ref-node (and (member (ref-node-var node) vars) (ref-node-var node)))
    (the-node (%returned-var (the-node-form node) vars))
    (progn-node (and (progn-node-forms node)
                     (%returned-var (car (last (progn-node-forms node))) vars)))
    (call-node
     (when (eq (%primitive-kind node) ':fill-vector)
       (%returned-var (second (call-node-args node)) vars)))
    (otherwise nil)))

(defun %local-vars-in (node)
  "Return a hash table of all lexical variables bound inside NODE."
  (let ((table (make-hash-table :test 'eq)))
    (labels ((collect (n)
               (typecase n
                 (let-node
                  (dolist (v (let-node-vars n))
                    (unless (var-special-p v) (setf (gethash v table) t)))
                  (map-children #'collect n))
                 (mv-bind-node
                  (dolist (v (mv-bind-node-vars n))
                    (unless (var-special-p v) (setf (gethash v table) t)))
                  (map-children #'collect n))
                 (lambda-node
                  (dolist (v (lambda-parameters n))
                    (unless (var-special-p v) (setf (gethash v table) t)))
                  (map-children #'collect n))
                 (the-node
                  (when (and (the-node-var n) (not (var-special-p (the-node-var n))))
                    (setf (gethash (the-node-var n) table) t))
                  (map-children #'collect n))
                 (t (map-children #'collect n)))))
      (collect node)
      table)))

(defun %shape-satisfies-class-p (shape class)
  "True if every value allocated with SHAPE is guaranteed to satisfy CHECK-CLASS CLASS."
  (case class
    ((:t) t)
    ((:cons) (eq shape ':single-cons))
    ((:list) (member shape '(:single-cons :proper-list :list-spine)))
    ((:function) (eq shape ':closure))
    ((:vector :array) (eq shape ':vector))
    ((:headered) (member shape '(:vector :object :closure)))
    (otherwise nil)))

(defun %merge-shapes (s1 s2)
  "Combine DX shapes from two branches of an IF-NODE."
  (cond ((null s1) s2)
        ((null s2) s1)
        ((eq s1 s2) s1)
        ((and (member s1 '(:single-cons :proper-list :list-spine))
              (member s2 '(:single-cons :proper-list :list-spine)))
         ':list-spine)
        ((and (member s1 '(:vector :object)) (member s2 '(:vector :object)))
         ':object)
        (t ':mixed)))

;;;; Allocation shape and marking

(defun %wrapper-var-init (let-node)
  "If LET-NODE allocates a local var V that is only safely initialized in
place and returned as the result of LET-NODE (as MAKE-ARRAY and MAKE-STRING
compiler macros do), return (VALUES V INIT-NODE SHAPE), else NIL."
  (when (and (let-node-p let-node)
             (not (let-node-recursive-p let-node))
             (not (let-node-functions-p let-node))
             (not (let-node-dx-p let-node)))
    (let* ((vars (let-node-vars let-node))
           (v (%returned-var (let-node-body let-node) vars)))
      (when (and v (not (var-special-p v)) (not (var-assigned-p v)) (not (var-captured-p v)))
        (let* ((pos (position v vars))
               (init (nth pos (let-node-values let-node)))
               (shape (%allocation-shape init)))
          (when (and shape
                     (not (%escapes-except-return-p v shape (let-node-body let-node)
                                                    let-node init)))
            (values v init shape)))))))

(defun %compute-allocation-shape (node)
  "Compute the DX allocation shape of NODE (:SINGLE-CONS, :PROPER-LIST,
:LIST-SPINE, :CLOSURE, :VECTOR, :OBJECT, or :MIXED), or NIL."
  (typecase node
    (lambda-node (when (%eligible-closure-p node) ':closure))
    (mv-call-node (when (%mv-list-node-p node) ':proper-list))
    (the-node
     (let ((check (the-node-check node))
           (shape (%allocation-shape (the-node-form node))))
       (when (and shape
                  (or (null check)
                      (and (keywordp check) (%shape-satisfies-class-p shape check))))
         shape)))
    (progn-node
     (and (progn-node-forms node)
          (%allocation-shape (car (last (progn-node-forms node))))))
    (if-node
     (%merge-shapes (%allocation-shape (if-node-then node))
                    (%allocation-shape (if-node-else node))))
    (let-node
     (when (and (not (let-node-recursive-p node))
                (not (let-node-functions-p node))
                (not (let-node-dx-p node)))
       (multiple-value-bind (v init shape) (%wrapper-var-init node)
         (declare (ignore init))
         (cond (v shape)
               (t (%allocation-shape (let-node-body node)))))))
    (call-node
     (let ((fn (call-node-function node))
           (args (call-node-args node)))
       (when (and (symbolp fn) (not (call-node-jump-p node)))
         (case fn
           ((cons) (when (= (length args) 2) ':single-cons))
           ((list) (cond ((= (length args) 1) ':single-cons)
                         ((>= (length args) 2) ':proper-list)))
           ((list*) (cond ((= (length args) 2) ':single-cons)
                          ((>= (length args) 3) ':list-spine)))
           ((vector) (when (<= (length args) +vector-open-limit+) ':vector))
           ((prim:%allocate)
            (when (= (length args) 2)
              (let ((tag (%constant-symbol (first args))))
                (when (and tag (not (member tag *ineligible-widetags*)))
                  ':object))))
           ((prim:%allocate-vector)
            (when (and (= (length args) 2) (%constant-symbol (first args)))
              ':vector))
           ((prim:%primitive)
            (when (and (>= (length args) 2)
                       (%safe-wrapper-fill-p node (second args)))
              (%allocation-shape (second args))))))))
    (otherwise nil)))

(defun %allocation-shape (node)
  "Memoized DX allocation shape of NODE."
  (multiple-value-bind (cached present) (gethash node *shape-cache*)
    (cond (present cached)
          (t (setf (gethash node *shape-cache*) (%compute-allocation-shape node))))))

(defun %mark-allocation (node nested-p owner)
  "Mark the allocating sub-node(s) of NODE as DX, owned by OWNER. When
NESTED-P is true, also mark newly allocated direct arguments of
CONS/LIST/LIST*/VECTOR. Record any looked-through inner LET-NODEs in
*MERGED-LETS* so they do not emit their own DX-RESTORE. Return T if any
node was marked."
  (typecase node
    (lambda-node
     (when (%eligible-closure-p node)
       (setf (lambda-node-dx-p node) t)
       t))
    (mv-call-node
     (when (%mv-list-node-p node)
       (setf (mv-call-node-dx-p node) t)
       t))
    (the-node
     (let ((check (the-node-check node)))
       (when (or (null check)
                 (and (keywordp check)
                      (%shape-satisfies-class-p (%allocation-shape (the-node-form node)) check)))
         (%mark-allocation (the-node-form node) nested-p owner))))
    (progn-node
     (and (progn-node-forms node)
          (%mark-allocation (car (last (progn-node-forms node))) nested-p owner)))
    (if-node
     (let ((a (%mark-allocation (if-node-then node) nested-p owner))
           (b (%mark-allocation (if-node-else node) nested-p owner)))
       (or a b)))
    (let-node
     (when (and (not (let-node-recursive-p node))
                (not (let-node-functions-p node))
                (not (let-node-dx-p node)))
       (multiple-value-bind (v init) (%wrapper-var-init node)
         (let ((marked (cond (v (%mark-allocation init nested-p owner))
                             (t (%mark-allocation (let-node-body node) nested-p owner)))))
           (when marked
             (setf (gethash node *merged-lets*) owner)
             t)))))
    (call-node
     (let ((fn (call-node-function node))
           (args (call-node-args node)))
       (when (and (symbolp fn) (not (call-node-jump-p node)))
         (case fn
           ((cons list list* vector)
            (when (%allocation-shape node)
              (setf (call-node-dx-p node) t)
              (when nested-p
                (dolist (arg args)
                  (%mark-allocation arg t owner)))
              t))
           ((prim:%allocate prim:%allocate-vector)
            (when (%allocation-shape node)
              (setf (call-node-dx-p node) t)
              t))
           ((prim:%primitive)
            (when (and (>= (length args) 2)
                       (%safe-wrapper-fill-p node (second args)))
              (%mark-allocation (second args) nested-p owner)))))))
    (otherwise nil)))

;;;; Control-flow safety: escaping contified jumps and tail calls

(defun %has-escaping-jump-p (node)
  "True if NODE contains a contified jump to a LOCAL-GROUP defined outside NODE."
  (let ((inner-groups '()))
    (labels ((walk (n)
               (typecase n
                 (let-node
                  (when (let-node-functions-p n)
                    (dolist (val (let-node-values n))
                      (when (and (lambda-node-p val) (lambda-node-group val))
                        (pushnew (lambda-node-group val) inner-groups))))
                  (or (some #'walk (let-node-values n))
                      (walk (let-node-body n))))
                 (call-node
                  (or (and (call-node-jump-p n)
                           (null (call-node-self n))
                           (let* ((fn (var-local-function (ref-node-var (call-node-function n))))
                                  (group (and fn (lambda-node-group fn))))
                             (and group (not (member group inner-groups)))))
                      (and (node-p (call-node-function n)) (walk (call-node-function n)))
                      (some #'walk (call-node-args n))))
                 (lambda-node
                  (when (lambda-node-group n)
                    (walk (lambda-node-body n))))
                 (t
                  (let ((found nil))
                    (map-children (lambda (c) (when (walk c) (setq found t))) n)
                    found)))))
      (walk node))))

(defun %scope-has-escaping-jump-p (scope-node)
  "True if any code inside SCOPE-NODE's DX contour (including init-forms,
MV-BIND form, or wrapped-call arguments) jumps to a LOCAL-GROUP defined
outside SCOPE-NODE."
  (etypecase scope-node
    (let-node (%has-escaping-jump-p scope-node))
    (mv-bind-node
     (or (%has-escaping-jump-p (mv-bind-node-form scope-node))
         (%has-escaping-jump-p (mv-bind-node-body scope-node))))
    (lambda-node
     (let ((found nil))
       (map-lambda-initializers (lambda (f) (when (%has-escaping-jump-p f) (setq found t)))
                                scope-node)
       (or found (%has-escaping-jump-p (lambda-node-body scope-node)))))
    (call-node
     (or (and (node-p (call-node-function scope-node))
              (%has-escaping-jump-p (call-node-function scope-node)))
         (some #'%has-escaping-jump-p (call-node-args scope-node))))))

(defun %real-call-p (node)
  "True if CALL-NODE compiles to an actual VM call rather than an open-coded
instruction or a contified jump."
  (and (call-node-p node)
       (not (call-node-jump-p node))
       (let ((fn (call-node-function node))
             (count (length (call-node-args node))))
         (or (node-p fn)
             (> count +vector-open-limit+)
             (not (member fn *open-coded-names*))))))

(defun %has-tail-call-p (node tail-p tail-blocks)
  "True if NODE (in TAIL-P position with enclosing TAIL-BLOCKS) may execute
a real tail call, directly or via RETURN-FROM or a contified local group."
  (labels ((walk (n tp blocks)
             (when (and (not tp) (null blocks))
               (return-from walk nil))
             (typecase n
               ((or constant-node ref-node global-ref-node function-node ltv-node go-node) nil)
               (call-node
                (or (and tp (%real-call-p n))
                    (and (call-node-jump-p n)
                         (null (call-node-self n))
                         (let* ((fn (var-local-function (ref-node-var (call-node-function n))))
                                (group (and fn (lambda-node-group fn))))
                           (and group
                                (eq (local-group-mode group) ':site)
                                (eq (local-group-continuation group) n)
                                (some (lambda (m) (walk (lambda-node-body m) tp blocks))
                                      (local-group-lambdas group)))))
                    (and (node-p (call-node-function n))
                         (walk (call-node-function n) nil blocks))
                    (some (lambda (a) (walk a nil blocks)) (call-node-args n))))
               (apply-node
                (or tp
                    (walk (apply-node-function n) nil blocks)
                    (some (lambda (a) (walk a nil blocks)) (apply-node-args n))))
               (mv-call-node
                (or (and tp (not (%mv-list-node-p n)))
                    (walk (mv-call-node-function n) nil blocks)
                    (walk (mv-call-node-form n) nil blocks)))
               (if-node
                (or (walk (if-node-test n) nil blocks)
                    (walk (if-node-then n) tp blocks)
                    (walk (if-node-else n) tp blocks)))
               (progn-node
                (do ((forms (progn-node-forms n) (rest forms)))
                    ((null forms) nil)
                  (when (walk (first forms) (and tp (null (rest forms))) blocks)
                    (return t))))
               (let-node
                (or (some (lambda (v)
                            (cond ((and (lambda-node-p v) (lambda-node-group v)
                                        (eq (local-group-mode (lambda-node-group v)) ':return))
                                   (walk (lambda-node-body v) t blocks))
                                  ((and (lambda-node-p v) (lambda-node-group v))
                                   nil)
                                  (t (walk v nil blocks))))
                          (let-node-values n))
                    (and (notany #'var-special-p (let-node-vars n))
                         (not (let-node-dx-p n))
                         (walk (let-node-body n) tp blocks))))
               (mv-bind-node
                (or (walk (mv-bind-node-form n) nil blocks)
                    (and (notany #'var-special-p (mv-bind-node-vars n))
                         (not (mv-bind-node-dx-p n))
                         (walk (mv-bind-node-body n) tp blocks))))
               (block-node
                (let ((info (block-node-block n)))
                  (unless (block-info-escapes-p info)
                    (walk (block-node-body n) tp
                          (if tp (cons info blocks) blocks)))))
               (return-node
                (let ((in-tail (and (member (return-node-block n) blocks) t)))
                  (walk (return-node-value n) in-tail blocks)))
               (the-node
                (or (walk (the-node-form n)
                          (and tp (not (eq (the-node-contract n) ':result)))
                          blocks)
                    (and (node-p (the-node-check n))
                         (walk (the-node-check n) nil blocks))))
               (tagbody-node
                (unless (tagbody-info-escapes-p (tagbody-node-info n))
                  (some (lambda (item)
                          (and (not (tag-info-p item)) (walk item nil blocks)))
                        (tagbody-node-items n))))
               (set-node (walk (set-node-value n) nil blocks))
               (global-set-node (walk (global-set-node-value n) nil blocks))
               (mv-prog1-node
                (or (walk (mv-prog1-node-first n) nil blocks)
                    (some (lambda (f) (walk f nil blocks)) (mv-prog1-node-forms n))))
               (catch-node (walk (catch-node-tag n) nil blocks))
               (throw-node
                (or (walk (throw-node-tag n) nil blocks)
                    (walk (throw-node-value n) nil blocks)))
               (progv-node
                (or (walk (progv-node-symbols n) nil blocks)
                    (walk (progv-node-values n) nil blocks)))
               (t nil))))
    (walk node tail-p tail-blocks)))

(defun %scope-has-tail-call-p (scope-node body-tail body-blocks outer-blocks)
  "True if any code inside SCOPE-NODE's DX contour (including LET init-forms
and MV-BIND form evaluated before binding) may execute a real tail call."
  (etypecase scope-node
    (let-node
     (or (some (lambda (v)
                 (cond ((and (lambda-node-p v) (lambda-node-group v)
                             (eq (local-group-mode (lambda-node-group v)) ':return))
                        (%has-tail-call-p (lambda-node-body v) t outer-blocks))
                       ((and (lambda-node-p v) (lambda-node-group v))
                        nil)
                       (t (%has-tail-call-p v nil outer-blocks))))
               (let-node-values scope-node))
         (%has-tail-call-p (let-node-body scope-node) body-tail body-blocks)))
    (mv-bind-node
     (or (%has-tail-call-p (mv-bind-node-form scope-node) nil outer-blocks)
         (%has-tail-call-p (mv-bind-node-body scope-node) body-tail body-blocks)))
    (lambda-node
     (let ((found nil))
       (map-lambda-initializers (lambda (f)
                                  (when (%has-tail-call-p f nil outer-blocks)
                                    (setq found t)))
                                scope-node)
       (or found (%has-tail-call-p (lambda-node-body scope-node) body-tail body-blocks))))))

;;;; Sound non-escape analysis (part b)

(defun %escapes-body-p (var shape body scope-node
                        &optional allow-return-p extra-nodes init-node shared-locals)
  "Return (VALUES ESCAPED-P DEP-LAMBDAS). ESCAPED-P is T if VAR (of SHAPE,
allocated by INIT-NODE if known) may escape SCOPE-NODE within BODY,
SCOPE-NODE's entry checks, and EXTRA-NODES, including via any error
condition that a fallible operation could signal with VAR as datum.
DEP-LAMBDAS lists the currently-DX closures that captured VAR or a tracked
alias, so revoking any of them implies VAR escapes. When ALLOW-RETURN-P is
true, returning VAR as the value of BODY itself is permitted (used for
wrapper LETs like MAKE-ARRAY)."
  (when (var-special-p var)
    (return-from %escapes-body-p (values t nil)))
  (let ((local-vars (or shared-locals (%local-vars-in scope-node)))
        (tracked (list var))
        (deps '())
        (list-shape-p (member shape '(:single-cons :proper-list :list-spine)))
        (spine-shape-p (member shape '(:proper-list :list-spine)))
        (changed t))
    (setf (gethash var local-vars) t)
    (do () ((not changed))
      (setq changed nil)
      (let ((local-blocks (make-hash-table :test 'eq))
            (in-closure-p nil))
        (labels ((escaped () (return-from %escapes-body-p (values t nil)))
                 (walk (node ctx)
                   (when (and (node-p node)
                              (intersection tracked (cddr (node-debug-site node))))
                     (escaped))
                   (typecase node
                     ((or constant-node global-ref-node function-node ltv-node go-node) nil)
                     (ref-node
                      (when (member (ref-node-var node) tracked)
                        (cond ((or (eq ctx ':effect) (eq ctx ':consume)) nil)
                              ((and (consp ctx) (eq (car ctx) ':bind))
                               (dolist (target (cdr ctx))
                                 (cond ((and (not (var-special-p target))
                                             (gethash target local-vars))
                                        (unless (member target tracked)
                                          (push target tracked)
                                          (setq changed t)))
                                       (t (escaped)))))
                              (t (escaped)))))
                     (the-node
                      (let ((check (the-node-check node)))
                        (cond ((null check)
                               (walk (the-node-form node) ctx))
                              ((and (keywordp check) (%shape-satisfies-class-p shape check))
                               (walk (the-node-form node) ctx))
                              (t
                               (walk (the-node-form node) ':escape)
                               (when (node-p check)
                                 (walk check ':escape))))))
                     (progn-node
                      (do ((forms (progn-node-forms node) (rest forms)))
                          ((null forms))
                        (walk (first forms) (if (rest forms) ':effect ctx))))
                     (if-node
                      (walk (if-node-test node) ':consume)
                      (walk (if-node-then node) ctx)
                      (walk (if-node-else node) ctx))
                     (set-node
                      (let ((target (set-node-var node))
                            (val (set-node-value node)))
                        (cond ((or (eq ctx ':escape)
                                   (var-special-p target)
                                   (not (gethash target local-vars)))
                               (walk val ':escape))
                              ((and (consp ctx) (eq (car ctx) ':bind))
                               (walk val (cons ':bind (cons target (cdr ctx)))))
                              (t (walk val (list ':bind target))))))
                     (global-set-node
                      (walk (global-set-node-value node) ':escape))
                     (let-node
                      (cond ((let-node-recursive-p node)
                             (dolist (val (let-node-values node))
                               (walk val ':consume)))
                            (t (mapc (lambda (v val)
                                       (cond ((and (not (var-special-p v))
                                                   (gethash v local-vars))
                                              (walk val (list ':bind v)))
                                             (t (walk val ':escape))))
                                     (let-node-vars node) (let-node-values node))))
                      (map-entry-checks (lambda (c) (walk c ':consume)) (let-node-vars node))
                      (walk (let-node-body node) ctx))
                     (mv-bind-node
                      (walk (mv-bind-node-form node) ':escape)
                      (walk (mv-bind-node-body node) ctx))
                     (block-node
                      (setf (gethash (block-node-block node) local-blocks) ctx)
                      (walk (block-node-body node) ctx))
                     (return-node
                      (multiple-value-bind (bctx present)
                          (gethash (return-node-block node) local-blocks)
                        (walk (return-node-value node) (if present bctx ':escape))))
                     (tagbody-node
                      (dolist (item (tagbody-node-items node))
                        (unless (tag-info-p item)
                          (walk item ':effect))))
                     (catch-node
                      (walk (catch-node-tag node) ':consume)
                      (walk (catch-node-body node) ctx))
                     (throw-node
                      (walk (throw-node-tag node) ':escape)
                      (walk (throw-node-value node) ':escape))
                     (protect-node
                      (walk (protect-node-form node) ctx)
                      (walk (protect-node-cleanup node) ':effect))
                     (mv-prog1-node
                      (walk (mv-prog1-node-first node) ctx)
                      (dolist (f (mv-prog1-node-forms node))
                        (walk f ':effect)))
                     (progv-node
                      (walk (progv-node-symbols node) ':escape)
                      (walk (progv-node-values node) ':escape)
                      (walk (progv-node-body node) ctx))
                     (lambda-node
                      (cond ((lambda-node-group node)
                             ;; Contified local function runs in this frame.
                             (walk (lambda-node-body node) ':escape))
                            ((intersection tracked (lambda-node-free-vars node))
                             (cond ((lambda-node-dx-p node)
                                    (pushnew node deps :test #'eq)
                                    (let ((prev in-closure-p))
                                      (setq in-closure-p t)
                                      (map-lambda-initializers (lambda (f) (walk f ':escape)) node)
                                      (walk (lambda-node-body node) ':escape)
                                      (setq in-closure-p prev)))
                                   (t (escaped))))))
                     (apply-node
                      (walk (apply-node-function node) ':escape)
                      (do ((tail (apply-node-args node) (rest tail)))
                          ((null tail))
                        (walk (first tail)
                              (if (and (null (rest tail)) (not in-closure-p)
                                       (eq shape ':proper-list))
                                  ':consume
                                  ':escape))))
                     (mv-call-node
                      (walk (mv-call-node-function node) ':escape)
                      (walk (mv-call-node-form node) ':escape))
                     (call-node
                      (let ((fn (call-node-function node))
                            (args (call-node-args node)))
                        (cond ((call-node-jump-p node)
                               (let ((target (or (call-node-self node)
                                                 (var-local-function (ref-node-var fn)))))
                                 (mapc (lambda (arg param)
                                         (walk arg (if (gethash param local-vars)
                                                       (list ':bind param)
                                                       ':escape)))
                                       args (lambda-node-required target))))
                              ((node-p fn)
                               (walk fn (if (and (eq shape ':closure)
                                                 (%lambda-accepts-arity-p init-node (length args)))
                                            ':consume
                                            ':escape))
                               (dolist (a args) (walk a ':escape)))
                              ((member fn *total-consumers*)
                               (dolist (a args) (walk a ':consume)))
                              ((and list-shape-p (member fn '(car first endp)))
                               (dolist (a args) (walk a ':consume)))
                              ((and list-shape-p (member fn '(cdr rest)))
                               (dolist (a args)
                                 (walk a (if spine-shape-p ctx ':consume))))
                              ((and (eq shape ':single-cons) (member fn '(rplaca rplacd)))
                               (walk (first args) ctx)
                               (walk (second args) ':escape))
                              ((and (eq shape ':proper-list) (member fn *proper-list-consumers*))
                               (dolist (a args) (walk a ':consume)))
                              ((and (eq shape ':proper-list) (eq fn 'nth) (= (length args) 2))
                               (walk (first args) ':escape)
                               (walk (second args) ':consume))
                              ((and (eq shape ':proper-list) (member fn *proper-list-cdrs*))
                               (dolist (a args) (walk a ctx)))
                              ((and (eq shape ':vector) (eq fn 'length))
                               (dolist (a args) (walk a ':consume)))
                              ((and (member shape '(:vector :object :closure))
                                    (eq fn 'prim:%header-info))
                               (dolist (a args) (walk a ':consume)))
                              ((and allow-return-p
                                    (%safe-wrapper-fill-p node init-node))
                               (walk (second args) ctx)
                               (walk (third args) ':escape)
                               (dolist (a (cdddr args)) (walk a ':consume)))
                              (t
                               (let ((slots (and (eq shape ':closure)
                                                 (%downward-call-slots fn args))))
                                 (loop :for a :in args
                                       :for i :from 0
                                       :do (let ((slot (and slots (assoc i slots))))
                                             (walk a (if (and slot
                                                              (%lambda-accepts-arity-p init-node (cdr slot)))
                                                         ':consume
                                                         ':escape))))))))))))
          (when (let-node-p scope-node)
            (map-entry-checks (lambda (c) (walk c ':consume)) (let-node-vars scope-node)))
          (when (lambda-node-p scope-node)
            (map-lambda-initializers (lambda (c) (walk c ':consume)) scope-node))
          (dolist (extra extra-nodes)
            (walk extra ':escape))
          (walk body (if allow-return-p ':consume ':escape)))))
    (values nil deps)))

(defun %escapes-except-return-p (var shape body let-node init-node)
  (%escapes-body-p var shape body let-node t nil init-node))

(defun %escapes-p (var shape body scope-node &optional extra-nodes init-node shared-locals)
  (%escapes-body-p var shape body scope-node nil extra-nodes init-node shared-locals))

;;;; Definite-escape disproof (for SAFETY 0 user DX declarations & sanity check)

(defun %must-contain-p (node must-vars shape &optional elements-p)
  "True if NODE definitely evaluates to one of MUST-VARS (or a newly
constructed object containing one). When ELEMENTS-P is true, also treat
direct element reads of MUST-VARS as containing a nested allocation."
  (typecase node
    (ref-node (and (member (ref-node-var node) must-vars) t))
    (the-node (%must-contain-p (the-node-form node) must-vars shape elements-p))
    (progn-node
     (and (progn-node-forms node)
          (%must-contain-p (car (last (progn-node-forms node))) must-vars shape elements-p)))
    (if-node
     (let ((test (if-node-test node)))
       (cond ((and (constant-node-p test) (null (constant-node-value test)))
              (%must-contain-p (if-node-else node) must-vars shape elements-p))
             ((constant-node-p test)
              (%must-contain-p (if-node-then node) must-vars shape elements-p))
             (t (or (%must-contain-p (if-node-then node) must-vars shape elements-p)
                    (%must-contain-p (if-node-else node) must-vars shape elements-p))))))
    (let-node
     (let ((extended must-vars))
       (unless (let-node-recursive-p node)
         (mapc (lambda (v val)
                 (when (and (not (var-special-p v)) (not (var-assigned-p v))
                            (%must-contain-p val must-vars shape elements-p))
                   (push v extended)))
               (let-node-vars node) (let-node-values node)))
       (%must-contain-p (let-node-body node) extended shape elements-p)))
    (block-node
     (or (%must-contain-p (block-node-body node) must-vars shape elements-p)
         (%block-return-contains-p (block-node-block node) (block-node-body node)
                                   must-vars shape elements-p)))
    (lambda-node
     (and (not (lambda-node-group node))
          (not (lambda-node-dx-p node))
          (not (null (intersection must-vars (lambda-node-free-vars node))))))
    (call-node
     (let ((fn (call-node-function node))
           (args (call-node-args node)))
       (when (and (symbolp fn) (not (call-node-jump-p node)))
         (cond ((member fn '(cons list list* vector values))
                (some (lambda (a) (%must-contain-p a must-vars shape elements-p)) args))
               ((member fn '(rplaca rplacd identity))
                (and args (%must-contain-p (first args) must-vars shape elements-p)))
               ((member fn '(cdr rest cddr cdddr cddddr))
                (and (or (member shape '(:proper-list :list-spine)) elements-p)
                     args (%must-contain-p (first args) must-vars shape elements-p)))
               ((and elements-p
                     (member fn '(car first caar cadr cdar second third fourth
                                  caddr cadddr svref aref prim:%aref1 elt values-list)))
                (and args (%must-contain-p (first args) must-vars shape elements-p)))
               ((and elements-p (eq fn 'nth) (cdr args))
                (%must-contain-p (second args) must-vars shape elements-p))
               ((member (%primitive-kind node) '(:fill-vector :replace-vector))
                (%must-contain-p (second args) must-vars shape elements-p))))))
    (otherwise nil)))

(defun %block-return-contains-p (target-block node must-vars shape elements-p)
  (let ((found nil))
    (labels ((walk (n)
               (typecase n
                 (return-node
                  (when (and (eq (return-node-block n) target-block)
                             (%must-contain-p (return-node-value n) must-vars shape elements-p))
                    (setq found t))
                  (walk (return-node-value n)))
                 (t (map-children #'walk n)))))
      (walk node)
      found)))

(defun %definitely-escapes-p (var shape body scope-node &optional elements-p)
  "Return T if the compiler can PROVE that VAR (or its nested elements when
ELEMENTS-P is true) escapes SCOPE-NODE along a reachable exit or assignment."
  (when (var-special-p var)
    (return-from %definitely-escapes-p nil))
  (let ((local-vars (%local-vars-in scope-node))
        (local-blocks '())
        (local-catches '())
        (outer-sets (make-hash-table :test 'eq))
        (bad-outer-sets '())
        (must-vars (list var)))
    (setf (gethash var local-vars) t)
    (when (%must-contain-p body must-vars shape elements-p)
      (return-from %definitely-escapes-p t))
    (labels ((walk (n mv)
               (typecase n
                 (block-node
                  (push (block-node-block n) local-blocks)
                  (walk (block-node-body n) mv)
                  (pop local-blocks))
                 (catch-node
                  (let ((tag (and (constant-node-p (catch-node-tag n))
                                  (constant-node-value (catch-node-tag n)))))
                    (walk (catch-node-tag n) mv)
                    (push tag local-catches)
                    (walk (catch-node-body n) mv)
                    (pop local-catches)))
                 (return-node
                  (when (and (not (member (return-node-block n) local-blocks))
                             (%must-contain-p (return-node-value n) mv shape elements-p))
                    (return-from %definitely-escapes-p t))
                  (walk (return-node-value n) mv))
                 (throw-node
                  (let ((tag (and (constant-node-p (throw-node-tag n))
                                  (constant-node-value (throw-node-tag n)))))
                    (when (and (not (and tag (member tag local-catches)))
                               (%must-contain-p (throw-node-value n) mv shape elements-p))
                      (return-from %definitely-escapes-p t)))
                  (walk (throw-node-tag n) mv)
                  (walk (throw-node-value n) mv))
                 (call-node
                  (when (and (call-node-jump-p n) (call-node-self n)
                             (not (eq (call-node-self n) scope-node))
                             (some (lambda (a) (%must-contain-p a mv shape elements-p))
                                   (call-node-args n)))
                    (return-from %definitely-escapes-p t))
                  (map-children (lambda (c) (walk c mv)) n))
                 (set-node
                  (let ((target (set-node-var n))
                        (val (set-node-value n)))
                    (unless (or (var-special-p target) (gethash target local-vars))
                      (incf (gethash target outer-sets 0))
                      (when (%must-contain-p val mv shape elements-p)
                        (pushnew target bad-outer-sets)))
                    (walk val mv)))
                 (let-node
                  (let ((extended mv))
                    (dolist (val (let-node-values n))
                      (walk val mv))
                    (unless (let-node-recursive-p n)
                      (mapc (lambda (v val)
                              (when (and (not (var-special-p v)) (not (var-assigned-p v))
                                         (%must-contain-p val mv shape elements-p))
                                (push v extended)))
                            (let-node-vars n) (let-node-values n)))
                    (walk (let-node-body n) extended)))
                 (t (map-children (lambda (c) (walk c mv)) n)))))
      (walk body must-vars))
    ;; If VAR is assigned to an outer lexical variable that has no other
    ;; assignment in SCOPE-NODE and is referenced elsewhere, it escapes.
    (dolist (outer bad-outer-sets nil)
      (when (and (= 1 (gethash outer outer-sets 0))
                 (> (var-uses outer) 1))
        (return t)))))

;;;; Main DX pass

(defun %authorize-binding (var shape body scope-node body-tail body-blocks outer-blocks
                           &optional extra-nodes init-node)
  "Decide whether VAR (of SHAPE, initialized by INIT-NODE if known) in
SCOPE-NODE should be DX-allocated. Return (VALUES DX-P NESTED-P)."
  (when (>= (lambda-node-debug *current-lambda*) 2)
    (return-from %authorize-binding (values nil nil)))
  (when (%scope-has-escaping-jump-p scope-node)
    (return-from %authorize-binding (values nil nil)))
  (let ((decl (var-dx-declared var)))
    (cond ((or (eq decl ':trusted) (eq decl ':user-unsafe))
           ;; (a) safety 0 user declaration, or (c) internal trusted declaration:
           ;; honor unless the compiler can PROVE it is wrong.
           (unless (%definitely-escapes-p var shape body scope-node)
             (values t (not (%definitely-escapes-p var shape body scope-node t)))))
          (t
           ;; (b) automatic non-escape proof at all safety levels:
           ;; never break a tail call.
           (unless (%scope-has-tail-call-p scope-node body-tail body-blocks outer-blocks)
             (when (not (%escapes-p var shape body scope-node extra-nodes init-node))
               (values t nil)))))))

(defun %scan-labels-candidates (node auto all-values shared-locals)
  "Single-pass escape and dependency scan for all automatic LABELS closure
candidates AUTO in NODE. Return (VALUES ESCAPED-TABLE ALIASED-LIST DEPENDENTS).
Any candidate aliased into a local lexical variable is returned in ALIASED-LIST
for fallback checking via %ESCAPES-P."
  (let ((cand-map (make-hash-table :test 'eq))
        (escaped (make-hash-table :test 'eq))
        (aliased-set (make-hash-table :test 'eq))
        (aliased '())
        (dependents (make-hash-table :test 'eq))
        (visited-lambdas (make-hash-table :test 'eq))
        (local-blocks (make-hash-table :test 'eq)))
    (dolist (entry auto)
      (setf (gethash (car entry) cand-map) entry))
    (labels ((mark-escaped (entry)
               (setf (gethash entry escaped) t))
             (mark-aliased (entry)
               (unless (or (gethash entry escaped) (gethash entry aliased-set))
                 (setf (gethash entry aliased-set) t)
                 (push entry aliased)))
             (walk-lambda (lam)
               (unless (gethash lam visited-lambdas)
                 (setf (gethash lam visited-lambdas) t)
                 (let ((dx (lambda-node-dx-p lam))
                       (captures-any nil))
                   (dolist (v (lambda-node-free-vars lam))
                     (let ((entry (gethash v cand-map)))
                       (when entry
                         (setq captures-any t)
                         (cond (dx
                                (unless (eq lam (cdr entry))
                                  (push entry (gethash lam dependents))))
                               (t (mark-escaped entry))))))
                   (when (and dx captures-any)
                     (map-lambda-initializers (lambda (f) (walk f ':escape)) lam)
                     (walk (lambda-node-body lam) ':escape)))))
             (walk (n ctx)
               (when (and (node-p n) (node-debug-site n))
                 (dolist (v (cddr (node-debug-site n)))
                   (let ((entry (gethash v cand-map)))
                     (when entry (mark-escaped entry)))))
               (typecase n
                 ((or constant-node global-ref-node function-node ltv-node go-node) nil)
                 (ref-node
                  (let ((entry (gethash (ref-node-var n) cand-map)))
                    (when entry
                      (cond ((or (eq ctx ':effect) (eq ctx ':consume)) nil)
                            ((eq ctx ':bind) (mark-aliased entry))
                            ((and (consp ctx) (eq (car ctx) ':call-arity))
                             (unless (%lambda-accepts-arity-p (cdr entry) (cdr ctx))
                               (mark-escaped entry)))
                            (t (mark-escaped entry))))))
                 (the-node
                  (let ((check (the-node-check n)))
                    (cond ((or (null check)
                               (and (keywordp check) (%shape-satisfies-class-p ':closure check)))
                           (walk (the-node-form n) ctx))
                          (t (walk (the-node-form n) ':escape)
                             (when (node-p check)
                               (walk check ':escape))))))
                 (progn-node
                  (do ((forms (progn-node-forms n) (rest forms)))
                      ((null forms))
                    (walk (first forms) (if (rest forms) ':effect ctx))))
                 (if-node
                  (walk (if-node-test n) ':consume)
                  (walk (if-node-then n) ctx)
                  (walk (if-node-else n) ctx))
                 (set-node
                  (let ((target (set-node-var n))
                        (val (set-node-value n)))
                    (cond ((or (eq ctx ':escape)
                               (var-special-p target)
                               (not (gethash target shared-locals)))
                           (walk val ':escape))
                          (t (walk val ':bind)))))
                 (global-set-node
                  (walk (global-set-node-value n) ':escape))
                 (let-node
                  (cond ((let-node-recursive-p n)
                         (dolist (val (let-node-values n))
                           (walk val ':consume)))
                        (t (mapc (lambda (v val)
                                   (cond ((and (not (var-special-p v))
                                               (gethash v shared-locals))
                                          (walk val ':bind))
                                         (t (walk val ':escape))))
                                 (let-node-vars n) (let-node-values n))))
                  (map-entry-checks (lambda (c) (walk c ':consume)) (let-node-vars n))
                  (walk (let-node-body n) ctx))
                 (mv-bind-node
                  (walk (mv-bind-node-form n) ':escape)
                  (walk (mv-bind-node-body n) ctx))
                 (block-node
                  (setf (gethash (block-node-block n) local-blocks) ctx)
                  (walk (block-node-body n) ctx))
                 (return-node
                  (multiple-value-bind (bctx present)
                      (gethash (return-node-block n) local-blocks)
                    (walk (return-node-value n) (if present bctx ':escape))))
                 (tagbody-node
                  (dolist (item (tagbody-node-items n))
                    (unless (tag-info-p item)
                      (walk item ':effect))))
                 (catch-node
                  (walk (catch-node-tag n) ':consume)
                  (walk (catch-node-body n) ctx))
                 (throw-node
                  (walk (throw-node-tag n) ':escape)
                  (walk (throw-node-value n) ':escape))
                 (protect-node
                  (walk (protect-node-form n) ctx)
                  (walk (protect-node-cleanup n) ':effect))
                 (mv-prog1-node
                  (walk (mv-prog1-node-first n) ctx)
                  (dolist (f (mv-prog1-node-forms n))
                    (walk f ':effect)))
                 (progv-node
                  (walk (progv-node-symbols n) ':escape)
                  (walk (progv-node-values n) ':escape)
                  (walk (progv-node-body n) ctx))
                 (lambda-node
                  (cond ((lambda-node-group n)
                         (walk (lambda-node-body n) ':escape))
                        (t (walk-lambda n))))
                 (apply-node
                  (walk (apply-node-function n) ':escape)
                  (dolist (a (apply-node-args n)) (walk a ':escape)))
                 (mv-call-node
                  (walk (mv-call-node-function n) ':escape)
                  (walk (mv-call-node-form n) ':escape))
                 (call-node
                  (let ((fn (call-node-function n))
                        (args (call-node-args n)))
                    (cond ((call-node-jump-p n)
                           (let ((target (or (call-node-self n)
                                             (var-local-function (ref-node-var fn)))))
                             (mapc (lambda (arg param)
                                     (walk arg (if (gethash param shared-locals)
                                                   ':bind
                                                   ':escape)))
                                   args (lambda-node-required target))))
                          ((node-p fn)
                           (walk fn (cons ':call-arity (length args)))
                           (dolist (a args) (walk a ':escape)))
                          ((or (member fn *total-consumers*)
                               (eq fn 'prim:%header-info))
                           (dolist (a args) (walk a ':consume)))
                          (t
                           (let ((slots (%downward-call-slots fn args)))
                             (loop :for a :in args
                                   :for i :from 0
                                   :do (let ((slot (and slots (assoc i slots))))
                                         (walk a (if slot
                                                     (cons ':call-arity (cdr slot))
                                                     ':escape))))))))))))
      (map-entry-checks (lambda (c) (walk c ':consume)) (let-node-vars node))
      (dolist (val all-values)
        (walk val ':escape))
      (walk (let-node-body node) ':escape))
    (values escaped (nreverse aliased) dependents)))

(defun %analyze-labels-dx (node body-tail body-blocks outer-blocks)
  "Authorize DX allocation for LABELS closures in NODE in a single AST scan
plus linear worklist revocation, falling back to %ESCAPES-P only for closures
aliased into local variables."
  (when (or (>= (lambda-node-debug *current-lambda*) 2)
            (%scope-has-escaping-jump-p node))
    (return-from %analyze-labels-dx))
  (let ((declared '())
        (auto '())
        (all-values (let-node-values node))
        (body (let-node-body node)))
    (mapc (lambda (var val)
            (when (and (not (var-constant var))
                       (not (var-local-function var))
                       (plusp (var-uses var))
                       (%eligible-closure-p val))
              (if (member (var-dx-declared var) '(:trusted :user-unsafe))
                  (push (cons var val) declared)
                  (push (cons var val) auto))))
          (let-node-vars node) all-values)
    (setq declared (nreverse declared)
          auto (nreverse auto))
    ;; Process declared candidates first so their DX status is final.
    (dolist (entry declared)
      (unless (%definitely-escapes-p (car entry) ':closure body node)
        (setf (lambda-node-dx-p (cdr entry)) t)))
    ;; Tentatively mark all automatic candidates DX, scan the LABELS form once
    ;; for direct escapes, aliases, and capture dependencies, then propagate
    ;; revocations over the dependency graph.
    (when (and auto
               (not (%scope-has-tail-call-p node body-tail body-blocks outer-blocks)))
      (dolist (entry auto)
        (setf (lambda-node-dx-p (cdr entry)) t))
      (let ((shared-locals (%local-vars-in node))
            (revoked '()))
        (multiple-value-bind (escaped aliased dependents)
            (%scan-labels-candidates node auto all-values shared-locals)
          (flet ((drain ()
                   (do () ((null revoked))
                     (let ((dead (pop revoked)))
                       (dolist (entry (gethash dead dependents))
                         (let ((val (cdr entry)))
                           (when (lambda-node-dx-p val)
                             (setf (lambda-node-dx-p val) nil)
                             (push val revoked))))))))
            (dolist (entry auto)
              (when (gethash entry escaped)
                (setf (lambda-node-dx-p (cdr entry)) nil)
                (push (cdr entry) revoked)))
            (drain)
            (when aliased
              (dolist (entry aliased)
                (let ((var (car entry)) (val (cdr entry)))
                  (when (lambda-node-dx-p val)
                    (multiple-value-bind (esc deps)
                        (%escapes-p var ':closure body node all-values val shared-locals)
                      (cond (esc
                             (setf (lambda-node-dx-p val) nil)
                             (push val revoked))
                            (t
                             (dolist (dep deps)
                               (unless (eq dep val)
                                 (push entry (gethash dep dependents))))))))))
              (drain))))))
    (dolist (list (list declared auto))
      (dolist (entry list)
        (when (lambda-node-dx-p (cdr entry))
          (setf (var-dx-p (car entry)) t
                (let-node-dx-p node) t))))))

(defun %analyze-downward-call (node tail-p tail-blocks)
  "Mark anonymous closure arguments to known downward CL functions as DX
when their lambda list accepts the exact arity the callee supplies, without
breaking a tail call or enclosing an escaping contified jump."
  (when (>= (lambda-node-debug *current-lambda*) 2)
    (return-from %analyze-downward-call))
  (let ((fn (call-node-function node))
        (args (call-node-args node)))
    (when (and (symbolp fn) (not (call-node-jump-p node))
               (not (and tail-p (eq fn 'funcall)))
               (not (%scope-has-escaping-jump-p node))
               (notany (lambda (a) (%has-tail-call-p a nil tail-blocks)) args))
      (dolist (slot (%downward-call-slots fn args))
        (let ((arg (nth (car slot) args)))
          (when (and (%eligible-closure-p arg) (%lambda-accepts-arity-p arg (cdr slot)))
            (setf (lambda-node-dx-p arg) t
                  (call-node-dx-wrap-p node) t)))))))

(defun %walk-dx (node tail-p tail-blocks)
  "Post-order walk marking DX bindings, closures, and downward calls."
  (typecase node
    (lambda-node
     (let ((group (lambda-node-group node)))
       (cond (group
              ;; Contified local functions run in their parent's frame.
              (let ((in-tail (or (eq (local-group-mode group) ':return)
                                 tail-p
                                 (not (null tail-blocks)))))
                (%walk-dx (lambda-node-body node) in-tail tail-blocks)))
             (t
              (let ((*current-lambda* node))
                (map-lambda-initializers (lambda (f) (%walk-dx f nil '())) node)
                (%walk-dx (lambda-node-body node) t '())
                (let ((rest (lambda-node-rest node)))
                  (when (and rest (not (var-special-p rest))
                             (< (lambda-node-debug node) 2))
                    (let ((key-defaults (mapcar #'third (lambda-node-keys node))))
                      (multiple-value-bind (ok nested)
                          (%authorize-binding rest ':proper-list (lambda-node-body node) node
                                              t '() '() key-defaults)
                        (declare (ignore nested))
                        (when ok
                          (setf (var-dx-p rest) t
                                (lambda-node-dx-contour-p node) t)))))))))))
    (let-node
     (dolist (val (let-node-values node))
       (%walk-dx val nil tail-blocks))
     (map-entry-checks (lambda (c) (%walk-dx c nil tail-blocks)) (let-node-vars node))
     (let* ((plain (notany #'var-special-p (let-node-vars node)))
            (will-dx-p
              (and (not (let-node-recursive-p node))
                   (< (lambda-node-debug *current-lambda*) 2)
                   (not (%scope-has-escaping-jump-p node))
                   (some (lambda (var val)
                           (and (member (var-dx-declared var) '(:trusted :user-unsafe))
                                (not (var-constant var))
                                (not (var-local-function var))
                                (let ((shape (%allocation-shape val)))
                                  (and shape
                                       (not (%definitely-escapes-p var shape
                                                                   (let-node-body node) node))))))
                         (let-node-vars node) (let-node-values node))))
            (body-tail (and tail-p plain (not will-dx-p)))
            (body-blocks (if (and plain (not will-dx-p)) tail-blocks '())))
       (%walk-dx (let-node-body node) body-tail body-blocks)
       ;; Process bindings after children so inner DX closures are already marked.
       (cond ((let-node-recursive-p node)
              (%analyze-labels-dx node body-tail body-blocks tail-blocks))
             (t
              (let ((any-dx nil))
                (mapc (lambda (var val)
                        (unless (or (var-constant var) (var-local-function var)
                                    (and (let-node-functions-p node) (zerop (var-uses var))))
                          (let ((shape (%allocation-shape val)))
                            (when shape
                              (multiple-value-bind (ok nested)
                                  (%authorize-binding var shape (let-node-body node) node
                                                      body-tail body-blocks tail-blocks nil val)
                                (when (and ok (%mark-allocation val nested node))
                                  (setf (var-dx-p var) t
                                        any-dx t)))))))
                      (let-node-vars node) (let-node-values node))
                (when any-dx
                  (setf (let-node-dx-p node) t)))))))
    (mv-bind-node
     (%walk-dx (mv-bind-node-form node) nil tail-blocks)
     (let ((plain (notany #'var-special-p (mv-bind-node-vars node))))
       (%walk-dx (mv-bind-node-body node) (and tail-p plain) (if plain tail-blocks '()))))
    (if-node
     (%walk-dx (if-node-test node) nil tail-blocks)
     (%walk-dx (if-node-then node) tail-p tail-blocks)
     (%walk-dx (if-node-else node) tail-p tail-blocks))
    (progn-node
     (do ((forms (progn-node-forms node) (rest forms)))
         ((null forms))
       (%walk-dx (first forms) (and tail-p (null (rest forms))) tail-blocks)))
    (block-node
     (let ((info (block-node-block node)))
       (cond ((block-info-escapes-p info)
              (%walk-dx (block-node-body node) nil '()))
             (t (%walk-dx (block-node-body node) tail-p
                          (if tail-p (cons info tail-blocks) tail-blocks))))))
    (return-node
     (let ((in-tail (and (member (return-node-block node) tail-blocks) t)))
       (%walk-dx (return-node-value node) in-tail tail-blocks)))
    (the-node
     (%walk-dx (the-node-form node)
               (and tail-p (not (eq (the-node-contract node) ':result)))
               tail-blocks)
     (when (node-p (the-node-check node))
       (%walk-dx (the-node-check node) nil tail-blocks)))
    (tagbody-node
     (let ((blocks (if (tagbody-info-escapes-p (tagbody-node-info node)) '() tail-blocks)))
       (dolist (item (tagbody-node-items node))
         (unless (tag-info-p item)
           (%walk-dx item nil blocks)))))
    (catch-node
     (%walk-dx (catch-node-tag node) nil tail-blocks)
     (%walk-dx (catch-node-body node) nil '()))
    (protect-node
     (%walk-dx (protect-node-form node) nil '())
     (%walk-dx (protect-node-cleanup node) nil '()))
    (progv-node
     (%walk-dx (progv-node-symbols node) nil tail-blocks)
     (%walk-dx (progv-node-values node) nil tail-blocks)
     (%walk-dx (progv-node-body node) nil '()))
    (mv-prog1-node
     (%walk-dx (mv-prog1-node-first node) nil tail-blocks)
     (dolist (f (mv-prog1-node-forms node))
       (%walk-dx f nil tail-blocks))
     (when (or (some #'%has-escaping-jump-p (mv-prog1-node-forms node))
               (some (lambda (f) (%has-tail-call-p f nil tail-blocks))
                     (mv-prog1-node-forms node)))
       (setf (mv-prog1-node-dx-p node) nil)))
    (call-node
     (when (node-p (call-node-function node))
       (%walk-dx (call-node-function node) nil tail-blocks))
     (dolist (arg (call-node-args node))
       (%walk-dx arg nil tail-blocks))
     (%analyze-downward-call node tail-p tail-blocks))
    (t (map-children (lambda (c) (%walk-dx c nil tail-blocks)) node))))

;;;; Value cells and exit points captured only by DX closures

(defun %merged-owner (scope)
  "Follow *MERGED-LETS* to the outermost DX owner of SCOPE, or NIL if SCOPE
is not a merged inner LET-NODE."
  (let ((owner (gethash scope *merged-lets*)))
    (when owner
      (loop :for next := (gethash owner *merged-lets*)
            :while next
            :do (setq owner next))
      owner)))

(defun %scope-has-dx-p (scope)
  (etypecase scope
    (let-node (let-node-dx-p scope))
    (mv-bind-node (mv-bind-node-dx-p scope))
    (lambda-node (lambda-node-dx-contour-p scope))))

(defun %mark-cells-and-exits (root)
  "Mark value cells and exit-point tokens as DX when every non-contified
closure that captures them is itself DX. Process scopes in deterministic
AST order."
  (let ((capturers (make-hash-table :test 'eq))
        (var-entries '())
        (debug-vars (make-hash-table :test 'eq))
        (blocks '())
        (tagbodies '()))
    (labels ((record (node tail-p tail-blocks)
               (dolist (v (cddr (node-debug-site node)))
                 (setf (gethash v debug-vars) t))
               (typecase node
                 (lambda-node
                  (let ((group (lambda-node-group node)))
                    (cond (group
                           (let ((in-tail (or (eq (local-group-mode group) ':return)
                                              tail-p
                                              (not (null tail-blocks)))))
                             (record (lambda-node-body node) in-tail tail-blocks)))
                          (t
                           (dolist (v (lambda-node-free-vars node))
                             (push node (gethash v capturers)))
                           (dolist (v (lambda-parameters node))
                             (push (list v node t '() '()) var-entries))
                           (map-lambda-initializers (lambda (f) (record f nil '())) node)
                           (record (lambda-node-body node) t '())))))
                 (let-node
                  (let* ((plain (notany #'var-special-p (let-node-vars node)))
                         (btail (and tail-p plain))
                         (bblocks (if plain tail-blocks '())))
                    (dolist (v (let-node-vars node))
                      (push (list v node btail bblocks tail-blocks) var-entries))
                    (dolist (val (let-node-values node)) (record val nil tail-blocks))
                    (map-entry-checks (lambda (c) (record c nil tail-blocks)) (let-node-vars node))
                    (record (let-node-body node) btail bblocks)))
                 (mv-bind-node
                  (let* ((plain (notany #'var-special-p (mv-bind-node-vars node)))
                         (btail (and tail-p plain))
                         (bblocks (if plain tail-blocks '())))
                    (dolist (v (mv-bind-node-vars node))
                      (push (list v node btail bblocks tail-blocks) var-entries))
                    (record (mv-bind-node-form node) nil tail-blocks)
                    (record (mv-bind-node-body node) btail bblocks)))
                 (block-node
                  (let ((info (block-node-block node)))
                    (when (block-info-escapes-p info)
                      (push info blocks))
                    (cond ((block-info-escapes-p info)
                           (record (block-node-body node) nil '()))
                          (t (record (block-node-body node) tail-p
                                     (if tail-p (cons info tail-blocks) tail-blocks))))))
                 (return-node
                  (let ((in-tail (and (member (return-node-block node) tail-blocks) t)))
                    (record (return-node-value node) in-tail tail-blocks)))
                 (tagbody-node
                  (let* ((info (tagbody-node-info node))
                         (escaping (tagbody-info-escapes-p info))
                         (next-blocks (if escaping '() tail-blocks)))
                    (when escaping
                      (push info tagbodies))
                    (dolist (item (tagbody-node-items node))
                      (unless (tag-info-p item)
                        (record item nil next-blocks)))))
                 (catch-node
                  (record (catch-node-tag node) nil tail-blocks)
                  (record (catch-node-body node) nil '()))
                 (protect-node
                  (record (protect-node-form node) nil '())
                  (record (protect-node-cleanup node) nil '()))
                 (progv-node
                  (record (progv-node-symbols node) nil tail-blocks)
                  (record (progv-node-values node) nil tail-blocks)
                  (record (progv-node-body node) nil '()))
                 (mv-prog1-node
                  (record (mv-prog1-node-first node) nil tail-blocks)
                  (dolist (f (mv-prog1-node-forms node))
                    (record f nil tail-blocks)))
                 (if-node
                  (record (if-node-test node) nil tail-blocks)
                  (record (if-node-then node) tail-p tail-blocks)
                  (record (if-node-else node) tail-p tail-blocks))
                 (progn-node
                  (do ((forms (progn-node-forms node) (rest forms)))
                      ((null forms))
                    (record (first forms) (and tail-p (null (rest forms))) tail-blocks)))
                 (the-node
                  (record (the-node-form node)
                          (and tail-p (not (eq (the-node-contract node) ':result)))
                          tail-blocks)
                  (when (node-p (the-node-check node))
                    (record (the-node-check node) nil tail-blocks)))
                 (t (map-children (lambda (c) (record c nil tail-blocks)) node)))))
      (record root t '()))
    ;; Value cells (deterministic source order).
    (dolist (entry (nreverse var-entries))
      (destructuring-bind (var scope btail bblocks outer-blocks) entry
        (when (and (var-cell-p var)
                   (not (var-special-p var))
                   (not (gethash var debug-vars))
                   (< (lambda-node-debug (lambda-frame (var-lambda var))) 2))
          (let ((caps (gethash var capturers)))
            (when (and caps (every #'lambda-node-dx-p caps))
              (let ((merged (%merged-owner scope)))
                (cond (merged
                       ;; SCOPE's returned DX object is owned by MERGED, so do
                       ;; not add a DX-RESTORE on SCOPE; MERGED frees the cell.
                       (when (%scope-has-dx-p merged)
                         (setf (var-cell-dx-p var) t)))
                      (t
                       (let ((already (%scope-has-dx-p scope)))
                         (when (and (not (%scope-has-escaping-jump-p scope))
                                    (or already
                                        (not (%scope-has-tail-call-p scope btail bblocks
                                                                     outer-blocks))))
                           (setf (var-cell-dx-p var) t)
                           (etypecase scope
                             (let-node (setf (let-node-dx-p scope) t))
                             (mv-bind-node (setf (mv-bind-node-dx-p scope) t))
                             (lambda-node (setf (lambda-node-dx-contour-p scope) t)))))))))))))
    ;; Exit-point tokens (already inside a non-tail dynamic contour).
    (dolist (info blocks)
      (when (< (lambda-node-debug (lambda-frame (block-info-lambda info))) 2)
        (let ((caps (gethash (block-info-token info) capturers)))
          (when (and caps (every #'lambda-node-dx-p caps))
            (setf (block-info-dx-p info) t)))))
    (dolist (info tagbodies)
      (when (< (lambda-node-debug (lambda-frame (tagbody-info-lambda info))) 2)
        (let ((caps (gethash (tagbody-info-token info) capturers)))
          (when (and caps (every #'lambda-node-dx-p caps))
            (setf (tagbody-info-dx-p info) t)))))))

(defun analyze-dx (lambda-node)
  "Annotate LAMBDA-NODE and its descendants with DX allocation flags."
  (let ((*merged-lets* (make-hash-table :test 'eq))
        (*shape-cache* (make-hash-table :test 'eq)))
    (%walk-dx lambda-node t '())
    (%mark-cells-and-exits lambda-node))
  lambda-node)
