(defpackage #:miser-internal/compiler/contify
  (:use #:cl #:miser-internal/compiler/ir)
  (:export #:contify)
  (:documentation
   "The choice of the local functions that are compiled as code in their parent
function, entered by jumps, which analysis makes before it decides which
variables are captured.

A local function that FLET or LABELS binds is a candidate if its lambda list
has only required parameters, none of them special, and every reference to
it is a call with as many arguments. The candidates that call one another
form groups, the strongly connected components of the call graph, which are
considered callers first. A group whose functions one FLET or LABELS binds
is compiled as code in their parent if every call from one of its functions
to another is a tail call, and the calls from outside the group either are
all tail calls that return from the parent's frame or are one non-tail call
in the parent's own code.

A call is a tail call where code generation makes it one, which depends on
which blocks and tagbodies need exit points, and so on this choice. Here an
exit to a block or tagbody from another function is taken to need one, which
can only make fewer calls tail calls."))

(in-package #:miser-internal/compiler/contify)

(defstruct (candidate (:constructor %make-candidate (var lambda let-node)))
  "A local function that may be compiled as code in its parent: its VAR, its
LAMBDA, and the LET-NODE that binds it; its CALLS, as (call-node lambda
tail-p) with the innermost function that each is in; whether a reference
other than a call ESCAPES-P; the candidates that it CALLS-TO; and the state of
the search for components."
  var lambda let-node (calls '()) (escapes-p nil) (calls-to '())
  (index nil) (low nil) (on-stack-p nil) (decided-p nil))

(defvar *candidates* nil
  "The candidates, by var and by lambda-node.")

(defvar *order* '()
  "The candidates, latest first.")

(defvar *escaping* nil
  "The block-infos and tagbody-infos that an exit from another function reaches,
in a hash table, or NIL if there are none yet.")

(defvar *tail-blocks* nil
  "The block-infos of the blocks in tail position.")

(defvar *lambda* nil
  "The lambda-node that %FIND-ESCAPES is walking.")

(defvar *local-functions-p* nil
  "True if %FIND-ESCAPES has found local functions.")

(defvar *self-calls-p* nil
  "True if %FIND-ESCAPES has found eligible global self-calls.")

(defvar *self-calls* '()
  "Global self-calls recorded during %WALK, each (call-node caller tail-p self-tail-p wrapper).")

(defvar *result-type* nil
  "The declared result type of the current function's outer :RESULT check, or NIL.")

;;;; Exits from other functions

(defun %note-escaping (info)
  (unless *escaping*
    (setq *escaping* (make-hash-table :test 'eq)))
  (setf (gethash info *escaping*) t))

(defun %escaping-p (info)
  (and *escaping* (gethash info *escaping*)))

(defun %find-escapes (node)
  "Record in *ESCAPING* the blocks and tagbodies of NODE, which is in *LAMBDA*,
that an exit from another function reaches, and note in *LOCAL-FUNCTIONS-P*
and *SELF-CALLS-P* whether NODE binds local functions or makes self-calls."
  (typecase node
    (lambda-node
     (let ((*lambda* node))
       (map-children '%find-escapes node)))
    (return-node
     (let ((info (return-node-block node)))
       (unless (eq (block-info-lambda info) *lambda*)
         (%note-escaping info)))
     (%find-escapes (return-node-value node)))
    (go-node
     (let ((info (tag-info-tagbody (go-node-tag node))))
       (unless (eq (tagbody-info-lambda info) *lambda*)
         (%note-escaping info))))
    (let-node
     (when (let-node-functions-p node)
       (setq *local-functions-p* t))
     (map-children '%find-escapes node))
    (call-node
     (when (call-node-self node)
       (setq *self-calls-p* t))
     (map-children '%find-escapes node))
    (t (map-children '%find-escapes node))))

;;;; Calls

(defun %eligible-p (node)
  "True if NODE is a lambda-node whose lambda list has only required parameters,
none of them special."
  (and (lambda-node-p node)
       (null (lambda-node-optional node))
       (null (lambda-node-rest node))
       (not (lambda-node-key-p node))
       (notany 'var-special-p (lambda-node-required node))))

(defun %add-candidates (node)
  "Make candidates of the eligible local functions that NODE, a let-node of FLET
or LABELS, binds."
  (mapc (lambda (var value)
          (when (%eligible-p value)
            (let ((candidate (%make-candidate var value node)))
              (setf (gethash var *candidates*) candidate
                    (gethash value *candidates*) candidate)
              (push candidate *order*))))
        (let-node-vars node) (let-node-values node)))

(defun %note-call (candidate node lambda tail-p &optional self-tail-p wrapper)
  "Record NODE, a call of CANDIDATE in LAMBDA, a tail call if TAIL-P, or a tail
self-call modulo LAMBDA's own :RESULT check if SELF-TAIL-P."
  (cond ((= (length (call-node-args node)) (length (lambda-node-required (candidate-lambda candidate))))
         (push (list node lambda tail-p self-tail-p wrapper) (candidate-calls candidate)))
        (t (setf (candidate-escapes-p candidate) t))))

(defun %plain-p (vars)
  "True if none of VARS adds dynamic state (a special binding or a trusted
or SAFETY 0 dynamic-extent binding)."
  (notany (lambda (var)
            (or (var-special-p var)
                (member (var-dx-declared var) '(:trusted :user-unsafe))))
          vars))

(defun %walk (node lambda tail-p self-tail-p clean-p)
  "Record the references to candidates and self-calls in NODE, which is in
LAMBDA. TAIL-P says that NODE is in tail position, SELF-TAIL-P that NODE is in
tail position modulo LAMBDA's own :RESULT check, and CLEAN-P that no dynamic
state lies between it and the start of LAMBDA."
  (flet ((walk (child &optional child-tail-p child-self-tail-p (child-clean-p clean-p))
           (%walk child lambda child-tail-p child-self-tail-p child-clean-p)))
    (typecase node
      (ref-node
       (let ((candidate (gethash (ref-node-var node) *candidates*)))
         (when candidate
           (setf (candidate-escapes-p candidate) t))))
      (if-node
       (walk (if-node-test node))
       (walk (if-node-then node) tail-p self-tail-p)
       (walk (if-node-else node) tail-p self-tail-p))
      (progn-node
       (do ((forms (progn-node-forms node) (rest forms)))
           ((null forms))
         (let ((last (null (rest forms))))
           (walk (first forms) (and tail-p last) (and self-tail-p last)))))
      (let-node
       (when (let-node-functions-p node)
         (%add-candidates node))
       (dolist (value (let-node-values node))
         (walk value))
       (map-entry-checks #'walk (let-node-vars node))
       (let ((plain (%plain-p (let-node-vars node))))
         (walk (let-node-body node) (and tail-p plain) (and self-tail-p plain) (and clean-p plain))))
      (lambda-node
       (map-lambda-initializers (lambda (form) (%walk form node nil nil nil)) node)
       (let* ((plain (%plain-p (lambda-parameters node)))
              (body (lambda-node-body node))
              (result-p (and (the-node-p body) (eq (the-node-contract body) ':result)
                             (the-node-check body))))
         (cond (result-p
                (let ((*result-type* (the-node-type body)))
                  (%walk (the-node-form body) node nil plain plain))
                (when (node-p (the-node-check body))
                  (%walk (the-node-check body) node nil nil nil)))
               (t (let ((*result-type* nil))
                    (%walk body node plain plain plain))))))
      (call-node
       (let* ((function (call-node-function node))
              (candidate (and (ref-node-p function)
                              (gethash (ref-node-var function) *candidates*))))
         (cond (candidate
                (%note-call candidate node lambda tail-p
                            (and self-tail-p (eq (candidate-lambda candidate) lambda))))
               ((call-node-self node)
                (push (list node lambda tail-p self-tail-p nil) *self-calls*))
               ((node-p function) (walk function)))
         (dolist (argument (call-node-args node))
           (walk argument))))
      (mv-bind-node
       (walk (mv-bind-node-form node))
       (let ((plain (%plain-p (mv-bind-node-vars node))))
         (walk (mv-bind-node-body node) (and tail-p plain) (and self-tail-p plain)
               (and clean-p plain))))
      (block-node
       (let ((info (block-node-block node)))
         (cond ((%escaping-p info) (walk (block-node-body node) nil nil nil))
               (t (cond (tail-p (setf (gethash info *tail-blocks*) ':tail))
                        (self-tail-p (setf (gethash info *tail-blocks*) ':self-tail)))
                  (walk (block-node-body node) tail-p self-tail-p)))))
      (return-node
       (let* ((info (return-node-block node))
              (kind (and clean-p (eq (block-info-lambda info) lambda)
                         (gethash info *tail-blocks*))))
         (walk (return-node-value node) (eq kind ':tail) (not (null kind)))))
      (tagbody-node
       (let ((clean (and clean-p (not (%escaping-p (tagbody-node-info node))))))
         (dolist (item (tagbody-node-items node))
           (unless (tag-info-p item)
             (walk item nil nil clean)))))
      (catch-node
       (walk (catch-node-tag node))
       (walk (catch-node-body node) nil nil nil))
      (protect-node
       (walk (protect-node-form node) nil nil nil)
       ;; A cleanup ends with CLEANUP-END, so nothing in it is a tail call.
       (walk (protect-node-cleanup node) nil nil nil))
      (progv-node
       (walk (progv-node-symbols node))
       (walk (progv-node-values node))
       (walk (progv-node-body node) nil nil nil))
      (the-node
       (let* ((form (the-node-form node))
              (candidate (and (call-node-p form)
                              (ref-node-p (call-node-function form))
                              (gethash (ref-node-var (call-node-function form)) *candidates*)))
              (same-result-p (and (not tail-p) self-tail-p *result-type*
                                  (null (the-node-contract node))
                                  (call-node-p form)
                                  (equal (the-node-type node) *result-type*))))
         (cond ((and same-result-p candidate (eq (candidate-lambda candidate) lambda))
                (%note-call candidate form lambda nil t node)
                (dolist (argument (call-node-args form))
                  (walk argument)))
               ((and same-result-p (eq (call-node-self form) lambda))
                (push (list form lambda nil t node) *self-calls*)
                (dolist (argument (call-node-args form))
                  (walk argument)))
               (t (let ((pass (and tail-p (not (eq (the-node-contract node) ':result)))))
                    (walk form pass pass))))
         (when (node-p (the-node-check node))
           (walk (the-node-check node)))))
      (t (map-children (lambda (child) (walk child)) node)))))

;;;; Groups

(defun %viable-p (candidate)
  (not (candidate-escapes-p candidate)))

(defun %enclosing-candidate (lambda active)
  "Return the candidate in ACTIVE that is LAMBDA, or else the one nearest around
it, or NIL."
  (do ((node lambda (lambda-node-parent node)))
      ((null node) nil)
    (let ((candidate (gethash node *candidates*)))
      (when (and candidate (gethash candidate active))
        (return candidate)))))

(defun %components (candidates)
  "Return the strongly connected components of the calls among CANDIDATES,
callers first, by Tarjan's algorithm."
  (let ((index 0)
        (stack '())
        (components '()))
    (labels ((visit (candidate)
               (setf (candidate-index candidate) index
                     (candidate-low candidate) index
                     (candidate-on-stack-p candidate) t)
               (incf index)
               (push candidate stack)
               (dolist (callee (candidate-calls-to candidate))
                 (cond ((null (candidate-index callee))
                        (visit callee)
                        (setf (candidate-low candidate)
                              (min (candidate-low candidate) (candidate-low callee))))
                       ((candidate-on-stack-p callee)
                        (setf (candidate-low candidate)
                              (min (candidate-low candidate) (candidate-index callee))))))
               (when (= (candidate-low candidate) (candidate-index candidate))
                 (let ((component '()))
                   (loop
                     (let ((member (pop stack)))
                       (setf (candidate-on-stack-p member) nil)
                       (push member component)
                       (when (eq member candidate)
                         (return))))
                   (push component components)))))
      (dolist (candidate candidates)
        (unless (candidate-index candidate)
          (visit candidate))))
    components))

(defun %return-continuation (lambda)
  "Return where a tail call in the code of LAMBDA returns: from the frame of a
lambda-node, or to a call-node, or NIL if that is not yet decided."
  (let ((candidate (gethash lambda *candidates*)))
    (cond ((lambda-node-group lambda) (local-group-continuation (lambda-node-group lambda)))
          ((and candidate (%viable-p candidate) (not (candidate-decided-p candidate))) nil)
          (t lambda))))

(defun %continuation (call)
  "Return where the function called by CALL returns: as LAMBDA returns if CALL
is a tail call, or else to CALL."
  (destructuring-bind (node lambda tail-p &rest rest) call
    (declare (ignore rest))
    (cond (tail-p (%return-continuation lambda))
          (t node))))

(defun %compile-as-code (component mode continuation)
  "Compile the functions of COMPONENT as code in their parent function, returning
as MODE and CONTINUATION say."
  (let ((group (make-local-group (mapcar 'candidate-lambda component) mode continuation)))
    (dolist (candidate component)
      (setf (lambda-node-group (candidate-lambda candidate)) group
            (var-local-function (candidate-var candidate)) (candidate-lambda candidate))
      (dolist (call (candidate-calls candidate))
        (setf (call-node-jump-p (first call)) t)
        (when (fifth call)
          (setf (the-node-check (fifth call)) nil))))))

(defun %decide (component)
  "Compile the functions of COMPONENT as code in their parent if they qualify."
  (let* ((lambdas (mapcar 'candidate-lambda component))
         (parent (lambda-node-parent (first lambdas)))
         (inside-tail-p t)
         (outside '()))
    (dolist (candidate component)
      (setf (candidate-decided-p candidate) t)
      (dolist (call (candidate-calls candidate))
        (cond ((member (second call) lambdas)
               (unless (or (third call) (fourth call))
                 (setq inside-tail-p nil)))
              (t (push call outside)))))
    (when (and outside
               inside-tail-p
               (< (lambda-node-debug parent) 2)
               (every (lambda (node) (< (lambda-node-debug node) 2)) lambdas)
               (every (lambda (candidate)
                        (eq (candidate-let-node candidate) (candidate-let-node (first component))))
                      component))
      (let ((return (%return-continuation parent)))
        (cond ((and (lambda-node-p return)
                    (every (lambda (call) (eq (%continuation call) return)) outside))
               (%compile-as-code component ':return return))
              ((and (null (rest outside))
                    (not (third (first outside)))
                    (eq (second (first outside)) parent))
               (%compile-as-code component ':site (first (first outside)))))))))

(defun %mark-self-jumps ()
  "Mark tail self-calls to fixed-arity functions that stay in their own frame."
  (dolist (entry *self-calls*)
    (destructuring-bind (call caller tail-p self-tail-p wrapper) entry
      (let ((target (call-node-self call)))
        (cond ((and (%eligible-p target)
                    (< (lambda-node-debug target) 2)
                    (null (lambda-node-group target))
                    (if (eq caller target) self-tail-p tail-p)
                    (eq (%return-continuation caller) target))
               (setf (call-node-jump-p call) t
                     (lambda-node-self-jump-p target) t)
               (when wrapper
                 (setf (the-node-check wrapper) nil)))
              (t (setf (call-node-self call) nil))))))
  (dolist (candidate *order*)
    (let ((target (candidate-lambda candidate)))
      (when (and (null (lambda-node-group target))
                 (< (lambda-node-debug target) 2))
        (dolist (call (candidate-calls candidate))
          (destructuring-bind (node caller tail-p self-tail-p wrapper) call
            (when (and (if (eq caller target) self-tail-p tail-p)
                       (eq (%return-continuation caller) target))
              (setf (call-node-self node) target
                    (call-node-jump-p node) t
                    (lambda-node-self-jump-p target) t)
              (when wrapper
                (setf (the-node-check wrapper) nil)))))))))

(defun %worker-contifiable-p (candidate component)
  "True if a split worker CANDIDATE in COMPONENT can be contified into its XEP."
  (let* ((target (candidate-lambda candidate))
         (parent (lambda-node-parent target)))
    (and (null (rest component))
         (every (lambda (call)
                  (or (eq (second call) parent)
                      (third call)
                      (and (eq (second call) target) (fourth call))))
                (candidate-calls candidate)))))

(defun %build-call-graph (candidates)
  "Populate CANDIDATE-CALLS-TO and reset Tarjan state for CANDIDATES."
  (let ((active (make-hash-table :test 'eq)))
    (dolist (candidate candidates)
      (setf (gethash candidate active) t
            (candidate-calls-to candidate) '()
            (candidate-index candidate) nil
            (candidate-low candidate) nil
            (candidate-on-stack-p candidate) nil))
    (dolist (candidate candidates)
      (dolist (call (candidate-calls candidate))
        (let ((caller (%enclosing-candidate (second call) active)))
          (when caller
            (pushnew candidate (candidate-calls-to caller))))))
    (dolist (candidate candidates)
      (setf (candidate-calls-to candidate) (reverse (candidate-calls-to candidate))))))

(defun contify (node)
  "Choose the local functions in NODE, an unanalyzed lambda-node, that are
compiled as code in their parent function, and the tail self-calls that jump
back to their own function's entry, and mark them."
  (let ((*candidates* nil)
        (*order* '())
        (*escaping* nil)
        (*tail-blocks* nil)
        (*local-functions-p* nil)
        (*self-calls-p* nil)
        (*self-calls* '())
        (*result-type* nil))
    (%find-escapes node)
    (when (or *local-functions-p* *self-calls-p*)
      (setq *candidates* (make-hash-table :test 'eq)
            *tail-blocks* (make-hash-table :test 'eq))
      (%walk node node t t t)
      (when *local-functions-p*
        (let ((candidates (remove-if-not '%viable-p (reverse *order*))))
          (loop
            (%build-call-graph candidates)
            (let ((components (%components candidates))
                  (dropped '()))
              (dolist (component components)
                (dolist (candidate component)
                  (when (and (worker-name-p (lambda-node-name (candidate-lambda candidate)))
                             (not (%worker-contifiable-p candidate component)))
                    (setf (candidate-decided-p candidate) t)
                    (push candidate dropped))))
              (cond (dropped
                     (setq candidates (remove-if (lambda (c) (member c dropped :test #'eq))
                                                 candidates)))
                    (t (mapc '%decide components)
                       (return)))))))
      (%mark-self-jumps))
    node))
