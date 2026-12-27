(defpackage #:miser-internal/compiler/contify
  (:use #:cl #:miser-internal/compiler/ir)
  (:export #:contify)
  (:documentation
   "The choice of the local functions that are compiled as code in their parent
function, entered by jumps, which analysis makes before it decides which
variables are captured.

A local function that FLET or LABELS binds is a candidate if its lambda list
has only required parameters and perhaps &REST, none of them special, and
every reference to it is a call that passes the required ones. As all calls
are known, a &REST parameter becomes a required one, and each call makes the
list. The candidates that call one another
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
whether NODE binds local functions."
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
    (t (map-children '%find-escapes node))))

;;;; Calls

(defun %eligible-p (node)
  "True if NODE is a lambda-node whose lambda list has only required parameters
and &REST, none of them special. At high debug qualities calls keep &REST."
  (and (lambda-node-p node)
       (null (lambda-node-optional node))
       (or (null (lambda-node-rest node))
           (and (null (lambda-node-rest-inputs node))
                (not (var-special-p (lambda-node-rest node)))
                (< (lambda-node-debug node) 2)))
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

(defun %note-call (candidate node lambda tail-p)
  "Record NODE, a call of CANDIDATE in LAMBDA, a tail call if TAIL-P."
  (let* ((function (candidate-lambda candidate))
         (given (length (call-node-args node)))
         (required (length (lambda-node-required function))))
    (cond ((if (lambda-node-rest function) (>= given required) (= given required))
           (push (list node lambda tail-p) (candidate-calls candidate)))
          (t (setf (candidate-escapes-p candidate) t)))))

(defun %plain-p (vars)
  "True if none of VARS is special, so that binding them adds no dynamic state."
  (notany 'var-special-p vars))

(defun %walk (node lambda tail-p clean-p)
  "Record the references to candidates in NODE, which is in LAMBDA. TAIL-P says
that NODE is in tail position, and CLEAN-P that no dynamic state lies between
it and the start of LAMBDA."
  (flet ((walk (child &optional child-tail-p (child-clean-p clean-p))
           (%walk child lambda child-tail-p child-clean-p)))
    (typecase node
      (ref-node
       (let ((candidate (gethash (ref-node-var node) *candidates*)))
         (when candidate
           (setf (candidate-escapes-p candidate) t))))
      (if-node
       (walk (if-node-test node))
       (walk (if-node-then node) tail-p)
       (walk (if-node-else node) tail-p))
      (progn-node
       (do ((forms (progn-node-forms node) (rest forms)))
           ((null forms))
         (walk (first forms) (and tail-p (null (rest forms))))))
      (let-node
       (when (let-node-functions-p node)
         (%add-candidates node))
       (dolist (value (let-node-values node))
         (walk value))
       (map-entry-checks #'walk (let-node-vars node))
       (let ((plain (%plain-p (let-node-vars node))))
         (walk (let-node-body node) (and tail-p plain) (and clean-p plain))))
      (lambda-node
       (map-lambda-initializers (lambda (form) (%walk form node nil nil)) node)
       (let ((plain (%plain-p (lambda-parameters node))))
         (%walk (lambda-node-body node) node plain plain)))
      (call-node
       (let* ((function (call-node-function node))
              (candidate (and (ref-node-p function)
                              (gethash (ref-node-var function) *candidates*))))
         (cond (candidate (%note-call candidate node lambda tail-p))
               ((node-p function) (walk function)))
         (dolist (argument (call-node-args node))
           (walk argument))))
      (mv-bind-node
       (walk (mv-bind-node-form node))
       (let ((plain (%plain-p (mv-bind-node-vars node))))
         (walk (mv-bind-node-body node) (and tail-p plain) (and clean-p plain))))
      (block-node
       (let ((info (block-node-block node)))
         (cond ((%escaping-p info) (walk (block-node-body node) nil nil))
               (t (when tail-p
                    (setf (gethash info *tail-blocks*) t))
                  (walk (block-node-body node) tail-p)))))
      (return-node
       (let ((info (return-node-block node)))
         (walk (return-node-value node)
               (and clean-p (eq (block-info-lambda info) lambda)
                    (gethash info *tail-blocks*)))))
      (tagbody-node
       (let ((clean (and clean-p (not (%escaping-p (tagbody-node-info node))))))
         (dolist (item (tagbody-node-items node))
           (unless (tag-info-p item)
             (walk item nil clean)))))
      (catch-node
       (walk (catch-node-tag node))
       (walk (catch-node-body node) nil nil))
      (protect-node
       (walk (protect-node-form node) nil nil)
       ;; A cleanup ends with CLEANUP-END, so nothing in it is a tail call.
       (walk (protect-node-cleanup node) nil nil))
      (progv-node
       (walk (progv-node-symbols node))
       (walk (progv-node-values node))
       (walk (progv-node-body node) nil nil))
      (the-node
       (walk (the-node-form node) (and tail-p (not (eq (the-node-contract node) ':result))))
       (when (node-p (the-node-check node))
         (walk (the-node-check node))))
      (t (map-children (lambda (child) (walk child)) node)))))

;;;; Groups

(defun %viable-p (candidate)
  (not (candidate-escapes-p candidate)))

(defun %fix-rest (candidate)
  "Make the &REST parameter of CANDIDATE a required one, for which its calls pass
a list of the further arguments. NIL needs no list."
  (let* ((lambda (candidate-lambda candidate))
         (rest (lambda-node-rest lambda))
         (count (length (lambda-node-required lambda))))
    (when rest
      (dolist (entry (candidate-calls candidate))
        (let* ((call (first entry))
               (args (call-node-args call))
               (more (nthcdr count args)))
          (setf (call-node-args call)
                (append (subseq args 0 count)
                        (list (if more
                                  (make-call-node 'list more)
                                  (make-constant-node nil)))))))
      (setf (lambda-node-required lambda) (append (lambda-node-required lambda) (list rest))
            (lambda-node-rest lambda) nil))))

(defun %enclosing-candidate (lambda)
  "Return the candidate that is LAMBDA, or else the one nearest around it, among
those that do not escape, or NIL."
  (do ((node lambda (lambda-node-parent node)))
      ((null node) nil)
    (let ((candidate (gethash node *candidates*)))
      (when (and candidate (%viable-p candidate))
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
  "Return where the function called by CALL, (call-node lambda tail-p), returns:
as LAMBDA returns if CALL is a tail call, or else to CALL."
  (destructuring-bind (node lambda tail-p) call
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
        (setf (call-node-jump-p (first call)) t)))))

(defun %decide (component)
  "Compile the functions of COMPONENT as code in their parent if they qualify."
  (let* ((lambdas (mapcar 'candidate-lambda component))
         (parent (lambda-node-parent (first lambdas)))
         (inside '())
         (outside '()))
    (dolist (candidate component)
      (setf (candidate-decided-p candidate) t)
      (dolist (call (candidate-calls candidate))
        (cond ((member (second call) lambdas) (push call inside))
              (t (push call outside)))))
    (when (and outside
               (< (lambda-node-debug parent) 2)
               (every (lambda (node) (< (lambda-node-debug node) 2)) lambdas)
               (every (lambda (candidate)
                        (eq (candidate-let-node candidate) (candidate-let-node (first component))))
                      component)
               (every 'third inside))
      (let ((return (%return-continuation parent)))
        (cond ((and (lambda-node-p return)
                    (every (lambda (call) (eq (%continuation call) return)) outside))
               (%compile-as-code component ':return return))
              ((and (null (rest outside))
                    (not (third (first outside)))
                    (eq (second (first outside)) parent))
               (%compile-as-code component ':site (first (first outside)))))))))

(defun contify (node)
  "Choose the local functions in NODE, an unanalyzed lambda-node, that are
compiled as code in their parent function, and mark them, their variables,
and their calls."
  (let ((*candidates* nil)
        (*order* '())
        (*escaping* nil)
        (*tail-blocks* nil)
        (*local-functions-p* nil))
    (%find-escapes node)
    ;; Without local functions there is nothing to decide.
    (when *local-functions-p*
      (setq *candidates* (make-hash-table :test 'eq)
            *tail-blocks* (make-hash-table :test 'eq))
      (%walk node node t t)
      (let ((candidates (remove-if-not '%viable-p (reverse *order*))))
        (mapc '%fix-rest candidates)
        (dolist (candidate candidates)
          (dolist (call (candidate-calls candidate))
            (let ((caller (%enclosing-candidate (second call))))
              (when caller
                (pushnew candidate (candidate-calls-to caller))))))
        (dolist (candidate candidates)
          (setf (candidate-calls-to candidate) (reverse (candidate-calls-to candidate))))
        (mapc '%decide (%components candidates))))
    node))
