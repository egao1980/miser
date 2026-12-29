(defpackage #:miser-internal/compiler/ir
  (:use #:cl)
  (:import-from #:miser-ext
                #:defglobal
                #:type-conflict-warning
                #:type-conflict-warning-declared-type #:type-conflict-warning-derived-type
                #:type-conflict-warning-context #:type-conflict-warning-variable
                #:type-conflict-warning-function #:type-conflict-warning-argument
                #:type-conflict-warning-file #:type-conflict-warning-position)
  (:import-from #:miser-internal/kernel/primitives #:%set-documentation #:%cold-string)
  (:export
   #:var #:make-var #:copy-var #:var-p #:var-name #:var-special-p #:var-lambda #:var-captured-p
   #:var-assigned-p #:var-constant #:var-cell-p #:var-type #:var-type-verified-p
   #:var-entry-check #:map-entry-checks
   #:var-ignore #:var-uses #:var-local-function
   #:var-dx-declared #:var-dx-p #:var-cell-dx-p
   #:node #:node-p #:node-debug-site
   #:constant-node #:make-constant-node #:constant-node-p #:constant-node-value
   #:ref-node #:make-ref-node #:ref-node-p #:ref-node-var #:simple-operand-p
   #:set-node #:make-set-node #:set-node-p #:set-node-var #:set-node-value
   #:global-ref-node #:make-global-ref-node #:global-ref-node-symbol
   #:global-ref-node-global-p
   #:global-set-node #:make-global-set-node #:global-set-node-symbol
   #:global-set-node-value #:global-set-node-global-p
   #:function-node #:make-function-node #:function-node-p #:function-node-name
   #:if-node #:make-if-node #:if-node-p #:if-node-test #:if-node-then #:if-node-else
   #:progn-node #:make-progn-node #:progn-node-forms
   #:let-node #:make-let-node #:let-node-p #:let-node-vars #:let-node-values
   #:let-node-body #:let-node-recursive-p #:let-node-functions-p #:let-node-dx-p
   #:lambda-node #:make-lambda-node #:lambda-node-p #:lambda-node-name
   #:lambda-node-required #:lambda-node-optional #:lambda-node-rest #:lambda-node-rest-inputs
   #:lambda-node-key-p #:map-lambda-initializers
   #:lambda-node-keys #:lambda-node-allow-other-keys-p #:lambda-node-body
   #:lambda-node-parent #:lambda-node-free-vars #:lambda-node-template
   #:lambda-node-lambda-list #:lambda-node-documentation #:lambda-node-debug
   #:lambda-node-group #:lambda-node-self-jump-p #:lambda-node-required-inputs
   #:lambda-node-dx-p #:lambda-node-dx-contour-p
   #:lambda-frame #:lambda-parameters #:worker-name-p
   #:local-group #:make-local-group #:local-group-lambdas #:local-group-mode
   #:local-group-continuation
   #:call-node #:make-call-node #:call-node-p #:call-node-function #:call-node-args
   #:call-node-jump-p #:call-node-self #:call-node-dx-p #:call-node-dx-wrap-p
   #:apply-node #:make-apply-node #:apply-node-function #:apply-node-args
   #:mv-call-node #:make-mv-call-node #:mv-call-node-p #:mv-call-node-function
   #:mv-call-node-form #:mv-call-node-dx-p
   #:mv-prog1-node #:make-mv-prog1-node #:mv-prog1-node-p #:mv-prog1-node-first
   #:mv-prog1-node-forms #:mv-prog1-node-dx-p
   #:mv-bind-node #:make-mv-bind-node #:mv-bind-node-vars
   #:mv-bind-node-form #:mv-bind-node-body #:mv-bind-node-dx-p
   #:block-node #:make-block-node #:block-node-block #:block-node-body
   #:return-node #:make-return-node #:return-node-block #:return-node-value
   #:tagbody-node #:make-tagbody-node #:tagbody-node-info
   #:tagbody-node-items
   #:go-node #:make-go-node #:go-node-tag
   #:catch-node #:make-catch-node #:catch-node-tag #:catch-node-body
   #:throw-node #:make-throw-node #:throw-node-tag #:throw-node-value
   #:protect-node #:make-protect-node #:protect-node-form
   #:protect-node-cleanup
   #:progv-node #:make-progv-node #:progv-node-symbols #:progv-node-values
   #:progv-node-body
   #:the-node #:make-the-node #:the-node-p #:the-node-form #:the-node-type #:the-node-check
   #:the-node-binding-p #:the-node-var #:the-node-name #:the-node-contract #:the-node-trusted-p
   #:make-argument-assertion #:make-trusted-the
   #:ltv-node #:make-ltv-node #:ltv-node-cell
   #:block-info #:make-block-info #:block-info-lambda
   #:block-info-escapes-p #:block-info-token #:block-info-dx-p
   #:tagbody-info #:make-tagbody-info #:tagbody-info-lambda #:tagbody-info-escapes-p
   #:tagbody-info-token #:tagbody-info-tags #:tagbody-info-dx-p
   #:tag-info #:make-tag-info #:tag-info-p #:tag-info-name #:tag-info-tagbody
   #:tag-info-index #:tag-info-escapes-p
   #:cell #:make-cell #:cell-p #:cell-value
   #:function-cell #:function-cell-p #:function-cell-name
   #:cold-string #:make-cold-string #:cold-string-p #:cold-string-text
   #:map-children #:copy-inline-lambda #:copy-ir-node
   #:simple-style-warning
   #:ftype-arity-warning #:ftype-arity-warning-context
   #:recursive-inlining-warning #:recursive-inlining-warning-names
   #:undefined-function-warning #:undefined-function-warning-name
   #:undefined-function-warning-file)
  (:documentation
   "The compiler's intermediate representation.

Conversion turns a form into a tree of nodes: constants, references to and
assignments of lexical and special variables, IF, PROGN, LET (lexical and
special bindings), LAMBDA, calls, BLOCK and RETURN-FROM, TAGBODY and GO,
CATCH and THROW, UNWIND-PROTECT, and the multiple value forms. A lexical
variable is a VAR, which analysis annotates; blocks and tagbodies are
described by BLOCK-INFO and TAGBODY-INFO. A CELL is the host object for a
target value cell, used for load-time values, and a COLD-STRING is a
constant string that the cold world keeps in its cold section.
The compiler's style warnings include RECURSIVE-INLINING-WARNING for a
cycle of inline calls and UNDEFINED-FUNCTION-WARNING for a function still
undefined at the end of a compilation unit."))

(in-package #:miser-internal/compiler/ir)

(define-condition simple-style-warning (style-warning simple-condition)
  ()
  (:documentation "A style warning described by a format control and its arguments."))

(define-condition type-conflict-warning (warning)
  ((declared-type :initarg :declared-type :reader type-conflict-warning-declared-type)
   (derived-type :initarg :derived-type :reader type-conflict-warning-derived-type)
   (context :initarg :context :reader type-conflict-warning-context)
   (variable :initarg :variable :reader type-conflict-warning-variable)
   (function :initarg :function :reader type-conflict-warning-function)
   (argument :initarg :argument :reader type-conflict-warning-argument)
   (file :initarg :file :reader type-conflict-warning-file)
   (position :initarg :position :reader type-conflict-warning-position))
  (:report (lambda (condition stream)
             (format stream "The derived type ~S conflicts with the declared type ~S"
                     (type-conflict-warning-derived-type condition)
                     (type-conflict-warning-declared-type condition))
             (let ((name (type-conflict-warning-variable condition))
                   (file (type-conflict-warning-file condition)))
               (ecase (type-conflict-warning-context condition)
                 ((:binding) (format stream " in the binding of ~S" name))
                 ((:assignment) (format stream " in the assignment to ~S" name))
                 ((:argument) (format stream " for argument ~D of ~S"
                                      (type-conflict-warning-argument condition)
                                      (type-conflict-warning-function condition)))
                 ((:result) (format stream " for the result of ~S"
                                    (type-conflict-warning-function condition)))
                 ((:the) (write-string " in THE" stream)))
               (when file (format stream " in ~A" file)))
             (write-char #\. stream)))
  (:documentation
   "A type declaration or assertion is disjoint from the derived type."))

#+miser
(progn
  (%set-documentation 'type-conflict-warning-declared-type 'function
                      (%cold-string "Return the type required by the declaration or assertion."))
  (%set-documentation 'type-conflict-warning-derived-type 'function
                      (%cold-string "Return the type inferred before applying the assertion."))
  (%set-documentation 'type-conflict-warning-context 'function
                      (%cold-string "Return :BINDING, :ASSIGNMENT, :THE, :ARGUMENT or :RESULT."))
  (%set-documentation 'type-conflict-warning-variable 'function
                      (%cold-string "Return the variable being bound or assigned, or NIL."))
  (%set-documentation 'type-conflict-warning-function 'function
                      (%cold-string "Return the function named in the FTYPE proclamation, or NIL."))
  (%set-documentation 'type-conflict-warning-argument 'function
                      (%cold-string "Return the one-based argument number, or NIL."))
  (%set-documentation 'type-conflict-warning-file 'function
                      (%cold-string "Return the source name of the form being compiled, or NIL."))
  (%set-documentation 'type-conflict-warning-position 'function
                      (%cold-string "Return the form's zero-based offset in bytes for a file or
characters for a string, or NIL if unknown.")))

(define-condition ftype-arity-warning (warning)
  ((function :initarg :function :reader ftype-arity-warning-function)
   (context :initarg :context :reader ftype-arity-warning-context)
   (expected :initarg :expected :reader ftype-arity-warning-expected)
   (actual :initarg :actual :reader ftype-arity-warning-actual))
  (:report (lambda (condition stream)
             (let ((name (ftype-arity-warning-function condition))
                   (expected (ftype-arity-warning-expected condition)))
               (cond ((eq (ftype-arity-warning-context condition) ':definition)
                      (format stream "The definition of ~S cannot accept the ~D arguments declared by its FTYPE."
                              name expected))
                     (t (format stream "The call of ~S has ~D arguments, but its FTYPE declares ~D."
                                name (ftype-arity-warning-actual condition) expected))))))
  (:documentation "A call or definition disagrees with a proclaimed fixed arity."))

(define-condition recursive-inlining-warning (style-warning)
  ((names :initarg :names :reader recursive-inlining-warning-names))
  (:report (lambda (condition stream)
             (write-string "Not inlining " stream)
             (loop :for (name . more) :on (recursive-inlining-warning-names condition)
                   :do (prin1 name stream)
                       (when more (write-string ", " stream)))
             (write-string " because of recursive calls." stream)))
  (:documentation
   "The style warning that inlining the functions named by NAMES would
encounter a cycle."))

(define-condition undefined-function-warning (style-warning)
  ((name :initarg :name :reader undefined-function-warning-name)
   (user :initarg :user :initform nil :reader undefined-function-warning-user)
   (file :initarg :file :initform nil :reader undefined-function-warning-file))
  (:report (lambda (condition stream)
             (let ((user (undefined-function-warning-user condition))
                   (file (undefined-function-warning-file condition)))
               (format stream "Undefined function ~S" (undefined-function-warning-name condition))
               (when user (format stream ", used by ~S" user))
               (when file (format stream " in ~A" file))
               (write-char #\. stream))))
  (:documentation
   "The style warning that code refers to the function NAME, which is undefined
at the end of the compilation unit, from the function USER and the file FILE
if they are known."))

(defstruct (var (:constructor make-var (name &optional special-p lambda)))
  "A variable bound by a lambda list, LET, or a local function definition."
  name
  special-p
  ;; The lambda-node whose code binds the variable.
  lambda
  ;; True if a function other than LAMBDA refers to the variable.
  (captured-p nil)
  ;; True if the variable is assigned after it is bound.
  (assigned-p nil)
  ;; A constant-node or a lambda-node without free variables that can take
  ;; the place of references to the variable.
  (constant nil)
  ;; The declared type, or NIL, and whether every binding and assignment of the
  ;; variable checks it.
  (type nil)
  (type-verified-p t)
  ;; An FTYPE constrains the incoming argument, not assignments to it.
  ;; An unchecked inline argument has a diagnostic-only THE here.
  (entry-check nil)
  ;; NIL, IGNORE, or IGNORABLE, as declared; variables that the compiler makes
  ;; are IGNORABLE.
  (ignore 'ignorable)
  ;; The number of reads and assignments, not counting binding checks.
  (uses 0)
  ;; The lambda-node of the local function that the variable names, if it is
  ;; compiled as code in its parent function.
  (local-function nil)
  ;; NIL, :USER (declared DYNAMIC-EXTENT at safety >= 1), :USER-UNSAFE
  ;; (declared DYNAMIC-EXTENT at safety 0), or :TRUSTED (%TRUSTED-DYNAMIC-EXTENT).
  (dx-declared nil)
  ;; True if this variable's binding (e.g. a &REST list) is DX-allocated.
  (dx-p nil)
  ;; True if this variable's value cell (when VAR-CELL-P) is DX-allocated.
  (cell-dx-p nil))

(defun var-cell-p (var)
  "True if VAR lives in a value cell: it is captured and assigned."
  (and (var-captured-p var) (var-assigned-p var)))

(defstruct node
  "A node of the intermediate representation."
  ;; At DEBUG 3, (file-position operator . visible-lexicals).
  (debug-site nil))

(defstruct (constant-node (:include node) (:constructor make-constant-node (value)))
  "A constant."
  value)

(defstruct (ref-node (:include node) (:constructor make-ref-node (var)))
  "A reference to a lexical variable."
  var)

(defun simple-operand-p (node)
  "A literal or lexical read has no side effects. The variable can still
be assigned between two reads."
  (or (constant-node-p node) (ref-node-p node)))

(defstruct (set-node (:include node) (:constructor make-set-node (var value)))
  "An assignment of a lexical variable."
  var value)

(defstruct (global-ref-node (:include node) (:predicate nil)
                            (:constructor make-global-ref-node (symbol &optional global-p)))
  "A reference to a special variable, or to a global variable if GLOBAL-P."
  symbol
  (global-p nil))

(defstruct (global-set-node (:include node) (:predicate nil)
                            (:constructor make-global-set-node (symbol value &optional global-p)))
  "An assignment of a special variable, or of a global variable if GLOBAL-P."
  symbol value
  (global-p nil))

(defstruct (function-node (:include node) (:constructor make-function-node (name)))
  "The global function of a symbol."
  name)

(defstruct (if-node (:include node) (:constructor make-if-node (test then else)))
  "A conditional."
  test then else)

(defstruct (progn-node (:include node) (:predicate nil) (:constructor make-progn-node (forms)))
  "A sequence."
  forms)

(defstruct (let-node (:include node)
                     (:constructor make-let-node (vars values body
                                                  &optional recursive-p functions-p)))
  "Bindings of VARS to VALUES around BODY, in parallel, or, if RECURSIVE-P, as
LABELS binds functions. FUNCTIONS-P says that FLET or LABELS binds VARS, which
name local functions. DX-P says this form establishes a DX stack contour."
  vars values body recursive-p functions-p (dx-p nil))

(defstruct (lambda-node (:include node) (:constructor make-lambda-node (name parent)))
  "A function. OPTIONAL is a list of (var default supplied-var), and KEYS a list
of (keyword var default supplied-var)."
  name
  parent
  (required '())
  (optional '())
  (rest nil)
  ;; Temporary inputs for the positions of a fixed FTYPE beyond the
  ;; optional parameters. The rest list holds them in call order.
  (rest-inputs '())
  (key-p nil)
  (keys '())
  (allow-other-keys-p nil)
  (body nil)
  ;; The variables of enclosing functions that the function refers to.
  (free-vars '())
  ;; The template, once code generation has made it.
  (template nil)
  ;; The lambda list as written and the docstring, for the debug info, and the
  ;; DEBUG optimize quality of the body.
  (lambda-list nil)
  (documentation nil)
  (debug 1)
  ;; The local-group of a local function compiled as code in its parent, or NIL.
  (group nil)
  ;; True if a tail self-call jumps back to this function's entry.
  (self-jump-p nil)
  ;; For a split worker, the required parameter count of its outer XEP, or NIL.
  (required-inputs nil)
  ;; True if this closure is allocated on the DX stack.
  (dx-p nil)
  ;; True if this function establishes a frame-wide DX contour (for DX &REST
  ;; or DX parameter cells).
  (dx-contour-p nil))

(defun worker-name-p (name)
  "True if NAME marks a fixed-arity worker template split from a general-entry function."
  (and (consp name) (eq (car name) ':worker)))

(defun lambda-frame (lambda)
  "Return the lambda-node whose frame the code of LAMBDA runs in: LAMBDA itself,
or the frame of its parent if it is a local function compiled as code there."
  (cond ((lambda-node-group lambda) (lambda-frame (lambda-node-parent lambda)))
        (t lambda)))

(defun %optional-vars (entry)
  (remove nil (list (first entry) (third entry))))

(defun %key-vars (entry)
  (remove nil (list (second entry) (fourth entry))))

(defun lambda-parameters (node)
  "Return the variables that the lambda list of the lambda-node NODE binds."
  (append (lambda-node-required node)
          (mapcan '%optional-vars (lambda-node-optional node))
          (and (lambda-node-rest node) (list (lambda-node-rest node)))
          (mapcan '%key-vars (lambda-node-keys node))))

(defstruct (local-group (:predicate nil) (:constructor make-local-group (lambdas mode continuation)))
  "Local functions that call one another and are compiled as code in their
parent function, entered by jumps, rather than as closures. In MODE :return,
they return from the frame of CONTINUATION, a lambda-node; in MODE :site,
CONTINUATION is the only call of them from outside the group, and their code
takes its place."
  lambdas mode continuation)

(defstruct (call-node (:include node) (:constructor make-call-node (function args)))
  "A call of a global function, named by a symbol, or of the value of a node.
JUMP-P says that it jumps directly: either to a local function compiled as code
in the frame of the call, or back to the entry of SELF, a lambda-node. DX-P
allocates this primitive's result on the DX stack. DX-WRAP-P wraps this call
in its own DX contour."
  function args (jump-p nil) (self nil) (dx-p nil) (dx-wrap-p nil))

(defstruct (apply-node (:include node) (:predicate nil) (:constructor make-apply-node (function args)))
  "A call that spreads its last argument."
  function args)

(defstruct (mv-call-node (:include node) (:constructor make-mv-call-node (function form)))
  "A call with the values of FORM as arguments."
  function form (dx-p nil))

(defstruct (mv-prog1-node (:include node) (:constructor make-mv-prog1-node (first forms)))
  "MULTIPLE-VALUE-PROG1."
  first forms (dx-p t))

(defstruct (mv-bind-node (:include node) (:predicate nil) (:constructor make-mv-bind-node (vars form body)))
  "A binding of VARS to the values of FORM around BODY."
  vars form body (dx-p nil))

(defstruct (block-node (:include node) (:predicate nil) (:constructor make-block-node (block body)))
  "A block."
  block body)

(defstruct (return-node (:include node) (:predicate nil) (:constructor make-return-node (block value)))
  "A return from a block."
  block value)

(defstruct (tagbody-node (:include node) (:predicate nil) (:constructor make-tagbody-node (info items)))
  "A tagbody. ITEMS are TAG-INFOs and nodes."
  info items)

(defstruct (go-node (:include node) (:predicate nil) (:constructor make-go-node (tag)))
  "A transfer to a tag."
  tag)

(defstruct (catch-node (:include node) (:predicate nil) (:constructor make-catch-node (tag body)))
  "A catch."
  tag body)

(defstruct (throw-node (:include node) (:predicate nil) (:constructor make-throw-node (tag value)))
  "A throw."
  tag value)

(defstruct (protect-node (:include node) (:predicate nil) (:constructor make-protect-node (form cleanup)))
  "An unwind-protect."
  form cleanup)

(defstruct (progv-node (:include node) (:predicate nil) (:constructor make-progv-node (symbols values body)))
  "Dynamic bindings of the symbols in the list SYMBOLS to the values in the list
VALUES around BODY."
  symbols values body)

(defstruct (the-node (:include node)
                     (:constructor make-the-node (form type check binding-p
                                                  &optional var name contract trusted-p))
                     (:constructor make-argument-assertion (form type name contract))
                     (:constructor make-trusted-the (form type binding-p &optional name contract
                                                     &aux (trusted-p t))))
  "The value of FORM, asserted to be of TYPE. CHECK is a type class for
CHECK-CLASS, a node that checks the value of VAR and returns it, or NIL for
an unchecked assertion (trusted at SAFETY 0 when TRUSTED-P is true, or
diagnostic-only otherwise). BINDING-P says that a check verifies a binding
and must not be omitted. NAME is the source variable of a binding or
assignment, or the function named by an FTYPE. In the latter case CONTRACT
is a one-based argument number or :RESULT for a check on the return values."
  form type check binding-p var name contract (trusted-p nil))

(defstruct (ltv-node (:include node) (:predicate nil) (:constructor make-ltv-node (cell)))
  "The value of a load-time value, held in CELL."
  cell)

(defstruct (block-info (:constructor make-block-info (lambda token)))
  "A block: its lambda-node, the variable that holds its exit point token,
whether an exit reaches it from another function, and whether its token
can be allocated on the DX stack."
  lambda token (escapes-p nil) (dx-p nil))

(defstruct (tagbody-info (:constructor make-tagbody-info (lambda token)))
  "A tagbody: its lambda-node, the variable that holds its exit point token,
its tags, whether a GO reaches it from another function, and whether its
token can be allocated on the DX stack."
  lambda token (tags '()) (escapes-p nil) (dx-p nil))

(defstruct (tag-info (:constructor make-tag-info (name tagbody)))
  "A tag of a tagbody. INDEX numbers the tags that GOs from outside reach."
  name tagbody (index nil) (escapes-p nil))

(defstruct (cell (:constructor make-cell (&optional value)))
  "A value cell constant, such as the one that holds a load-time value."
  value)

(defstruct (function-cell (:constructor %make-function-cell (name)))
  "The constant that stands for the function cell of NAME, a function name
(setf symbol)."
  name)

(defglobal *function-cells* (make-hash-table :test 'equal)
  "The function-cells, by name.")

(defun function-cell (name)
  "Return the function-cell of NAME, a function name (setf symbol)."
  (or (gethash name *function-cells*)
      (setf (gethash name *function-cells*) (%make-function-cell name))))

(defstruct (cold-string (:constructor make-cold-string (text)))
  "The constant of (%cold-string TEXT), where TEXT is a literal string: in the
cold world, the offset of a record of TEXT in the image's cold section, and
TEXT itself everywhere else."
  text)

(defun map-entry-checks (function vars)
  "Call FUNCTION on the run-time FTYPE checks of VARS, in parameter order."
  (dolist (var vars)
    (let ((check (var-entry-check var)))
      (when (and check (the-node-check check))
        (funcall function check)))))

(defun map-lambda-initializers (function node)
  "Visit entry checks and defaults in binding order. An optional
parameter runs either its input check or its default, never both."
  (map-entry-checks function (lambda-node-required node))
  (dolist (entry (lambda-node-optional node))
    (let ((check (var-entry-check (first entry))))
      (when check (funcall function check)))
    (funcall function (second entry)))
  (map-entry-checks function (lambda-node-rest-inputs node))
  (dolist (entry (lambda-node-keys node))
    (funcall function (third entry))))

(defun %copy-ir (root copies root-lambda caller keep-self-p &optional on-call)
  "Copy ROOT before analysis using COPIES to remap bindings and owners, keeping
load-time value cells shared. When ROOT-LAMBDA is non-NIL, it is mapped to
CALLER; otherwise CALLER is the initial enclosing lambda-node. If ON-CALL is
given, it is called as (ON-CALL original-call copied-call current-lambda) for
every CALL-NODE after its children are copied."
  (let ((owner caller))
    (labels ((resolve (object)
               (gethash object copies object))
             (bind (var)
               (when var
                 (let ((copy (copy-var var)))
                   (setf (var-lambda copy) (resolve (var-lambda var))
                         (gethash var copies) copy)
                   (when (var-entry-check var)
                     (setf (var-entry-check copy) (walk (var-entry-check var))))
                   copy)))
             (optional (entry)
               (list (bind (first entry)) (walk (second entry)) (bind (third entry))))
             (copy-lambda (node)
               (let ((copy (copy-lambda-node node))
                     (previous owner))
                 (setq owner (if (eq node root-lambda) caller copy))
                 (setf (gethash node copies) owner
                       (lambda-node-parent copy) (resolve (lambda-node-parent node))
                       (lambda-node-required copy) (mapcar #'bind (lambda-node-required node))
                       (lambda-node-optional copy) (mapcar #'optional (lambda-node-optional node))
                       (lambda-node-rest copy) (bind (lambda-node-rest node))
                       (lambda-node-rest-inputs copy) (mapcar #'bind (lambda-node-rest-inputs node))
                       (lambda-node-keys copy)
                       (mapcar (lambda (entry) (cons (first entry) (optional (rest entry))))
                               (lambda-node-keys node))
                       (lambda-node-body copy) (walk (lambda-node-body node)))
                 (setq owner previous)
                 copy))
             (copy-block (node)
               (let* ((info (block-node-block node))
                      (copy (make-block-info (resolve (block-info-lambda info))
                                             (bind (block-info-token info)))))
                 (setf (gethash info copies) copy)
                 (make-block-node copy (walk (block-node-body node)))))
             (copy-tagbody (node)
               (let* ((info (tagbody-node-info node))
                      (copy (make-tagbody-info (resolve (tagbody-info-lambda info))
                                               (bind (tagbody-info-token info)))))
                 (setf (tagbody-info-tags copy)
                       (mapcar (lambda (tag)
                                 (setf (gethash tag copies)
                                       (make-tag-info (tag-info-name tag) copy)))
                               (tagbody-info-tags info)))
                 (make-tagbody-node copy (mapcar #'walk (tagbody-node-items node)))))
             (walk (node)
               (let ((copy (copy-child node))
                     (site (and (node-p node) (node-debug-site node))))
                 (when site
                   ;; Leaves with no references in the program can still refer
                   ;; to the old bindings through their debugging environment.
                   (when (eq copy node)
                     (setq copy (copy-structure node)))
                   (setf (node-debug-site copy)
                         (list* (first site) (second site) (mapcar #'resolve (cddr site)))))
                 copy))
             (copy-child (node)
               (etypecase node
                 ((or constant-node ltv-node global-ref-node function-node) node)
                 (ref-node (make-ref-node (resolve (ref-node-var node))))
                 (set-node (make-set-node (resolve (set-node-var node))
                                          (walk (set-node-value node))))
                 (global-set-node (make-global-set-node (global-set-node-symbol node)
                                                         (walk (global-set-node-value node))
                                                         (global-set-node-global-p node)))
                 (if-node (make-if-node (walk (if-node-test node)) (walk (if-node-then node))
                                       (walk (if-node-else node))))
                 (progn-node (make-progn-node (mapcar #'walk (progn-node-forms node))))
                 (let-node (make-let-node (mapcar #'bind (let-node-vars node))
                                          (mapcar #'walk (let-node-values node))
                                          (walk (let-node-body node))
                                          (let-node-recursive-p node) (let-node-functions-p node)))
                 (lambda-node (copy-lambda node))
                 (call-node
                  (let* ((function (call-node-function node))
                         (copy (make-call-node (if (node-p function) (walk function) function)
                                               (mapcar #'walk (call-node-args node)))))
                    (when (and keep-self-p (call-node-self node))
                      (setf (call-node-self copy) (resolve (call-node-self node))))
                    (cond (on-call (funcall on-call node copy owner))
                          (t copy))))
                 (apply-node (make-apply-node (walk (apply-node-function node))
                                              (mapcar #'walk (apply-node-args node))))
                 (mv-call-node (make-mv-call-node (walk (mv-call-node-function node))
                                                  (walk (mv-call-node-form node))))
                 (mv-prog1-node (make-mv-prog1-node (walk (mv-prog1-node-first node))
                                                    (mapcar #'walk (mv-prog1-node-forms node))))
                 (mv-bind-node (make-mv-bind-node (mapcar #'bind (mv-bind-node-vars node))
                                                  (walk (mv-bind-node-form node))
                                                  (walk (mv-bind-node-body node))))
                 (block-node (copy-block node))
                 (return-node (make-return-node (resolve (return-node-block node))
                                                (walk (return-node-value node))))
                 (tagbody-node (copy-tagbody node))
                 (tag-info (resolve node))
                 (go-node (make-go-node (resolve (go-node-tag node))))
                 (catch-node (make-catch-node (walk (catch-node-tag node))
                                              (walk (catch-node-body node))))
                 (throw-node (make-throw-node (walk (throw-node-tag node))
                                              (walk (throw-node-value node))))
                 (protect-node (make-protect-node (walk (protect-node-form node))
                                                  (walk (protect-node-cleanup node))))
                 (progv-node (make-progv-node (walk (progv-node-symbols node))
                                              (walk (progv-node-values node))
                                              (walk (progv-node-body node))))
                 (the-node (let ((var (bind (the-node-var node)))
                                 (check (the-node-check node)))
                             (make-the-node (walk (the-node-form node)) (the-node-type node)
                                            (if (node-p check) (walk check) check)
                                            (the-node-binding-p node) var (the-node-name node)
                                            (the-node-contract node) (the-node-trusted-p node)))))))
      (cond (root-lambda (copy-lambda root))
            (t (walk root))))))

(defun copy-inline-lambda (lambda caller)
  "Copy LAMBDA before analysis for inlining in CALLER. Give every binding
in the copy a fresh identity, leaving references to enclosing bindings
and load-time values alone. CALLER owns the outermost bindings."
  (%copy-ir lambda (make-hash-table :test 'eq) lambda caller t))

(defun copy-ir-node (node old-lambda new-lambda substitutions &optional on-call)
  "Copy NODE before analysis, remapping bindings in SUBSTITUTIONS (an alist of
(old-var . new-var)) and moving bindings owned by OLD-LAMBDA to NEW-LAMBDA."
  (let ((copies (make-hash-table :test 'eq)))
    (setf (gethash old-lambda copies) new-lambda)
    (dolist (pair substitutions)
      (setf (gethash (car pair) copies) (cdr pair)))
    (%copy-ir node copies nil new-lambda (not (null on-call)) on-call)))

(defun map-children (function node)
  "Call FUNCTION on each child node of NODE, in evaluation order. The kinds of
nodes are tested in about the order of how common they are."
  (etypecase node
    ((or ref-node constant-node) nil)
    (call-node
     (when (node-p (call-node-function node))
       (funcall function (call-node-function node)))
     (dolist (child (call-node-args node))
       (funcall function child)))
    (let-node
     (dolist (child (let-node-values node))
       (funcall function child))
     (map-entry-checks function (let-node-vars node))
     (funcall function (let-node-body node)))
    (if-node
     (funcall function (if-node-test node))
     (funcall function (if-node-then node))
     (funcall function (if-node-else node)))
    (lambda-node
     (map-lambda-initializers function node)
     (funcall function (lambda-node-body node)))
    (block-node (funcall function (block-node-body node)))
    (progn-node
     (dolist (child (progn-node-forms node))
       (funcall function child)))
    (set-node (funcall function (set-node-value node)))
    ((or go-node global-ref-node function-node ltv-node) nil)
    (tagbody-node
     (dolist (item (tagbody-node-items node))
       (unless (tag-info-p item)
         (funcall function item))))
    (return-node (funcall function (return-node-value node)))
    (global-set-node (funcall function (global-set-node-value node)))
    (apply-node
     (funcall function (apply-node-function node))
     (dolist (child (apply-node-args node))
       (funcall function child)))
    (mv-bind-node
     (funcall function (mv-bind-node-form node))
     (funcall function (mv-bind-node-body node)))
    (the-node
     (funcall function (the-node-form node))
     (when (node-p (the-node-check node))
       (funcall function (the-node-check node))))
    (mv-call-node
     (funcall function (mv-call-node-function node))
     (funcall function (mv-call-node-form node)))
    (mv-prog1-node
     (funcall function (mv-prog1-node-first node))
     (dolist (child (mv-prog1-node-forms node))
       (funcall function child)))
    (catch-node
     (funcall function (catch-node-tag node))
     (funcall function (catch-node-body node)))
    (throw-node
     (funcall function (throw-node-tag node))
     (funcall function (throw-node-value node)))
    (protect-node
     (funcall function (protect-node-form node))
     (funcall function (protect-node-cleanup node)))
    (progv-node
     (funcall function (progv-node-symbols node))
     (funcall function (progv-node-values node))
     (funcall function (progv-node-body node)))))
