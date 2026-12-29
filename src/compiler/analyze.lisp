(defpackage #:miser-internal/compiler/analyze
  (:use #:cl #:miser-internal/compiler/ir)
  (:local-nicknames (#:contify #:miser-internal/compiler/contify)
                    (#:dx #:miser-internal/compiler/dx))
  (:export #:analyze)
  (:documentation
   "Analysis of the intermediate representation.

ANALYZE first chooses the local functions that are compiled as code in their
parent function, whose code then runs in the parent's frame. It marks
captured and assigned variables, where a variable is captured if code that
runs in another frame refers to it, computes the free variables of every
function that has a frame of its own, finds bindings to literals and local
functions that are constant, and finds the blocks and tagbodies that an
exit reaches from another frame; only those need an exit point. Tail
positions are decided during code generation."))

(in-package #:miser-internal/compiler/analyze)

(defvar *current* nil
  "The lambda-node being walked.")

(defvar *lambdas* '()
  "Every lambda-node walked.")

(defvar *candidates* '()
  "Local functions that may become constants, as (var . lambda-node).")

(defvar *bound* '()
  "The variables bound by the code walked, latest first.")

(defun %note-reference (var &optional (use-p t))
  "Note a reference to VAR from the current function. USE-P false means that
the reference is not a use of the variable by the program."
  (when use-p
    (incf (var-uses var)))
  (let ((frame (lambda-frame (var-lambda var))))
    (unless (eq (lambda-frame *current*) frame)
      (setf (var-captured-p var) t)
      (do ((node *current* (lambda-node-parent node)))
          ((or (null node) (eq (lambda-frame node) frame)))
        (unless (or (lambda-node-group node) (member var (lambda-node-free-vars node)))
          (setf (lambda-node-free-vars node)
                (append (lambda-node-free-vars node) (list var))))))))

(defun %escaping-exit-p (lambda token)
  "True if an exit to a block or tagbody of LAMBDA, whose exit point token is the
variable TOKEN, comes from code in another frame, which then refers to TOKEN."
  (cond ((eq (lambda-frame lambda) (lambda-frame *current*)) nil)
        (t (%note-reference token)
           t)))

(defun %walk (node)
  ;; A debugger can read and assign even an otherwise unused lexical.
  ;; Share its cell with closures, without counting debugging as a source use.
  (dolist (var (cddr (node-debug-site node)))
    (%note-reference var nil)
    (setf (var-captured-p var) t
          (var-assigned-p var) t))
  (typecase node
    (ref-node (%note-reference (ref-node-var node)))
    (constant-node nil)
    (call-node
     (cond ((and (call-node-jump-p node) (call-node-self node))
            (dolist (arg (call-node-args node))
              (%walk arg)))
           (t (map-children '%walk node))))
    (the-node
     (cond ((and (the-node-binding-p node) (ref-node-p (the-node-form node)))
            ;; Checking the declared type of a binding does not use the variable.
            (%note-reference (ref-node-var (the-node-form node)) nil)
            (when (node-p (the-node-check node))
              (%walk (the-node-check node))))
           (t (map-children '%walk node))))
    (set-node
     (setf (var-assigned-p (set-node-var node)) t)
     (%note-reference (set-node-var node))
     (%walk (set-node-value node)))
    (lambda-node
     (push node *lambdas*)
     (setf *bound* (append (reverse (lambda-parameters node)) *bound*))
     (let ((*current* node))
       (map-children '%walk node)))
    (let-node
     (setf *bound* (append (reverse (let-node-vars node)) *bound*))
     ;; See every SETQ, including those in nested functions, before choosing
     ;; constants. The assignments that initialize LABELS do not count.
     (map-children '%walk node)
     (mapc (lambda (var value)
             (unless (or (var-special-p var) (var-assigned-p var))
               (cond ((and (lambda-node-p value) (not (lambda-node-group value)))
                      (push (cons var value) *candidates*))
                     ;; Repeated operands can share a register instead.
                     ((and (constant-node-p value) (not (node-debug-site value))
                           (= 1 (var-uses var))
                           (let ((literal (constant-node-value value)))
                             (or (symbolp literal) (integerp literal) (characterp literal))))
                      (setf (var-constant var) value))))
             (when (let-node-recursive-p node)
               (setf (var-assigned-p var) t)))
           (let-node-vars node) (let-node-values node)))
    (mv-bind-node
     (setf *bound* (append (reverse (mv-bind-node-vars node)) *bound*))
     (map-children '%walk node))
    (return-node
     (let ((info (return-node-block node)))
       (when (%escaping-exit-p (block-info-lambda info) (block-info-token info))
         (setf (block-info-escapes-p info) t)))
     (%walk (return-node-value node)))
    (go-node
     (let* ((tag (go-node-tag node))
            (info (tag-info-tagbody tag)))
       (when (%escaping-exit-p (tagbody-info-lambda info) (tagbody-info-token info))
         (setf (tagbody-info-escapes-p info) t)
         (unless (tag-info-escapes-p tag)
           (setf (tag-info-index tag) (count-if 'tag-info-escapes-p (tagbody-info-tags info))
                 (tag-info-escapes-p tag) t)))))
    (t (map-children '%walk node))))

(defun %free-outside-p (var candidates)
  "True if VAR is neither constant nor one of the CANDIDATES."
  (not (or (var-constant var) (assoc var candidates))))

(defun %settle-constant-functions (candidates)
  "Make the CANDIDATES whose free variables are all constant into constant
functions, then remove constant bindings from every closure."
  (loop
    (let ((removed nil))
      (dolist (entry candidates)
        (when (some (lambda (var) (%free-outside-p var candidates))
                    (lambda-node-free-vars (cdr entry)))
          (setf candidates (remove entry candidates)
                removed t)))
      (unless removed
        (return))))
  (dolist (entry candidates)
    (setf (var-constant (car entry)) (cdr entry)))
  (dolist (node *lambdas*)
    (setf (lambda-node-free-vars node)
          (remove-if 'var-constant (lambda-node-free-vars node)))))

(defun %check-ignore (var)
  "Warn if VAR, a variable bound by the code, is used but declared ignored, or is
not used and not declared ignored or ignorable. Special variables and
uninterned variables, which macros make, are exempt."
  (let ((name (var-name var)))
    (cond ((or (var-special-p var) (not (symbolp name)) (null (symbol-package name))) nil)
          ((and (eq (var-ignore var) 'ignore) (plusp (var-uses var)))
           (warn 'simple-style-warning :format-control "The variable ~S is used but declared ignored."
                                       :format-arguments (list name)))
          ((and (null (var-ignore var)) (zerop (var-uses var)))
           (warn 'simple-style-warning :format-control "The variable ~S is defined but never used."
                                       :format-arguments (list name))))))

(defun analyze (lambda-node)
  "Analyze LAMBDA-NODE, a function with no free variables, and every node in it."
  (contify:contify lambda-node)
  (let ((*lambdas* '())
        (*candidates* '())
        (*bound* '()))
    (%walk lambda-node)
    (%settle-constant-functions *candidates*)
    (mapc '%check-ignore (reverse *bound*))
    (dx:analyze-dx lambda-node)
    lambda-node))
