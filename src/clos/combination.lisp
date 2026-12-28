(defpackage #:miser-internal/clos/combination
  (:use #:cl #:miser-internal/clos/metaobjects)
  (:import-from #:miser-ext #:defglobal)
  (:import-from #:miser-internal/kernel/primitives #:%set-definition-source)
  (:import-from #:miser-internal/kernel/symbols #:function-defined-p)
  (:import-from #:miser-internal/clos/syntax #:next-method-call #:next-method-entry #:define-short
                #:define-long #:group-methods #:effective-arguments #:effective-option-form)
  (:local-nicknames (#:mop #:miser-mop))
  (:export #:combination-for #:effective-form #:effective-function #:cached-effective-function #:invoke-method
           #:direct-combination #:lowers-without-compiler-p #:method-combination-defined-p
           #:clear-combination-documentation #:call-with-materialized-combination-documentation)
  (:documentation "Method combination and the precompiled effective-method closure templates."))

(in-package #:miser-internal/clos/combination)

(defglobal *combinations* nil
  "The method combinations other than the standard one, as (name builder
documentation) lists, which a short-form one ends with its operator.")
(defglobal *standard* nil)

(defun invoke-method (method args next context)
  "Tail-call METHOD with ARGS, its NEXT methods and the original applicability CONTEXT."
  (let ((code (m-code method)))
    (if (consp code)
        (funcall (car code) args next method context)
        (funcall code args next))))

(defun next-method-entry (next)
  "Return the entry of the first of the NEXT methods if it takes ordinary arguments."
  (and next (direct-entry (car next))))

(defun next-method-call (method context next args new)
  "Call the fixed next method, checking explicit new arguments without redispatching."
  (let ((gf (car context)))
    (cond ((null next) (apply #'no-next-method gf method (or new args)))
          (t
           (when (and new (not (equal (cdr context) (compute-applicable-methods gf new))))
             (error "The new CALL-NEXT-METHOD arguments change the applicable methods of ~S." (g-name gf)))
           (invoke-method (car next) (or new args) (cdr next) context)))))

(defun %call-form (methods)
  `(call-method ,(car methods) ,(cdr methods)))

(defun %one-call (method)
  `(call-method ,method))

(defun %wrap-around (around core)
  (if around
      (%call-form (append around (list `(make-method ,core))))
      core))

(defun %standard-form (gf options methods)
  (when options (error "The standard method combination takes no options."))
  (let ((primary nil) (before nil) (after nil) (around nil))
    (dolist (method methods)
      (let ((q (m-qualifiers method)))
        (cond ((null q) (push method primary))
              ((equal q '(:before)) (push method before))
              ((equal q '(:after)) (push method after))
              ((equal q '(:around)) (push method around))
              (t (invalid-method-error method "Not a standard qualifier on ~S." (g-name gf))))))
    (unless primary (error "No primary method on ~S." (g-name gf)))
    (let ((core (%call-form (nreverse primary))))
      (when before (setf core `(progn ,@(mapcar '%one-call (nreverse before)) ,core)))
      (when after (setf core `(multiple-value-prog1 ,core ,@(mapcar '%one-call after))))
      (%wrap-around (nreverse around) core))))

(defun %short-form (name op identity gf options methods)
  (unless (member options '(() (:most-specific-first) (:most-specific-last)) :test 'equal)
    (error "Invalid ~S method combination options: ~S." name options))
  (let ((around nil) (primary nil))
    (dolist (m methods)
      (cond ((equal (m-qualifiers m) '(:around)) (push m around))
            ((equal (m-qualifiers m) (list name)) (push m primary))
            (t (invalid-method-error m "Not a ~S qualifier on ~S." name (g-name gf)))))
    (unless primary (error "No ~S primary method on ~S." name (g-name gf)))
    (unless (eq (car options) ':most-specific-last) (setf primary (nreverse primary)))
    (%wrap-around (nreverse around)
                  (if (and identity (null (cdr primary)))
                      (%one-call (car primary))
                      `(,op ,@(mapcar '%one-call primary))))))

(defun define-long (name builder &optional documentation source-file source-position)
  "Register BUILDER, a function of generic function, options and ordered methods."
  (with-clos-lock
    (let ((entry (assoc name *combinations*)))
      (cond (entry (setf (cdr entry) (list builder documentation)))
            (t (push (list name builder documentation) *combinations*))))
    (%set-definition-source name ':method-combination source-file source-position)
    (flush-dispatch-caches)
    name))

(defun method-combination-defined-p (name)
  "True if NAME names a defined method combination."
  (and (symbolp name) (assoc name *combinations*) t))

(defun define-short (name operator identity &optional documentation source-file source-position)
  "Register a short method combination with OPERATOR and IDENTITY-WITH-ONE-ARGUMENT."
  (with-clos-lock
    (define-long name (lambda (gf options methods)
                        (%short-form name operator identity gf options methods))
                 documentation source-file source-position)
    (setf (cdddr (assoc name *combinations*)) (list operator))
    name))

(defun lowers-without-compiler-p (mc)
  "True if the effective methods of the method combination MC never need the
compiler: if it is the standard method combination, or a short-form one whose
operator is AND, OR, PROGN, or a function. Others may build effective method
forms that only the compiler can lower."
  (let ((entry (assoc (mc-name mc) *combinations*)))
    (or (eq (mc-name mc) 'standard)
        (and (cdddr entry)
             (let ((operator (fourth entry)))
               (or (member operator '(and or progn))
                   (function-defined-p operator)))
             t))))

(defun %combination (name options)
  (let ((mc (allocate-raw (find-class 'method-combination))))
    (setf (mc-name mc) name (mc-options mc) options
          (meta-documentation mc) (third (assoc name *combinations*)))
    mc))

(defun combination-for (gf name options)
  "Return the standard combination singleton or a named combination with its OPTIONS."
  (declare (ignore gf))
  (cond ((eq name 'standard)
         (when options (error "The standard method combination takes no options."))
         (or *standard* (setf *standard* (%combination name nil))))
        (t (unless (with-clos-lock (assoc name *combinations*))
             (error "Unknown method combination ~S." name))
           (%combination name options))))

(defun clear-combination-documentation ()
  "Clear docstrings recorded on method combinations."
  (when *standard*
    (setf (meta-documentation *standard*) nil))
  (dolist (entry *combinations*)
    (setf (third entry) nil)))

(defun call-with-materialized-combination-documentation (decode thunk restore)
  "Call THUNK with cold-section docstring offsets on method combinations
decoded by DECODE, restoring them afterward if RESTORE is true."
  (let ((saved-standard (and *standard* (raw-meta-documentation *standard*)))
        (saved-entries '()))
    (when (integerp saved-standard)
      (setf (meta-documentation *standard*) (funcall decode saved-standard)))
    (dolist (entry *combinations*)
      (let ((doc (third entry)))
        (when (integerp doc)
          (when restore
            (push (cons entry doc) saved-entries))
          (setf (third entry) (funcall decode doc)))))
    (unwind-protect (funcall thunk)
      (when restore
        (when (integerp saved-standard)
          (setf (meta-documentation *standard*) saved-standard))
        (dolist (pair saved-entries)
          (setf (third (car pair)) (cdr pair)))))))

(defun effective-form (gf mc methods)
  "Compute the effective method as an AMOP effective-method form."
  (let ((builder (if (eq (mc-name mc) 'standard) #'%standard-form
                     (second (assoc (mc-name mc) *combinations*)))))
    (funcall builder gf (mc-options mc) methods)))

(defun %matches (pattern qualifiers)
  (cond ((eq pattern '*) t)
        ((and pattern (symbolp pattern)) (funcall pattern qualifiers))
        (t (loop
             (cond ((eq pattern '*) (return t))
                   ((null pattern) (return (null qualifiers)))
                   ((null qualifiers) (return nil))
                   (t (let ((want (pop pattern)) (got (pop qualifiers)))
                        (unless (or (eq want '*) (eql want got)) (return nil)))))))))

(defun %literal-pattern-p (pattern)
  (cond ((null pattern) t)
        ((atom pattern) nil)
        (t (and (not (eq (car pattern) '*)) (%literal-pattern-p (cdr pattern))))))

(defun group-methods (methods groups)
  "Partition ordered METHODS using (patterns order required name) group descriptors."
  (let ((buckets (make-list (length groups))))
    (dolist (m methods)
      (let ((index (position-if
                    (lambda (group)
                      (some (lambda (p) (%matches p (m-qualifiers m))) (car group)))
                    groups)))
        (unless index (invalid-method-error m "No matching method group."))
        ;; Predicate and wildcard groups pass the qualifiers to the combination
        ;; body, which may assign distinct roles or supply its own ordering.
        (let* ((group (nth index groups)) (patterns (first group)))
          (when (and (cdr patterns) (every #'%literal-pattern-p patterns)
                     (find (m-specializers m) (nth index buckets) :test 'equal :key 'm-specializers))
            (method-combination-error "Equally specific methods in group ~S." (fourth group))))
        (push m (nth index buckets))))
    (mapcar (lambda (bucket group)
              (when (and (third group) (null bucket)) (error "Empty required group ~S." (fourth group)))
              (ecase (second group)
                ((:most-specific-first) (nreverse bucket))
                ((:most-specific-last) bucket)))
            buckets groups)))

(defun %method-object (designator gf)
  (cond ((and (consp designator) (eq (car designator) 'make-method))
         (let ((method (allocate-raw (find-class 'standard-method)))
               (fn (effective-function (second designator) gf)))
           (setf (m-gf method) gf)
           (set-method-function method (lambda (args next self context)
                                         (declare (ignore next self))
                                         (funcall fn args context))
                                t)
           method))
        (t designator)))

(defun %call-template (gf form &optional fixed-context)
  ;; A method's code is fixed once the method belongs to a generic function.
  (let* ((method (%method-object (second form) gf))
         (next (mapcar (lambda (m) (%method-object m gf)) (third form)))
         (code (m-code method)))
    (cond ((consp code)
           (let ((entry (car code)))
             (if fixed-context
                 (lambda (args) (funcall entry args next method fixed-context))
                 (lambda (args context) (funcall entry args next method context)))))
          (fixed-context (lambda (args) (funcall code args next)))
          (t (lambda (args context) (declare (ignore context)) (funcall code args next))))))

(defun %sequence-template (op fs)
  (lambda (args context)
    (do ((tail fs (cdr tail))) ((null tail) (eq op 'and))
      (when (null (cdr tail)) (return (funcall (car tail) args context)))
      (let ((value (funcall (car tail) args context)))
        (when (or (and (eq op 'and) (null value)) (and (eq op 'or) value))
          (return value))))))

(defun %template (form gf)
  (cond ((or (not (consp form)) (not (symbolp (car form)))) nil)
        ((eq (car form) 'call-method) (%call-template gf form))
        ((eq (car form) 'quote)
         (let ((value (second form))) (lambda (args context) (declare (ignore args context)) value)))
        (t
         (let* ((op (car form))
                (fs (mapcar (lambda (f) (%template f gf)) (cdr form))))
           (cond ((member nil fs) nil)
                 ((member op '(and or progn)) (%sequence-template op fs))
                 ((eq op 'multiple-value-prog1)
                  (lambda (args context)
                    (multiple-value-prog1 (funcall (car fs) args context)
                      (dolist (f (cdr fs)) (funcall f args context)))))
                 ((function-defined-p op)
                  (lambda (args context)
                    (apply op (mapcar (lambda (f) (funcall f args context)) fs))))
                 (t nil))))))

(defun %compiled-effective (form gf)
  ;; CALL-METHOD is lexical. Let the compiler walk arbitrary user code,
  ;; including nested macro expansions, instead of rewriting it as a tree.
  (let ((args (gensym "ARGUMENTS")) (context (gensym "CONTEXT")))
    (compile nil
             `(lambda (,args ,context)
                (declare (ignorable ,args ,context))
                (macrolet ((effective-arguments () ',args)
                           (call-method (method &optional next)
                             (list 'funcall
                                   (list 'quote (%call-template ',gf (list 'call-method method next)))
                                   ',args ',context)))
                  ,form)))))

(defun effective-function (form gf &optional options)
  "Lower FORM to a function of the argument list and its fixed applicability context."
  (cond (options (%compiled-effective (effective-option-form gf form options) gf))
        (t (or (%template form gf) (%compiled-effective form gf)))))

(defun cached-effective-function (form gf options context)
  "Close over CONTEXT in the call itself when FORM is just a CALL-METHOD."
  (if (and (null options) (consp form) (eq (car form) 'call-method))
      (%call-template gf form context)
      (let ((fn (effective-function form gf options)))
        (lambda (args) (funcall fn args context)))))

(defun %direct-calls (methods)
  "Return the (entry . method) pairs of METHODS, or :NONE if one has no direct entry."
  (if (every #'direct-entry methods)
      (mapcar (lambda (m) (cons (direct-entry m) m)) methods)
      ':none))

(defmacro %arity-case (arity tailp (parameters rest call) form)
  "Evaluate FORM, a backquoted lambda expression, for each supported ARITY with
PARAMETERS bound to a list of that many variables. If TAILP, further arguments
may follow: REST is bound to the parameters for them, and CALL to a function of
an entry and its arguments that returns a call with them added."
  (flet ((clauses (lists)
           `(list* 'ecase ',arity
                   (mapcar (lambda (,parameters) (list (list (length ,parameters)) ,form))
                           ',lists))))
    `(if ,tailp
         (macrolet ((expand ()
                      (let ((,rest '(&rest more)))
                        (declare (ignorable ,rest))
                        (flet ((,call (entry &rest arguments) `(apply ,entry ,@arguments more)))
                          ,(clauses '((a) (a b) (a b c)))))))
           (expand))
         (macrolet ((expand ()
                      (let ((,rest '()))
                        (declare (ignorable ,rest))
                        (flet ((,call (entry &rest arguments) `(funcall ,entry ,@arguments)))
                          ,(clauses '((a) (a b) (a b c) (a b c d) (a b c d e)))))))
           (expand)))))

(defun %around-entry (entry method next arity tailp)
  (%arity-case arity tailp (parameters rest call)
               `(lambda (,@parameters ignored-next ignored-method context ,@rest)
                  (declare (ignore ignored-next ignored-method))
                  ,(apply #'call 'entry `(,@parameters next method context)))))

(defun %daemon-entry (entry primary before after arity tailp)
  (let ((method (car primary)) (next (cdr primary)))
    (%arity-case arity tailp (parameters rest call)
                 `(lambda (,@parameters ignored-next ignored-method context ,@rest)
                    (declare (ignore ignored-next ignored-method))
                    (dolist (call before)
                      ,(apply #'call '(car call) `(,@parameters nil (cdr call) context)))
                    (if after
                        (multiple-value-prog1
                            ,(apply #'call 'entry `(,@parameters next method context))
                          (dolist (call after)
                            ,(apply #'call '(car call) `(,@parameters nil (cdr call) context))))
                        ,(apply #'call 'entry `(,@parameters next method context)))))))

(defun direct-combination (gf methods arity tailp)
  "Return a direct entry for the standard combination of METHODS, which have
qualifiers, in a generic function of ARITY required arguments, and others if TAILP,
or NIL if a method that it would call first takes a list of arguments. It ignores
the next methods and the method that it is passed."
  (flet ((qualified (q) (remove-if-not (lambda (m) (equal q (m-qualifiers m))) methods)))
    (let* ((around (qualified '(:around))) (before (%direct-calls (qualified '(:before))))
           (after (%direct-calls (reverse (qualified '(:after))))) (primary (qualified '()))
           (core (and primary (direct-entry (car primary)) (listp before) (listp after)
                      (%daemon-entry (direct-entry (car primary)) primary before after arity tailp))))
      (cond ((null around) core)
            ((direct-entry (car around))
             (let* ((form (effective-form gf (g-combination gf) methods))
                    (next (mapcar (lambda (m) (%method-object m gf)) (third form)))
                    (last (car (last next))))
               ;; The method made from the core can then be called directly too.
               (when core
                 (let ((code (m-code last)))
                   (setf (m-code last) (list* (car code) (cdr code) core))))
               (%around-entry (direct-entry (car around)) (car around) next arity tailp)))))))
