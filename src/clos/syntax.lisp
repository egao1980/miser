(defpackage #:miser-internal/clos/syntax
  (:use #:cl)
  (:import-from #:miser-mop #:required-args)
  (:import-from #:miser-internal/kernel/early-macros
                #:section-parameters #:debug-quality #:source-location-arguments)
  (:import-from #:miser-internal/kernel/primitives #:%set-object-source)
  (:import-from #:miser-ext #:simple-program-error)
  (:local-nicknames (#:mop #:miser-mop))
  (:export #:clos-program-error #:required-args #:section-parameters #:method-body-form #:standard-method-lambda
           #:method-lambda-protocol #:direct-method-arity-p
           #:next-method-call #:install-method #:define-generic #:define-short
           #:define-long #:group-methods #:effective-arguments #:effective-option-form #:cached-slot-value
           #:cached-slot-boundp #:constant-initfunction #:start-instance #:finish-instance
           #:plan-maker
           #:note-class #:set-class-source #:next-method-entry)
  (:documentation "The CLOS definition forms. All user initforms and method functions close over the definition environment."))

(in-package #:miser-internal/clos/syntax)

(defun required-args (lambda-list &optional (collector #'identity))
  "Return the results of COLLECTOR on the required parameters of LAMBDA-LIST."
  (section-parameters lambda-list nil collector))

(defun mop:fix-slot-initargs (initargs)
  "Return the canonical slot definition INITARGS, already in AMOP format on Miser."
  initargs)

(define-symbol-macro mop:warn-on-defmethod-without-generic-function nil)

#+miser
(define-condition implicit-generic-function-warning (style-warning simple-condition) ())

(defun method-body-form (ll body args &key share-rest)
  "Bind LL directly to ARGS for required parameters. Kernel methods that
leave the argument list intact may also bind &REST to its tail."
  (let* ((place args)
         (bindings (required-args ll (lambda (p)
                                      (prog1 `(,p (car ,place)) (setf place `(cdr ,place))))))
         (tail (nthcdr (length bindings) ll)))
    (cond ((null tail) `(let ,bindings ,@body))
          ((and share-rest (eq (car tail) '&rest) (null (cddr tail)))
           `(let (,@bindings (,(second tail) ,place)) ,@body))
          (t `(apply (lambda ,ll ,@body) ,args)))))

(defun %contextual-form (form args next self context)
  `(lambda (,args ,next &optional ,self ,context)
     (declare (ignorable ,self ,context))
     (macrolet ((%call-next (next args new)
                  (list 'next-method-call ',self ',context next args new)))
       ;; Applying a lambda expression directly makes no closure.
       (,@(if (and (consp form) (eq (car form) 'lambda)) '() '(funcall)) ,form ,args ,next))))

(defvar *entry-candidate* nil
  "During DEFMETHOD, the expression and the fresh names of the inner and
outer lambdas. Reconstruct both to detect even destructive changes by
MAKE-METHOD-LAMBDA methods.")

(defun %method-entry-form (form &optional options)
  (let ((args (gensym "ARGS")) (next (gensym "NEXT"))
        (self (gensym "METHOD")) (context (gensym "CONTEXT")))
    (when *entry-candidate*
      (setf (third *entry-candidate*) (list args next self context)))
    (values (%contextual-form form args next self context)
            (list* ':contextual-function t options))))

(defun method-lambda-protocol (function)
  "Close the result of the entire MAKE-METHOD-LAMBDA protocol, including user wrappers."
  (lambda (gf method expression environment)
    (multiple-value-bind (form options) (funcall function gf method expression environment)
      (%method-entry-form form options))))

(defun %standard-form (expression args next new)
  `(lambda (,args ,next)
     (flet ((call-next-method (&rest ,new) (%call-next ,next ,args ,new))
            (next-method-p () (not (null ,next))))
       (declare (ignorable #'call-next-method #'next-method-p))
       ,(method-body-form (second expression) (cddr expression) args))))

(defun standard-method-lambda (gf method expression env)
  "Turn an ordinary lambda into the AMOP (arguments next-methods) calling convention."
  (declare (ignore gf method env))
  (let ((args (gensym "ARGS")) (next (gensym "NEXT")) (new (gensym "NEW")))
    (when (and *entry-candidate* (eq expression (first *entry-candidate*)))
      (setf (second *entry-candidate*) (list args next new)))
    (%standard-form expression args next new)))

(defun %standard-entry-p (form options ll body)
  ;; Compare with what the direct entry would compile, not the expression
  ;; handed to the protocol: a method may have replaced its body in place.
  (and (second *entry-candidate*) (third *entry-candidate*)
       (equal options '(:contextual-function t))
       (let ((inner (apply #'%standard-form (list* 'lambda (%permissive-ll ll) body)
                           (second *entry-candidate*))))
         (equal form (apply #'%contextual-form inner (third *entry-candidate*))))))

(defun direct-method-arity-p (arity &optional keysp)
  "True if the fixed discriminators and the MOP adapter support ARITY, with
keyword parameters after the required ones if KEYSP."
  (<= 1 arity (if keysp 3 5)))

(defun %mentions-p (symbol form)
  (cond ((eq form symbol) t)
        ((consp form) (or (%mentions-p symbol (car form)) (%mentions-p symbol (cdr form))))
        (t nil)))

(defun %direct-tail-p (ll qualifiers body)
  "True if a method with LL and BODY can take ordinary arguments, those after
the required ones too."
  (and (listp ll) (null (cdr (last ll)))
       (member qualifiers '(() (:before) (:after) (:around)) :test #'equal)
       (let* ((req (required-args ll))
              (tail (nthcdr (length req) ll)))
         (and (direct-method-arity-p (length req) tail)
              (every (lambda (x)
                       (or (not (member x lambda-list-keywords))
                           (member x '(&optional &rest &key &allow-other-keys &aux))))
                     tail)
              (or (null tail)
                  (not (%mentions-p 'call-next-method (list tail body)))
                  ;; The next method gets the original arguments, so they must
                  ;; be in one list, and no default may need its variable.
                  (and (not (%mentions-p 'call-next-method tail))
                       (not (member '&optional tail))
                       (or (not (eq (car tail) '&rest))
                           (not (%mentions-p (cadr tail) (cddr tail))))))))))

(defun %with-original-arguments (req raw rest tail)
  "Return the lambda list TAIL with REST as its &REST parameter, and with RAW
bound to the values of REQ."
  (let* ((user (and (eq (car tail) '&rest) (cadr tail)))
         (more (if user (cddr tail) tail))
         (aux (member '&aux more)))
    `(&rest ,rest ,@(ldiff more aux)
            &aux ,@(mapcar #'list raw req) ,@(and user `((,user ,rest))) ,@(cdr aux))))

(defun %direct-lambda (ll body)
  "Bind required-only parameters separately so SETQ cannot change the original
arguments on CALL-NEXT-METHOD. Methods with other parameters that do not mention
CALL-NEXT-METHOD use a native ENTRY parameter list directly."
  (let* ((req (required-args ll))
         (tail (nthcdr (length req) ll))
         (raw (loop :repeat (length req) :collect (gensym "ARG")))
         (rest (gensym "REST")) (new (gensym "NEW")) (entry (gensym "ENTRY"))
         (next (gensym "NEXT")) (self (gensym "METHOD")) (context (gensym "CONTEXT")))
    (flet ((with-next (call list body)
             `(flet ((call-next-method (&rest ,new)
                       ;; Without new arguments, the next method can take these directly.
                       (let ((,entry (and (null ,new) (next-method-entry ,next))))
                         (if ,entry
                             ,call
                             (next-method-call ,self ,context ,next ,list ,new))))
                     (next-method-p () (not (null ,next))))
                (declare (ignorable #'call-next-method #'next-method-p))
                ,@body)))
      (cond ((null tail)
             `(lambda (,@raw ,next ,self ,context)
                (declare (ignorable ,next ,self ,context))
                ,(with-next `(funcall ,entry ,@raw (cdr ,next) (car ,next) ,context)
                   `(list ,@raw)
                   `((let ,(mapcar #'list req raw) ,@body)))))
            (t
             (let ((decls (loop :while (and (consp (car body)) (eq (caar body) 'declare))
                                :collect (pop body)))
                   (nextp (%mentions-p 'call-next-method body)))
               `(lambda (,@req ,next ,self ,context
                         ,@(%permissive-ll
                            (if nextp (%with-original-arguments req raw rest tail) tail)))
                  (declare (ignorable ,next ,self ,context))
                  ,@decls
                  ,(if nextp
                       (with-next `(apply ,entry ,@raw (cdr ,next) (car ,next) ,context ,rest)
                         `(list* ,@raw ,rest)
                         body)
                       `(flet ((next-method-p () (not (null ,next))))
                          (declare (ignorable #'next-method-p))
                          ,@body)))))))))

#+miser-xc-host
(define-condition host-program-error (program-error simple-condition) ())

(defun clos-program-error (control &rest arguments)
  "Signal a PROGRAM-ERROR with the given format CONTROL and ARGUMENTS."
  (error '#+miser-xc-host host-program-error #-miser-xc-host simple-program-error
         :format-control control :format-arguments arguments))

(defvar *nil-initfunction* (lambda () (declare (optimize (debug 0))) nil))
(defvar *t-initfunction* (lambda () (declare (optimize (debug 0))) t))

(defun constant-initfunction (value)
  "Return a zero-argument function that returns VALUE."
  (cond ((null value) *nil-initfunction*)
        ((eq value t) *t-initfunction*)
        (t (lambda () (declare (optimize (debug 0))) value))))

(defun %constant-form-p (form)
  (cond ((consp form) (and (eq (car form) 'quote) (consp (cdr form)) (null (cddr form))))
        ((symbolp form) (or (null form) (eq form t) (keywordp form)))
        (t t)))

(defun %initfunction-form (form env)
  (cond ((and (%constant-form-p form) (< (debug-quality env) 2))
         `(constant-initfunction ,form))
        (t `(lambda () ,form))))

(defun %slot-option-form (entry env)
  (let ((key (car entry)) (value (if (cddr entry) (reverse (cdr entry)) (second entry))))
    (case key
      ((:initform) `(:initform ',value :initfunction ,(%initfunction-form value env)))
      (otherwise `(',key ',value)))))

(defun %slot-spec (spec env)
  (let* ((parts (if (consp spec) spec (list spec)))
         (readers nil) (writers nil) (keys nil) (options nil) (tail (cdr parts)))
    (loop
      (unless tail (return))
      (unless (and (consp tail) (consp (cdr tail)))
        (clos-program-error "Missing slot option value in ~S." spec))
      (let ((key (pop tail)) (value (pop tail)))
        (unless (symbolp key) (clos-program-error "Invalid slot option ~S in ~S." key spec))
        (case key
          ((:reader) (push value readers))
          ((:writer) (push value writers))
          ((:accessor) (push value readers) (push `(setf ,value) writers))
          ((:initarg) (push value keys))
          (otherwise
           (let ((entry (assoc key options)))
             (cond ((null entry) (push (list key value) options))
                   ((member key '(:initform :type :allocation :documentation))
                    (clos-program-error "Repeated slot option ~S in ~S." key spec))
                   (t (push value (cdr entry)))))))))
    `(list :name ',(car parts) :readers ',(nreverse readers) :writers ',(nreverse writers)
           :initargs ',(nreverse keys)
           ,@(mapcan (lambda (opt) (%slot-option-form opt env)) options))))

(defun %default-forms (args env)
  (let ((forms nil) (names nil))
    (loop
      (unless args (return (nreverse forms)))
      (unless (and (consp args) (consp (cdr args)))
        (clos-program-error "Missing default initarg form in ~S." args))
      (let ((key (pop args)) (form (pop args)))
        (unless (symbolp key) (clos-program-error "Invalid default initarg name ~S." key))
        (when (member key names) (clos-program-error "Repeated default initarg ~S." key))
        (push key names)
        (push `(list ',key ',form ,(%initfunction-form form env)) forms)))))

(defun %class-option (option env)
  (case (car option)
    ((:default-initargs) (list ':direct-default-initargs `(list ,@(%default-forms (cdr option) env))))
    ((:metaclass :documentation)
     (unless (and (consp (cdr option)) (null (cddr option))
                  (if (eq (car option) ':documentation) (stringp (second option))
                      (and (second option) (symbolp (second option)))))
       (clos-program-error "Invalid DEFCLASS option ~S." option))
     (list (car option) `',(second option)))
    (otherwise `(',(car option) ',(cdr option)))))

#+miser-xc-host
(defun note-class (name)
  "Return NAME. The cross-compiler does not need the classes of the files it compiles."
  name)

(defmacro defclass (name supers slots &rest options &environment env)
  "Define or redefine NAME, preserving class identity and class-allocated slots.
At top level in a file being compiled, NAME is also a class for the rest of the
file (NOTE-CLASS)."
  (let ((seen nil))
    (dolist (option options)
      (unless (and (consp option) (symbolp (car option)))
        (clos-program-error "Invalid DEFCLASS option ~S." option))
      (when (member (car option) seen)
        (clos-program-error "Repeated class option ~S for ~S." (car option) name))
      (push (car option) seen)))
  (let ((args (source-location-arguments env)))
    `(progn
       (eval-when (:compile-toplevel) (note-class ',name))
       (set-class-source
        (mop:ensure-class ',name :direct-superclasses ',supers
                          :direct-slots (list ,@(mapcar (lambda (s) (%slot-spec s env)) slots))
                          ,@(mapcan (lambda (opt) (%class-option opt env)) options)
                          ,@(if (assoc ':default-initargs options) nil '(:direct-default-initargs nil)))
        ,(first args) ,(second args)))))

(defun %quoted-symbol-p (form)
  (and (consp form) (eq (car form) 'quote) (consp (cdr form)) (null (cddr form))
       (symbolp (second form))))

(defun %cached-slot-form (form function object name)
  (cond ((%quoted-symbol-p name)
         `(,function ,object ,name (load-time-value (list nil))))
        (t form)))

(define-compiler-macro slot-value (&whole form object name)
  (%cached-slot-form form 'cached-slot-value object name))

(define-compiler-macro slot-boundp (&whole form object name)
  (%cached-slot-form form 'cached-slot-boundp object name))

(define-compiler-macro make-instance (&whole form &optional class &rest args)
  "Cache a constructor for a quoted class name and literal symbol initargs."
  (unless (and (%quoted-symbol-p class) (second class) (evenp (length args)))
    (return-from make-instance form))
  (let* ((key-forms (loop :for key :in args :by #'cddr :collect key))
         (keys (loop :for arg :in key-forms
                     :for key := (cond ((or (keywordp arg) (member arg '(t nil))) arg)
                                       ((%quoted-symbol-p arg) (second arg))
                                       (t (return-from make-instance form)))
                     :when (eq key ':allow-other-keys) :do (return-from make-instance form)
                     :collect key))
         (vars (loop :repeat (length keys) :collect (gensym "INITARG")))
         (object (gensym "INSTANCE")) (slots (gensym "SLOTS"))
         (locations (gensym "LOCATIONS")) (plan (gensym "PLAN")))
    ;; Evaluate the values before looking up the class: they may redefine it.
    `(let ,(loop :for var :in vars :for value :in (cdr args) :by #'cddr :collect `(,var ,value))
       (multiple-value-bind (,object ,slots ,locations ,plan)
           (start-instance ,class ',keys (load-time-value (list nil)) t)
         (declare (ignorable ,locations))
         (cond (,object
                ,@(loop :for var :in vars :for i :from 0
                        :collect `(setf (svref ,slots (svref ,locations ,i)) ,var))
                (when ,plan (finish-instance ,object ,slots ,plan))
                ,object)
               ;; Without an object, this is the plan.
               (,slots (funcall (plan-maker ,slots) ,@vars))
               (t (funcall 'make-instance ,class ,@(mapcan #'list key-forms vars))))))))

(defun mop:extract-specializer-names (ll)
  "Extract required parameter specializer names from a specialized lambda list."
  (mapcar (lambda (p) (if (consp p) (second p) t)) (required-args ll)))

(defun mop:extract-lambda-list (ll)
  "Remove required parameter specializers from LL."
  (let ((required (required-args ll)))
    (append (mapcar (lambda (p) (if (consp p) (car p) p)) required) (nthcdr (length required) ll))))

(defun %specializer-form (spec)
  "Return a form whose value is the specializer that the parameter specializer
name SPEC names: a class name, (EQL form), or a class itself."
  (cond ((symbolp spec) `(find-class ',spec))
        ((and (consp spec) (eq (car spec) 'eql) (= (length spec) 2))
         `(mop:intern-eql-specializer ,(second spec)))
        ((typep spec 'class) `',spec)
        (t (error "Invalid specializer ~S." spec))))

(defun %method-body (name specialized body)
  (let ((decls nil) (documentation nil))
    (loop
      (cond ((and (consp (car body)) (eq (caar body) 'declare)) (push (pop body) decls))
            ((and (stringp (car body)) (cdr body)) (setf documentation (pop body)))
            (t (return))))
    (let ((vars (loop :for p :in (required-args specialized) :when (consp p) :collect (car p))))
      (when vars (push `(declare (ignorable ,@vars)) decls)))
    (values `(,@(nreverse decls) (block ,(if (consp name) (second name) name) ,@body)) documentation)))

(defun %permissive-ll (ll)
  (cond ((and (member '&key ll) (not (member '&allow-other-keys ll)))
         (let ((aux (position '&aux ll)))
           (append (subseq ll 0 aux) '(&allow-other-keys) (and aux (subseq ll aux)))))
        (t ll)))

(defun %definition-lambda (name expression env)
  #-miser (declare (ignore name env))
  #-miser (%method-entry-form (standard-method-lambda nil nil expression nil))
  #+miser
  (let* ((existing (and (fboundp name) (ensure-generic-function name)))
         (gf (or existing (mop:class-prototype (find-class 'standard-generic-function))))
         (class (if existing (mop:generic-function-method-class gf) (find-class 'standard-method))))
    (when (and (not existing) (macroexpand 'mop:warn-on-defmethod-without-generic-function env))
      (warn 'implicit-generic-function-warning :format-control "DEFMETHOD implicitly defines ~S."
            :format-arguments (list name)))
    (mop:make-method-lambda gf (mop:class-prototype class) expression env)))

(defun %method-expansion (name definition env)
  (let ((qualifiers nil))
    (loop
      (unless (and definition (not (listp (car definition)))) (return))
      (push (pop definition) qualifiers))
    (unless definition (error "Missing method lambda list in ~S." name))
    (let* ((specialized (pop definition)) (ll (mop:extract-lambda-list specialized))
           (specs (mop:extract-specializer-names specialized)))
      (multiple-value-bind (body doc) (%method-body name specialized definition)
        ;; MAKE-METHOD-LAMBDA may splice its input. Keep the original lists
        ;; for the direct-entry check and installation, sharing literal objects.
        (let* ((expr (list* 'lambda (copy-list (%permissive-ll ll)) (copy-list body)))
               (*entry-candidate* (and (%direct-tail-p ll qualifiers body)
                                       (list expr nil nil))))
          (multiple-value-bind (lambda-form options)
              (%definition-lambda name expr env)
            (when (%standard-entry-p lambda-form options ll body)
              (setq lambda-form (%direct-lambda ll body) options '(:contextual-function :direct)))
            (let ((source-args (source-location-arguments env)))
              `(%set-object-source
                (install-method ',name ',(nreverse qualifiers) (list ,@(mapcar '%specializer-form specs))
                                ',ll ,lambda-form ,@(and doc (list ':documentation doc))
                                ,@(mapcar (lambda (arg) `',arg) options))
                ,(first source-args) ,(second source-args) t))))))))

(defmacro defmethod (name &rest definition &environment env)
  "Define a method with lexically scoped next-method functions of indefinite extent."
  (%method-expansion name definition env))

(defun %generic-option (option)
  (case (car option)
    ((:argument-precedence-order :method-combination) (list (car option) `',(cdr option)))
    ((:generic-function-class :method-class) (list (car option) `(find-class ',(second option))))
    ((:documentation) (list ':documentation (second option)))
    (otherwise (clos-program-error "Unknown DEFGENERIC option ~S." option))))

(defmacro defgeneric (name ll &rest options &environment env)
  "Define NAME and replace just the methods from its previous DEFGENERIC form."
  (let ((methods nil) (declarations nil) (initargs nil))
    (dolist (opt options)
      (unless (consp opt) (clos-program-error "Invalid DEFGENERIC option ~S." opt))
      (case (car opt)
        ((:method) (push (%method-expansion name (cdr opt) env) methods))
        ((declare) (dolist (decl (cdr opt)) (push decl declarations)))
        (otherwise
         (when (assoc (car opt) initargs)
           (clos-program-error "Repeated DEFGENERIC option ~S for ~S." (car opt) name))
         (push (%generic-option opt) initargs))))
    `(define-generic ',name (list :lambda-list ',ll ,@(mapcan #'identity (nreverse initargs))
                                  ,@(and declarations `(:declarations ',(nreverse declarations))))
       (lambda () (list ,@(nreverse methods)))
       ,@(source-location-arguments env))))

(defun %group-spec (group)
  (let ((tail (cdr group)) (patterns nil))
    (loop
      (unless (and tail (not (keywordp (car tail)))) (return))
      (push (pop tail) patterns))
    `(list ',(nreverse patterns) ,(getf tail ':order '':most-specific-first)
           ,(getf tail ':required) ',(first group))))

(defun %argument-var (p)
  (let ((var (if (consp p) (car p) p)))
    (if (consp var) (second var) var)))

(defun %argument-form (gf ll form)
  ;; Required, optional and rest/key sections correspond *separately*;
  ;; excess parameters in one section cannot consume another's arguments.
  (let* ((gll (mop:generic-function-lambda-list gf))
         (required (length (required-args gll))) (optional (length (section-parameters gll '&optional)))
         (args (gensym "ARGUMENTS")) (tail (gensym "TAIL")) (bindings nil) (i 0))
    (dolist (p (required-args ll))
      (push `(,p ,(and (< i required) `(nth ,i ,args))) bindings)
      (incf i))
    (setf i 0)
    (dolist (p (section-parameters ll '&optional))
      (let* ((spec (if (consp p) p (list p)))
             (present (and (< i optional) `(nthcdr ,(+ required i) ,args)))
             (supplied (third spec)))
        (push `(,(first spec) (if ,present (car ,present) ,(second spec))) bindings)
        (when supplied (push `(,supplied (not (null ,present))) bindings)))
      (incf i))
    (when (member '&rest ll) (push `(,(second (member '&rest ll)) ,tail) bindings))
    (let ((keys (member '&key ll)) (aux (section-parameters ll '&aux)))
      `(let* ((,args (effective-arguments)) (,tail (nthcdr ,(+ required optional) ,args))
              ,@(nreverse bindings))
         (declare (ignorable ,tail))
         ,(cond (keys `(apply (lambda ,(%permissive-ll keys) ,form) ,tail))
                (aux `(let* ,aux ,form))
                (t form))))))

(defun %with-arguments (gf ll body)
  (let* ((whole (and (eq (car ll) '&whole) (second ll)))
         (ll (if whole (cddr ll) ll))
         (params (remove-if (lambda (v) (member v lambda-list-keywords)) ll))
         (vars (append (mapcar '%argument-var params)
                       (remove nil (mapcar (lambda (p) (and (consp p) (third p))) params)))))
    `(let (,@(mapcar (lambda (v) `(,v ',v)) vars)
           ,@(and whole `((,whole '(effective-arguments)))))
       (%argument-form ,gf ',ll ,body))))

(defun effective-option-form (gf form options)
  "Bind COMPUTE-EFFECTIVE-METHOD's :ARGUMENTS and :GENERIC-FUNCTION options around FORM."
  (dolist (option options form)
    (ecase (first option)
      ((:generic-function) (setf form `(let ((,(second option) ',gf)) ,form)))
      ((:arguments)
       (let ((ll (rest option)))
         (when (eq (car ll) '&whole)
           (setf form `(let ((,(second ll) (effective-arguments))) ,form)
                 ll (cddr ll)))
         (setf form (%argument-form gf ll form)))))))

(defun %long-combination (name ll groups body &optional source-arguments)
  (let ((gf (gensym "GENERIC")) (opts (gensym "OPTIONS")) (methods (gensym "METHODS"))
        (args nil) (gf-var nil))
    (loop
      (unless (and (consp (car body)) (member (caar body) '(:arguments :generic-function))) (return))
      (let ((opt (pop body)))
        (cond ((eq (car opt) ':arguments) (setf args (cdr opt)))
              (t (setf gf-var (second opt))))))
    (let ((decls nil) (documentation nil))
      (loop
        (cond ((and (consp (car body)) (eq (caar body) 'declare)) (push (pop body) decls))
              ((stringp (car body)) (setf documentation (pop body)))
              (t (return))))
      `(define-long ',name
         (lambda (,gf ,opts ,methods)
           (declare (ignorable ,gf))
           (destructuring-bind ,ll ,opts
             ,@(nreverse decls)
             (destructuring-bind ,(mapcar 'car groups)
                 (group-methods ,methods (list ,@(mapcar '%group-spec groups)))
               (let (,@(and gf-var `((,gf-var ,gf))))
                 ,(let ((builder `(block ,name ,@body)))
                    (if args (%with-arguments gf args builder) builder))))))
         ,documentation ,@source-arguments))))

(defmacro define-method-combination (name &rest definition &environment env)
  "Define a short operator combination or a long effective-method form builder."
  (let ((source-arguments (source-location-arguments env)))
    (cond ((or (null definition) (keywordp (first definition)))
           `(define-short ',name ',(getf definition ':operator name)
                          ',(getf definition ':identity-with-one-argument)
                          ',(getf definition ':documentation)
                          ,@source-arguments))
          (t (%long-combination name (first definition) (second definition)
                                (cddr definition) source-arguments)))))

(defmacro with-slots (slots instance &body body)
  "Access the named slots of a single evaluation of INSTANCE as local places."
  (let ((object (gensym "INSTANCE")))
    `(let ((,object ,instance))
       (declare (ignorable ,object))
       (symbol-macrolet
           ,(mapcar (lambda (s) (if (consp s) `(,(first s) (slot-value ,object ',(second s)))
                                    `(,s (slot-value ,object ',s)))) slots)
         ,@body))))

(defmacro with-accessors (slots instance &body body)
  "Access the named accessors of a single evaluation of INSTANCE as local places."
  (let ((object (gensym "INSTANCE")))
    `(let ((,object ,instance))
       (declare (ignorable ,object))
       (symbol-macrolet ,(mapcar (lambda (s) `(,(first s) (,(second s) ,object))) slots) ,@body))))
