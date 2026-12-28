(defpackage #:miser-internal/clos/dispatch
  (:use #:cl #:miser-internal/clos/storage #:miser-internal/clos/metaobjects)
  (:import-from #:miser-ext #:defglobal #:make-weak-pointer #:weak-pointer-value #:simple-program-error
                #:make-weak-vector #:weak-vector-ref)
  (:import-from #:miser-internal/kernel/hash-tables #:make-ephemeron #:object-definition-source #:published)
  (:import-from #:miser-internal/kernel/locks #:cas-car)
  (:import-from #:miser-internal/conditions/types #:*condition-class-names* #:find-condition-class)
  (:import-from #:miser-internal/clos/syntax #:required-args #:section-parameters #:install-method
                #:define-generic #:clos-program-error #:direct-method-arity-p)
  (:local-nicknames (#:mop #:miser-mop) (#:classes #:miser-internal/clos/classes)
                    (#:comb #:miser-internal/clos/combination) (#:prim #:miser-internal/kernel/primitives))
  (:export #:weaken-class-links #:restore-class-links #:weaken-methods #:restore-methods
           #:generics-needing-compiler
           #:clear-metaobject-documentation #:call-with-materialized-metaobject-documentation
           #:method-keys #:initialize-method #:install-method-entry #:standard-construction-p
           #:standard-ensure-generic #:initialize-generic #:standard-add #:standard-remove #:standard-find-method
           #:applicable #:applicable-classes #:effective-method-function #:discriminator #:warm-dispatch
           #:*boot-generics* #:accessor-methods #:precheck-accessor-name #:standard-make-instance-p)
  (:documentation "Generic functions, specializers, method maintenance and bounded dispatch caches."))

(in-package #:miser-internal/clos/dispatch)

(defglobal *eql-specializers* nil)
(defglobal *boot-generics* nil "Kernel generic functions awaiting their precomputed caches.")
(defvar *computing* nil)
(defvar *replacing* nil)

(defun mop:intern-eql-specializer (object)
  "Return the unique EQL specializer for OBJECT."
  (with-clos-lock
    (setf *eql-specializers* (delete-if-not #'weak-pointer-value *eql-specializers*))
    (dolist (ref *eql-specializers*)
      (let ((s (weak-pointer-value ref)))
        (when (and s (eql object (e-object s))) (return-from mop:intern-eql-specializer s))))
    (let ((s (allocate-raw (find-class 'mop:eql-specializer))))
      (setf (e-object s) object (direct-methods s) nil)
      (push (make-weak-pointer s) *eql-specializers*)
      s)))

;;;; Stripping

(defun %weak-list (list)
  (let ((vector (make-weak-vector (length list)))
        (index 0))
    (dolist (item list vector)
      (setf (weak-vector-ref vector index) item)
      (setq index (+ index 1)))))

(defun %strong-list (vector)
  (let ((list '()))
    (dotimes (i (prim:%header-info vector) (nreverse list))
      (let ((item (weak-vector-ref vector i)))
        (when item
          (push item list))))))

(defun weaken-class-links ()
  "Until RESTORE-CLASS-LINKS, make the classes and EQL specializers hold their
direct methods, and the classes their direct subclasses, weakly, the FIND-CLASS
namespace hold each class only while its name lives, and the list of condition
types hold their names weakly, having emptied the dispatch caches, so that a full
collection meanwhile removes the generic functions, methods, classes, and
condition types that nothing else refers to. Return what holds the links
meanwhile."
  (flush-dispatch-caches)
  (forget-built-in-wrappers)
  (let ((specializers '())
        (classes (make-hash-table :test 'eq :weakness ':key))
        (conditions (%weak-list *condition-class-names*)))
    (map-classes (lambda (name class)
                   (setf (gethash name classes) class)
                   (push class specializers)))
    (dolist (ref *eql-specializers*)
      (let ((specializer (weak-pointer-value ref)))
        (when specializer
          (push specializer specializers))))
    (setq *classes* classes
          *condition-class-names* '())
    (cons conditions
          (mapcar (lambda (specializer)
                    (let* ((class-p (instance-of-p specializer 'class))
                           (holder (vector (make-weak-pointer specializer)
                                           (%weak-list (direct-methods specializer))
                                           (and class-p (%weak-list (c-subs specializer))))))
                      (setf (direct-methods specializer) '())
                      (when class-p
                        (setf (c-subs specializer) '()))
                      holder))
                  specializers))))

(defun restore-class-links (holders)
  "Make the links that WEAKEN-CLASS-LINKS weakened, with HOLDERS, which it
returned, strong again, without what died meanwhile, or the names of condition
types whose definitions stripping removed."
  (let ((weak *classes*))
    (reset-classes)
    (maphash (lambda (name class) (set-lookup-class name class)) weak))
  (setq *condition-class-names* (remove-if-not 'find-condition-class (%strong-list (car holders))))
  (dolist (holder (cdr holders))
    (let ((specializer (weak-pointer-value (svref holder 0))))
      (when specializer
        (setf (direct-methods specializer) (%strong-list (svref holder 1)))
        (when (svref holder 2)
          (setf (c-subs specializer) (%strong-list (svref holder 2)))))))
  ;; Forget the generic functions that died.
  (map-generics (lambda (gf) (declare (ignore gf)))))

(defun generics-needing-compiler ()
  "Return the live generic functions whose method combination may build an
effective method that only the compiler can lower, when an argument list that
the dispatch cache has not met calls one."
  (let ((generics '()))
    (map-generics (lambda (gf)
                    (unless (comb:lowers-without-compiler-p (g-combination gf))
                      (push gf generics))))
    generics))

(defun %map-documented-metaobjects (function)
  "Call FUNCTION once on every live class, slot definition, generic function,
method (including inline and detached methods), and method combination."
  (let ((seen (make-hash-table :test 'eq)))
    (labels ((visit (object)
               (when (and object (not (gethash object seen)))
                 (setf (gethash object seen) t)
                 (current-wrapper object)
                 (when (has-meta-documentation-p object)
                   (funcall function object))))
             (visit-class (class)
               (when (and class (not (gethash class seen)))
                 (setf (gethash class seen) t)
                 (current-wrapper class)
                 (when (has-meta-documentation-p class)
                   (funcall function class))
                 (when (instance-of-p class 'class)
                   (dolist (slot (c-direct-slots class))
                     (visit slot))
                   (let ((wrapper (c-wrapper class)))
                     (when wrapper
                       (dolist (slot (wrapper-slots wrapper))
                         (visit slot))))
                   (dolist (sub (c-subs class))
                     (visit-class sub))))))
      (map-classes (lambda (name class)
                     (declare (ignore name))
                     (visit-class class)))
      (map-generics (lambda (gf)
                      (visit gf)
                      (when (instance-of-p gf 'generic-function)
                        (dolist (method (g-methods gf))
                          (visit method))
                        (dolist (method (g-inline-methods gf))
                          (visit method))
                        (visit (g-combination gf)))))
      (map-documented-metaobjects #'visit))))

(defun clear-metaobject-documentation ()
  "Clear docstrings recorded on all live CLOS metaobjects and method combinations."
  (%map-documented-metaobjects (lambda (object)
                                 (setf (meta-documentation object) nil)))
  (clear-documented-metaobjects)
  (comb:clear-combination-documentation))

(defun call-with-materialized-metaobject-documentation (decode thunk restore)
  "Call THUNK with cold-section docstring offsets on CLOS metaobjects and method
combinations decoded by DECODE, restoring them afterward if RESTORE is true."
  (let ((saved '()))
    (unwind-protect
         (progn
           (%map-documented-metaobjects
            (lambda (object)
              (let ((doc (raw-meta-documentation object)))
                (when (integerp doc)
                  (when restore
                    (push (cons object doc) saved))
                  (setf (meta-documentation object) (funcall decode doc))))))
           (comb:call-with-materialized-combination-documentation decode thunk restore))
      (when restore
        (dolist (pair saved)
          (when (has-meta-documentation-p (car pair))
            (setf (meta-documentation (car pair)) (cdr pair))))))))

(defun %held-methods (gf)
  "Return ephemerons through which GF holds each of its methods only while GF and
each of the method's specializers live, where built-in classes and EQL
specializers of numbers or characters always count as live, and any other EQL
specializer depends on its object rather than the specializer metaobject
itself. Objects such as numbers and conses do not refer to their built-in
classes, and EQL matches numbers and characters by value rather than identity."
  (mapcar (lambda (method)
            (let ((held method))
              (dolist (specializer (m-specializers method))
                (cond ((instance-of-p specializer 'built-in-class))
                      ((instance-of-p specializer 'mop:eql-specializer)
                       (let ((object (e-object specializer)))
                         (unless (or (numberp object) (characterp object))
                           (setq held (make-ephemeron object held)))))
                      (t
                       (setq held (make-ephemeron specializer held)))))
              (make-ephemeron gf held)))
          (g-methods gf)))

(defun %eql-profile-p (gf)
  "True if GF's dispatch profile, which its discriminator holds, names EQL specializers."
  (some 'cdr (g-profile gf)))

(defun weaken-methods ()
  "Until RESTORE-METHODS, make each generic function hold each of its methods only
while the generic function and each of the method's specializers live (or, for
an EQL specializer, its object), other than built-in classes and EQL
specializers of numbers or characters, so that a full collection meanwhile
removes the methods specialized on classes or EQL specializer objects that
nothing else refers to, which no argument can be an instance of or match. Return
what holds the methods meanwhile, and the generic functions with their lists of
methods, which RESTORE-METHODS gives back. Until then, the generic functions
have no methods, and those whose dispatch named EQL specializers dispatch
without them."
  (let ((holders '())
        (generics '()))
    (map-generics (lambda (gf)
                    (push (vector (%weak-list (list gf)) (%weak-list (g-methods gf))
                                  (%held-methods gf))
                          holders)
                    (push (list gf (g-methods gf) (g-inline-methods gf) (%eql-profile-p gf))
                          generics)
                    (setf (g-methods gf) '()
                          (g-inline-methods gf) '())
                    (when (%eql-profile-p gf)
                      (setf (g-profile gf) '())
                      (mop:set-funcallable-instance-function gf (discriminator gf)))))
    (values holders generics)))

(defun restore-methods (holders generics)
  "Give back their methods to the generic functions of GENERICS, with HOLDERS,
which WEAKEN-METHODS returned: to each one that the collection reached, the
methods that it kept, and to the others, which the image leaves out and the
registry of generic functions forgets, all of them. Then recompute the dispatch
of those that lost methods or dispatched on EQL specializers."
  (let ((changed '())
        (unreached (make-hash-table :test 'eq)))
    (mapc (lambda (holder entry)
            (destructuring-bind (gf methods inline eql-profile-p) entry
              (cond ((weak-vector-ref (svref holder 0) 0)
                     (let ((kept (%strong-list (svref holder 1))))
                       (setf (g-methods gf) kept
                             (g-inline-methods gf)
                             (remove-if-not (lambda (method) (member method kept)) inline))
                       (unless (and (= (length kept) (length methods)) (not eql-profile-p))
                         (push gf changed))))
                    (t (setf (g-methods gf) methods
                             (g-inline-methods gf) inline
                             (gethash gf unreached) t)
                       (when eql-profile-p
                         (push gf changed))))))
          holders generics)
    (forget-generics (lambda (gf) (gethash gf unreached)))
    (mapc '%invalidate changed)))

(defun %key-name (param)
  (let ((var (if (consp param) (car param) param)))
    (if (consp var) (car var) (intern (symbol-name var) '#:keyword))))

(defun method-keys (ll)
  "Return the method's accepted keyword names and whether it declares &ALLOW-OTHER-KEYS."
  (values (mapcar '%key-name (section-parameters ll '&key)) (not (null (member '&allow-other-keys ll)))))

(defun %restp (ll)
  (or (member '&rest ll) (member '&key ll)))

(defun %congruent-p (gf-ll method-ll)
  (and (= (length (required-args gf-ll)) (length (required-args method-ll)))
       (= (length (section-parameters gf-ll '&optional)) (length (section-parameters method-ll '&optional)))
       (eq (not (%restp gf-ll)) (not (%restp method-ll)))
       (or (not (member '&key gf-ll)) (member '&allow-other-keys method-ll)
           (not (member '&key method-ll))
           (subsetp (method-keys gf-ll) (method-keys method-ll)))))

(defun %profile (gf &optional all-positions)
  (let ((profile nil))
    (dotimes (i (length (g-indices gf)) (nreverse profile))
      (let ((specialized nil) (eqls nil))
        (dolist (method (g-methods gf))
          (let ((spec (nth i (m-specializers method))))
            (unless (eq spec (find-class t)) (setf specialized t))
            (when (instance-of-p spec 'mop:eql-specializer) (pushnew spec eqls))))
        (when (or specialized all-positions) (push (cons i eqls) profile))))))

(defun %specificp (a b classes indices)
  (dolist (i indices nil)
    (let ((s (nth i (m-specializers a))) (u (nth i (m-specializers b))))
      (unless (eq s u)
        (return (cond ((instance-of-p s 'mop:eql-specializer) t)
                      ((instance-of-p u 'mop:eql-specializer) nil)
                      (t (member u (cdr (member s (c-cpl (nth i classes))))))))))))

(defun %ordered (gf methods classes)
  (stable-sort methods (lambda (a b) (%specificp a b classes (g-indices gf)))))

(defun %applicable-p (spec arg)
  (cond ((instance-of-p spec 'mop:eql-specializer) (eql (e-object spec) arg))
        (t (subclassp (class-of arg) spec))))

(defun applicable (gf args)
  "Return the applicable methods of GF, sorted by its argument precedence order."
  (%ordered gf
            (remove-if-not (lambda (m) (every #'%applicable-p (m-specializers m) args))
                           (copy-list (g-methods gf)))
            (mapcar 'class-of (subseq args 0 (length (g-indices gf))))))

(defun applicable-classes (gf classes)
  "Return ordered methods and true when CLASSES alone determine applicability."
  (let ((methods nil) (definite t))
    (dolist (m (g-methods gf))
      (let ((uncertain nil))
        (when (every (lambda (s c)
                       (cond ((instance-of-p s 'mop:eql-specializer)
                              (setf uncertain t)
                              (eq c (class-of (e-object s))))
                             (t (subclassp c s))))
                     (m-specializers m) classes)
          (when uncertain (setf definite nil))
          (push m methods))))
    (if definite (values (%ordered gf (nreverse methods) classes) t) (values nil nil))))

(defun initialize-method (method args)
  "Initialize the fixed fields of METHOD from canonical AMOP initargs."
  (set-method-function method (getf args ':function) (getf args ':contextual-function))
  (setf (m-specializers method) (getf args ':specializers)
        (m-qualifiers method) (getf args ':qualifiers)
        (m-lambda-list method) (getf args ':lambda-list)
        (m-gf method) nil (meta-documentation method) (getf args ':documentation))
  (when (instance-of-p method 'mop:standard-accessor-method)
    (setf (m-slot method) (getf args ':slot-definition)))
  method)

(defun %same-specializer-p (designator specializer)
  (or (eq designator specializer)
      (and (consp designator) (eq (car designator) 'eql)
           (consp (cdr designator)) (null (cddr designator))
           (instance-of-p specializer 'mop:eql-specializer)
           (eql (second designator) (e-object specializer)))))

(defun standard-find-method (gf qualifiers specializers errorp)
  "Find the method agreeing with QUALIFIERS and SPECIALIZERS."
  (unless (= (length specializers) (length (g-indices gf))) (error "Wrong specializer count."))
  (or (find-if (lambda (m) (and (equal qualifiers (m-qualifiers m))
                                (every #'%same-specializer-p specializers (m-specializers m))))
               (g-methods gf))
      (and errorp (error "No method for ~S with those qualifiers and specializers." (g-name gf)))))

(defun %slot-dispatch-position (name)
  (cond ((equal name '(setf mop:slot-value-using-class)) 1)
        ((member name '(mop:slot-value-using-class mop:slot-boundp-using-class
                        mop:slot-makunbound-using-class)) 0)
        (t nil)))

(defglobal *kernel-slot-methods* nil)

(defun %slot-method-change (gf method adding)
  (let ((pos (%slot-dispatch-position (g-name gf))))
    (when pos
      (cond (*booting* (push method *kernel-slot-methods*))
            (t (let* ((kernel (member method *kernel-slot-methods*))
                      (spec (if kernel (find-class t) (nth pos (m-specializers method)))))
                 ;; A removed default method also forbids the fast path.
                 (cond ((if kernel (not adding) adding) (push spec classes:*slot-overrides*))
                       (t (setf classes:*slot-overrides*
                                (remove spec classes:*slot-overrides* :count 1))))
                 (classes:refresh-slot-flags)))))))

(defglobal *dispatch-overrides* nil)
(defglobal *fast-meta-methods* nil)
(defglobal *fast-meta-names*
  '(compute-applicable-methods mop:compute-applicable-methods-using-classes
    mop:compute-effective-method mop:compute-effective-method-function))

(defun %dispatch-method-change (gf method adding)
  (when (member (g-name gf) *fast-meta-names*)
    (cond (*booting* (push method *fast-meta-methods*))
          (t (let* ((kernel (member method *fast-meta-methods*))
                    (spec (if kernel (find-class t) (car (m-specializers method)))))
               (cond ((if kernel (not adding) adding) (push spec *dispatch-overrides*))
                     (t (setf *dispatch-overrides* (remove spec *dispatch-overrides* :count 1)))))))))

(defun %standard-protocol-p (gf)
  (and (eq (class-of gf) (find-class 'standard-generic-function))
       (notany (lambda (s) (%applicable-p s gf)) *dispatch-overrides*)))

(defun %kernel-call (gf &rest classes)
  "Return true if calls of GF with instances of CLASSES call just an original kernel
method and :AFTER methods, these in the order to call, and all the methods."
  ;; APPLICABLE-CLASSES returns no methods if an EQL match is uncertain.
  (let ((entry (assoc gf *constructor-generics*)))
    (when (and entry (eq (second entry) (callable-function gf))
               (%standard-protocol-p gf)
               (eq (mc-name (g-combination gf)) 'standard))
      (let* ((methods (applicable-classes gf classes))
             (afters (remove-if-not (lambda (m) (equal (m-qualifiers m) '(:after))) methods))
             (others (set-difference methods afters)))
        (when (and others (null (rest others)) (member (first others) (cdddr entry)))
          (values t (reverse afters) methods))))))

(defun %kernel-call-p (gf &rest classes)
  (multiple-value-bind (kernelp afters) (apply #'%kernel-call gf classes)
    (and kernelp (null afters))))

(defun standard-make-instance-p (class)
  "True if MAKE-INSTANCE of CLASS or its name calls only the original kernel methods."
  (let ((meta (class-of class)))
    (and (eq meta *standard-class*)
         (%kernel-call-p #'make-instance (find-class 'symbol))
         (%kernel-call-p #'make-instance meta))))

(defun standard-construction-p (class)
  "Return :DIRECT if constructing CLASS by name calls only the original kernel methods
and :AFTER methods of INITIALIZE-INSTANCE and SHARED-INITIALIZE, with the :AFTER
methods and all methods of both, as %KERNEL-CALL returns them. Return :GENERAL if these
two have other methods, or NIL if other functions do."
  (let ((meta (class-of class)))
    (when (and (standard-make-instance-p class)
               (c-fast-slots meta)
               (%kernel-call-p #'mop:class-prototype meta)
               (%kernel-call-p #'allocate-instance meta))
      (multiple-value-bind (kernelp afters methods) (%kernel-call #'initialize-instance class)
        (multiple-value-bind (shared-kernel-p shared-afters shared-methods)
            (%kernel-call #'shared-initialize class (find-class 'symbol))
          (if (and kernelp shared-kernel-p)
              (values ':direct afters methods shared-afters shared-methods)
              ':general))))))

(defun %begin-invalidation (gf)
  "Stamp GF's cache cell and clear G-CACHE before changing its methods or interface."
  (let ((epoch (next-dispatch-epoch))
        (cell (g-cache gf)))
    (when cell
      (setf (car cell) epoch))
    (setf (g-cache gf) nil)
    (prim:%primitive 'memory-barrier)))

(defun %invalidate (gf &optional all-positions)
  ;; Stamp any remaining cell, recompute GF's profile, and install a fresh
  ;; discriminating function. Leave G-CACHE NIL if installation does not finish,
  ;; so the next %MISS completes invalidation under *CLOS-LOCK*.
  (let ((old-cell (g-cache gf))
        (profile (%profile gf all-positions))
        (epoch (next-dispatch-epoch))
        (installed nil))
    (when old-cell
      (setf (car old-cell) epoch))
    (setf (g-profile gf) profile
          (g-cache gf) nil)
    (prim:%primitive 'memory-barrier)
    (when (or (eq (g-name gf) 'mop:compute-discriminating-function)
              (member (g-name gf) *fast-meta-names*))
      (flush-dispatch-caches))
    (when (member (g-name gf) '(allocate-instance initialize-instance shared-initialize))
      (next-initarg-epoch))
    (when (assoc gf *constructor-generics*)
      (flush-constructor-caches))
    (unwind-protect
         (let ((fn (if *booting* (discriminator gf) (mop:compute-discriminating-function gf))))
           (unless (g-cache gf)
             (setf (g-cache gf) (list (next-dispatch-epoch))))
           (mop:set-funcallable-instance-function gf fn)
           (setq installed t))
      (unless installed
        (let ((cell (g-cache gf)))
          (when cell
            (setf (car cell) (next-dispatch-epoch))))
        (setf (g-cache gf) nil)))
    (when (and (not *booting*) (eq (g-name gf) 'mop:compute-discriminating-function))
      (map-generics (lambda (other)
                      (unless (eq gf other)
                        (mop:set-funcallable-instance-function
                         other (mop:compute-discriminating-function other))))))))

(defun standard-remove (gf method)
  "Remove METHOD from GF and invalidate derived dispatch state."
  (let ((replacing (eq method *replacing*))
        (removed nil))
    (with-clos-lock
      (when (eq (m-gf method) gf)
        (setq removed t)
        (cond (replacing
               (setf (m-gf method) nil))
              (t
               (%begin-invalidation gf)
               (setf (g-methods gf) (remove method (g-methods gf))
                     (m-gf method) nil)))
        (dolist (s (m-specializers method))
          (cond (*booting* (setf (direct-methods s) (remove method (direct-methods s))))
                (t (mop:remove-direct-method s method))))
        (unless replacing
          (%slot-method-change gf method nil)
          (%dispatch-method-change gf method nil)
          (%invalidate gf))))
    (when (and removed (not replacing))
      (notify-dependents gf (list 'remove-method method)))
    gf))

(defun standard-add (gf method)
  "Add METHOD to GF, replacing an agreeing method and invalidating the cache."
  (when (and (m-gf method) (not (eq (m-gf method) gf)))
    (error "Method already has a generic function."))
  (unless (%congruent-p (g-lambda-list gf) (m-lambda-list method))
    (error "Incongruent method lambda list ~S for ~S." (m-lambda-list method) (g-name gf)))
  (let ((problem nil)
        (replaced nil)
        (added nil))
    (with-clos-lock
      (cond ((and (m-gf method) (not (eq (m-gf method) gf)))
             (setq problem ':already-attached))
            ((not (%congruent-p (g-lambda-list gf) (m-lambda-list method)))
             (setq problem (list ':incongruent (m-lambda-list method) (g-name gf))))
            (t
             (let ((old (standard-find-method gf (m-qualifiers method) (m-specializers method) nil)))
               (unless (eq old method)
                 (setq added t)
                 (when old
                   (setq replaced old)
                   (let ((*replacing* old))
                     (cond (*booting* (standard-remove gf old))
                           (t (remove-method gf old)))))
                 (%begin-invalidation gf)
                 (%slot-method-change gf method t)
                 (%dispatch-method-change gf method t)
                 (when old
                   (%slot-method-change gf old nil)
                   (%dispatch-method-change gf old nil))
                 (setf (m-gf method) gf
                       (g-methods gf) (cons method (if old (remove old (g-methods gf)) (g-methods gf))))
                 (dolist (s (m-specializers method))
                   (cond (*booting* (pushnew method (direct-methods s)))
                         (t (mop:add-direct-method s method))))
                 (%invalidate gf))))))
    (when problem
      (ecase (if (consp problem) (car problem) problem)
        ((:already-attached) (error "Method already has a generic function."))
        ((:incongruent)
         (error "Incongruent method lambda list ~S for ~S." (second problem) (third problem)))))
    (when replaced
      (notify-dependents gf (list 'remove-method replaced)))
    (when added
      (notify-dependents gf (list 'add-method method)))
    gf))

(defun initialize-generic (gf args newp)
  "Initialize the standard GF slots, validate its interface, and install its discriminator."
  (let* ((mc (getf args ':method-combination))
         (method-class (and (getf args ':method-class) (class-for (getf args ':method-class))))
         (pre-combination (and mc (not (instance-kind mc)) *booting*
                               (comb:combination-for gf (car mc) (cdr mc))))
         (bad-order nil)
         (incongruent nil))
    (when (and mc (not (instance-kind mc)) (not *booting*) (not (eq (car mc) 'standard)))
      ;; Fail outside *CLOS-LOCK* on an unknown method combination for standard GFs.
      (when (eq (class-of gf) (find-class 'standard-generic-function))
        (setq pre-combination (mop:find-method-combination gf (car mc) (cdr mc)))))
    (with-clos-lock
      (when newp
        (dotimes (i 12) (setf (mop:standard-instance-access gf i) nil))
        (record-generic gf))
      (let* ((name (getf args ':name (g-name gf)))
             (ll (getf args ':lambda-list (g-lambda-list gf)))
             (required (required-args ll))
             (order (getf args ':argument-precedence-order
                          (if (and (not newp) (equal ll (g-lambda-list gf))) (g-order gf) required))))
        (cond ((not (and (= (length order) (length required)) (subsetp required order)))
               (setq bad-order (list order name)))
              ((some (lambda (m) (not (%congruent-p ll (m-lambda-list m)))) (g-methods gf))
               (setq incongruent ll))
              (t
               (let ((resolved-method-class
                       (or method-class (class-for (or (g-method-class gf) 'standard-method))))
                     (combination
                       (cond ((and mc (instance-kind mc)) mc)
                             (pre-combination pre-combination)
                             ((or mc (not (g-combination gf)))
                              (funcall (if *booting* #'comb:combination-for #'mop:find-method-combination)
                                       gf (if mc (car mc) 'standard) (cdr mc)))
                             (t (g-combination gf)))))
                 (unless newp
                   (%begin-invalidation gf))
                 (setf (g-name gf) name (g-lambda-list gf) ll (g-order gf) order
                       (meta-documentation gf) (getf args ':documentation (meta-documentation gf))
                       (g-indices gf) (mapcar (lambda (var) (position var required)) order)
                       (g-method-class gf) resolved-method-class
                       (g-declarations gf) (getf args ':declarations (g-declarations gf))
                       (g-combination gf) combination)
                 (%invalidate gf))))))
    (when bad-order
      (clos-program-error "Invalid argument precedence order ~S for ~S."
                          (first bad-order) (second bad-order)))
    (when incongruent
      (error "Existing methods are incongruent with ~S." incongruent))
    (unless newp (notify-dependents gf args))
    gf))

(defun %precheck-generic-args (name existing class args)
  (when (getf args ':method-class)
    (class-for (getf args ':method-class)))
  (unless (eq (getf args ':argument-precedence-order *unbound*) *unbound*)
    (let* ((ll (getf args ':lambda-list (and existing (g-lambda-list existing))))
           (required (required-args ll))
           (order (getf args ':argument-precedence-order)))
      (unless (and (= (length order) (length required)) (subsetp required order))
        (clos-program-error "Invalid argument precedence order ~S for ~S." order name))))
  (let ((mc (getf args ':method-combination)))
    (when (and mc (not (instance-kind mc)) (not *booting*) (not (eq (car mc) 'standard))
               (eq class (find-class 'standard-generic-function)))
      (mop:find-method-combination (or existing (mop:class-prototype class)) (car mc) (cdr mc)))))

(defun standard-ensure-generic (existing name args)
  "Create or reconfigure the funcallable generic function named NAME."
  (when (and existing (null args)) (return-from standard-ensure-generic existing))
  (let* ((recheck (and (null existing) name (eq name *ensuring-absent-name*)))
         (*ensuring-absent-name* nil)
         (class (class-for (getf args ':generic-function-class
                                 (if existing (class-of existing) 'standard-generic-function))))
         (copied (list* ':name name (copy-list args))))
    (remf copied ':generic-function-class)
    (remf copied ':environment)
    (%precheck-generic-args name existing class copied)
    (when (and existing (not (eq class (class-of existing))))
      (with-clos-lock (change-class existing class)))
    (cond (*booting*
           (with-clos-lock
             (let ((gf (or existing (allocate-raw class))))
               (initialize-generic gf copied (null existing))
               (pushnew gf *boot-generics*)
               (when name
                 (setf (fdefinition name) gf))
               gf)))
          (existing
           (apply #'reinitialize-instance existing copied)
           (when name
             (with-clos-lock
               (setf (fdefinition name) existing)))
           existing)
          (t
           (let ((raced nil)
                 (created nil))
             (with-clos-lock
               (let ((found (and recheck name (fboundp name) (fdefinition name))))
                 (cond ((and found (instance-of-p found 'generic-function))
                        (setq raced found))
                       (t
                        (setq created (apply #'make-instance class copied))
                        (when name
                          (setf (fdefinition name) created))))))
             (cond (raced (standard-ensure-generic raced name args))
                   (t created)))))))

(defun %implicit-lambda-list (ll)
  (append (required-args ll)
          (let ((opts (section-parameters ll '&optional)))
            (and opts (cons '&optional (mapcar (lambda (p) (if (consp p) (car p) p)) opts))))
          (cond ((member '&key ll) '(&key))
                ((member '&rest ll) (list '&rest (second (member '&rest ll)))))))

(defun %adapt-direct (direct ll)
  ;; The contextual entry is used for calls through the MOP and for
  ;; arbitrary method combinations. Preserve the actual current method,
  ;; even if it is not the first method in CONTEXT.
  (let ((req (length (required-args ll))))
    (cond ((= req (length ll))
           (ecase req
             ((1) (lambda (args next self context)
                    (funcall direct (car args) next self context)))
             ((2) (lambda (args next self context)
                    (funcall direct (car args) (cadr args) next self context)))
             ((3) (lambda (args next self context)
                    (funcall direct (car args) (cadr args) (third args) next self context)))
             ((4) (lambda (args next self context)
                    (let ((more (cddr args)))
                      (funcall direct (car args) (cadr args) (car more) (cadr more) next self context))))
             ((5) (lambda (args next self context)
                    (let ((more (cddr args)))
                      (funcall direct (car args) (cadr args) (car more) (cadr more) (caddr more)
                               next self context))))))
          (t
           (ecase req
             ((1) (lambda (args next self context)
                    (apply direct (car args) next self context (cdr args))))
             ((2) (lambda (args next self context)
                    (apply direct (car args) (cadr args) next self context (cddr args))))
             ((3) (lambda (args next self context)
                    (apply direct (car args) (cadr args) (third args) next self context (cdddr args)))))))))

(defun install-method-entry (gf class ll specializers entry &optional qualifiers extra)
  "Add ENTRY to GF, using raw method allocation until MAKE-INSTANCE can dispatch."
  (let* ((method nil)
         (contextual (getf extra ':contextual-function))
         (direct (and (eq contextual ':direct) entry))
         (entry (if direct (%adapt-direct direct ll) entry))
         (function (if contextual (lambda (args next) (call-method-function entry method args next)) entry))
         (args (list* ':qualifiers qualifiers ':specializers specializers
                      ':lambda-list ll ':function function (copy-list extra))))
    (remf args ':contextual-function)
    (setf method (cond (*booting* (initialize-method (allocate-raw class) args))
                       (t (apply #'make-instance class args))))
    ;; An initializing method may have replaced or wrapped the public :FUNCTION.
    (when (and contextual (eq (m-code method) function))
      (setf (m-code method) (cons entry (if direct (cons function direct) function))))
    (cond (*booting* (standard-add gf method))
          (t (add-method gf method)))
    method))

(defun install-method (name qualifiers specializers ll fn &rest extra)
  "Install a compiled method function, creating its generic function if necessary."
  (when (and (fboundp name) (not (instance-of-p (fdefinition name) 'generic-function)))
    (ensure-generic-function name))
  (let ((gf (with-clos-lock
              (cond ((fboundp name) (ensure-generic-function name))
                    (t (ensure-generic-function name :lambda-list (%implicit-lambda-list ll)))))))
    (install-method-entry gf (g-method-class gf) ll specializers fn qualifiers extra)))

(defun mop:ensure-method (gf expression &key (method-class (mop:generic-function-method-class gf))
                                            qualifiers (lambda-list (second expression))
                                            (specializers (make-list (length (required-args lambda-list))
                                                                     :initial-element (find-class t))))
  "Compile EXPRESSION with GF's method protocol, add the method, and return it."
  (let ((class (class-for method-class)))
    (multiple-value-bind (form initargs)
        (mop:make-method-lambda gf (mop:class-prototype class) expression nil)
      (install-method-entry gf class lambda-list specializers (compile nil form) qualifiers initargs))))

(defun define-generic (name initargs create &optional source-file source-position)
  "Remove old inline methods before checking lambda-list congruence; keep free-standing methods."
  (let ((old-inline nil))
    (when (and (fboundp name) (instance-of-p (fdefinition name) 'generic-function))
      (let* ((old (fdefinition name))
             (has-ll (not (eq (getf initargs ':lambda-list *unbound*) *unbound*)))
             (ll (getf initargs ':lambda-list)))
        (setq old-inline (with-clos-lock (copy-list (g-inline-methods old))))
        (dolist (m old-inline)
          (when (and (eq (m-gf m) old) has-ll (not (%congruent-p ll (m-lambda-list m))))
            (remove-method old m)))))
    (let* ((gf (apply #'ensure-generic-function name initargs))
           (new-inline (funcall create)))
      (dolist (m old-inline)
        (when (and (eq (m-gf m) gf) (not (member m new-inline)))
          (remove-method gf m)))
      (with-clos-lock
        (setf (g-inline-methods gf)
              (remove-if-not (lambda (m) (eq (m-gf m) gf))
                             (union new-inline (g-inline-methods gf)))))
      (prim:%set-object-source gf source-file source-position)
      gf)))

;;; A generic function's cache cell, shared with its discriminator, holds NIL,
;;; one entry (keys . target), or an open-addressed vector of entries.
;;; A target is a function of the argument list or, for fixed discriminators
;;; only, (direct-entry . context). The keys follow the profile's positions.

(declaim (inline %key))
(defun %key (arg eqls)
  "Return ARG's cache key at a position with EQLS: its EQL specializer or its wrapper."
  (dolist (s eqls (let ((wrapper (wrapper-of arg)))
                    ;; A hit needs only a wrapper that is current: caches are
                    ;; cleared whenever a class stops being finalized.
                    (if (and wrapper (not (wrapper-successor wrapper))) wrapper (current-wrapper arg))))
    (when (eql arg (e-object s)) (return s))))

(defun %keys (profile args)
  ;; The keys of a miss, which also finalizes the classes of the arguments.
  (mapcar (lambda (desc)
            (let* ((arg (nth (car desc) args)) (key (%key arg (cdr desc))))
              (if (wrapper-p key) (current-wrapper arg) key)))
          profile))

(defconstant +max-cache-size+ 1024)

(declaim (inline %key-hash))
(defun %key-hash (key)
  (cond ((wrapper-p key) (wrapper-hash key))
        ((null key) 0)
        (t (logand #xFFFFFF (sxhash (e-object key))))))

(declaim (inline %hash))
(defun %hash (k1 k2 rest)
  (let ((hash (logxor (%key-hash k1) (* 7 (%key-hash k2)))))
    (dolist (key rest hash)
      (setf hash (logand #xFFFFFF (logxor (* 7 hash) (%key-hash key)))))))

(declaim (inline %match-p))
(defun %match-p (entry k1 k2 rest)
  (let ((keys (car entry)))
    (and (eq (car keys) k1) (eq (cadr keys) k2) (or (null rest) (equal (cddr keys) rest)))))

(defun %probe (cache k1 k2 rest)
  ;; The effective method function of the entry of CACHE, a vector, for the keys.
  (let* ((mask (1- (prim:%header-info cache)))
         (start (logand mask (%hash k1 k2 rest)))
         (entry (svref cache start)))
    (cond ((null entry) nil)
          ((null rest)
           (let ((keys (car entry)))
             (cond ((and (eq (car keys) k1) (eq (cadr keys) k2)) (cdr entry))
                   (t (let ((i start))
                        (loop
                          (setq i (logand mask (1+ i)))
                          (when (= i start) (return nil))
                          (setq entry (svref cache i))
                          (cond ((null entry) (return nil))
                                (t (let ((keys (car entry)))
                                     (when (and (eq (car keys) k1) (eq (cadr keys) k2))
                                       (return (cdr entry))))))))))))
          ((%match-p entry k1 k2 rest) (cdr entry))
          (t (let ((i start))
               (loop
                 (setq i (logand mask (1+ i)))
                 (when (= i start) (return nil))
                 (setq entry (svref cache i))
                 (cond ((null entry) (return nil))
                       ((%match-p entry k1 k2 rest) (return (cdr entry))))))))))

(defun %place (cache entry)
  (let* ((mask (1- (length cache))) (keys (car entry))
         (i (%hash (first keys) (second keys) (cddr keys))))
    (dotimes (n (1+ mask))
      (unless (svref cache (setf i (logand mask i)))
        (return (setf (svref cache i) entry)))
      (incf i))))

(defun %record (gf cell expected-epoch keys function)
  "Publish FUNCTION as GF's cached effective method for KEYS into CELL via
compare-and-swap, aborting if CELL or EXPECTED-EPOCH has been invalidated.
Return FUNCTION."
  (loop
    (unless (and (eq cell (g-cache gf))
                 (eql *dispatch-epoch* expected-epoch))
      (return function))
    (let ((cache (published (car cell))))
      (when (and (integerp cache) (> cache expected-epoch))
        (return function))
      (let* ((existing (cond ((consp cache) (list cache))
                             ((simple-vector-p cache) (coerce (remove nil cache) 'list))
                             (t nil)))
             (entries (cons (cons keys function)
                            (remove keys existing :key #'car :test #'equal)))
             ;; At most half full, except at the size limit, where entries that find
             ;; no bucket are dropped: the newest comes first and always stays.
             (new (cond ((cdr entries)
                         (let ((size (min +max-cache-size+
                                          (ash 1 (integer-length (1- (* 2 (length entries))))))))
                           (let ((table (make-array size :initial-element nil)))
                             (dolist (entry entries table) (%place table entry)))))
                        (t (car entries)))))
        (unless (and (eq cell (g-cache gf))
                     (eql *dispatch-epoch* expected-epoch))
          (return function))
        (when (eq (cas-car cell cache new) cache)
          (return function))))))

(defun %rest-keyword-error (name keys)
  (restart-case
      (error 'simple-program-error
             :format-control "Invalid keyword~A ~S to ~S.~%  ~
                              &KEY on the generic function or any method enables keyword checking.~%  ~
                              &REST alone adds no keyword names. To forward arbitrary keywords,~%  ~
                              use &REST OPTIONS &KEY &ALLOW-OTHER-KEYS."
             :format-arguments (list (if (cdr keys) "s" "")
                                     (if (cdr keys) keys (car keys)) name))
    (accept-keywords ()
      :report "Pass the original arguments unchanged for this call only.")))

(defun %check-keys (name plist keys rest-only-p)
  (do ((tail plist (cddr tail)))
      ((null tail))
    (unless (cdr tail)
      (error 'simple-program-error :format-control "Odd keyword arguments to ~S."
             :format-arguments (list name)))
    (unless (symbolp (car tail))
      (error 'simple-program-error :format-control "Invalid keyword ~S to ~S."
             :format-arguments (list (car tail) name))))
  (unless (or (eq keys t) (getf plist ':allow-other-keys))
    (do ((tail plist (cddr tail))
         (unknown '()))
        ((null tail)
         (when unknown (%rest-keyword-error name (nreverse unknown))))
      (let ((key (car tail)))
        (cond ((or (eq key ':allow-other-keys) (member key keys)))
              (rest-only-p (pushnew key unknown))
              (t (error 'simple-program-error :format-control "Invalid keyword ~S to ~S."
                        :format-arguments (list key name))))))))

(defun %rest-only-method-p (method)
  (let ((ll (m-lambda-list method)))
    (and (member '&rest ll) (not (member '&key ll)))))

(defun %allowed-keys (gf methods)
  (let ((ll (g-lambda-list gf)))
    (cond ((or (member '&allow-other-keys ll)
               (some (lambda (m) (member '&allow-other-keys (m-lambda-list m))) methods))
           t)
          (t (remove-duplicates
              (append (method-keys ll)
                      (mapcan (lambda (m) (method-keys (m-lambda-list m))) methods)
                      (list ':allow-other-keys))
              :test #'eq :from-end t)))))

(defun %checks-keys-p (gf)
  "True if GF, or a method of it, has keyword parameters."
  (let ((ll (g-lambda-list gf)))
    (and (%restp ll)
         (or (member '&key ll)
             (some (lambda (m) (member '&key (m-lambda-list m))) (g-methods gf)))
         t)))

(defun %keyword-checker (gf methods fn)
  (let ((ll (g-lambda-list gf)))
    (cond ((not (%checks-keys-p gf)) fn)
          (t
           (let ((start (+ (length (g-indices gf)) (length (section-parameters ll '&optional))))
                 (keys (%allowed-keys gf methods))
                 (rest-only-p (every #'%rest-only-method-p methods)))
             (lambda (args)
               (%check-keys (g-name gf) (nthcdr start args) keys rest-only-p)
               (funcall fn args)))))))

(defvar *building-context* nil
  "The fixed method list for a discriminating function building an effective method.")

(defun effective-method-function (gf form options)
  "Return a function of GF's ordinary arguments, rather than the internal argument list."
  (let ((fn (comb:effective-function form gf options))
        (context (and (eq gf (car *building-context*)) *building-context*)))
    (lambda (&rest args)
      (funcall fn args (or context (cons gf (compute-applicable-methods gf args)))))))

(defun %custom-effective (gf form options context)
  (let* ((*building-context* context)
         (function (mop:compute-effective-method-function gf form options)))
    (lambda (args) (apply function args))))

(defun %effective (gf methods ground)
  (cond ((null methods) (lambda (args) (apply #'no-applicable-method gf args)))
        (t
         (multiple-value-bind (form options)
             (funcall (if ground #'comb:effective-form #'mop:compute-effective-method)
                      gf (g-combination gf) methods)
           (let ((context (cons gf methods)))
             (%keyword-checker gf methods
               (if ground
                   (comb:cached-effective-function form gf options context)
                   (%custom-effective gf form options context))))))))

(defun %standard-reader-entry (object next self context)
  (declare (ignore next context))
  (slot-value object (s-name (m-slot self))))

(defun %standard-writer-entry (value object next self context)
  (declare (ignore next context))
  (setf (slot-value object (s-name (m-slot self))) value))

(defun %accessor-slot-location (method object wrapper writer)
  (when (and (eq (direct-entry method)
                 (if writer #'%standard-writer-entry #'%standard-reader-entry))
             (instance-kind object)
             (wrapper-p wrapper)
             (null (wrapper-successor wrapper)))
    (let ((class (wrapper-class wrapper)))
      (when (c-fast-slots (class-of class))
        (let* ((direct-slot (m-slot method))
               (slot (and direct-slot
                          (find (s-name direct-slot) (wrapper-slots wrapper) :key #'s-name)))
               (loc (and slot (eq (s-allocation slot) ':instance) (s-location slot))))
          (when (and (prim:%typep loc ':fixnum) (<= 0 loc) (< loc (wrapper-size wrapper)))
            loc))))))

(defun %direct-target (gf methods args keys mode)
  ;; Only the standard combination of primary methods takes the rest of
  ;; METHODS as its next methods. Keep that context even after invalidation.
  (when (and mode methods (eq (mc-name (g-combination gf)) 'standard))
    (let* ((primary (car methods))
           (tailp (eq mode ':tail))
           (entry (if (some #'m-qualifiers methods)
                      (comb:direct-combination gf methods (length (g-indices gf)) tailp)
                      (direct-entry primary))))
      (cond ((null entry) nil)
            ;; The keys to accept, or NIL if there are none to check.
            (tailp
             (let ((checkp (%checks-keys-p gf)))
               (unless (and checkp (section-parameters (g-lambda-list gf) '&optional))
                 (list* entry (and checkp (%allowed-keys gf methods)) gf methods))))
            ((some #'m-qualifiers methods) (list* entry gf methods))
            (t
             (case mode
               ((:reader)
                (or (%accessor-slot-location primary (car args) (car keys) nil)
                    (list* entry gf methods)))
               ((:writer)
                (or (%accessor-slot-location primary (cadr args) (car keys) t)
                    (list* entry gf methods)))
               (otherwise
                (list* entry gf methods))))))))

(defun %unbound-slot-hit (gf object)
  (let ((args (list object)))
    (funcall (%effective gf (applicable gf args) (%standard-protocol-p gf)) args)))

(defun %miss (gf args &optional fixed-cell mode)
  ;; Ground the recursive link, and the exact standard protocol when no
  ;; overrides apply. Only a customized generic pays for meta-dispatch.
  (let* ((recursive (member gf *computing*))
         (*computing* (cons gf *computing*)))
    ;; Migrate all obsolete instances on specialized positions BEFORE deciding
    ;; whether the standard protocol applies or snapshotting keys/cell/epoch:
    ;; UPDATE-INSTANCE-FOR-REDEFINED-CLASS can change another argument's class,
    ;; add methods to GF, or install a MOP dispatch override.
    (unless recursive
      (loop
        (let ((profile (g-profile gf)))
          (dolist (desc profile)
            (%key (nth (car desc) args) (cdr desc)))
          (when (eq profile (g-profile gf))
            (return))))
      (unless (or *booting* (g-cache gf))
        (with-clos-lock
          (unless (g-cache gf)
            (%invalidate gf)))))
    (let* ((epoch *dispatch-epoch*)
           (ground (or *booting* recursive (%standard-protocol-p gf)))
           (profile (g-profile gf))
           (keys (unless recursive (%keys profile args)))
           (cell (g-cache gf)))
      (multiple-value-bind (methods cacheable)
          (cond (ground (values (applicable gf args) (not recursive)))
                (t (multiple-value-bind (methods certain)
                       (mop:compute-applicable-methods-using-classes
                        gf (mapcar 'class-of (subseq args 0 (length (g-indices gf)))))
                     (if certain (values methods t) (values (compute-applicable-methods gf args) nil)))))
        (let ((fn (%effective gf methods ground)))
          (when (and cacheable
                     cell
                     (eq cell (g-cache gf))
                     (eq profile (g-profile gf))
                     (eql epoch *dispatch-epoch*)
                     (every (lambda (desc key)
                              (eq key (%key (nth (car desc) args) (cdr desc))))
                            profile keys))
            ;; A custom class-based protocol can inspect even positions whose methods all specialize on T.
            (cond ((and (not ground) (< (length (g-profile gf)) (length (g-indices gf))))
                   (with-clos-lock
                     (let ((fresh (eql epoch *dispatch-epoch*)))
                       (when (< (length (g-profile gf)) (length (g-indices gf)))
                         (%invalidate gf t))
                       (let ((new-cell (g-cache gf))
                             (new-epoch *dispatch-epoch*)
                             (new-keys (%keys (g-profile gf) args)))
                         (when (and fresh new-cell)
                           (%record gf new-cell new-epoch new-keys fn))))))
                  ((or (null fixed-cell) (eq fixed-cell cell))
                   (%record gf cell epoch keys
                            (or (and ground fixed-cell
                                     (%direct-target gf methods args keys (or mode ':direct)))
                                fn)))))
          fn)))))

(declaim (inline %arg))
(defun %arg (position args)
  (case position (0 (car args)) (1 (cadr args)) (otherwise (nth position args))))

(declaim (inline %unspecialized-hit %single-key-hit %two-key-hit))
(defun %unspecialized-hit (cell)
  (let ((cache (published (car cell))))
    (and (consp cache) (cdr cache))))

(defun %single-key-hit (key cache)
  (cond ((consp cache) (and (eq key (caar cache)) (cdr cache)))
        ((simple-vector-p cache) (%probe-single-key cache key))))

(defun %two-key-hit (k1 k2 cache)
  (cond ((consp cache)
         (let ((keys (car cache)))
           (and (eq (car keys) k1) (eq (cadr keys) k2) (cdr cache))))
        ((simple-vector-p cache) (%probe cache k1 k2 nil))))

(defun %fixed-lookup-1 (gf cell arg)
  ;; Slow-path lookup for fixed 1-key discriminators when CLOS-LOOKUP-1
  ;; cannot read a current native wrapper (array headers, conditions,
  ;; obsolete instances, uncached built-ins).
  (let ((key (%key arg nil)))
    (when (eq cell (g-cache gf))
      (%single-key-hit key (published (car cell))))))

(defun %fixed-lookup-2 (gf cell a1 a2)
  ;; Slow-path lookup for fixed 2-key discriminators. Revalidate A1 after A2
  ;; in case migrating A2 changed A1's class via UPDATE-INSTANCE-FOR-REDEFINED-CLASS.
  (let ((k1 (%key a1 nil))
        (k2 (%key a2 nil)))
    (when (and (eq k1 (%key a1 nil))
               (eq cell (g-cache gf)))
      (%two-key-hit k1 k2 (published (car cell))))))

(defun %probe-single-key (cache key)
  ;; With only one key, %HASH is just %KEY-HASH. The cache can be full.
  (let* ((mask (1- (prim:%header-info cache)))
         (start (logand mask (%key-hash key)))
         (entry (svref cache start)))
    (cond ((null entry) nil)
          ((eq key (caar entry)) (cdr entry))
          (t (let ((i start))
               (loop
                 (setq i (logand mask (1+ i)))
                 (when (= i start) (return nil))
                 (setq entry (svref cache i))
                 (cond ((null entry) (return nil))
                       ((eq key (caar entry)) (return (cdr entry))))))))))

(defun %dispatch (gf profile cell args)
  ;; Compute each key once, revalidate earlier keys if multiple arguments were
  ;; migrated, find the effective method, and tail-call it.
  (let* ((d1 (car profile)) (d2 (cadr profile))
         (k1 (and d1 (%key (%arg (car d1) args) (cdr d1))))
         (k2 (and d2 (%key (%arg (car d2) args) (cdr d2))))
         (rest (and (cddr profile)
                    (mapcar (lambda (desc) (%key (nth (car desc) args) (cdr desc))) (cddr profile))))
         (stable (or (null d2)
                     (and (eq k1 (%key (%arg (car d1) args) (cdr d1)))
                          (or (null rest)
                              (and (eq k2 (%key (%arg (car d2) args) (cdr d2)))
                                   (every (lambda (desc key)
                                            (eq key (%key (nth (car desc) args) (cdr desc))))
                                          (cddr profile) rest))))))
         (cache (and stable (eq cell (g-cache gf)) (published (car cell)))))
    (funcall (or (cond ((consp cache)
                        (and (%match-p cache k1 k2 rest) (cdr cache)))
                       ((simple-vector-p cache)
                        (%probe cache k1 k2 rest)))
                 (%miss gf args))
             args)))

(declaim (inline %dispatch-or-hit))
(defun %dispatch-or-hit (gf profile cell args)
  ;; Without specialized positions the sole possible entry is (NIL . function).
  ;; Read the cell on every call: a method change can empty it.
  (if profile
      (%dispatch gf profile cell args)
      (funcall (or (and (eq cell (g-cache gf)) (%unspecialized-hit cell))
                   (%miss gf args))
               args)))

(defun %fixed-discriminator (gf min profile cell)
  "Pass ordinary arguments on a direct hit, or read/write a cached instance
slot location directly for standard reader and writer effective methods."
  (let ((pos (caar profile)))
    (macrolet ((fixed-none (parameters)
                 `(lambda ,parameters
                    (let ((hit (and (eq cell (g-cache gf)) (%unspecialized-hit cell))))
                      (cond ((consp hit)
                             (let ((context (cdr hit)))
                               (funcall (car hit) ,@parameters (cddr context) (cadr context) context)))
                            (t (let ((args (list ,@parameters)))
                                 (funcall (or hit (%miss gf args cell ':direct)) args)))))))
               (fixed (parameters argument)
                 `(lambda ,parameters
                    (let ((hit (prim:%primitive 'clos-lookup-1 cell *built-in-wrappers* ,argument)))
                      (when (eq hit t)
                        (setq hit (%fixed-lookup-1 gf cell ,argument)))
                      (cond ((consp hit)
                             (let ((context (cdr hit)))
                               (funcall (car hit) ,@parameters (cddr context) (cadr context) context)))
                            (t (let ((args (list ,@parameters)))
                                 (funcall (or hit (%miss gf args cell ':direct)) args))))))))
      (ecase min
        ((1) (if pos
                 (lambda (x)
                   (declare (inline instance-slots))
                   (let ((hit (prim:%primitive 'clos-lookup-1 cell *built-in-wrappers* x)))
                     (when (eq hit t)
                       (setq hit (%fixed-lookup-1 gf cell x)))
                     (cond ((prim:%typep hit ':fixnum)
                            (let ((val (svref (instance-slots x) hit)))
                              (if (eq val *unbound*) (%unbound-slot-hit gf x) val)))
                           ((consp hit)
                            (let ((context (cdr hit)))
                              (funcall (car hit) x (cddr context) (cadr context) context)))
                           (t (let ((args (list x)))
                                (funcall (or hit (%miss gf args cell ':reader)) args))))))
                 (fixed-none (x))))
        ((2) (case pos
               ((nil) (fixed-none (x y)))
               ((0) (fixed (x y) x))
               (otherwise
                (lambda (x y)
                  (declare (inline instance-slots))
                  (let ((hit (prim:%primitive 'clos-lookup-1 cell *built-in-wrappers* y)))
                    (when (eq hit t)
                      (setq hit (%fixed-lookup-1 gf cell y)))
                    (cond ((prim:%typep hit ':fixnum)
                           (setf (svref (instance-slots y) hit) x))
                          ((consp hit)
                           (let ((context (cdr hit)))
                             (funcall (car hit) x y (cddr context) (cadr context) context)))
                          (t (let ((args (list x y)))
                               (funcall (or hit (%miss gf args cell ':writer)) args)))))))))
        ((3) (case pos
               ((nil) (fixed-none (x y z)))
               ((0) (fixed (x y z) x))
               ((1) (fixed (x y z) y))
               (otherwise (fixed (x y z) z))))
        ((4) (case pos
               ((nil) (fixed-none (x y z u)))
               ((0) (fixed (x y z u) x))
               (otherwise (fixed (x y z u) (case pos ((1) y) ((2) z) (otherwise u))))))
        ((5) (case pos
               ((nil) (fixed-none (x y z u v)))
               ((0) (fixed (x y z u v) x))
               (otherwise (fixed (x y z u v) (case pos ((1) y) ((2) z) ((3) u) (otherwise v))))))))))

(defun %fixed-discriminator-2 (gf min profile cell)
  "Pass ordinary arguments on a direct hit for 2-key generic functions without
EQL specializers, avoiding &REST list consing on every dispatch."
  (let ((pos1 (caar profile))
        (pos2 (caadr profile)))
    (macrolet ((fixed2 (parameters a1 a2)
                 `(lambda ,parameters
                    (let ((hit (prim:%primitive 'clos-lookup-2 cell *built-in-wrappers* ,a1 ,a2)))
                      (when (eq hit t)
                        (setq hit (%fixed-lookup-2 gf cell ,a1 ,a2)))
                      (cond ((consp hit)
                             (let ((context (cdr hit)))
                               (funcall (car hit) ,@parameters (cddr context) (cadr context) context)))
                            (t (let ((args (list ,@parameters)))
                                 (funcall (or hit (%miss gf args cell ':direct)) args))))))))
      (ecase min
        ((2) (if (eql pos1 0)
                 (fixed2 (x y) x y)
                 (fixed2 (x y) y x)))
        ((3) (fixed2 (x y z)
                     (case pos1 ((0) x) ((1) y) (otherwise z))
                     (case pos2 ((0) x) ((1) y) (otherwise z))))
        ((4) (fixed2 (x y z u)
                     (case pos1 ((0) x) ((1) y) ((2) z) (otherwise u))
                     (case pos2 ((0) x) ((1) y) ((2) z) (otherwise u))))
        ((5) (fixed2 (x y z u v)
                     (case pos1 ((0) x) ((1) y) ((2) z) ((3) u) (otherwise v))
                     (case pos2 ((0) x) ((1) y) ((2) z) ((3) u) (otherwise v))))))))

(declaim (inline %current-key))

(defun %current-key (arg pairs numberp)
  "Return ARG's cache key as %KEY does, or NIL if that takes more than a look at
its storage, for example because ARG is obsolete. PAIRS are the (object . EQL
specializer) pairs of the position; unless NUMBERP, EQ is enough to compare them."
  (dolist (pair pairs (let ((wrapper (wrapper-of arg)))
                        (and wrapper (not (wrapper-successor wrapper)) wrapper)))
    (when (or (eq arg (car pair)) (and numberp (eql arg (car pair))))
      (return (cdr pair)))))

(defun %eql-pairs (eqls)
  "Return the pairs of EQLS for %CURRENT-KEY and whether it must compare with EQL."
  (values (mapcar (lambda (s) (cons (e-object s) s)) eqls)
          (some (lambda (s) (numberp (e-object s))) eqls)))

(defun %eql-lookup (gf cell a1 eqls1 a2 desc2)
  ;; The slow path, as %FIXED-LOOKUP-2: updating A2 can change the class of A1.
  (let ((k1 (%key a1 eqls1))
        (k2 (and desc2 (%key a2 (cdr desc2)))))
    (when (and (or (null desc2) (eq k1 (%key a1 eqls1)))
               (eq cell (g-cache gf)))
      (%two-key-hit k1 k2 (published (car cell))))))

(defun %eql-discriminator (gf min profile cell)
  "Pass ordinary arguments on a direct hit for generic functions with one or two
dispatched positions, of which at least one has EQL specializers."
  (let* ((pos1 (caar profile)) (eqls1 (cdar profile))
         (desc2 (cadr profile))
         (pos2 (car desc2)))
    (multiple-value-bind (pairs1 number1) (%eql-pairs eqls1)
      (multiple-value-bind (pairs2 number2) (%eql-pairs (cdr desc2))
        (macrolet ((fixed-eql (&rest parameters)
                     (flet ((argument (position)
                              `(case ,position
                                 ,@(let ((i -1))
                                     (mapcar (lambda (p) (list (list (incf i)) p))
                                             (butlast parameters)))
                                 (otherwise ,(car (last parameters))))))
                       `(lambda ,parameters
                          (let* ((a1 ,(argument 'pos1))
                                 (a2 (and desc2 ,(argument 'pos2)))
                                 (key1 (%current-key a1 pairs1 number1))
                                 (key2 (and desc2 (%current-key a2 pairs2 number2)))
                                 (hit (cond ((not (and key1 (or key2 (null desc2))))
                                             (%eql-lookup gf cell a1 eqls1 a2 desc2))
                                            ((eq cell (g-cache gf))
                                             (%two-key-hit key1 key2 (published (car cell)))))))
                            (cond ((consp hit)
                                   (let ((context (cdr hit)))
                                     (funcall (car hit) ,@parameters (cddr context) (cadr context)
                                              context)))
                                  (t (let ((args (list ,@parameters)))
                                       (funcall (or hit (%miss gf args cell ':direct)) args)))))))))
          (ecase min
            ((1) (fixed-eql x))
            ((2) (fixed-eql x y))
            ((3) (fixed-eql x y z))
            ((4) (fixed-eql x y z u))
            ((5) (fixed-eql x y z u v))))))))

(defconstant +missing-arg+
  (if (boundp '+missing-arg+) (symbol-value '+missing-arg+) (make-symbol "MISSING")))

(defun %valid-key-rest-p (key keys)
  (if (eq keys t)
      (symbolp key)
      (dolist (k (cdr keys) nil)
        (when (eq k key) (return t)))))

(declaim (inline %valid-key-p))
(defun %valid-key-p (key keys)
  (or (and (consp keys) (eq key (car keys)))
      (%valid-key-rest-p key keys)))

(defun %valid-tail-p (plist keys)
  "True if PLIST has a value for each of its names, and KEYS includes them."
  (do ((tail plist (cddr tail)))
      ((null tail) t)
    (unless (and (cdr tail) (%valid-key-p (car tail) keys)) (return nil))))

(defun %given-arguments (first more)
  "Cut the new list FIRST off at the first missing argument, or add MORE to it."
  (let ((last nil))
    (do ((tail first (cdr tail)))
        ((or (null tail) (eq (car tail) +missing-arg+))
         (cond (last (setf (cdr last) (and (null tail) more)) first)
               (t (and (null tail) more))))
      (setf last tail))))

(defun %tail-slow (gf cell limit hit req first more)
  "Call GF on REQ and further arguments, those in FIRST up to the first missing
one and MORE, checking them all. A cache hit HIT takes them directly."
  (let* ((tail (%given-arguments first more)))
    (when (> (length tail) limit)
      (error 'simple-program-error :format-control "Wrong argument count for ~S: ~D."
                                   :format-arguments (list (g-name gf) (+ (length req) (length tail)))))
    (cond ((consp hit)
           (let ((context (cddr hit)))
             (when (cadr hit)
               (%check-keys (g-name gf) tail (cadr hit) (every #'%rest-only-method-p (cdr context))))
             (ecase (length req)
               ((1) (apply (car hit) (car req) (cddr context) (cadr context) context tail))
               ((2) (apply (car hit) (car req) (cadr req) (cddr context) (cadr context) context tail))
               ((3) (apply (car hit) (car req) (cadr req) (third req)
                           (cddr context) (cadr context) context tail)))))
          (t
           (let ((args (nconc req tail)))
             (funcall (or hit (%miss gf args cell ':tail)) args))))))

(defun %lookup-other (gf cell pos1 pos2 a0 a1 a2)
  (macrolet ((pick (p) `(case ,p ((0) a0) ((1) a1) (otherwise a2))))
    (cond (pos2
           (let* ((x1 (pick pos1))
                  (x2 (pick pos2))
                  (h (prim:%primitive 'clos-lookup-2 cell *built-in-wrappers* x1 x2)))
             (if (eq h t) (%fixed-lookup-2 gf cell x1 x2) h)))
          (pos1
           (let* ((x1 (pick pos1))
                  (h (prim:%primitive 'clos-lookup-1 cell *built-in-wrappers* x1)))
             (if (eq h t) (%fixed-lookup-1 gf cell x1) h)))
          ((eq cell (g-cache gf))
           (%unspecialized-hit cell)))))

(defun %tail-discriminator (gf min limit profile cell)
  "Pass the required arguments and up to four keywords with their values, or as
many others, of which there may be LIMIT, directly on a cache hit."
  (let* ((pos1 (caar profile))
         (pos2 (caadr profile))
         (fast2 (and pos2 (eql pos1 0))))
    (declare (fixnum limit))
    (macrolet ((tail-body (req lookup-form)
                 (let ((all '(k1 v1 k2 v2 k3 v3 k4 v4)))
                   (labels ((pass (n)
                              `(funcall (car hit) ,@req (cddr context) (cadr context) context
                                        ,@(subseq all 0 n)))
                            (valid (n)
                              (loop :for (k) :on all :by #'cddr :repeat (floor n 2)
                                    :collect `(%valid-key-p ,k keys)))
                            (branch (n)
                              `(if (let ((keys (cadr hit)))
                                     ,(if (evenp n)
                                          `(if keys (and ,@(valid n)) (<= ,n limit))
                                          `(and (null keys) (<= ,n limit))))
                                   ,(pass n)
                                   (slow))))
                     `(lambda (,@req &optional ,@(mapcar (lambda (p) `(,p +missing-arg+)) all)
                               &rest more)
                        (declare (optimize (debug 1)))
                        (let ((hit ,lookup-form))
                          (block call
                            (tagbody
                              (macrolet ((slow () '(go slow)))
                                (when (consp hit)
                                  (return-from call
                                    (let ((context (cddr hit)))
                                      (cond ((eq k1 +missing-arg+) ,(pass 0))
                                            ,@(loop :for p :in (cdr all) :for n :from 1
                                                    :collect `((eq ,p +missing-arg+) ,(branch n)))
                                            ((null more) ,(branch (length all)))
                                            ((let ((keys (cadr hit)))
                                               (if keys
                                                   (and ,@(valid (length all)) (%valid-tail-p more keys))
                                                   (eql limit most-positive-fixnum)))
                                             (apply (car hit) ,@req (cddr context) (cadr context) context
                                                    ,@all more))
                                            (t (slow)))))))
                              ;; Other effective methods take a list.
                              (when (and hit (eq k1 +missing-arg+))
                                (return-from call (funcall hit (list ,@req))))
                              slow
                              (return-from call
                                (%tail-slow gf cell limit hit (list ,@req) (list ,@all) more)))))))))
               (lookup-1 (arg)
                 `(let ((h (prim:%primitive 'clos-lookup-1 cell *built-in-wrappers* ,arg)))
                    (if (eq h t) (%fixed-lookup-1 gf cell ,arg) h)))
               (lookup-2 (a1 a2)
                 `(let ((h (prim:%primitive 'clos-lookup-2 cell *built-in-wrappers* ,a1 ,a2)))
                    (if (eq h t) (%fixed-lookup-2 gf cell ,a1 ,a2) h))))
      (if (or (cdar profile) (cdadr profile))
          (let ((eqls1 (cdar profile)) (desc2 (cadr profile)))
            (macrolet ((lookup (&rest req)
                         (flet ((pick (position)
                                  `(case ,position
                                     ((0) ,(first req))
                                     ((1) ,(second req))
                                     (otherwise ,(third req)))))
                           `(%eql-lookup gf cell ,(pick 'pos1) eqls1
                                         (and desc2 ,(pick 'pos2)) desc2))))
              (ecase min
                ((1) (tail-body (x) (lookup x)))
                ((2) (tail-body (x y) (lookup x y)))
                ((3) (tail-body (x y z) (lookup x y z))))))
          (ecase min
            ((1) (if pos1
                     (tail-body (x) (lookup-1 x))
                     (tail-body (x) (%lookup-other gf cell nil nil x nil nil))))
            ((2) (cond (fast2 (tail-body (x y) (lookup-2 x y)))
                       ((and (eql pos1 0) (null pos2)) (tail-body (x y) (lookup-1 x)))
                       (t (tail-body (x y) (%lookup-other gf cell pos1 pos2 x y nil)))))
            ((3) (tail-body (x y z)
                            (%lookup-other gf cell pos1 pos2 x y z))))))))

(defun %discriminator (gf)
  "Return a discriminating function for GF closing over its profile and bounded cache."
  (let* ((ll (g-lambda-list gf)) (min (length (g-indices gf)))
         (opt (length (section-parameters ll '&optional)))
         (restp (%restp ll))
         (max (and (not restp) (+ min opt)))
         (profile (g-profile gf))
         (1-key-p (and (null (cdr profile)) (null (cdar profile))))
         (2-key-p (and (<= 2 min 5)
                       (consp profile) (consp (cdr profile)) (null (cddr profile))
                       (null (cdar profile)) (null (cdadr profile))))
         (eqlp (and (null (cddr profile)) (or (cdar profile) (cdadr profile))))
         (directp (and (direct-method-arity-p min) (or 1-key-p 2-key-p eqlp)
                       (some #'direct-entry (g-methods gf))))
         (cell (or (g-cache gf) (setf (g-cache gf) (list *dispatch-epoch*)))))
    (flet ((count-error (args)
             (error 'simple-program-error :format-control "Wrong argument count for ~S: ~D."
                    :format-arguments (list (g-name gf) (length args)))))
      (cond ((and directp (eql min max))
             (cond (1-key-p (%fixed-discriminator gf min profile cell))
                   (2-key-p (%fixed-discriminator-2 gf min profile cell))
                   (t (%eql-discriminator gf min profile cell))))
            ((and directp (direct-method-arity-p min t) (not (eql min max)))
             (%tail-discriminator gf min (if restp most-positive-fixnum opt) profile cell))
            ;; With one required argument only the first position can contribute a key.
            ((and (= min 1) (or (null max) (= max 1)))
             (lambda (&rest args)
               (unless (and args (or (null max) (null (cdr args)))) (count-error args))
               (funcall (or (cond (profile
                                   (let ((key (%key (car args) (cdar profile))))
                                     (and (eq cell (g-cache gf))
                                          (%single-key-hit key (published (car cell))))))
                                  ((eq cell (g-cache gf))
                                   (%unspecialized-hit cell)))
                            (%miss gf args))
                        args)))
            ((and (= min 2) (eql max 2) profile (null (cdr profile)))
             (let ((firstp (zerop (caar profile))) (eqls (cdar profile)))
               (lambda (&rest args)
                 (unless (and (cdr args) (null (cddr args))) (count-error args))
                 (let ((key (%key (if firstp (car args) (cadr args)) eqls)))
                   (funcall (or (and (eq cell (g-cache gf))
                                     (%single-key-hit key (published (car cell))))
                                (%miss gf args))
                            args)))))
            ((and (eql max 2) (= min 2))
             (lambda (&rest args)
               (unless (and (cdr args) (null (cddr args))) (count-error args))
               (%dispatch-or-hit gf profile cell args)))
            (t (lambda (&rest args)
                 (let ((n (length args)))
                   (unless (and (>= n min) (or (not max) (<= n max))) (count-error args)))
                 (%dispatch-or-hit gf profile cell args)))))))

(defglobal *native-dispatch* (vector *unbound* *built-in-wrappers*)
  "What native code needs to know to find methods in a cache, the same for all.")

(defun %native-eqls (eqls)
  "Return what native code needs to find the key of an argument among the specializers
EQLS, a vector of each one's object, the specializer, and its hash; NIL if there are
none, or T if comparing them takes more than EQ, or there are too many to try each."
  (cond ((null eqls) nil)
        ((or (nthcdr 32 eqls)
             (some (lambda (s) (and (numberp (e-object s))
                                    (not (prim:%typep (e-object s) ':fixnum))))
                   eqls))
         t)
        (t (coerce (mapcan (lambda (s) (list (e-object s) s (%key-hash s))) eqls)
                   'simple-vector))))

(defun %dispatch-code (gf)
  "Return a number that tells native code how calls of GF find a method in its cache,
or NIL if it can't do that, and the vectors of %NATIVE-EQLS for the two arguments.
From the lowest bits: the positions of the two arguments whose classes or EQL
specializers are the keys, 3 bits each, or 7 for none; the number of required arguments,
3 bits; whether entries hold keywords; whether they can be slot locations of readers, or
of writers; and how many further arguments there can be."
  (let* ((profile (g-profile gf)) (ll (g-lambda-list gf)) (min (length (g-indices gf)))
         (tailp (not (= min (length ll))))
         (eqls1 (and (null (cddr profile)) (%native-eqls (cdar profile))))
         (eqls2 (and (null (cddr profile)) (%native-eqls (cdadr profile))))
         (eqlp (or eqls1 eqls2)))
    (when (and (null (cddr profile)) (not (eq eqls1 t)) (not (eq eqls2 t))
               (direct-method-arity-p min tailp)
               (some #'direct-entry (g-methods gf)))
      (values (logior (or (caar profile) 7) (ash (or (caadr profile) 7) 3) (ash min 6)
                      (if tailp 512 0)
                      (if (and (= min 1) profile (not tailp) (not eqlp)) 1024 0)
                      (if (and (= min 2) (eql (caar profile) 1) (not tailp) (not eqlp)) 2048 0)
                      (ash (cond ((%restp ll) 255)
                                 (t (length (section-parameters ll '&optional))))
                           12))
              eqls1 eqls2))))

(defun discriminator (gf)
  "Build the standard discriminator and remember it for constructor eligibility."
  (let ((function (%discriminator gf))
        (entry (assoc gf *constructor-generics*)))
    (when entry (setf (second entry) function))
    ;; Native call sites find this through FUNCTION.
    (multiple-value-bind (code eqls1 eqls2) (%dispatch-code gf)
      (setf (cdr (g-cache gf))
            (and code
                 (list* function code
                        (if (or eqls1 eqls2)
                            (vector *unbound* *built-in-wrappers* eqls1 eqls2)
                            *native-dispatch*)))))
    function))

(defun warm-dispatch (gf)
  "Seed class-only cache entries directly, without calling a kernel generic function."
  (let ((cell (or (g-cache gf) (setf (g-cache gf) (list *dispatch-epoch*))))
        (epoch *dispatch-epoch*))
    (dolist (m (g-methods gf))
      (let ((classes (m-specializers m)))
        (unless (some (lambda (s) (instance-of-p s 'mop:eql-specializer)) classes)
          (multiple-value-bind (methods certain) (applicable-classes gf classes)
            (when certain
              (%record gf cell epoch
                       (mapcar (lambda (desc) (c-wrapper (nth (car desc) classes))) (g-profile gf))
                       (%effective gf methods t)))))))))

(defun precheck-accessor-name (name writer)
  "Validate NAME as a DEFCLASS reader or writer target outside *CLOS-LOCK*."
  (when (fboundp name)
    (let ((existing (fdefinition name))
          (ll (if writer '(value object) '(object))))
      (unless (instance-of-p existing 'generic-function)
        (ensure-generic-function name))
      (unless (%congruent-p (g-lambda-list existing) ll)
        (error "Incongruent method lambda list ~S for ~S." ll (g-name existing))))))

(defun %accessor (class slot name writer)
  (let* ((ll (if writer '(value object) '(object)))
         (gf (if (fboundp name) (ensure-generic-function name) (ensure-generic-function name :lambda-list ll)))
         (specs (if writer (list (find-class t) class) (list class)))
         (slot-name (s-name slot))
         (method-class (funcall (if writer #'mop:writer-method-class #'mop:reader-method-class)
                                class slot))
         (standard-p (subclassp method-class (find-class 'mop:standard-accessor-method)))
         (entry (cond ((and standard-p writer) #'%standard-writer-entry)
                      (standard-p #'%standard-reader-entry)
                      (writer (lambda (value object next self context)
                                (declare (ignore next self context))
                                (setf (slot-value object slot-name) value)))
                      (t (lambda (object next self context)
                           (declare (ignore next self context))
                           (slot-value object slot-name))))))
    (install-method-entry gf method-class ll specs entry nil
                          (list ':contextual-function ':direct ':slot-definition slot))))

(defun accessor-methods (class)
  "Replace the accessor methods previously generated by DEFCLASS for CLASS."
  (let* ((old (c-accessors class))
         (new nil)
         (source (object-definition-source class))
         (file (and (consp source) (car source)))
         (position (and (consp source) (cdr source))))
    (dolist (s (c-direct-slots class))
      (dolist (name (s-readers s))
        (let ((m (%accessor class s name nil)))
          (push m new)
          (pushnew m (c-accessors class))
          (prim:%set-object-source m file position t)))
      (dolist (name (s-writers s))
        (let ((m (%accessor class s name t)))
          (push m new)
          (pushnew m (c-accessors class))
          (prim:%set-object-source m file position t))))
    (dolist (m old)
      (when (and (m-gf m) (not (member m new)))
        (remove-method (m-gf m) m)))
    (setf (c-accessors class) new)))
