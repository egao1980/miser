(defpackage #:miser-internal/clos/type-hooks
  (:use #:cl #:miser-internal/clos/metaobjects)
  (:import-from #:miser-internal/clos/storage #:*constructor-epoch* #:wrapper-of)
  (:import-from #:miser-internal/kernel/hash-tables #:published #:raw-weak-vector-ref)
  (:import-from #:miser-internal/kernel/locks #:cas-car)
  (:import-from #:miser-internal/types/deftype #:cached-typep)
  (:import-from #:miser-ext #:make-weak-vector #:weak-vector-ref)
  (:import-from #:miser-mop #:classp)
  (:local-nicknames (#:types #:miser-internal/types/classes))
  (:export #:install)
  (:documentation "Connect the type system's class queries after the class graph exists."))

(in-package #:miser-internal/clos/type-hooks)

(defun %find-class (name &optional environment)
  (find-class name nil environment))

(defun %class-typep (object designator)
  (let ((class (if (symbolp designator) (find-class designator nil) designator)))
    (and class (subclassp (class-of object) class))))

(defun %cache-class (name cache old)
  (let ((epoch *constructor-epoch*)
        (class (find-class name nil)))
    (unless class (return-from %cache-class nil))
    ;; The weak vector holds the class, a positive and a negative wrapper,
    ;; then the previous pair. None should keep a class alive during stripping.
    (let ((test (make-weak-vector 5)))
      (setf (weak-vector-ref test 0) class)
      (cas-car cache old (cons epoch test))
      test)))

(defun %cache-membership (test wrapper)
  ;; The position gives the answer, so each store publishes a complete
  ;; result even if another thread is filling the same pair of slots.
  (let* ((class (raw-weak-vector-ref test 0))
         (answer (and (subclassp (wrapper-class wrapper) class) t))
         (index (if answer 1 2)))
    (setf (weak-vector-ref test (+ index 2)) (raw-weak-vector-ref test index)
          (weak-vector-ref test index) wrapper)
    answer))

(defun cached-typep (object name cache)
  "Test OBJECT against the constant NAME, caching its class and two wrappers
for each answer. Other meanings of NAME still go through TYPEP."
  (let* ((entry (published (car cache)))
         (test (and (or (types:class-type-name-p name)
                        ;; Their classes have instances that are not made from their layouts.
                        (eq name 'stream)
                        (eq name 'structure-object))
                    (eq types:*find-class-hook* #'%find-class)
                    (eq types:*class-typep-hook* #'%class-typep)
                    (if (eq (car entry) *constructor-epoch*)
                        (cdr entry)
                        (%cache-class name cache entry)))))
    (unless test (return-from cached-typep (typep object name)))
    ;; As in CLASS-OF, do not migrate an obsolete instance just to test it.
    (let ((wrapper (wrapper-of object)))
      (cond ((null wrapper) (and (subclassp (class-of object) (raw-weak-vector-ref test 0)) t))
            ((eq wrapper (raw-weak-vector-ref test 1)) t)
            ((eq wrapper (raw-weak-vector-ref test 2)) nil)
            ((eq wrapper (raw-weak-vector-ref test 3)) t)
            ((eq wrapper (raw-weak-vector-ref test 4)) nil)
            (t (%cache-membership test wrapper))))))

(defun install ()
  "Install the type system's class queries over the bootstrapped CLOS namespace."
  (types:register-class-hooks
   :find-class #'%find-class
   :classp #'classp
   :class-name #'c-name
   :subclassp (lambda (sub super) (and (classp sub) (subclassp sub super)))
   :class-typep #'%class-typep
   :class-of-name (lambda (object)
                    (let* ((class (class-of object)) (name (c-name class)))
                      (if (and name (eq class (find-class name nil))) name class)))))
