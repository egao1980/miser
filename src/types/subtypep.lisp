(defpackage #:miser-internal/types/subtypep
  (:use #:cl)
  (:import-from #:miser-internal/kernel/primitives
                #:%defun)
  (:import-from #:miser-internal/types/deftype
                #:type-expand)
  (:import-from #:miser-internal/types/classes
                #:class-specifier-p
                #:normalize-class-specifier
                #:pure-struct-layout
                #:non-structure-layout-p
                #:class-subtype-p)
  (:import-from #:miser-internal/kernel/defstruct
                #:layout-includes-p)
  (:import-from #:miser-internal/types/ctype
                #:parse-type
                #:ctype-empty-p
                #:ctype-subtract
                #:ctype-definitely-inhabited-p
                #:ctype-has-uncertain-class-clause-p
                #:*class-clause-overflow-p*
                #:*unknown-types-uncertain-p*
                #:spec-equal-p
                #:target-upgraded-array-element-type
                #:target-upgraded-complex-part-type)
  (:export
   #:target-subtypep
   #:type=
   #:types-disjoint-p)
  (:documentation
   "Canonical SUBTYPEP, TYPE=, and disjointness queries for Miser."))

(in-package #:miser-internal/types/subtypep)

(defun %pure-class-specifier-p (exp env)
  (and (class-specifier-p exp env)
       (let ((norm (normalize-class-specifier exp env)))
         (or (not (symbolp norm))
             (case norm
               ((t nil null symbol keyword cons list atom sequence
                 boolean integer fixnum bignum bit ratio rational
                 single-float short-float double-float long-float float real
                 complex number character base-char standard-char extended-char
                 array simple-array vector simple-vector
                 string base-string simple-string simple-base-string
                 bit-vector simple-bit-vector
                 function compiled-function)
                nil)
               (otherwise t))))))

(defun %compile-time-class-p (exp env)
  "True if EXP, a class specifier in ENV, names a class only in ENV: a class that
the file being compiled defines, whose superclasses are not known yet."
  (and env (symbolp exp) (not (class-specifier-p exp nil))))

(defun target-subtypep (type-1 type-2 &optional environment)
  "Determine whether TYPE-1 is a recognizable subtype of TYPE-2.
Return (values subtype-p valid-p)."
  (when (and (null environment) (symbolp type-1) (symbolp type-2))
    (when (or (eq type-1 type-2) (eq type-2 't) (eq type-1 'nil))
      (return-from target-subtypep (values t t)))
    (let ((l1 (pure-struct-layout type-1)))
      (when l1
        (cond ((eq type-2 'atom)
               (return-from target-subtypep (values t t)))
              ((eq type-2 'structure-object)
               (return-from target-subtypep (values (not (non-structure-layout-p l1)) t)))
              (t (let ((l2 (pure-struct-layout type-2)))
                   (when l2
                     (return-from target-subtypep
                       (values (or (eq l1 l2) (layout-includes-p l1 l2)) t)))))))))
  (let ((exp1 (type-expand type-1 environment))
        (exp2 (type-expand type-2 environment)))
    (cond ((and (%pure-class-specifier-p exp1 environment)
                (%pure-class-specifier-p exp2 environment))
           (cond ((class-subtype-p exp1 exp2) (values t t))
                 ((%compile-time-class-p exp1 environment) (values nil nil))
                 (t (values nil t))))
          ((and (%pure-class-specifier-p exp1 environment)
                (or (eq exp2 't) (eq exp2 'atom)))
           (values t t))
          ((and (eq exp1 'nil)
                (%pure-class-specifier-p exp2 environment))
           (values t t))
          (t
           (let ((*class-clause-overflow-p* nil)
                 (*unknown-types-uncertain-p* t))
             (multiple-value-bind (l1 u1 ex1)
                 (parse-type exp1 environment)
               (multiple-value-bind (l2 u2 ex2)
                   (parse-type exp2 environment)
                 (cond ((spec-equal-p exp1 exp2)
                        (values t t))
                       (*class-clause-overflow-p*
                        (values nil nil))
                       (t
                        (let ((diff-u1-l2 (ctype-subtract u1 l2)))
                          (cond (*class-clause-overflow-p*
                                 (values nil nil))
                                ((ctype-empty-p diff-u1-l2)
                                 (values t t))
                                (t
                                 (let ((diff-l1-u2 (ctype-subtract l1 u2)))
                                   (cond (*class-clause-overflow-p*
                                          (values nil nil))
                                         ((ctype-definitely-inhabited-p diff-l1-u2)
                                          (values nil t))
                                         ((and ex1 ex2
                                               (not (ctype-has-uncertain-class-clause-p
                                                     diff-u1-l2)))
                                          (values nil t))
                                         (t
                                          (values nil nil))))))))))))))))

(defun type= (type-1 type-2 &optional environment)
  "Determine whether TYPE-1 and TYPE-2 denote the same type.
Return (values equal-p valid-p)."
  (multiple-value-bind (sub1 sure1)
      (target-subtypep type-1 type-2 environment)
    (multiple-value-bind (sub2 sure2)
        (target-subtypep type-2 type-1 environment)
      (cond ((and sub1 sure1 sub2 sure2)
             (values t t))
            ((or (and (not sub1) sure1)
                 (and (not sub2) sure2))
             (values nil t))
            (t
             (values nil nil))))))

(defun types-disjoint-p (type-1 type-2 &optional environment)
  "Determine whether TYPE-1 and TYPE-2 have no common inhabitants.
Return (values disjoint-p valid-p)."
  (target-subtypep (list 'and type-1 type-2) 'nil environment))

;;;; Install target COMMON-LISP entry points

(let ((install '%defun))
  (funcall install 'subtypep
    (lambda (type-1 type-2 &optional environment)
      "Return true if TYPE-1 is a subtype of TYPE-2, whose type names are looked up in
ENVIRONMENT, and as a second value true if that answer is certain. NIL and NIL
mean that it cannot be determined."
      (target-subtypep type-1 type-2 environment)))
  (funcall install 'upgraded-array-element-type
    (lambda (typespec &optional environment)
      (target-upgraded-array-element-type typespec environment)))
  (funcall install 'upgraded-complex-part-type
    (lambda (typespec &optional environment)
      (target-upgraded-complex-part-type typespec environment))))

