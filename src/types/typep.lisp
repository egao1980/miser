(defpackage #:miser-internal/types/typep
  (:use #:cl)
  (:import-from #:miser-internal/kernel/primitives
                #:%typep
                #:%type-code
                #:%header-info
                #:%object-ref
                #:%allocate-vector
                #:%primitive
                #:%defun
                #:%global-macro)
  (:import-from #:miser-internal/kernel/widetags
                #:+widetag-bignum+
                #:+widetag-complex-single-float+
                #:+widetag-complex-double-float+
                #:+widetag-simple-vector+
                #:+widetag-string+
                #:+widetag-bit-vector+
                #:+widetag-u8-vector+
                #:+widetag-weak-pointer+
                #:+widetag-weak-vector+
                #:+widetag-standard-instance+
                #:+widetag-funcallable-instance+)
  (:import-from #:miser-internal/types/deftype
                #:type-expander
                #:type-expand
                #:expand-typep)
  (:import-from #:miser-internal/types/classes
                #:*classp-hook*
                #:*class-typep-hook*
                #:symbol-class-typep
                #:normalize-class-specifier
                #:class-instance-typep
                #:instance-type-of)
  (:import-from #:miser-internal/numbers/representation
                #:coerce-float)
  (:import-from #:miser-internal/sequences/common
                #:vector-elements
                #:sequence-from-elements)
  (:import-from #:miser-internal/arrays/storage
                #:allocate-data)
  (:import-from #:miser-internal/types/ctype
                #:valid-type-specifier-p
                #:complex-part-representations
                #:target-upgraded-array-element-type
                #:target-upgraded-complex-part-type
                #:%parse-bound
                #:%parse-dimensions-spec
                #:%dims-subsumes-p
                #:%equal
                #:%proper-list-p
                #:%length
                #:%float-nan-p
                #:%real<
                #:%real<=
                #:%real>
                #:%real>=
                #:%object-array-info)
  (:import-from #:miser-internal/types/subtypep
                #:target-subtypep
                #:type=)
  (:export
   #:target-typep
   #:expand-typep
   #:target-type-of
   #:target-coerce)
  (:documentation
   "Runtime TYPEP, TYPE-OF, and COERCE. EXPAND-TYPEP, the open coding of TYPEP
that its compiler macro does, is defined in deftype.lisp and exported here too."))

(in-package #:miser-internal/types/typep)

;;;; Numeric bound checking for runtime TYPEP

(defun %in-bounds-p (val low low-open high high-open)
  (cond ((%float-nan-p val) nil)
        (t
         (and (or (eq low '*)
                  (cond (low-open (%real> val low))
                        (t (%real>= val low))))
              (or (eq high '*)
                  (cond (high-open (%real< val high))
                        (t (%real<= val high))))))))

(defun %validate-numeric-range (args name spec)
  (when (> (%length args) 2)
    (error "Too many arguments in numeric type specifier ~S." spec))
  (multiple-value-bind (low low-open)
      (%parse-bound (cond ((consp args) (car args)) (t '*)) name)
    (multiple-value-bind (high high-open)
        (%parse-bound (cond ((consp (cdr args)) (cadr args)) (t '*)) name)
      (values low low-open high high-open))))

;;;; Runtime TYPEP interpreter

(defun %check-typep-allowed (expanded original)
  (when (or (eq expanded 'values)
            (and (consp expanded)
                 (or (eq (car expanded) 'values)
                     (eq (car expanded) 'function))))
    (error "Type specifier ~S is not permitted in TYPEP." original)))

(defun %atomic-typep (object sym)
  "Test OBJECT against built-in atomic type symbol SYM.
Return (values result-p handled-p)."
  (case sym
    ((t) (values t t))
    ((nil extended-char) (values nil t))
    ((null) (values (null object) t))
    ((cons) (values (consp object) t))
    ((list) (values (listp object) t))
    ((atom) (values (not (consp object)) t))
    ((symbol) (values (symbolp object) t))
    ((keyword) (values (keywordp object) t))
    ((boolean) (values (or (eq object 't) (null object)) t))
    ((function compiled-function) (values (functionp object) t))
    ((generic-function standard-generic-function)
     (values (and (class-instance-typep object sym) t) t))
    ((fixnum) (values (%typep object ':fixnum) t))
    ((bignum) (values (eq (%type-code object) +widetag-bignum+) t))
    ((integer) (values (integerp object) t))
    ((bit) (values (or (eql object 0) (eql object 1)) t))
    ((ratio) (values (typep object 'ratio) t))
    ((rational) (values (typep object 'rational) t))
    ((single-float short-float) (values (typep object 'single-float) t))
    ((double-float long-float) (values (typep object 'double-float) t))
    ((float) (values (typep object 'float) t))
    ((real) (values (typep object 'real) t))
    ((complex) (values (typep object 'complex) t))
    ((number) (values (or (typep object 'real) (typep object 'complex)) t))
    ((character base-char) (values (characterp object) t))
    ((standard-char)
     (values (and (characterp object)
                  (standard-char-p object))
             t))
    ((simple-vector) (values (%typep object ':simple-vector) t))
    ((simple-string simple-base-string) (values (%typep object ':simple-string) t))
    ((simple-bit-vector) (values (eq (%type-code object) +widetag-bit-vector+) t))
    ((miser-ext:weak-pointer) (values (eq (%type-code object) +widetag-weak-pointer+) t))
    ((miser-ext:weak-vector) (values (eq (%type-code object) +widetag-weak-vector+) t))
    ((array simple-array vector string base-string bit-vector)
     (values
      (multiple-value-bind (arr-p et simp dims)
          (%object-array-info object)
        (cond ((not arr-p) nil)
              ((eq sym 'array) t)
              ((eq sym 'simple-array) simp)
              ((eq sym 'vector) (and (consp dims) (null (cdr dims))))
              ((or (eq sym 'string) (eq sym 'base-string))
               (and (consp dims) (null (cdr dims))
                    (eq et 'character)))
              ((eq sym 'bit-vector)
               (and (consp dims) (null (cdr dims)) (eq et 'bit)))
              (t nil)))
      t))
    ((sequence)
     (values
      (or (listp object)
          (multiple-value-bind (arr-p et simp dims)
              (%object-array-info object)
            (declare (ignore et simp))
            (and arr-p (consp dims) (null (cdr dims)))))
      t))
    (otherwise (values nil nil))))

(defun target-typep (object type-specifier &optional environment)
  "True if OBJECT is of the type TYPE-SPECIFIER, whose type names are looked up
in ENVIRONMENT."
  (when (%typep type-specifier ':symbol)
    (do ((plist (%object-ref type-specifier ':symbol ':plist) (cddr plist)))
        ((null plist))
      (let ((k (car plist)))
        (cond ((eq k 'miser-internal/kernel/defstruct::layout)
               (when (and (not (eq type-specifier 'structure-object))
                          (not (eq type-specifier 'stream)))
                 (let ((layout (cadr plist)))
                   (return-from target-typep
                     (and (%typep object ':structure)
                          (let ((actual (%object-ref object ':structure-instance ':layout)))
                            (or (eq actual layout)
                                (miser-internal/kernel/defstruct:layout-includes-p actual layout)))))))
               (return nil))
              ((eq k 'miser-internal/types/deftype::%type-expander)
               (return nil)))))
    (multiple-value-bind (res handled-p)
        (%atomic-typep object type-specifier)
      (when handled-p
        (return-from target-typep res)))
    (when (null (type-expander type-specifier))
      (when (eq type-specifier 'values)
        (error "Type specifier ~S is not permitted in TYPEP." type-specifier))
      (return-from target-typep
        (symbol-class-typep object type-specifier type-specifier environment))))
  (let ((exp type-specifier))
    ;; A class object can neither expand nor name a forbidden type.
    (when (or (symbolp exp) (consp exp))
      (setq exp (type-expand exp environment))
      (%check-typep-allowed exp type-specifier))
    (cond ((symbolp exp)
           (multiple-value-bind (res handled-p)
               (%atomic-typep object exp)
             (cond (handled-p res)
                   (t
                    (symbol-class-typep object exp type-specifier environment)))))
          ((consp exp)
           (unless (%proper-list-p exp)
             (error "Malformed type specifier ~S." type-specifier))
           (let ((head (car exp))
                 (args (cdr exp)))
             (case head
               ((eql)
                (unless (and (consp args) (null (cdr args)))
                  (error "Malformed EQL type specifier ~S." exp))
                (eql object (car args)))
               ((member)
                (let ((rest args))
                  (loop
                    (cond ((null rest) (return nil))
                          ((eql object (car rest)) (return t))
                          (t (setq rest (cdr rest)))))))
               ((satisfies)
                (unless (and (consp args)
                             (null (cdr args))
                             (symbolp (car args))
                             (not (null (car args))))
                  (error "Malformed SATISFIES type specifier ~S." exp))
                (and (funcall (car args) object) t))
               ((not)
                (unless (and (consp args) (null (cdr args)))
                  (error "Malformed NOT type specifier ~S." exp))
                (not (target-typep object (car args) environment)))
               ((and)
                (dolist (sub args)
                  (check-subspec sub environment))
                (let ((rest args))
                  (loop
                    (cond ((null rest) (return t))
                          ((not (target-typep object (car rest) environment))
                           (return nil))
                          (t (setq rest (cdr rest)))))))
               ((or)
                (dolist (sub args)
                  (check-subspec sub environment))
                (let ((rest args))
                  (loop
                    (cond ((null rest) (return nil))
                          ((target-typep object (car rest) environment)
                           (return t))
                          (t (setq rest (cdr rest)))))))
               ((cons)
                (when (> (%length args) 2)
                  (error "Malformed CONS type specifier ~S." exp))
                (let ((car-t (cond ((or (null args) (eq (car args) '*)) 't)
                                   (t (car args))))
                      (cdr-t (cond ((or (null (cdr args)) (eq (cadr args) '*)) 't)
                                   (t (cadr args)))))
                  (check-subspec car-t environment)
                  (check-subspec cdr-t environment)
                  (and (consp object)
                       (target-typep (car object) car-t environment)
                       (target-typep (cdr object) cdr-t environment))))
               ((integer rational single-float double-float float real)
                (multiple-value-bind (low low-open high high-open)
                    (%validate-numeric-range args head exp)
                  (and (%atomic-typep object head)
                       (%in-bounds-p object low low-open high high-open))))
               ((complex)
                (when (> (%length args) 1)
                  (error "Malformed COMPLEX type specifier ~S." exp))
                (let ((pt (cond ((null args) '*) (t (car args)))))
                  (cond ((eq pt '*) (typep object 'complex))
                        (t
                         (multiple-value-bind (has-rat has-sfl has-dfl)
                             (complex-part-representations pt environment)
                           (and (typep object 'complex)
                                (let ((tc (%type-code object)))
                                  (cond ((eq tc +widetag-complex-single-float+) has-sfl)
                                        ((eq tc +widetag-complex-double-float+) has-dfl)
                                        (t has-rat)))))))))
               ((array simple-array)
                (when (> (%length args) 2)
                  (error "Malformed ~S type specifier ~S." head exp))
                (let* ((et-spec (cond ((null args) '*) (t (car args))))
                       (dims-spec (cond ((null (cdr args)) '*) (t (cadr args))))
                       (uet (cond ((eq et-spec '*) '*)
                                  (t (target-upgraded-array-element-type et-spec environment))))
                       (pattern (%parse-dimensions-spec dims-spec head)))
                  (multiple-value-bind (arr-p obj-et obj-simp obj-dims)
                      (%object-array-info object)
                    (and arr-p
                         (or (eq head 'array) obj-simp)
                         (or (eq uet '*) (%equal obj-et uet))
                         (%dims-subsumes-p pattern obj-dims)))))
               (otherwise
                (error "Unknown compound type specifier ~S." exp)))))
          ((and *classp-hook* (funcall *classp-hook* exp))
           ;; An ordinary instance's class precedence list answers the question
           ;; directly. Other representations may need the named type's test.
           (when (and *class-typep-hook* (eq (%type-code object) +widetag-standard-instance+))
             (return-from target-typep (and (funcall *class-typep-hook* object exp) t)))
           (let ((norm (normalize-class-specifier exp environment)))
             (cond ((and (symbolp norm) (not (eq norm exp)))
                    (target-typep object norm environment))
                   (t
                    (and (class-instance-typep object exp) t)))))
          (t
           (error "Invalid type specifier ~S." type-specifier)))))

(defun check-subspec (spec environment)
  (let ((exp (type-expand spec environment)))
    (%check-typep-allowed exp spec)
    (unless (valid-type-specifier-p exp environment)
      (error "Invalid type specifier ~S." spec))))

;;;; TYPE-OF

(defparameter *positive-bignum-type* (list 'integer (1+ most-positive-fixnum))
  "Cached TYPE-OF specifier for positive bignums.")

(defun target-type-of (object)
  "Return a type specifier for a type of which OBJECT is an element."
  (cond ((%typep object ':fixnum)
         (cond ((or (eql object 0) (eql object 1)) 'bit)
               ((> object 1) (list 'integer 2 most-positive-fixnum))
               (t 'fixnum)))
        ((integerp object)
         (cond ((> object 0) *positive-bignum-type*)
               (t 'bignum)))
        ((typep object 'ratio) 'ratio)
        ((typep object 'single-float) 'single-float)
        ((typep object 'double-float) 'double-float)
        ((typep object 'complex)
         (let ((tc (%type-code object)))
           (cond ((eq tc +widetag-complex-single-float+)
                  '(complex single-float))
                 ((eq tc +widetag-complex-double-float+)
                  '(complex double-float))
                 (t
                  '(complex rational)))))
        ((characterp object)
         (cond ((standard-char-p object) 'standard-char)
               (t 'base-char)))
        ((null object) 'null)
        ((eq object 't) 'boolean)
        ((keywordp object) 'keyword)
        ((symbolp object) 'symbol)
        ((consp object) 'cons)
        ((functionp object)
         (cond ((eq (%type-code object) +widetag-funcallable-instance+)
                (or (instance-type-of object) 'standard-generic-function))
               (t 'compiled-function)))
        ((eq (%type-code object) +widetag-weak-pointer+) 'miser-ext:weak-pointer)
        ((eq (%type-code object) +widetag-weak-vector+) 'miser-ext:weak-vector)
        (t
         (multiple-value-bind (arr-p et simp dims)
             (%object-array-info object)
           (cond (arr-p
                  (cond ((and simp (consp dims) (null (cdr dims)))
                         (let ((len (car dims)))
                           (cond ((eq et 't) (list 'simple-vector len))
                                 ((eq et 'bit) (list 'simple-bit-vector len))
                                 (t (list 'simple-array et dims)))))
                        (simp (list 'simple-array et dims))
                        (t (list 'array et dims))))
                 (t
                  (or (instance-type-of object) 't)))))))

;;;; COERCE

(defun %elements (object result-type)
  "Return a simple vector of the elements of the sequence OBJECT, which is OBJECT
itself if it is a simple vector, or signal a type error for RESULT-TYPE."
  (cond ((listp object)
         (let ((count 0)
               (tail object))
           (loop
             (cond ((null tail) (return))
                   ((consp tail) (setq count (1+ count) tail (cdr tail)))
                   (t (error 'type-error :datum object :expected-type result-type))))
           (let ((elements (%allocate-vector ':simple-vector count))
                 (index 0))
             (setq tail object)
             (loop
               (when (null tail) (return elements))
               (setf (svref elements index) (car tail))
               (setq tail (cdr tail) index (1+ index))))))
        ((simple-vector-p object) object)
        ((vectorp object) (vector-elements object 0 (length object)))
        (t (error 'type-error :datum object :expected-type result-type))))

(defun %sequence-of (object code result-type)
  "Return a sequence of the elements of the sequence OBJECT: a list if CODE is
NIL, or else a simple vector whose data has widetag CODE, which is OBJECT
itself if OBJECT is a simple vector and CODE is that of one."
  (let ((list '()))
    (cond (code
           (let ((elements (%elements object result-type)))
             (cond ((eql code +widetag-simple-vector+) elements)
                   ((and (eql code +widetag-string+)
                         (%primitive 'string-from-elements elements (%header-info elements))))
                   (t (let* ((count (%header-info elements))
                             (vector (cond ((eql code +widetag-string+)
                                            (%allocate-vector ':string count))
                                           (t (allocate-data code count)))))
                        (when (> count 0)
                          (%primitive 'replace-vector vector 0 elements 0 count))
                        vector)))))
          ((simple-string-p object)
           (let ((index (%header-info object)))
             (loop
               (when (<= index 0) (return list))
               (setq index (1- index) list (cons (schar object index) list)))))
          (t
           (let* ((elements (%elements object result-type))
                  (index (%header-info elements)))
             (loop
               (when (<= index 0) (return list))
               (setq index (1- index) list (cons (svref elements index) list))))))))

(defun %designated-character (object)
  "Return the character that OBJECT designates, or NIL."
  (let ((name (cond ((symbolp object) (symbol-name object)) (t object))))
    (cond ((characterp name) name)
          ((simple-string-p name) (and (= (%header-info name) 1) (schar name 0)))
          ((and (stringp name) (= (length name) 1)) (char name 0))
          (t nil))))

(defun %coerce-character (object result-type environment)
  "Return the character of RESULT-TYPE that OBJECT designates."
  (let ((character (%designated-character object)))
    (unless (and character
                 (case result-type
                   ((character base-char) t)
                   ((standard-char) (standard-char-p character))
                   (otherwise (target-typep character result-type environment))))
      (error 'type-error :datum object :expected-type result-type))
    character))

(defun %fast-coerce (object result-type)
  "Coerce OBJECT to RESULT-TYPE and return (values result T) if RESULT-TYPE is
a common sequence, character, or float type; otherwise return (values NIL NIL)."
  (macrolet ((sequence-of (type code)
               `(cond ((typep object ',type) object)
                      (t (%sequence-of object ,code result-type)))))
    (values (cond ((consp result-type)
                   (cond ((%equal result-type '(vector (unsigned-byte 8)))
                          (sequence-of (vector (unsigned-byte 8)) +widetag-u8-vector+))
                         ((%equal result-type '(simple-array (unsigned-byte 8) (*)))
                          (sequence-of (simple-array (unsigned-byte 8) (*)) +widetag-u8-vector+))
                         (t (return-from %fast-coerce (values nil nil)))))
                  (t
                   (case result-type
                     ((list) (sequence-of list nil))
                     ((vector) (sequence-of vector +widetag-simple-vector+))
                     ((simple-vector) (sequence-of simple-vector +widetag-simple-vector+))
                     ((string base-string) (sequence-of string +widetag-string+))
                     ((simple-string simple-base-string) (sequence-of simple-string +widetag-string+))
                     ((bit-vector) (sequence-of bit-vector +widetag-bit-vector+))
                     ((simple-bit-vector) (sequence-of simple-bit-vector +widetag-bit-vector+))
                     ((character base-char standard-char) (%coerce-character object result-type nil))
                     ((float single-float short-float double-float long-float)
                      (coerce-float object result-type))
                     (otherwise (return-from %fast-coerce (values nil nil))))))
            t)))

(defun target-coerce (object result-type &optional environment)
  "Coerce OBJECT to RESULT-TYPE according to ANSI Common Lisp rules."
  (multiple-value-bind (fast-res handled-p)
      (%fast-coerce object result-type)
    (when handled-p
      (return-from target-coerce fast-res)))
  (let ((exp (type-expand result-type environment)))
    (when (null exp)
      (error 'type-error :datum object :expected-type result-type))
    (cond ((and (not (eq exp 'values))
                (not (and (consp exp)
                          (or (eq (car exp) 'values)
                              (eq (car exp) 'function))))
                (target-typep object result-type environment))
           object)
          ;; Sequence coercions
          ((target-subtypep result-type 'sequence environment)
           (let* ((elements (%elements object result-type))
                  (result (sequence-from-elements result-type elements (length elements))))
             (unless (target-typep result result-type environment)
               (error 'type-error :datum result :expected-type result-type))
             result))
          ;; CHARACTER coercions
          ((target-subtypep result-type 'character environment)
           (%coerce-character object result-type environment))
          ;; FLOAT coercions
          ((target-subtypep result-type 'float environment)
           (let ((res (coerce-float object
                                    (cond ((target-subtypep result-type 'single-float environment)
                                           'single-float)
                                          ((target-subtypep result-type 'double-float environment)
                                           'double-float)
                                          (t 'float)))))
             (unless (target-typep res result-type environment)
               (error 'type-error :datum object :expected-type result-type))
             res))
          ;; COMPLEX coercions
          ((target-subtypep result-type 'complex environment)
           (let* ((upt (cond ((and (consp exp) (eq (car exp) 'complex) (consp (cdr exp)))
                              (let ((pt (cadr exp)))
                                (cond ((eq pt '*) 't)
                                      (t (target-upgraded-complex-part-type pt environment)))))
                             ((target-subtypep result-type '(complex single-float) environment)
                              'single-float)
                             ((target-subtypep result-type '(complex double-float) environment)
                              'double-float)
                             ((target-subtypep result-type '(complex rational) environment)
                              'rational)
                             (t 't)))
                  (res (cond ((not (typep object 'number))
                              (error 'type-error :datum object :expected-type result-type))
                             ((member upt '(single-float double-float))
                              (complex (coerce-float (realpart object) upt)
                                       (coerce-float (cond ((complexp object) (imagpart object))
                                                           (t 0))
                                                     upt)))
                             ((typep object '(or complex rational)) object)
                             ((eq upt 'rational)
                              (error 'type-error :datum object :expected-type result-type))
                             (t (complex object 0)))))
             (unless (or (typep res 'rational) (target-typep res result-type environment))
               (error 'type-error :datum object :expected-type result-type))
             res))
          ;; FUNCTION coercions
          ((and (not (and (consp exp) (eq (car exp) 'function)))
                (type= result-type 'function environment))
           (cond ((functionp object) object)
                 ((symbolp object)
                  (when (or (special-operator-p object)
                            (%global-macro object))
                    (error 'type-error :datum object :expected-type result-type))
                  (fdefinition object))
                 ((and (consp object)
                       (eq (car object) 'setf)
                       (consp (cdr object))
                       (symbolp (cadr object))
                       (null (cddr object)))
                  (fdefinition object))
                 ((and (consp object) (eq (car object) 'lambda))
                  (eval (list 'function object)))
                 (t
                  (error 'type-error :datum object :expected-type result-type))))
          (t
           (error 'type-error :datum object :expected-type result-type)))))

;;;; Target CL functions

(let ((install '%defun))
  (funcall install 'typep #'target-typep)
  (funcall install 'type-of
    (lambda (object)
      "Return a type specifier for a type of which OBJECT is an element."
      (target-type-of object)))
  (funcall install 'coerce
    (lambda (object result-type)
      "Return OBJECT if it is of RESULT-TYPE, or else OBJECT coerced to it as the
standard says: a sequence with OBJECT's elements, a character, a float, a
complex, or a function."
      (target-coerce object result-type))))

