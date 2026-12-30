(defpackage #:miser-internal/types/deftype
  (:use #:cl #:miser-internal/kernel/widetags)
  (:local-nicknames (#:defstruct #:miser-internal/kernel/defstruct))
  (:import-from #:miser-internal/kernel/primitives
                #:%typep
                #:%type-code
                #:%header-info
                #:%object-ref
                #:%object-ref-x
                #:%primitive
                #:%struct-typep)
  (:import-from #:miser-internal/kernel/early-macros
                #:macro-expander
                #:check-package-lock)
  (:export
   #:*deftype-epoch*
   #:bump-type-epoch
   #:%symbol-get
   #:%deftype
   #:type-expander
   #:type-expand-1
   #:type-expand
   #:known-vector-widetag
   #:array-of-type-p
   #:cached-typep
   #:expand-typep
   #:string-array-p)
  (:documentation
   "Type specifier expansion, the DEFTYPE macro, and the compiler macro of TYPEP,
for host and target.

The compiler macro open-codes (typep object 'type) with VM instructions for
the standard types that have them, structure types, and the compound types
built from them. It leaves possible class names to CACHED-TYPEP, defined by
CLOS, and calls TYPEP for the rest. It needs only type expansion
and the structure descriptions that DEFSTRUCT records at compile time as well
as load time, so the cross-compiler, which loads this file, expands TYPEP
from the first file it compiles just as Miser does, and the expansions run
before the rest of the type system is loaded."))

(in-package #:miser-internal/types/deftype)

;;;; Derived type expander table

(defvar *deftype-epoch* 0
  "Monotonic counter incremented whenever a derived type is defined.")

(defun %symbol-get (symbol indicator)
  "Fast EQ property lookup on SYMBOL's plist."
  #-miser-xc-host
  (when (%typep symbol ':symbol)
    (do ((plist (%object-ref symbol ':symbol ':plist) (cddr plist)))
        ((null plist) nil)
      (when (eq (car plist) indicator)
        (return (cadr plist)))))
  #+miser-xc-host
  (and (symbolp symbol) (get symbol indicator)))

(defun bump-type-epoch ()
  "Advance *DEFTYPE-EPOCH*, atomically on target Miser."
  #+miser
  (loop
    (let* ((old (%object-ref '*deftype-epoch* ':symbol ':value))
           (new (+ old 1)))
      (when (eql (%primitive 'cas-symbol-value '*deftype-epoch* old new) old)
        (return new))))
  #-miser
  (incf *deftype-epoch*))

(defun %deftype (name expander)
  "Register EXPANDER as the DEFTYPE expander function for the symbol NAME."
  (check-package-lock "Defining the type" name)
  (setf (get name '%type-expander) expander)
  (bump-type-epoch)
  name)

(defun type-expander (name)
  "Return the DEFTYPE expander function for the symbol NAME, or NIL."
  (%symbol-get name '%type-expander))

(defun type-expand-1 (type-specifier &optional environment)
  "Expand TYPE-SPECIFIER once if it is a derived type specifier.
Return the expanded specifier and T if expanded, or TYPE-SPECIFIER and NIL."
  (cond ((symbolp type-specifier)
         (let ((expander (type-expander type-specifier)))
           (cond (expander
                  (values (funcall expander (list type-specifier) environment) t))
                 (t
                  (values type-specifier nil)))))
        ((and (consp type-specifier) (symbolp (car type-specifier)))
         (let ((expander (type-expander (car type-specifier))))
           (cond (expander
                  (values (funcall expander type-specifier environment) t))
                 (t
                  (values type-specifier nil)))))
        (t
         (values type-specifier nil))))

(defun type-expand (type-specifier &optional environment)
  "Repeatedly expand TYPE-SPECIFIER until it is no longer a derived type specifier.
Return the expanded specifier and T if any expansion occurred, else NIL."
  (let ((current type-specifier)
        (expanded-any nil))
    (loop
      (multiple-value-bind (next expanded-p)
          (type-expand-1 current environment)
        (cond (expanded-p
               (setq current next)
               (setq expanded-any t))
              (t
               (return (values current expanded-any))))))))

;;;; DEFTYPE

(defun %deftype-lambda-list (lambda-list)
  "Return the DEFTYPE LAMBDA-LIST as a macro lambda list, by giving the &OPTIONAL
and &KEY parameters without a default, in it and in the lambda lists nested in
it, the default *."
  (let ((state nil))
    (labels ((nested (pattern)
               (cond ((consp pattern) (%deftype-lambda-list pattern))
                     (t pattern)))
             (parameter (item)
               (let ((spec (cond ((consp item) (car item)) (t item))))
                 (cons (cond ((and (eq state '&key) (consp spec))
                              (list (car spec) (nested (car (cdr spec)))))
                             (t (nested spec)))
                       (cond ((and (consp item) (cdr item)) (cdr item))
                             (t (list ''*))))))
             (rewrite (tail)
               (cond ((atom tail) tail)
                     ((member (car tail) '(&whole &environment))
                      (list* (car tail) (car (cdr tail)) (rewrite (cdr (cdr tail)))))
                     (t
                      (let ((item (car tail)))
                        (cons (cond ((member item lambda-list-keywords) (setq state item))
                                    ((member state '(&optional &key)) (parameter item))
                                    ((eq state '&aux) item)
                                    (t (nested item)))
                              (rewrite (cdr tail))))))))
      (rewrite lambda-list))))

(defun %deftype-expander (name lambda-list body)
  "Return a form for the expander of the type NAME that DEFTYPE defines."
  (macro-expander name (%deftype-lambda-list lambda-list) body))
(defmacro deftype (name lambda-list &body body)
  "Define NAME as a derived type specifier available at compile time and load time."
  (list 'eval-when '(:compile-toplevel :load-toplevel :execute)
        (list '%deftype (list 'quote name) (%deftype-expander name lambda-list body))))

(defmacro %define-derived-type (name lambda-list &body body)
  "Define the standard type NAME as DEFTYPE does. The host loads this file, and
there DEFTYPE is MISER-XC's, which leaves the types of COMMON-LISP alone."
  (list 'eval-when '(:compile-toplevel :load-toplevel :execute)
        (list '%deftype (list 'quote name) (%deftype-expander name lambda-list body))))

;;;; Standard derived type specifiers

(%define-derived-type boolean ()
  '(member t nil))

(%define-derived-type bit ()
  '(integer 0 1))

(%define-derived-type mod (n)
  (unless (and (integerp n) (plusp n))
    (error "Invalid MOD type specifier bound: ~S" n))
  (list 'integer 0 (1- n)))

(%define-derived-type signed-byte (&optional (s '*))
  (cond ((eq s '*) 'integer)
        ((and (integerp s) (plusp s))
         (let ((low (ash -1 (1- s))))
           (list 'integer low (lognot low))))
        (t (error "Invalid SIGNED-BYTE size: ~S" s))))

(%define-derived-type unsigned-byte (&optional (s '*))
  (cond ((eq s '*) '(integer 0 *))
        ((and (integerp s) (plusp s))
         (list 'integer 0 (lognot (ash -1 s))))
        (t (error "Invalid UNSIGNED-BYTE size: ~S" s))))

(%define-derived-type fixnum ()
  `(integer ,most-negative-fixnum ,most-positive-fixnum))

(%define-derived-type bignum ()
  '(and integer (not fixnum)))

(%define-derived-type short-float (&optional (low '* low-p) (high '* high-p))
  (cond ((or low-p high-p) `(single-float ,low ,high))
        (t 'single-float)))

(%define-derived-type long-float (&optional (low '* low-p) (high '* high-p))
  (cond ((or low-p high-p) `(double-float ,low ,high))
        (t 'double-float)))

(%define-derived-type base-char ()
  'character)

(%define-derived-type extended-char ()
  'nil)

(%define-derived-type atom ()
  '(not cons))

(%define-derived-type list ()
  '(or null cons))

(%define-derived-type sequence ()
  '(or list vector))

(%define-derived-type vector (&optional (element-type '*) (size '*))
  `(array ,element-type (,size)))

(%define-derived-type simple-vector (&optional (size '*))
  `(simple-array t (,size)))

(%define-derived-type string (&optional (size '*))
  `(array character (,size)))

(%define-derived-type base-string (&optional (size '*))
  `(array character (,size)))

(%define-derived-type simple-string (&optional (size '*))
  `(simple-array character (,size)))

(%define-derived-type simple-base-string (&optional (size '*))
  `(simple-array character (,size)))

(%define-derived-type bit-vector (&optional (size '*))
  `(array bit (,size)))

(%define-derived-type simple-bit-vector (&optional (size '*))
  `(simple-array bit (,size)))

(%define-derived-type compiled-function ()
  'function)

;;;; TYPEP of constant types

(defparameter *type-classes*
  '((fixnum . :fixnum) (cons . :cons) (list . :list) (null . :null) (symbol . :symbol)
    (function . :function) (compiled-function . :function) (character . :character)
    (base-char . :character) (single-float . :single-float) (short-float . :single-float)
    (double-float . :double-float) (long-float . :double-float) (integer . :integer)
    (number . :number)
    (simple-vector . :simple-vector) (simple-string . :simple-string)
    (simple-base-string . :simple-string) (array . :array) (vector . :vector))
  "The types that the TYPEP-CLASS instruction tests, as (type . type class).")

(defparameter *vector-widetags*
  `((t . ,+widetag-simple-vector+) (character . ,+widetag-string+)
    (base-char . ,+widetag-string+) (standard-char . ,+widetag-string+)
    (bit . ,+widetag-bit-vector+) (fixnum . ,+widetag-s64-vector+)
    ((unsigned-byte 8) . ,+widetag-u8-vector+) ((signed-byte 8) . ,+widetag-s8-vector+)
    ((unsigned-byte 16) . ,+widetag-u16-vector+) ((signed-byte 16) . ,+widetag-s16-vector+)
    ((unsigned-byte 32) . ,+widetag-u32-vector+) ((signed-byte 32) . ,+widetag-s32-vector+)
    ((unsigned-byte 64) . ,+widetag-u64-vector+) ((signed-byte 64) . ,+widetag-s64-vector+)
    (single-float . ,+widetag-single-float-vector+)
    (short-float . ,+widetag-single-float-vector+)
    (double-float . ,+widetag-double-float-vector+)
    (long-float . ,+widetag-double-float-vector+))
  "Element types whose upgraded element type is known without the type system,
and the widetag of their simple vectors, as (element-type . widetag).")

(defun %class-test (object type)
  "Return a test of whether the value of the form OBJECT is of TYPE if TYPE is a
symbol that might name a class when the test runs, or else NIL."
  ;; The built-in tests know the other names of COMMON-LISP. The host expander
  ;; must make the same choice as the target's.
  (and #.(not (member ':clos miser-internal/build-order:*omitted-features*))
       (symbolp type)
       (not (type-expander type))
       (or (not (eq type (find-symbol (symbol-name type) (find-package '#:common-lisp))))
           (member type '(stream structure-object class standard-class generic-function
                          standard-generic-function method standard-method)))
       `(cached-typep ,object ',type (load-time-value (list nil)))))

(defun %typep-call (var type)
  "Return a call that tests whether the value of VAR is of TYPE, one of TYPEP that
the compiler macro of TYPEP leaves alone unless TYPE may name a class."
  (or (%class-test var type)
      `(funcall 'typep ,var ',type)))

(defun %widetag-test (var &rest widetags)
  `(or ,@(mapcar (lambda (widetag) `(eq (%type-code ,var) ,widetag)) widetags)))

(defconstant +first-dimension+
  #.(1+ (miser-internal/layout:object-slot-index 'miser-internal/layout::array-header
                                                 'miser-internal/layout::displacement))
  "The word number of an array header's first dimension.")

(defun array-of-type-p (object code dimensions simple)
  "True if OBJECT is an array, a simple one if SIMPLE, whose data vector has the
widetag CODE, or any if CODE is T, or none, the element type being NIL, if CODE
is NIL. DIMENSIONS is *, a rank, or a list of dimensions, each * or a number."
  #+miser-xc-host (list object code dimensions simple)
  #-miser-xc-host
  (let ((type (%type-code object)))
    (cond ((eq type +widetag-array-header+)
           (let ((rank (%header-info object)))
             (and (or (null simple) (null (%object-ref object ':array-header ':displacement)))
                  (cond ((eq dimensions '*) t)
                        ((%typep dimensions ':fixnum) (eq rank dimensions))
                        (t (do ((axis 0 (1+ axis))
                                (rest dimensions (cdr rest)))
                               ((null rest) (eq axis rank))
                             (unless (and (< axis rank)
                                          (or (eq (car rest) '*)
                                              (eql (car rest)
                                                   (%object-ref-x object (+ +first-dimension+ axis)))))
                               (return nil)))))
                  (or (eq code t)
                      (do ((data (%object-ref object ':array-header ':data)
                                 (%object-ref data ':array-header ':data)))
                          ((not (eq (%type-code data) +widetag-array-header+))
                           (cond (data (eq (%type-code data) code))
                                 (t (null code)))))))))
          ((%typep object ':vector)
           (and (or (eq code t) (eq type code))
                (or (eq dimensions '*)
                    (eq dimensions 1)
                    (and (consp dimensions) (null (cdr dimensions))
                         (or (eq (car dimensions) '*)
                             (eql (car dimensions) (%header-info object)))))))
          (t nil))))

(defun string-array-p (object)
  "True if OBJECT is a string. The compiler knows this function as a test, as it
knows STRINGP."
  (array-of-type-p object +widetag-string+ 1 nil))

(defun %structure-name-p (name)
  "True if NAME names a structure type whose objects are those that STRUCT-TYPEP
recognizes: not STRUCTURE-OBJECT or STREAM, whose types include objects of
other kinds."
  (let ((description (get name 'defstruct::structure-description)))
    (and description
         (null (getf description ':type))
         (null (type-expander name))
         (not (member name '(structure-object stream))))))

(defun %symbol-test (var name)
  "Return a form that tests whether the value of the variable VAR is of the type
NAME, a symbol, without expanding NAME, or NIL."
  (let ((class (cdr (assoc name *type-classes*))))
    (cond (class `(%typep ,var ',class))
          (t (case name
               ((t) t)
               ((nil extended-char) ''nil)
               ((atom) `(not (%typep ,var ':cons)))
               ((boolean) `(or (eq ,var 't) (eq ,var 'nil)))
               ((bit) `(or (eql ,var 0) (eql ,var 1)))
               ((keyword) `(keywordp ,var))
               ((sequence) `(or (%typep ,var ':list) (%typep ,var ':vector)))
               ((string base-string)
                `(or ,(%widetag-test var +widetag-string+)
                     (and ,(%widetag-test var +widetag-array-header+) (string-array-p ,var))))
               ((bit-vector) (%array-test var '(bit 1) nil nil))
               ((simple-array) (%array-test var '() t nil))
               ((simple-bit-vector) (%widetag-test var +widetag-bit-vector+))
               ((miser-ext:weak-pointer) (%widetag-test var +widetag-weak-pointer+))
               ((miser-ext:weak-vector) (%widetag-test var +widetag-weak-vector+))
               ((bignum) (%widetag-test var +widetag-bignum+))
               ((ratio) (%widetag-test var +widetag-ratio+))
               ((rational) `(or (%typep ,var ':integer) ,(%widetag-test var +widetag-ratio+)))
               ((float) `(or (%typep ,var ':single-float) (%typep ,var ':double-float)))
               ((real) `(or ,(%symbol-test var 'rational) ,(%symbol-test var 'float)))
               ((complex) (%widetag-test var +widetag-complex-rational+
                                         +widetag-complex-single-float+
                                         +widetag-complex-double-float+))
               ((standard-object)
                (%widetag-test var +widetag-standard-instance+ +widetag-funcallable-instance+))
               ((condition)
                (let* ((package (find-package "MISER-INTERNAL/CONDITIONS/TYPES"))
                       (name (and package (find-symbol "%CONDITION" package))))
                  (and name (%structure-name-p name) `(%struct-typep ,var ',name))))
               (otherwise
                (and (%structure-name-p name) `(%struct-typep ,var ',name))))))))

(defun %integer-bound (bound step)
  "Return the integer that BOUND, an inclusive bound of an INTEGER type or an
exclusive one moved by STEP, includes, or * if it is *, or else NIL."
  (cond ((or (eq bound '*) (integerp bound)) bound)
        ((and (consp bound) (integerp (car bound)) (null (cdr bound))) (+ (car bound) step))
        (t nil)))

(defun %integer-test (var low high)
  "Return a test of whether the value of the variable VAR is an integer from LOW
to HIGH, each an integer or *. It compares fixnums inline and bignums with the
INTEGER-COMPARE primitive, which generic comparison reaches only through a trap."
  (when (and (eql low #x-8000000000000000) (eql high #x7fffffffffffffff))
    (return-from %integer-test `(%typep ,var ':s64)))
  (when (eql low 0)
    (let ((class (case high
                   ((#xff) ':u8)
                   ((#xffff) ':u16)
                   ((#xffffffff) ':u32)
                   ((#xffffffffffffffff) ':u64))))
      (when class
        (return-from %integer-test `(%typep ,var ',class)))))
  (flet ((fixnum-bound-p (bound)
           (and (integerp bound) (<= most-negative-fixnum bound most-positive-fixnum))))
    (cond ((and (eq low '*) (eq high '*)) `(%typep ,var ':integer))
          ((and (fixnum-bound-p low) (fixnum-bound-p high))
           `(and (%typep ,var ':fixnum) (>= ,var ,low) (<= ,var ,high)))
          (t
           `(cond ((%typep ,var ':fixnum)
                   ,(and (not (and (integerp low) (> low most-positive-fixnum)))
                         (not (and (integerp high) (< high most-negative-fixnum)))
                         `(and ,@(and (fixnum-bound-p low) `((>= ,var ,low)))
                               ,@(and (fixnum-bound-p high) `((<= ,var ,high))))))
                  ((%typep ,var ':integer)
                   (and ,@(and (integerp low)
                               `((>= (%primitive 'integer-compare ,var ,low) 0)))
                        ,@(and (integerp high)
                               `((<= (%primitive 'integer-compare ,var ,high) 0))))))))))

(defun %part-tests (var types env)
  "Return the tests of the car and cdr of the cons VAR against TYPES, the
arguments of a CONS type."
  (let ((tests '()))
    (mapc (lambda (accessor type)
            (unless (member type '(* t))
              (let ((part (gensym (symbol-name accessor))))
                (push `(let ((,part (,accessor ,var)))
                         ,(or (%type-test part type env) (%typep-call part type)))
                      tests))))
          '(car cdr) types)
    (nreverse tests)))

(defun %array-test (var args simple env)
  "Return a test of whether the value of the variable VAR is an array, a simple one
if SIMPLE, of ARGS, the element type and dimensions of the type, or NIL."
  (let* ((element-type (cond (args (car args)) (t '*)))
         (dimensions (cond ((cdr args) (cadr args)) (t '*)))
         (code (cond ((eq element-type '*) t)
                     (t (%vector-widetag element-type env))))
         (vectorp (or (eql dimensions 1) (equal dimensions '(*)))))
    (cond ((or (cddr args)
               (not (or code (null element-type)))
               (not (or (eq dimensions '*)
                        (typep dimensions '(integer 0 1023))
                        (and (listp dimensions)
                             (every (lambda (dimension)
                                      (or (eq dimension '*) (typep dimension '(integer 0))))
                                    dimensions)))))
           nil)
          ((and vectorp (integerp code))
           (cond (simple (%widetag-test var code))
                 (t `(or ,(%widetag-test var code)
                         (and ,(%widetag-test var +widetag-array-header+)
                              (array-of-type-p ,var ,code 1 nil))))))
          ((and simple (integerp code) (consp dimensions) (null (cdr dimensions)))
           `(and ,(%widetag-test var code)
                 (= (%header-info ,var) ,(car dimensions))))
          (t `(array-of-type-p ,var ,code ',(cond (vectorp 1) (t dimensions)) ,simple)))))

(defun %bounds-test (var head args)
  "Return a test of whether the value of VAR is of the number type HEAD, without
INTEGER, and between the bounds ARGS, or NIL."
  (flet ((bound-test (bound inclusive exclusive)
           (cond ((eq bound '*) t)
                 ((typep bound head) `(,inclusive ,var ',bound))
                 ((and (consp bound) (null (cdr bound)) (typep (car bound) head))
                  `(,exclusive ,var ',(car bound))))))
    (let ((low (bound-test (cond (args (car args)) (t '*)) '>= '>))
          (high (bound-test (cond ((cdr args) (cadr args)) (t '*)) '<= '<)))
      (and low high (null (cddr args))
           ;; Without a bound, TYPEP still keeps out a NaN, which fails any comparison.
           (not (and (eq low t) (eq high t)))
           `(and ,(%symbol-test var head) ,low ,high)))))

(defun %compound-test (var type env)
  "Return a form that tests whether the value of the variable VAR is of the
compound type TYPE, without expanding TYPE, or NIL."
  (let ((head (car type))
        (args (cdr type)))
    (unless (and (listp args) (null (cdr (last args))))
      (return-from %compound-test nil))
    (case head
      ((eql) (and args (null (cdr args)) `(eql ,var ',(car args))))
      ((member) `(or ,@(mapcar (lambda (object) `(eql ,var ',object)) args)))
      ((satisfies)
       (and args (null (cdr args)) (car args) (symbolp (car args))
            `(and (funcall ',(car args) ,var) t)))
      ((not)
       (let ((test (and args (null (cdr args))
                        (or (%type-test var (car args) env) (%class-test var (car args))))))
         (and test `(not ,test))))
      ((and or)
       (let ((tests (mapcar (lambda (type) (or (%type-test var type env) (%class-test var type))) args)))
         (and (some 'identity tests)
              `(,head ,@(mapcar (lambda (test type) (or test (%typep-call var type)))
                                tests args)))))
      ((cons)
       (and (null (cddr args))
            `(and (%typep ,var ':cons) ,@(%part-tests var args env))))
      ((complex)
       ;; A complex number has one of three representations, by the format
       ;; of its parts. These part types need no analysis to tell which.
       (and args (null (cdr args))
            (case (car args)
              ((double-float long-float) (%widetag-test var +widetag-complex-double-float+))
              ((single-float short-float) (%widetag-test var +widetag-complex-single-float+))
              ((float) (%widetag-test var +widetag-complex-single-float+
                                      +widetag-complex-double-float+))
              ((rational integer) (%widetag-test var +widetag-complex-rational+))
              ((real) (%symbol-test var 'complex)))))
      ((integer)
       (let ((low (%integer-bound (cond (args (car args)) (t '*)) 1))
             (high (%integer-bound (cond ((cdr args) (cadr args)) (t '*)) -1)))
         (and low high (null (cddr args))
              (%integer-test var low high))))
      ((single-float double-float float rational real) (%bounds-test var head args))
      ((array simple-array) (%array-test var args (eq head 'simple-array) env))
      (otherwise nil))))

(defun %expand-until (function type env)
  "Return the first true value of FUNCTION of TYPE and of its successive
expansions, or NIL."
  (loop
    (let ((value (funcall function type)))
      (when value
        (return value)))
    (multiple-value-bind (expansion expandedp) (type-expand-1 type env)
      (unless expandedp
        (return nil))
      (setq type expansion))))

(defun known-vector-widetag (element-type)
  "The widetag for a known vector element type, without running any type expanders."
  (cdr (assoc element-type *vector-widetags* :test 'equal)))

(defun %vector-widetag (element-type env)
  "Return the widetag of the simple vectors of element type ELEMENT-TYPE, if
*VECTOR-WIDETAGS* tells it, or NIL."
  (%expand-until 'known-vector-widetag element-type env))

(defun %type-test (var type env)
  "Return a form that tests whether the value of the variable VAR is of TYPE,
with VM instructions where they tell and calls of TYPEP elsewhere, or NIL if
no part of TYPE has a test of its own."
  (%expand-until (lambda (type)
                   (cond ((symbolp type) (%symbol-test var type))
                         ((consp type) (%compound-test var type env))))
                 type env))

(defun %expand-typep (object type env)
  (let* ((var (gensym "OBJECT"))
         (test (%type-test var type env)))
    (cond (test `(let ((,var ,object)) ,test))
          (t (%class-test object type)))))

(defun expand-typep (object-form type-specifier &optional environment)
  "Return a form that tests whether the value of OBJECT-FORM is of the type
TYPE-SPECIFIER, open-coded as the compiler macro of TYPEP does, or else a call
of TYPEP."
  (or (%expand-typep object-form type-specifier environment)
      `(typep ,object-form ',type-specifier)))

(define-compiler-macro typep (&whole form object type &optional environment
                              &environment env)
  (or (and (null environment)
           (consp type) (eq (car type) 'quote) (consp (cdr type)) (null (cddr type))
           (ignore-errors (%expand-typep object (cadr type) env)))
      form))

