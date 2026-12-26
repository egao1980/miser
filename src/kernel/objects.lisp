(defpackage #:miser-internal/kernel/objects
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/kernel/widetags)
  (:import-from #:miser-internal/kernel/defstruct #:find-layout #:layout-of #:layout-includes-p
                #:layout-slots #:slot-description-name #:slot-description-index #:structure-ref
                #:layout-length #:layout-name)
  (:import-from #:miser-internal/kernel/strings #:non-simple-string-p #:simple-string=)
  (:import-from #:miser-internal/conditions/types
                #:condition-type-p #:condition-of-type-p #:condition-type-name #:conditionp)
  (:export
   #:address
   #:mark-specialization
   #:pathname-key-length
   #:allocate-structure)
  (:documentation
   "Equality, functions, and an interim TYPEP and TYPE-OF for the types the
kernel knows, until the type system of src/types/ replaces them, and the
continuable error, with CONTINUE and UPDATE-LAYOUT restarts, of an
incompatible DEFSTRUCT redefinition."))

(in-package #:miser-internal/kernel/objects)

(defun address (object)
  "Return a fixnum that identifies OBJECT by its address while it lives."
  (%primitive 'address object))

;;;; Equality

(defun eq (a b) "True if A and B are the same object." (eq a b))
(defun eql (a b) "True if A and B are EQ, or numbers or characters of the same value and type." (eql a b))
(defun not (object) "True if OBJECT is NIL." (not object))
(defun identity (object) "Return OBJECT." object)

(defun pathname-key-length (layout)
  "Return the number of leading slots that EQUAL and hashing use for a
pathname with LAYOUT. Only logical pathnames use the last slot, VERSION,
for comparison."
  (let ((length (layout-length layout)))
    (if (eq (layout-name layout) 'pathname) (- length 1) length)))

(defun equal (a b)
  "True if A and B are EQL, or conses with EQUAL cars and cdrs, or strings or bit
vectors with the same elements, or pathnames with EQUAL components, ignoring
the version of physical pathnames."
  (cond ((eq a b) t)
        ((and (%typep a ':fixnum) (%typep b ':fixnum)) nil)
        ((eql a b) t)
        ((consp a) (and (consp b) (equal (car a) (car b)) (equal (cdr a) (cdr b))))
        ((vectorp a)
         (cond ((and (simple-string-p a) (simple-string-p b)) (simple-string= a b))
               ((%string-p a) (and (%string-p b) (string= a b)))
               ((bit-vector-p a) (and (bit-vector-p b) (%equal-elements-p a b 'eql)))))
        ((and (%typep a ':structure) (pathnamep a))
         (let ((layout (layout-of a)))
           (and (eq (layout-of b) layout)
                (dotimes (i (pathname-key-length layout) t)
                  (unless (equal (%object-ref-x a (+ i 2)) (%object-ref-x b (+ i 2)))
                    (return nil))))))
        (t nil)))

(defun equalp (a b)
  "True if A and B are EQUAL ignoring the case of characters, numbers of equal
value, or conses, arrays of the same dimensions, structures, or hash tables
with EQUALP elements; pathnames are EQUALP if they are EQUAL."
  (cond ((eq a b) t)
        ((and (%typep a ':fixnum) (%typep b ':fixnum)) nil)
        ((eql a b) t)
        ((characterp a) (and (characterp b) (char-equal a b)))
        ((numberp a) (and (numberp b) (= a b)))
        ((consp a) (and (consp b) (equalp (car a) (car b)) (equalp (cdr a) (cdr b))))
        ((and (%string-p a) (%string-p b)) (string-equal a b))
        ((arrayp a)
         (and (arrayp b)
              (cond ((vectorp a) (vectorp b))
                    (t (equal (array-dimensions a) (array-dimensions b))))
              (%equal-elements-p a b 'equalp)))
        ((pathnamep a) (equal a b))
        ((hash-table-p a)
         (and (hash-table-p b)
              (= (hash-table-count a) (hash-table-count b))
              (eq (hash-table-test a) (hash-table-test b))
              (block compare
                (maphash (lambda (key value)
                           (multiple-value-bind (other found) (gethash key b)
                             (unless (and found (equalp value other))
                               (return-from compare nil))))
                         a)
                t)))
        ((%typep a ':structure)
         (and (%typep b ':structure)
              (eq (layout-of a) (layout-of b))
              (dotimes (i (layout-length (layout-of a)) t)
                (unless (equalp (%object-ref-x a (+ i 2)) (%object-ref-x b (+ i 2)))
                  (return nil)))))
        (t nil)))

(defun %equal-elements-p (a b test)
  "True if the arrays A and B, which are vectors or have the same dimensions,
have the same number of active elements, and TEST is true of each pair."
  (let ((size (cond ((vectorp a) (length a)) (t (array-total-size a)))))
    (and (= size (cond ((vectorp b) (length b)) (t (array-total-size b))))
         (dotimes (i size t)
           (unless (funcall test (row-major-aref a i) (row-major-aref b i))
             (return nil))))))

;;;; Functions

(defun mark-specialization (function descriptor)
  "Attach a VM shortcut to this definition, not to its global name."
  (when (= (%type-code function) +widetag-template+)
    (%object-set function ':template ':flags descriptor)))

(defun functionp (object) "True if OBJECT is a function." (functionp object))

(defun compiled-function-p (object)
  "True if OBJECT is a compiled function; every function is."
  (functionp object))

(defun values (&rest objects) "Return OBJECTS as multiple values." (values-list objects))
(defun values-list (list) "Return the elements of LIST as multiple values." (values-list list))

(defun funcall (function &rest arguments)
  "Call FUNCTION with ARGUMENTS."
  (apply function arguments))

(defun %spread (arguments)
  "Return ARGUMENTS with its last element, a list, spread."
  (cond ((null (cdr arguments)) (car arguments))
        (t (cons (car arguments) (%spread (cdr arguments))))))

(defun apply (function argument &rest arguments)
  "Call FUNCTION with the arguments, the last of which is a list of more."
  (apply function (%spread (cons argument arguments))))

(defun constantly (value)
  "Return a function that returns VALUE."
  (lambda (&rest arguments)
    (declare (ignore arguments))
    value))

(defun complement (function)
  "Return a function that returns the negation of FUNCTION's value."
  (lambda (&rest arguments)
    (not (apply function arguments))))

(defun copy-structure (structure)
  "Return a copy of the structure instance STRUCTURE."
  (unless (%typep structure ':structure)
    (error 'type-error :datum structure :expected-type 'structure-object))
  (miser-internal/kernel/defstruct::%copy-instance structure))

;;;; Redefining structures

(defun %redefine-structure (name same-length-p)
  "Signal that the structure NAME is being redefined incompatibly,
and return :REPLACE or :UPDATE for DEFSTRUCT, by the restart chosen. CONTINUE
gives the structure a new layout, so that the existing instances are no longer
of its type. UPDATE-LAYOUT changes the old layout in place instead, so that
existing instances keep the type and are read through the new slots; it is
offered only if SAME-LENGTH-P, since accessors trust a layout's number of
slots."
  (restart-case
      (error "The structure ~S is being redefined incompatibly with the current definition."
             name)
    (continue ()
      :report (lambda (stream)
                (format stream "Give ~S a new layout; existing instances will no longer ~
                                be of its type."
                        name))
      ':replace)
    (update-layout ()
      :test (lambda (condition)
              (declare (ignore condition))
              same-length-p)
      :report (lambda (stream)
                (format stream "Change the layout of ~S in place; existing instances ~
                                keep its type and are read through the new slots."
                        name))
      ':update)))

(setq miser-internal/kernel/defstruct::*redefinition-handler* '%redefine-structure)

;;;; Load forms

(defun allocate-structure (name)
  "Return a new instance of the structure NAME whose slots are NIL."
  (let* ((layout (find-layout name t))
         (instance (%allocate ':structure-instance (layout-length layout))))
    (%object-set instance ':structure-instance ':layout layout)
    (dotimes (i (layout-length layout) instance)
      (%object-set-x instance (+ i 2) nil))))

(defun make-load-form-saving-slots (object &key (slot-names nil slot-names-p) environment)
  "Return a form that makes an instance of the structure of OBJECT, and a form
that sets its slots named by SLOT-NAMES, or all of them, to the values in
OBJECT, so that loading a compiled file makes an object like OBJECT."
  (declare (ignore environment))
  (let ((layout (layout-of object)))
    (unless layout
      (error "~S is not a structure instance." object))
    (values `(allocate-structure ',(layout-name layout))
            `(setf ,@(mapcan (lambda (slot)
                               (when (or (not slot-names-p)
                                         (member (slot-description-name slot) slot-names))
                                 (let ((index (slot-description-index slot)))
                                   (list `(structure-ref ',object ,index)
                                         `',(structure-ref object index)))))
                             (layout-slots layout))))))


;;;; Types

(defun %integer-range-p (object low high)
  (and (integerp object)
       (or (member low '(* nil)) (>= object (cond ((consp low) (+ (car low) 1)) (t low))))
       (or (member high '(* nil)) (<= object (cond ((consp high) (- (car high) 1)) (t high))))))

(defun %vector-code-p (code)
  (or (= code +widetag-simple-vector+) (= code +widetag-string+)
      (<= +widetag-bit-vector+ code +widetag-double-float-vector+)))

(defun %array-p (object)
  (let ((code (%type-code object)))
    (or (%vector-code-p code) (= code +widetag-array-header+))))

(defun %vector-p (object)
  (let ((code (%type-code object)))
    (or (%vector-code-p code)
        (and (= code +widetag-array-header+) (= (%header-info object) 1)))))

(defun %string-p (object)
  (or (simple-string-p object) (non-simple-string-p object)))

(defun %atomic-typep (object type)
  (case type
    ((t) t)
    ((nil) nil)
    ((null) (null object))
    ((cons) (consp object))
    ((list) (listp object))
    ((atom) (atom object))
    ((symbol) (symbolp object))
    ((keyword) (keywordp object))
    ((boolean) (or (eq object t) (eq object nil)))
    ((function compiled-function) (functionp object))
    ((character base-char) (characterp object))
    ((standard-char) (and (characterp object) (standard-char-p object)))
    ((extended-char) nil)
    ((number) (numberp object))
    ((integer) (integerp object))
    ((fixnum) (%typep object ':fixnum))
    ((bignum) (and (integerp object) (not (%typep object ':fixnum))))
    ((bit) (or (eql object 0) (eql object 1)))
    ((unsigned-byte) (and (integerp object) (>= object 0)))
    ((signed-byte) (integerp object))
    ((rational) (rationalp object))
    ((ratio) (and (rationalp object) (not (integerp object))))
    ((real) (realp object))
    ((float) (floatp object))
    ((single-float short-float) (%typep object ':single-float))
    ((double-float long-float) (%typep object ':double-float))
    ((complex) (complexp object))
    ((string base-string) (%string-p object))
    ((simple-string simple-base-string) (simple-string-p object))
    ((simple-vector) (simple-vector-p object))
    ((vector) (%vector-p object))
    ((simple-array) (let ((code (%type-code object)))
                      (or (%vector-code-p code)
                          (and (= code +widetag-array-header+)
                               (null (%object-ref object ':array-header ':displacement))))))
    ((array) (%array-p object))
    ((sequence) (or (listp object) (%vector-p object)))
    ((bit-vector) (= (%type-code object) +widetag-bit-vector+))
    ((simple-bit-vector) (= (%type-code object) +widetag-bit-vector+))
    ((structure-object) (%typep object ':structure))
    (otherwise
     (let ((layout (and (symbolp type) (find-layout type))))
       (cond (layout (let ((actual (layout-of object)))
                       (and actual (layout-includes-p actual layout))))
             ((condition-type-p type) (condition-of-type-p object type))
             (t (error "~S is not a type that the kernel knows." type)))))))

(defun typep (object type &optional environment)
  "True if OBJECT is of TYPE."
  (declare (ignore environment))
  (cond ((atom type) (%atomic-typep object type))
        (t (let ((arguments (cdr type)))
             (case (car type)
               ((or) (dolist (type arguments nil)
                       (when (typep object type)
                         (return t))))
               ((and) (dolist (type arguments t)
                        (unless (typep object type)
                          (return nil))))
               ((not) (not (typep object (car arguments))))
               ((member) (and (member object arguments) t))
               ((eql) (eql object (car arguments)))
               ((satisfies) (and (funcall (car arguments) object) t))
               ((integer) (%integer-range-p object (car arguments) (car (cdr arguments))))
               ((mod) (%integer-range-p object 0 (list (car arguments))))
               ((unsigned-byte)
                (%integer-range-p object 0 (cond ((member (car arguments) '(nil *)) '*)
                                                 (t (- (ash 1 (car arguments)) 1)))))
               ((signed-byte)
                (cond ((member (car arguments) '(nil *)) (integerp object))
                      (t (let ((half (ash 1 (- (car arguments) 1))))
                           (%integer-range-p object (- half) (- half 1))))))
               ((cons) (and (consp object)
                            (or (member (car arguments) '(nil *))
                                (typep (car object) (car arguments)))
                            (or (member (car (cdr arguments)) '(nil *))
                                (typep (cdr object) (car (cdr arguments))))))
               ((function) (functionp object))
               ((values) (typep object (car arguments)))
               (otherwise (%atomic-typep object (car type))))))))

(defun type-of (object)
  "Return a type of which OBJECT is an instance."
  (let ((code (%type-code object)))
    (cond ((null object) 'null)
          ((eq object t) 'boolean)
          ((= code +type-code-fixnum+) (cond ((or (eql object 0) (eql object 1)) 'bit)
                                             (t 'fixnum)))
          ((= code +type-code-cons+) 'cons)
          ((= code +type-code-character+) 'character)
          ((or (= code +type-code-flonum+) (= code +widetag-double-float+)) 'double-float)
          ((= code +type-code-single-float+) 'single-float)
          ((= code +widetag-symbol+) (cond ((keywordp object) 'keyword) (t 'symbol)))
          ((= code +widetag-bignum+) 'bignum)
          ((= code +widetag-ratio+) 'ratio)
          ((= code +widetag-string+) 'simple-string)
          ((= code +widetag-simple-vector+) 'simple-vector)
          ((functionp object) 'compiled-function)
          ((conditionp object) (condition-type-name object))
          ((%typep object ':structure) (layout-name (layout-of object)))
          (t t))))
