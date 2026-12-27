(defpackage #:miser-internal/arrays/query
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/kernel/widetags #:miser-internal/arrays/storage)
  (:documentation
   "The predicates and queries of arrays (CLHS 15): ARRAYP, VECTORP, STRINGP, the
bit vector predicates, ARRAY-RANK, ARRAY-DIMENSION, ARRAY-DIMENSIONS,
ARRAY-TOTAL-SIZE, ARRAY-ELEMENT-TYPE, ADJUSTABLE-ARRAY-P, FILL-POINTER, and
ARRAY-DISPLACEMENT."))

(in-package #:miser-internal/arrays/query)

(defun %check-array (object)
  (unless (%typep object ':array)
    (error 'type-error :datum object :expected-type 'array)))

(defun arrayp (object)
  "True if OBJECT is an array."
  (%typep object ':array))

(defun vectorp (object)
  "True if OBJECT is a vector."
  (%typep object ':vector))

(defun simple-vector-p (object)
  "True if OBJECT is a simple vector."
  (= (%type-code object) +widetag-simple-vector+))

(defun simple-string-p (object)
  "True if OBJECT is a simple string."
  (= (%type-code object) +widetag-string+))

(defun stringp (object)
  "True if OBJECT is a string."
  (or (simple-string-p object)
      (and (header-p object) (vectorp object) (eql (array-data-code object) +widetag-string+))))

(defun simple-bit-vector-p (object)
  "True if OBJECT is a simple bit vector."
  (= (%type-code object) +widetag-bit-vector+))

(defun bit-vector-p (object)
  "True if OBJECT is a bit vector."
  (or (simple-bit-vector-p object)
      (and (header-p object) (vectorp object) (eql (array-data-code object) +widetag-bit-vector+))))

(defun array-rank (array)
  "Return the number of dimensions of ARRAY."
  (%check-array array)
  (cond ((header-p array) (%header-info array))
        (t 1)))

(defun array-dimension (array axis-number)
  "Return dimension AXIS-NUMBER of ARRAY."
  (let ((rank (array-rank array)))
    (unless (and (integerp axis-number) (<= 0 axis-number) (< axis-number rank))
      (error 'type-error :datum axis-number :expected-type `(integer 0 (,rank))))
    (cond ((header-p array) (header-dimension array axis-number))
          (t (%header-info array)))))

(defun array-dimensions (array)
  "Return a list of the dimensions of ARRAY."
  (let ((dimensions '()))
    (do ((axis (1- (array-rank array)) (1- axis)))
        ((minusp axis) dimensions)
      (push (array-dimension array axis) dimensions))))

(defun array-total-size (array)
  "Return the number of elements of ARRAY, ignoring any fill pointer."
  (%check-array array)
  (total-size array))

(defun array-element-type (array)
  "Return the type of the elements that ARRAY can hold."
  (%check-array array)
  (code-element-type (array-data-code array)))

(defun adjustable-array-p (array)
  "True if ADJUST-ARRAY can return ARRAY itself, adjusted."
  (%check-array array)
  (not (simple-array-p array)))

(defun array-has-fill-pointer-p (array)
  "True if ARRAY has a fill pointer."
  (%check-array array)
  (and (header-p array) (header-fill-pointer array) t))

(defun fill-pointer (vector)
  "Return the fill pointer of VECTOR."
  (or (and (header-p vector) (header-fill-pointer vector))
      (error 'type-error :datum vector
                         :expected-type '(and vector (satisfies array-has-fill-pointer-p)))))

(defun (setf fill-pointer) (new-fill-pointer vector)
  "Set the fill pointer of VECTOR to NEW-FILL-POINTER."
  (fill-pointer vector)
  (let ((dimension (header-dimension vector 0)))
    (unless (and (integerp new-fill-pointer) (<= 0 new-fill-pointer dimension))
      (error 'type-error :datum new-fill-pointer :expected-type `(integer 0 ,dimension)))
    (setf (header-fill-pointer vector) new-fill-pointer)))

(defun array-displacement (array)
  "Return the array that ARRAY is displaced to and the index offset of ARRAY in it,
or NIL and 0 if ARRAY is not displaced."
  (%check-array array)
  (let ((displacement (and (header-p array) (header-displacement array))))
    (cond ((integerp displacement) (values (header-data array) displacement))
          (t (values nil 0)))))
