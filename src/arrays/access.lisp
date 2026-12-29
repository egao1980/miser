(defpackage #:miser-internal/arrays/access
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/arrays/storage)
  (:import-from #:miser-internal/kernel/widetags #:+widetag-bit-vector+)
  #+miser (:import-from #:miser-internal/kernel/objects #:mark-specialization)
  (:documentation
   "Access to the elements of arrays (CLHS 15): AREF, ROW-MAJOR-AREF,
ARRAY-ROW-MAJOR-INDEX, ARRAY-IN-BOUNDS-P, SVREF, SCHAR, CHAR, BIT, and SBIT, and
their SETF functions.

The AREF1 and SET-AREF1 instructions, %AREF1 and %SET-AREF1 in Lisp, reach the
elements of any vector through its data and displacement, so an access with
one subscript is one instruction; other arrays compute a row-major index and
use their data vector. Compiler macros direct BIT and SBIT with one subscript,
and AREF with two, to fixed-arity functions without building a list."))

(in-package #:miser-internal/arrays/access)

(defun %wrong-subscripts (array count)
  (error "~D subscripts given for an array of rank ~D: ~S" count (array-rank array) array))

(defun %subscript-error (subscript dimension)
  "Signal a type error: SUBSCRIPT is not a subscript of an axis of DIMENSION."
  (error 'type-error :datum subscript :expected-type `(integer 0 (,dimension))))

(defun %row-major-index (array subscripts)
  "Return the row-major index in ARRAY of the list SUBSCRIPTS, signaling an error
unless they are valid."
  (unless (= (length subscripts) (array-rank array))
    (%wrong-subscripts array (length subscripts)))
  (let ((index 0)
        (axis 0))
    (dolist (subscript subscripts index)
      (let ((dimension (array-dimension array axis)))
        (unless (and (integerp subscript) (<= 0 subscript) (< subscript dimension))
          (%subscript-error subscript dimension))
        (setq index (+ (* index dimension) subscript)
              axis (1+ axis))))))

(defun %check-row-major-index (array index)
  (let ((size (array-total-size array)))
    (unless (and (integerp index) (<= 0 index) (< index size))
      (error 'type-error :datum index :expected-type `(integer 0 (,size))))))

(defun %row-major-ref (array index)
  (multiple-value-bind (data offset) (array-data array)
    (%aref1 data (+ offset index))))

(defun %row-major-set (value array index)
  (multiple-value-bind (data offset) (array-data array)
    (%set-aref1 data (+ offset index) value)))

(defun array-row-major-index (array &rest subscripts)
  "Return the index in row-major order of the element of ARRAY at SUBSCRIPTS."
  (declare (%trusted-dynamic-extent subscripts))
  (%row-major-index array subscripts))

(defun array-in-bounds-p (array &rest subscripts)
  "True if SUBSCRIPTS are valid subscripts of ARRAY."
  (unless (= (length subscripts) (array-rank array))
    (%wrong-subscripts array (length subscripts)))
  (let ((axis 0))
    (dolist (subscript subscripts t)
      (unless (integerp subscript)
        (error 'type-error :datum subscript :expected-type 'integer))
      (unless (and (<= 0 subscript) (< subscript (array-dimension array axis)))
        (return nil))
      (setq axis (1+ axis)))))

(defun aref (array &rest subscripts)
  "Return the element of ARRAY at SUBSCRIPTS."
  (declare (%trusted-dynamic-extent subscripts))
  (cond ((and (vectorp array) (consp subscripts) (null (cdr subscripts)))
         (%aref1 array (car subscripts)))
        (t (%row-major-ref array (%row-major-index array subscripts)))))

(defun (setf aref) (new-element array &rest subscripts)
  "Store NEW-ELEMENT in ARRAY at SUBSCRIPTS."
  (declare (%trusted-dynamic-extent subscripts))
  (cond ((and (vectorp array) (consp subscripts) (null (cdr subscripts)))
         (%set-aref1 array (car subscripts) new-element))
        (t (%row-major-set new-element array (%row-major-index array subscripts)))))

(declaim (inline %rank-2-data))
(defun %rank-2-data (array row column)
  "Return the data vector and index for ROW and COLUMN of ARRAY. Check the
subscripts separately: an invalid column could otherwise index another row."
  (unless (and (header-p array) (= (%header-info array) 2))
    (%wrong-subscripts array 2))
  (let ((rows (header-dimension array 0))
        (columns (header-dimension array 1)))
    (unless (and (integerp row) (<= 0 row) (< row rows))
      (%subscript-error row rows))
    (unless (and (integerp column) (<= 0 column) (< column columns))
      (%subscript-error column columns))
    (let ((index (+ (* row columns) column)))
      (cond ((integerp (header-displacement array))
             (multiple-value-bind (data offset) (array-data array)
               (values data (+ offset index))))
            (t (values (header-data array) index))))))

(defun %aref-2 (array row column)
  (multiple-value-bind (data index) (%rank-2-data array row column)
    (%aref1 data index)))

(defun %set-aref-2 (new-element array row column)
  (multiple-value-bind (data index) (%rank-2-data array row column)
    (%set-aref1 data index new-element)))

;; A single opcode describes the vector access after both axis checks.
#+miser
(mark-specialization #'%aref-2 '#(#.(miser-internal/layout:opcode 'miser-internal/layout::aref1)))
#+miser
(mark-specialization #'%set-aref-2 '#(#.(miser-internal/layout:opcode 'miser-internal/layout::set-aref1)))

#+miser
(define-compiler-macro aref (&whole form &rest arguments)
  (if (= (length arguments) 3) (cons '%aref-2 arguments) form))

#+miser
(define-compiler-macro (setf aref) (&whole form &rest arguments)
  (if (= (length arguments) 4) (cons '%set-aref-2 arguments) form))

(declaim (inline %row-major-vector))
(defun %row-major-vector (array index)
  ;; An undisplaced array owns a data vector of exactly its total size.
  ;; Leave invalid indices to the ordinary row-major error path.
  (cond ((%typep array ':vector) array)
        ((and (header-p array) (not (integerp (header-displacement array))))
         (let ((data (header-data array)))
           (and data (integerp index) (<= 0 index) (< index (%header-info data)) data)))))

(defun row-major-aref (array index)
  "Return the element of ARRAY at INDEX in row-major order."
  (let ((vector (%row-major-vector array index)))
    (cond (vector (%aref1 vector index))
          (t (%check-row-major-index array index)
             (%row-major-ref array index)))))

(defun (setf row-major-aref) (new-element array index)
  "Store NEW-ELEMENT in ARRAY at INDEX in row-major order."
  (let ((vector (%row-major-vector array index)))
    (cond (vector (%set-aref1 vector index new-element))
          (t (%check-row-major-index array index)
             (%row-major-set new-element array index)))))

(defun %check-type (object type predicate)
  (unless (funcall predicate object)
    (error 'type-error :datum object :expected-type type)))

(defun svref (simple-vector index)
  "Return the element of SIMPLE-VECTOR at INDEX."
  (%check-type simple-vector 'simple-vector 'simple-vector-p)
  (%aref1 simple-vector index))

(defun (setf svref) (new-element simple-vector index)
  "Store NEW-ELEMENT in SIMPLE-VECTOR at INDEX."
  (%check-type simple-vector 'simple-vector 'simple-vector-p)
  (%set-aref1 simple-vector index new-element))

(defun schar (string index)
  "Return the character of the simple string STRING at INDEX."
  (%check-type string 'simple-string 'simple-string-p)
  (%aref1 string index))

(declaim (inline (setf schar)))
(defun (setf schar) (new-character string index)
  "Store NEW-CHARACTER in the simple string STRING at INDEX."
  (unless (simple-string-p string)
    (error 'type-error :datum string :expected-type 'simple-string))
  (%set-aref1 string index new-character))

(defun char (string index)
  "Return the character of STRING at INDEX, ignoring any fill pointer."
  (cond ((simple-string-p string) (schar string index))
        (t (%check-type string 'string 'stringp)
           (%aref1 string index))))

(defun (setf char) (new-character string index)
  "Store NEW-CHARACTER in STRING at INDEX."
  (%check-type string 'string 'stringp)
  (%set-aref1 string index new-character))

(defun %simple-bit-array-p (object)
  (and (simple-array-p object) (bit-array-p object)))

(defun %not-bit-vector (bit-array expected predicate)
  (%check-type bit-array expected predicate)
  (%wrong-subscripts bit-array 1))

(declaim (inline %bit-1 %set-bit-1 %sbit-1 %set-sbit-1))

(defun %bit-1 (bit-array index)
  (unless (or (eq (%type-code bit-array) +widetag-bit-vector+) (bit-vector-p bit-array))
    (%not-bit-vector bit-array '(array bit) 'bit-array-p))
  (%aref1 bit-array index))

(defun %set-bit-1 (new-bit bit-array index)
  (unless (or (eq (%type-code bit-array) +widetag-bit-vector+) (bit-vector-p bit-array))
    (%not-bit-vector bit-array '(array bit) 'bit-array-p))
  (%set-aref1 bit-array index new-bit))

(defun %sbit-1 (bit-array index)
  (unless (eq (%type-code bit-array) +widetag-bit-vector+)
    (%not-bit-vector bit-array '(simple-array bit) '%simple-bit-array-p))
  (%aref1 bit-array index))

(defun %set-sbit-1 (new-bit bit-array index)
  (unless (eq (%type-code bit-array) +widetag-bit-vector+)
    (%not-bit-vector bit-array '(simple-array bit) '%simple-bit-array-p))
  (%set-aref1 bit-array index new-bit))

(defun bit (bit-array &rest subscripts)
  "Return the bit of BIT-ARRAY at SUBSCRIPTS."
  (declare (%trusted-dynamic-extent subscripts))
  (cond ((and (consp subscripts) (null (cdr subscripts)))
         (%bit-1 bit-array (car subscripts)))
        (t (%check-type bit-array '(array bit) 'bit-array-p)
           (%row-major-ref bit-array (%row-major-index bit-array subscripts)))))

(defun (setf bit) (new-bit bit-array &rest subscripts)
  "Store NEW-BIT in BIT-ARRAY at SUBSCRIPTS."
  (declare (%trusted-dynamic-extent subscripts))
  (cond ((and (consp subscripts) (null (cdr subscripts)))
         (%set-bit-1 new-bit bit-array (car subscripts)))
        (t (%check-type bit-array '(array bit) 'bit-array-p)
           (%row-major-set new-bit bit-array (%row-major-index bit-array subscripts)))))

(defun sbit (bit-array &rest subscripts)
  "Return the bit of the simple BIT-ARRAY at SUBSCRIPTS."
  (declare (%trusted-dynamic-extent subscripts))
  (cond ((and (consp subscripts) (null (cdr subscripts)))
         (%sbit-1 bit-array (car subscripts)))
        (t (%check-type bit-array '(simple-array bit) '%simple-bit-array-p)
           (%row-major-ref bit-array (%row-major-index bit-array subscripts)))))

(defun (setf sbit) (new-bit bit-array &rest subscripts)
  "Store NEW-BIT in the simple BIT-ARRAY at SUBSCRIPTS."
  (declare (%trusted-dynamic-extent subscripts))
  (cond ((and (consp subscripts) (null (cdr subscripts)))
         (%set-sbit-1 new-bit bit-array (car subscripts)))
        (t (%check-type bit-array '(simple-array bit) '%simple-bit-array-p)
           (%row-major-set new-bit bit-array (%row-major-index bit-array subscripts)))))

#+miser
(define-compiler-macro bit (&whole form &rest arguments)
  (if (= (length arguments) 2) (cons '%bit-1 arguments) form))

#+miser
(define-compiler-macro (setf bit) (&whole form &rest arguments)
  (if (= (length arguments) 3) (cons '%set-bit-1 arguments) form))

#+miser
(define-compiler-macro sbit (&whole form &rest arguments)
  (if (= (length arguments) 2) (cons '%sbit-1 arguments) form))

#+miser
(define-compiler-macro (setf sbit) (&whole form &rest arguments)
  (if (= (length arguments) 3) (cons '%set-sbit-1 arguments) form))
