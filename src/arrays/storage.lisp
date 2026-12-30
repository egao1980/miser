(defpackage #:miser-internal/arrays/storage
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/kernel/widetags)
  (:import-from #:miser-internal/kernel/traps #:set-trap-handler)
  (:export
   #:data-vector-p
   #:header-p
   #:simple-array-p
   #:known-element-type-code
   #:element-type-code
   #:code-element-type
   #:allocate-data
   #:check-element
   #:make-header
   #:set-header
   #:header-data
   #:header-fill-pointer
   #:header-displacement
   #:header-dimension
   #:array-data
   #:array-data-code
   #:bit-array-p
   #:vector-length
   #:total-size
   #:value-fields
   #:value-vector-p
   #:fill-data
   #:replace-data)
  (:documentation
   "How arrays are stored.

The elements of every array live in a data vector: a simple vector, a
string, or a specialized vector of bits, integers, or floats, each kind
with its own widetag. A simple one-dimensional array is its data vector.
Any other array is an array header, whose info field is its rank and whose
words are:

  data          The data vector, or the array it is displaced to, or NIL if
                the element type is NIL.
  fill-pointer  The fill pointer, or NIL.
  displacement  NIL if the array is simple; T if it is not simple and its
                data is its own; otherwise the fixnum index in DATA of its
                first element.
  dimensions    One fixnum per axis.

Every array header that is not simple is actually adjustable. This file
also defines UPGRADED-ARRAY-ELEMENT-TYPE, and handles the trap
ELEMENT-TYPE-ERROR."))

(in-package #:miser-internal/arrays/storage)

;;;; Kinds of data vector

(defconstant +dimensions+ #.(1+ (miser-internal/compiler/target:slot-index ':array-header ':displacement))
  "The word number of an array header's first dimension.")

;;; This table is a literal, rather than the value of a variable, because
;;; MAKE-ARRAY may run in cold init before this file's top-level forms do.

(defmacro %integer-kinds ()
  "A list of the kinds of integer data vector, smallest first, as
(widetag signedp bits)."
  `'((,+widetag-bit-vector+ nil 1) (,+widetag-u8-vector+ nil 8) (,+widetag-s8-vector+ t 8)
     (,+widetag-u16-vector+ nil 16) (,+widetag-s16-vector+ t 16)
     (,+widetag-u32-vector+ nil 32) (,+widetag-s32-vector+ t 32)
     (,+widetag-u64-vector+ nil 64) (,+widetag-s64-vector+ t 64)))

(declaim (inline value-vector-p))

(defun value-vector-p (object)
  (eq (%type-code object) +widetag-value-vector+))

(defun data-vector-p (object)
  "True for raw data vectors and value vectors. The string buffer inside
the raw vector range is never a Lisp value."
  (let ((code (%type-code object)))
    (or (eq code +widetag-value-vector+)
        (and (<= +widetag-simple-vector+ code) (<= code +widetag-double-float-vector+)))))

;;; This, HEADER-DATA, HEADER-DISPLACEMENT, and HEADER-DIMENSION are inline, so
;;; that AREF with two subscripts reads an array header without calling a function.
(declaim (inline header-p))
(defun header-p (object)
  "True if OBJECT is an array header."
  (= (%type-code object) +widetag-array-header+))

(defun code-element-type (code)
  "Return the element type of the data vectors with widetag CODE, or NIL if CODE
is NIL, for the empty element type."
  (case code
    ((nil) nil)
    ((#.+widetag-simple-vector+) 't)
    ((#.+widetag-string+) 'character)
    ((#.+widetag-bit-vector+) 'bit)
    ((#.+widetag-u8-vector+) '(unsigned-byte 8))
    ((#.+widetag-s8-vector+) '(signed-byte 8))
    ((#.+widetag-u16-vector+) '(unsigned-byte 16))
    ((#.+widetag-s16-vector+) '(signed-byte 16))
    ((#.+widetag-u32-vector+) '(unsigned-byte 32))
    ((#.+widetag-s32-vector+) '(signed-byte 32))
    ((#.+widetag-u64-vector+) '(unsigned-byte 64))
    ((#.+widetag-s64-vector+) '(signed-byte 64))
    ((#.+widetag-single-float-vector+) 'single-float)
    (otherwise (if (symbolp code) code 'double-float))))

(defun allocate-data (code length)
  "Return a new data vector with widetag CODE and LENGTH elements, each zero, NIL,
or the character with code zero. If CODE is NIL, return NIL."
  (case code
    ((nil) nil)
    ((#.+widetag-simple-vector+) (%allocate-vector ':simple-vector length))
    ((#.+widetag-string+) (%allocate-vector ':string length))
    ((#.+widetag-bit-vector+) (%allocate-vector ':bit-vector length))
    ((#.+widetag-u8-vector+) (%allocate-vector ':u8-vector length))
    ((#.+widetag-s8-vector+) (%allocate-vector ':s8-vector length))
    ((#.+widetag-u16-vector+) (%allocate-vector ':u16-vector length))
    ((#.+widetag-s16-vector+) (%allocate-vector ':s16-vector length))
    ((#.+widetag-u32-vector+) (%allocate-vector ':u32-vector length))
    ((#.+widetag-s32-vector+) (%allocate-vector ':s32-vector length))
    ((#.+widetag-u64-vector+) (%allocate-vector ':u64-vector length))
    ((#.+widetag-s64-vector+) (%allocate-vector ':s64-vector length))
    ((#.+widetag-single-float-vector+) (%allocate-vector ':single-float-vector length))
    (otherwise (if (symbolp code)
                   (miser-ext:make-value-array code length)
                   (%allocate-vector ':double-float-vector length)))))

(defun check-element (code object)
  "Signal an error unless OBJECT can be an element of a data vector with widetag
CODE, or of an array of element type NIL if CODE is NIL."
  (cond ((null code) (error 'type-error :datum object :expected-type 'nil))
        ((symbolp code) (unless (typep object code) (error 'type-error :datum object :expected-type code)))
        (t (%primitive 'fill-vector (allocate-data code 1) object 0 1))))

;;;; Upgrading element types

(defun %integer-code (signedp bits)
  "Return the widetag of the smallest integer data vector that holds every
(signed-byte BITS) if SIGNEDP, or else every (unsigned-byte BITS), or T if
there is none."
  (dolist (kind (%integer-kinds) t)
    (let ((kind-signed-p (second kind))
          (kind-bits (third kind)))
      (when (cond (signedp (and kind-signed-p (<= bits kind-bits)))
                  (kind-signed-p (< bits kind-bits))
                  (t (<= bits kind-bits)))
        (return (first kind))))))

(defun %range-code (low high)
  "Return the widetag of the smallest integer data vector that holds the integers
from LOW to HIGH, NIL if there are none, or T if there is no such vector. LOW
and HIGH are NIL when unbounded."
  (cond ((or (null low) (null high)) t)
        ((> low high) nil)
        ((minusp low) (%integer-code t (1+ (max (integer-length low) (integer-length high)))))
        (t (%integer-code nil (integer-length high)))))

(defun %bound (bound exclusive-step)
  "Return the inclusive integer bound for the bound BOUND of an INTEGER type
specifier, moving an exclusive bound by EXCLUSIVE-STEP, or NIL if unbounded."
  (cond ((integerp bound) bound)
        ((and (consp bound) (integerp (car bound))) (+ (car bound) exclusive-step))
        (t nil)))

(defun %compound-code (type)
  "Return the widetag for the compound type specifier TYPE as ELEMENT-TYPE-CODE
does, T for element type T, or :UNKNOWN if TYPE is not recognized."
  (let ((size (second type)))
    (case (first type)
      ((unsigned-byte) (cond ((integerp size) (%integer-code nil size)) (t t)))
      ((signed-byte) (cond ((integerp size) (%integer-code t size)) (t t)))
      ((mod) (cond ((integerp size) (%range-code 0 (1- size))) (t t)))
      ((integer) (%range-code (%bound (second type) 1) (%bound (third type) -1)))
      ((single-float short-float) +widetag-single-float-vector+)
      ((double-float long-float) +widetag-double-float-vector+)
      ((complex cons array simple-array vector string simple-string bit-vector) t)
      (otherwise ':unknown))))

(defun known-element-type-code (type)
  "Return the widetag of the data vectors of arrays of element type TYPE, NIL if
TYPE is the empty type, or :UNKNOWN if TYPE is not a type specifier that these
quick rules, which agree with the type system, recognize."
  (let ((code (cond ((consp type) (%compound-code type))
                    (t (case type
                         ((t * integer number real rational float symbol keyword list cons
                           sequence string function boolean)
                          t)
                         ((nil extended-char) nil)
                         ((character base-char standard-char) +widetag-string+)
                         ((bit) +widetag-bit-vector+)
                         ((fixnum) +widetag-s64-vector+)
                         ((single-float short-float) +widetag-single-float-vector+)
                         ((double-float long-float) +widetag-double-float-vector+)
                         (otherwise (if (and (symbolp type) (get type 'value-fields)) type ':unknown)))))))
    (cond ((eq code t) +widetag-simple-vector+)
          (t code))))

(defun element-type-code (type &optional environment)
  "Return the widetag of the data vectors of arrays of element type TYPE, or NIL if
TYPE is the empty type. ENVIRONMENT is that of the type's definitions."
  (let ((code (known-element-type-code type)))
    (cond ((eq code ':unknown)
           (known-element-type-code (upgraded-array-element-type type environment)))
          (t code))))

(defun upgraded-array-element-type (typespec &optional environment)
  "Return the element type of the most specialized array that can hold every
object of type TYPESPEC, whose definitions are those of ENVIRONMENT. The type
system replaces this definition, which upgrades every type that
KNOWN-ELEMENT-TYPE-CODE does not recognize to T."
  (declare (ignore environment))
  (let ((code (known-element-type-code typespec)))
    (code-element-type (cond ((eq code ':unknown) +widetag-simple-vector+)
                             (t code)))))

;;;; Array headers

(defun set-header (header data fill-pointer displacement dimensions)
  "Store DATA, FILL-POINTER, DISPLACEMENT, and DIMENSIONS, a list as long as the
rank of HEADER, in HEADER, and return it."
  (%object-set header ':array-header ':data data)
  (%object-set header ':array-header ':fill-pointer fill-pointer)
  (%object-set header ':array-header ':displacement displacement)
  (let ((index +dimensions+))
    (dolist (dimension dimensions header)
      (%object-set-x header index dimension)
      (setq index (1+ index)))))

(defun make-header (data fill-pointer displacement dimensions)
  "Return a new array header with DATA, FILL-POINTER, DISPLACEMENT, and DIMENSIONS,
a list of the dimensions."
  (set-header (%allocate ':array-header (length dimensions))
              data fill-pointer displacement dimensions))

(declaim (inline header-data header-fill-pointer (setf header-fill-pointer)
                 header-displacement header-dimension))

(defun header-data (header)
  "Return the data vector of HEADER, or the array it is displaced to."
  (%object-ref header ':array-header ':data))

(defun header-fill-pointer (header)
  "Return the fill pointer of HEADER, or NIL."
  (%object-ref header ':array-header ':fill-pointer))

(defun (setf header-fill-pointer) (fill-pointer header)
  (%object-set header ':array-header ':fill-pointer fill-pointer))

(defun header-displacement (header)
  "Return the displacement word of HEADER: NIL, T, or an index."
  (%object-ref header ':array-header ':displacement))

(defun header-dimension (header axis)
  "Return dimension AXIS of HEADER."
  (%object-ref-x header (+ +dimensions+ axis)))

(defun simple-array-p (object)
  "True if OBJECT is a simple array."
  (or (data-vector-p object)
      (and (header-p object) (null (header-displacement object)))))

(defun array-data (array)
  "Return the data vector that holds the elements of ARRAY, and the index in it of
ARRAY's first element. The data vector is NIL if the element type is NIL."
  (let ((offset 0))
    (loop
      (unless (header-p array)
        (return (values array offset)))
      (let ((displacement (header-displacement array)))
        (when (integerp displacement)
          (setq offset (+ offset displacement))))
      (setq array (header-data array)))))

(defun array-data-code (array)
  "Return a raw vector widetag, a value type name, or NIL for the empty type."
  (let ((data (array-data array)))
    (cond ((value-vector-p data) (%object-ref data ':value-vector ':name))
          (data (%type-code data)))))

(defun fill-data (data item start end)
  (cond ((value-vector-p data)
         (loop for i from start below end do (%set-aref1 data i item)))
        (t (%primitive 'fill-vector data item start end)))
  data)

(defun replace-data (to at from start end)
  (cond ((and (value-vector-p to) (value-vector-p from)
              (eq (array-data-code to) (array-data-code from)))
         (let ((a (%object-ref to ':value-vector ':data))
               (b (%object-ref from ':value-vector ':data)))
           (cond ((and (simple-vector-p a) (simple-vector-p b))
                  (dotimes (i (length a))
                    (%primitive 'replace-vector (svref a i) at (svref b i) start end)))
                 ((or (simple-vector-p a) (simple-vector-p b))
                  (loop for i from start below end for j from at
                        do (%set-aref1 to j (%aref1 from i))))
                 ((< start end)
                  (let ((width (truncate (length b) (length from))))
                    (%primitive 'replace-vector a (* width at) b (* width start) (* width end)))))))
        ((or (value-vector-p to) (value-vector-p from))
         (loop for i from start below end for j from at
               do (%set-aref1 to j (%aref1 from i))))
        (t (%primitive 'replace-vector to at from start end)))
  to)

(defun bit-array-p (object)
  (and (arrayp object) (eql (array-data-code object) +widetag-bit-vector+)))

(declaim (inline vector-length))
(defun vector-length (vector)
  "Return the number of active elements of VECTOR: its fill pointer or its length."
  (cond ((header-p vector) (or (header-fill-pointer vector) (header-dimension vector 0)))
        (t (%header-info vector))))

(defun total-size (array)
  "Return the number of elements of ARRAY, ignoring any fill pointer."
  (cond ((header-p array)
         (let ((size 1))
           (dotimes (axis (%header-info array) size)
             (setq size (* size (header-dimension array axis))))))
        (t (%header-info array))))

(defun %element-type-error (datum array)
  "The handler of the trap ELEMENT-TYPE-ERROR: DATUM cannot be an element of the
data vector ARRAY, or of an array of element type NIL if ARRAY is NIL."
  (error 'type-error :datum datum
                     :expected-type (and array (code-element-type (%type-code array)))))

(set-trap-handler 'element-type-error '%element-type-error)
