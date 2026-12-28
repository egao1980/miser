(defpackage #:miser-internal/sequences/common
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/kernel/widetags #:miser-internal/arrays/storage)
  (:export
   #:sequence-error
   #:vector-bounds
   #:list-start
   #:check-list-end
   #:check-count
   #:sequence-bounds
   #:item-predicate
   #:not-predicate
   #:apply-key
   #:make-vector
   #:vector-elements
   #:vector-from-elements
   #:replace-elements
   #:call-with-elements
   #:list-elements
   #:sequence-type
   #:check-type-length
   #:check-result
   #:sequence-from-elements
   #:random-access
   #:two-argument-test)
  (:documentation
   "What the sequence functions share: checking their arguments, making tests from
:TEST, :TEST-NOT, and :KEY, moving elements between vectors, and parsing the
sequence type specifiers that MAKE-SEQUENCE, CONCATENATE, MAP, and MERGE take.

Functions that make or change many elements of a vector work on a simple
vector of them and then copy them to their destination with one
REPLACE-VECTOR primitive, so that a string with characters of different
lengths in UTF-8 is never changed one character at a time."))

(in-package #:miser-internal/sequences/common)

;;;; Checking arguments

(defun sequence-error (object)
  "Signal a type error: OBJECT is not a sequence."
  (error 'type-error :datum object :expected-type 'sequence))

(defun %index-error (index low high)
  "Signal a type error: INDEX is not an integer from LOW to HIGH, or from LOW up
if HIGH is NIL."
  (error 'type-error :datum index :expected-type (cond (high `(integer ,low ,high))
                                                       (t `(integer ,low)))))

(declaim (inline %bounds))
(defun %bounds (length start end)
  (cond ((null end) (setq end length))
        ((not (and (integerp end) (<= 0 end length))) (%index-error end 0 length)))
  (unless (and (integerp start) (<= 0 start end))
    (%index-error start 0 end))
  (values end length))

(defun vector-bounds (vector start end)
  "Check the bounding indices of a known vector, returning END and its length."
  (%bounds (vector-length vector) start end))

(defun list-start (list start end)
  "Return the tail of LIST at START, after checking that START is an index of it
no greater than END, unless END is NIL."
  (cond ((not (and (integerp start) (<= 0 start)))
         (%index-error start 0 (and (integerp end) (<= 0 end) end)))
        ((not (or (null end) (and (integerp end) (<= start end))))
         (%index-error end start nil)))
  (let ((tail list))
    (dotimes (index start tail)
      (when (atom tail)
        (check-list-end tail index start))
      (setq tail (cdr tail)))))

(defun check-list-end (tail index end)
  "Signal an error if a walk of a list that stopped at TAIL, at INDEX, before
reaching END, if it is not NIL, stopped early or at a dotted end."
  (cond ((and tail (atom tail)) (error 'type-error :datum tail :expected-type 'list))
        ((and end (< index end)) (%index-error end 0 index))))

(defun check-count (count)
  "Return the :COUNT argument COUNT as a nonnegative integer, or NIL for no limit."
  (cond ((null count) nil)
        ((integerp count) (max count 0))
        (t (error 'type-error :datum count :expected-type '(or null integer)))))

(defun sequence-bounds (sequence start end)
  "Return END, or the length of SEQUENCE if END is NIL, after checking that START
and END are bounding indices of SEQUENCE."
  (%bounds (length sequence) start end))

;;;; Tests

(defun item-predicate (item test test-not)
  "Return a predicate of one argument, the key of an element, that is true when the
element satisfies the :TEST or :TEST-NOT argument for ITEM."
  (cond ((and test test-not) (error "Both :TEST and :TEST-NOT were given."))
        (test-not (lambda (key) (not (funcall test-not item key))))
        ((or (null test) (eq test 'eql) (eq test #'eql)) (lambda (key) (eql item key)))
        ((or (eq test 'eq) (eq test #'eq)) (lambda (key) (eq item key)))
        (t (lambda (key) (funcall test item key)))))

(defun not-predicate (predicate)
  "Return the complement of the function PREDICATE of one argument."
  (lambda (object) (not (funcall predicate object))))

(defmacro apply-key (key element)
  "Return the key of ELEMENT: the value of the function KEY on it, unless KEY is NIL."
  `(cond (,key (funcall ,key ,element))
         (t ,element)))

;;;; Vectors of elements

(defun make-vector (code length)
  "Return a new simple vector of LENGTH elements whose data has widetag CODE, or
whose element type is NIL if CODE is NIL."
  (cond (code (allocate-data code length))
        (t (make-array length :element-type nil))))

(defun replace-elements (target target-start source source-start count)
  "Copy COUNT elements of the vector SOURCE from SOURCE-START to the vector TARGET
from TARGET-START, as REPLACE does."
  (when (plusp count)
    (multiple-value-bind (to to-offset) (array-data target)
      (multiple-value-bind (from from-offset) (array-data source)
        (%primitive 'replace-vector to (+ to-offset target-start)
                         from (+ from-offset source-start) (+ from-offset source-start count)))))
  target)

(defun vector-elements (vector start end)
  "Return a new simple vector of the elements of VECTOR from START to END."
  (replace-elements (%allocate-vector ':simple-vector (- end start)) 0 vector start (- end start)))

(defun vector-from-elements (code elements)
  "Return a simple vector with the elements of the simple vector ELEMENTS whose data
has widetag CODE: ELEMENTS itself if CODE is that of a simple vector."
  (cond ((eql code +widetag-simple-vector+) elements)
        ((and (eql code +widetag-string+)
              (%primitive 'string-from-elements elements (%header-info elements))))
        (t (replace-elements (make-vector code (%header-info elements)) 0
                             elements 0 (%header-info elements)))))

(defun call-with-elements (function vector start end)
  "Call FUNCTION with a simple vector holding the elements of VECTOR from START to
END and the bounding indices of those elements in it, and return its value. If
the simple vector is not VECTOR's own data, copy its elements back to VECTOR
afterwards."
  (multiple-value-bind (data offset) (array-data vector)
    (cond ((simple-vector-p data) (funcall function data (+ offset start) (+ offset end)))
          (t (let ((elements (vector-elements vector start end)))
               (prog1 (funcall function elements 0 (- end start))
                 (replace-elements vector start elements 0 (- end start))))))))

(defun list-elements (list start end)
  "Return a new simple vector of the elements of LIST from START to END, which must
be bounding indices of LIST."
  (let ((elements (%allocate-vector ':simple-vector (- end start)))
        (tail (nthcdr start list)))
    (dotimes (index (- end start) elements)
      (setf (svref elements index) (car tail))
      (setq tail (cdr tail)))))

(defun random-access (sequence start end)
  "Return a data vector holding the elements of SEQUENCE between START and END, the
number to add to an index of SEQUENCE to find its element in it, and END, or the
length of SEQUENCE if END is NIL. The elements of a list are copied."
  (cond ((listp sequence)
         (let ((end (sequence-bounds sequence start end)))
           (values (list-elements sequence start end) (- start) end)))
        ((vectorp sequence)
         (let ((end (vector-bounds sequence start end)))
           (multiple-value-bind (data offset) (array-data sequence)
             (values data offset end))))
        (t (sequence-error sequence))))

(defun two-argument-test (test test-not)
  "Return a function of two arguments for the :TEST and :TEST-NOT arguments."
  (cond ((and test test-not) (error "Both :TEST and :TEST-NOT were given."))
        (test-not (lambda (a b) (not (funcall test-not a b))))
        (test test)
        (t #'eql)))

;;;; Sequence types

(defun %vector-type (code length)
  (values ':vector code (cond ((integerp length) length)
                              (t nil))))

(defun %parse-array-type (type)
  "Return the values of SEQUENCE-TYPE for an ARRAY or SIMPLE-ARRAY type specifier."
  (let ((dimensions (and (consp type) (third type))))
    (cond ((eql dimensions 1) (%vector-type (element-type-code (second type)) nil))
          ((and (consp dimensions) (null (rest dimensions)))
           (%vector-type (element-type-code (second type)) (first dimensions)))
          (t (%parse-subtype type)))))

(defun %not-a-sequence-type (type)
  (error 'simple-type-error :datum type :expected-type '(satisfies sequence-type-specifier-p)
                            :format-control "~S is not a sequence type."
                            :format-arguments (list type)))

(defun sequence-type-specifier-p (type)
  "True if TYPE is a type specifier that SEQUENCE-TYPE recognizes."
  (handler-case (and (sequence-type type) t)
    (error () nil)))

(defun %parse-subtype (type)
  "Return the values of SEQUENCE-TYPE for TYPE by asking SUBTYPEP, if the type
system defines it."
  (cond ((or (not (fboundp 'subtypep)) (subtypep type 'nil)) (%not-a-sequence-type type))
        ((subtypep type 'null) (values ':list nil 0))
        ((subtypep type 'list) (values ':list nil nil))
        ((subtypep type 'vector)
         (dolist (code (list +widetag-string+ +widetag-bit-vector+ +widetag-u8-vector+
                             +widetag-s8-vector+ +widetag-u16-vector+ +widetag-s16-vector+
                             +widetag-u32-vector+ +widetag-s32-vector+ +widetag-u64-vector+
                             +widetag-s64-vector+ +widetag-single-float-vector+
                             +widetag-double-float-vector+)
                       (values ':vector +widetag-simple-vector+ nil))
           (when (subtypep type `(vector ,(code-element-type code)))
             (return (values ':vector code nil)))))
        (t (%not-a-sequence-type type))))

(defun sequence-type (type)
  "Return :LIST or :VECTOR for the sequence type specifier TYPE, the widetag of the
data of a vector of that type, and the length the type requires, or NIL."
  (let ((head (cond ((consp type) (first type))
                    (t type)))
        (size (and (consp type) (second type))))
    (case head
      ((nil) (%not-a-sequence-type type))
      ((list) (values ':list nil nil))
      ((null) (values ':list nil 0))
      ((cons) (values ':list nil ':cons))
      ((vector) (%vector-type (element-type-code (cond ((and (consp type) (rest type)) size)
                                                       (t '*)))
                              (and (consp type) (third type))))
      ((simple-vector) (%vector-type +widetag-simple-vector+ size))
      ((string simple-string base-string simple-base-string)
       (%vector-type +widetag-string+ size))
      ((bit-vector simple-bit-vector) (%vector-type +widetag-bit-vector+ size))
      ((array simple-array) (%parse-array-type type))
      (otherwise (%parse-subtype type)))))

(defun check-type-length (type length required)
  "Signal an error unless LENGTH is a length that a sequence of TYPE can have,
given REQUIRED, the third value of SEQUENCE-TYPE for it."
  (unless (cond ((eq required ':cons) (plusp length))
                (required (= length required))
                (t t))
    (error 'simple-type-error :datum length
                              :expected-type (cond ((eq required ':cons) '(integer 1))
                                                   (t `(eql ,required)))
                              :format-control "A sequence of type ~S cannot have ~D elements."
                              :format-arguments (list type length))))

(defun check-result (result type)
  "Return RESULT, a new sequence for TYPE, after checking that it is of TYPE if
TYPE is not a symbol, whose length SEQUENCE-TYPE has already checked."
  (unless (or (symbolp type) (typep result type))
    (error 'type-error :datum result :expected-type type))
  result)

(defun sequence-from-elements (type elements count)
  "Return a new sequence of type TYPE whose elements are the first COUNT elements of
the simple vector ELEMENTS."
  (multiple-value-bind (kind code required) (sequence-type type)
    (check-type-length type count required)
    (check-result (cond ((eq kind ':list)
                         (let ((list '()))
                           (do ((index (1- count) (1- index)))
                               ((minusp index) list)
                             (push (svref elements index) list))))
                        ((= count (%header-info elements)) (vector-from-elements code elements))
                        (t (replace-elements (make-vector code count) 0 elements 0 count)))
                  type)))
