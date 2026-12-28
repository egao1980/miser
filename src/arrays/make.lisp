(defpackage #:miser-internal/arrays/make
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/arrays/storage)
  (:import-from #:miser-internal/kernel/widetags #:+widetag-simple-vector+)
  (:documentation
   "Making and changing arrays (CLHS 15): MAKE-ARRAY, VECTOR, ADJUST-ARRAY,
VECTOR-PUSH, VECTOR-PUSH-EXTEND, and VECTOR-POP."))

(in-package #:miser-internal/arrays/make)

(defun %product (integers)
  (let ((product 1))
    (dolist (integer integers product)
      (setq product (* product integer)))))

(defun %dimensions (dimensions)
  "Return DIMENSIONS, an array dimension or a list of them, as a list, signaling an
error unless the dimensions, the rank, and the total size are valid."
  (let ((list (cond ((listp dimensions) dimensions)
                    (t (list dimensions)))))
    (dolist (dimension list)
      (unless (and (integerp dimension) (<= 0 dimension) (< dimension array-dimension-limit))
        (error 'type-error :datum dimension
                           :expected-type `(integer 0 (,array-dimension-limit)))))
    (unless (< (length list) array-rank-limit)
      (error "Too many dimensions for an array: ~S" list))
    (unless (< (%product list) array-total-size-limit)
      (error "Too many elements for an array: ~S" list))
    list))

(defun %fill-pointer (fill-pointer rank size)
  "Return the fill pointer of a new array of RANK and SIZE elements made with the
:FILL-POINTER argument FILL-POINTER, or NIL."
  (cond ((null fill-pointer) nil)
        ((/= rank 1) (error "An array of rank ~D cannot have a fill pointer." rank))
        ((eq fill-pointer t) size)
        ((and (integerp fill-pointer) (<= 0 fill-pointer size)) fill-pointer)
        (t (error 'type-error :datum fill-pointer :expected-type `(integer 0 ,size)))))

(defun %check-displacement (target code offset size)
  (unless (arrayp target)
    (error 'type-error :datum target :expected-type 'array))
  (unless (eql code (array-data-code target))
    (error "Cannot displace an array of element type ~S to ~S."
           (code-element-type code) target))
  (unless (and (integerp offset) (<= 0 offset) (<= (+ offset size) (array-total-size target)))
    (error "Cannot displace ~D elements to ~S at offset ~S." size target offset)))

(defun %gather (dimensions contents vector)
  "Store the elements of CONTENTS, nested sequences whose lengths are DIMENSIONS, in
the simple vector VECTOR in row-major order."
  (let ((index 0))
    (labels ((walk (dimensions contents)
               (cond ((null dimensions)
                      (setf (svref vector index) contents)
                      (setq index (1+ index)))
                     (t (unless (= (length contents) (first dimensions))
                          (error "~S does not match the dimension ~D." contents (first dimensions)))
                        (map nil (lambda (element) (walk (rest dimensions) element)) contents)))))
      (walk dimensions contents))))

(defun %fill-contents (data dimensions size contents)
  "Store the elements of CONTENTS, nested sequences whose lengths are DIMENSIONS, in
the data vector DATA of SIZE elements, or NIL, in row-major order."
  (cond ((and (null (rest dimensions)) (consp dimensions) (vectorp contents))
         (unless (= (length contents) size)
           (error "~S does not match the dimension ~D." contents size))
         (multiple-value-bind (from offset) (array-data contents)
           (when (plusp size)
             (%primitive 'replace-vector data 0 from offset (+ offset size)))))
        ((simple-vector-p data) (%gather dimensions contents data))
        (t (let ((vector (%allocate-vector ':simple-vector size)))
             (%gather dimensions contents vector)
             (when (plusp size)
               (%primitive 'replace-vector data 0 vector 0 size))))))

(defun %make-array (dimensions code initial-element initial-element-p
                    initial-contents initial-contents-p adjustable fill-pointer
                    displaced-to offset offset-p)
  (let* ((rank (length dimensions))
         (size (%product dimensions))
         (fill-pointer (%fill-pointer fill-pointer rank size)))
    (when (and initial-element-p initial-contents-p)
      (error "MAKE-ARRAY cannot take both :INITIAL-ELEMENT and :INITIAL-CONTENTS."))
    (when (and displaced-to (or initial-element-p initial-contents-p))
      (error "A displaced array cannot have initial elements or contents."))
    (when (and offset-p (null displaced-to))
      (error "MAKE-ARRAY cannot take :DISPLACED-INDEX-OFFSET without :DISPLACED-TO."))
    (let ((data (cond (displaced-to
                       (%check-displacement displaced-to code offset size)
                       displaced-to)
                      (t (allocate-data code size)))))
      (cond ((and initial-element-p (or (zerop size) (null code)))
             (check-element code initial-element))
            (initial-element-p (%primitive 'fill-vector data initial-element 0 size))
            ((and initial-contents-p (null code) (plusp size))
             (error "No object is of type NIL, the element type of the array."))
            (initial-contents-p (%fill-contents data dimensions size initial-contents)))
      (cond ((or displaced-to adjustable fill-pointer (/= rank 1) (null code))
             (make-header data fill-pointer
                          (cond (displaced-to offset)
                                ((or adjustable fill-pointer) t)
                                (t nil))
                          dimensions))
            (t data)))))

(defun make-array (dimensions &key (element-type t) (initial-element nil initial-element-p)
                                (initial-contents nil initial-contents-p) adjustable
                                fill-pointer displaced-to
                                (displaced-index-offset 0 displaced-index-offset-p))
  "Return a new array of DIMENSIONS whose elements are of ELEMENT-TYPE, upgraded.
It is filled with INITIAL-ELEMENT or INITIAL-CONTENTS, nested sequences, if
given; it is expressly adjustable if ADJUSTABLE; it has a fill pointer if
FILL-POINTER is true, T meaning the total size; and it shares the elements of
DISPLACED-TO from DISPLACED-INDEX-OFFSET if DISPLACED-TO is given."
  (let ((code (cond ((eq element-type t) +widetag-simple-vector+)
                    (t (element-type-code element-type)))))
    (cond ((and (%typep dimensions ':fixnum)
                (<= 0 dimensions)
                (< dimensions (min array-dimension-limit array-total-size-limit))
                code
                (not (or initial-contents-p adjustable fill-pointer displaced-to
                         displaced-index-offset-p)))
           ;; Most arrays are such simple vectors.
           (let ((data (allocate-data code dimensions)))
             (cond ((not initial-element-p))
                   ((eql dimensions 0) (check-element code initial-element))
                   ;; ALLOCATE-DATA leaves NIL in a simple vector.
                   ((and (null initial-element) (eql code +widetag-simple-vector+)))
                   (t (%primitive 'fill-vector data initial-element 0 dimensions)))
             data))
          (t (%make-array (%dimensions dimensions) code
                          initial-element initial-element-p initial-contents initial-contents-p
                          adjustable fill-pointer displaced-to
                          displaced-index-offset displaced-index-offset-p)))))

(defun %make-simple-vector (dimensions element)
  "Do what MAKE-ARRAY does with DIMENSIONS and the :INITIAL-ELEMENT ELEMENT."
  (cond ((and (%typep dimensions ':fixnum)
              (<= 0 dimensions)
              (< dimensions (min array-dimension-limit array-total-size-limit)))
         (let ((data (%allocate-vector ':simple-vector dimensions)))
           (unless (null element)
             (%primitive 'fill-vector data element 0 dimensions))
           data))
        (t (%make-array (%dimensions dimensions) +widetag-simple-vector+ element t
                        nil nil nil nil nil 0 nil))))

(define-compiler-macro make-array (&whole form &rest arguments)
  (cond ((or (and (consp arguments) (null (cdr arguments)))
             (and (consp arguments) (consp (cdr arguments))
                  (eq (second arguments) ':initial-element)
                  (consp (cddr arguments)) (null (cdddr arguments))))
         `(%make-simple-vector ,(first arguments) ,(third arguments)))
        (t form)))

(defun vector (&rest objects)
  "Return a new simple vector of OBJECTS."
  (let ((vector (%allocate-vector ':simple-vector (length objects)))
        (index 0))
    (dolist (object objects vector)
      (setf (svref vector index) object)
      (setq index (1+ index)))))

(defun %copy-elements (from to)
  "Copy the elements of the array FROM to the array TO, of the same rank, at every
subscripts that are valid in both."
  (multiple-value-bind (from-data from-offset) (array-data from)
    (multiple-value-bind (to-data to-offset) (array-data to)
      (labels ((copy (from-dimensions to-dimensions from-index to-index)
                 (let ((count (cond (from-dimensions
                                     (min (first from-dimensions) (first to-dimensions)))
                                    (t 1)))
                       (from-start (+ from-offset from-index)))
                   (cond ((null (rest from-dimensions))
                          (when (plusp count)
                            (%primitive 'replace-vector to-data (+ to-offset to-index)
                                             from-data from-start (+ from-start count))))
                         (t (let ((from-stride (%product (rest from-dimensions)))
                                  (to-stride (%product (rest to-dimensions))))
                              (dotimes (i count)
                                (copy (rest from-dimensions) (rest to-dimensions)
                                      (+ from-index (* i from-stride))
                                      (+ to-index (* i to-stride))))))))))
        (when (and from-data to-data)
          (copy (array-dimensions from) (array-dimensions to) 0 0))))))

(defun %displaced-through-p (target array)
  "True if TARGET is ARRAY, or is displaced to it directly or through other arrays."
  (loop
    (cond ((eq target array) (return t))
          ((and (header-p target) (integerp (header-displacement target)))
           (setq target (header-data target)))
          (t (return nil)))))

(defun adjust-array (array new-dimensions &key (element-type nil element-type-p)
                                               (initial-element nil initial-element-p)
                                               (initial-contents nil initial-contents-p)
                                               fill-pointer displaced-to
                                               (displaced-index-offset 0 displaced-index-offset-p))
  "Return ARRAY changed to have NEW-DIMENSIONS, or a new array if ARRAY is not
actually adjustable. The elements of ARRAY whose subscripts are still valid are
kept, and the others are INITIAL-ELEMENT, unless INITIAL-CONTENTS or
DISPLACED-TO is given, as for MAKE-ARRAY. FILL-POINTER, if true, is the new
fill pointer, T meaning the new total size."
  (let ((dimensions (%dimensions new-dimensions))
        (code (array-data-code array))
        (old-fill-pointer (and (array-has-fill-pointer-p array) (fill-pointer array))))
    (unless (= (length dimensions) (array-rank array))
      (error "~S cannot be adjusted to the dimensions ~S of another rank." array dimensions))
    (when (and element-type-p (not (eql (element-type-code element-type) code)))
      (error "~S cannot be adjusted to the element type ~S." array element-type))
    (when (and fill-pointer (null old-fill-pointer))
      (error "~S has no fill pointer to adjust." array))
    (when (and displaced-to (adjustable-array-p array) (%displaced-through-p displaced-to array))
      (error "~S cannot be displaced to itself." array))
    (let ((new (%make-array dimensions code initial-element initial-element-p
                            initial-contents initial-contents-p (adjustable-array-p array)
                            (or fill-pointer old-fill-pointer) displaced-to
                            displaced-index-offset displaced-index-offset-p)))
      (unless (or initial-contents-p displaced-to)
        (%copy-elements array new))
      (cond ((adjustable-array-p array)
             (set-header array (header-data new) (header-fill-pointer new)
                         (header-displacement new) dimensions))
            (t new)))))

(defun vector-push (new-element vector)
  "Store NEW-ELEMENT in VECTOR at its fill pointer and advance the fill pointer,
returning its old value, or return NIL if VECTOR is full."
  (let ((fill-pointer (fill-pointer vector)))
    (cond ((< fill-pointer (header-dimension vector 0))
           (%set-aref1 vector fill-pointer new-element)
           (setf (header-fill-pointer vector) (1+ fill-pointer))
           fill-pointer)
          (t nil))))

(defun vector-push-extend (new-element vector &optional min-extension)
  "Store NEW-ELEMENT in VECTOR at its fill pointer and advance the fill pointer,
returning its old value. If VECTOR is full, first extend it by at least
MIN-EXTENSION elements."
  (unless (or (null min-extension) (and (integerp min-extension) (plusp min-extension)))
    (error 'type-error :datum min-extension :expected-type '(integer 1)))
  (let ((fill-pointer (fill-pointer vector))
        (dimension (header-dimension vector 0)))
    (when (= fill-pointer dimension)
      (adjust-array vector (+ dimension (max (or min-extension 1) dimension 8))))
    (%set-aref1 vector fill-pointer new-element)
    (setf (header-fill-pointer vector) (1+ fill-pointer))
    fill-pointer))

(defun vector-pop (vector)
  "Retreat the fill pointer of VECTOR by one and return the element it then
designates."
  (let ((fill-pointer (fill-pointer vector)))
    (when (zerop fill-pointer)
      (error "~S has no element to pop." vector))
    (setf (header-fill-pointer vector) (1- fill-pointer))
    (%aref1 vector (1- fill-pointer))))
