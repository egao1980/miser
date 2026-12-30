(defpackage #:miser-internal/ext/value
  (:use #:cl)
  (:local-nicknames (#:prim #:miser-internal/kernel/primitives))
  (:import-from #:miser-internal/arrays/storage #:value-fields #:value-vector-p)
  (:import-from #:miser-internal/kernel/traps #:set-trap-handler)
  (:import-from #:miser-ext #:defvalue #:make-value-array #:value-field #:value-slice #:value-axpy!
                #:single-float-axpy! #:value-sum)
  (:documentation "Fixed-layout values and packed arrays of numeric fields."))

(in-package #:miser-internal/ext/value)

(defun fields (name)
  (or (and (symbolp name) (get name 'value-fields))
      (error "~S is not a value type." name)))

(defun scalar-type (type)
  ;; Return a canonical specifier so that bindings in a table can compare
  ;; field types with EQ even when DEFVALUE received distinct lists.
  (first (member type '(single-float double-float (complex single-float) (complex double-float)
                        (unsigned-byte 8) (signed-byte 8) (unsigned-byte 16) (signed-byte 16)
                        (unsigned-byte 32) (signed-byte 32) (unsigned-byte 64) (signed-byte 64))
                 :test #'equal)))

(defun complex-field-p (type)
  (and (consp type) (eq (first type) 'complex)))

(defun field-bytes (type)
  (cond ((eq type 'single-float) 4)
        ((eq type 'double-float) 8)
        ((complex-field-p type) (* 2 (field-bytes (second type))))
        (t (ash (second type) -3))))

(defun word-layout-p (all)
  (every (lambda (leaf)
           (let ((type (second leaf)))
             (or (eq type 'single-float) (equal type '(unsigned-byte 32)))))
         all))

(defun byte-offset (all &optional (end (length all)))
  (loop for leaf in all repeat end sum (field-bytes (second leaf))))

(defun field-zero (type)
  (cond ((eq type 'single-float) 0.0)
        ((eq type 'double-float) 0.0d0)
        ((complex-field-p type) (complex (field-zero (second type))))
        (t 0)))

(defun make-column (type count)
  (when (complex-field-p type)
    (setf type (second type) count (* 2 count)))
  (make-array count :element-type type :initial-element (field-zero type)))

(defun leaves (name)
  (or (get name 'value-leaves)
      (setf (get name 'value-leaves)
            (mapcan (lambda (field)
                      (destructuring-bind (slot type) field
                        (if (scalar-type type)
                            (list (list (list slot) type))
                            (mapcar (lambda (child)
                                      (list (cons slot (first child)) (second child)))
                                    (leaves type)))))
                    (fields name)))))

(defun field-index (name path &optional (all (leaves name)))
  (loop for (field type) in all
        for index from 0
        when (equal field path) return (values index type (length all))
        finally (error "No scalar field ~S in ~S." path name)))

(defun constructor (name)
  (intern (format nil "MAKE-~A" (symbol-name name)) (symbol-package name)))

(defmacro defvalue (name &rest fields)
  "Define a record with a positional constructor and read-only fields."
  (unless (and name (symbolp name) fields)
    (error "Expected a name and at least one field."))
  (dolist (field fields)
    (destructuring-bind (slot type) field
      (unless (and slot (symbolp slot) (= 1 (count slot fields :key #'first))
                   (or (scalar-type type) (and (not (eq name type)) (fields type))))
        (error "Invalid field ~S of ~S." slot name))))
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (when (and (get ',name 'value-fields)
                  (not (equal (fields ',name) ',fields)))
         (error "The layout of ~S is already fixed." ',name))
       (setf (get ',name 'value-fields) ',fields))
     (defstruct (,name (:constructor ,(constructor name) ,(mapcar #'first fields))
                 (:copier nil))
       ,@(loop for (slot type) in fields
               collect `(,slot (error "Missing field.") :type ,type :read-only t)))
     (setf (get ',name 'map-bindings) (map-bindings ',name)
           (get ',name 'read-value)
           (lambda (a i) (record-access ,name a i))
           (get ',name 'write-value)
           (lambda (a i x) (record-access ,name a i x)))
     ',name))

(declaim (inline packed-name packed-data checked-data))

(defun packed-name (array)
  (unless (value-vector-p array)
    (error 'type-error :datum array :expected-type 'vector))
  (prim:%object-ref array ':value-vector ':name))

(defun packed-data (array)
  (prim:%object-ref array ':value-vector ':data))

(defun read-value (array index)
  (funcall (get (packed-name array) 'read-value) array index))

(defun write-value (array index new)
  (funcall (get (packed-name array) 'write-value) array index new))

(set-trap-handler 'value-vector-ref 'read-value)
(set-trap-handler 'value-vector-set 'write-value)

(defun make-value-array (name count &key (layout ':aos))
  "Allocate COUNT zeroed records of value type NAME."
  (check-type count (integer 0 *))
  (let ((all (leaves name))
        (v (prim:%allocate ':value-vector count)))
    (prim:%object-set v ':value-vector ':name name)
    (prim:%object-set v ':value-vector ':data
                      (ecase layout
                        (:aos (if (word-layout-p all)
                                  (make-column '(unsigned-byte 32) (* count (length all)))
                                  (make-column '(unsigned-byte 8) (* count (byte-offset all)))))
                        (:soa (map 'vector (lambda (leaf) (make-column (second leaf) count))
                                   all))))
    v))

(defun value-slice (array path)
  "Return live storage, offset and stride in backing vector elements, and field type."
  (let* ((name (packed-name array)) (all (leaves name)) (data (packed-data array)))
    (multiple-value-bind (index type width) (field-index name path all)
      (cond ((simple-vector-p data)
             (values (svref data index) 0 (if (complex-field-p type) 2 1) type))
            ((typep data '(simple-array (unsigned-byte 32) (*))) (values data index width type))
            (t (values data (byte-offset all index) (byte-offset all) type))))))

(defun miser-ext:value-byte-slice (array path)
  "Like VALUE-SLICE, with offset and stride in bytes from the payload start."
  (multiple-value-bind (data offset stride type) (value-slice array path)
    (let ((size (field-bytes (array-element-type data))))
      (values data (* offset size) (* stride size) type))))

(defun checked-data (name array)
  (unless (eq name (packed-name array))
    (error "Expected an array of ~S." name))
  (packed-data array))

(defun read-lane (data i type)
  (cond ((complex-field-p type)
         (let* ((part (second type))
                (step (if (typep data '(simple-array (unsigned-byte 8) (*)))
                          (field-bytes part) 1)))
           (complex (read-lane data i part) (read-lane data (+ i step) part))))
        ((typep data '(simple-array (unsigned-byte 8) (*)))
         ;; Byte records are tightly packed, least significant byte first.
         (let* ((size (field-bytes type))
                (bits (loop for j downfrom (1- size) to 0
                            with bits = 0
                            do (setf bits (+ (ash bits 8) (aref data (+ i j))))
                            finally (return bits))))
           (cond ((eq type 'single-float) (prim:%primitive 'bits-single bits))
                 ((eq type 'double-float) (prim:%primitive 'bits-double bits))
                 ((and (eq (first type) 'signed-byte) (logbitp (1- (second type)) bits))
                  (- bits (ash 1 (second type))))
                 (t bits))))
        ((and (eq type 'single-float) (typep data '(simple-array (unsigned-byte 32) (*))))
         (prim:%primitive 'bits-single (aref data i)))
        (t (aref data i))))

(defun write-lane (data i type x)
  (unless (typep x type) (error 'type-error :datum x :expected-type type))
  (cond ((complex-field-p type)
         (let* ((part (second type))
                (step (if (typep data '(simple-array (unsigned-byte 8) (*)))
                          (field-bytes part) 1)))
           (write-lane data i part (realpart x))
           (write-lane data (+ i step) part (imagpart x))))
        ((typep data '(simple-array (unsigned-byte 8) (*)))
         (let ((bits (cond ((eq type 'single-float) (prim:%primitive 'single-bits x))
                           ((eq type 'double-float) (prim:%primitive 'double-bits x))
                           (t x))))
           (dotimes (j (field-bytes type))
             (setf (aref data (+ i j)) (ldb (byte 8 (* j 8)) bits)))))
        ((and (eq type 'single-float) (typep data '(simple-array (unsigned-byte 32) (*))))
         (setf (aref data i) (prim:%primitive 'single-bits x)))
        (t (setf (aref data i) x)))
  x)

(defun lane-form (name path data index columnp new)
  (let ((all (leaves name)))
    (multiple-value-bind (offset type width) (field-index name path all)
      (let* ((words (word-layout-p all))
             (storage (if columnp `(svref ,data ,offset) data))
             (position (cond (columnp (if (complex-field-p type) `(* 2 ,index) index))
                             (words `(+ (* ,index ,width) ,offset))
                             (t `(+ (* ,index ,(byte-offset all)) ,(byte-offset all offset)))))
             (place `(aref ,storage ,position)))
        (cond ((or (complex-field-p type) (and (not columnp) (not words)))
               (if new `(write-lane ,storage ,position ',type ,new)
                   `(read-lane ,storage ,position ',type)))
              ((or columnp (not (eq type 'single-float)))
               (if new `(setf ,place ,new) place))
              (new `(progn (setf ,place (prim:%primitive 'single-bits ,new)) ,new))
              (t `(prim:%primitive 'bits-single ,place)))))))

;; Expand each path to a constant column or interleaved offset. AREF checks
;; bounds in either layout. No record is materialized for a field access.
(defun access-form (name array i path new)
  (let ((data (gensym)) (type (nth-value 1 (field-index name path))))
    `(let ((,data (checked-data ',name ,array)))
       (check-type ,i (integer 0 *))
       ,@(when new `((check-type ,new ,type)))
       (if (simple-vector-p ,data)
           ,(lane-form name path data i t new)
           ,(lane-form name path data i nil new)))))

(defmacro value-field (name array index &rest path)
  "Read or SETF a scalar at the literal field PATH of record INDEX in ARRAY of type NAME."
  (let ((a (gensym)) (i (gensym)))
    `(let ((,a ,array) (,i ,index))
       ,(access-form name a i path nil))))

(define-setf-expander value-field (name array index &rest path)
  (let ((a (gensym)) (i (gensym)) (new (gensym)))
    (values (list a i) (list array index) (list new)
            (access-form name a i path new)
            (access-form name a i path nil))))

(defmacro record-access (name array index &optional new)
  ;; The VM has checked the index and resolved displacement.
  (let ((data (gensym)))
    (labels ((expand (type path value columnp)
               (if (scalar-type type)
                   (lane-form name path data index columnp value)
                   (cons (if value 'progn (constructor type))
                         (loop for (slot field-type) in (fields type)
                               for accessor = (intern (format nil "~A-~A" (symbol-name type)
                                                              (symbol-name slot))
                                                      (symbol-package type))
                               collect (expand field-type (append path (list slot))
                                               (when value `(,accessor ,value)) columnp))))))
      `(let ((,data (packed-data ,array)))
         ,@(when new `((check-type ,new ,name)))
         (if (simple-vector-p ,data)
             ,(expand name nil new t)
             ,(expand name nil new nil))
         ,@(when new (list new))))))

(defun float-at (data index)
  (if (typep data '(simple-array single-float (*)))
      (aref data index)
      (prim:%primitive 'bits-single (aref data index))))

(defun update-one (dst di scale src si steps)
  ;; Reproduce the thread's floating-point traps before storing this record.
  (let ((sum (float-at dst di))
        (x (float-at src si))
        (same (and (eq dst src) (= di si))))
    (dotimes (j steps)
      (incf sum (* scale (if same sum x))))
    (setf (aref dst di)
          (if (typep dst '(simple-array single-float (*)))
              sum (prim:%primitive 'single-bits sum)))))

(declaim (inline axpy-column single-float-axpy!))

(defun axpy-column (dst scale src start end)
  ;; A negative count returns to the Lisp loop's safepoint for pending
  ;; work. A short nonnegative count needs scalar arithmetic with traps.
  (loop while (< start end)
        do (let ((done (prim:%primitive 'f32-axpy dst start 1 (- end start) scale src start)))
             (cond ((minusp done) (decf start done))
                   (t (incf start done)
                      (when (< start end)
                        (update-one dst start scale src start 1)
                        (incf start))))))
  dst)

(defun single-float-axpy! (dst scale src &key (start 0))
  "Add SCALE times SRC to DST once per element and return DST.
Visit START through the end, then the elements before START in order."
  (check-type dst (simple-array single-float (*)))
  (check-type scale single-float)
  (check-type src (simple-array single-float (*)))
  (let ((n (length dst)))
    (unless (= n (length src))
      (error "Both vectors must have the same length."))
    (unless (and (integerp start) (<= 0 start n))
      (error "Invalid start ~S for vector length ~D." start n))
    (axpy-column dst scale src start n)
    (unless (zerop start)
      (axpy-column dst scale src 0 start))
    dst))

(defstruct (view (:constructor make-view (data offset stride type))
                 (:predicate nil) (:copier nil))
  (data nil :read-only t) (offset 0 :read-only t)
  (stride 1 :read-only t) (type nil :read-only t))

(defun column (a path &optional like)
  (let ((v (multiple-value-call #'make-view (value-slice a path))))
    (when (and like (not (equal (view-type v) (view-type like))))
      (error "Incompatible field types ~S and ~S." (view-type v) (view-type like)))
    v))

(defun element (v i)
  (read-lane (view-data v) (+ (view-offset v) (* i (view-stride v))) (view-type v)))

(defun (setf element) (x v i)
  (write-lane (view-data v) (+ (view-offset v) (* i (view-stride v))) (view-type v) x))

(defun native-single-p (data type)
  (and (eq type 'single-float) (not (typep data '(simple-array (unsigned-byte 8) (*))))))

(defun value-axpy! (array destination scale source &key (steps 1) (start 0) end)
  "Add SCALE times SOURCE to DESTINATION, performing STEPS updates per record in [START, END)."
  (check-type steps (integer 0 *))
  (multiple-value-bind (dst di stride type) (value-slice array destination)
    (multiple-value-bind (src si step other) (value-slice array source)
      (unless (equal type other) (error "Incompatible field types ~S and ~S." type other))
      (unless (typep scale type)
        (error 'type-error :datum scale :expected-type type))
      (unless end (setf end (length array)))
      (unless (and (integerp start) (integerp end) (<= 0 start end (length array)))
        (error "Invalid range ~S to ~S for length ~D." start end (length array)))
      (cond ((zerop steps))
            ((not (native-single-p dst type))
             (loop with same = (equal destination source)
                   for i from start below end
                   for index = (+ di (* i stride))
                   for sum = (read-lane dst index type)
                   for x = (read-lane src (+ si (* i step)) type)
                   do (dotimes (j steps)
                        (incf sum (* scale (if same sum x)))
                        (unless (typep sum type)
                          (error 'type-error :datum sum :expected-type type)))
                      (write-lane dst index type sum)))
            ((and (= steps 1) (= stride 1))
             (axpy-column dst scale src start end))
            (t
             (incf di (* stride start))
             (incf si (* stride start))
             (loop with limit = (floor 4096 steps)
                   while (< start end)
                   do (let* ((count (min limit (- end start)))
                             (done (if (zerop count) 0
                                       (prim:%primitive 'f32-axpy-steps dst di stride count
                                                        scale src si steps))))
                        (when (or (zerop count) (< done count))
                          (update-one dst (+ di (* stride done)) scale src
                                      (+ si (* stride done)) steps)
                          (incf done))
                        (incf di (* stride done))
                        (incf si (* stride done))
                        (incf start done)))))))
  array)

(defun value-sum (array path)
  "Sum a numeric field from left to right, with arbitrary precision integer sums."
  (multiple-value-bind (data offset stride type) (value-slice array path)
    (let ((sum (field-zero type)))
      (if (native-single-p data type)
          (loop for start from 0 below (length array) by 4096
                for count = (min 4096 (- (length array) start))
                for result = (prim:%primitive 'f32-sum data offset stride count sum)
                do (cond (result (setf sum result))
                         (t (dotimes (i count)
                              (incf sum (float-at data (+ offset (* i stride)))))))
                   (incf offset (* stride count)))
          (dotimes (i (length array))
            (incf sum (read-lane data (+ offset (* i stride)) type))))
      sum)))

(defstruct (binding (:constructor make-binding (path index type))
                    (:copier nil) (:predicate nil))
  (path nil :read-only t) (index 0 :read-only t) (type nil :read-only t))

(defun map-bindings (name)
  ;; Slots 0..2 remember the last destination and two inputs. Each refers
  ;; to an immutable binding in the rest of this vector, never to an
  ;; argument path (which may change) or to a particular array.
  (let* ((all (leaves name))
         (table (make-array (+ 3 (length all)) :initial-element nil)))
    (loop for (path type) in all for index from 0
          do (setf (svref table (+ 3 index)) (make-binding path index (scalar-type type))))
    table))

(defun find-binding (table slot path)
  (loop for index from 3 below (length table)
        for entry = (svref table index)
        when (equal path (binding-path entry))
          return (setf (svref table slot) entry)
        finally (error "No scalar field ~S." path)))

(declaim (inline cached-binding))

(defun cached-binding (table slot path)
  ;; Use the same snapshot for the comparison and return. A concurrent
  ;; map can replace the hint without changing any binding.
  (let* ((entry (svref table slot))
         (key (and entry (binding-path entry))))
    (if (and key (consp path)
             (eq (car path) (car key))
             (equal (cdr path) (cdr key)))
        entry
        (find-binding table slot path))))

(defun map-strided (array destination op left right)
  (let* ((d (column array destination))
         (a (column array left d)) (b (column array right d)))
    (dotimes (i (length array) array)
      (setf (element d i) (funcall op (element a i) (element b i))))))

(defun miser-ext:value-map! (array destination op left right)
  "Store LEFT OP RIGHT in DESTINATION for each record, in index order."
  (let* ((name (packed-name array)) (data (packed-data array))
         (code (ecase op (+ 0) (- 1) (* 2))))
    (unless (simple-vector-p data)
      (return-from miser-ext:value-map! (map-strided array destination op left right)))
    (let* ((table (get name 'map-bindings))
           (d (cached-binding table 0 destination))
           (a (cached-binding table 1 left))
           (b (cached-binding table 2 right))
           (type (binding-type d)))
      (unless (and (eq type (binding-type a)) (eq type (binding-type b)))
        (error "Incompatible field types for ~S." op))
      (when (complex-field-p type)
        (return-from miser-ext:value-map! (map-strided array destination op left right)))
      (let ((dst (svref data (binding-index d)))
            (x (svref data (binding-index a)))
            (y (svref data (binding-index b)))
            (i 0) (n (length array)))
        (loop while (< i n)
              do (let ((done (prim:%primitive 'numeric-map dst x y i nil code)))
                   (cond ((minusp done) (decf i done))
                         (t (incf i done)
                            (when (< i n)
                              (write-lane dst i type (funcall op (aref x i) (aref y i)))
                              (incf i))))))))
    array))

(defun inner-product (a x b y step n)
  (let ((sum (field-zero (view-type a))))
    (dotimes (k n sum)
      (incf sum (* (element a (+ x k)) (element b (+ y (* k step))))))))

(defun miser-ext:value-dot (array left right)
  "Return the unconjugated inner product of two fields."
  (let ((a (column array left)))
    (inner-product a 0 (column array right a) 0 1 (length array))))

(defun extremum (array path fn)
  (let ((a (column array path)))
    (when (or (complex-field-p (view-type a)) (zerop (length array)))
      (error "An extremum requires a nonempty real field."))
    (loop with result = (element a 0)
          for i from 1 below (length array)
          do (setf result (funcall fn result (element a i)))
          finally (return result))))

(defun miser-ext:value-min (array path)
  "Return the minimum of a nonempty real field."
  (extremum array path #'min))

(defun miser-ext:value-max (array path)
  "Return the maximum of a nonempty real field."
  (extremum array path #'max))

(defun miser-ext:value-matmul! (dst out left x right y m k n)
  "Multiply row-major M by K and K by N fields into the M by N field OUT of DST."
  (check-type m (integer 0 *))
  (check-type k (integer 0 *))
  (check-type n (integer 0 *))
  (unless (and (= (length dst) (* m n)) (= (length left) (* m k)) (= (length right) (* k n)))
    (error "Matrix dimensions do not match the field lengths."))
  (let* ((d (column dst out))
         (a (column left x d)) (b (column right y d)))
    ;; Snapshot only aliased inputs, including row-major square products.
    (when (and (eq dst left) (equal out x)) (setf a (column (copy-seq left) x)))
    (when (and (eq dst right) (equal out y)) (setf b (column (copy-seq right) y)))
    (dotimes (i m dst)
      (dotimes (j n)
        (setf (element d (+ (* i n) j)) (inner-product a (* i k) b j n k))))))

(defun miser-ext:value-compare (array op left right)
  "Return a bit vector of elementwise comparisons."
  (let* ((a (column array left)) (b (column array right a))
         (mask (make-array (length array) :element-type 'bit)))
    (unless (member op (if (complex-field-p (view-type a)) '(= /=) '(= /= < <= > >=)))
      (error "Invalid comparison ~S for ~S." op (view-type a)))
    (dotimes (i (length array) mask)
      (setf (bit mask i) (if (funcall op (element a i) (element b i)) 1 0)))))

(defun check-mask (array mask)
  (unless (and (bit-vector-p mask) (= (length mask) (length array)))
    (error "Expected one mask bit per record.")))

(defun miser-ext:value-select! (array destination mask yes no)
  "Store YES for set bits of MASK and NO for clear bits, and return ARRAY."
  (check-mask array mask)
  (let* ((d (column array destination))
         (a (column array yes d)) (b (column array no d)))
    (dotimes (i (length array) array)
      (setf (element d i) (element (if (plusp (bit mask i)) a b) i)))))

(defun convert-number (x type)
  (cond ((complex-field-p type)
         (complex (convert-number (realpart x) (second type))
                  (convert-number (imagpart x) (second type))))
        ((not (zerop (imagpart x))) (error "Cannot discard a nonzero imaginary part."))
        ((symbolp type) (float (realpart x) (field-zero type)))
        (t (truncate (realpart x)))))

(defun miser-ext:value-convert! (array destination source)
  "Convert SOURCE into DESTINATION, truncating toward zero for integer fields."
  (let ((d (column array destination)) (s (column array source)))
    (dotimes (i (length array) array)
      (setf (element d i) (convert-number (element s i) (view-type d))))))

(defun check-indices (array indices)
  (check-type indices vector)
  (loop for i across indices
        unless (and (integerp i) (<= 0 i) (< i (length array)))
          do (error "Invalid record index ~S." i)))

(defun miser-ext:value-gather (array indices)
  "Copy records in index order, preserving the source layout."
  (check-indices array indices)
  (let ((result (make-value-array (packed-name array) (length indices)
                                  :layout (if (simple-vector-p (packed-data array)) ':soa ':aos))))
    (dotimes (i (length indices) result)
      (setf (aref result i) (aref array (aref indices i))))))

(defun miser-ext:value-scatter! (array indices source)
  "Write SOURCE records in order. The last write to a repeated index wins."
  (unless (and (eq (packed-name array) (packed-name source))
               (= (length indices) (length source)))
    (error "Incompatible scatter source or index count."))
  (check-indices array indices)
  (let ((source (if (eq source array) (copy-seq source) source))
        (indices (copy-seq indices)))
    (dotimes (i (length source) array)
      (setf (aref array (aref indices i)) (aref source i)))))

(defun miser-ext:value-filter (array mask)
  "Copy the records selected by MASK, preserving order."
  (check-mask array mask)
  (let ((indices (make-array (count 1 mask))) (j 0))
    (dotimes (i (length mask))
      (when (plusp (bit mask i))
        (setf (aref indices j) i)
        (incf j)))
    (miser-ext:value-gather array indices)))
