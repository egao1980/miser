(defpackage #:miser-internal/ext/value
  (:use #:cl)
  (:local-nicknames (#:prim #:miser-internal/kernel/primitives))
  (:import-from #:miser-internal/arrays/storage #:value-fields #:value-vector-p)
  (:import-from #:miser-internal/kernel/traps #:set-trap-handler)
  (:import-from #:miser-ext #:defvalue #:make-value-array #:value-field #:value-slice #:value-axpy!
                #:single-float-axpy! #:value-sum)
  (:documentation "Fixed-layout values and packed arrays of 32-bit lanes."))

(in-package #:miser-internal/ext/value)

(defun fields (name)
  (or (and (symbolp name) (get name 'value-fields))
      (error "~S is not a value type." name)))

(defun scalar-p (type)
  (or (eq type 'single-float) (equal type '(unsigned-byte 32))))

(defun leaves (name)
  (or (get name 'value-leaves)
      (setf (get name 'value-leaves)
            (mapcan (lambda (field)
                      (destructuring-bind (slot type) field
                        (if (scalar-p type)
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
                   (or (scalar-p type) (and (not (eq name type)) (fields type))))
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
     (setf (get ',name 'read-value)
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
  (let ((leaves (leaves name))
        (v (prim:%allocate ':value-vector count)))
    (prim:%object-set v ':value-vector ':name name)
    (prim:%object-set v ':value-vector ':data
                      (ecase layout
                        (:aos (make-array (* count (length leaves))
                                          :element-type '(unsigned-byte 32) :initial-element 0))
                        (:soa (map 'vector
                                   (lambda (leaf)
                                     (let ((type (second leaf)))
                                       (make-array count :element-type type
                                                         :initial-element (if (eq type 'single-float) 0.0 0))))
                                   leaves))))
    v))

(defun value-slice (array path)
  "Return backing vector, offset, stride in lanes and scalar type for PATH."
  (multiple-value-bind (index type width) (field-index (packed-name array) path)
    (let ((data (packed-data array)))
      (if (simple-vector-p data)
          (values (svref data index) 0 1 type)
          (values data index width type)))))

(defun checked-data (name array)
  (unless (eq name (packed-name array))
    (error "Expected an array of ~S." name))
  (packed-data array))

;; Expand each path to a constant column or interleaved offset. AREF checks
;; bounds in either layout. No record is materialized for a field access.
(defun access-form (name array i path new)
  (multiple-value-bind (offset type width) (field-index name path)
    (let* ((data (gensym)) (floatp (eq type 'single-float))
           (column `(aref (svref ,data ,offset) ,i))
           (word `(aref ,data (+ (* ,i ,width) ,offset))))
      `(let ((,data (checked-data ',name ,array)))
         (check-type ,i (integer 0 *))
         ,@(when new `((check-type ,new ,type)))
         (if (simple-vector-p ,data)
             ,(if new `(setf ,column ,new) column)
             ,(cond ((not floatp) (if new `(setf ,word ,new) word))
                    (new `(progn (setf ,word (prim:%primitive 'single-bits ,new)) ,new))
                    (t `(prim:%primitive 'bits-single ,word))))))))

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
  ;; The VM has checked the logical index and resolved displacement. Load
  ;; the payload once and select one layout for the entire record.
  (let ((data (gensym)) (base (gensym)))
    (labels ((expand (type path value columnp)
               (cond ((scalar-p type)
                      (let* ((offset (field-index name path))
                             (place (if columnp
                                        `(aref (svref ,data ,offset) ,index)
                                        `(aref ,data (+ ,base ,offset))))
                             (bits (and (not columnp) (eq type 'single-float))))
                        (cond (value
                               `(setf ,place ,(if bits
                                                  `(prim:%primitive 'single-bits ,value)
                                                  value)))
                              (bits `(prim:%primitive 'bits-single ,place))
                              (t place))))
                     (t
                      (cons (if value 'progn (constructor type))
                            (loop for (slot field-type) in (fields type)
                                  for accessor = (intern (format nil "~A-~A" (symbol-name type)
                                                                 (symbol-name slot))
                                                         (symbol-package type))
                                  collect (expand field-type (append path (list slot))
                                                  (when value `(,accessor ,value)) columnp)))))))
      `(let ((,data (packed-data ,array)))
         ,@(when new `((check-type ,new ,name)))
         (if (simple-vector-p ,data)
             ,(expand name nil new t)
             (let ((,base (* ,index ,(length (leaves name)))))
               ,(expand name nil new nil)))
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

(defun float-index (name path all)
  (multiple-value-bind (index type) (field-index name path all)
    (unless (eq type 'single-float)
      (error "Expected a single-float field, got ~S." path))
    index))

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

(defun value-axpy! (array destination scale source &key (steps 1) (start 0) end)
  "Add SCALE times SOURCE to DESTINATION, performing STEPS updates per record in [START, END)."
  (check-type scale single-float)
  (check-type steps (integer 0 *))
  (let ((n (length array)))
    (unless end (setf end n))
    (unless (and (integerp start) (integerp end) (<= 0 start end n))
      (error "Invalid value array range ~S to ~S for length ~D." start end n)))
  (let* ((name (packed-name array))
         (all (leaves name))
         (data (packed-data array))
         (columns (simple-vector-p data))
         (di (float-index name destination all))
         (si (float-index name source all))
         (dst (if columns (svref data di) data))
         (src (if columns (svref data si) data)))
    (cond ((zerop steps))
          ((and (= steps 1) columns)
           (axpy-column dst scale src start end))
          (t
           (let ((stride (if columns 1 (length all))))
             (when columns (setf di 0 si 0))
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
  "Sum a single-float field from left to right, starting at 0.0."
  (multiple-value-bind (data offset stride type) (value-slice array path)
    (unless (eq type 'single-float) (error "Expected a single-float field."))
    (loop with sum = 0.0
          for start from 0 below (length array) by 4096
          for count = (min 4096 (- (length array) start))
          for result = (prim:%primitive 'f32-sum data offset stride count sum)
          do (cond (result (setf sum result))
                   (t (dotimes (i count)
                        (incf sum (float-at data (+ offset (* i stride)))))))
             (incf offset (* stride count))
          finally (return sum))))
