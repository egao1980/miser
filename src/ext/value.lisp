(defpackage #:miser-internal/ext/value
  (:use #:cl)
  (:local-nicknames (#:prim #:miser-internal/kernel/primitives))
  (:import-from #:miser-ext #:defvalue #:make-value-array #:value-ref
                #:value-field #:value-slice #:value-axpy! #:value-sum)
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

(defun field-index (name path)
  (let* ((all (leaves name))
         (index (position path all :test #'equal :key #'first)))
    (unless index (error "No scalar field ~S in ~S." path name))
    (values index (second (nth index all)) (length all))))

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
               collect `(,slot (error "Missing field.") :type ,type :read-only t)))))

(defstruct (packed (:constructor packed (name count data))
                   (:copier nil) (:predicate nil))
  (name nil :read-only t)
  (count 0 :read-only t)
  (data nil :read-only t))

(defun make-value-array (name count &key (layout ':aos))
  "Allocate COUNT zeroed records of value type NAME."
  (check-type count (integer 0 *))
  (let ((leaves (leaves name)))
    (packed name count
            (ecase layout
              (:aos (make-array (* count (length leaves))
                                :element-type '(unsigned-byte 32) :initial-element 0))
              (:soa (map 'vector
                         (lambda (leaf)
                           (let ((type (second leaf)))
                             (make-array count :element-type type
                                         :initial-element (if (eq type 'single-float) 0.0 0))))
                         leaves))))))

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

(defun record-form (name a i type path new)
  (cond ((scalar-p type)
         (if new
             `(setf (value-field ,name ,a ,i ,@path) ,new)
             `(value-field ,name ,a ,i ,@path)))
        (t
         (cons (if new 'progn (constructor type))
               (loop for (slot field-type) in (fields type)
                     for accessor = (intern (format nil "~A-~A" (symbol-name type)
                                                    (symbol-name slot))
                                            (symbol-package type))
                     collect (record-form name a i field-type (append path (list slot))
                                          (when new `(,accessor ,new))))))))

(defmacro value-ref (name array index)
  "Read an independent record or replace it with SETF."
  (let ((a (gensym)) (i (gensym)))
    `(let ((,a ,array) (,i ,index))
       ,(record-form name a i name nil nil))))

(define-setf-expander value-ref (name array index)
  (let ((a (gensym)) (i (gensym)) (new (gensym)))
    (values (list a i) (list array index) (list new)
            `(progn (check-type ,new ,name)
                    ,(record-form name a i name nil new)
                    ,new)
            (record-form name a i name nil nil))))

(defun float-at (data index)
  (if (typep data '(simple-array single-float (*)))
      (aref data index)
      (prim:%primitive 'bits-single (aref data index))))

(defun value-axpy! (array destination scale source)
  "Add SCALE times SOURCE to DESTINATION in each record of ARRAY."
  (check-type scale single-float)
  (multiple-value-bind (dst di stride dt) (value-slice array destination)
    (multiple-value-bind (src si step st) (value-slice array source)
      (declare (ignore step))
      (unless (and (eq dt 'single-float) (eq st 'single-float))
        (error "Both paths must name single floats."))
      ;; Bound time between safepoints. Resume exceptional arithmetic in
      ;; Lisp to honor the thread's float traps and restarts.
      (loop with remaining = (packed-count array)
            for count = (min remaining 4096)
            while (plusp count)
            do (let ((done (prim:%primitive 'f32-axpy dst di stride count scale src si)))
                 (incf di (* stride done))
                 (incf si (* stride done))
                 (decf remaining done)
                 (when (< done count)
                   (let ((sum (+ (float-at dst di) (* scale (float-at src si)))))
                     (setf (aref dst di)
                           (if (typep dst '(simple-array single-float (*)))
                               sum (prim:%primitive 'single-bits sum))))
                   (incf di stride)
                   (incf si stride)
                   (decf remaining))))))
  array)

(defun value-sum (array path)
  "Sum a single-float field from left to right, starting at 0.0."
  (multiple-value-bind (data offset stride type) (value-slice array path)
    (unless (eq type 'single-float) (error "Expected a single-float field."))
    (loop with sum = 0.0
          for start from 0 below (packed-count array) by 4096
          for count = (min 4096 (- (packed-count array) start))
          for result = (prim:%primitive 'f32-sum data offset stride count sum)
          do (cond (result (setf sum result))
                   (t (dotimes (i count)
                        (incf sum (float-at data (+ offset (* i stride)))))))
             (incf offset (* stride count))
          finally (return sum))))
