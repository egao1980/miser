(defpackage #:miser-internal/kernel/objects
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/kernel/widetags)
  (:import-from #:miser-internal/kernel/defstruct #:find-layout #:layout-of
                #:layout-slots #:slot-description-name #:slot-description-index #:structure-ref
                #:layout-length #:layout-name)
  (:import-from #:miser-internal/kernel/strings #:non-simple-string-p #:simple-string=)
  (:export
   #:mark-specialization
   #:pathname-key-length
   #:allocate-structure
   #:weak-vector-from-list)
  (:documentation
   "Equality, functions, weak-vector construction, and the continuable error,
with CONTINUE and UPDATE-LAYOUT restarts, of an incompatible DEFSTRUCT
redefinition."))

(in-package #:miser-internal/kernel/objects)

;;;; Equality

(defun %string-p (object)
  (or (simple-string-p object) (non-simple-string-p object)))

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
         (cond ((and (= (%type-code a) +widetag-u8-vector+) (= (%type-code b) +widetag-u8-vector+))
                ;; Octets are the same under any test, or they differ.
                (= 0 (%primitive 'compare-bytes a 0 size b 0 size)))
               (t (dotimes (i size t)
                    (unless (funcall test (row-major-aref a i) (row-major-aref b i))
                      (return nil))))))))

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

;;;; Weak vectors

(defun weak-vector-from-list (list)
  "Return a weak vector holding the elements of LIST."
  (let ((vector (%primitive 'make-weak-vector (length list)
                            #.(miser-internal/layout:constant-value
                               'miser-internal/layout::weakness-element)))
        (index 0))
    (dolist (item list vector)
      (%object-set-x vector (+ index 3) item)
      (setq index (+ index 1)))))
