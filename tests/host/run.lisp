(defpackage #:miser-internal/tests/host/run
  (:use #:cl)
  (:export
   #:deftest
   #:check
   #:signals)
  (:documentation
   "Tests of runtime library code in the host Lisp, against the host as an oracle.

The library stages listed below are loaded into the host with every
COMMON-LISP symbol that they define shadowed, by a package MISER-HOST-CL
that their packages use instead of COMMON-LISP, as MISER-XC stands in for it
in the cross-compiler. The primitive operators of MISER-INTERNAL/KERNEL/PRIMITIVES
are emulated: data vectors are host simple arrays and array headers are
host structures. #. forms are evaluated with the host's own COMMON-LISP, as
in the cross-compiler. The test files then compare the library's functions
with the host's.

Run as: sbcl --script tests/host/run.lisp

The exit status is 0 if every test passes and 1 otherwise."))

(in-package #:miser-internal/tests/host/run)

(defparameter *root*
  (merge-pathnames "../../" (make-pathname :name nil :type nil :version nil
                                           :defaults *load-truename*))
  "The repository directory.")

(defparameter *stages* '("arrays/" "sequences/")
  "The library stages under test, in build order.")

(defparameter *test-files* '("arrays" "sequences")
  "The test files in tests/host/, in order.")

(defun %exit (code)
  (let ((sbcl (and (find-package '#:sb-ext) (find-symbol "EXIT" '#:sb-ext)))
        (ccl (and (find-package '#:ccl) (find-symbol "QUIT" '#:ccl))))
    (cond (sbcl (funcall sbcl :code code :abort t))
          (ccl (funcall ccl code))
          (t (error "Do not know how to exit this Lisp.")))))

(defun %source (name)
  (merge-pathnames name (merge-pathnames "src/" *root*)))

(load (%source "layout.lisp"))
(load (%source "build-order.lisp"))
(load (%source "kernel/primitives.lisp"))
(load (%source "ext/miser-ext.lisp"))
(defmacro miser-ext:defglobal (name value &optional documentation)
  `(defvar ,name ,value ,@(when documentation (list documentation))))
(load (%source "compiler/target.lisp"))

(defpackage #:miser-internal/tests/host/emulation
  (:use #:cl)
  (:local-nicknames (#:target #:miser-internal/compiler/target)
                    (#:prim #:miser-internal/kernel/primitives))
  (:export #:header #:header-p #:header-data #:header-dimensions))

(load (%source "kernel/widetags.lisp"))

(defpackage #:miser-internal/kernel/traps
  (:use)
  (:export #:set-trap-handler))

(defun miser-internal/kernel/traps:set-trap-handler (name handler)
  (declare (ignore name))
  handler)

(defpackage #:miser-internal/numbers/representation
  (:use)
  (:export #:coerce-float))

(defun miser-internal/numbers/representation:coerce-float (x type)
  (coerce x type))

(defpackage #:miser-internal/kernel/strings
  (:use)
  (:export #:make-builder #:builder-add-string #:builder-string))

;; The sequence library copies whole strings. Use the host's character units
;; for both the lengths and the ranges, rather than encoding them as UTF-8.
(defun miser-internal/kernel/primitives:%byte-length (string)
  (length string))

(defun miser-internal/kernel/strings:make-builder (capacity)
  (declare (ignore capacity))
  (make-string-output-stream))

(defun miser-internal/kernel/strings:builder-add-string (builder string)
  (write-string string builder))

(defun miser-internal/kernel/strings:builder-string (builder)
  (get-output-stream-string builder))


;;;; The emulated primitives

(in-package #:miser-internal/tests/host/emulation)

(defstruct header
  "An array header: its words, and its dimensions as a simple vector."
  data fill-pointer displacement dimensions)

(defparameter *kinds*
  '((:simple-vector t nil) (:string character #\Nul) (:bit-vector bit 0)
    (:u8-vector (unsigned-byte 8) 0) (:s8-vector (signed-byte 8) 0)
    (:u16-vector (unsigned-byte 16) 0) (:s16-vector (signed-byte 16) 0)
    (:u32-vector (unsigned-byte 32) 0) (:s32-vector (signed-byte 32) 0)
    (:u64-vector (unsigned-byte 64) 0) (:s64-vector (signed-byte 64) 0)
    (:single-float-vector single-float 0f0) (:double-float-vector double-float 0d0))
  "Each kind of data vector, as (widetag host-element-type zero).")

(defun %kind (object)
  "Return the entry of *KINDS* for the host data vector OBJECT, or NIL. Host base
strings, such as symbol names, are strings too."
  (and (typep object '(simple-array * (*)))
       (find-if (lambda (kind) (equal (upgraded-array-element-type (second kind))
                                      (upgraded-array-element-type
                                       (cond ((stringp object) 'character)
                                             (t (array-element-type object))))))
                *kinds*)))

(defun prim:%type-code (object)
  (let ((kind (%kind object)))
    (cond (kind (target:widetag (first kind)))
          ((header-p object) (target:widetag ':array-header))
          ((symbolp object) (target:widetag ':symbol))
          (t 200))))

(defun prim:%header-info (object)
  (cond ((header-p object) (length (header-dimensions object)))
        (t (length object))))

(defun prim:%typep (object class)
  (case class
    ((:array) (or (header-p object) (and (%kind object) t)))
    ((:vector) (or (and (%kind object) t)
                   (and (header-p object) (= (length (header-dimensions object)) 1))))
    ((:simple-vector) (simple-vector-p object))
    ((:simple-string) (and (stringp object) (typep object '(simple-array * (*)))))
    ((:fixnum) (typep object 'fixnum))
    (otherwise (error "No emulation of the type class ~S." class))))

(defun %slot (slot)
  (ecase slot
    ((:data) 'header-data)
    ((:fill-pointer) 'header-fill-pointer)
    ((:displacement) 'header-displacement)))

(defun prim:%object-ref (object type slot)
  (assert (and (eq type ':array-header) (header-p object)))
  (funcall (%slot slot) object))

(defun prim:%object-set (object type slot value)
  (assert (and (eq type ':array-header) (header-p object)))
  (funcall (fdefinition (list 'setf (%slot slot))) value object))

(defun %dimension-index (index)
  (- index (1+ (target:slot-index ':array-header ':displacement))))

(defun prim:%object-ref-x (object index)
  (svref (header-dimensions object) (%dimension-index index)))

(defun prim:%object-set-x (object index value)
  (setf (svref (header-dimensions object) (%dimension-index index)) value))

(defun prim:%allocate (widetag info)
  (assert (eq widetag ':array-header))
  (make-header :dimensions (make-array info :initial-element nil)))

(defun prim:%allocate-vector (widetag length)
  (destructuring-bind (type zero) (rest (assoc widetag *kinds*))
    (make-array length :element-type type :initial-element zero)))

(defun %element (vector index)
  "Return the data vector and index of element INDEX of the vector VECTOR, as AREF1
finds them, signaling errors as AREF1 traps."
  (let ((top t))
    (loop
      (unless (typep index 'fixnum)
        (error 'type-error :datum index :expected-type 'fixnum))
      (cond ((%kind vector)
             (unless (< -1 index (length vector))
               (error "Index ~D is out of bounds for ~S." index vector))
             (return (values vector index)))
            ((and (header-p vector) (or (not top) (= (length (header-dimensions vector)) 1)))
             (unless (< -1 index (reduce '* (header-dimensions vector)))
               (error "Index ~D is out of bounds for ~S." index vector))
             (when (integerp (header-displacement vector))
               (incf index (header-displacement vector)))
             (setf vector (header-data vector)
                   top nil))
            (t (error 'type-error :datum vector :expected-type 'vector))))))

(defun prim:%aref1 (vector index)
  (multiple-value-bind (data index) (%element vector index)
    (aref data index)))

(defun prim:%set-aref1 (vector index value)
  (multiple-value-bind (data index) (%element vector index)
    (setf (aref data index) value)))

(defun prim:%set-svref (vector index value)
  (setf (svref vector index) value))

(defun %check-range (vector start end)
  (unless (and (%kind vector) (<= 0 start end (length vector)))
    (error "Bad range ~D to ~D of ~S." start end vector)))

(defun %fill-vector (vector item start end)
  (%check-range vector start end)
  (fill vector item :start start :end end))

(defun %replace-vector (target target-start source source-start source-end)
  (%check-range source source-start source-end)
  (%check-range target target-start (+ target-start (- source-end source-start)))
  (replace target source :start1 target-start :start2 source-start :end2 source-end))

(defun %bit-boole (table result a b count)
  (dotimes (i count result)
    (setf (sbit result i) (ldb (byte 1 (+ (* 2 (sbit a i)) (sbit b i))) table))))

(defun %substring (string start end)
  (%check-range string start (or end (length string)))
  (subseq string start end))

(defun %mapped-string (string map start end)
  (let ((part (%substring string start end)))
    (concatenate 'string (subseq string 0 start)
                 (ecase map
                   ((1) (string-upcase part))
                   ((2) (string-downcase part))
                   ((3) (reverse part)))
                 (and end (subseq string end)))))

(defun %concatenated-string (strings)
  (and (every #'stringp strings)
       (apply #'concatenate 'string strings)))

(defun %string-from-elements (vector count)
  (and (every #'characterp (subseq vector 0 count))
       (coerce (subseq vector 0 count) 'string)))

(defun %compare-strings (a a-start a-end b b-start b-end folded)
  (let* ((a (%substring a a-start a-end)) (b (%substring b b-start b-end))
         (k (mismatch a b :test (if folded #'char-equal #'char=))))
    (cond ((null k) 0)
          ((if folded (string-lessp a b) (string< a b)) (- (1+ k)))
          (t (1+ k)))))

(defun %search-string (a a-start a-end b b-start b-end folded from-end)
  (search (%substring a a-start a-end) (%substring b b-start b-end)
          :test (if folded #'char-equal #'char=) :from-end from-end))

(defun prim:%primitive (name &rest arguments)
  (apply (cond ((string= name "FILL-VECTOR") '%fill-vector)
               ((string= name "REPLACE-VECTOR") '%replace-vector)
               ((string= name "BIT-BOOLE") '%bit-boole)
               ((string= name "SUBSTRING") '%substring)
               ((string= name "MAPPED-STRING") '%mapped-string)
               ((string= name "CONCATENATED-STRING") '%concatenated-string)
               ((string= name "STRING-FROM-ELEMENTS") '%string-from-elements)
               ((string= name "COMPARE-STRINGS") '%compare-strings)
               ((string= name "SEARCH-STRING") '%search-string)
               (t (error "No emulation of the primitive ~S." name)))
         arguments))

;;;; Loading the library

(in-package #:miser-internal/tests/host/run)

(defun %library-files ()
  (mapcan (lambda (stage) (miser-internal/build-order:stage-files (list stage) *root*)) *stages*))

(defun %read-forms (path)
  "Return the forms of the file at PATH, read after defining the package of its
first form, a defpackage, and the name of that package."
  (with-open-file (stream path :external-format ':utf-8)
    (let ((*package* (find-package '#:cl-user))
          (*read-eval* t)
          (forms '()))
      (loop
        (let ((form (read stream nil stream)))
          (when (eq form stream)
            (let ((forms (reverse forms)))
              (return (values forms (string (second (first forms)))))))
          (push form forms)
          (when (and (consp form) (member (first form) '(defpackage in-package)))
            (eval form)))))))

(defun %defined-name (form)
  "Return the COMMON-LISP symbol that the top-level FORM defines, or NIL."
  (let ((name (and (consp form)
                   (member (first form) '(defun defmacro defconstant defvar defparameter
                                          defsetf define-compiler-macro deftype))
                   (second form))))
    (when (and (consp name) (eq (first name) 'setf))
      (setf name (second name)))
    (and (symbolp name)
         (eq (symbol-package name) (find-package '#:common-lisp))
         name)))

(defun %shadowing-package (names)
  "Make MISER-HOST-CL, which exports every COMMON-LISP symbol but NAMES, which it
shadows with its own symbols. Those that name host types name them too."
  (let ((package (make-package '#:miser-host-cl :use '(#:common-lisp))))
    (shadow (mapcar 'symbol-name names) package)
    (do-external-symbols (symbol '#:common-lisp)
      (export (list (find-symbol (symbol-name symbol) package)) package))
    (dolist (name names package)
      (let ((symbol (find-symbol (symbol-name name) package)))
        (when (ignore-errors (typep nil name) t)
          (eval `(deftype ,symbol (&rest arguments)
                   (cond (arguments (cons ',name arguments))
                         (t ',name)))))))))

(defun %host-cl (form)
  "Return FORM with the shadowing symbols of MISER-HOST-CL replaced by those of
COMMON-LISP, outside quoted data, for evaluation by the host as the
cross-compiler does with #."
  (cond ((and (consp form) (eq (first form) 'quote)) form)
        ((consp form) (cons (%host-cl (car form)) (%host-cl (cdr form))))
        ((and (symbolp form) (eq (symbol-package form) (find-package '#:miser-host-cl)))
         (find-symbol (symbol-name form) '#:common-lisp))
        (t form)))

(defun %read-host-eval (stream subchar argument)
  (declare (ignore subchar argument))
  (eval (%host-cl (read stream t nil t))))

(defun %rewrite-defpackage (form)
  (list* (first form) (second form)
         (mapcar (lambda (option)
                   (cond ((eq (first option) ':use)
                          (cons ':use (substitute "MISER-HOST-CL" "CL" (mapcar 'string (rest option))
                                                  :test 'string=)))
                         (t option)))
                 (cddr form))))

(defun %load-file (path)
  "Load the file at PATH into the host, form by form, using MISER-HOST-CL."
  (with-open-file (stream path :external-format ':utf-8)
    (let ((*package* (find-package '#:cl-user))
          (*readtable* (copy-readtable nil))
          (*read-eval* t))
      (set-dispatch-macro-character #\# #\. '%read-host-eval)
      (loop
        (let ((form (read stream nil stream)))
          (when (eq form stream)
            (return))
          (eval (cond ((and (consp form) (eq (first form) 'defpackage)) (%rewrite-defpackage form))
                      (t form))))))))

(defun %load-library ()
  (let ((names '())
        (packages '()))
    (dolist (path (%library-files))
      (multiple-value-bind (forms package) (%read-forms path)
        (push package packages)
        (dolist (form forms)
          (pushnew (%defined-name form) names))))
    (mapc 'delete-package packages)
    (%shadowing-package (remove nil names))
    (handler-bind ((style-warning 'muffle-warning))
      (with-compilation-unit ()
        (mapc '%load-file (%library-files))))))

;;;; Tests

(defvar *tests* '()
  "The tests, in the order they were defined.")

(defvar *failures* '()
  "The failures of the test being run, latest first.")

(defmacro deftest (name &body body)
  "Define NAME as a test that runs BODY, which makes checks."
  `(progn
     (defun ,name () ,@body)
     (unless (member ',name *tests*)
       (setf *tests* (append *tests* (list ',name))))
     ',name))

(defun check (ok control &rest arguments)
  "Record a failure, described by CONTROL and ARGUMENTS, unless OK. Return OK."
  (unless ok
    (push (apply 'format nil control arguments) *failures*))
  ok)

(defmacro signals (type form)
  "Check that FORM signals a condition of TYPE."
  `(check (handler-case (progn ,form nil)
            (,type () t))
          "~S does not signal ~S." ',form ',type))

(defun %run-test (test)
  (let ((*failures* '()))
    (handler-case (funcall test)
      (error (condition)
        (push (format nil "error: ~A" condition) *failures*)))
    (format t "~&~:[FAIL~;ok  ~] ~(~A~)~%" (null *failures*) test)
    (dolist (failure (reverse *failures*))
      (format t "~&       ~A~%" failure))
    (null *failures*)))

(%exit (handler-case
           (progn
             (%load-library)
             (dolist (name *test-files*)
               (%load-file (merge-pathnames (format nil "tests/host/~A.lisp" name) *root*)))
             (let ((failed (count nil (mapcar '%run-test *tests*))))
               (format t "~&~D of ~D tests failed.~%" failed (length *tests*))
               (cond ((zerop failed) 0)
                     (t 1))))
         (error (condition)
           (format t "~&error: ~A~%" condition)
           1)))
