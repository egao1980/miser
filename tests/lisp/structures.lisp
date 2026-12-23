(defpackage #:miser-internal/tests/lisp/structures
  (:use #:cl #:miser-internal/tests/lisp/harness)
  (:local-nicknames (#:defstruct #:miser-internal/kernel/defstruct))
  (:documentation "Tests of DEFSTRUCT, the structure contract, and SETF."))

(in-package #:miser-internal/tests/lisp/structures)

(defstruct point x (y 0) (z 1 :read-only t))

(defstruct (point3 (:include point (y 5)) (:constructor make-point3 (x &optional w)))
  w)

(defstruct (pair (:type list) :named) left right)

(defstruct (record (:conc-name rec-) (:predicate is-record) (:copier nil)) name)

(defstruct (base (:conc-name nil)) shared-x)

(defstruct (derived (:include base) (:conc-name nil)) only-y)

(defstruct (tagged (:type list) :named (:initial-offset 1)) a)

(defstruct (tagged2 (:type list) :named (:include tagged)) b)

(defstruct (bits (:type (vector bit)) (:initial-offset 1)) (a 0 :type bit) (b 1 :type bit))

;;; Slots named by symbols of the same names in other packages.
(defstruct (point5 (:include point (#:y 5)) (:constructor make-point5 (#:x &optional #:z))))

(defstruct (printed (:print-function (lambda (object stream depth)
                                       (declare (ignore object depth))
                                       (write-string "#<PRINTED>" stream))))
  x)

(defstruct (printed-child (:include printed)) y)

(defstruct (boa (:constructor make-boa (&optional (a) &key ((:bee b)) (c nil c-p))))
  (a 1) (b 2) (c 3) c-p)

(defstruct method-printed x)

(defmethod print-object ((object method-printed) stream)
  (write-string "#<METHOD-PRINTED>" stream))

(deftest print-object-methods-on-structures
  (check (string= (prin1-to-string (make-method-printed)) "#<METHOD-PRINTED>"))
  (check (string= (princ-to-string (list (make-method-printed))) "(#<METHOD-PRINTED>)"))
  (check (string= (write-to-string (make-method-printed) :pretty t) "#<METHOD-PRINTED>"))
  (check (string= (princ-to-string (make-point :x 1)) "#S(POINT :X 1 :Y 0 :Z 1)"))
  (check (string= (prin1-to-string (make-printed)) "#<PRINTED>"))
  ;; READTABLE is made by DEFSTRUCT but is not a STRUCTURE-OBJECT.
  (check (search "READTABLE" (prin1-to-string (copy-readtable nil)))))

(deftest structure-basics
  (let ((point (make-point :x 1)))
    (check (point-p point))
    (check (typep point 'point))
    (check (typep point 'structure-object))
    (check (equal (list (point-x point) (point-y point) (point-z point)) '(1 0 1)))
    (setf (point-x point) 10)
    (incf (point-y point) 2)
    (check (= (point-x point) 10))
    (check (= (point-y point) 2))
    (let ((copy (copy-point point)))
      (check (not (eq copy point)))
      (check (equalp copy point))
      (setf (point-x copy) 3)
      (check (= (point-x point) 10)))))

(deftest structure-inclusion
  ;; Compile a child against the description left by loading its parent,
  ;; not the one recorded while compiling this file.
  (let ((*package* (find-package '#:miser-internal/tests/lisp/structures)))
    (eval '(defstruct (late-child (:include point3)) tag))
    (let ((child (read-from-string "#S(late-child :x 7 :tag 42)")))
      (check (point3-p child))
      (check (= (point-x child) 7))
      (check (= (point-y child) 5))
      (check (= (funcall 'late-child-tag child) 42))))
  (let ((point (make-point3 7 8)))
    (check (point-p point))
    (check (point3-p point))
    (check (not (point3-p (make-point))))
    (check (equal (list (point-x point) (point-y point) (point3-w point)) '(7 5 8)))
    (check (eq :caught (handler-case (point3-w (make-point)) (type-error () :caught))))
    (check (point3-p (copy-point point)))
    (check (eq :caught (handler-case (copy-point 42) (type-error () :caught))))
    (check (eq :caught (handler-case (copy-point3 (make-point)) (type-error () :caught)))))
  (let ((point (make-point5 3)))
    (check (equal (list (point-x point) (point-y point) (point-z point)) '(3 5 1))))
  (check (= (shared-x (make-base :shared-x 1)) 1))
  (let ((derived (make-derived :shared-x 2 :only-y 3)))
    (setf (shared-x derived) 4)
    (check (equal (list (shared-x derived) (only-y derived)) '(4 3)))))

(deftest typed-structures
  (let ((pair (make-pair :left 1 :right 2)))
    (check (equal pair '(pair 1 2)))
    (check (pair-p pair))
    (setf (pair-right pair) 3)
    (check (equal pair '(pair 1 3))))
  (let ((record (make-record :name "x")))
    (check (is-record record))
    (check (equal (rec-name record) "x")))
  (let ((tagged (make-tagged2 :a 1 :b 2)))
    (check (equal tagged '(nil tagged 1 tagged2 2)))
    (check (tagged-p tagged))
    (check (tagged2-p tagged))
    (check (not (tagged2-p (make-tagged :a 1))))
    (check (equal (list (tagged-a tagged) (tagged2-b tagged)) '(1 2))))
  ;; A vector of an element type is made with it, and a typed structure may
  ;; have a predicate only if it is named, in a vector that can hold its name.
  (let ((bits (make-bits :a 1)))
    (check (typep bits '(simple-array bit (3))))
    (check (equal (list (bits-a bits) (bits-b bits)) '(1 1)))
    (setf (bits-b bits) 0)
    (check (equal (coerce bits 'list) '(0 1 0)))
    (check (typep (copy-bits bits) '(vector bit))))
  (dolist (options '(((:type (vector single-float)) (:predicate p))
                     ((:type (vector single-float)) :named)))
    (check (eq :caught (handler-case (macroexpand-1 `(defstruct (s ,@options) a))
                         (error () :caught))))))

(deftest structure-options
  (check (string= (prin1-to-string (make-printed-child)) "#<PRINTED>"))
  (let ((boa (make-boa)))
    (check (equal (list (boa-a boa) (boa-b boa) (boa-c boa) (boa-c-p boa)) '(1 2 nil nil))))
  (let ((boa (make-boa 5 :bee 6 :c 7)))
    (check (equal (list (boa-a boa) (boa-b boa) (boa-c boa) (boa-c-p boa)) '(5 6 7 t))))
  (check (functionp (fdefinition 'copy-point))))

(deftest structure-printing
  (let ((*package* (find-package '#:miser-internal/tests/lisp/structures))
        (point (make-point :x 1 :y 2)))
    (flet ((%write (&rest arguments)
             (apply 'write-to-string point :pretty nil :escape t :readably nil arguments)))
      (check (string= (%write) "#S(POINT :X 1 :Y 2 :Z 1)"))
      (check (string= (%write :length 1) "#S(POINT :X 1 ...)"))
      (check (string= (%write :length 0) "#S(POINT ...)"))
      (setf (point-y point) (list point))
      (check (string= (%write :circle t) "#1=#S(POINT :X 1 :Y (#1#) :Z 1)"))
      ;; It reads back as the same circular structure.
      (let ((read (let ((*package* (find-package '#:miser-internal/tests/lisp/structures)))
                    (read-from-string "#1=#S(POINT :X #1# :Y (#1#) :Z #(#1#))"))))
        (check (eq (point-x read) read))
        (check (eq (first (point-y read)) read))
        (check (eq (svref (point-z read) 0) read))))))

(deftest structures-defined-not-at-top-level
  (let ((*package* (find-package '#:miser-internal/tests/lisp/structures)))
    (eval '(unless (find-class 'late-point nil)
             (defstruct late-point x))))
  (check (= (funcall 'late-point-x (funcall 'make-late-point :x 3)) 3)))

(defun %redefine (definition restart)
  "Evaluate DEFINITION, a DEFSTRUCT form, and if it redefines a structure
incompatibly, invoke RESTART, or decline if it is NIL. Return the names of the
restarts offered."
  (let ((*package* (find-package '#:miser-internal/tests/lisp/structures))
        (names '()))
    (handler-bind ((error
                     (lambda (condition)
                       (setq names (mapcar 'restart-name (compute-restarts condition)))
                       (when restart
                         (invoke-restart restart)))))
      (eval definition))
    names))

(deftest incompatible-redefinition
  (%redefine '(defstruct redefined a) nil)
  (let ((layout (defstruct:find-layout 'redefined))
        (old (funcall 'make-redefined :a 1)))
    ;; CLOS has made the structure's class before it is redefined.
    (check (eq (class-name (class-of old)) 'redefined))
    ;; The same definition again changes nothing, silently.
    (check (null (%redefine '(defstruct redefined a) nil)))
    (check (eq (defstruct:find-layout 'redefined) layout))
    ;; The error comes before anything changes, so declining it keeps the old
    ;; definition.
    (check (eq :declined (handler-case (%redefine '(defstruct redefined a b c) nil)
                           (error () :declined))))
    (check (eq (defstruct:find-layout 'redefined) layout))
    (check (not (fboundp 'redefined-c)))
    ;; CONTINUE gives the structure a new layout, which old instances lack.
    ;; Instances of another size cannot share a layout.
    (let ((names (%redefine '(defstruct redefined a b) 'continue)))
      (check (member 'continue names))
      (check (not (member 'miser-internal/kernel/objects::update-layout names))))
    (check (not (eq (defstruct:find-layout 'redefined) layout)))
    (check (not (typep old 'redefined)))
    (check (eq :caught (handler-case (funcall 'redefined-a old) (type-error () :caught))))
    (check (= (funcall 'redefined-b (funcall 'make-redefined :b 2)) 2))
    ;; The class of the structure is the same, with the new slots.
    (let ((new (funcall 'make-redefined :a 3 :b 4)))
      (check (eq (class-of new) (find-class 'redefined)))
      (check (= (slot-value new 'b) 4))))
  ;; UPDATE-LAYOUT keeps the layout, so that old instances take the new
  ;; definition's slots.
  (let ((layout (defstruct:find-layout 'redefined))
        (old (funcall 'make-redefined :a 1 :b 2)))
    (check (member 'miser-internal/kernel/objects::update-layout
                   (%redefine '(defstruct redefined a c)
                              'miser-internal/kernel/objects::update-layout)))
    (check (eq (defstruct:find-layout 'redefined) layout))
    (check (funcall 'redefined-p old))
    (check (= (funcall 'redefined-c old) 2))
    (check (= (slot-value old 'c) 2))))

(defstruct read-only-parent (x 1 :read-only t) (y 2 :type fixnum))

(defstruct (read-only-child (:include read-only-parent (x 2) (y 3))))

(defstruct (vector-structure (:type vector) :named) a)

(deftest included-slots-and-typed-structures
  ;; An included slot keeps its parent's read-only flag and type.
  (check (= (read-only-child-x (make-read-only-child)) 2))
  (check (not (fboundp '(setf read-only-child-x))))
  (check (eq (defstruct:slot-description-type
              (find 'y (defstruct:layout-slots (defstruct:find-layout 'read-only-child))
                    :key 'defstruct:slot-description-name))
             'fixnum))
  (check (handler-case (progn (macroexpand-1 '(defstruct (bad-child (:include read-only-parent
                                                                            (x 1 :read-only nil)))))
                              nil)
           (error () t)))
  ;; A structure of :TYPE VECTOR can be any vector of element type T.
  (let ((vector (make-array 2 :adjustable t :initial-contents '(vector-structure 42))))
    (check (vector-structure-p vector))
    (check (= (vector-structure-a vector) 42))
    (setf (vector-structure-a vector) 43)
    (check (= (aref vector 1) 43))))

(deftest layout-contract
  (let ((layout (defstruct:find-layout 'point3)))
    (check (eq (defstruct:layout-name layout) 'point3))
    (check (eq (defstruct:layout-name (defstruct:layout-parent layout)) 'point))
    (check (eq (defstruct:layout-of (make-point3 1)) layout))
    (check (equal (mapcar 'defstruct:slot-description-name (defstruct:layout-slots layout))
                  '(x y z w)))
    (check (defstruct:layout-includes-p layout (defstruct:find-layout 'point)))
    (check (= (defstruct:structure-ref (make-point :x 4) 0) 4))
    (check (eq (defstruct:structure-constructor 'point) 'make-point))
    (check (null (defstruct:structure-constructor 'point3)))
    (check (null (defstruct:structure-constructor 'pair)))))

(defun (setf thing-value) (value thing)
  (setf (car thing) value))

(deftest setf-functions
  (let ((thing (list 1)))
    (setf (thing-value thing) 2)
    (check (equal thing '(2)))
    (check (functionp (fdefinition '(setf thing-value))))
    (check (fboundp '(setf thing-value)))))

(deftest load-forms
  (let ((point (make-point :x 1 :y 2)))
    (multiple-value-bind (creation initialization) (make-load-form point)
      (let ((copy (eval creation)))
        (check (point-p copy))
        (eval (subst copy point initialization))
        (check (equalp copy point)))))
  (let ((point (make-point :x 5 :y 6)))
    (multiple-value-bind (creation initialization)
        (make-load-form-saving-slots point :slot-names '(x))
      (let ((copy (eval creation)))
        (eval (subst copy point initialization))
        (check (equal (list (point-x copy) (point-y copy)) '(5 nil))))))
  (let ((table (make-hash-table :test 'equal)))
    (setf (gethash "a" table) 1)
    (multiple-value-bind (creation initialization) (make-load-form table)
      (let ((copy (eval creation)))
        (eval (subst copy table initialization))
        (check (= (gethash "a" copy) 1))
        (check (eq (hash-table-test copy) 'equal))))))

(defmethod make-load-form ((point point3) &optional environment)
  (make-load-form-saving-slots point :slot-names '(x z w) :environment environment))

(defvar *loaded-graph*)
(defvar *loaded-point*)

(deftest tape-structure-slots
  (let* ((outer (vector nil nil))
         (point (make-point3 outer))
         (*loaded-graph* nil)
         (*loaded-point* nil)
         (path "build/structure-slots.tape")
         (miser-internal/compiler/tape:*load-form-compiler* nil))
    (setf (svref outer 0) point
          (svref outer 1) (make-point :x point :y outer)
          (point3-w point) point)
    (miser-internal/compiler/tape:write-tape path (list (list ':call 'set '*loaded-graph* outer)
                                                (list ':call 'set '*loaded-point* point)))
    (load path)
    (check (point3-p *loaded-point*))
    (check (not (eq point *loaded-point*)))
    (check (eq (svref *loaded-graph* 0) *loaded-point*))
    (check (eq (point3-w *loaded-point*) *loaded-point*))
    (check (eq (point-x *loaded-point*) *loaded-graph*))
    (check (null (point-y *loaded-point*)))
    (check (eql 1 (point-z *loaded-point*)))
    (let ((other (svref *loaded-graph* 1)))
      (check (eq (point-x other) *loaded-point*))
      (check (eq (point-y other) *loaded-graph*)))))

(deftest tape-structure-factory
  ;; A custom factory must see the patches even when it makes ordinary Miser structures.
  (let ((path "build/structure-factory.tape")
        (slots '()))
    (miser-internal/compiler/tape:write-tape
     path (list (list ':call 'identity (make-point3 10 40))))
    (miser-internal/compiler/load:read-tape
     path 'identity
     (lambda (kind &rest parts)
       (when (eq kind ':patch)
         (push (rest parts) slots))
       (apply 'miser-internal/compiler/load:miser-object kind parts)))
    (check (equal (nreverse slots) '((0 10) (2 1) (3 40))))))

(defstruct owner point observed)

(defmethod make-load-form ((owner owner) &optional environment)
  (declare (ignore environment))
  (let ((point (owner-point owner)))
    `(make-owner :point ',point :observed (point-y ',point))))

(deftest tape-structure-initialization-order
  (let* ((point (make-point :y 42))
         (owner (make-owner :point point))
         (*loaded-graph* nil)
         (*loaded-point* nil)
         (path "build/structure-order.tape")
         (miser-internal/compiler/tape:*load-form-compiler* 'miser-internal/compiler/compile-file::%load-form-template))
    (setf (point-x point) (list (vector owner)))
    (miser-internal/compiler/tape:write-tape
     path (list (list ':call 'set '*loaded-graph* owner)
                (list ':call 'set '*loaded-point* (make-owner :point (make-point :y 17)))))
    (load path)
    (let ((point (owner-point *loaded-graph*)))
      (check (eq *loaded-graph* (svref (car (point-x point)) 0)))
      (check (eql 42 (point-y point))))
    (check (eql 17 (owner-observed *loaded-point*)))))