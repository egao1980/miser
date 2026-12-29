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

(defstruct triple a b c)

(defun %x-then-y (object other)
  (let ((x (point-x object)))
    (setq object other)
    (list x (point-y object))))

(defun %y-after-optional-x (object skip)
  (unless skip (point-x object))
  (point-y object))

(defun %y-after-escape (object other function)
  (catch 'escape
    (setq object other)
    (funcall function)
    (point-x object))
  (point-y object))

(defun %sum-points (list)
  (let ((sum 0))
    (dolist (point list sum)
      (incf sum (+ (point-x point) (point-y point))))))

(defun %w-after-x (object)
  (list (point-x object) (point3-w object) (point-y object)))

(defun %set-y-after-x (object other)
  (let ((x (point-x object)))
    (setq object other)
    (setf (point-y object) x)))

(deftest repeated-structure-accesses
  ;; Only the first access through a variable tests the structure of its
  ;; value. A TRIPLE has the slots of a POINT, so a later access that
  ;; trusted an earlier one for another value would read it silently.
  (let ((point (make-point :x 1 :y 2))
        (triple (make-triple :a 7 :b 8 :c 9)))
    (flet ((refused-p (function &rest arguments)
             (handler-case (progn (apply function arguments) nil)
               (type-error () t))))
      (check (equal (list (point-x point) (point-y point) (point-z point) (point-x point))
                    '(1 2 1 1)))
      (check (equal (%x-then-y point (make-point :x 5 :y 6)) '(1 6)))
      (check (refused-p '%x-then-y point triple))
      (check (= (%y-after-optional-x point nil) 2))
      (check (refused-p '%y-after-optional-x triple t))
      (check (= (%y-after-escape triple point (lambda ())) 2))
      (check (refused-p '%y-after-escape point triple (lambda () (throw 'escape nil))))
      (check (= (%sum-points (list point (make-point :x 3 :y 4))) 10))
      (check (refused-p '%sum-points (list point triple)))
      (check (equal (%w-after-x (make-point3 1 4)) '(1 4 5)))
      (check (refused-p '%w-after-x point))
      (check (= (%set-y-after-x point (make-point :x 0)) 1))
      (check (refused-p '%set-y-after-x point triple))
      (check (= (triple-b triple) 8)))))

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

(deftest structure-typecase
  (flet ((classify (x)
           (etypecase x
             ((or record base) 'base)
             (derived 'derived)
             (printed-child 'child)
             (printed 'parent)
             (point 'point)
             (point3 'point3)
             (integer 'integer))))
    ;; A parent may come before or after a child, or be the only match.
    (check (eq (classify (make-derived)) 'base))
    (check (eq (classify (make-printed-child)) 'child))
    (check (eq (classify (make-point5 3)) 'point))
    (check (eq (classify 42) 'integer))
    (let ((x (make-boa)))
      (check (handler-case (progn (classify x) nil)
               (type-error (e) (eq x (type-error-datum e))))))))

(deftest structure-dispatch-with-checked-predicate
  ;; A block-free inline expansion looks like the LET around a TYPEP
  ;; test, but its parameter binding can also check a proclaimed type.
  (let ((name (gensym "CHECKED-P")))
    (proclaim `(ftype (function (fixnum) t) ,name))
    (proclaim `(inline ,name))
    (eval `(miser-internal/kernel/primitives:%defun ',name
             (miser-internal/kernel/primitives:named-lambda ,name (x)
               (miser-internal/kernel/primitives:%struct-typep x 'point))))
    (let* ((body `(let ((key y))
                    (cond ((,name key) 1)
                          ((typep key '(or record base derived printed printed-child)) 2))))
           (fn (compile nil `(lambda (y) ,body)))
           (object (make-derived)))
      (check (handler-case (progn (funcall fn object) nil)
               (type-error (e) (and (eq object (type-error-datum e))
                                    (eq 'fixnum (type-error-expected-type e))))))
      (let ((*error-output* (make-broadcast-stream)))
        (check (nth-value 2 (compile nil `(lambda (y)
                                            (declare (string y))
                                            (locally (declare (optimize (safety 0)))
                                              ,body)))))))))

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

(deftest slots-in-native-code
  ;; The functions are called often enough to be compiled, first with the exact
  ;; type, then with those that include it, and with objects of other types.
  (%redefine '(defstruct warm a b) nil)
  (%redefine '(defstruct (warm-1 (:include warm)) c) nil)
  (%redefine '(defstruct (warm-2 (:include warm-1)) d) nil)
  (%redefine '(defstruct (warm-3 (:include warm-2)) e) nil)
  (%redefine '(defstruct warm-other a b c d) nil)
  (flet ((functions ()
           (values (compile nil '(lambda (x) (warm-p x)))
                   (compile nil '(lambda (x) (warm-b x)))
                   (compile nil '(lambda (x v) (setf (warm-b x) v)))
                   (compile nil '(lambda (x) (warm-1-p x)))
                   (compile nil '(lambda (x) (warm-1-c x)))))
         (try (function &rest arguments)
           (handler-case (apply function arguments) (type-error () :caught))))
    (dotimes (round 2)
      (multiple-value-bind (p b set-b p1 c) (functions)
        (let* ((exact (funcall 'make-warm :a 1 :b 2))
               (included (list (funcall 'make-warm-1 :b 2 :c 3) (funcall 'make-warm-2 :b 2 :c 3)
                               (funcall 'make-warm-3 :b 2 :c 3)))
               (others (list nil t 5 1.5d0 #\a 'warm "warm" (list 1 2) (vector 1 2 3) #'car (expt 10 30)
                             (funcall 'make-warm-other :b 2 :c 3) (find-class 'warm)
                             (defstruct:find-layout 'warm))))
          (flet ((same (want function &rest arguments)
                   (dotimes (i 600)
                     (let ((got (apply #'try function arguments)))
                       (unless (eql got want)
                         (check (eql got want))
                         (return))))))
            (same t p exact)
            (same 2 b exact)
            (same 2 set-b exact 2)
            (same nil p1 exact)
            (same :caught c exact)
            (dolist (x (if (= round 0) included (reverse included)))
              (same t p x)
              (same 2 b x)
              (same 2 set-b x 2)
              (same t p1 x)
              (same 3 c x))
            (dolist (x others)
              (same nil p x)
              (same :caught b x)
              (same :caught set-b x 1)
              (same nil p1 x)
              (same :caught c x))
            (same t p exact)
            ;; Compiled code goes on with the instances of a new definition.
            (when (= round 1)
              (%redefine '(defstruct warm a b more) 'continue)
              (same t p (funcall 'make-warm :b 2))
              (same 2 b (funcall 'make-warm :b 2))
              (same :caught c (funcall 'make-warm :b 2)))))))))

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

(defvar *load-events*)

(defun %compile-literal (*loaded-graph*)
  "Compile and load a reference to the graph, returning its copy and the
order in which its load forms ran."
  (let ((*package* (find-package '#:miser-internal/tests/lisp/structures))
        (*load-events* '())
        (source "build/graph-literal.lisp"))
    (with-open-file (out source :direction ':output :if-exists ':supersede)
      (write-line "(setq *loaded-graph* '#.*loaded-graph*)" out))
    (let ((tape (compile-file source :verbose nil :print nil)))
      (setf *loaded-graph* nil)
      (load tape)
      (values *loaded-graph* (nreverse *load-events*)))))

(defstruct node name early late)

(defmethod make-load-form ((node node) &optional environment)
  (declare (ignore environment))
  (let ((name (node-name node)))
    (values `(progn
               (push '(create ,name) *load-events*)
               (make-node :name ',name :early ',(node-early node)))
            `(progn
               (setf (node-late ',node) ',(node-late node))
               (push '(init ,name) *load-events*)))))

(deftest tape-load-form-order
  ;; Creation and initialization impose opposite orders, regardless of
  ;; which end of the chain the file mentions first.
  (let* ((a (make-node :name 'a))
         (b (make-node :name 'b :early a))
         (c (make-node :name 'c :early (vector b a))))
    (setf (node-late a) (list c b)
          (node-late b) c)
    (dolist (root (list a c))
      (check (equal (nth-value 1 (%compile-literal root))
                    '((create a) (create b) (create c) (init c) (init b) (init a))))))
  ;; Filling the point can create B. It must not displace A's independent
  ;; initialization from immediately after A's creation.
  (let ((a (make-node :name 'a :late 42)))
    (setf (node-early a) (make-point :x a :y (make-node :name 'b :early a)))
    (check (equal (nth-value 1 (%compile-literal a))
                  '((create a) (init a) (create b) (init b))))))

(deftest tape-nested-initializations
  (let* ((a (make-node :name 'a))
         (b (make-node :name 'b))
         (c (make-node :name 'c))
         (outer (vector a b))
         (inner (vector c)))
    (setf (node-late a) outer
          (node-late b) inner
          (node-late c) (list inner a))
    (multiple-value-bind (copy events) (%compile-literal outer)
      (let* ((a (svref copy 0))
             (inner (node-late (svref copy 1)))
             (links (node-late (svref inner 0))))
        (check (eq copy (node-late a)))
        (check (eq inner (first links)))
        (check (eq a (second links))))
      (dolist (name '(a b c))
        (check (= 1 (count (list 'create name) events :test 'equal)))
        (check (= 1 (count (list 'init name) events :test 'equal)))))))

(deftest tape-shared-cycle
  ;; The scan enters the cycle through X; A's initialization enters it through Z.
  (dolist (constructor '(list vector))
    (let* ((b (make-node :name 'b))
           (a (make-node :name 'a :early b))
           (z (vector nil))
           (x (vector (funcall constructor z))))
      (setf (node-late b) (vector (make-point :x a) x)
            (node-late a) z
            (svref z 0) x)
      (let* ((a (%compile-literal a))
             (z (node-late a))
             (x (svref z 0)))
        (check (eq (elt (svref x 0) 0) z))
        (check (eq x (svref (node-late (node-early a)) 1)))))))

(defstruct ticket number)
(defstruct receipt count)
(defvar *registry*)

(defmethod make-load-form ((ticket ticket) &optional environment)
  (declare (ignore environment))
  (values '(make-ticket)
          `(progn
             (setf (ticket-number ',ticket) ,(ticket-number ticket))
             (push (cons ',ticket ',*registry*) *load-events*))))

(defmethod make-load-form ((receipt receipt) &optional environment)
  (declare (ignore environment))
  (values '(make-receipt)
          `(setf (receipt-count ',receipt) (hash-table-count ',*registry*))))

(deftest tape-structural-keys
  ;; Registration needs only the table's identity. Insertion needs the
  ;; initialized numbers, and the receipt needs the entries in place.
  (let* ((*registry* (make-hash-table :test 'equalp))
         (tickets (make-hash-table :test 'equalp)))
    (setf (gethash (make-ticket :number 1) tickets) 'one
          (gethash (make-ticket :number 2) tickets) 'two
          (gethash tickets *registry*) 'registered
          (gethash 'receipt *registry*) (make-receipt))
    (multiple-value-bind (copy registrations) (%compile-literal (list tickets *registry*))
      (destructuring-bind (tickets registry) copy
        (check (= 2 (receipt-count (gethash 'receipt registry))))
        (check (eq (gethash tickets registry) 'registered))
        (check (= 2 (hash-table-count tickets)))
        (check (eq (gethash (make-ticket :number 1) tickets) 'one))
        (check (eq (gethash (make-ticket :number 2) tickets) 'two))
        (check (= 2 (length registrations)))
        (check (every (lambda (pair) (eq (cdr pair) registry)) registrations)))))
  ;; A key can also contain a table supplied by its creation form.
  (let* ((*registry* (make-hash-table :test 'equalp))
         (table (make-hash-table :test 'equalp))
         (key (make-node :early table)))
    (setf (gethash 0 table) (make-ticket :number 1)
          (gethash key *registry*) 'found)
    (destructuring-bind (registry key) (%compile-literal (list *registry* key))
      (check (eq (gethash key registry) 'found)))))

(defclass probe ()
  ((early :initarg :early :initform nil :reader probe-early)
   (form :initarg :form :initform nil :reader probe-form)
   (value :accessor probe-value)))

(defmethod make-load-form ((probe probe) &optional environment)
  (declare (ignore environment))
  (values `(make-instance 'probe :early ',(probe-early probe))
          (when (probe-form probe)
            `(setf (probe-value ',probe) ,(probe-form probe)))))

(deftest tape-observe-saved-slots
  ;; The second point needs an object whose creation needs the observer.
  (let* ((p (make-point))
         (q (make-point))
         (observer (make-instance 'probe :early p :form `(point-x (point-x ',p)))))
    (setf (point-x p) q (point-y p) observer
          (point-x q) (make-instance 'probe :early observer) (point-y q) p)
    (let ((object (point-x (%compile-literal q))))
      (check (eq object (probe-value (probe-early object))))))
  ;; A shared vector must not hide a dependency on a slot store.
  (let* ((point (make-point :y 42))
         (v (vector point))
         (observer (make-instance 'probe :early point :form `(point-y (svref ',v 0)))))
    (setf (point-x point) observer)
    (dolist (root (list (list v observer) (list observer v)))
      (let ((copy (%compile-literal root)))
        (check (eql 42 (probe-value (find-if-not 'vectorp copy))))))))

(deftest tape-nested-table-values
  ;; The two table keys differ only in their values, themselves tables.
  (dolist (test '(eq equalp))
    (let* ((outer (make-hash-table :test 'equalp))
           (a (make-hash-table :test test))
           (b (make-hash-table :test test))
           (u (make-hash-table :test 'equalp))
           (v (make-hash-table :test 'equalp))
           (key (make-instance 'probe :form `',outer))
           (other (make-instance 'probe :form `(list ',u ',v))))
      (setf (gethash key u) 1 (gethash key v) 2
            (gethash key a) u (gethash key b) v
            (gethash a outer) 'a (gethash b outer) 'b (gethash other outer) 'other)
      (destructuring-bind (table a b) (%compile-literal (list outer a b))
        (check (= 3 (hash-table-count table)))
        (check (eq 'a (gethash a table)))
        (check (eq 'b (gethash b table)))))))

(deftest tape-key-owner-lookup
  ;; The key needs its owner's identity, not the result of the lookup.
  (let* ((registry (make-hash-table :test 'equalp))
         (key (make-node :late 99))
         (owner (make-instance 'probe :form `(gethash ',key ',registry))))
    (setf (node-early key) owner
          (gethash key registry) 'present)
    (let ((copy (%compile-literal (list registry owner key))))
      (check (eq 'present (probe-value (second copy))))
      (check (eq 'present (gethash (third copy) (first copy)))))))

(defstruct bundle tickets)

(defmethod make-load-form ((bundle bundle) &optional environment)
  (declare (ignore environment))
  ;; Rebuild a mutable container rather than saving a literal vector or list.
  (let* ((tickets (bundle-tickets bundle))
         (items (map 'list (lambda (ticket) `',ticket) tickets)))
    (if (vectorp tickets)
        `(make-bundle :tickets (vector ,@items))
        (values '(make-bundle) `(setf (bundle-tickets ',bundle) (list ,@items))))))

(deftest tape-rebuilt-key-containers
  (dolist (constructor '(vector list))
    (let* ((*registry* (make-hash-table :test 'equalp))
           (items (funcall constructor (make-ticket :number 1)))
           (key (make-bundle :tickets items)))
      (setf (gethash key *registry*) 'found)
      ;; Whether or not the original container occurs elsewhere in the
      ;; file, the rebuilt one still needs its ticket initialized.
      (dolist (prefix (list nil (list items items)))
        (let ((copy (%compile-literal (append prefix (list *registry* key)))))
          (destructuring-bind (table key) (last copy 2)
            (check (eq 'found (gethash key table)))
            (check (eq 'found (gethash (make-bundle :tickets items) table)))))))))

(defstruct loader path)

(defmethod make-load-form ((loader loader) &optional environment)
  (declare (ignore environment))
  `(progn
     (load ,(loader-path loader))
     *loaded-point*))

(deftest tape-loads-within-tapes
  ;; The outer tape loads the inner one when only the start of a list is on the
  ;; loader's stack. The rest makes the stack and the table of objects grow.
  (let* ((elements (loop :for i :below 1000 :collect (list i)))
         (inner "build/inner.tape")
         (outer "build/outer.tape")
         (*loaded-graph* nil)
         (*loaded-point* nil)
         (miser-internal/compiler/tape:*load-form-compiler* 'miser-internal/compiler/compile-file::%load-form-template))
    (miser-internal/compiler/tape:write-tape
     inner (list (list ':call 'set '*loaded-point* elements)))
    (miser-internal/compiler/tape:write-tape
     outer (list (list ':call 'set '*loaded-graph*
                       (list* 'start (make-loader :path inner) (append elements elements)))))
    (load outer)
    (check (equal *loaded-point* elements))
    (check (equal *loaded-graph* (list* 'start elements (append elements elements))))
    (check (eq (third *loaded-graph*) (nth 1002 *loaded-graph*)))))

(deftest loaded-and-redefined-structure-functions
  (let ((*package* (find-package '#:miser-internal/tests/lisp/structures))
        (source "build/loaded-struct-def.lisp")
        (tape "build/loaded-struct-def.tape"))
    (unwind-protect
         (progn
           (with-open-file (out source :direction ':output :if-exists ':supersede)
             (write-line "(in-package #:miser-internal/tests/lisp/structures)" out)
             (write-line "(defstruct tape-box (x 0) (y 1 :read-only t))" out))
           (compile-file source :verbose nil :print nil)
           (dolist (sym '(tape-box-p tape-box-x tape-box-y))
             (remprop sym 'defstruct:structure-function))
           (load tape)
           (let ((use-loaded (compile nil '(lambda (b v)
                                             (when (tape-box-p b)
                                               (setf (tape-box-x b) v)
                                               (+ (tape-box-x b) (tape-box-y b))))))
                 (use-kernel (compile nil '(lambda (p s)
                                             (list (pathnamep p) (hash-table-p p)
                                                   (synonym-stream-symbol s)))))
                 (box (funcall 'make-tape-box :x 2 :y 3))
                 (syn (make-synonym-stream '*standard-output*)))
             (check (= (funcall use-loaded box 10) 13))
             (check (equal (funcall use-kernel (pathname "x") syn) '(t nil *standard-output*)))
             #-miser-no-development-tools
             (progn
               (check (null (miser-ext:function-callees use-loaded)))
               (check (null (miser-ext:function-callees use-kernel))))))
      (when (probe-file source) (delete-file source))
      (when (probe-file tape) (delete-file tape))))
  ;; EVAL-defined structures open-code until redefined or unbound.
  (let ((*package* (find-package '#:miser-internal/tests/lisp/structures)))
    (eval '(defstruct eval-box (a 1) (b 2) (c 3)))
    (let ((b (funcall 'make-eval-box :a 4 :b 5 :c 6))
          (initial (compile nil '(lambda (x) (when (eval-box-p x) (eval-box-a x))))))
      (check (= (funcall initial b) 4))
      #-miser-no-development-tools
      (check (null (miser-ext:function-callees initial)))
      (eval '(defun eval-box-a (x) (declare (ignore x)) 99))
      (check (= (funcall (compile nil '(lambda (x) (eval-box-a x))) b) 99))
      (let ((stored nil))
        (setf (fdefinition '(setf eval-box-b))
              (lambda (v x) (declare (ignore x)) (setq stored v)))
        (check (= (funcall (compile nil '(lambda (x v) (setf (eval-box-b x) v))) b 77) 77))
        (check (= stored 77))
        (check (= (funcall 'eval-box-b b) 5)))
      (setf (symbol-function 'eval-box-c) (lambda (x) (declare (ignore x)) ':custom))
      (check (eq (funcall (compile nil '(lambda (x) (eval-box-c x))) b) ':custom))
      (fmakunbound 'eval-box-p)
      (let ((pred-caller (handler-bind ((style-warning #'muffle-warning))
                           (compile nil '(lambda (x) (eval-box-p x))))))
        (check (handler-case (progn (funcall pred-caller b) nil)
                 (undefined-function (e) (eq (cell-error-name e) 'eval-box-p)))))
      (eval '(defmacro eval-box-c (x) `(list ':macro ,x)))
      (check (equal (funcall (compile nil '(lambda (x) (eval-box-c x))) 8) '(:macro 8))))
    ;; Incompatible redefinition clears STRUCTURE-FUNCTION from removed slots,
    ;; and redefining as a :TYPE structure clears open-coding on its functions.
    (%redefine '(defstruct (shrunk (:predicate is-shrunk-1)) a b) nil)
    (%redefine '(defstruct (shrunk (:predicate is-shrunk-2)) x y z) 'continue)
    (let ((fresh (funcall 'make-shrunk :x 10 :y 20 :z 30))
          (stale-slot (compile nil '(lambda (o) (shrunk-b o))))
          (stale-pred (compile nil '(lambda (o) (is-shrunk-1 o)))))
      (check (eq ':caught (handler-case (funcall stale-slot fresh) (type-error () ':caught))))
      (check (not (funcall stale-pred fresh))))
    (eval '(defstruct morphed (v 1)))
    (eval '(defstruct (morphed (:type list) :named) (v 1)))
    (let ((item (funcall 'make-morphed :v 5))
          (fn (compile nil '(lambda (m)
                              (when (morphed-p m)
                                (setf (morphed-v m) (+ (morphed-v m) 3)))))))
      (check (= (funcall fn item) 8))
      (check (equal item '(morphed 8))))
    ;; Stripping compile-time properties removes STRUCTURE-FUNCTION while keeping #S.
    (miser-internal/kernel/environment:remove-compile-time-properties 'shrunk-x)
    (miser-internal/kernel/environment:remove-compile-time-properties 'shrunk)
    (check (null (get 'shrunk-x 'defstruct:structure-function)))
    (check (eq (defstruct:structure-constructor 'shrunk) 'make-shrunk))))
