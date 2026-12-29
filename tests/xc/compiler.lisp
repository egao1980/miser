(defpackage #:miser-internal/tests/xc/compiler
  (:use #:cl #:miser-internal/tests/xc/run)
  (:local-nicknames (#:assemble #:miser-internal/compiler/assemble)
                    (#:disassemble #:miser-internal/compiler/disassemble)
                    (#:compile-file #:miser-internal/compiler/compile-file)
                    (#:defstruct #:miser-internal/kernel/defstruct)
                    (#:tape #:miser-internal/compiler/tape)
                    (#:load #:miser-internal/compiler/load)
                    (#:ir #:miser-internal/compiler/ir)
                    (#:target #:miser-internal/compiler/target)
                    (#:build #:miser-internal/bootstrap/build)
                    (#:host #:miser-internal/bootstrap/host))
  (:documentation
   "Tests of the compiler that inspect the code it generates with the
disassembler, chiefly that calls are tail calls exactly in tail positions, of
its handling of declarations, and round trips through tape files."))

(in-package #:miser-internal/tests/xc/compiler)

(defun %compile (string)
  "Compile the lambda expression in STRING and return its template."
  (compile-file:compile-template (read-target string) 'test))

(defun %templates (template)
  "Return TEMPLATE and the templates among its constants, recursively."
  (let ((seen '()))
    (labels ((walk (template)
               (unless (member template seen)
                 (push template seen)
                 (loop :for constant :across (assemble:template-constants template)
                       :when (assemble:template-p constant)
                         :do (walk constant)))))
      (walk template))
    (nreverse seen)))

(defun %instructions (template)
  (disassemble:decode (assemble:template-bytecode template)))

(defun %opcodes (template)
  "Return the opcodes of TEMPLATE and of the templates in it."
  (loop :for template :in (%templates template)
        :append (mapcar 'second (%instructions template))))

(defun %calls (template name)
  "Return the opcodes of the global calls of the symbol named NAME in TEMPLATE
and the templates in it."
  (loop :for template :in (%templates template)
        :append (loop :for instruction :in (%instructions template)
                      :when (and (member (second instruction)
                                         '(:call-global :tail-call-global :call-global-w
                                           :tail-call-global-w))
                                 (string= (symbol-name (aref (assemble:template-constants template)
                                                             (third instruction)))
                                          name))
                        :collect (second instruction))))

(defun %tail (string &optional (name "F"))
  (let ((calls (%calls (%compile string) name)))
    (check (equal calls '(:tail-call-global)) "~A in ~A: ~S, not a tail call" name string calls)))

(defun %not-tail (string &optional (name "F"))
  (let ((calls (%calls (%compile string) name)))
    (check (and calls (every (lambda (op) (eq op ':call-global)) calls))
           "~A in ~A: ~S, not an ordinary call" name string calls)))

(deftest tail-positions
  (%tail "(lambda () (f))")
  (%tail "(lambda () (progn (g) (f)))")
  (%not-tail "(lambda () (progn (f) (g)))")
  (%tail "(lambda (x) (if x (f) (g)))")
  (%tail "(lambda (x) (if x (g) (f)))")
  (%tail "(lambda () (let ((y 1)) (f y)))")
  (%tail "(lambda () (let* ((y 1) (z y)) (f z)))")
  (%tail "(lambda () (flet ((h () (f))) (h)))")
  (%tail "(lambda () (labels ((h (n) (if n (h nil) (f)))) (h t)))")
  (%tail "(lambda () (macrolet ((m () '(f))) (m)))")
  (%tail "(lambda () (symbol-macrolet ((s (f))) s))")
  (%tail "(lambda () (locally (declare (optimize speed)) (f)))")
  (%tail "(lambda () (block b (f)))")
  (%tail "(lambda (x) (block b (when x (return-from b (f))) (g)))")
  (%tail "(lambda (x) (block b (when x (return-from b (g))) (f)))")
  (%tail "(lambda (x) (block b (catch 'k (when x (return-from b 1))) (f)))")
  (%tail "(lambda (x) (block b (unwind-protect (when x (return-from b 1)) (g)) (f)))")
  (%tail "(lambda (x) (cond (x (f)) (t (g))))")
  (%tail "(lambda (x) (cond (x (g)) (t (f))))")
  (%tail "(lambda (x) (case x ((1) (f)) (otherwise (g))))")
  (%tail "(lambda (x) (and x (f)))")
  (%tail "(lambda (x) (or x (f)))")
  (%tail "(lambda (x) (when x (f)))")
  (%tail "(lambda (x) (unless x (f)))")
  (%tail "(lambda () (the t (f)))")
  (%tail "(lambda () (multiple-value-bind (a b) (g) (f a b)))")
  (%not-tail "(lambda () (multiple-value-bind (a b) (f) (g a b)))")
  (%tail "(lambda (x) (block nil (dolist (y x) (g y)) (f)))")
  (%not-tail "(lambda (x) (dolist (y x) (f y)))"))

(deftest non-tail-positions
  (%not-tail "(lambda () (let ((*s* 1)) (declare (special *s*)) (f)))")
  (%not-tail "(lambda (*s*) (declare (special *s*)) (f))")
  (%not-tail "(lambda (&optional (*s* 1)) (declare (special *s*)) (f))")
  (%not-tail "(lambda () (catch 'tag (f)))")
  (%not-tail "(lambda () (unwind-protect (f) (g)))")
  (%not-tail "(lambda () (unwind-protect (g) (f)))")
  (%not-tail "(lambda () (block b (g (lambda () (return-from b 1))) (f)))")
  (%not-tail "(lambda () (tagbody (g (lambda () (go a))) a (f)))")
  (%not-tail "(lambda () (block b (tagbody (g (lambda () (go a))) a (return-from b (f)))))")
  (%not-tail "(lambda () (values (f)))")
  (%not-tail "(lambda (x) (setq x (f)))")
  (%not-tail "(lambda () (multiple-value-prog1 (f) (g)))")
  (%not-tail "(lambda () (multiple-value-prog1 (g) (f)))")
  (%not-tail "(lambda () (g (f)))")
  (%tail "(lambda () (g (f)))" "G")
  (%not-tail "(lambda () (tagbody (f)))")
  (%not-tail "(lambda () (block b (let ((*s* 1)) (declare (special *s*)) (return-from b (f)))))")
  (%not-tail "(lambda (s v) (progv s v (f)))")
  (%not-tail "(lambda (s v) (block b (progv s v (return-from b (f)))))")
  (%tail "(lambda (s v x) (block b (progv s v (when x (return-from b 1))) (f)))"))

(deftest tail-calls-of-functions-and-values
  (flet ((has (string op)
           (check (member op (%opcodes (%compile string))) "~A has no ~(~A~)" string op))
         (lacks (string op)
           (check (not (member op (%opcodes (%compile string)))) "~A has ~(~A~)" string op)))
    (has "(lambda (h) (funcall h 1))" ':tail-call)
    (has "(lambda (h l) (apply h l))" ':tail-apply)
    (has "(lambda (h) (multiple-value-call h (g)))" ':tail-mv-call)
    (has "(lambda () (multiple-value-bind (a b) (g) (f a b)))" ':mv-bind)
    (let ((code (%opcodes (%compile "(lambda ()
                                       (multiple-value-bind (x) (unwind-protect (f) (g)) x))"))))
      (check (not (intersection code '(:mv-bind :mv-list :dx-mv-list :values-list)))
             "A primary value went through a list or a multiple-value binding: ~S" code))
    (let ((code (%opcodes (%compile "(lambda ()
                                       (unwind-protect (multiple-value-prog1 (f) (g)) (h)))"))))
      (check (= 1 (count ':dx-mv-list code) (count ':values-list code))
             "The trailing form and the cleanup should share one save: ~S" code))
    (lacks "(lambda (x y) (multiple-value-setq (x y) (f)) (g x y))" ':mv-list)
    (lacks "(lambda () (multiple-value-call (lambda (&optional a) (f a)) (g)))" ':mv-bind)
    (lacks "(lambda (h) (catch 'x (funcall h)))" ':tail-call)
    (has "(lambda (h) (catch 'x (funcall h)))" ':call)
    (has "(lambda (h l) (let ((*s* 1)) (declare (special *s*)) (apply h l)))" ':apply)
    (lacks "(lambda (h l) (let ((*s* 1)) (declare (special *s*)) (apply h l)))" ':tail-apply)))

(deftest assembler-jumps
  (flet ((code (instructions)
           (%instructions (assemble:assemble (assemble:make-template) instructions 2 #()))))
    (dolist (op '(:jump-if-nil :jump-if-not-nil))
      (let ((code (code `((,op 0) (:car) (:label 0) (,op 1) (:return)
                          (:label 1) (:return-mv)))))
        (check (and (equal (mapcar 'second code) (list op ':car op ':return ':return-mv))
                    (= (third (first code)) (third (third code)) (first (fifth code))))
               "Only the taken branch should bypass the repeated test: ~S" code)))
    (let ((code (code '((:jump-if-not-eq 1 0) (:jump 1) (:label 0) (:car)
                        (:label 1) (:return)))))
      (check (and (equal (mapcar 'second code) '(:jump-if-eq :car :return))
                  (equal (rest (first code)) (list ':jump-if-eq 1 (first (third code)))))
             "The inverted branch lost its register or target: ~S" code))
    (let ((code (code '((:jump-if-not-nil 0) (:return) (:label 0) (:car)
                        (:label 1) (:jump-if-not-nil 1) (:return)))))
      (check (and (eq (second (third code)) ':car)
                  (= (third (first code)) (first (third code)))
                  (= (third (fourth code)) (first (fourth code))))
             "A jump skipped CAR or lost a loop: ~S" code))
    (dolist (op '(:catch :exit-point :protect))
      (let ((code (code `((,op 0 1) (:return) (:label 1) (:car) (:return)))))
        (check (and (eq (second (third code)) ':car)
                    (= (fourth (first code)) (first (third code))))
               "Lost the landing of ~S: ~S" op code)))
    (dolist (jump '((:jump 0) (:jump-if-nil 0) (:jump-if-not-nil 0)
                    (:jump-if-eq 1 0) (:jump-if-not-eq 1 0) (:jump-if-unbound 1 0)))
      (let ((code (code `((:lda 1) ,jump (:label 0) (:return)))))
        (check (equal code '((0 :ld-return 1)))
               "A fall-through branch or its former label blocked fusion: ~S" code)))
    (let ((code (code '((:jump-if-eq 0 1) (:lda 1) (:jump 1) (:label 1) (:return)))))
      (check (equal code '((0 :jump-if-eq 0 5) (3 :lda 1) (5 :return)))
             "Removing a jump lost a shared label: ~S" code))
    (let ((code (code '((:jump-if-eq-w 0 1) (:store-jump-w 1 0) (:cdr)
                        (:label 1) (:car) (:label 0) (:return)))))
      (check (equal code '((0 :jump-if-eq-w 0 12) (6 :store-jump-w 1 13) (12 :car) (13 :return)))
             "An explicit wide branch lost its target or fell through: ~S" code))
    (let ((code (code '((:jump 1) (:label 0) (:car) (:jump 0) (:label 1) (:return)))))
      (check (equal code '((0 :return))) "A dead cycle kept itself alive: ~S" code))
    (let ((code (code '((:jump 1) (:label 0) (:car) (:return)
                        (:label 1) (:jump-if-not-nil 0) (:return)))))
      (check (equal code '((0 :jump 4) (2 :car) (3 :return) (4 :jump-if-not-nil 2) (6 :return)))
             "A block reached only by a backward branch was lost: ~S" code)))
  (let ((template (%compile "(lambda (x) (tagbody (go end) skip (if x (g 1) (g 2)) end) (f))")))
    (check (and (equal (%opcodes template) '(:entry-exact :tail-call-global :return-mv))
                (= 1 (length (assemble:template-constants template)))
                (= (assemble:template-frame-size template)
                   (assemble:template-frame-size (%compile "(lambda (x) (declare (ignore x)) (f))"))))
           "An unreachable branch retained code, constants or frame slots: ~S" (%instructions template)))
  (check (equal (%opcodes (%compile "(lambda (x) (when x 'a) (f))"))
                '(:entry-exact :tail-call-global :return-mv))
         "A discarded constant left a redundant test")
  (check (equal (%opcodes (%compile "(lambda () (tagbody (go end) skip (g) end) (f))"))
                '(:entry-exact :tail-call-global :return-mv))
         "An unused tag revived unreachable code, or a tail call lost RETURN-MV"))

(deftest branch-widths
  (flet ((code (prefix padding suffix)
           (let ((forms (append prefix (make-list padding :initial-element '(:nop)) suffix)))
             (remove ':nop (%instructions (assemble:assemble (assemble:make-template) forms 2 #()))
                     :key 'second))))
    (check (equal (code '((:jump-if-unbound 1 0)) 127 '((:label 0) (:return)))
                  '((0 :jump-if-unbound 1 130) (130 :return)))
           "A displacement of 127 should fit in a byte")
    (check (equal (code '((:jump-if-unbound 1 0)) 128 '((:label 0) (:return)))
                  '((0 :jump-if-unbound-w 1 134) (134 :return)))
           "A displacement of 128 should take four bytes")
    (check (equal (code '((:label 0)) 125 '((:sta 1) (:jump 0)))
                  '((125 :store-jump 1 0)))
           "A fused back edge of -128 should fit in a byte")
    ;; The back edge initially needs -129. Widening it moves the forward
    ;; target from +127 to +130, so both branches must grow.
    (check (equal (code '((:label 0) (:jump-if-nil 1)) 125
                        '((:jump-if-not-nil 0) (:label 1) (:return)))
                  '((0 :jump-if-nil-w 135) (130 :jump-if-not-nil-w 0) (135 :return)))
           "Widening a back edge did not widen the branch across it")
    (check (equal (code '((:catch 0 0) (:protect 1 0) (:exit-point 0 0) (:jump-if-unbound 1 0))
                        32768 '((:label 0) (:return)))
                  '((0 :catch 0 32792) (6 :protect 1 32792) (12 :exit-point 0 32792)
                    (18 :jump-if-unbound-w 1 32792) (32792 :return)))
           "Branches and nonlocal exits should reach the distant target directly")))

(deftest conditional-values
  (let* ((code (%instructions (%compile "(lambda (x y)
                                           (let ((key 7))
                                             (if (and (eql x key) (eq y 'b)) (f) (g))))")))
         (jumps (remove-if-not (lambda (op) (eq (second op) ':jump-if-not-eq)) code)))
    (check (and (= 2 (length jumps))
                (= (fourth (first jumps)) (fourth (second jumps)))
                (not (intersection '(:eq :eql :jump-if-nil :jump) (mapcar 'second code))))
           "The two tests should branch directly to the same alternative: ~S" code))
  (check (member ':eql (%opcodes (%compile "(lambda (x) (if (eql x 1d0) (f) (g)))")))
         "An EQL test against a double float cannot use identity")
  (check (not (member ':eql (%opcodes (%compile "(lambda (x) (case x ((a b #\\c 7) 1)))"))))
         "A CASE on symbols, characters and fixnums can compare words")
  (check (member ':eql (%opcodes (%compile "(lambda (x) (eql 12345678901234567890 x))")))
         "Two equal bignums need not be identical")
  (let ((ops (%opcodes (%compile "(lambda (x y)
                                    (if (symbolp x) (eql x y) (eql y x)))"))))
    (check (and (member ':eq ops) (member ':eql ops))
           "Only the symbol arm can compare arbitrary operands by identity: ~S" ops))
  (check (member ':eql (%opcodes (%compile "(lambda (x y)
                                              (declare (type (signed-byte 64) x))
                                              (eql x y))")))
         "Equal signed words may be distinct bignums")
  (check (not (member ':not (%opcodes (%compile "(lambda (x y) (when (and x (not y)) (f)))"))))
         "A negated conjunct needs only a branch")
  (let ((template (%compile "(lambda () (if (and nil (f)) (g) 1))")))
    (check (and (null (%calls template "F")) (null (%calls template "G")))
           "An always-false conjunct retained unreachable calls"))
  (check (not (member ':lda-nil (%opcodes (%compile "(lambda (x y) (and x y))"))))
         "The false edge already has NIL")
  (let ((code (%opcodes (%compile "(lambda (x y) (g (or x y)))"))))
    (check (and (= 1 (count ':sta code)) (not (member ':jump code)))
           "The result of OR took a detour: ~S" code))
  (check (not (member ':not (%opcodes (%compile "(lambda (x) (if (atom x) 0 1))"))))
         "ATOM needs only a class test and a branch")
  (let ((template (%compile "(lambda (x) (let ((y x)) (list x y)))")))
    (check (= 1 (assemble:template-frame-size template))
           "An immutable alias needs no register: ~S" (%instructions template))))

(deftest case-dispatch
  (dolist (form '("(lambda (x) (case x ((a b c d e f g h) (hit)) (otherwise (miss))))"
                  "(lambda (x) (ecase x ((#\\a #\\b #\\c) 0) ((#\\d #\\e #\\f) 1)))"
                  "(lambda (x) (case x (-2 1) (-1 2) (0 3) (1 4) (2 5) (4 6)))"))
    (check (member ':switch (%opcodes (%compile form))) "No table for ~A" form))
  (%tail "(lambda (x) (case x ((0 1) 0) (2 3) (3 4) (4 5) (5 (f x)) (6 7)))")
  (let ((ops (%opcodes (%compile "(lambda (k x)
                                   (declare (double-float x))
                                   (case k ((0 1 2) (* x x)) ((3 4 5) (- x x))
                                           (otherwise (+ x x))))"))))
    (check (and (subsetp '(:switch :mul-f64 :sub-f64) ops)
                (intersection '(:add-f64 :ld-add-f64) ops))
           "Type flow missed a table arm or the fallthrough: ~S" ops))
  ;; A single distant destination widens the entire table, not just
  ;; its own jump. The other arms must remain reachable at a fixed stride.
  (let* ((fn (%compile (format nil "(lambda (x)
                                     (case x (1 ~{~A ~}) (2 2) (3 3) (4 4) (5 5) (6 6)))"
                               (make-list 40 :initial-element "(f)"))))
         (table (member ':switch (%instructions fn) :key 'second)))
    (check (and table (every (lambda (op) (eq (second op) ':jump-w))
                             (subseq (rest table) 0 6)))
           "Nonuniform or missing switch jumps: ~S" table)))

(deftest discarded-lists
  (let ((code (%opcodes (%compile "(lambda ()
                                    (list (cons (f) (g)) (list* (h) (multiple-value-list (k))))
                                    nil)"))))
    (check (and (= 4 (count ':call-global code)) (not (intersection '(:cons :mv-list) code)))
           "A discarded list was allocated or an argument was dropped: ~S" code))
  (check (member ':call (%opcodes (%compile "(lambda (x) (declare (notinline list)) (list x) nil)")))
         "A NOTINLINE list constructor was discarded"))

(deftest literal-bindings
  (let* ((template (%compile "(lambda () (let ((x 7)) (flet ((f () x)) #'f)))"))
         (inner (second (%templates template))))
    (check (and inner (zerop (assemble:template-frame-size template))
                (equal (%instructions inner) (%instructions (%compile "(lambda () 7)"))))
           "A local function need not close over a literal: ~S" (%instructions template)))
  (let ((template (%compile "(lambda () (let ((x nil)) (if x (f) (g))))")))
    (check (and (null (%calls template "F")) (%calls template "G"))
           "A known false test retained both branches: ~S" (%instructions template)))
  (let ((template (%compile "(lambda () (let ((x 7)) (list x x x)))")))
    (check (= 1 (assemble:template-frame-size template))
           "Repeated operands did not share a register: ~S" (%instructions template))))

(deftest integer-offsets
  (flet ((code (source) (%instructions (%compile source))))
    (check (equal (code "(lambda () ((lambda (index) (+ index 2)) 9))")
                  (code "(lambda () 11)"))
           "An inlined constant index still needs an addition")
    (check (equal (code "(lambda () (let ((x 7) (y 9)) (- x y)))")
                  (code "(lambda () -2)"))
           "A difference of two known small integers was not folded")
    (check (equal (code "(lambda () (let ((x 7)) (- x)))")
                  (code "(lambda () -7)"))
           "The negation of a known small integer was not folded")
    (check (equal (code "(lambda (x) (let ((n 2)) (+ n x)))")
                  (code "(lambda (x) (+ x 2))"))
           "An offset on the left needs an extra register"))
  (check (member ':lda-function
                 (%opcodes (%compile "(lambda () (declare (notinline +)) (let ((x 9)) (+ x 2)))")))
         "NOTINLINE did not preserve the call to +"))

(deftest numeric-instructions
  (flet ((ops (form) (%opcodes (%compile form))))
    (let ((ops (ops "(lambda (a b) (declare (double-float a b)) (* (+ a b) b))")))
      (check (and (= 2 (count ':check-class ops))
                  (equal (last ops 3) '(:ld-add-f64 :mul-right-f64 :return)))
             "The checked sum should flow straight to the left operand of MUL: ~S" ops))
    (let ((ops (ops "(lambda (n) (let ((x 1d0))
                                   (dotimes (i n x) (setq x (* (+ x 0.25d0) 0.5d0)))))")))
      (check (eq ':mul-right-f64 (second (member ':add-f64 ops)))
             "A literal factor forced a spill of the loop-carried expression: ~S" ops))
    (let ((ops (ops "(lambda (v n) (declare (type (simple-array single-float (*)) v))
                       (let ((s 0f0)) (dotimes (i n s) (incf s (aref v i)))))")))
      (check (eq ':add-f32 (second (member ':ld-aref1-f32 ops)))
             "The element type and the accumulator should agree around the loop: ~S" ops))
    (let* ((code (%instructions (%compile "(lambda (v n)
                     (declare (type (simple-array double-float (*)) v))
                     (let ((s 0d0)) (dotimes (i n s) (setq s (+ s (aref v i))))))")))
           (body (member ':ld-aref1-f64 code :key 'second)))
      (check (and (eq ':add-f64 (second (second body)))
                  (eq ':stld (second (third body)))
                  (eql (third (second body)) (third (third body))))
             "The reduction should read and update one accumulator slot: ~S" code))
    (let ((ops (ops "(lambda (a b) (declare (fixnum a b)) (+ (* a b) b))")))
      (check (and (member ':mul-fx ops) (member ':add ops))
             "A fixnum product can be a bignum: ~S" ops))
    (let ((ops (ops "(lambda (a b) (declare (type (signed-byte 64) a b))
                       (* (+ (logxor a b) b) b))")))
      (check (and (member ':logxor-word ops) (member ':add-word ops) (member ':mul ops))
             "Only the logical operation preserves the signed word range: ~S" ops))
    (let* ((code (%instructions (%compile "(lambda (a b i)
                     (declare (type (simple-array (unsigned-byte 64) (*)) a b))
                     (setf (aref a i) (logxor (aref a i) (aref b i))) a)")))
           (pair (member ':stld-arg code :key 'second)))
      (check (and (eq ':aref1 (second (second pair)))
                  (equal (rest (third pair))
                         (list ':logxor-word (third (first pair)) (target:type-class ':u64)))
                  (eq ':set-aref1 (second (fourth pair))))
             "The left word should be a single-use argument: ~S" code))
    (check (member ':mul-fx (ops "(lambda (v) (declare (type (simple-array (unsigned-byte 16) (*)) v))
                                    (* 2 (aref v 0)))"))
           "A 16-bit element fits a fixnum")
    (check (member ':mul-fx (ops "(lambda (p a b)
                                    (declare (type (simple-array (unsigned-byte 8) (*)) a)
                                             (type (simple-array (signed-byte 16) (*)) b))
                                    (* 2 (aref (if p a b) 0)))"))
           "The element fits a fixnum on both paths despite different storage formats")
    (let ((ops (ops "(lambda (v i)
                       (if (typep v '(simple-array double-float (*)))
                           (* 3d0 (aref v i))
                           (aref v i)))")))
      (check (and (intersection '(:aref1-f64 :ld-aref1-f64) ops)
                  (member ':mul-f64 ops) (intersection '(:aref1 :ld-aref1) ops))
             "Only a successful array type test implies a double element: ~S" ops))
    (check (member ':mul-fx (ops "(lambda (v)
                                   (when (and (typep v '(simple-array (unsigned-byte 16) (*)))
                                              (plusp (length v)))
                                     (* 2 (aref v 0))))"))
           "The element type was lost across the second conjunct")
    (check (member ':mul (ops "(lambda (v) (declare (type (simple-array fixnum (*)) v))
                                 (* 2 (aref v 0)))"))
           "The upgraded storage for FIXNUM can hold integers beyond the fixnum range")
    (check (member ':mul-f64 (ops "(lambda (p) (* (if p 1d0 2d0) 3d0))"))
           "A join lost the common type of the branches")
    (let ((ops (ops "(lambda (p q x)
                       (let ((a 1d0) (b 2d0) (c 3d0))
                         (when p (setq b x c 4d0))
                         (when q (setq a x))
                         (list (* a 2d0) (* b 2d0) (* c 2d0))))")))
      (check (and (= 2 (count ':mul ops)) (= 1 (count ':mul-f64 ops)))
             "Only C has a common type after both joins: ~S" ops))
    (let ((ops (ops "(lambda (a b) (declare (optimize (safety 0)) (double-float a b)) (* a b))")))
      (check (and (member ':mul-f64 ops) (not (member ':check-class ops)))
             "Safety 0 should trust declared operand types without checks: ~S" ops))
    (let ((ops (ops "(lambda (a b) (declare (optimize (safety 0))) (+ (the fixnum a) (the fixnum b)))")))
      (check (and (intersection '(:add-fx :ld-add-fx) ops) (not (member ':check-class ops)))
             "Safety 0 should trust THE without checks: ~S" ops))
    (let ((warnings '())
          (ops nil))
      (handler-bind ((miser-ext:type-conflict-warning
                       (lambda (w) (push w warnings) (muffle-warning w))))
        (setq ops (ops "(lambda () (declare (optimize (safety 0)))
                          (let ((x \"bad\")) (declare (fixnum x)) (+ x 1)))")))
      (check (and (= 1 (length warnings)) (not (intersection '(:add-fx :ld-add-fx) ops)))
             "Safety 0 must not trust a provably wrong declaration: ~S" ops))
    (dolist (source '("(lambda (a b) (* (+ a b) b))"
                      "(lambda (p) (* (if p 1d0 2f0) 3d0))"
                      "(lambda (n) (let ((x 1d0))
                         (dotimes (i n) (print (* x 2d0)) (setq x i))))"
                      "(lambda (y) (let ((x 1d0)) (catch 'k (setq x y) (throw 'k nil)) (* x 2d0)))"
                      "(lambda (y) (let ((x 1d0))
                         (unwind-protect (progn (setq x y) (throw 'k nil)) (* x 2d0))))"
                      "(lambda (y) (let ((x 1d0))
                         (block out (setq x y) (f (lambda () (return-from out)))) (* x 2d0)))"
                      "(lambda (y) (let ((x 1d0)) (f (lambda () (setq x y))) (* x 2d0)))"))
      (check (member ':mul (ops source)) "Unproved operands specialized in ~A" source))))

(deftest structure-instructions
  ;; What DEFSTRUCT records for POINT, with slots X and Y, and SEGMENT.
  (let ((accessors (mapcar (lambda (entry)
                             (cons (read-target (first entry))
                                   (cons (read-target (second entry)) (third entry))))
                           '(("point-x" "point" 1) ("point-y" "point" 3)
                             ("segment-a" "segment" 1)))))
    (loop :for (accessor . record) :in accessors
          :do (setf (get accessor 'defstruct:structure-function) record))
    (unwind-protect
         (flet ((ops (form) (%opcodes (%compile form))))
           (let ((ops (ops "(lambda (p) (list (point-x p) (point-y p) (point-x p)))")))
             (check (and (= 1 (count ':struct-ref ops)) (= 2 (count ':instance-ref ops)))
                    "Only the first access needs to test the structure: ~S" ops))
           (let ((ops (ops "(lambda (p v) (setf (point-x p) v) (setf (point-y p) v) (point-x p))")))
             (check (and (= 1 (count ':struct-set ops)) (member ':instance-set ops)
                         (member ':instance-ref ops) (not (member ':struct-ref ops)))
                    "A store tests the structure as a read does: ~S" ops))
           (check (member ':instance-ref
                          (ops "(lambda (p q) (if q (point-x p) (point-y p)) (point-x p))"))
                  "Both arms accepted the instance")
           (check (member ':instance-ref
                          (ops "(lambda (p f) (point-x p) (funcall f) (point-y p))"))
                  "A call cannot change what a register holds")
           (let ((ops (ops "(lambda (p) (list (point-x p) (segment-a p) (point-y p) (segment-a p)))")))
             (check (and (= 2 (count ':struct-ref ops)) (= 2 (count ':instance-ref ops)))
                    "An instance can be accepted as more than one structure: ~S" ops))
           (dolist (source '("(lambda (p q) (point-x p) (setq p q) (point-y p))"
                             "(lambda (p q) (when q (point-x p)) (point-y p))"
                             "(lambda (p q) (if q (point-x p) (segment-a p)) (point-y p))"
                             "(lambda (p q) (point-x p) (point-y q))"
                             "(lambda (p) (point-x p) (segment-a p))"
                             "(lambda (l) (dolist (p l) (point-x p)))"
                             "(lambda (p n) (dotimes (i n) (when (oddp i) (point-x p)) (point-y p)))"
                             "(lambda (p f) (catch 'k (funcall f) (point-x p)) (point-y p))"
                             "(lambda (p f) (unwind-protect (funcall f (point-x p)) (point-y p)))"
                             "(lambda (p f) (block out (funcall f (lambda () (return-from out)))
                                              (point-x p))
                                (point-y p))"))
             (check (not (intersection '(:instance-ref :instance-set) (ops source)))
                    "Unproved instance in ~A" source)))
      (loop :for (accessor) :in accessors
            :do (remprop accessor 'defstruct:structure-function)))))

(deftest character-and-vector-instructions
  (flet ((ops (form) (%opcodes (%compile form))))
    (let ((code (ops "(lambda (v i)
                        (if (simple-string-p v) (char v i) (aref v i)))")))
      (check (and (member ':schar code) (intersection '(:aref1 :ld-aref1) code))
             "Only the successful predicate edge knows a simple string: ~S" code))
    (check (member ':svref (ops "(lambda (v) (if (not (simple-vector-p v)) nil (aref v 0)))"))
           "A negated test should refine its successful path")
    (check (member ':mul-f64 (ops "(lambda (x)
                                    (when (and (typep x 'double-float) (numberp x))
                                      (* x 3d0)))"))
           "A successful TYPEP should specialize arithmetic without a declaration")
    (check (not (member ':vector-length
                        (ops "(lambda (v x) (when (simple-vector-p v) (setq v x) (length v)))")))
           "Replacing a tested vector must kill the fact")
    (let ((ops (ops "(lambda (s i) (declare (simple-string s)) (char= (char s i) #\\:))")))
      (check (and (member ':schar ops) (member ':eq ops) (not (member ':char-code ops)))
             "Known characters should compare as words: ~S" ops))
    (let ((ops (ops "(lambda (c n) (declare (character c)) (char/= (code-char n) c))")))
      (check (equal (last ops 3) '(:eq :not :return)) "CHAR/= should negate EQ: ~S" ops))
    (check (= 2 (count ':char-code (ops "(lambda (a b) (declare (character a)) (char= a b))")))
           "One known operand does not justify omitting character checks")
    (check (equal (last (ops "(lambda (s i) (declare (type (simple-array character (*)) s))
                               (char-int (aref s i)))") 3)
                  '(:schar :char-code :return))
           "Character array reads should feed CHAR-INT directly")
    (check (member ':svref (ops "(lambda (v i) (declare (simple-vector v)) (aref v i))"))
           "Only an actual SIMPLE-VECTOR admits SVREF")
    (check (member ':mul-fx (ops "(lambda (v i) (declare (simple-bit-vector v)) (* 3 (aref v i)))"))
           "Bit-vector elements fit fixnums")
    (dolist (form '("(lambda () (length #*101))"
                    "(lambda (p) (let ((s (if p \"a\" \"ab\"))) (length s)))"
                    "(lambda (v) (declare (type (simple-array double-float (*)) v)) (length v))"))
      (check (member ':vector-length (ops form)) "No direct length in ~A" form))
    (let ((ops (ops "(lambda (v) (declare (optimize (safety 0)) (simple-vector v)) (aref v 0))")))
      (check (and (member ':svref ops) (not (member ':check-class ops)))
             "Safety 0 should trust declared SIMPLE-VECTOR without checks: ~S" ops))
    (let ((warnings '())
          (ops nil))
      (handler-bind ((miser-ext:type-conflict-warning
                       (lambda (w) (push w warnings) (muffle-warning w))))
        (setq ops (ops "(lambda (x) (declare (optimize (safety 0)))
                          (when (simple-string-p x) (aref (the simple-vector x) 0)))")))
      (check (and (= 1 (length warnings)) (not (member ':svref ops)))
             "Safety 0 must not trust a provably wrong THE: ~S" ops))
    (dolist (form '("(lambda (v) (declare (vector v)) (length v))"
                    "(lambda (s) (declare (string s)) (char s 0))"
                    "(lambda (s) (declare (simple-string s) (notinline length char char-int))
                       (list (length s) (char-int (char s 0))))"
                    "(lambda (s n) (let ((v \"a\")) (dotimes (i n) (print (length v)) (setq v s))))"))
      (check (not (intersection '(:schar :svref :vector-length :char-code) (ops form)))
             "Unproved or NOTINLINE access in ~A" form))))

(deftest generated-code
  (dolist (op '(:logand :logior :logxor))
    (let ((ops (%opcodes (%compile (format nil "(lambda (x y z) (~A x y z))" op)))))
      (check (= 2 (count op ops)) "Three-argument ~A should use two operations: ~S" op ops)))
  (let ((template (%compile "(lambda (n) (if (<= n 1) 1 (* n (fact (- n 1)))))")))
    (check (equal (mapcar 'second (%instructions template))
                  '(:entry-exact :lda-fixnum :less-eq :jump-if-nil :lda-fixnum :return
                    :ld-addi :sta :call-global :mul :return))
           "factorial: ~S" (%instructions template)))
  (let* ((template (%compile "(lambda (a &optional (b 1) (c (g))) (list a b c))"))
         (descriptor (aref (assemble:template-constants template)
                           (third (first (%instructions template))))))
    (check (eq (second (first (%instructions template))) ':entry) "optional entry")
    (check (and (equalp (subseq descriptor 0 6) #(1 2 nil nil nil 1))
                (target:unbound-marker-p (aref descriptor 6)))
           "descriptor ~S" descriptor))
  (check (not (member ':make-closure (%opcodes (%compile "(lambda () (flet ((h () 1)) (h)))"))))
         "a local function without free variables needs no closure")
  (check (member ':make-closure (%opcodes (%compile "(lambda (x) (lambda () x))")))
         "a closure")
  (check (member ':make-cell (%opcodes (%compile "(lambda (x) (lambda () (setq x 1)))")))
         "an assigned, captured variable needs a cell")
  (let ((template (%compile "(lambda (i n)
                              (tagbody top (when (< i n) (setq i (1+ i)) (go top)))
                              i)")))
    (check (= 2 (assemble:template-frame-size template))
           "comparing two live registers needs a temporary: ~S" (%instructions template)))
  (check (not (member ':sta (%opcodes (%compile "(lambda (x) (let ((y (g))) (+ x y)))"))))
         "a temporary immediately reloaded for its only use was stored")
  (check (member ':sta (%opcodes (%compile "(lambda (x) (let ((y (g))) (+ x y) y))")))
         "a binding still needed after the addition lost its store")

  (check (not (member ':exit-point (%opcodes (%compile "(lambda (x) (block b (when x (return-from b 1)) 2))"))))
         "a block reached only locally needs no exit point")
  (check (member ':exit-point (%opcodes (%compile "(lambda () (block b (g (lambda () (return-from b 1)))))")))
         "a block reached from a closure needs an exit point")
  (check (not (member ':exit-point (%opcodes (%compile "(lambda () (block b (catch 'x (return-from b 1))))"))))
         "a block reached only locally through a catch needs no exit point")
  (check (not (member ':jump (%opcodes (%compile "(lambda (x) (when x (f)) (g))"))))
         "a jump to the next instruction")
  (let ((ops (%opcodes (%compile "(lambda (x) (case x ((:a) 1) ((7) 2) ((#\\a) 3)))"))))
    (check (= 3 (count ':jump-if-not-eq ops)) "CASE should branch on the keys directly: ~S" ops))
  (check (member ':eql (%opcodes (%compile "(lambda (x) (if (eql x 1/2) 1 2))")))
         "Equal ratios need not be EQ")
  (check (equal (%opcodes (%compile "(lambda (x) (- x))"))
                '(:entry-exact :lda :negate :return))
         "Unary minus should negate the accumulator without a call")
  (check (equal (%opcodes (%compile "(lambda (x) (- 0 x))"))
                '(:entry-exact :lda :sub-from-zero :return))
         "Subtraction from zero should not need a register for zero")
  (check (not (intersection '(:add-fixnum :ld-addi) (%opcodes (%compile "(lambda (x) (- x 0))"))))
         "(- x 0) is compiled as an addition, which loses the sign of -0.0")
  (check (equal (%opcodes (%compile "(lambda (a b) (/= a b))"))
                '(:entry-exact :lda :num-eq :not :return))
         "/= of two numbers is not open-coded")
  (check (equal (%opcodes (%compile "(lambda (a b c) (<= a b c))"))
                '(:entry-exact :ld-less-eq :jump-if-nil :ld-less-eq :jump
                  :ld-less-eq :lda-nil :return))
         "<= of three numbers is not open-coded, or a failed pair skips checking A")
  (dolist (form '("(lambda (x) (<= 0 x 15))" "(lambda (x) (let ((low 0)) (<= low x 15)))"))
    (check (not (member ':lda-nil (%opcodes (%compile form))))
           "a failed pair in ~A compares the real constant 0 again to check its type" form))
  (check (equal (%opcodes (%compile "(lambda (x) (plusp x))"))
                '(:entry-exact :lda-fixnum :greater :return))
         "PLUSP is not open-coded")
  (check (let ((opcodes (%opcodes (%compile "(lambda (f x)
                                               (block nil
                                                 (unwind-protect (when x (return 1))
                                                   (funcall f))))"))))
           (= (count ':unprotect opcodes) (count ':cleanup-end opcodes) 2))
         "A cleanup run by a local exit does not end with CLEANUP-END")
  (let ((ops (%opcodes (%compile "(lambda (x i v)
                                    (miser-internal/kernel/primitives:%object-set-x x 255 v)
                                    (miser-internal/kernel/primitives:%object-ref-x x i)
                                    (miser-internal/kernel/primitives:%object-ref-x x 256)
                                    (miser-internal/kernel/primitives:%object-ref-x x 1))"))))
    (check (and (member ':object-set ops) (member ':object-ref ops)
                (= 2 (count ':object-ref-x ops)))
           "Only literal word indexes that fit in a byte are immediate: ~S" ops))
  (let ((accessor (read-target "point-x"))
        (predicate (read-target "point-p"))
        (structure (read-target "point")))
    (unwind-protect
         (progn
           (setf (get accessor 'miser-internal/kernel/defstruct:structure-function)
                 (cons structure 3)
                 (get predicate 'miser-internal/kernel/defstruct:structure-function)
                 structure)
           (check (equal (%opcodes (%compile "(lambda (p q v)
                                                (list (point-x p) (setf (point-x q) v)
                                                      (point-p p)))"))
                         '(:entry-exact :lda :struct-ref :stld :struct-set :stld
                           :struct-typep :sta :lda-nil :cons :cons :cons :return))
                  "Structure accessors, writers, and predicates are not open-coded")
           (check (not (member ':struct-ref
                               (%opcodes (%compile "(lambda (p)
                                                      (declare (notinline point-x))
                                                      (point-x p))"))))
                  "A NOTINLINE structure accessor is open-coded"))
      (remprop accessor 'miser-internal/kernel/defstruct:structure-function)
      (remprop predicate 'miser-internal/kernel/defstruct:structure-function)))
  (let ((redefined (read-target "xc-redefined-slot")))
    (unwind-protect
         (progn
           (setf (get redefined 'miser-internal/kernel/defstruct:structure-function)
                 (cons (read-target "point") 1))
           (miser-internal/kernel/primitives:%defun redefined #'identity)
           (check (not (member ':struct-ref (%opcodes (%compile "(lambda (p) (xc-redefined-slot p))"))))
                  "%DEFUN did not forget a structure accessor"))
      (remprop redefined 'miser-internal/kernel/defstruct:structure-function)
      (fmakunbound redefined)))
  (check (equal (%opcodes (%compile "(lambda (x) (list (packagep x) (hash-table-p x) (pathnamep x)))"))
                '(:entry-exact :lda :struct-typep :stld :struct-typep :stld
                  :struct-typep :sta :lda-nil :cons :cons :cons :return))
         "Standard structure predicates are not open-coded")
  (check (equal (%opcodes (%compile "(lambda (a b) (char< a b))"))
                '(:entry-exact :lda :char-code :stld :char-code :greater :return))
         "CHAR< of two characters is not open-coded")
  (let ((opcodes (%opcodes (%compile "(lambda (v i x) (setf (aref v i) (aref v x)))"))))
    (check (and (subsetp '(:ld-aref1 :set-aref1) opcodes) (not (member ':call-global opcodes)))
           "AREF of a vector and its SETF are not open-coded: ~S" opcodes))
  (check (member ':car (%opcodes (%compile "(lambda (a b p) (car (if p a b)))")))
         "a load was fused through a branch target")
  (check (member ':call-global (%opcodes (%compile "(lambda (a i j) (setf (aref a i j) (aref a j i)))")))
         "AREF with two subscripts is open-coded"))

(defun %code-p (string name)
  "True if the local function NAME of the lambda expression in STRING is compiled
as code in its parent: it has no template, and nothing calls a function value
or makes a closure."
  (let ((template (%compile string)))
    (and (notany (lambda (template)
                   (let ((name* (assemble:template-name template)))
                     (and name* (symbolp name*) (string= (symbol-name name*) name))))
                 (%templates template))
         (notany (lambda (op) (member op '(:call :tail-call :make-closure)))
                 (%opcodes template)))))

(deftest local-functions-as-code
  (check (%code-p "(lambda (n) (labels ((lp (i a) (if (zerop i) a (lp (1- i) (+ a i))))) (lp n 0)))"
                  "LP")
         "a loop")
  (check (%code-p "(lambda (n)
                     (labels ((ev (n) (if (zerop n) t (od (1- n))))
                              (od (n) (if (zerop n) nil (ev (1- n)))))
                       (ev n)))"
                  "EV")
         "mutually recursive functions")
  (check (%code-p "(lambda (n) (1+ (labels ((lp (i) (if (zerop i) 0 (lp (1- i))))) (lp n))))" "LP")
         "one call that is not a tail call")
  (check (%code-p "(lambda (x) (block b (flet ((f () (return-from b x))) (f))))" "F")
         "an exit to a block of the parent")
  (check (not (%code-p "(lambda (n) (labels ((f (n) (if (zerop n) 1 (* n (f (1- n)))))) (f n)))" "F"))
         "a recursive call that is not a tail call")
  (check (not (%code-p "(lambda (x) (flet ((f (y) (g y))) (g (f x) (f x))))" "F"))
         "two calls that are not tail calls")
  (check (not (%code-p "(lambda (x) (flet ((f (y) y)) (g #'f x)))" "F"))
         "a function used as a value")
  (check (member ':make-cell (%opcodes (%compile "(lambda (n)
                                                   (labels ((lp (i fs)
                                                              (if (zerop i)
                                                                  fs
                                                                  (lp (1- i) (cons (lambda () (setq i 0)) fs)))))
                                                     (lp n nil)))")))
         "a cell for a parameter that a closure assigns"))

(deftest direct-self-calls
  (flet ((defun-template (source)
           (let ((ops (%compile-source "self-call" source)))
             (fourth (find 'miser-internal/kernel/primitives:%defun ops :key 'second)))))
    ;; Fixed-arity tail self-calls become backward jumps.
    (let ((tpl (defun-template "(defun sc-sum (n acc) (if (zerop n) acc (sc-sum (1- n) (+ acc n))))")))
      (check (and (null (%calls tpl "SC-SUM"))
                  (intersection '(:jump :store-jump) (%opcodes tpl)))
             "tail self-call did not compile to a loop: ~S" (%instructions tpl)))
    ;; NOTINLINE, DEBUG 2, quoted FUNCALL, special bindings, and wrong arity keep calls.
    (dolist (source '("(defun sc-ni (n) (declare (notinline sc-ni)) (if (zerop n) 0 (sc-ni (1- n))))"
                      "(defun sc-dbg (n) (declare (optimize (debug 2))) (if (zerop n) 0 (sc-dbg (1- n))))"
                      "(defun sc-sym (n) (if (zerop n) 0 (funcall 'sc-sym (1- n))))"
                      "(defun sc-sp (n) (let ((*s* 1)) (declare (special *s*)) (if (zerop n) 0 (sc-sp (1- n)))))"
                      "(defun sc-arity (n) (if (zerop n) 0 (sc-arity n 1)))"))
      (let ((tpl (defun-template source)))
        (check (intersection '(:call :tail-call :call-global :tail-call-global) (%opcodes tpl))
               "~A eliminated a call it must keep: ~S" source (%instructions tpl))))
    ;; Tail self-call with proclaimed FTYPE return type stays a loop while keeping checks.
    (let ((name (%target-symbol "SC-FTYPE")))
      (unwind-protect
           (progn
             (miser-internal/kernel/primitives:%set-global-ftype
              name (read-target "(function (fixnum fixnum) fixnum)"))
             (let ((tpl (defun-template
                         "(defun sc-ftype (n acc) (if (zerop n) acc (sc-ftype (1- n) (+ acc n))))")))
               (check (and (null (%calls tpl "SC-FTYPE"))
                           (intersection '(:jump :store-jump) (%opcodes tpl))
                           (member ':check-class (%opcodes tpl)))
                      "FTYPE tail self-call did not compile to a checked loop: ~S"
                      (%instructions tpl))))
        (miser-internal/kernel/primitives:%set-global-ftype name nil)))
    ;; Non-contified LABELS still compiles its tail self-call to a loop.
    (let* ((outer (%compile "(lambda (tree)
                               (labels ((walk (x)
                                          (when (consp x) (walk (car x)) (walk (cdr x)))))
                                 (walk tree)))"))
           (walk (second (%templates outer))))
      (check (and walk
                  (member ':call (%opcodes walk))
                  (not (member ':tail-call (%opcodes walk)))
                  (intersection '(:jump :store-jump) (%opcodes walk)))
             "non-contified LABELS did not turn its tail self-call into a loop: ~S"
             (and walk (%instructions walk))))
    ;; Tail-only &optional defun contifies into one template with a loop.
    (let ((tpl (defun-template
                "(defun sc-opt-tail (n &optional (acc 0))
                   (if (zerop n) acc (sc-opt-tail (1- n) (+ acc n))))")))
      (check (and (= 1 (length (%templates tpl)))
                  (null (%calls tpl "SC-OPT-TAIL"))
                  (intersection '(:jump :store-jump) (%opcodes tpl)))
             "tail-only &optional self-recursion should stay one template: ~S"
             (%instructions tpl)))
    ;; Mixed non-tail + tail &key defun splits into XEP + fixed-arity worker with loop.
    (let* ((xep (defun-template
                 "(defun sc-tree (a b &key test)
                    (if (and (consp a) (consp b))
                        (and (sc-tree (car a) (car b) :test test)
                             (sc-tree (cdr a) (cdr b) :test test))
                        (eql a (or test b))))"))
           (templates (%templates xep))
           (worker (second templates)))
      (check (and (= 2 (length templates))
                  (eq ':entry (first (%opcodes xep)))
                  (eq ':entry-exact (first (%opcodes worker)))
                  (null (%calls worker "SC-TREE"))
                  (member ':call (%opcodes worker))
                  (not (member ':tail-call (%opcodes worker)))
                  (intersection '(:jump :store-jump) (%opcodes worker)))
             "mixed &key self-recursion did not split cleanly: ~S / ~S"
             (%instructions xep) (and worker (%instructions worker))))
    ;; Cold callback lambda inside &optional defun does not trigger XEP splitting.
    (let ((tpl (defun-template
                "(defun sc-cb (x &optional y)
                   (if x (g (lambda () (sc-cb nil y))) y))")))
      (check (= 2 (length (%templates tpl)))
             "cold callback self-call should not add a worker template"))
    ;; Default initform capturing an outer lexical variable avoids splitting a closure worker.
    (let ((outer (%compile "(lambda (k)
                              (defun sc-outer-def (x &optional (y k))
                                (if (consp x)
                                    (cons (sc-outer-def (car x) y) (sc-outer-def (cdr x) y))
                                    y)))")))
      (check (notany (lambda (tpl)
                       (let ((name (assemble:template-name tpl)))
                         (and (consp name) (eq (car name) ':worker))))
                     (%templates outer))
             "outer-capturing default should not create a worker closure"))))

(defun %source (control &rest arguments)
  (apply 'format nil control arguments))

(deftest compact-transfers
  (let ((code (%instructions
               (assemble:assemble (assemble:make-template)
                                  '((:sta 15) (:lda 16) (:cdr) (:return)) 17 #()))))
    (check (equal code '((0 :sta 15) (1 :ld-cdr 16) (3 :return)))
           "STLD displaced a shorter store and fused load: ~S" code))
  (let* ((forms '((:sta 0) (:sta 15) (:sta 16) (:move 15 0) (:move 0 16)
                  (:stld 0 15) (:stld 16 0) (:return)))
         (template (assemble:assemble (assemble:make-template) forms 17 #()))
         (code (%instructions template)))
    (check (equal forms (mapcar 'rest code)) "Transfers decoded as ~S" code)
    (check (equal '(0 1 2 4 6 9 11 14) (mapcar 'first code))
           "Transfers have the wrong sizes: ~S" code))
  (let ((code (%instructions
               (assemble:assemble (assemble:make-template)
                                  '((:jump-if-nil 0) (:sta 15) (:lda 2) (:label 0) (:return))
                                  16 #()))))
    (check (equal code '((0 :jump-if-nil 4) (2 :stld 15 2) (4 :return)))
           "The branch did not account for a compact fused transfer: ~S" code)))

(deftest argument-placement
  (let* ((template (%compile "(lambda (x y) (f x y))"))
         (call (find ':tail-call-global (%instructions template) :key 'second)))
    (check (and call (zerop (fourth call)) (= 2 (assemble:template-frame-size template)))
           "A tail call can pass its arguments in place: ~S" (%instructions template)))
  (let* ((template (%compile "(lambda (x) (f x (g x) (h x)))"))
         (code (%instructions template))
         (outer (find ':tail-call-global code :key 'second))
         (inner (find ':call-global code :key 'second :from-end t)))
    (check (and outer inner (>= (- (fourth inner) 3) (+ (fourth outer) 2)))
           "The last nested call overlaps an earlier argument: ~S" code)))

(deftest wide-forms
  (let ((template (%compile (%source "(lambda () ~{(g 'c~D)~^ ~})"
                                     (loop :for i :below 300 :collect i)))))
    (check (> (length (assemble:template-constants template)) 256) "300 constants")
    (check (member ':lda-const-w (%opcodes template)) "no wide constant load"))
  (let ((template (%compile (%source "(lambda (v)
                                        (let (~{(a~D (svref v ~:*~D))~^ ~})
                                          ~{(g a~D)~^ ~}))"
                                     (loop :for i :below 300 :collect i)
                                     (loop :for i :below 300 :collect i)))))
    (check (> (assemble:template-frame-size template) 256) "300 live variables")
    (check (member ':sta-w (%opcodes template)) "no wide STA"))
  (let ((template (%compile (%source "(lambda (x)
                                       (tagbody top
                                         (when x ~{(g ~D)~^ ~} (setq x (h)) (go top))))"
                                     (loop :for i :below 6000 :collect i)))))
    (check (> (length (assemble:template-bytecode template)) 32768) "a long function")
    (let ((ops (%opcodes template)))
      (check (member ':jump-if-nil-w ops) "no wide conditional branch")
      (check (member ':store-jump-w ops) "a distant STORE-JUMP should stay fused")))
  (check (member ':make-closure-w
                 (%opcodes (%compile (%source "(lambda (v)
                                                 (let (~{(a~D (svref v ~:*~D))~^ ~})
                                                   (lambda () (list ~{a~D~^ ~}))))"
                                              (loop :for i :below 300 :collect i)
                                              (loop :for i :below 300 :collect i)))))
         "no wide closure")
  (let ((opcodes (%opcodes (%compile (%source "(lambda (p q)
                                                 (declare (special ~{s~D~^ ~}))
                                                 (let (~{(s~D 1)~^ ~})
                                                   (declare (special ~:*~{s~D~^ ~}))
                                                   (setq ~{s~D 2~^ ~})
                                                   (g #'g ~{s~D~^ ~}
                                                      (miser-internal/kernel/primitives:%struct-ref p 'point 0)
                                                      (miser-internal/kernel/primitives:%struct-set q 'point 0 1)
                                                      (miser-internal/kernel/primitives:%struct-typep p 'point))))"
                                              (loop :for i :below 300 :collect i)
                                              (loop :for i :below 300 :collect i)
                                              (loop :for i :below 300 :collect i)
                                              (loop :for i :below 300 :collect i))))))
    (check (subsetp '(:bind-w :sta-special-w :lda-special-w :lda-function-w :struct-ref-w
                      :struct-set-w :struct-typep-w)
                    opcodes)
           "no wide forms of instructions on 300 constants: ~S" (remove-duplicates opcodes))))

(defun %target-symbol (name)
  (intern name '#:miser-xc-user))

(defun %called (template)
  "Return the names of the global functions that TEMPLATE and the templates in
it call."
  (loop :for template :in (%templates template)
        :append (loop :for instruction :in (%instructions template)
                      :when (member (second instruction) '(:call-global :tail-call-global))
                        :collect (aref (assemble:template-constants template)
                                       (third instruction)))))

(defun %style-warnings (string)
  "Return the style warnings that compiling STRING signals."
  (let ((warnings '()))
    (handler-bind ((style-warning (lambda (condition)
                                    (push condition warnings)
                                    (muffle-warning condition))))
      (%compile string))
    warnings))

(deftest type-conflict-warnings
  (flet ((conflicts (source)
           (let ((warnings '()))
             (handler-bind ((miser-ext:type-conflict-warning
                              (lambda (w) (push w warnings) (muffle-warning w))))
               (%compile source))
             warnings)))
    (let ((warnings (conflicts "(lambda () (let ((x 1)) (declare (double-float x)) x))")))
      (check (and (= 1 (length warnings))
                  (eq (miser-ext:type-conflict-warning-variable (first warnings)) (%target-symbol "X"))
                  (eq (miser-ext:type-conflict-warning-derived-type (first warnings)) (read-target "fixnum")))
             "A substituted constant should still diagnose its binding"))
    (let ((warnings (conflicts "(lambda (x) (declare (double-float x)) (the fixnum (+ x x)))")))
      (check (and (= 1 (length warnings))
                  (eq (miser-ext:type-conflict-warning-context (first warnings)) ':the))
             "The unchecked tail THE should still diagnose a conflict"))
    (check (= 1 (length (conflicts "(lambda (n)
                                    (dotimes (i n) (print (the (integer 0 9) 1d0))))")))
           "A compound assertion in a loop should warn once")
    (dolist (form '("(lambda (x) (if (typep x 'fixnum) (the string x) nil))"
                    "(lambda (x) (when (typep x 'double-float)
                       (when (typep (+ x x) 'double-float) (the fixnum x))))"
                    "(lambda (x) (declare (float x)) (when (numberp x) (the string x)))"
                    "(lambda (x) (declare (string x)) (when (typep x 'string) (the fixnum x)))"
                    "(lambda (x) (declare (integer x))
                       (typecase x ((unsigned-byte 8) 1) (bignum 2) (t (the string x))))"
                    "(lambda (x) (declare (type (signed-byte 64) x))
                       (unless (typep x '(unsigned-byte 64)) (the string x)))"
                    "(lambda (v) (declare (type (simple-array (unsigned-byte 8) (*)) v))
                       (the fixnum v))"
                    "(lambda (x) (declare (integer x))
                       (when (eq (miser-internal/kernel/primitives:%type-code x)
                                 miser-internal/kernel/widetags:+type-code-fixnum+)
                         (the string x)))"
                    "(lambda (x) (declare (list x))
                       (let ((was-cons (consp x)))
                         (setq x nil)
                         (when was-cons (the fixnum x))))"
                    "(lambda (x) (declare (list x))
                       (multiple-value-bind (a was-cons) (values 1 (consp x))
                         (declare (ignore a)) (setq x nil)
                         (when was-cons (the fixnum x))))"
                    "(lambda (x) (let ((was-nil (null (the list x))))
                       (setq x 42)
                       (when was-nil (the string x))))"
                    "(lambda (x) (declare (fixnum x))
                       (when (integerp (if (guard x) 1 2)) (the string x)))"
                    "(lambda (x) (declare (fixnum x))
                       (let ((y ':a)) (when (guard x) (setq y (integerp x))) (when y (the string x))))"
                    "(lambda (x) (declare (fixnum x))
                       (when (= (kind-id x) 1) (print x))
                       (the string x))"
                    "(lambda (x) (declare (fixnum x))
                       (when (oddp x) (print x))
                       (the string x))"
                    "(lambda (x) (declare (type (cons fixnum t) x)) (print x) (the string 42))"
                    "(lambda (x) (declare (fixnum x))
                       (case (kind-id x) ((0 1 2 3 4 6) (print x)))
                       (the string x))"))
      (check (= 1 (length (conflicts form))) "Missed a reachable conflict in ~A" form))
    (dolist (form '("(lambda (n x) (let ((s 1d0))
                       (dotimes (i n) (print (the fixnum s)) (setq s x))))"
                    "(lambda () (let ((x 42)) (if (vectorp x) (the simple-vector x) (+ x 1))))"
                    "(lambda (x) (declare (fixnum x)) (if (integerp x) x (the string x)))"
                    "(lambda (x) (declare (fixnum x)) (when (floatp x) (the double-float x)))"
                    "(lambda (x) (declare (fixnum x)) (when (or (guard x) (null x)) (the string x)))"
                    "(lambda (x) (declare (fixnum x)) (when (typep x '(member a b)) (the string x)))"
                    "(lambda () (let ((x 42)) (when (< x 0) (the string x))))"
                    "(lambda () (let ((x 42)) (when (= (length \"abc\") x) (the string x))))"
                    "(lambda () (let ((x 42)) (case x ((0 1 2 3 4 5) (the string x)))))"
                    "(lambda () (when (oddp 42)
                       (unwind-protect (print 3) (the string 42))))"
                    "(lambda (x) (unless (integerp (sxhash x)) (the string 42)))"
                    "(lambda (x) (let ((y x))
                       (unless (integerp y) (when (integerp x) (the string x)))
                       (setq x nil)))"
                    "(lambda (x) (when (< x 0) (when (>= x 0) (the string 42))))"
                    "(lambda (p x) (let ((ok (integerp x)))
                       (block out
                         (if p (unless (eql x 42) (return-from out))
                               (unless (integerp x) (return-from out)))
                         (unless ok (the string 42)))))"
                    "(lambda (x) (declare (notinline integer-length logcount))
                       (let ((ok (integerp x)))
                         (if (oddp 42) (integer-length x) (logcount x))
                         (unless ok (the string 42))))"
                    "(lambda (x) (declare (list x))
                       (let ((ok (consp x))) (when ok (setq x nil) (unless ok (the string x)))))"
                    "(lambda (x) (declare (list x))
                       (let ((a (consp x)) (b nil))
                         (setq b a x nil)
                         (unless a (when b (the string 42)))))"
                    "(lambda (p) (block out
                       (tagbody (if p (unless (oddp 42) (go done))
                                      (unless (oddp 42) (return-from out 7)))
                                (the string 42) done) 0))"
                    "(lambda (p) (let ((v (if p 0 'zero))) (when (stringp v) (the string 42))))"
                    "(lambda (v i) (declare (type (simple-array (unsigned-byte 8) (*)) v))
                       (unless (typep (aref v i) '(unsigned-byte 8)) (the string v)))"
                    "(lambda (x) (declare (fixnum x))
                       (unless (typep (ldb (byte 8 0) x) '(unsigned-byte 8)) (the string x)))"
                    "(lambda (x) (the (integer 0 9) x)
                       (unless (typep x '(unsigned-byte 8)) (the string 42)))"
                    "(lambda () (multiple-value-bind (a ok) (values 1 (oddp 42))
                       (declare (ignore a)) (when ok (the string 42))))"
                    "(lambda (x) (declare (fixnum x))
                       (unless (zerop (sxhash x)) (error \"stop\")) (the string x))"
                    "(lambda (x) (declare (string x)) (unless (typep x 'string) (the fixnum x)))"
                    "(lambda (x) (declare (float x)) (typecase x (float 1) (t (the string x))))"
                    "(lambda (x) (declare (list x))
                       (typecase x (null 0) (cons 1) (t (the fixnum x))))"
                    "(lambda (x) (declare (list x))
                       (cond ((endp x) 0) ((consp x) 1) (t (the fixnum x))))"
                    "(lambda (x) (declare (integer x))
                       (typecase x (fixnum 1) (bignum 2) (t (the string x))))"
                    "(lambda (x) (declare (integer x))
                       (let ((y (the (signed-byte 64) x)))
                         (typecase y ((signed-byte 64) 1) (t (the string y)))))"
                    "(lambda (v) (declare (type (simple-array (unsigned-byte 8) (*)) v))
                       (unless (typep v '(simple-array (unsigned-byte 8) (*))) (the fixnum v)))"
                    "(lambda (x) (declare (integer x))
                       (let ((ok (typep x 'fixnum)))
                         (the null ok)
                         (when (typep x 'fixnum) (the string x))))"
                    "(lambda (x) (declare (type (unsigned-byte 64) x))
                       (let ((y (the (signed-byte 64) x)))
                         (unless (and (typep y '(signed-byte 64)) (typep y '(unsigned-byte 64)))
                           (the string y))))"
                    "(lambda (x) (declare (type (unsigned-byte 8) x))
                       (unless (typep x '(unsigned-byte 16)) (the string x)))"
                    "(lambda (x) (declare (number x))
                       (typecase x (real 1) (complex 2) (t (the string x))))"
                    "(lambda (x) (declare (string x))
                       (case x ((0 1 2 3 4 5) (the fixnum x)) (otherwise x)))"
                    "(lambda (x) (declare (fixnum x))
                       (case (kind-id x) ((0 1 2 3 4 6) 1) (otherwise (the string x))))"
                    "(lambda (x) (declare (fixnum x))
                       (block done
                         (case (kind-id x) (0 (return-from done 1)) ((1 2 3 4 5) nil))
                         (the string x)))"
                    "(lambda (x) (declare (fixnum x))
                       (when (or (guard x) (typep x '(satisfies another-guard))) (the string x)))"
                    "(lambda (x) (declare (fixnum x))
                       (let ((ok (and (guard x) (plusp (kind-id x))))) (when ok (the string x))))"
                    "(lambda (x) (declare (fixnum x))
                       (when (= (if (guard x) 1 2) 1) (the string x)))"
                    "(lambda (x) (declare (fixnum x))
                       (let ((s (if (guard x) \"a\" \"bb\")))
                         (unless (integerp (length s)) (the string x))
                         (when (char= (aref s 0) #\\a) (the string x))))"
                    "(lambda (x) (declare (fixnum x))
                       (multiple-value-bind (v ok) (probe x)
                         (when (and ok (car v)) (the string x))))"
                    "(lambda () (let* ((x 42) (ok (< x 0)))
                       (when (guard x) (setq ok t))
                       (when ok (the string x))))"
                    "(lambda () (let ((x 42))
                       (block done
                         (let ((ok (and (not (guard x)) (> x 0))))
                           (when ok (return-from done 1)))
                         (the string x))))"
                    "(lambda () (let ((x 42)) (typecase x
                                  (simple-string (the simple-string x))
                                  (fixnum (setq x (1+ x))))))"
                    "(lambda (p) (list (the fixnum (if p 1 2d0))))"
                    "(lambda (x) (declare (type (signed-byte 64) x)) (list (the (unsigned-byte 64) x)))"
                    "(lambda (x) (declare (integer x)) (the fixnum x))"
                    "(lambda () (block done (the double-float (return-from done 1))))"))
      (check (null (conflicts form)) "Unproved type conflict in ~A" form))))

(deftest proclaimed-function-types
  (let* ((name (%target-symbol "%PROCLAIMED-FLOAT"))
         (old (miser-internal/kernel/primitives:%global-ftype name)))
    (unwind-protect
         (progn
           (miser-internal/kernel/primitives:%set-global-ftype
            name (read-target "(function (double-float) double-float)"))
           (let ((ops (%opcodes (compile-file:compile-template
                                 (read-target "(lambda (x) (+ x 1d0))") name))))
             (check (equal (last ops 3) '(:add-f64 :check-class :return))
                    "A checked scalar should return directly from the accumulator: ~S" ops))
           (let ((ops (%opcodes (compile-file:compile-template
                                 (read-target "(lambda (x) (declare (optimize (safety 3))) x)")
                                 name))))
             (check (equal ops '(:entry-exact :lda :check-class :return))
                    "Returning a checked argument should not check it again: ~S" ops))
           (let ((ops (%opcodes (compile-file:compile-template
                                 (read-target "(lambda (x) (setq x (f (+ x 1d0))) (+ x 1d0))")
                                 name))))
             (check (and (member ':add-f64 ops) (member ':add ops))
                    "The checked argument fact must not survive an unknown assignment: ~S" ops))
           (let ((ops (%opcodes (%compile "(lambda (x) (+ (%proclaimed-float x) 1d0))"))))
             (check (and (eq ':check-class (second (member ':call-global ops)))
                         (member ':add-f64 ops))
                    "A proclaimed result must be checked before specialization: ~S" ops))
           (let ((ops (%opcodes (%compile "(lambda (x) (declare (optimize (safety 0)))
                                             (+ (%proclaimed-float x) 1d0))"))))
             (check (and (member ':add-f64 ops) (not (member ':check-class ops)))
                    "Safety 0 should trust a proclaimed result without a check: ~S" ops))
           (let ((ops (%opcodes (%compile "(lambda (x) (flet ((%proclaimed-float (y) y))
                                             (+ (%proclaimed-float x) 1d0)))"))))
             (check (and (member ':add ops) (not (member ':check-class ops)))
                    "Shadowed proclamation supplied a fact: ~S" ops))
           (let ((warnings '()))
             (handler-bind ((ir:ftype-arity-warning
                              (lambda (w) (push (ir:ftype-arity-warning-context w) warnings)
                                (muffle-warning w))))
               (%compile "(lambda () (%proclaimed-float))")
               (compile-file:compile-template (read-target "(lambda (a b) (+ a b))") name))
             (check (equal warnings '(:definition :call)) "Missed FTYPE arity conflicts: ~S" warnings)))
      (miser-internal/kernel/primitives:%set-global-ftype name old))))

(deftest declarations
  (flet ((count-op (op string) (count op (%opcodes (%compile string)))))
    (check (= 1 (count-op ':check-class "(lambda (x) (declare (fixnum x)) (g (the fixnum x)))"))
           "a verified type is checked only where it is verified")
    (check (= 2 (count-op ':check-class "(lambda (x) (let ((y 1)) (declare (fixnum y)) (setq y x)))"))
           "a binding and an assignment are checked")
    (check (zerop (count-op ':check-class "(lambda (x) (declare (optimize (safety 0)) (fixnum x)) x)"))
           "safety 0 trusts declarations")
    (check (= 1 (count-op ':check-class "(lambda (x) (declare (optimize (safety 0)) (fixnum x))
                                           (locally (declare (optimize (safety 1)))
                                             (g (the fixnum x))))"))
           "an unchecked safety 0 declaration must not elide a safe check")
    (dolist (source '("(lambda (x) (declare (notinline car)) (car x))"
                      "(lambda (x) (declare (notinline car)) (funcall 'car x))"))
      (check (not (intersection '(:car :ld-car) (%opcodes (%compile source))))
             "NOTINLINE failed to prevent open-coding in ~A" source)))
  (check (member 'typep (%called (%compile "(lambda (x) (g (the package x)))")))
         "a type without an open-coded test is checked with TYPEP")
  (check (not (member 'typep (%called (%compile "(lambda (x) (g (the (integer 0 9) x)))"))))
         "an integer range is checked without calling TYPEP")
  (check (not (member 'typep (%called (%compile "(lambda () (list (the * (f)) (the (values * fixnum) (g))))"))))
         "the type * is checked")
  (%tail "(lambda (x) (the fixnum (f x)))")
  (check (= 1 (length (%style-warnings "(lambda (x) 1)"))) "an unused variable")
  (check (= 1 (length (%style-warnings "(lambda (x) (declare (ignore x)) x)")))
         "an ignored variable that is used")
  (check (= 1 (length (%style-warnings "(lambda ()
                                          (let ((x nil)) (declare (ignore x)) (if x 1 2)))")))
         "a propagated reference still uses an ignored variable")
  (check (null (%style-warnings "(lambda (x y) (declare (ignorable x) (ignore y)) 1)"))
         "ignorable and ignored variables")
  (check (null (%style-warnings "(lambda (x) (declare (fixnum x) (ignore x)) 1)"))
         "the check of a declared type uses an ignored variable")
  (check (= 1 (length (%style-warnings "(lambda (x) (declare (fixnum x)) 1)")))
         "the check of a declared type uses a variable")
  (check (= 1 (count ':lda-special
                     (%opcodes (%compile "(lambda (z) (let* ((x 1) (z z)) (declare (special z)) (list x z)))"))))
         "a special declaration of a LET* variable applies to an earlier initform")
  (check (null (%style-warnings "(lambda () (let* ((x 1) (x (+ x 1))) (declare (ignore x)) nil))"))
         "an IGNORE declaration applies to every binding of a LET* variable"))

(deftest compiler-macros
  (let ((template (%compile "(lambda (n) (ldb (byte 8 16) n))")))
    (check (and (member ':ash (%opcodes template)) (member ':logand (%opcodes template))
                (null (%calls template "BYTE")) (null (%calls template "LDB")))
           "a fixed byte field should not need a byte specifier"))
  (let ((template (%compile "(lambda (n) (ldb (byte 8 0) n))")))
    (check (and (member ':logand (%opcodes template)) (not (member ':ash (%opcodes template)))
                (null (%calls template "BYTE")) (null (%calls template "LDB")))
           "a low byte field at position zero should not shift"))
  (let ((template (%compile "(lambda (n) (ldb-test (byte 6 9) n))")))
    (check (and (member ':logand (%opcodes template)) (not (member ':ash (%opcodes template)))
                (null (%calls template "BYTE")) (null (%calls template "LDB-TEST")))
           "a fixnum-range LDB-TEST should test with a single mask"))
  (let ((template (%compile "(lambda (n) (logbitp 5 n))")))
    (check (and (member ':logand (%opcodes template)) (not (member ':ash (%opcodes template)))
                (null (%calls template "LOGBITP")))
           "a constant fixnum LOGBITP should test with a single mask"))
  (dolist (form '("(lambda (n) (evenp n))" "(lambda (n) (oddp n))"))
    (let ((template (%compile form)))
      (check (and (member ':logand (%opcodes template))
                  (null (%calls template "EVENP")) (null (%calls template "ODDP")))
             "~A should open-code as a low-bit mask" form)))
  (%tail "(lambda (n) (declare (notinline byte)) (ldb (byte 8 16) n))" "LDB")
  (let ((name (%target-symbol "CM-TEST"))
        (calls 0))
    (miser-internal/kernel/primitives:%define-compiler-macro
     name (lambda (form environment)
            (declare (ignore environment))
            (incf calls)
            (cons 'list (cond ((eq (first form) 'funcall) (cddr form))
                              (t (rest form))))))
    (unwind-protect
         (progn
           (check (not (member name (%called (%compile "(lambda () (cm-test 1 2))"))))
                  "a call is not expanded")
           (check (= calls 1) "the compiler macro ran ~D times" calls)
           (check (not (member name (%called (%compile "(lambda () (funcall #'cm-test 1))"))))
                  "a FUNCALL form is not expanded")
           (check (member ':tail-call
                          (%opcodes (%compile "(lambda () (declare (notinline cm-test)) (cm-test))")))
                  "NOTINLINE does not prevent expansion"))
      (miser-internal/kernel/primitives:%define-compiler-macro name nil)))
  ;; The compiler macro of (setf name) is found by a name read separately.
  (let ((name (list 'setf (%target-symbol "CM-TEST"))))
    (miser-internal/kernel/primitives:%define-compiler-macro
     name (lambda (form environment)
            (declare (ignore environment))
            (cons 'list (cddr form))))
    (unwind-protect
         (check (not (member ':call-global
                             (%opcodes (%compile "(lambda (x) (funcall #'(setf cm-test) 1 x))"))))
                "a call of (setf cm-test) is not expanded")
      (miser-internal/kernel/primitives:%define-compiler-macro name nil))))

(deftest literal-mapping-calls
  (dolist (source '("(lambda (l y) (mapcar (lambda (x) (+ x y)) l))"
                    "(lambda (l y) (mapc #'(lambda (x) (g x y)) l))"
                    "(lambda (l y) (funcall #'mapcar (lambda (x) (g x y)) l))"))
    (let ((template (%compile source)))
      (check (and (null (rest (%templates template)))
                  (null (%calls template "MAPCAR")) (null (%calls template "MAPC")))
             "~A is not a loop without a closure: ~S" source (%opcodes template))))
  (let ((template (%compile "(lambda (l) (declare (notinline mapc)) (mapc (lambda (x) (g x)) l))")))
    (check (rest (%templates template)) "MAPC declared NOTINLINE is expanded"))
  ;; Two lists, other lambda lists, and a local CAR, which the loop would call,
  ;; leave the call of MAPCAR.
  (dolist (source '("(lambda (l m) (mapcar (lambda (x) (g x)) l m))"
                    "(lambda (l) (mapcar (lambda (x &optional y) (g x y)) l))"
                    "(lambda (l) (flet ((car (x) (g x))) (mapcar (lambda (x) (car x)) l)))"))
    (check (%calls (%compile source) "MAPCAR") "~A does not call MAPCAR" source)))

(deftest open-coded-searches
  (flet ((searches (source)
           (intersection '("MEMBER" "ASSOC" "GETF")
                         (mapcar 'symbol-name (%called (%compile source)))
                         :test 'string=)))
    (dolist (source '("(lambda (x l) (member x l))"
                      "(lambda (x l) (member x l :test 'eq))"
                      "(lambda (x l) (funcall #'assoc x l :test #'eql))"
                      "(lambda (x l) (getf l x (g)))"))
      (check (null (searches source)) "~A calls a function to search" source))
    ;; Other options and a local CAR, which the loop would call, leave the call.
    (dolist (source '("(lambda (x l) (member x l :test 'equal))"
                      "(lambda (x l) (member x l :test 'eq :key 'f))"
                      "(lambda (x l) (assoc x l :test-not 'eq))"
                      "(lambda (x l) (flet ((car (x) (g x))) (getf (car l) x)))"))
      (check (searches source) "~A does not call a function to search" source))))

(deftest setf-function-names
  (let ((template (%compile "(lambda (x) (funcall #'(setf foo) 1 x) #'(setf foo))")))
    (check (equal (mapcar 'ir:function-cell-name
                          (remove-if-not 'ir:function-cell-p
                                         (coerce (assemble:template-constants template) 'list)))
                  (list (list 'setf (%target-symbol "FOO"))))
           "(setf foo) is not one function cell constant")
    (check (subsetp '(:call-global :lda-function) (%opcodes template))
           "(setf foo) is not called and loaded as a global function")))

;;;; Tapes

(defun %tape-path (name)
  (let ((path (merge-pathnames (format nil "build/xc-test/~A" name) host:*root*)))
    (ensure-directories-exist path)
    path))

(defun %read-operations (path)
  "Read the tape at PATH and return its operations. An object that an operation
creates stands for itself as (:create template)."
  (let ((operations '()))
    (load:read-tape path (lambda (operation)
                           (push operation operations)
                           operation)
                    'tape:compiler-object)
    (nreverse operations)))

(defun %round-trip (operations)
  "Write OPERATIONS to a tape and return what reading it gives."
  (tape:write-tape (%tape-path "round-trip.tape") operations)
  (%read-operations (%tape-path "round-trip.tape")))

(defun %same-p (a b seen)
  "True if A, as written to a tape, and B, as read back, are alike."
  (cond ((member a seen) t)
        ((assemble:template-p a)
         (and (assemble:template-p b)
              (equalp (assemble:template-bytecode a) (assemble:template-bytecode b))
              (= (assemble:template-frame-size a) (assemble:template-frame-size b))
              (every (lambda (x y) (%same-p x y (cons a seen)))
                     (assemble:template-constants a) (assemble:template-constants b))))
        ((target:unbound-marker-p a) (target:unbound-marker-p b))
        ((typep a '(or number character)) (and (eq (class-of a) (class-of b)) (eql a b)))
        (t (equalp a b))))

(deftest tape-constants
  (let ((atoms (list 0 -1 (expt 2 61) (- (expt 2 100)) -7/2 1.5 -0.0 1.5d300 #c(1 2) #\a
                     (code-char #x3BB) "" "ascii" (string (code-char #x3BB)) nil t ':key 'car
                     (intern "DEFMACRO" '#:miser-xc) #*1011 #2A((1 2) (3 4))
                     (make-array 2 :element-type 'double-float :initial-element 0.5d0)
                     (make-array 3 :fill-pointer 2 :initial-contents '(a b c))
                     (make-pathname :name "name" :type "type")))
        (shared (list "s" 1))
        (circular (list 'a 'b))
        (vector (vector 1 nil))
        (array (make-array '(1 2)))
        (gensym (make-symbol "G")))
    (setf (cdr (last circular)) circular
          (svref vector 1) vector
          (aref array 0 1) array)
    (destructuring-bind (atoms* shared-1 shared-2 circular* vector* array* g1 g2 g3)
        (cddr (first (%round-trip (list (list ':call 'list atoms shared shared circular vector
                                              array gensym (make-symbol "G") gensym)))))
      (loop :for a :in atoms
            :for b :in atoms*
            :do (check (%same-p a b '()) "~S came back as ~S" a b))
      (check (and (eq shared-1 shared-2) (equal shared-1 '("s" 1))) "shared list")
      (check (eq circular* (cddr circular*)) "circular list")
      (check (eq vector* (svref vector* 1)) "circular vector")
      (check (eq array* (aref array* 0 1)) "circular array")
      (check (and (null (symbol-package g1)) (string= (symbol-name g1) "G")) "uninterned symbol")
      (check (and (eq g1 g3) (not (eq g1 g2))) "the identity of uninterned symbols"))))

(deftest tape-vector-lengths
  ;; Vector lengths use unsigned varints, unlike integer constants.
  (dolist (size '(127 128 16383 16384))
    (let ((vector (make-array size)))
      (dotimes (i size)
        (setf (svref vector i) i))
      (let ((operations (list (list ':call 'list vector))))
        (check (equalp (%round-trip operations) operations)
               "the vector of length ~D changed" size)))))

(defun %tape-octets (name operations)
  "Write OPERATIONS to the tape NAME and return its octets."
  (let ((path (%tape-path name)))
    (tape:write-tape path operations)
    (with-open-file (stream path :element-type '(unsigned-byte 8))
      (let ((octets (make-array (file-length stream) :element-type '(unsigned-byte 8))))
        (read-sequence octets stream)
        octets))))

(deftest tape-stack-underflow
  (let* ((name "underflow.tape")
         (path (%tape-path name))
         (empty (%tape-octets name '()))
         (end (1- (length empty))))
    ;; Insert one operation before :END, with nothing on the stack.
    (dolist (op (list '(:cons) '(:symbol 0) '(:thunk) '(:call 0) '(:store)
                      '(:vector 1)
                      (list ':vector array-dimension-limit) ; must fail before allocation
                      '(:template 0 0 0 0)                 ; missing name
                      '(:template 0 1 0 0)))               ; missing constant
      (with-open-file (out path :direction ':output :element-type '(unsigned-byte 8)
                                :if-exists ':supersede)
        (write-sequence empty out :end end)
        (write-byte (load:tape-opcode (first op)) out)
        (write-sequence (tape::%call-with-output
                         (lambda () (mapc 'tape::%uint (rest op))) 16)
                        out)
        (write-sequence empty out :start end))
      (check (handler-case (progn (%read-operations path) nil)
               (type-error (condition)
                 (and (null (type-error-datum condition))
                      (eq (type-error-expected-type condition) 'cons))))
             "~S did not signal stack underflow" op))))

(deftest tape-hash-tables
  ;; The tape of a hash table depends neither on the size nor on the order of
  ;; entries that the host gives it.
  (flet ((table (size keys)
           (let ((table (make-hash-table :size size)))
             (dolist (key keys table)
               (setf (gethash key table) (list key))))))
    (let* ((keys (append (loop :for i :below 40 :collect (- 20 i))
                         (list 1/2 2.5 -0.0 0.0 2.5d0 #\a "b" 'c (make-symbol "D") ':e)))
           (one (%tape-octets "table-1.tape" (list (list ':call 'list (table 10 keys)))))
           (two (%tape-octets "table-2.tape" (list (list ':call 'list (table 1000 (reverse keys))))))
           (copy (third (first (%round-trip (list (list ':call 'list (table 10 keys))))))))
      (check (equalp one two) "the tape of a hash table depends on the host's table")
      (check (= (hash-table-count copy) (length keys)) "~D entries came back"
             (hash-table-count copy))
      (check (every (lambda (key) (equal (gethash key copy) (list key)))
                    (remove-if (lambda (key)
                                 (or (stringp key) (and (symbolp key) (null (symbol-package key)))))
                               keys))
             "the entries changed")))
  (check (handler-case (progn (%tape-octets "table-3.tape"
                                            (let ((table (make-hash-table :test 'equal)))
                                              (setf (gethash (list 1) table) 1
                                                    (gethash (list 2) table) 2)
                                              (list (list ':call 'list table))))
                              nil)
           (error () t))
         "a hash table whose keys have no order that does not depend on the host"))
(deftest tape-templates
  (let* ((template (%compile "(lambda (x &optional (y 2))
                                (labels ((f (n) (if n (f nil) (list x y)))
                                         (g (n) (1+ (g n))))
                                  (list (f t) #'g)))"))
         (copy (second (first (%round-trip (list (list ':thunk template))))))
         (g (find-if (lambda (constant)
                       (and (assemble:template-p constant)
                            (find constant (assemble:template-constants constant))))
                     (%templates copy))))
    (check (%same-p template copy '()) "the template changed")
    (check g "the cycle of a recursive local function was lost")))

(defun %compile-source (name source)
  "Compile SOURCE, a string of target code, as the file NAME.lisp, and return the
operations of its tape."
  (let ((path (%tape-path (format nil "~A.lisp" name)))
        (tape (%tape-path (format nil "~A.tape" name))))
    (with-open-file (stream path :direction ':output :if-exists ':supersede)
      (write-string source stream))
    (let ((*package* (find-package '#:miser-xc-user)))
      (miser-xc:compile-file path :output-file tape))
    (%read-operations tape)))

(deftest bootstrap-io-syntax
  (let* ((file (%tape-path "syntax.lisp"))
         (root (make-pathname :name nil :type nil :defaults file)))
    (with-open-file (stream file :direction ':output :if-exists ':supersede)
      (write-line "(record-setting #.(format nil \"~A ~A\" 'answer 42))" stream))
    (let ((*read-base* 16) (*print-base* 8) (*print-radix* t) (*print-case* ':downcase))
      (let ((tape (first (build:cross-compile-files (list file) :root root :output root))))
        (check (equal (first (%read-operations tape))
                      (list ':call (%target-symbol "RECORD-SETTING") "ANSWER 42"))
               "host reader or printer settings leaked into read-time evaluation")))))

(deftest local-macros
  (check (equal (mapcar 'second (%instructions (%compile "(lambda ()
                                                            (macrolet ((twice (x) `(* 2 ,x)))
                                                              (macrolet ((m (y) (twice y)))
                                                                (m 21))))")))
                '(:entry-exact :lda-fixnum :return))
         "a local macro's expander does not see the local macros around it")
  (check (handler-case
             (progn (%compile "(lambda () (macrolet ((m (&environment env x) (declare (ignore env)) x)) (m 1)))")
                    t)
           (warning (condition) (typep condition 'style-warning)))
         "a declaration of an &environment variable")
  (%compile-source "compile-time" "(macrolet ((m () 42))
  (eval-when (:compile-toplevel) (defparameter *compile-time-value* (m))))")
  (check (eql (symbol-value (%target-symbol "*COMPILE-TIME-VALUE*")) 42)
         "compile-time evaluation does not see the local macros around it"))

(deftest symbol-macros
  (let ((forms '()))
    (let ((miser-xc:*macroexpand-hook* (lambda (expander form environment)
                                         (push form forms)
                                         (funcall expander form environment))))
      (%compile "(lambda () (symbol-macrolet ((x (f))) x))"))
    (check (member (%target-symbol "X") forms) "*MACROEXPAND-HOOK* does not expand symbol macros"))
  (let ((name (%target-symbol "GSM-TEST"))
        (cell (%target-symbol "*GSM-CELL*")))
    (setf (gethash name miser-internal/bootstrap/xc-environment::*symbol-macros*) (list 'car cell))
    (unwind-protect
         (check (not (find cell (assemble:template-constants
                                 (%compile "(lambda ()
                                              (let ((gsm-test 1))
                                                (declare (special gsm-test))
                                                (psetf gsm-test 2)))"))))
                "a special binding does not shadow a global symbol macro")
      (remhash name miser-internal/bootstrap/xc-environment::*symbol-macros*)))
  (dolist (string '("(lambda () (symbol-macrolet ((*print-base* 1)) *print-base*))"
                    "(lambda () (symbol-macrolet ((x 1)) (declare (special x)) x))"))
    (check (handler-case (progn (%compile string) nil)
             (program-error () t))
           "~A signals no program error" string)))

(deftest tape-load-time-value
  (let* ((operations (%compile-source "ltv" "(defun f () (load-time-value (cons 1 2)))"))
         (thunk (second (first operations)))
         (cell (find-if 'ir:cell-p (assemble:template-constants thunk)))
         (definition (second operations)))
    (check (and (eq (first (first operations)) ':thunk) cell) "the value is not computed first")
    (check (find cell (assemble:template-constants (fourth definition)))
           "the function does not read the value's cell")))

(deftest inline-local-load-time-value
  (let* ((operations (%compile-source "inline-ltv" "
(defun caller ()
  (flet ((f () (load-time-value (cons 1 2))))
    (declare (inline f))
    (list (f) (funcall #'f))))"))
         (thunk (second (first operations)))
         (cell (find-if 'ir:cell-p (assemble:template-constants thunk)))
         (caller (fourth (car (last operations)))))
    (check (= 1 (count ':thunk operations :key 'first))
           "inlining emitted more than one thunk for a load-time value")
    (check (and cell (find cell (assemble:template-constants caller))
                (= 2 (count ':cell-ref (%instructions caller) :key 'second)))
           "the two inline calls did not read the thunk's cell in the caller")))

(deftest tape-cold-strings
  (let* ((operations (%compile-source "cold" "(defvar *cold-doc* 1 \"Cold doc.\")"))
         (call (find 'miser-internal/kernel/primitives:%set-documentation operations :key 'second)))
    (check (and call
                (ir:cold-string-p (fifth call))
                (equal (ir:cold-string-text (fifth call)) "Cold doc."))
           "the docstring is not a cold string in ~S" call)))

(deftest inline-functions
  (let* ((operations (%compile-source "inline" "(declaim (inline inline-square))
(defun inline-square (x) \"Square X.\" (declare (fixnum x)) (* x x))
(defun inline-user (y) (inline-square y))
(inline-square 7)"))
         (user (fourth (find (%target-symbol "INLINE-USER") operations :key 'third))))
    (miser-internal/kernel/primitives:%set-global-inline (%target-symbol "INLINE-SQUARE") nil)
    (check (and (member ':mul-fx (%opcodes user))
                (not (member (%target-symbol "INLINE-SQUARE") (%called user))))
           "the call was not inlined")
    (check (not (member 'declare (%called user)))
           "the declarations of the inlined function were compiled as calls")
    (let ((call (car (last operations))))
      (check (and (eq ':thunk (first call)) (member ':mul-fx (%opcodes (second call))))
             "a top-level call with constant arguments bypassed inlining"))
    (check (find 'miser-internal/kernel/primitives:%set-inline-expansion operations :key 'second)
           "the inline expansion is not recorded when the tape is loaded"))
  (check (null (%calls (%compile "(lambda (y) ((lambda (x) \"Doc.\" (declare (fixnum x)) x) y))")
                       "DECLARE"))
         "the declarations of a documented lambda expression were compiled as calls"))

(deftest general-inline-calls
  (let ((name (%target-symbol "INLINE-ARGS")))
    (unwind-protect
         (progn
           (%compile-source "inline-args" "(declaim (inline inline-args))
(defun inline-args (x &optional (y x yp) &rest tail &key ((:scale s) y sp) &aux (z (* x s)))
  (list z yp sp tail))")
           (let ((caller (%compile "
(lambda (x)
  (list (inline-args x)
        (funcall #'inline-args x 2 :scale x :scale 3)
        (funcall 'inline-args x 2 :other x :allow-other-keys t)))")))
             (check (and (null (%calls caller "INLINE-ARGS")) (= 3 (count ':mul (%opcodes caller))))
                    "a call with statically known arguments was not expanded"))
           (%tail "(lambda (k) (inline-args 1 2 k 3))" "INLINE-ARGS")
           (%tail "(lambda () (inline-args 1 2 :unknown 3))" "INLINE-ARGS")
           (%tail "(lambda () (inline-args 1 2 :scale))" "INLINE-ARGS")
           (%tail "(lambda () (inline-args))" "INLINE-ARGS")
           (check (member ':tail-call
                          (%opcodes (%compile "(lambda (x) (declare (notinline inline-args))
                                                 (funcall #'inline-args x))")))
                  "NOTINLINE did not suppress a FUNCALL expansion")
           (let ((caller (%compile "(lambda (x)
                                      (declare (notinline inline-args))
                                      (flet ((inline-args (y) (1+ y)))
                                        (declare (inline inline-args))
                                        (funcall 'inline-args (inline-args x))))")))
             (check (member ':tail-call (%opcodes caller))
                    "the local INLINE hid NOTINLINE on the quoted global function")))
      (miser-internal/kernel/primitives:%set-global-inline name nil)
      (miser-internal/kernel/primitives:%set-inline-expansion name nil)))
  (check (%code-p "(lambda (x)
                     (flet ((f (&key y &allow-other-keys) (+ x y)))
                       (declare (inline f))
                       (list (f :y 1) (funcall #'f :y 2 :other x))))" "F")
         "an inlined FLET still needs a closure")
  (check (%code-p "(lambda (x)
                     (labels ((f (y) (g y)) (g (y &optional (z x)) (+ y z)))
                       (declare (inline f g))
                       (list (f 1) (f 2))))" "G")
         "LABELS did not inline a sibling function")
  (let ((caller (%compile "(lambda (x)
                             (list ((lambda (&rest r) r) x x)
                                   (funcall (lambda (&optional y) y) x)))")))
    (check (not (member ':entry (%opcodes caller)))
           "immediate lambda calls still have a general entry"))
  (let ((caller (%compile "(lambda ()
                             ((lambda (&rest r) (declare (ignore r)) 7) (f) (g)))")))
    (check (and (not (member ':cons (%opcodes caller)))
                (equal (%called caller) (list (%target-symbol "F") (%target-symbol "G"))))
           "an unused rest list was built or its arguments were dropped")))

(deftest recursive-inlining
  (let ((self (%target-symbol "INLINE-SELF"))
        (a (%target-symbol "INLINE-A"))
        (b (%target-symbol "INLINE-B"))
        (c (%target-symbol "INLINE-C"))
        (outer (%target-symbol "INLINE-OUTER"))
        (cycles '()))
    (unwind-protect
         (handler-bind ((ir:recursive-inlining-warning
                          (lambda (warning)
                            (push (ir:recursive-inlining-warning-names warning) cycles)
                            (muffle-warning warning))))
           (%compile-source "inline-cycles" "
(declaim (inline inline-self inline-a inline-b inline-c inline-outer))
(defun inline-self (x &optional y) (inline-self (step-self x) y))
(defun inline-a (x) (if x (funcall #'inline-b (step-a x)) (inline-c x)))
(defun inline-b (x) (inline-a (step-b x)))
(defun inline-c (x) (inline-b (step-c x)))
(defun inline-outer (x) (inline-self (prepare x)))")
           (setf cycles '())
           (let ((caller (%compile "
(lambda (x) (list (inline-outer x) (inline-a x) (inline-b x) (inline-c x)))")))
             (check (equal (%called caller) (list (%target-symbol "PREPARE") self a b c))
                    "a cycle was partially expanded or its nonrecursive caller was lost: ~S"
                    (%called caller))
             (check (and (= 2 (length cycles)) (member (list self) cycles :test 'equal)
                         (some (lambda (names) (subsetp (list a b c) names)) cycles))
                    "unexpected inline cycles: ~S" cycles)))
      (dolist (name (list self a b c outer))
        (miser-internal/kernel/primitives:%set-global-inline name nil)
        (miser-internal/kernel/primitives:%set-inline-expansion name nil)))))

(deftest debug-info
  (let ((template (fourth (first (%compile-source "debug" "
(miser-internal/kernel/primitives:%defun 'documented
  (miser-internal/kernel/primitives:named-lambda documented (a &optional (b 2)) \"Add.\" (+ a b)))")))))
    (destructuring-bind (name file position lambda-list documentation)
        (load:decode-debug-info (assemble:template-debug-info template))
      (check (eq name (%target-symbol "DOCUMENTED")) "name ~S" name)
      (check (search "debug.lisp" file) "file ~S" file)
      (check (eql position 1) "position ~S" position)
      (check (equal lambda-list (list (%target-symbol "A") '&optional (list (%target-symbol "B") 2)))
             "lambda list ~S" lambda-list)
      (check (equal documentation "Add.") "documentation ~S" documentation)))
  (check (null (assemble:template-debug-info
                (%compile "(lambda () (declare (optimize (debug 0))) 1)")))
         "debug 0 keeps debug info"))

(deftest file-policies
  (let* ((policy (miser-internal/kernel/primitives:%global-policy))
         (operations (%compile-source "policy" "(defun before-policy () 1)
(declaim (optimize (debug 0)))
(defun after-policy () 2)"))
         (before (fourth (find (%target-symbol "BEFORE-POLICY") operations :key 'third)))
         (after (fourth (find (%target-symbol "AFTER-POLICY") operations :key 'third))))
    ;; Under default *SOURCE-TRACKING-POLICY* = T, DEBUG 0 omits the lambda list
    ;; (encoding :UNAVAILABLE) while still recording source location.
    (check (and (assemble:template-debug-info before)
                (listp (fourth (load:decode-debug-info (assemble:template-debug-info before))))
                (assemble:template-debug-info after)
                (eq (fourth (load:decode-debug-info (assemble:template-debug-info after)))
                    ':unavailable))
           "the optimize proclamation did not apply to the rest of the file")
    (let* ((miser-ext:*source-tracking-policy* '(debug 1))
           (gated (%compile-source "policy-gated" "(defun before-policy () 1)
(declaim (optimize (debug 0)))
(defun after-policy () 2)"))
           (gated-before (fourth (find (%target-symbol "BEFORE-POLICY") gated :key 'third)))
           (gated-after (fourth (find (%target-symbol "AFTER-POLICY") gated :key 'third))))
      (check (and (assemble:template-debug-info gated-before)
                  (null (assemble:template-debug-info gated-after)))
             "'(debug 1) did not omit debug info under debug 0"))
    (check (equal (miser-internal/kernel/primitives:%global-policy) policy)
           "the optimize proclamation outlived the file")))

(defstruct (point (:constructor make-point (x)))
  "An object that MAKE-LOAD-FORM writes to tapes."
  x)

(defmethod make-load-form ((point point) &optional environment)
  (declare (ignore environment))
  (values '(allocate-point) `(initialize-point ',point ,(point-x point))))

(deftest tape-load-forms
  (let* ((point (make-point 3))
         (operations (let ((tape:*load-form-compiler*
                             (lambda (form) (compile-file:compile-template `(lambda () ,form)))))
                       (%round-trip (list (list ':thunk (compile-file:compile-template
                                                         `(lambda () ',point))))))))
    (check (equal (mapcar 'first operations) '(:create :init :thunk)) "operations ~S" operations)
    (when (= (length operations) 3)
      (check (find (first operations) (assemble:template-constants (second (second operations))))
             "the initialization does not refer to the object")
      (check (find (first operations) (assemble:template-constants (second (third operations))))
             "the thunk does not refer to the object"))))

(deftest compile-mode
  (let* ((literal (list 1 2))
         (template (compile-file:compile-template `(lambda () ',literal))))
    (check (find literal (assemble:template-constants template)) "a literal was copied"))
  (let ((template (compile-file:compile-template '(lambda () (load-time-value (list 1 2))))))
    (check (find '(1 2) (assemble:template-constants template) :test 'equal)
           "a load-time value was not computed at compile time")))

(deftest defglobal
  (let* ((name (%target-symbol "**XC-GLOBAL**"))
         (operations (%compile-source "defglobal" "
(miser-ext:defglobal **xc-global** (target-only-init 1) \"Global doc.\")
(defun read-xc-global () **xc-global**)
(defun write-xc-global (x) (setq **xc-global** x))
(defun inline-xc-global (x)
  (flet ((bump (y) (setq **xc-global** (+ **xc-global** y))))
    (declare (inline bump))
    (bump x)))"))
         (proclaim-call (find 'miser-internal/kernel/primitives:%proclaim-global
                              operations :key 'second))
         (doc-call (find 'miser-internal/kernel/primitives:%set-documentation
                         operations :key 'second)))
    (unwind-protect
         (progn
           (check (and proclaim-call (eq (third proclaim-call) name))
                  "DEFGLOBAL did not emit %PROCLAIM-GLOBAL")
           (check (and doc-call
                       (ir:cold-string-p (fifth doc-call))
                       (equal (ir:cold-string-text (fifth doc-call)) "Global doc."))
                  "DEFGLOBAL docstring is not a cold string")
           (let ((read-ops (%opcodes (fourth (find (%target-symbol "READ-XC-GLOBAL")
                                                   operations :key 'third))))
                 (write-ops (%opcodes (fourth (find (%target-symbol "WRITE-XC-GLOBAL")
                                                    operations :key 'third))))
                 (inline-ops (%opcodes (fourth (find (%target-symbol "INLINE-XC-GLOBAL")
                                                     operations :key 'third)))))
             (check (and (member ':lda-global read-ops) (not (member ':lda-special read-ops)))
                    "read of global did not use LDA-GLOBAL: ~S" read-ops)
             (check (and (member ':sta-global write-ops) (not (member ':sta-special write-ops)))
                    "write of global did not use STA-GLOBAL: ~S" write-ops)
             (check (and (member ':lda-global inline-ops) (member ':sta-global inline-ops)
                         (not (member ':lda-special inline-ops))
                         (not (member ':sta-special inline-ops)))
                    "inlined local function lost global opcodes: ~S" inline-ops))
           (check (null (%style-warnings "(lambda (x) (setq **xc-global** (+ **xc-global** x)))"))
                  "accessing a global signaled a style warning")
           ;; Non-immediate DEFCONSTANT values also use LDA-GLOBAL.
           (let ((ops (%opcodes (%compile "(lambda () lambda-list-keywords)"))))
             (check (and (member ':lda-global ops) (not (member ':lda-special ops)))
                    "non-immediate constant did not use LDA-GLOBAL: ~S" ops))
           ;; Wide global instructions when > 256 constants are referenced.
           (let ((wide-syms (loop :for i :below 270
                                  :collect (%target-symbol (format nil "**WG-~D**" i)))))
             (unwind-protect
                  (progn
                    (dolist (s wide-syms)
                      (miser-internal/kernel/primitives:%proclaim-global s))
                    (let ((opcodes (%opcodes
                                    (%compile
                                     (%source "(lambda () (setq ~{**wg-~D** ~:*~D~^ ~}) (list ~{**wg-~D**~^ ~}))"
                                              (loop :for i :below 270 :collect i)
                                              (loop :for i :below 270 :collect i))))))
                      (check (subsetp '(:lda-global-w :sta-global-w) opcodes)
                             "no wide forms for global instructions: ~S"
                             (remove-duplicates opcodes))))
               (dolist (s wide-syms)
                 (remhash s miser-internal/bootstrap/xc-environment::*globals*))))
           ;; Binding or declaring special a global variable signals PROGRAM-ERROR.
           (dolist (source '("(lambda () (let ((**xc-global** 1)) **xc-global**))"
                             "(lambda () (let* ((**xc-global** 1)) **xc-global**))"
                             "(lambda (**xc-global**) **xc-global**)"
                             "(lambda () (multiple-value-bind (**xc-global**) 1 **xc-global**))"
                             "(lambda () (multiple-value-call (lambda (&optional x &rest **xc-global**) (declare (ignore **xc-global**)) x) (values 1 2)))"
                             "(lambda () (symbol-macrolet ((**xc-global** 1)) **xc-global**))"
                             "(lambda () (locally (declare (special **xc-global**)) **xc-global**))"))
             (check (handler-case (progn (%compile source) nil)
                      (program-error () t))
                    "~A did not signal PROGRAM-ERROR" source))
           ;; Host compile-time / read-time evaluation enforces global restrictions too.
           (let* ((host-ops (%compile-source "defglobal-host-eval" "
(defun probe-progv ()
  #.(handler-case (progv '(**xc-global**) '(2) (symbol-value '**xc-global**))
      (error () 3)))
(defun probe-makunbound ()
  #.(handler-case (makunbound '**xc-global**)
      (error () 4)))"))
                  (progv-insns (%instructions (fourth (find (%target-symbol "PROBE-PROGV")
                                                            host-ops :key 'third))))
                  (makunbound-insns (%instructions (fourth (find (%target-symbol "PROBE-MAKUNBOUND")
                                                                 host-ops :key 'third)))))
             (check (find '(:lda-fixnum 3) progv-insns :key 'cdr :test 'equal)
                    "read-time PROGV on global was not rejected: ~S" progv-insns)
             (check (find '(:lda-fixnum 4) makunbound-insns :key 'cdr :test 'equal)
                    "read-time MAKUNBOUND on global was not rejected: ~S" makunbound-insns))
           (dolist (source '("(eval-when (:compile-toplevel) (defparameter **xc-global** 2))"
                             "(eval-when (:compile-toplevel) (defvar **xc-global** 2))"
                             "(eval-when (:compile-toplevel) (declaim (special **xc-global**)))"
                             "(eval-when (:compile-toplevel) (let ((**xc-global** 2)) **xc-global**))"
                             "(eval-when (:compile-toplevel) (locally (declare (special **xc-global**)) **xc-global**))"))
             (check (handler-case (progn (%compile-source "defglobal-host-err" source) nil)
                      (error () t))
                    "compile-time host eval did not reject ~A" source))
           ;; Proclaiming special, constant, or symbol-macro on a global signals an error.
           (dolist (thunk (list (lambda () (miser-xc:proclaim `(special ,name)))
                                (lambda () (miser-internal/kernel/primitives:%defconstant name 1))
                                (lambda () (miser-internal/kernel/primitives:%define-symbol-macro name 1))
                                (lambda () (miser-internal/kernel/primitives:%proclaim-global '*print-base*))
                                (lambda () (miser-internal/kernel/primitives:%proclaim-global 'pi))))
             (check (handler-case (progn (funcall thunk) nil)
                      (error () t))
                    "conflicting proclamation did not signal an error")))
      (remhash name miser-internal/bootstrap/xc-environment::*globals*))))

(deftest dynamic-extent-compilation
  (flet ((ops (source) (%opcodes (%compile source))))
    ;; (a) User DYNAMIC-EXTENT: ignored for unknown callees at safety >= 1,
    ;; trusted at safety 0 unless provably wrong.
    (let ((safe (ops "(lambda () (let ((x (list 1 2))) (declare (dynamic-extent x)) (unknown x) nil))"))
          (unsafe (ops "(lambda () (declare (optimize (safety 0)))
                          (let ((x (list 1 2))) (declare (dynamic-extent x)) (unknown x) nil))")))
      (check (and (member ':cons safe) (not (member ':dx-cons safe)))
             "Safety 1 must not blindly trust DYNAMIC-EXTENT across unknown calls: ~S" safe)
      (check (and (member ':dx-save unsafe) (member ':dx-cons unsafe)
                  (member ':dx-restore unsafe) (not (member ':cons unsafe)))
             "Safety 0 should trust DYNAMIC-EXTENT: ~S" unsafe))
    (dolist (form '("(lambda (a b) (declare (optimize (safety 0)))
                       (let* ((x (list a)) (y (vector b)))
                         (declare (dynamic-extent x y)) (unknown x y) nil))"
                    "(lambda (n) (declare (optimize (safety 0)))
                       (let ((v (make-array n :element-type '(unsigned-byte 8) :initial-element 0)))
                         (declare (dynamic-extent v)) (unknown v) nil))"
                    "(lambda () (declare (optimize (safety 0)))
                       (let ((s (make-string 16)))
                         (declare (dynamic-extent s)) (unknown s) nil))"
                    "(lambda () (declare (optimize (safety 0)))
                       (let ((xs (multiple-value-list (g))))
                         (declare (dynamic-extent xs)) (unknown xs) nil))"
                    "(lambda (a) (declare (optimize (safety 0)))
                       (flet ((f (b) (+ a b)))
                         (declare (dynamic-extent #'f)) (unknown #'f) nil))"
                    "(lambda (a) (declare (optimize (safety 0)))
                       (labels ((e (n) (if (zerop n) a (o (1- n))))
                                (o (n) (if (zerop n) 0 (e (1- n)))))
                         (declare (dynamic-extent #'e #'o)) (unknown #'e) nil))"))
      (let ((code (ops form)))
        (check (and (member ':dx-save code) (member ':dx-restore code)
                    (intersection '(:dx-cons :dx-allocate-vector :dx-mv-list :dx-make-closure) code))
               "Safety 0 DYNAMIC-EXTENT did not emit DX allocation in ~A: ~S" form code)))
    (let* ((template (%compile "(lambda (&rest args)
                                  (declare (optimize (safety 0)) (dynamic-extent args))
                                  (unknown args) nil)"))
           (desc (aref (assemble:template-constants template)
                       (third (first (%instructions template))))))
      (check (and (integerp (aref desc 2)) (minusp (aref desc 2))
                  (member ':dx-restore (%opcodes template)))
             "Safety 0 DX &REST should use negative rest descriptor: ~S" desc))
    ;; Escape disproof at safety 0: provably escaping bindings stay on the heap.
    (dolist (form '("(lambda () (declare (optimize (safety 0)))
                       (let ((x (list 1 2))) (declare (dynamic-extent x)) x))"
                    "(lambda () (declare (optimize (safety 0)))
                       (let ((x (list 1 2))) (declare (dynamic-extent x)) (cdr x)))"
                    "(lambda () (declare (optimize (safety 0)))
                       (let ((x (list 1 2))) (declare (dynamic-extent x)) (values 0 x)))"
                    "(lambda () (declare (optimize (safety 0)))
                       (let ((x (list 1 2))) (declare (dynamic-extent x)) (cons 0 x)))"
                    "(lambda () (declare (optimize (safety 0)))
                       (let ((x (list 1 2))) (declare (dynamic-extent x)) (lambda () x)))"
                    "(lambda (p) (declare (optimize (safety 0)))
                       (block out (let ((x (list 1 2))) (declare (dynamic-extent x))
                                    (when p (return-from out x)) nil)))"
                    "(lambda (a) (declare (optimize (safety 0)))
                       (flet ((f (b) (+ a b))) (declare (dynamic-extent #'f)) #'f))"
                    "(lambda () (declare (optimize (safety 0)))
                       (let ((out nil))
                         (let ((x (list 1 2))) (declare (dynamic-extent x)) (setq out x))
                         out))"))
      (check (not (intersection '(:dx-cons :dx-make-closure) (ops form)))
             "Provably escaping safety 0 DX declaration was not rejected in ~A" form))
    (let* ((template (%compile "(lambda (&rest args)
                                  (declare (optimize (safety 0)) (dynamic-extent args))
                                  args)"))
           (desc (aref (assemble:template-constants template)
                       (third (first (%instructions template))))))
      (check (not (and (integerp (aref desc 2)) (minusp (aref desc 2))))
             "Returned DX &REST must stay on the heap: ~S" desc))
    ;; Returning (cdr x) of a single CONS is safe (returns the existing tail),
    ;; and returning (car xs) of (list (cons 1 2)) keeps the inner cons on the heap.
    (check (member ':dx-cons (ops "(lambda (y) (declare (optimize (safety 0)))
                                     (let ((x (cons 1 y))) (declare (dynamic-extent x)) (cdr x)))"))
           "CDR of a single DX cons should remain DX")
    (let ((code (ops "(lambda () (declare (optimize (safety 0)))
                        (let ((xs (list (cons 1 2)))) (declare (dynamic-extent xs)) (car xs)))")))
      (check (and (= 1 (count ':dx-cons code)) (= 1 (count ':cons code)))
             "Returning an element must keep nested constructor on the heap: ~S" code))
    ;; (b) Automatic non-escape proofs at default safety 1.
    (let ((code (ops "(lambda (xs) (let* ((head (list nil)) (tail head))
                                     (setf (cdr tail) xs) (cdr head)))")))
      (check (and (member ':dx-cons code) (not (member ':cons code))
                  (member ':set-cdr code))
             "Dummy-head cons with (SETF (CDR ...)) should open-code SET-CDR and auto-DX: ~S" code))
    (let* ((template (%compile "(lambda (&rest args) (values-list args))"))
           (desc (aref (assemble:template-constants template)
                       (third (first (%instructions template))))))
      (check (and (integerp (aref desc 2)) (minusp (aref desc 2)))
             "&REST consumed by VALUES-LIST should be automatically DX: ~S" desc))
    (let ((code (ops "(lambda (fn a b) (let ((xs (list a b))) (apply fn xs) nil))")))
      (check (and (member ':dx-cons code) (not (member ':cons code)))
             "Proper list spread by non-tail APPLY should be automatically DX: ~S" code))
    (let ((code (ops "(lambda (xs k) (find k xs :test (lambda (a b) (= (+ a k) b))))")))
      (check (and (member ':dx-make-closure code) (not (member ':make-closure code)))
             "Downward :TEST closure should be automatically DX: ~S" code))
    (let ((code (ops "(lambda (xs k) (map 'vector (lambda (x) (+ x k)) xs))")))
      (check (and (member ':dx-make-closure code) (not (member ':make-closure code)))
             "Downward MAP closure should be automatically DX: ~S" code))
    (let ((code (ops "(lambda (n k)
                        (declare (optimize (safety 0)))
                        (let ((buf (make-array n :element-type '(unsigned-byte 8))))
                          (declare (dynamic-extent buf))
                          (labels ((fill-it (i)
                                     (when (< i n)
                                       (setf (aref buf i) k)
                                       (fill-it (1+ i)))))
                            (fill-it 0))))")))
      (check (and (member ':dx-allocate-vector code)
                  (not (member ':make-closure code)))
             "LABELS inside an already-DX LET contour should be automatically DX: ~S" code))
    (let* ((template (%compile "(lambda (&rest args)
                                  (let ((s 0)) (dolist (x args s) (incf s x))))"))
           (desc (aref (assemble:template-constants template)
                       (third (first (%instructions template))))))
      (check (and (integerp (aref desc 2)) (minusp (aref desc 2)))
             "Non-escaping &REST should be automatically DX: ~S" desc))
    (let ((code (ops "(lambda (ht) (let ((s 0))
                                     (maphash (lambda (k v) (declare (ignore k)) (incf s v)) ht)
                                     s))")))
      (check (and (member ':dx-make-closure code) (member ':dx-make-cell code)
                  (not (member ':make-closure code)) (not (member ':make-cell code)))
             "Downward MAPHASH closure and its captured cell should be automatically DX: ~S" code))
    (let ((code (ops "(lambda (v a) (sort v (lambda (x y) (< (+ x a) (+ y a)))))")))
      (check (and (member ':dx-make-closure code) (not (member ':make-closure code)))
             "Downward SORT predicate closure should be automatically DX: ~S" code))
    (let ((code (ops "(lambda (n) (let ((tmp (list n))) (car tmp) (g n)))")))
      (check (member ':tail-call-global code)
             "Automatic DX must not break a tail call: ~S" code))
    ;; Tail calls via RETURN-FROM inside non-tail LET, LET init, and :RETURN groups.
    (dolist (form '("(lambda (n) (block b (when (> n 0) (let ((tmp (list n))) (car tmp) (return-from b (g n)))) nil))"
                    "(lambda (n) (block b (let ((tmp (list n))) (let ((u (progn (car tmp) (return-from b (g n))))) u))))"
                    "(lambda (n) (let ((tmp (list n)))
                                   (labels ((rec (k) (if (zerop k) (progn (car tmp) (g n)) (rec (1- k)))))
                                     (rec 1))))"))
      (check (member ':tail-call-global (ops form))
             "Automatic DX broke a tail call in ~A" form))
    ;; Contified :RETURN local function inside DX &REST must emit DX-RESTORE.
    (let ((code (ops "(lambda (&rest xs)
                        (labels ((rec (l acc) (if l (rec (cdr l) (+ acc (car l))) acc)))
                          (rec xs 0)))")))
      (check (member ':dx-restore code)
             "Contified :RETURN group inside DX &REST must restore DX: ~S" code))
    ;; Fallible consumers and arity mismatches must not auto-DX at safety >= 1.
    (dolist (form '("(lambda () (let ((v (vector 1 2 3))) (aref v 10)))"
                    "(lambda () (let ((x (list 1 2))) (the fixnum x)))"
                    "(lambda (k) (mapcar (lambda (x y) (+ x y k)) '(1 2)))"
                    "(lambda (n) (let ((tag (list 'my-tag n))) (car tag) (throw tag 5)))"
                    "(lambda (n) (let ((x (the (satisfies p) (list n 2)))) (car x)))"
                    "(lambda (step) (let ((n 0)) (labels ((self (op) (if op (incf n step) #'self))) (self nil))))"))
      (check (not (intersection '(:dx-allocate-vector :dx-cons :dx-make-closure) (ops form)))
             "Fallible or escaping operation auto-DXed an object in ~A" form))
    ;; Wrapped downward calls and LET init-forms must preserve tail calls and not wrap escaping jumps.
    (dolist (form '("(lambda (n k tab)
                       (block b
                         (maphash (lambda (key v) (when (eq v k) (g key v)))
                                  (if (plusp n) (return-from b (g (1- n) k tab)) tab))
                         n))"
                    "(lambda (n)
                       (block b
                         (let ((x (list n)))
                           (car x)
                           (multiple-value-prog1 1
                             (when (plusp n) (return-from b (g (1- n))))))))"))
      (check (member ':tail-call-global (ops form))
             "Automatic DX broke a tail call in ~A" form))
    (let ((code (ops "(lambda (n l)
                        (labels ((rec (i) (if (zerop i) 'done (rec (1- i)))))
                          (block b (let ((x (list n)) (y (or (car l) (return-from b (rec 2)))))
                                     (+ (car x) y)))))")))
      (check (not (member ':dx-cons code))
             "LET with init-form jumping to outer :RETURN group must not wrap in DX: ~S" code))
    ;; (c) Internal %TRUSTED-DYNAMIC-EXTENT works at high safety too.
    (let ((code (ops "(lambda (x) (declare (optimize (safety 3)))
                        (let ((cell (cons x nil)))
                          (declare (miser-internal/kernel/primitives:%trusted-dynamic-extent cell))
                          (unknown cell) nil))")))
      (check (and (member ':dx-cons code) (not (member ':cons code)))
             "%TRUSTED-DYNAMIC-EXTENT should work at safety 3: ~S" code))
    ;; Direct tail self-call inside a DX LET restores DX before jumping back.
    (let* ((src "(defun %xc-dx-self (n acc)
                   (if (zerop n)
                       acc
                       (let ((tmp (list n)))
                         (%xc-dx-self (1- n) (+ acc (car tmp))))))")
           (tpl (fourth (find 'miser-internal/kernel/primitives:%defun
                              (%compile-source "dx-self" src) :key 'second)))
           (code (%opcodes tpl)))
      (check (and (member ':dx-cons code) (member ':dx-restore code)
                  (not (member ':cons code)) (not (member ':tail-call-global code)))
             "Tail self-jump inside DX LET should restore DX and jump: ~S" code))
    ;; LET* with safety 0 applies to earlier bindings too.
    (let ((code (ops "(lambda (a b)
                        (let* ((x a) (y b))
                          (declare (optimize (safety 0)) (double-float x y))
                          (* x y)))")))
      (check (and (member ':mul-f64 code) (not (member ':check-class code)))
             "LET* safety 0 should trust all declared bindings: ~S" code))))
