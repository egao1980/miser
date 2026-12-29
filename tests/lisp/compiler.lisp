(defpackage #:miser-internal/tests/lisp/compiler
  (:use #:cl #:miser-internal/tests/lisp/harness)
  (:local-nicknames (#:ir #:miser-internal/compiler/ir))
  (:documentation
   "Tests of the compiler on the VM: compiled PROGV, type declarations, multiple
values, inline functions, proper tail calls, literal arrays, and docstrings,
and READ, EVAL, COMPILE, COMPILE-FILE, and LOAD at run time, with files in
build/lisp-test-compiler/."))

(in-package #:miser-internal/tests/lisp/compiler)

(defvar *a* 'outer)

(defvar *b* 'outer)

(defun %progv-values (symbols values)
  (progv symbols values
    (list *a* (boundp '*b*))))

(deftest progv-bindings
  (check (equal (%progv-values '(*a* *b*) '(1 2)) '(1 t)))
  (check (equal (%progv-values '(*a* *b*) '(1)) '(1 nil)))
  (check (and (eq *a* 'outer) (eq *b* 'outer)))
  (check (eq (block done (progv '(*a*) '(inner) (return-from done *a*))) 'inner))
  (check (eq (catch 'tag (progv '(*a*) '(thrown) (throw 'tag *a*))) 'thrown))
  (check (equal (multiple-value-list (progv '(*a*) '(1) (values *a* 2))) '(1 2)))
  (check (eq *a* 'outer)))

(deftest evaluation-order-and-scope
  (let ((order '())
        (vector (vector 1 2)))
    (flet ((note (x)
             (push x order)
             x))
      (symbol-macrolet ((x (svref vector (note 0)))
                        (y (svref vector (note 1))))
        (check (null (psetq x (note ':x) y (note ':y))))))
    (check (equal (reverse order) '(0 :x 1 :y)))
    (check (equalp vector #(:x :y))))
  (let ((scope 'special)
        (seen nil))
    (declare (special scope))
    (let ((scope 'lexical))
      (check (eq 'special (dolist (x '() scope)
                            (declare (special scope)))))
      (check (equal "a" (with-output-to-string
                            (out nil :element-type (progn (setq seen scope) 'character))
                          (declare (special scope))
                          (write-char #\a out))))
      (check (eq seen scope))))
  (check (handler-case
             (progn (eval '(let ((box (list 1)))
                             (macrolet ((cell (x) `(car ,x)))
                               (psetq (cell box) 2))))
                    nil)
           (error () t)))
  (check (handler-case
             (progn (eval '(let ((box (list 1))
                                 (v (vector 1)))
                             (symbol-macrolet ((a (svref v 0)))
                               (psetq a 2 (car box) 3))))
                    nil)
           (error () t)))
  (check (equal (handler-case (values-list '(a b . c))
                  (type-error (condition)
                    (list (type-error-datum condition) (type-error-expected-type condition))))
                '(c list)))
  (check (equal (handler-case (apply #'list '(a b . c))
                  (type-error (condition)
                    (list (type-error-datum condition) (type-error-expected-type condition))))
                '(c list))))

(defun %fixnum-identity (x)
  (declare (fixnum x))
  x)

(defun %type-error-p (function argument)
  (handler-case (progn (funcall function argument) nil)
    (type-error () t)))

(defun %take-two (list)
  (declare (type list list) (values list list))
  (values list list))

(deftest free-declarations
  (let ((x :special))
    (declare (special x))
    (let ((x :lexical))
      (check (eq (funcall (lambda (&aux (y x)) (declare (special x)) y)) :lexical))
      (check (eq (funcall (lambda (&optional (y x)) (declare (special x)) y)) :lexical))
      (check (equal (funcall (lambda (&aux (y x)) (declare (special x)) (list y x)))
                    '(:lexical :special)))
      (check (eql (funcall (lambda (&aux (y 1)) (declare (special y)) (symbol-value 'y))) 1)))))

(deftest type-declarations
  (check (= (%fixnum-identity 3) 3))
  (check (%type-error-p '%fixnum-identity "three"))
  (dolist (bits '(8 16 32))
    (let* ((type `(unsigned-byte ,bits))
           (f (compile nil `(lambda (x) (declare (type ,type x)) x)))
           (limit (ash 1 bits)))
      (check (eql (1- limit) (funcall f (1- limit))))
      (dolist (value (list -1 limit 1f0))
        (check (handler-case (progn (funcall f value) nil)
                 (type-error (e) (and (eql value (type-error-datum e))
                                      (equal type (type-error-expected-type e)))))))))
  (check (equal (multiple-value-list (%take-two '(1))) '((1) (1))))
  (check (%type-error-p (lambda (x) (list (the string x))) 3))
  (check (equal (funcall (lambda (x) (list (the (integer 0 9) x))) 4) '(4)))
  (check (%type-error-p (lambda (x) (list (the (integer 0 9) x))) 10))
  (check (%type-error-p (lambda (x)
                          (let ((y 0))
                            (declare (fixnum y))
                            (setq y x)
                            y))
                        'not-a-fixnum))
  ;; The type that a binding of a special variable declares constrains its
  ;; assignments too, in the scope of the declaration, unless safety is 0.
  (check (%type-error-p (lambda (x)
                          (let ((*a* 0))
                            (declare (fixnum *a*))
                            (setq *a* x)))
                        'not-a-fixnum))
  (check (%type-error-p (lambda (x)
                          (let ((*a* 0))
                            (declare (fixnum *a*))
                            (locally (declare (special *a*))
                              (setf *a* x))))
                        'not-a-fixnum))
  (check (%type-error-p (compile nil '(lambda (x)
                                        (let ((*a* 0))
                                          (declare (fixnum *a*))
                                          (setq *a* x))))
                        'not-a-fixnum))
  (check (eql (funcall (lambda (x)
                         (let ((*a* 0))
                           (declare (fixnum *a*))
                           (setq *a* x)))
                       5)
              5))
  (check (eq (funcall (lambda (x)
                        (declare (optimize (safety 0)))
                        (let ((*a* 0))
                          (declare (fixnum *a*))
                          (setq *a* x)))
                      'trusted)
             'trusted)))

(deftest open-coded-minus
  (dolist (x (list 17 most-negative-fixnum (ash 1 100) -2/3 3f0 -3d0 1d300
                   0f0 -0f0 0d0 -0d0 (complex -2d0 0d0)))
    (check (eql (- x) (locally (declare (notinline -)) (- x))))
    (check (eql (- 0 x) (locally (declare (notinline -)) (- 0 x)))))
  (check (%type-error-p (lambda (x) (- x) nil) 'not-a-number))
  (check (%type-error-p (lambda (x) (- 0 x) nil) 'not-a-number)))

(deftest arithmetic-continuations
  (flet ((add (x y)
           (let ((sum 0))
             (declare (fixnum sum))
             (setq sum (+ x y))
             (list y sum))))
    (check (equal '(2 3) (add 1 2)))
    ;; A generic addition must still run both the result check and the store.
    (check (equal '(1/2 1) (add 1/2 1/2)))
    (check (handler-case (progn (add most-positive-fixnum 1) nil)
             (type-error (e) (= (type-error-datum e) (1+ most-positive-fixnum))))))
  (check (%type-error-p (lambda (x) (list (the single-float (+ x x)))) 3))
  (let ((offset 1))
    (check (minusp (float-sign (imagpart (- (complex 5d0 -0d0) offset))))))
  (let ((calls 0))
    (check (handler-case (progn (+ 0 (progn (incf calls) 'bad)) nil)
             (type-error (e) (eq (type-error-datum e) 'bad))))
    (check (= calls 1)))
  (check (= 4 (funcall (compile nil '(lambda (n)
                                       (declare (optimize (safety 0)) (fixnum n))
                                       (dotimes (i n i)))) 7/2))))

(defun %call-with-vector (function)
  (declare (type (function (vector fixnum) (or null fixnum)) function))
  (funcall function #(1 2) 0))

(defun %call-unless-null (function)
  (declare (type (or null (function (t) t)) function))
  (if function (funcall function 1) 0))

(deftest compound-function-types
  ;; TYPEP cannot take a compound FUNCTION type, so a check of one, alone or
  ;; in OR, tests only that the value is a function.
  (check (eql (%call-with-vector (lambda (vector index) (declare (ignore vector)) index)) 0))
  (check (%type-error-p '%call-with-vector 3))
  (check (eql (%call-unless-null #'1+) 2))
  (check (eql (%call-unless-null nil) 0))
  (check (%type-error-p '%call-unless-null 'not-a-function))
  (check (%type-error-p (lambda (f) (list (the (function (t) t) f))) 3))
  (check (eql (funcall (compile nil '(lambda (f)
                                    (declare (type (function (t) t) f))
                                    (funcall f 1)))
                     #'1+)
            2)))

(deftest multiple-values
  (check (equal (multiple-value-bind (a b) (values 1 2 3) (list a b)) '(1 2)))
  (check (equal (list (nth-value 0 (floor 7 2)) (nth-value 1 (floor 7 2))
                      (nth-value 3 (values 1 2)))
                '(3 1 nil)))
  (check (eq (let ((n 1)) (nth-value n (values 'a 'b))) 'b))
  (check (handler-case (progn (multiple-value-call (lambda (&optional a) a) (values 1 2)) nil)
           (program-error () t))))

(deftest single-value-binding
  (let ((n 1))
    (check (equal (multiple-value-list
                   (multiple-value-bind (x)
                       (block out
                         (unwind-protect (return-from out (values n (incf n)))
                           (incf n)))
                     (values x n)))
                  '(1 3))))
  (check (null (multiple-value-bind (*a*) (values) (symbol-value '*a*))))
  (check (eq *a* 'outer))
  (check (%type-error-p (lambda (x)
                          (multiple-value-bind (y) x
                            (declare (ignore y) (fixnum y))
                            nil))
                        'not-a-fixnum)))

(deftest multiple-value-assignment
  (let ((x 1)
        (cell (list nil)))
    (symbol-macrolet ((y (car cell)))
      (check (equal (multiple-value-list
                     (multiple-value-setq (x y x) (values 2 x 3 4)))
                    '(2)))
      (check (equal (list x y) '(3 1)))
      (check (equal (multiple-value-list (multiple-value-setq (x y) (values))) '(nil)))
      (check (and (null x) (null y)))))
  (let ((a (list nil))
        (b (list nil))
        (i 0))
    (symbol-macrolet ((y (car (progn (incf i 3) a)))
                      (w (car (progn (incf i i) b))))
      (check (equal (multiple-value-list (multiple-value-setq (y w) (values i 10))) '(6))))
    (check (equal (list a b) '((6) (10)))))
  (let ((x nil))
    (symbol-macrolet ((z (values)))
      (check (equal (multiple-value-list (multiple-value-setq (z x) (values 4 5))) '(4))))
    (check (eql x 5)))
  (dolist (bad '(1 (x . y) ((car x))))
    (check (handler-case (progn (macroexpand-1 `(multiple-value-setq ,bad nil)) nil)
             (program-error () t))))
  (check (equal (multiple-value-list (multiple-value-setq () (values 1 2))) '(1))))

(deftest preserving-values-across-cleanup
  (let ((events '()))
    (check (equal (multiple-value-list
                   (unwind-protect (multiple-value-prog1 (values 1 2)
                                     (push 'post events))
                     (push 'cleanup events)))
                  '(1 2)))
    (check (equal events '(cleanup post))))
  (let ((seen nil))
    (check (null (multiple-value-list
                  (block out
                    (progv '(*a*) '(inside)
                      (unwind-protect
                           (multiple-value-prog1 'lost
                             (return-from out (multiple-value-prog1 (values)
                                                (setq *a* 'changed))))
                        (setq seen *a*)))))))
    (check (eq seen 'changed))
    (check (eq *a* 'outer))))

(deftest conditional-values
  (let ((seen 0))
    (flet ((choose (x y)
             (when (and (eql x 'a) (eq (progn (incf seen) y) 'b))
               (values x y))))
      (check (equal (multiple-value-list (choose 'c 'b)) '(nil)))
      (check (equal (multiple-value-list (choose 'a 'c)) '(nil)))
      (check (equal (multiple-value-list (choose 'a 'b)) '(a b)))
      (check (= seen 2))))
  (check (equal (multiple-value-list (and (values nil 2) 'never)) '(nil)))
  (check (equal (multiple-value-list (or (values 1 2) 'never)) '(1)))
  (check (equal (multiple-value-list (or (values) (values 3 4))) '(3 4)))
  (check (null (when (and (identity t) (not (identity 'non-nil))) 'never)))
  (check (null (if (not (list 1)) 'never nil)))
  (check (null (if (eq 'a 'b) 'never nil)))
  (check (eq (let ((x 'a)) (if (atom x) x 'never)) 'a))
  (let* ((x 1) (y x) (z y))
    (setq x 2 z 3)
    (check (equal (list x y z) '(2 1 3)))))

(deftest inline-functions-defined-by-eval
  ;; A function declared inline and defined by EVAL, as at the REPL or by
  ;; LOAD of a source file, is inlined where it is later called: the caller
  ;; keeps the old body after the function is redefined.
  (eval '(declaim (inline %evaluated-inline)))
  (eval '(defun %evaluated-inline (x) (+ x 1)))
  (let ((caller (compile nil '(lambda (x) (%evaluated-inline x)))))
    (setf (fdefinition '%evaluated-inline) (lambda (x) (- x 1)))
    (check (= (funcall caller 1) 2))))

(deftest symbol-macrolet-errors
  ;; Both are MISER-EXT's SIMPLE-PROGRAM-ERROR, the one Miser's other errors use.
  (flet ((signals (form)
           (handler-case (progn (compile nil form) nil)
             (miser-ext:simple-program-error () t))))
    (check (signals '(lambda () (symbol-macrolet ((*print-base* 1)) *print-base*))))
    (check (signals '(lambda () (symbol-macrolet ((x 1)) (declare (special x)) x))))))

(defun %compare (a b c)
  (list (/= a b) (< a b c) (<= a b c) (= a b c) (> a b c) (>= a b c)))

(defun %signs (x)
  (list (zerop x) (plusp x) (minusp x)))

(defun %compare-characters (a b)
  (list (char= a b) (char/= a b) (char< a b) (char> a b) (char<= a b) (char>= a b)))

(deftest open-coded-comparisons
  (check (equal (%compare 1 2 3) '(t t t nil nil nil)))
  (check (equal (%compare 2 2 2) '(nil nil t t nil t)))
  (check (equal (%compare 3 2 1) '(t nil nil nil t t)))
  (check (equal (%compare 1 2.5 2) '(t nil nil nil nil nil)))
  (check (equal (%signs 0) '(t nil nil)))
  (check (equal (%signs -0.0) '(t nil nil)))
  (check (equal (%signs 2/3) '(nil t nil)))
  (check (equal (%signs -1d0) '(nil nil t)))
  (check (equal (%compare-characters #\a #\b) '(nil t t nil t nil)))
  (check (equal (%compare-characters #\b #\b) '(t nil nil nil t t)))
  (let ((fn (compile nil '(lambda (a b) (list (equal a b) (equalp a b)
                                              (locally (declare (notinline equal equalp))
                                                (list (equal a b) (equalp a b))))))))
    (check (equal (funcall fn 5 5) '(t t (t t))))
    (check (equal (funcall fn 5 6) '(nil nil (nil nil))))
    (check (equal (funcall fn 0 0.0) '(nil t (nil t))))
    (check (equal (funcall fn "ab" "AB") '(nil t (nil t))))
    (check (equal (funcall fn "ab" (copy-seq "ab")) '(t t (t t)))))
  (check (handler-case (progn (%compare-characters #\a 1) nil)
           (type-error () t)))
  ;; A pair that fails early still leaves the numbers before it type-checked.
  (check (%type-error-p (lambda (x) (< x 2 1)) 'not-a-number))
  (check (%type-error-p (lambda (x) (> x 1 2 3)) 'not-a-number))
  (check (%type-error-p (lambda (x) (= x 1 2)) 'not-a-number))
  (check (%type-error-p (lambda (x) (< 'a x 1)) 2))
  (check (null (funcall (lambda (x) (<= x 3 2)) 1))))

(deftest character-and-vector-operations
  (let ((order '()))
    (check (handler-case
               (char= (progn (push 1 order) 42) (progn (push 2 order) #\a))
             (type-error (e)
               (and (eql (type-error-datum e) 42) (eq (type-error-expected-type e) 'character)))))
    (check (equal order '(2 1))))
  (let ((s "ab"))
    (declare (simple-string s))
    (check (char= (char s (progn (setq s "cd") 1)) #\b))
    (check (equal (multiple-value-list (char s 0)) '(#\c)))
    (check (equal (multiple-value-list (length s)) '(2))))
  (let* ((base (make-array 5 :element-type 'character :initial-contents "abcde"))
         (view (make-array 3 :element-type 'character :displaced-to base
                           :displaced-index-offset 1 :fill-pointer 1)))
    (declare (string view))
    (check (= 1 (length view)))
    (check (char= #\d (char view 2)))
    (check (char= #\c (aref view 1)))
    (let ((read (compile nil '(lambda (s replacement)
                               (when (simple-string-p s)
                                 (let ((first (char s 0)))
                                   (setq s replacement)
                                   (values first (length s) (char s 2))))))))
      (check (equal (multiple-value-list (funcall read "ab" view)) '(#\a 1 #\d)))))
  (flet ((read-vector (v i)
           (declare (type (simple-array t (*)) v))
           (aref v i)))
    (check (eq 'x (read-vector #(a x) 1)))
    (check (handler-case (progn (read-vector #(a x) 2) nil)
             (type-error (e) (eql 2 (type-error-datum e)))))))

(defun %pass-assigned-parameter ()
  (labels ((walk (x n)
             (cond ((zerop n) x)
                   (t (walk x (progn (setq x 99) 0))))))
    (walk 1 1)))

(defun %add-then-throw (x)
  (catch 'done
    (+ x x (throw 'done ':thrown))))

(deftest evaluation-order
  (let ((seen nil))
    (list (cons (push 1 seen) (push 2 seen))
          (list* (push 3 seen) (multiple-value-list (values (push 4 seen) (push 5 seen)))))
    (check (equal seen '(5 4 3 2 1))))
  (check (%type-error-p (lambda (x) (list (car x)) nil) 42))
  (let* ((old (list 1)) (new (list 2)) (x old))
    (rplacd x (setq x new))
    (check (and (eq x new) (eq (cdr old) new))))
  (check (eql (%pass-assigned-parameter) 1))
  (let ((x 1))
    (check (= (logxor x (incf x) (ash 1 80) (incf x)) (ash 1 80))))
  (check (eq (catch 'exit (logior nil 1 (throw 'exit ':done))) ':done))
  (check (eq (%add-then-throw most-positive-double-float) ':thrown))
  (check (eq (%add-then-throw 'not-a-number) ':thrown))
  (let ((x 2))
    (check (= 5 (+ x (setq x 3))))
    (check (not (< x (setq x 1))))
    (check (< x 2 (setq x 3)))
    (check (equal '(3 . 9) (cons x (setq x 9)))))
  (let* ((x 2) (change (lambda () (setq x 10))))
    (check (equal '(2 . 10) (cons x (funcall change))))
    (check (= 11 (+ x 1)))))

(deftest lexical-copies
  (let* ((x 1) (y x) (z y) (read-z (lambda () z)))
    (setq x 2 y 3)
    (check (equal (list x y (funcall read-z)) '(2 3 1))))
  (let ((i 0))
    (let ((unused (incf i)))
      (declare (ignore unused))
      (check (= i 1)))))

(declaim (inline %square))

(defun %square (x)
  (* x x))

(deftest inline-functions
  (check (= (%square 7) 49))
  (check (= (funcall '%square 5) 25)))

(declaim (inline %inline-arguments))

(defun %inline-arguments (*a* &optional (x *a* xp) &rest tail
                          &key ((:item y) (list x xp) yp) (z (list y yp))
                          &aux (summary (list *a* x xp)))
  (values summary z tail))

(deftest inline-arguments
  (check (equal (multiple-value-list (%inline-arguments 'inner))
                '((inner inner nil) ((inner nil) nil) nil)))
  ;; All actuals precede the special binding. Even the discarded duplicate
  ;; and unknown keyword values are evaluated once, in order.
  (let ((i 0))
    (check (equal (multiple-value-list
                   (funcall #'%inline-arguments 'inner *a* :item (incf i) :item (incf i)
                            :other (incf i) :allow-other-keys t))
                  '((inner outer t) (1 t) (:item 1 :item 2 :other 3 :allow-other-keys t))))
    (check (= i 3))
    (check (eq *a* 'outer)))
  (let ((i 0))
    (check (equal ((lambda (&key a b &allow-other-keys &aux (c (+ a b)))
                     (list a b c i))
                   :b (incf i) :other (incf i) :a (incf i) :b (incf i))
                  '(3 1 4 4)))))

(deftest inline-local-functions
  (let ((x 5))
    (flet ((%square (y &optional (z x)) (return-from %square (+ y z))))
      (declare (inline %square))
      (let ((x 3))
        (check (equal (list (%square x) (funcall #'%square x 1)
                            (funcall '%square x) (funcall (identity #'%square) x))
                      '(8 4 9 8))))))
  (let ((x 1))
    (labels ((step-x (&optional (n (incf x))) (lambda () (incf n))))
      (declare (inline step-x))
      (let ((a (step-x)) (b (step-x)))
        (check (equal (list (funcall a) (funcall b) (funcall a) x) '(3 4 4 3)))))))

(deftest inline-local-load-time-values
  (let* ((*a* 0)
         (function (compile nil '(lambda ()
                                   (flet ((f () (load-time-value (incf *a*))))
                                     (declare (inline f))
                                     (list (f) (f)))))))
    (check (= *a* 1))
    (check (equal (funcall function) '(1 1)))
    (check (= *a* 1)))
  (let* ((*a* 0)
         (function (compile nil '(lambda ()
                                   (labels ((f3 () (f2))
                                            (f2 () (f1))
                                            (f1 () (load-time-value (incf *a*))))
                                     (declare (inline f1 f2 f3))
                                     (f3))))))
    (check (= 1 *a* (funcall function))))
  ;; The default and the body have distinct occurrences. Each is shared
  ;; between the inline calls and the function taken as a value.
  (let ((function (compile nil '(lambda ()
                                  (flet ((f (&optional (x (load-time-value (list 1))))
                                           (cons x (load-time-value (list 1)))))
                                    (declare (inline f))
                                    (list (f) (funcall #'f nil) (funcall (identity #'f))))))))
    (destructuring-bind (a b c) (funcall function)
      (check (not (eq (car a) (cdr a))))
      (check (eq (car a) (car c)))
      (check (null (car b)))
      (check (eq (cdr a) (cdr b)))
      (check (eq (cdr a) (cdr c))))))

(defun %count-down (n)
  (cond ((zerop n) 'done)
        (t (%count-down (- n 1)))))

(defun %even-p (n)
  (labels ((even (n) (cond ((zerop n) t) (t (odd (- n 1)))))
           (odd (n) (cond ((zerop n) nil) (t (even (- n 1))))))
    (even n)))

(deftest tail-calls
  (check (eq (%count-down 1000000) 'done))
  (check (%even-p 1000000))
  (check (not (%even-p 999999))))

(deftest nested-call-arguments
  (let ((f (compile nil
                    '(lambda (f x y)
                       (funcall f y x (funcall f (setq x y) y)
                                (catch 'done (throw 'done (funcall f x))) x)))))
    (check (equal '(2 1 (2 2) (2) 2) (funcall f #'list 1 2))))
  (let ((f (compile nil '(lambda (f x y) (apply f y x (list x y))))))
    (check (equal '(2 1 1 2) (funcall f #'list 1 2)))))

(defun %entry-target (x)
  (values (1+ x) x))

(defun %entry-caller (x)
  (multiple-value-list (%entry-target x)))

(defun %walk-entries (list step)
  (let ((count 0))
    (do () ((endp list) count)
      (setq list (funcall step (%entry-target list)))
      (incf count))))

(defun %summer (start)
  (lambda (n)
    (let ((sum start))
      (dotimes (i n sum) (incf sum i)))))

(deftest jit-controls
  (let ((enabled (miser-jit:jit-enabled-p))
        (available (not (null (member ':miser-jit *features*))))
        (sum (%summer 0))
        (other (%summer 1)))
    (unwind-protect
         (progn
           (miser-jit:disable-jit)
           (miser-jit:clear-cache)
           (check (not (miser-jit:jit-enabled-p)))
           (check (= 523776 (funcall sum 1024)))
           (check (not (miser-jit:compiled-p sum)))
           (miser-jit:enable-jit)
           (check (eq available (miser-jit:jit-enabled-p)))
           (check (= 523776 (funcall sum 1024)))
           (check (eq available (miser-jit:compiled-p other)))
           (miser-jit:disable-jit)
           (check (eq available (not (null (member ':miser-jit *features*)))))
           (let ((before (getf (miser-jit:debug-info) ':native-entries)))
             (check (= 523777 (funcall other 1024)))
             (check (eql before (getf (miser-jit:debug-info) ':native-entries))))
           (let ((info (miser-jit:debug-info sum)))
             (cond (available
                    (check (plusp (getf info ':compiled-loops)))
                    (check (plusp (getf info ':code-bytes))))
                   (t (check (null info)))))
           (miser-jit:clear-cache)
           (check (not (miser-jit:compiled-p sum))))
      (if enabled (miser-jit:enable-jit) (miser-jit:disable-jit)))))

(defun %leave-native (string index)
  "Store a character that native code leaves to the interpreter. Return 1 and INDEX."
  (setf (char string index) (code-char (+ 955 index)))
  (values 1 index))

(defun %leave-twice (string n)
  (multiple-value-bind (a b) (%leave-native string 1)
    (let ((c (%leave-native string 2)))
      (+ n a b c))))

(defun %leave-below (string n)
  "Return N + 3, from under N frames that each wait for the next."
  (if (= n 0)
      (%leave-twice string 0)
      (let ((below (%leave-below string (- n 1))))
        (when (= 0 (logand n 15))
          (%leave-native string 0))
        (+ below 1))))

(defun %leave-and-throw (string n)
  (if (= n 0)
      (throw 'left (%leave-twice string 0))
      (unwind-protect (+ 1 (%leave-and-throw string (- n 1)))
        (when (= n 2)
          (%leave-twice string n)))))

(defun %leave-by-block (string list)
  "Return the first number above 2 in LIST, by a nonlocal exit."
  (block nil
    (mapc (lambda (x)
            (%leave-native string 0)
            (when (> x 2)
              (return x)))
          list)
    0))

(defun %leave-everywhere (string n)
  (let ((sum 0))
    (dotimes (i n sum)
      (incf sum (%leave-twice string i))
      (incf sum (catch 'left (%leave-and-throw string 5)))
      (incf sum (%leave-by-block string '(1 2 3 4)))
      (incf sum (%leave-below string (mod i 9))))))

(deftest leaving-and-entering-native-code
  ;; Every caller goes on with its own variables after its callees leave
  ;; native code, return, or exit through it, and past the bound on callers
  ;; that can go on natively.
  (let ((string (make-string 3 :initial-element #\a)))
    (dolist (n '(1 10 1000))
      (check (= (%leave-everywhere string n)
                (loop for i below n sum (+ i 3 3 3 3 (mod i 9))))))
    (dotimes (i 50)
      (check (= (%leave-below string 300) 303)))
    (check (equal string (map 'string #'code-char '(955 956 957))))))

(deftest ends-of-lists-in-native-code
  (labels ((outcome (function object)
             ;; The value, or what a handler and a debugger see of the error.
             (block nil
               (handler-bind
                   ((error (lambda (e)
                             (return (list ':error (type-of e) (type-error-datum e)
                                           (type-error-expected-type e)
                                           (mapcar #'restart-name (compute-restarts e))
                                           (miser-debug:call-with-debugging-environment
                                            (lambda ()
                                              (mapcar (lambda (frame)
                                                        (list (miser-debug:frame-name frame)
                                                              (miser-debug:frame-pc frame)))
                                                      (miser-debug:compute-backtrace)))))))))
                 (funcall function object))))
           (outcomes (function objects)
             (mapcar (lambda (object) (outcome function object)) objects)))
    (dolist (body '((car x)
                    (cdr x)
                    (cddr x)
                    (let ((y (car x))) (list y (cdr x) y))
                    (loop :for y :on x :count (car y))
                    (progn (setf (car x) 1) x)
                    (progn (setf (cdr x) 1) x)
                    (handler-case (dotimes (j 3 (list (car x) (cdr x))) (car x))
                      (type-error (e) (list ':handled (type-error-datum e))))
                    (let ((y (cons x nil)))
                      (declare (dynamic-extent y))
                      (list (car (cdr y)) (cdr (car y)) (null (car y))))
                    (let ((y (list 1 x)))
                      (declare (dynamic-extent y))
                      (list (car (cddr y)) (cdr (cddr y)) (caadr y)))))
      (let* ((function (compile nil `(lambda (object &aux value)
                                       ;; Enter native code on a good list. A bad
                                       ;; object must first reach CAR/CDR there.
                                       (dotimes (i 8 value)
                                         (let ((x (if (< i 7) (list nil nil) object)))
                                           (setq value ,body))))))
             (objects (list '() 1 'a "s" 2.5 #'car))
             (setter (eq (car body) 'progn))
             (results (loop :repeat 3
                            :collect (outcomes function objects)
                            :do (dotimes (i 3000)
                                  (funcall function (list nil i))
                                  (unless setter
                                    (funcall function '()))))))
        ;; The first results are from before there was native code, which a
        ;; loop gets however short it is.
        (when (miser-jit:jit-enabled-p)
          (check (miser-jit:compiled-p function)))
        (when (member (car body) '(car cdr))
          (loop for datum in (rest objects)
                for result in (cdar results)
                do (check (and (consp result) (eq (first result) ':error)
                               (subtypep (second result) 'type-error)
                               (eql datum (third result))))))
        (check (equal (first results) (second results)))
        (check (equal (first results) (third results)))
        (check (eq setter (and (consp (caar results)) (eq ':error (caaar results)))))))
    (let ((unsafe (compile nil '(lambda (x)
                                 (declare (list x) (optimize (safety 0) (speed 3)))
                                 (list (car x) (cdr x))))))
      (dotimes (i 3000)
        (unless (equal '(nil nil) (funcall unsafe '()))
          (check (null i)))))))

(deftest warming-long-bodies
  ;; Call a family of functions from straight-line code so a native
  ;; loop cannot compile them for us. Leave the choice of bodies to the VM.
  (let ((batch (compile nil `(lambda (fn x)
                               ,@(loop repeat 64 collect '(funcall fn x)))))
        (sums '()))
    (dolist (n '(8 16 24 32 64))
      (let ((sum (compile nil `(lambda (v)
                                 (+ ,@(loop for i below n collect `(aref v ,i))))))
            (v (make-array n :initial-element 1)))
        (push sum sums)
        (dotimes (i 32)
          (setf (aref v 0) i)
          (check (= (+ (1- n) i) (funcall batch sum v))))
        (setf (aref v 0) 1/2)
        (check (= (- n 1/2) (funcall sum v)))
        (check (handler-case (progn (funcall sum #()) nil) (error () t)))))
    (when (miser-jit:jit-enabled-p)
      (check (some #'miser-jit:compiled-p sums)))))

(deftest string-stores-in-native-code
  (let ((store (compile nil '(lambda (s i c) (setf (char s i) c))))
        (buffer (make-array 8 :element-type 'character :fill-pointer 4 :adjustable t :initial-element #\-)))
    (dolist (string (list (make-string 8 :initial-element #\-) buffer
                          (make-array 4 :element-type 'character
                                        :displaced-to (make-string 9 :initial-element #\-)
                                        :displaced-index-offset 3)))
      (dolist (code '(97 122 955 98 128512 99))
        (dotimes (i 1000)
          (let ((c (code-char (if (< code 128) (+ 33 (mod (+ code i) 90)) code))) (at (mod i 4)))
            (funcall store string at c)
            (check (eql c (char string at)))))
        (when (> (array-total-size string) 4)
          (check (eql #\- (aref string 4)))))
      (check (%type-error-p (lambda (x) (funcall store string 0 x)) 97))
      (check (handler-case (progn (funcall store string 100 #\a) nil) (error () t))))))

(defun %optional-arguments (a &optional (b 2) (c 'three c-p) d)
  (declare (notinline %optional-arguments))
  (list a b c c-p d))

(defun %optional-and-rest (a &optional (b a) &rest more)
  (list a b more))

(defun %optional-loop (n &optional (step 1) (sum 0))
  "Call itself in tail position with one, two or three arguments."
  (declare (notinline %optional-loop))
  (cond ((<= n 0) (list n step sum))
        ((= n 7) (%optional-loop (- n step)))
        ((= n 5) (%optional-loop (- n step) 2))
        (t (%optional-loop (- n step) step (+ sum n)))))

(deftest optional-arguments-in-native-code
  (dotimes (i 1500)
    (check (equal (%optional-arguments i) (list i 2 'three nil nil)))
    (check (equal (%optional-arguments i nil) (list i nil 'three nil nil)))
    (check (equal (%optional-arguments i 1 i) (list i 1 i t nil)))
    (check (equal (%optional-arguments i 1 2 3) (list i 1 2 t 3)))
    (check (equal (%optional-and-rest i) (list i i nil)))
    (check (equal (%optional-and-rest i 1) (list i 1 nil)))
    (check (equal (%optional-and-rest i 1 2 3) (list i 1 '(2 3))))
    (check (equal (%optional-loop 10) '(0 2 6)))
    (check (equal (%optional-loop 3 1 i) (list 0 1 (+ i 6)))))
  (check (eq ':wrong (handler-case (funcall '%optional-arguments)
                       (program-error () ':wrong))))
  (check (eq ':wrong (handler-case (funcall '%optional-arguments 1 2 3 4 5)
                       (program-error () ':wrong)))))

(defun %exits-and-cleanups (i log)
  "Leave a block, a CATCH and an UNWIND-PROTECT in ways that depend on I, and
return the values and what the cleanups added to LOG."
  (let ((value (block outer
                 (catch 'tag
                   (unwind-protect
                        (mapc (lambda (x)
                                (case x
                                  (0 (return-from outer (list ':outer i)))
                                  (1 (throw 'tag (list ':thrown i)))
                                  (2 (push (block inner
                                             (mapc (lambda (y) (return-from inner y)) '(:inner)))
                                           log))))
                              (list 3 (mod i 4)))
                     (push (unwind-protect ':cleanup (push ':nested log)) log))))))
    (list (if (eql (mod i 4) 3) (length value) value) log)))

(deftest exits-and-cleanups-in-native-code
  (dotimes (i 3000)
    (check (equal (%exits-and-cleanups i '())
                  (case (mod i 4)
                    (0 (list (list ':outer i) '(:cleanup :nested)))
                    (1 (list (list ':thrown i) '(:cleanup :nested)))
                    (2 '((3 2) (:cleanup :nested :inner)))
                    (t '(2 (:cleanup :nested)))))))
  ;; An exit point is of no use after its block, also when it ends natively.
  (let ((escape nil))
    (flet ((leave-one ()
             (block nil
               (setq escape (lambda () (return ':late)))
               ':done)))
      (dotimes (i 1000)
        (check (eq (leave-one) ':done))))
    (check (eq ':invalid (handler-case (funcall escape)
                           (error () ':invalid)))))
  ;; Handlers find their restarts and values through native frames.
  (dotimes (i 1000)
    (check (equal (list i ':used)
                  (handler-bind ((simple-error (lambda (condition)
                                                 (declare (ignore condition))
                                                 (use-value ':used))))
                    (list i (restart-case (error "Error ~D." i)
                              (use-value (value) value))))))))

(defun %scan (step count)
  "Call STEP until it leaves this function, which has no other way out."
  (let ((sum 0))
    (loop
      (incf sum count)
      (funcall step sum)
      (dotimes (i 3)
        (decf sum)))))

(deftest functions-left-by-an-exit-in-native-code
  (dotimes (i 2000)
    (check (eql 13 (block nil
                     (%scan (lambda (sum) (when (> sum 12) (return sum))) 5))))
    (check (eql 13 (catch 'found
                     (%scan (lambda (sum) (when (> sum 12) (throw 'found sum))) 5))))
    (check (eq ':stopped (handler-case (%scan (lambda (sum) (when (> sum 12) (error "Stop."))) 5)
                           (error () ':stopped))))))

(defun %call-below (n function)
  "Call FUNCTION under N frames that each wait for the next."
  (if (eql n 0)
      (funcall function)
      (let ((value (%call-below (- n 1) function)))
        (if value value n))))

(defun %exit-from-below (n *a*)
  "Leave N frames in several ways, and return what each brought."
  (let ((count 0)
        (log '()))
    (push (multiple-value-list (block nil (%call-below n (lambda () (return (values n *a* 'c)))))) log)
    (push (multiple-value-list (block nil (%call-below n (lambda () (return (values)))))) log)
    (push (block nil (%call-below n (lambda () (let ((*a* (list *a* n))) (return *a*))))) log)
    (push *a* log)
    (tagbody
      again
      (%call-below n (lambda () (when (< (incf count) 4) (go again)))))
    (push count log)
    (push (block outer
            (block inner
              (%call-below n (lambda ()
                               (if (oddp n) (return-from outer 'outer) (return-from inner 'inner)))))
            'past-inner)
          log)
    (push (block nil
            (%call-below n (lambda ()
                             (unwind-protect (%call-below n (lambda () (return count)))
                               (setq count (+ count n))))))
          log)
    (push count log)
    (push (catch 'tag (%call-below n (lambda () (throw 'tag (- n))))) log)
    (push (handler-case (%call-below n (lambda () (error 'program-error)))
            (program-error () 'handled))
          log)
    (nreverse log)))

(defun %dead-exit ()
  "Return a function whose exit no longer has a place to go."
  (block nil (%call-below 1 (lambda () (lambda () (return 1))))))

(deftest exits-over-many-frames-in-native-code
  (labels ((run (n)
             (equal (%exit-from-below n 'a)
                    `((,n a c) () (a ,n) a 4 ,(if (oddp n) 'outer 'past-inner) 4 ,(+ 4 n) ,(- n) handled)))
           (run-often (times)
             (dotimes (i times t)
               (unless (run (mod i 40))
                 (return nil)))))
    (check (run-often 600))
    ;; Deeper than the native code remembers its callers.
    (dolist (n '(15 16 17 63 64 65 127 128 129 255 256 257 1000))
      (check (run n)))
    (let ((threads '()))
      (require "miser-thread")
      (dotimes (i 4)
        (push (funcall (find-symbol "MAKE-THREAD" "MISER-THREAD") (lambda () (run-often 300)))
              threads))
      (dolist (thread threads)
        (check (funcall (find-symbol "JOIN-THREAD" "MISER-THREAD") thread))))
    (dotimes (i 300)
      (check (eq (handler-case (funcall (%dead-exit))
                   (control-error () 'dead))
                 'dead)))))

(deftest global-call-redefinition
  (let ((old #'%entry-target))
    (unwind-protect
         (progn
           (check (equal '(5 4) (%entry-caller 4)))
           ;; Both the global and the indirect target can change after
           ;; a loop has inlined calls to CDR.
           (let ((list (make-list 2400)))
             (setf (symbol-function '%entry-target) #'cdr)
             (check (= 1200 (%walk-entries list #'cdr)))
             (check (= 800 (%walk-entries list #'cddr)))
             (setf (symbol-function '%entry-target) #'cddr)
             (check (= 600 (%walk-entries list #'cddr))))
           (setf (symbol-function '%entry-target) (lambda (x &optional (y 5)) (+ x y)))
           (check (equal '(9) (%entry-caller 4)))
           (let ((n 7))
             (setf (symbol-function '%entry-target) (lambda (x) (values x n)))
             (incf n)
             (check (equal '(4 8) (%entry-caller 4))))
           (setf (symbol-function '%entry-target) (lambda (x y) (+ x y)))
           (check (handler-case (progn (%entry-caller 1) nil) (program-error () t)))
           (fmakunbound '%entry-target)
           (check (handler-case (progn (%entry-caller 1) nil)
                    (undefined-function (e) (eq '%entry-target (cell-error-name e))))))
      (setf (symbol-function '%entry-target) old)))
  (check (equal '(3 2) (%entry-caller 2))))

(defun %entry-target-now (n)
  "Return the last of N readings of the function %ENTRY-TARGET."
  (let ((function nil))
    (dotimes (i n function)
      (setq function #'%entry-target))))

(defun %setf-entry-target-now (n)
  "As %ENTRY-TARGET-NOW, of the function (SETF %ENTRY-TARGET)."
  (let ((function nil))
    (dotimes (i n function)
      (setq function #'(setf %entry-target)))))

(deftest function-names-in-native-code
  (let ((old #'%entry-target)
        (closure (let ((n 7)) (lambda (x) (incf n x)))))
    (flet ((undefined-name (reader)
             (handler-case (progn (funcall reader 4000) nil)
               (undefined-function (e) (cell-error-name e)))))
      (unwind-protect
           (dolist (reader (list #'%entry-target-now #'%setf-entry-target-now))
             (let ((name (if (eq reader #'%entry-target-now) '%entry-target '(setf %entry-target))))
               (dolist (function (list #'cdr closure #'print-object))
                 (setf (fdefinition name) function)
                 (check (eq function (funcall reader 4000))))
               (fmakunbound name)
               (check (equal name (undefined-name reader)))
               (setf (fdefinition name) closure)
               (check (eq closure (funcall reader 4000)))))
        (fmakunbound '(setf %entry-target))
        (setf (symbol-function '%entry-target) old)))))

;; Native code calls these with more arguments than they have positional
;; parameters, or fewer.
(defun %rest-only (&rest r) r)

(defun %rest-after (a &optional (b ':b) &rest r) (list a b r))

(defun %some-keys (a &key b (c (list a) c-p) ((:other d) 4)) (list a b c c-p d))

(defun %open-keys (&key b &allow-other-keys) b)

(defun %rest-and-keys (a &optional b &rest r &key c d) (list a b r c d))

(defun %tail-into-keys (n) (if (zerop n) (%some-keys n :other 5 :b 6) (%tail-into-keys (1- n))))

(defun %tail-into-rest (a b c) (%rest-after c b a a b c))

(defun %rest-and-key-calls (x)
  (list (%rest-only) (%rest-only x) (%rest-only 1 x 3 4 5 6 7 8 9)
        (%rest-after x) (%rest-after x 2) (%rest-after x 2 3) (%rest-after x 2 3 4)
        (%some-keys x) (%some-keys x :c nil) (%some-keys x :b 1 :other 2 :c 3)
        (%some-keys x :b 1 :b 2) (%some-keys x :none 1 :allow-other-keys t :b 2)
        (%open-keys) (%open-keys :z 1 :b x :y 2)
        (%rest-and-keys x) (%rest-and-keys x 1 :d 2) (%rest-and-keys x 1 :d 2 :c x)
        (%tail-into-keys 2) (%tail-into-rest 1 2 x)))

(defun %wrong-calls (x)
  (list (handler-case (%some-keys x :none 1) (program-error () ':unknown))
        (handler-case (%some-keys x :b) (program-error () ':odd))
        (handler-case (%some-keys x :b 1 :none 2 :allow-other-keys nil) (program-error () ':unknown))
        (handler-case (locally (declare (notinline %rest-after)) (funcall '%rest-after))
          (program-error () ':few))))

(deftest rest-and-key-arguments-in-native-code
  (dotimes (i 3000)
    (let ((calls (%rest-and-key-calls ':x)))
      (when (or (< i 3) (> i 2990))
        (check (equal calls
                      '(() (:x) (1 :x 3 4 5 6 7 8 9)
                        (:x :b ()) (:x 2 ()) (:x 2 (3)) (:x 2 (3 4))
                        (:x nil (:x) nil 4) (:x nil nil t 4) (:x 1 3 t 2)
                        (:x 1 (:x) nil 4) (:x 2 (:x) nil 4)
                        nil :x
                        (:x nil () nil nil) (:x 1 (:d 2) nil 2) (:x 1 (:d 2 :c :x) :x 2)
                        (0 6 (0) nil 5) (:x 2 (1 1 2 :x)))))
        (check (equal '(:unknown :odd :unknown :few) (%wrong-calls ':x))))))
  ;; Each call has a list of its own, which may be kept and changed.
  (let ((lists (loop :for i :below 5000 :collect (%rest-only i (list i)))))
    (setf (first (%rest-only 1 2)) ':changed)
    (check (loop :for l :in lists :for i :from 0 :always (equal l (list i (list i)))))))

(defun %dx-sum (start &optional (step 1) &rest numbers)
  (declare (dynamic-extent numbers) (optimize (safety 0)))
  (let ((sum (* start step)))
    (dolist (n numbers sum) (incf sum n))))

(defun %dx-sums (i &rest mine)
  (declare (dynamic-extent mine) (optimize (safety 0)))
  ;; The calls must leave this list, on the same stack, as it is.
  (let ((sums (+ (%dx-sum i) (%dx-sum i 2) (%dx-sum i 2 3 4) (%dx-sum 1 1 i i i i i i))))
    (dolist (n mine sums) (incf sums n))))

(deftest dynamic-extent-rest-in-native-code
  (check (loop :for i :below 20000
               :always (= (%dx-sums i i 1 i) (+ (* 13 i) 9)))))

(defun %push-numbers (n list)
  (dotimes (i n) (push i list))
  (identity list))

(deftest tail-call-after-a-loop
  ;; The JIT replaces the call with a move, and must then return.
  (check (= 1000 (length (%push-numbers 1000 '())))))

(defun %fresh-cells (n)
  (labels ((collect (i closures)
             (cond ((zerop i) closures)
                   (t (collect (- i 1) (cons (lambda () (setq i (* i 10))) closures))))))
    (collect n '())))

(defun %sum-plus-1000 (n)
  (+ 1000 (labels ((sum (i total)
                     (cond ((zerop i) total)
                           (t (sum (- i 1) (+ total i))))))
            (sum n 0))))

(defun %first-even (list)
  (block found
    (labels ((scan (tail)
               (cond ((null tail) nil)
                     ((evenp (car tail)) (return-from found (car tail)))
                     (t (scan (cdr tail))))))
      (scan list))))

(defun %local-setf (list)
  (flet (((setf %local-car) (value cell)
           (rplaca cell (* value 10)))
         ((setf %local-cadr) (value cell)
           (rplaca (cdr cell) value)))
    (setf (%local-car list) 4)
    (funcall #'(setf %local-cadr) 5 list)
    list))

(deftest local-functions
  (check (equal (mapcar 'funcall (%fresh-cells 3)) '(10 20 30)))
  (check (= (%sum-plus-1000 100000) 5000051000))
  (check (eql (%first-even '(1 3 4 5)) 4))
  (check (equal (%local-setf (list 1 2)) '(40 5))))

;;; Local functions outside tail position whose only calls are tail calls,
;;; through a RETURN-FROM to a block in tail position.

(defun %count-down-through-block (x)
  (block b
    (list (labels ((f (y) (if (plusp y) (f (1- y)) y)))
            (return-from b (f x))))))

(defun %count-down-unless-small (x)
  (block b
    (list (labels ((f (y) (if (plusp y) (f (1- y)) y)))
            (if (> x 10) (return-from b (f x)) ':small))
          ':after)))

(defun %values-through-block (x)
  (block b
    (multiple-value-list (flet ((f (y) (values y (* y 2))))
                           (return-from b (f x))))))

(deftest local-functions-left-through-return-from
  (check (eql (%count-down-through-block 1000000) 0))
  (check (equal (%count-down-unless-small 3) '(:small :after)))
  (check (eql (%count-down-unless-small 30) 0))
  (check (equal (multiple-value-list (%values-through-block 3)) '(3 6)))
  (check (eql (funcall (compile nil '(lambda (x)
                                      (block b
                                        (list (labels ((f (y) (if (plusp y) (f (1- y)) y)))
                                                (return-from b (f x)))))))
                       3)
              0)))

(defun %documented (x)
  "Return X."
  x)

(deftest debug-info
  (destructuring-bind (name file position lambda-list documentation)
      (miser-internal/compiler/load:function-debug-info #'%documented)
    (check (eq name '%documented))
    (check (equal file "tests/lisp/compiler.lisp"))
    (check (integerp position))
    (check (equal lambda-list '(x)))
    (check (equal documentation "Return X.")))
  (check (equal (fifth (miser-internal/compiler/load:function-debug-info
                        (compile nil '(lambda (y) "Return Y." y))))
                "Return Y.")))

(defvar *%documented* nil
  "A documented variable.")

(defmacro %documented-macro ((var form) &body body &environment env)
  "Evaluate BODY with VAR bound to the value of FORM."
  (declare (ignore env))
  `(let ((,var ,form)) ,@body))

(defgeneric %documented-generic (object &optional stream)
  (:documentation "Return OBJECT."))

(deftest function-lambda-lists
  (let ((x 7))
    (flet ((read-x () x))
      (check (nth-value 1 (function-lambda-expression #'read-x)))))
  (check (equal (multiple-value-list (miser-ext:function-lambda-list '%documented)) '((x) t)))
  (check (equal (miser-ext:function-lambda-list #'%documented) '(x)))
  (check (equal (miser-ext:function-lambda-list '%documented-macro)
                '((var form) &body body &environment env)))
  (check (equal (miser-ext:function-lambda-list '%documented-generic) '(object &optional stream)))
  (check (equal (miser-ext:function-lambda-list (compile nil '(lambda (y &key z) (list y z))))
                '(y &key z)))
  (dolist (signature '((let bindings &body body)
                       (let* bindings &body body)
                       (if test then &optional else)
                       (progn &rest forms)))
    (multiple-value-bind (lambda-list known) (miser-ext:function-lambda-list (car signature))
      (check known)
      (check (equal (mapcar 'symbol-name lambda-list) (mapcar 'symbol-name (cdr signature))))))
  (check (equal (multiple-value-list (miser-ext:function-lambda-list (make-symbol "LET")))
                '(nil nil))))

(defun %source-head (file position)
  "Read the form at byte offset POSITION in FILE, asserting POSITION sits on
its opening parenthesis, and return its first two elements."
  (with-open-file (stream file)
    (file-position stream position)
    (unless (eql (peek-char nil stream nil) #\()
      (return-from %source-head (peek-char nil stream nil)))
    (let ((*package* (find-package '#:miser-internal/tests/lisp/compiler)))
      (subseq (read stream) 0 2))))

(deftest definition-sources
  (multiple-value-bind (file position) (miser-ext:definition-source '%documented)
    (check (equal file "tests/lisp/compiler.lisp"))
    (check (equal (%source-head file position) '(defun %documented))))
  (check (equal (miser-ext:definition-source '%documented-macro) "tests/lisp/compiler.lisp"))
  (check (equal (miser-ext:definition-source '%documented-macro ':macro) "tests/lisp/compiler.lisp"))
  (check (null (miser-ext:definition-source '%documented-macro ':function)))
  (check (equal (miser-ext:definition-source 'car) "src/kernel/lists.lisp"))
  (check (equal (multiple-value-list (miser-ext:definition-source (compile nil '(lambda (y) y))))
                '(nil nil)))
  (multiple-value-bind (file position) (miser-ext:definition-source '%documented-generic)
    (check (equal file "tests/lisp/compiler.lisp"))
    (check (equal (%source-head file position) '(defgeneric %documented-generic))))
  (check (equal (multiple-value-list (miser-ext:definition-source #'%documented-generic))
                (multiple-value-list (miser-ext:definition-source '%documented-generic ':generic-function))))
  (check (null (miser-ext:definition-source '%documented-generic ':function)))
  (multiple-value-bind (file position) (miser-ext:definition-source '*%documented* ':variable)
    (check (equal file "tests/lisp/compiler.lisp"))
    (check (equal (%source-head file position) '(defvar *%documented*))))
  (check (null (miser-ext:definition-source '*%documented* ':constant)))
  (multiple-value-bind (file position) (miser-ext:definition-source '%point ':structure)
    (check (equal file "tests/lisp/compiler.lisp"))
    (check (equal (%source-head file position) '(defstruct (%point (:constructor %make-point)))))
    (check (equal (multiple-value-list (miser-ext:definition-source (find-class '%point)))
                  (list file position)))
    (check (null (miser-ext:definition-source '%point ':class)))
    (dolist (name '(%make-point %point-p copy-%point %point-x (setf %point-x)))
      (check (equal (multiple-value-list (miser-ext:definition-source name))
                    (list file position)))))
  (multiple-value-bind (file position)
      (miser-ext:definition-source (find-package '#:miser-internal/tests/lisp/compiler))
    (check (equal file "tests/lisp/compiler.lisp"))
    (let ((head (%source-head file position)))
      (check (eq (first head) 'defpackage))
      (check (string= (string (second head)) "MISER-INTERNAL/TESTS/LISP/COMPILER"))))
  ;; Hand-installed kernel SETF expanders point to their registrations, not helpers.
  (dolist (name '(svref first fifth ldb))
    (multiple-value-bind (file position) (miser-ext:definition-source name ':setf-expander)
      (check (equal file "src/kernel/setf.lisp"))
      (with-open-file (stream file)
        (file-position stream position)
        (let ((*package* (find-package '#:miser-internal/kernel/setf)))
          (check (not (eq (first (read stream)) 'defun)))))))
  (check (handler-case (progn (miser-ext:definition-source 'car ':no-such-kind) nil)
           (type-error () t))))

(deftest definition-sources-compile-and-load
  (let* ((source (merge-pathnames "sources-sample.lisp" *directory*))
         (debug0 (merge-pathnames "sources-debug0.lisp" *directory*))
         (pkg-name "MISER-TEST-SOURCES-PKG"))
    (ensure-directories-exist *directory*)
    (with-open-file (out source :direction ':output :if-exists ':supersede)
      (write-string ";; File header comment
(defpackage #:miser-test-sources-pkg (:use #:cl))
(in-package #:miser-test-sources-pkg)

;; Unbound defvar
(defvar *unbound-var*)
;; Bound defvar
(defvar *sample-count* 0)
(defparameter *sample-param* 1)
(defconstant +sample-const+ 2)
(miser-ext:defglobal *sample-global* 3)
(define-symbol-macro sample-sym-macro 4)

#| Block comment before class |#
(defclass sample-item ()
  ((label :reader sample-item-label :accessor sample-item-title)))

;; Comment before structure
(defstruct sample-record value)
(defstruct (sample-list-rec (:type list)) item)

;; Comment before condition
(define-condition sample-error (error)
  ((code :reader sample-error-code)))

;; Comment before derived type
(deftype sample-int () 'integer)

;; Comment before generic function
(defgeneric sample-value (item))
(defgeneric (setf sample-value) (new item))

;; Direct method
(defmethod sample-value ((item sample-item))
  (sample-item-label item))

;; Contextual method with qualifier
(defmethod sample-value :around ((item sample-item))
  (call-next-method))

;; Setf generic method
(defmethod (setf sample-value) (new (item sample-item))
  new)

;; Preceding comment before defun
#+miser
(defun sample-function () 42)

(defun (setf sample-function) (v) v)
(defmacro sample-macro (x) x)
(define-compiler-macro sample-function (&whole form) form)
(defsetf sample-short set-sample-short)
(defsetf sample-long (x) (v) `(list ,x ,v))
(define-setf-expander sample-exp (x) (values nil nil nil x x))
(define-method-combination sample-short-mc :operator +)
(define-method-combination sample-long-mc ()
  ((primary ()))
  `(progn (call-method ,(first primary))))

(progn
  ;; First inside progn
  (defun progn-first () 1)
  ;; Second inside progn
  (defvar *progn-second* 2))
" out))
    (labels ((sym (name) (find-symbol name pkg-name))
             (form-at (file position)
               (with-open-file (in file)
                 (file-position in position)
                 (check (eql (peek-char nil in nil) #\())
                 (let ((*package* (find-package pkg-name)))
                   (read in))))
             (check-source (object kind expected-op expected-name &optional expected-file)
               (multiple-value-bind (file position)
                   (if kind
                       (miser-ext:definition-source object kind)
                       (miser-ext:definition-source object))
                 (check (stringp file))
                 (when expected-file
                   (check (equal (truename file) (truename expected-file))))
                 (check (integerp position))
                 (let ((form (form-at file position)))
                   (check (eq (first form) expected-op))
                   (when expected-name
                     (cond ((stringp expected-name)
                            (check (string= (string (second form)) expected-name)))
                           (t (check (equal (second form) expected-name))))))))
             (verify-all ()
               (check-source pkg-name ':package 'defpackage pkg-name source)
               (check-source (find-package pkg-name) nil 'defpackage pkg-name source)
               (check-source (sym "*UNBOUND-VAR*") ':variable 'defvar (sym "*UNBOUND-VAR*") source)
               (check-source (sym "*SAMPLE-COUNT*") ':variable 'defvar (sym "*SAMPLE-COUNT*") source)
               (check-source (sym "*SAMPLE-PARAM*") ':variable 'defparameter (sym "*SAMPLE-PARAM*") source)
               (check-source (sym "+SAMPLE-CONST+") ':constant 'defconstant (sym "+SAMPLE-CONST+") source)
               (check-source (sym "*SAMPLE-GLOBAL*") ':variable 'miser-ext:defglobal (sym "*SAMPLE-GLOBAL*") source)
               (check-source (sym "SAMPLE-SYM-MACRO") ':symbol-macro 'define-symbol-macro (sym "SAMPLE-SYM-MACRO") source)
               (check-source (sym "SAMPLE-ITEM") ':class 'defclass (sym "SAMPLE-ITEM") source)
               (check-source (find-class (sym "SAMPLE-ITEM")) nil 'defclass (sym "SAMPLE-ITEM") source)
               (check-source (sym "SAMPLE-RECORD") ':structure 'defstruct (sym "SAMPLE-RECORD") source)
               (check-source (find-class (sym "SAMPLE-RECORD")) nil 'defstruct (sym "SAMPLE-RECORD") source)
               (check (null (miser-ext:definition-source (sym "SAMPLE-RECORD") ':class)))
               (dolist (fn (list (sym "MAKE-SAMPLE-RECORD") (sym "SAMPLE-RECORD-P")
                                 (sym "COPY-SAMPLE-RECORD") (sym "SAMPLE-RECORD-VALUE")
                                 (list 'setf (sym "SAMPLE-RECORD-VALUE"))))
                 (check-source fn ':function 'defstruct (sym "SAMPLE-RECORD") source)
                 (check-source (fdefinition fn) nil 'defstruct (sym "SAMPLE-RECORD") source))
               ;; Compiling an already-defined generated accessor preserves its provenance.
               (compile (sym "SAMPLE-RECORD-VALUE"))
               (check-source (sym "SAMPLE-RECORD-VALUE") ':function 'defstruct (sym "SAMPLE-RECORD") source)
               (check-source (fdefinition (sym "SAMPLE-RECORD-VALUE")) nil 'defstruct (sym "SAMPLE-RECORD") source)
               (check-source (sym "SAMPLE-LIST-REC") ':structure 'defstruct nil source)
               (check-source (sym "SAMPLE-ERROR") ':condition 'define-condition (sym "SAMPLE-ERROR") source)
               (check-source (find-class (sym "SAMPLE-ERROR")) nil 'define-condition (sym "SAMPLE-ERROR") source)
               (check (null (miser-ext:definition-source (sym "SAMPLE-ERROR") ':class)))
               (check-source (sym "SAMPLE-INT") ':type 'deftype (sym "SAMPLE-INT") source)
               (check-source (sym "SAMPLE-VALUE") ':generic-function 'defgeneric (sym "SAMPLE-VALUE") source)
               (check-source (fdefinition (sym "SAMPLE-VALUE")) nil 'defgeneric (sym "SAMPLE-VALUE") source)
               (check-source (list 'setf (sym "SAMPLE-VALUE")) ':generic-function
                             'defgeneric (list 'setf (sym "SAMPLE-VALUE")) source)
               (let ((methods (miser-mop:generic-function-methods (fdefinition (sym "SAMPLE-VALUE")))))
                 (check (= (length methods) 2))
                 (dolist (method methods)
                   (check-source method nil 'defmethod (sym "SAMPLE-VALUE") source)))
               (let ((accessors (miser-mop:generic-function-methods
                                 (fdefinition (sym "SAMPLE-ITEM-LABEL")))))
                 (check (= (length accessors) 1))
                 (check-source (first accessors) nil 'defclass (sym "SAMPLE-ITEM") source))
               (check-source (sym "SAMPLE-FUNCTION") ':function 'defun (sym "SAMPLE-FUNCTION") source)
               (check-source (list 'setf (sym "SAMPLE-FUNCTION")) ':function
                             'defun (list 'setf (sym "SAMPLE-FUNCTION")) source)
               (check-source (sym "SAMPLE-MACRO") ':macro 'defmacro (sym "SAMPLE-MACRO") source)
               (check-source (sym "SAMPLE-FUNCTION") ':compiler-macro
                             'define-compiler-macro (sym "SAMPLE-FUNCTION") source)
               (check-source (sym "SAMPLE-SHORT") ':setf-expander 'defsetf (sym "SAMPLE-SHORT") source)
               (check-source (sym "SAMPLE-LONG") ':setf-expander 'defsetf (sym "SAMPLE-LONG") source)
               (check-source (sym "SAMPLE-EXP") ':setf-expander 'define-setf-expander (sym "SAMPLE-EXP") source)
               (check-source (sym "SAMPLE-SHORT-MC") ':method-combination
                             'define-method-combination (sym "SAMPLE-SHORT-MC") source)
               (check-source (sym "SAMPLE-LONG-MC") ':method-combination
                             'define-method-combination (sym "SAMPLE-LONG-MC") source)
               (check-source (sym "PROGN-FIRST") ':function 'defun (sym "PROGN-FIRST") source)
               (check-source (sym "*PROGN-SECOND*") ':variable 'defvar (sym "*PROGN-SECOND*") source)))
      (unwind-protect
           (progn
             ;; 1. Source LOAD (never compiled to tape).
             (load source)
             (verify-all)
             ;; Clean up package so compiled tape starts fresh.
             (delete-package (find-package pkg-name))
             ;; 2. COMPILE-FILE + LOAD of tape.
             (let ((compiled (compile-file source :verbose nil)))
               (load compiled))
             (verify-all)
             ;; 3. Redefinition (via EVAL / REPL), object identity, coexistence, and removal.
             (let ((accessor (sym "SAMPLE-RECORD-VALUE"))
                   (gf-name (sym "SAMPLE-VALUE"))
                   (gf2-name (list 'setf (sym "SAMPLE-VALUE")))
                   (cls-name (sym "SAMPLE-ITEM"))
                   (sub-name (intern "SAMPLE-SUB" pkg-name))
                   (both-name (intern "SAMPLE-BOTH" pkg-name)))
               ;; Replacing a GF's fdefinition follows the object, not the name.
               (let ((gf2 (fdefinition gf2-name))
                     (gf2-source (multiple-value-list (miser-ext:definition-source gf2-name))))
                 (setf (fdefinition gf-name) gf2)
                 (check (equal (multiple-value-list (miser-ext:definition-source gf-name)) gf2-source))
                 (check (equal (multiple-value-list (miser-ext:definition-source gf2)) gf2-source)))
               ;; Removing a class and creating a forward reference must not resurrect its source.
               (setf (find-class cls-name) nil)
               (eval `(defclass ,sub-name (,cls-name) ()))
               (check (null (miser-ext:definition-source cls-name ':class)))
               (check (null (miser-ext:definition-source (find-class cls-name))))
               ;; A :TYPE LIST structure coexists with a class of the same name.
               (eval `(defclass ,both-name () ()))
               (let ((both-file (merge-pathnames "sources-both.lisp" *directory*)))
                 (with-open-file (out both-file :direction ':output :if-exists ':supersede)
                   (write-string "(in-package #:miser-test-sources-pkg)
(defclass sample-both () ())
(defstruct (sample-both (:type list)) x)
" out))
                 (load both-file)
                 (check-source both-name ':class 'defclass both-name both-file)
                 (check-source both-name ':structure 'defstruct nil both-file))
               ;; REPL redefinitions clear obsolete file locations.
               (eval `(defparameter ,(sym "*SAMPLE-PARAM*") 99))
               (check (null (miser-ext:definition-source (sym "*SAMPLE-PARAM*") ':variable)))
               (eval `(defconstant ,(sym "+SAMPLE-CONST+") 2))
               (check (null (miser-ext:definition-source (sym "+SAMPLE-CONST+") ':constant)))
               (eval `(define-symbol-macro ,(sym "SAMPLE-SYM-MACRO") 4))
               (check (null (miser-ext:definition-source (sym "SAMPLE-SYM-MACRO") ':symbol-macro)))
               (eval `(defclass ,both-name () ()))
               (check (null (miser-ext:definition-source both-name ':class)))
               (check-source both-name ':structure 'defstruct nil)
               (let ((*package* (find-package pkg-name)))
                 (eval `(defstruct ,(sym "SAMPLE-RECORD") ,(sym "VALUE"))))
               (check (null (miser-ext:definition-source (sym "SAMPLE-RECORD") ':structure)))
               (check (null (miser-ext:definition-source accessor)))
               (check (null (miser-ext:definition-source (fdefinition accessor))))
               (eval `(define-condition ,(sym "SAMPLE-ERROR") (error) ()))
               (check (null (miser-ext:definition-source (sym "SAMPLE-ERROR") ':condition)))
               (eval `(defgeneric ,gf2-name (new item)))
               (check (null (miser-ext:definition-source gf2-name ':generic-function)))
               (eval `(defsetf ,(sym "SAMPLE-SHORT") ,(sym "SET-SAMPLE-SHORT")))
               (check (null (miser-ext:definition-source (sym "SAMPLE-SHORT") ':setf-expander)))
               (eval `(define-method-combination ,(sym "SAMPLE-SHORT-MC") :operator +))
               (check (null (miser-ext:definition-source (sym "SAMPLE-SHORT-MC") ':method-combination)))
               (eval `(defpackage ,pkg-name (:use #:cl)))
               (check (null (miser-ext:definition-source pkg-name ':package)))
               (eval `(defun ,accessor (x) x))
               (check (null (miser-ext:definition-source accessor)))
               (eval `(defun ,gf-name (x) x))
               (check (null (miser-ext:definition-source gf-name ':generic-function)))
               (fmakunbound gf-name)
               (check (null (miser-ext:definition-source gf-name ':function))))
             ;; 4. Under default T, even DEBUG 0 records sources while omitting lambda lists
             ;; and docstrings; under '(DEBUG 1), global and lexical DEBUG 0 suppress/clear
             ;; source recording and lexical DEBUG 1 restores it.
             (with-open-file (out debug0 :direction ':output :if-exists ':supersede)
               (write-string "(in-package #:miser-test-sources-pkg)
(locally (declare (optimize (debug 0)))
  (defvar *lex-debug0-var* 0)
  (defclass lex-debug0-class () ())
  (defgeneric lex-debug0-gf (x))
  (defstruct lex-debug0-struct slot)
  (defsetf lex-debug0-short set-lex-debug0-short))
(declaim (optimize (debug 0)))
(defvar *debug0-var* 0)
(defclass debug0-class () ())
(defgeneric debug0-gf (x))
(defstruct debug0-struct slot)
(defsetf debug0-short set-debug0-short)
(defun debug0-fn (x y) \"No docstring at debug 0.\" (+ x y))
(locally (declare (optimize (debug 1)))
  (defvar *lex-debug1-var* 1)
  (defclass lex-debug1-class () ()))
" out))
             ;; Default *SOURCE-TRACKING-POLICY* = T records even under DEBUG 0,
             ;; without forging a lambda list or docstring on DEBUG0-FN.
             (load debug0)
             (check-source (sym "*DEBUG0-VAR*") ':variable 'defvar (sym "*DEBUG0-VAR*") debug0)
             (check-source (sym "DEBUG0-FN") ':function 'defun (sym "DEBUG0-FN") debug0)
             (check (equal (multiple-value-list (miser-ext:function-lambda-list (sym "DEBUG0-FN")))
                           '(nil nil)))
             (check (null (documentation (sym "DEBUG0-FN") 'function)))
             ;; Under '(DEBUG 1), DEBUG 0 suppresses and clears prior sources.
             (let ((miser-ext:*source-tracking-policy* '(debug 1)))
               (load debug0))
             (check (null (miser-ext:definition-source (sym "*LEX-DEBUG0-VAR*") ':variable)))
             (check (null (miser-ext:definition-source (sym "LEX-DEBUG0-CLASS") ':class)))
             (check (null (miser-ext:definition-source (sym "LEX-DEBUG0-GF") ':generic-function)))
             (check (null (miser-ext:definition-source (sym "LEX-DEBUG0-STRUCT") ':structure)))
             (check (null (miser-ext:definition-source (sym "LEX-DEBUG0-STRUCT-SLOT"))))
             (check (null (miser-ext:definition-source (sym "LEX-DEBUG0-SHORT") ':setf-expander)))
             (check (null (miser-ext:definition-source (sym "*DEBUG0-VAR*") ':variable)))
             (check (null (miser-ext:definition-source (sym "DEBUG0-CLASS") ':class)))
             (check (null (miser-ext:definition-source (sym "DEBUG0-GF") ':generic-function)))
             (check (null (miser-ext:definition-source (sym "DEBUG0-STRUCT") ':structure)))
             (check (null (miser-ext:definition-source (sym "DEBUG0-STRUCT-SLOT"))))
             (check (null (miser-ext:definition-source (sym "DEBUG0-SHORT") ':setf-expander)))
             (check (null (miser-ext:definition-source (sym "DEBUG0-FN") ':function)))
             (check-source (sym "*LEX-DEBUG1-VAR*") ':variable 'defvar (sym "*LEX-DEBUG1-VAR*") debug0)
             (check-source (sym "LEX-DEBUG1-CLASS") ':class 'defclass (sym "LEX-DEBUG1-CLASS") debug0)
             ;; 5. Compile-time-only COMPILE-FILE updates compile-time definitions' sources too.
             (let ((ct-file (merge-pathnames "sources-compile-time.lisp" *directory*)))
               (with-open-file (out ct-file :direction ':output :if-exists ':supersede)
                 (write-string "(in-package #:miser-test-sources-pkg)
(defconstant +ct-const+ 7)
(define-symbol-macro ct-sym-macro 8)
(defsetf ct-short set-ct-short)
" out))
               (compile-file ct-file :verbose nil)
               (check-source (sym "+CT-CONST+") ':constant 'defconstant (sym "+CT-CONST+") ct-file)
               (check-source (sym "CT-SYM-MACRO") ':symbol-macro 'define-symbol-macro (sym "CT-SYM-MACRO") ct-file)
               (check-source (sym "CT-SHORT") ':setf-expander 'defsetf (sym "CT-SHORT") ct-file))
             ;; 6. Custom whitespace reader macro and top-level symbol macro after comment.
             (let ((reader-file (merge-pathnames "sources-reader.lisp" *directory*)))
               (with-open-file (out reader-file :direction ':output :if-exists ':supersede)
                 (write-string (format nil "(in-package #:miser-test-sources-pkg)~%~
(defvar *tab-hits* 0)~%~
(eval-when (:compile-toplevel :load-toplevel :execute)~%~
  (setq *readtable* (copy-readtable))~%~
  (set-macro-character #\\Tab (lambda (s c) (declare (ignore s c)) (incf *tab-hits*) (values))))~%~
~C(defun after-tab () *tab-hits*)~%~
(define-symbol-macro expand-to-var (defvar *from-sym-macro* 11))~%~
;; comment before symbol macro~%~
expand-to-var~%" #\Tab) out))
               (load reader-file)
               (check (= (symbol-value (sym "*TAB-HITS*")) 1))
               (check-source (sym "AFTER-TAB") ':function 'defun (sym "AFTER-TAB") reader-file)
               (multiple-value-bind (file pos)
                   (miser-ext:definition-source (sym "*FROM-SYM-MACRO*") ':variable)
                 (check (equal (truename file) (truename reader-file)))
                 (with-open-file (in reader-file)
                   (file-position in pos)
                   (let ((*package* (find-package pkg-name)))
                     (check (eq (read in) (sym "EXPAND-TO-VAR")))))))
               ;; UTF-16LE file positions point at the start of the opening parenthesis.
             (let ((utf16-file (merge-pathnames "sources-utf16.lisp" *directory*)))
               (with-open-file (out utf16-file :direction ':output :if-exists ':supersede
                                               :external-format ':utf-16le)
                 (write-string "(in-package #:miser-test-sources-pkg)
;; comment
(defun utf16-fn () 1)
" out))
               (load utf16-file :external-format ':utf-16le)
               (multiple-value-bind (file pos) (miser-ext:definition-source (sym "UTF16-FN"))
                 (check (equal (truename file) (truename utf16-file)))
                 (check (zerop (mod pos 2)))
                 (with-open-file (in utf16-file :external-format ':utf-16le)
                   (file-position in pos)
                   (check (eql (peek-char nil in nil) #\())
                   (let ((*package* (find-package pkg-name)))
                     (check (equal (subseq (read in) 0 2) (list 'defun (sym "UTF16-FN"))))))))
             ;; 8. Lookahead wrapper around standard '(' macro does not corrupt tracked reads.
             (let ((wrap-file (merge-pathnames "sources-wrap-paren.lisp" *directory*)))
               (with-open-file (out wrap-file :direction ':output :if-exists ':supersede)
                 (write-string "(in-package #:miser-test-sources-pkg)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *readtable* (copy-readtable))
  (let ((orig (get-macro-character #\\()))
    (set-macro-character #\\( (lambda (s c) (peek-char nil s nil) (funcall orig s c)))))
(defun after-wrapped-paren () 123)
" out))
               (load wrap-file)
               (check (= (funcall (sym "AFTER-WRAPPED-PAREN")) 123))
               (check-source (sym "AFTER-WRAPPED-PAREN") ':function 'defun
                             (sym "AFTER-WRAPPED-PAREN") wrap-file))
             ;; 8b. Multi-buffer UTF-8 file positions stay aligned across buffer fills.
             (let ((large-file (merge-pathnames "sources-large-utf8.lisp" *directory*))
                   (comment (concatenate 'string ";; "
                                         (make-string 60 :initial-element (code-char #x03BB))
                                         (string #\Newline))))
               (with-open-file (out large-file :direction ':output :if-exists ':supersede)
                 (write-line "(in-package #:miser-test-sources-pkg)" out)
                 (dotimes (i 60)
                   (write-string comment out))
                 (write-line "(defun after-utf8-buffers () 456)" out))
               (load large-file)
               (check (= (funcall (sym "AFTER-UTF8-BUFFERS")) 456))
               (check-source (sym "AFTER-UTF8-BUFFERS") ':function 'defun
                             (sym "AFTER-UTF8-BUFFERS") large-file))
             ;; 9. Typed structure copiers are distinct closures with independent sources.
             (let ((typed-file (merge-pathnames "sources-typed-copiers.lisp" *directory*)))
               (with-open-file (out typed-file :direction ':output :if-exists ':supersede)
                 (write-string "(in-package #:miser-test-sources-pkg)
(defstruct (list-a (:type list)) x)
(defstruct (list-b (:type list)) x)
(defstruct (vec-a (:type vector)) x)
(defstruct (vec-b (:type vector)) x)
" out))
               (load typed-file)
               (check (not (eq (fdefinition (sym "COPY-LIST-A")) (fdefinition (sym "COPY-LIST-B")))))
               (check (not (eq (fdefinition (sym "COPY-VEC-A")) (fdefinition (sym "COPY-VEC-B")))))
               (check (not (eql (nth-value 1 (miser-ext:definition-source (sym "COPY-LIST-A")))
                                (nth-value 1 (miser-ext:definition-source (sym "COPY-LIST-B"))))))
               (check (not (eql (nth-value 1 (miser-ext:definition-source (sym "COPY-VEC-A")))
                                (nth-value 1 (miser-ext:definition-source (sym "COPY-VEC-B")))))))
             ;; 10. Compile-time evaluation preserves lexical DEBUG policy.
             (let ((ct-debug-file (merge-pathnames "sources-ct-debug.lisp" *directory*)))
               (with-open-file (out ct-debug-file :direction ':output :if-exists ':supersede)
                 (write-string "(in-package #:miser-test-sources-pkg)
(locally (declare (optimize (debug 0)))
  (eval-when (:compile-toplevel)
    (defvar *ct-lex0-var* 1))
  (defconstant +ct-lex0-const+ 2))
(declaim (optimize (debug 0)))
(locally (declare (optimize (debug 1)))
  (eval-when (:compile-toplevel)
    (defvar *ct-lex1-var* 3))
  (defconstant +ct-lex1-const+ 4))
" out))
               (let ((miser-ext:*source-tracking-policy* '(debug 1)))
                 (compile-file ct-debug-file :verbose nil))
               (check (null (miser-ext:definition-source (sym "*CT-LEX0-VAR*") ':variable)))
               (check (null (miser-ext:definition-source (sym "+CT-LEX0-CONST+") ':constant)))
               (check-source (sym "*CT-LEX1-VAR*") ':variable 'defvar (sym "*CT-LEX1-VAR*") ct-debug-file)
               (check-source (sym "+CT-LEX1-CONST+") ':constant 'defconstant (sym "+CT-LEX1-CONST+") ct-debug-file))
             ;; 11. Structure/condition class objects and retained accessor methods keep their own identity.
             (let ((id-file (merge-pathnames "sources-identity.lisp" *directory*))
                   (redef-file (merge-pathnames "sources-redef.lisp" *directory*)))
               (with-open-file (out id-file :direction ':output :if-exists ':supersede)
                 (write-string "(in-package #:miser-test-sources-pkg)
(defstruct id-struct a)
(define-condition id-cond (error) ((c :reader id-cond-c)))
(defclass id-cls () ((s :reader id-cls-s)))
" out))
               (with-open-file (out redef-file :direction ':output :if-exists ':supersede)
                 (write-string "(in-package #:miser-test-sources-pkg)
(defclass id-cls () ())
" out))
               (load id-file)
               (let ((st-cls (find-class (sym "ID-STRUCT")))
                     (cn-cls (find-class (sym "ID-COND")))
                     (acc-method (first (miser-mop:generic-function-methods
                                         (fdefinition (sym "ID-CLS-S"))))))
                 ;; Documentation-only reinitialization preserves generated accessor locations.
                 (reinitialize-instance (find-class (sym "ID-CLS")) :documentation "doc")
                 (let ((reinit-acc (first (miser-mop:generic-function-methods
                                           (fdefinition (sym "ID-CLS-S"))))))
                   (check-source reinit-acc nil 'defclass (sym "ID-CLS") id-file))
                 (setf (find-class (sym "ID-STRUCT")) nil
                       (find-class (sym "ID-COND")) nil)
                 (check-source st-cls nil 'defstruct (sym "ID-STRUCT") id-file)
                 (check-source cn-cls nil 'define-condition (sym "ID-COND") id-file)
                 (load redef-file)
                 (check-source acc-method nil 'defclass (sym "ID-CLS") id-file)))
             ;; 12. Incompatible DEFSTRUCT redefinition updates active structure class provenance,
             ;; wrapped custom method classes keep DEFMETHOD provenance, and COMPILE during LOAD
             ;; retains DEBUG 3 locals.
             (let ((extra-file (merge-pathnames "sources-extra.lisp" *directory*))
                   (extra-redef (merge-pathnames "sources-extra-redef.lisp" *directory*)))
               (with-open-file (out extra-file :direction ':output :if-exists ':supersede)
                 (write-string "(in-package #:miser-test-sources-pkg)
(defstruct incompat-rec a)
(defstruct unrealized-rec a)
(defclass wrapping-method (standard-method) ())
(defmethod initialize-instance :around ((m wrapping-method) &rest args &key function)
  (let ((wrapped (lambda (a n) (funcall function a n))))
    (apply #'call-next-method m :function wrapped args)))
(defgeneric wrap-gf (x) (:method-class wrapping-method))
(defmethod wrap-gf ((x integer)) x)
(locally (declare (optimize (debug 0)))
  (defmethod wrap-gf ((x string)) x))
(defvar *compiled-in-load*
  (compile nil (copy-tree '(lambda (a b)
                             (declare (optimize (debug 3)) (ignorable a b))
                             (miser-debug:call-with-debugging-environment
                              (lambda () (first (miser-debug:compute-backtrace))) :skip 0)))))
" out))
               (with-open-file (out extra-redef :direction ':output :if-exists ':supersede)
                 (write-string "(in-package #:miser-test-sources-pkg)
(defstruct incompat-rec a b)
(defstruct unrealized-rec a b)
" out))
               (let ((miser-ext:*source-tracking-policy* '(debug 1)))
                 (load extra-file))
               (let ((old-unrealized (funcall (sym "MAKE-UNREALIZED-REC") :a 1)))
                 ;; Realize INCOMPAT-REC before redefinition, leave UNREALIZED-REC unrealized.
                 (check-source (find-class (sym "INCOMPAT-REC")) nil 'defstruct (sym "INCOMPAT-REC") extra-file)
                 (handler-bind ((error (lambda (c)
                                         (let ((r (find-restart 'continue c)))
                                           (when r (invoke-restart r))))))
                   (load extra-redef))
                 (check-source (find-class (sym "INCOMPAT-REC")) nil 'defstruct (sym "INCOMPAT-REC") extra-redef)
                 (check-source (find-class (sym "UNREALIZED-REC")) nil 'defstruct (sym "UNREALIZED-REC") extra-redef)
                 (let ((new-inst (funcall (sym "MAKE-UNREALIZED-REC") :a 1 :b 2)))
                   (check (funcall (sym "UNREALIZED-REC-P") new-inst))
                   (check (= (funcall (sym "UNREALIZED-REC-B") new-inst) 2))
                   ;; Realizing CLASS-OF on an obsolete instance must not overwrite the refreshed class.
                   (check (not (eq (class-of old-unrealized) (find-class (sym "UNREALIZED-REC")))))
                   (check-source (find-class (sym "UNREALIZED-REC")) nil 'defstruct (sym "UNREALIZED-REC") extra-redef)
                   (check (= (funcall (sym "UNREALIZED-REC-B") new-inst) 2))))
               (let* ((gf (fdefinition (sym "WRAP-GF")))
                      (int-m (find-method gf nil (list (find-class 'integer))))
                      (str-m (find-method gf nil (list (find-class 'string)))))
                 (check-source int-m nil 'defmethod (sym "WRAP-GF") extra-file)
                 (check (null (miser-ext:definition-source str-m))))
               (let ((frame (funcall (symbol-value (sym "*COMPILED-IN-LOAD*")) 10 20)))
                 (check (eq (miser-debug:frame-operator frame)
                            'miser-debug:call-with-debugging-environment))
                 (check (= (length (miser-debug:frame-locals frame)) 2))))
             ;; 13. MISER-EXT:*SOURCE-TRACKING-POLICY* supports NIL, '(DEBUG n), T, and validation.
             (let ((off-file (merge-pathnames "sources-disabled.lisp" *directory*))
                   (dbg2-file (merge-pathnames "sources-debug2.lisp" *directory*)))
               (with-open-file (out off-file :direction ':output :if-exists ':supersede)
                 (write-string "(in-package #:miser-test-sources-pkg)
(declaim (optimize (debug 3)))
(defvar *disabled-var* 1)
(defclass disabled-class () ())
(defstruct disabled-struct slot)
(defgeneric disabled-gf (x))
(defun disabled-fn (x)
  \"Keep docstring and locals.\"
  (declare (ignorable x))
  (miser-debug:call-with-debugging-environment
   (lambda () (first (miser-debug:compute-backtrace))) :skip 0))
(defvar *progn-second* 99)
" out))
               (dolist (mode '(:load :compile))
                 (let ((miser-ext:*source-tracking-policy* nil))
                   (cond ((eq mode ':load) (load off-file))
                         (t (load (compile-file off-file :verbose nil)))))
                 (check (equal (miser-ext:definition-source 'car) "src/kernel/lists.lisp"))
                 (check (null (miser-ext:definition-source (sym "*DISABLED-VAR*") ':variable)))
                 (check (null (miser-ext:definition-source (sym "DISABLED-CLASS") ':class)))
                 (check (null (miser-ext:definition-source (sym "DISABLED-STRUCT") ':structure)))
                 (check (null (miser-ext:definition-source (sym "DISABLED-STRUCT-SLOT"))))
                 (check (null (miser-ext:definition-source (sym "DISABLED-GF") ':generic-function)))
                 (check (null (miser-ext:definition-source (sym "DISABLED-FN") ':function)))
                 (check (null (miser-ext:definition-source (sym "*PROGN-SECOND*") ':variable)))
                 (check (equal (miser-ext:function-lambda-list (sym "DISABLED-FN"))
                               (list (sym "X"))))
                 (check (equal (documentation (sym "DISABLED-FN") 'function)
                               "Keep docstring and locals."))
                 (let ((frame (funcall (sym "DISABLED-FN") 42)))
                   (check (eq (miser-debug:frame-operator frame)
                              'miser-debug:call-with-debugging-environment))
                   (check (= (length (miser-debug:frame-locals frame)) 1))))
               (with-open-file (out dbg2-file :direction ':output :if-exists ':supersede)
                 (write-string "(in-package #:miser-test-sources-pkg)
(defun dbg2-at-1 () 1)
(defvar *dbg2-var-at-1* 1)
(locally (declare (optimize (debug 2)))
  (defun dbg2-at-2 () 2)
  (defvar *dbg2-var-at-2* 2))
" out))
               (let ((miser-ext:*source-tracking-policy* '(debug 2)))
                 (load dbg2-file))
               (check (null (miser-ext:definition-source (sym "DBG2-AT-1"))))
               (check (null (miser-ext:definition-source (sym "*DBG2-VAR-AT-1*") ':variable)))
               (check-source (sym "DBG2-AT-2") ':function 'defun (sym "DBG2-AT-2") dbg2-file)
               (check-source (sym "*DBG2-VAR-AT-2*") ':variable 'defvar (sym "*DBG2-VAR-AT-2*") dbg2-file)
               (dolist (bad (list ':bogus '(debug 4) '(debug -1) '(safety 1) '(debug . 1)))
                 (check (handler-case
                            (let ((miser-ext:*source-tracking-policy* bad))
                              (load dbg2-file)
                              nil)
                          (type-error () t))))))
        (let ((pkg (find-package pkg-name)))
          (when pkg
            (delete-package pkg)
            (check (null (miser-ext:definition-source pkg)))))))))

(deftest source-path-translations
  (let* ((root (merge-pathnames "path-trans/" *directory*))
         (nested (merge-pathnames "sub/deep/" root))
         (file (merge-pathnames "mod.lisp" nested))
         (pkg-name "MISER-TEST-PATH-TRANS-PKG"))
    (ensure-directories-exist nested)
    (with-open-file (out file :direction ':output :if-exists ':supersede)
      (write-string "(defpackage #:miser-test-path-trans-pkg (:use #:cl))
(in-package #:miser-test-path-trans-pkg)
(defvar *pt-var* 1)
(defun pt-fn (x) (+ x 1))
" out))
    (let* ((root-true (truename root))
           (sub-true (truename (merge-pathnames "sub/" root)))
           ;; Drop trailing slash from a directory designator to test optional slash handling.
           (root-no-slash (let ((s (namestring root-true)))
                            (subseq s 0 (- (length s) 1))))
           ;; A sibling prefix sharing leading characters must not match across component boundaries.
           (false-prefix (concatenate 'string
                                      (subseq root-no-slash 0 (- (length root-no-slash) 1))
                                      "/"))
           (tape nil))
      (unwind-protect
           (progn
             ;; Write-time: longest matching directory wins, trailing slash is optional,
             ;; and translating to relative drops any Windows drive device.
             (let ((miser-ext:*source-tracking-translations*
                     (list (cons false-prefix (pathname "wrong/"))
                           (cons root-no-slash (pathname "root/"))
                           (cons sub-true (pathname "nested/")))))
               (setq tape (compile-file file :verbose nil :print nil))
               (load tape :verbose nil)
               (let ((sym-fn (find-symbol "PT-FN" pkg-name))
                     (sym-var (find-symbol "*PT-VAR*" pkg-name)))
                 (check (equal (miser-ext:definition-source sym-fn) "nested/deep/mod.lisp"))
                 (check (equal (miser-ext:definition-source sym-var ':variable) "nested/deep/mod.lisp"))
                 (check (null (pathname-device (pathname (miser-ext:definition-source sym-fn)))))))
             ;; Empty relative target (pathname "") strips the prefix cleanly during source LOAD.
             (when (and tape (probe-file tape))
               (delete-file tape)
               (setq tape nil))
             (let ((miser-ext:*source-tracking-translations*
                     (list (cons root-true (pathname "")))))
               (load file :verbose nil)
               (let ((sym-fn (find-symbol "PT-FN" pkg-name))
                     (sym-var (find-symbol "*PT-VAR*" pkg-name)))
                 (check (equal (miser-ext:definition-source sym-fn) "sub/deep/mod.lisp"))
                 (check (equal (miser-ext:definition-source sym-var ':variable) "sub/deep/mod.lisp"))))
             ;; Read-time: RESOLVE-SOURCE-PATHNAME maps recorded paths back without
             ;; changing DEFINITION-SOURCE itself; NIL passes through.
             (check (null (miser-ext:resolve-source-pathname nil)))
             (let ((miser-ext:*source-lookup-translations*
                     (list (cons (pathname "sub/") (merge-pathnames "wrong/" root-true))
                           (cons (pathname "sub/deep/") (merge-pathnames "sub/deep/" root-true))
                           (cons "src/" (merge-pathnames "src/" (truename "."))))))
               (let* ((recorded (miser-ext:definition-source (find-symbol "PT-FN" pkg-name)))
                      (resolved (miser-ext:resolve-source-pathname recorded)))
                 (check (equal recorded "sub/deep/mod.lisp"))
                 (check (pathnamep resolved))
                 (check (equal (truename resolved) (truename file))))
               (check (equal (truename (miser-ext:resolve-source-pathname (miser-ext:definition-source 'car)))
                             (truename "src/kernel/lists.lisp"))))
             ;; Relative tracking rule works identically in LOAD (omitted type,
             ;; inherited filename, and file streams).
             (let* ((rel-dir (enough-namestring nested (truename ".")))
                    (rel-no-type (concatenate 'string rel-dir "mod"))
                    (rel-with-type (concatenate 'string rel-dir "mod.lisp")))
               (let ((miser-ext:*source-tracking-translations*
                       (list (cons rel-dir (pathname "rel-app/")))))
                 (load rel-no-type :verbose nil)
                 (check (equal (miser-ext:definition-source (find-symbol "PT-FN" pkg-name))
                               "rel-app/mod.lisp"))
                 (with-open-file (stream rel-with-type)
                   (load stream :verbose nil))
                 (check (equal (miser-ext:definition-source (find-symbol "PT-FN" pkg-name))
                               "rel-app/mod.lisp"))
                 (let ((*default-pathname-defaults* (merge-pathnames "mod.lisp")))
                   (load rel-dir :verbose nil)
                   (check (equal (miser-ext:definition-source (find-symbol "PT-FN" pkg-name))
                                 "rel-app/mod.lisp")))))
             ;; Parent components (:UP / "..", including literal ".." in structured pathnames)
             ;; do not match prefixes they escape, and ".." without slash matches "../".
             (let ((miser-ext:*source-lookup-translations*
                     (list (cons "src/kernel/" "wrong/")
                           (cons ".." "parent/"))))
               (check (equal (namestring (miser-ext:resolve-source-pathname "src/kernel/../compiler/load.lisp"))
                             "src/kernel/../compiler/load.lisp"))
               (check (equal (namestring
                              (miser-ext:resolve-source-pathname
                               (make-pathname :directory '(:relative "src" "kernel" ".." "compiler")
                                              :name "load" :type "lisp")))
                             "src/kernel/../compiler/load.lisp"))
               (check (equal (namestring (miser-ext:resolve-source-pathname "../hello.lisp"))
                             "parent/hello.lisp")))
             ;; Empty relative logical target preserves (:RELATIVE) instead of becoming absolute,
             ;; and rejects non-logical-word physical components rather than emitting corrupt paths.
             (setf (logical-pathname-translations "PTDEMO")
                   (list (list "PTDEMO:**;*.*" (merge-pathnames "**/*.*" root-true))))
             (let ((miser-ext:*source-lookup-translations*
                     (list (cons "code/" "PTDEMO:;"))))
               (let ((resolved (miser-ext:resolve-source-pathname "code/main.lisp")))
                 (check (equal (pathname-directory resolved) '(:relative)))
                 (check (equal (namestring resolved) "PTDEMO:;MAIN.LISP")))
               (check (handler-case (progn (miser-ext:resolve-source-pathname "code/alpha_beta.lisp") nil)
                        (error () t))))
             (let ((miser-ext:*source-lookup-translations*
                     (list (cons "code/" "PTDEMO:OUT.DIR"))))
               (check (handler-case (progn (miser-ext:resolve-source-pathname "code/main.lisp") nil)
                        (error () t))))
             ;; Case-insensitive directory matching on Windows.
             (when (member ':windows *features*)
               (let ((miser-ext:*source-lookup-translations*
                       (list (cons (pathname "SUB/DEEP/") (merge-pathnames "sub/deep/" root-true)))))
                 (check (equal (truename (miser-ext:resolve-source-pathname "sub/deep/mod.lisp"))
                               (truename file)))))
             ;; Validation: non-list, bad entries, wild pathnames, and bad file arguments signal errors.
             (check (handler-case (progn (miser-ext:resolve-source-pathname 42) nil)
                      (type-error () t)))
             (dolist (bad (list 42 (list 'bad) (list (cons 1 (pathname "a/"))) (list (cons (pathname "a/") 2))))
               (check (handler-case
                          (let ((miser-ext:*source-lookup-translations* bad))
                            (miser-ext:resolve-source-pathname "a/b.lisp")
                            nil)
                        (type-error () t))))
             (check (handler-case
                        (let ((miser-ext:*source-lookup-translations*
                                (list (cons (pathname "a/**/*.*") (pathname "b/**/*.*")))))
                          (miser-ext:resolve-source-pathname "a/b.lisp")
                          nil)
                      (error () t))))
        (dolist (path (list tape file))
          (when (and path (probe-file path))
            (delete-file path)))
        (let ((pkg (find-package pkg-name)))
          (when pkg
            (delete-package pkg)))))))

(deftest documentation-strings
  (check (equal (documentation '*%documented* 'variable) "A documented variable."))
  (check (equal (documentation '%documented 'function) "Return X."))
  (check (equal (documentation #'%documented 'function) "Return X."))
  (let ((package (make-package "MISER-TEST-DOCUMENTED" :use '())))
    (unwind-protect
         (progn
           (check (null (documentation package t)))
           (setf (documentation package t) "A test package.")
           (check (equal (documentation package t) "A test package.")))
      (delete-package package))))

(deftest special-operators
  (check (every 'special-operator-p
                (remove 'lambda (mapcar 'car miser-internal/compiler/convert::*special-operators*))))
  (check (notany 'special-operator-p '(lambda when defun))))

(defstruct (%point (:constructor %make-point)) x y)

(deftest reading
  (check (equal (read-from-string "(:a . 1)") '(:a . 1)))
  (check (equalp (read-from-string "#(1 #\\x \"s\")") #(1 #\x "s")))
  (check (= (read-from-string "1/2") 1/2))
  (check (equal (mapcar 'read-from-string '("-12/4" "+7" "-12." "#x-1F" "#b101/11" "#36rZz"))
                '(-3 7 -12 -31 5/3 1295)))
  (check (equal (list (read-from-string "#\\U+41") (symbolp (read-from-string "-x")))
                '(#\A t)))
  ;; Exponents beyond any float format give zero or an overflow at once.
  (check (eql (read-from-string "0.0e100000000") 0.0))
  (check (eql (read-from-string "-1.5e-100000000") -0.0))
  (check (eql (read-from-string "1.5d-400") 0d0))
  (check (handler-case (progn (read-from-string "1e100000000") nil)
           (floating-point-overflow () t)))
  (check (eql (read-from-string "25e-1") 2.5))
  (check (equal (eval (read-from-string "`(1 ,(+ 1 1) ,@(list 3))")) '(1 2 3)))
  (check (equal (read-from-string "#*1011") #*1011))
  (check (equalp (read-from-string "#2A((1 2) (3 4))") #2A((1 2) (3 4))))
  (check (equal (pathname-type (read-from-string "#P\"name.type\"")) "type"))
  (check (= (%point-y (read-from-string "#S(miser-internal/tests/lisp/compiler::%point :x 1 :y 2)")) 2))
  (check (handler-case (progn (read-from-string "(a ...)") nil)
           (reader-error () t)))
  (check (handler-case (progn (read-from-string "1/0") nil)
           (reader-error () t)))
  (check (handler-case (progn (read-from-string "|ab" nil nil) nil)
           (end-of-file () t)))
  (check (handler-case (progn (read-from-string "\\" nil nil) nil)
           (end-of-file () t)))
  (check (= (%point-y (read-from-string "#S(miser-internal/tests/lisp/compiler::%point \"X\" 1 #\\Y 2)"))
            2))
  (check (handler-case (progn (read-from-string (string (code-char 127))) nil)
           (reader-error () t)))
  (let ((*readtable* (copy-readtable nil)))
    (set-syntax-from-char #\Tab #\x)
    (check (handler-case (progn (read-from-string (format nil "a~Cb" #\Tab)) nil)
             (reader-error () t))))
  (let ((*read-suppress* t))
    (check (equal (multiple-value-list (read-from-string "(1 .. 2 . 3)")) '(nil 12)))
    (check (equal (multiple-value-list (read-from-string "(#1=a #1=b)")) '(nil 11)))
    (check (equal (multiple-value-list (read-from-string "#0'f")) '(nil 4)))
    (check (eq (read-from-string "" nil ':eof) ':eof))
    (check (null (read-delimited-list #\] (make-string-input-stream "a b ]")))))
  ;; Each call of READ-DELIMITED-LIST that is not recursive has its own labels.
  (let ((stream (make-string-input-stream "#1=(a) #1# ] #1=(b) #1# ]")))
    (let ((first (read-delimited-list #\] stream))
          (second (read-delimited-list #\] stream)))
      (check (equal (mapcar 'symbol-name (mapcar 'first first)) '("A" "A")))
      (check (eq (first first) (second first)))
      (check (equal (mapcar 'symbol-name (mapcar 'first second)) '("B" "B")))
      (check (eq (first second) (second second)))))
  (check (handler-case (progn (read-delimited-list #\] (make-string-input-stream "#1=(a) ] #1# ]"))
                              (read-delimited-list #\] (make-string-input-stream "#1# ]"))
                              nil)
           (reader-error () t)))
  ;; Long UTF-8 tokens, escapes, package markers, and :INVERT case.
  (let* ((u2 (string (code-char #x03BB)))
         (u3 (string (code-char #x4E2D)))
         (u4 (string (code-char #x1F600)))
         (lower-e (string (code-char #xE9)))
         (upper-e (string (code-char #xC9)))
         (long-body (apply 'concatenate 'string
                           (loop :repeat 20 :collect (concatenate 'string "ab" u2 u3 u4)))))
    (check (string= (symbol-name (read-from-string (concatenate 'string "#:|" long-body "|")))
                    long-body))
    (check (string= (read-from-string (concatenate 'string "\"" long-body "\"")) long-body))
    (let ((*read-suppress* t))
      (check (null (read-from-string (concatenate 'string "\"" long-body "\"")))))
    (let ((*readtable* (copy-readtable nil))
          (pkg (make-package (concatenate 'string "TEST-" u2) :use '())))
      (unwind-protect
           (progn
             (setf (readtable-case *readtable*) ':invert)
             (flet ((name (text) (symbol-name (read-from-string (concatenate 'string "#:" text)))))
               (check (string= (name "foo") "FOO"))
               (check (string= (name "FOO") "foo"))
               (check (string= (name "Foo") "Foo"))
               (check (string= (name "f\\Oo") "FOO"))
               (check (string= (name "F\\oO") "foo"))
               (check (string= (name (concatenate 'string u2 "foo"))
                               (concatenate 'string u2 "FOO")))
               (check (string= (name (concatenate 'string "\\" u2 "f\\Oo"))
                               (concatenate 'string u2 "FOO")))
               (check (string= (name (concatenate 'string u4 "Foo"))
                               (concatenate 'string u4 "Foo")))
               (check (string= (name (concatenate 'string lower-e "f"))
                               (concatenate 'string upper-e "F"))))
             (let ((sym (intern "ITEM" pkg)))
               (export sym pkg)
               (check (eq (let ((*readtable* (copy-readtable nil)))
                            (setf (readtable-case *readtable*) ':upcase)
                            (read-from-string (concatenate 'string "test-" u2 ":item")))
                          sym))))
        (delete-package pkg)))))

(deftest nested-feature-expressions
  ;; In text that #+ or #- skips, a feature expression is not interpreted and
  ;; fails: #+ there skips its form too, and #- reads its form as one object.
  (check (equal (read-from-string "(#+nope #+nope #+nope 1 2 3 4)") '(4)))
  (check (equal (read-from-string "(#+nope #-nope 1 2 3)") '(2 3)))
  (check (equal (read-from-string "(#-nope #+nope 1 2 3)") '(2 3)))
  (check (equal (read-from-string "(#+(or) #+(and) 1 2 3)") '(3)))
  (check (equal (read-from-string "(#+(or) #+no-such-package:x 1 2 3)") '(3)))
  (let ((*read-suppress* t))
    (check (equal (multiple-value-list (read-from-string "#+nope 1 2")) '(nil 10)))))

(deftest literal-arrays
  (check (= (sbit #*0010 2) 1))
  (check (= (aref #2A((1 2) (3 4)) 1 0) 3))
  (check (equal (coerce #.(make-array 3 :element-type '(signed-byte 16)
                                        :initial-contents '(-2 0 300))
                        'list)
                '(-2 0 300))))

(deftest evaluation
  (check (= (eval 42) 42))
  (check (= (eval '(+ 1 2)) 3))
  (check (= (eval '(let ((x 2)) (* x 21))) 42))
  (check (equal (eval '(multiple-value-list (floor 7 2))) '(3 1)))
  (check (eq (eval '(progn (defmacro %evaluated-macro () ''expanded) (%evaluated-macro)))
             'expanded))
  (check (= (eval (read-from-string "((lambda (n) (if (< n 2) 1 (* n 2))) 5)")) 10)))

(deftest compilation
  (check (= (funcall (compile nil '(lambda (x) (* x 2))) 21) 42))
  (let ((literal (list 1 2)))
    (check (eq (funcall (compile nil `(lambda () ',literal))) literal)))
  (check (= (funcall (compile nil '(lambda (n)
                                    (labels ((sum (n total)
                                               (if (zerop n) total (sum (- n 1) (+ total n)))))
                                      (sum n 0))))
                     100000)
            5000050000)))

(defmacro %signals (type &body body)
  "True if BODY signals a condition of TYPE."
  `(handler-case (progn ,@body nil)
     (,type () t)))

(deftest inline-argument-checks
  (let ((key ':item)
        (i 0))
    (check (equal (nth-value 1 (%inline-arguments 'x nil key 3)) '(3 t)))
    (check (%signals program-error (%inline-arguments 'x nil :item)))
    (check (%signals program-error
             (%inline-arguments 'x nil :other (incf i) :allow-other-keys nil :allow-other-keys t)))
    (check (= i 1)))
  (check (%signals program-error ((lambda (x &optional y) (list x y)) 1 2 3)))
  (check (%type-error-p (lambda (value)
                          (funcall (lambda (&key n) (declare (fixnum n)) n) :n value))
                        'bad)))

(deftest malformed-forms
  (check (%signals program-error (eval '(quote))))
  (check (%signals program-error (eval '(quote 1 2))))
  (check (not (constantp '(quote 1 2))))
  (check (%signals program-error (funcall (compile nil '(lambda () (quote 1 2))))))
  (check (%signals type-error (compile nil '(not-lambda (x) x))))
  ;; APPLY needs a list of arguments.
  (check (%signals program-error (funcall (compile nil '(lambda () (apply (lambda () :ran)))))))
  (check (equal (funcall (compile nil '(lambda (f) (apply f nil))) 'list) '())))

(defun %numbers (count)
  (let ((numbers '()))
    (dotimes (i count (nreverse numbers))
      (push i numbers))))

(defun %compilation-warnings (form)
  "Return whether COMPILE of FORM warned, whether it failed, and whether every
warning was a style warning."
  (let ((style-p t)
        (*error-output* (make-broadcast-stream)))
    (multiple-value-bind (function warnings-p failure-p)
        (handler-bind ((warning (lambda (condition)
                                  (unless (typep condition 'style-warning)
                                    (setq style-p nil)))))
          (compile nil form))
      (declare (ignore function))
      (list (and warnings-p t) (and failure-p t) style-p))))

(deftest recursive-inlining
  ;; Rejected expansions contribute neither load-time values nor references.
  (let ((*a* 0))
    (handler-bind ((miser-internal/compiler/ir:recursive-inlining-warning #'muffle-warning))
      (eval '(declaim (inline %recursive-value)))
      (eval '(defun %recursive-value (n)
               (cond ((minusp n) (%unresolved))
                     ((zerop n) (load-time-value (incf *a*)))
                     (t (%recursive-value (1- n))))))
      (multiple-value-bind (names results)
          (%undefined-functions (lambda () (compile nil '(lambda (x) (%recursive-value x)))))
        (check (null names))
        (check (= 1 *a* (funcall (first results) 1))))))
  (let ((cycles '())
        (*error-output* (make-broadcast-stream)))
    (multiple-value-bind (function warnings-p failure-p)
        (handler-bind ((miser-internal/compiler/ir:recursive-inlining-warning
                         (lambda (warning)
                           (push (miser-internal/compiler/ir:recursive-inlining-warning-names
                                  warning) cycles))))
          (compile nil '(lambda (n)
                          (labels ((even (n) (if (zerop n) t (odd (1- n))))
                                   (odd (n) (if (zerop n) nil (funcall #'even (1- n)))))
                            (declare (inline even odd))
                            (even n)))))
      (check (and warnings-p (not failure-p)))
      (check (equal cycles '((even odd))))
      (check (funcall function 10000))
      (check (not (funcall function 10001)))))
  ;; The argument and the identically named outer FLET are not recursive.
  (check (equal (%compilation-warnings
                 '(lambda (x)
                    (flet ((f (x) (1+ x)))
                      (declare (inline f))
                      (flet ((f (x) (f x)))
                        (declare (inline f))
                        (f (f x))))))
                '(nil nil t))))

(deftest undefined-variables
  (check (equal (%compilation-warnings '(lambda () %undefined-variable)) '(t nil t)))
  (check (equal (%compilation-warnings '(lambda () (setq %undefined-variable 1))) '(t nil t)))
  (let ((warnings '()))
    (handler-bind ((miser-internal/compiler/ir:simple-style-warning
                     (lambda (condition)
                       (push (simple-condition-format-arguments condition) warnings)
                       (muffle-warning condition))))
      (compile nil '(lambda (x)
                      (flet ((f (y) (+ y %undefined-variable)))
                        (declare (inline f))
                        (f x)))))
    (check (equal warnings '((%undefined-variable))))))

(defun %undefined-functions (function)
  "Call FUNCTION with silenced warning output, and return the names of the
undefined functions that its warnings report, in order, and FUNCTION's values as a list."
  (let* ((names '())
         (*error-output* (make-broadcast-stream))
         (values (handler-bind ((warning
                                  (lambda (condition)
                                    (when (typep condition 'miser-internal/compiler/ir:undefined-function-warning)
                                      (push (miser-internal/compiler/ir:undefined-function-warning-name condition)
                                            names)))))
                   (multiple-value-list (funcall function)))))
    (values (reverse names) values)))

(deftest undefined-functions
  ;; At the end of COMPILE, a function that the code calls or takes, and that
  ;; is still undefined, is reported with a style warning.
  (multiple-value-bind (names values)
      (%undefined-functions
       (lambda () (compile nil '(lambda () (%undefined-call 1) #'%undefined-object))))
    (check (equal names '(%undefined-call %undefined-object)))
    (check (equal (rest values) '(t nil))))
  ;; Defined functions, open-coded primitives, FUNCALL of a quoted symbol, the
  ;; function being compiled, and declared functions are not reported.
  (check (null (%undefined-functions
                (lambda ()
                  (compile nil '(lambda (x)
                                  (list (car x) (miser-internal/kernel/primitives:%header-info x)
                                        (funcall '%undefined-but-quoted))))
                  (compile '%compiled-recursively
                           '(lambda (n) (if (zerop n) 0 (%compiled-recursively (- n 1)))))
                  (proclaim '(ftype function %declared-function))
                  (compile nil '(lambda () (%declared-function)))))))
  ;; WITH-COMPILATION-UNIT reports at its end, when a function defined in it
  ;; meanwhile is defined, unless an inner one has :OVERRIDE true.
  (check (null (%undefined-functions
                (lambda ()
                  (with-compilation-unit ()
                    (compile nil '(lambda () (%defined-in-unit)))
                    (eval '(defun %defined-in-unit () 1)))))))
  (check (equal (%undefined-functions
                 (lambda ()
                   (with-compilation-unit ()
                     (with-compilation-unit (:override t)
                       (compile nil '(lambda () (%defined-after-override))))
                     (eval '(defun %defined-after-override () 1)))))
                '(%defined-after-override))))

(defun %count-arguments (&rest arguments)
  (length arguments))

(defun %run (form &rest arguments)
  (apply (compile nil form) arguments))

(deftest long-argument-lists
  ;; One instruction passes at most 255 arguments or values.
  (dolist (count '(255 256 1000))
    (let ((numbers (%numbers count)))
      (check (= (%run `(lambda () (%count-arguments ,@numbers))) count))
      (check (= (%run `(lambda (f) (funcall f ,@numbers)) '%count-arguments) count))
      (check (= (%run `(lambda (f) (apply f ,@numbers '(a))) '%count-arguments) (+ count 1)))
      (check (= (%run `(lambda () (flet ((local (&rest r) (length r))) (local ,@numbers))))
                count))
      (check (equal (%run `(lambda () (list ,@numbers))) numbers))
      (check (equal (%run `(lambda () (list* ,@numbers '(a)))) (append numbers '(a))))
      (check (= (%run `(lambda () (+ ,@numbers))) (/ (* count (- count 1)) 2)))
      (check (equal (%run `(lambda () (multiple-value-list (values ,@numbers)))) numbers))))
  (check (= (%run `(lambda (x) (%count-arguments ,@(make-list 65535 :initial-element 'x))) 0)
            65535))
  (check (= (length (%run `(lambda () (multiple-value-list (values ,@(%numbers 4095))))))
            4095))
  (let ((variables (mapcar (lambda (i) (make-symbol (format nil "V~D" i))) (%numbers 256))))
    (check (equal (%run `(lambda (list)
                           (multiple-value-bind ,variables (values-list list)
                             (declare (ignorable ,@variables))
                             (list ,(first variables) ,(car (last variables)))))
                        (%numbers 256))
                  '(0 255)))
    (check (= (apply (compile nil `(lambda ,variables
                                      (declare (ignorable ,@variables))
                                      (+ ,(first variables) ,(car (last variables)))))
                     (%numbers 256))
              255))))

(defparameter *distant-variables*
  (mapcar (lambda (i) (intern (format nil "V~D" i) '#:miser-internal/tests/lisp/compiler)) (%numbers 300))
  "V0 to V299, which %DISTANT binds.")

(defun %distant (form x)
  "Return the value of FORM, compiled where the variables V0 to V299 are bound to
X and stay live, as X does, so that the later ones are in registers beyond 255."
  (first (%run `(lambda (x)
                  (let* ,(mapcar (lambda (variable) `(,variable (identity x))) *distant-variables*)
                    (list* ,form x ,@*distant-variables* '())))
               x)))

(deftest distant-registers
  ;; Instructions without wide register operands use a scratch register.
  (check (equal (%distant '(list (+ v299 v298) (- v299 v297) (* v299 v296) (< v295 v299)
                                 (<= v295 v299) (= v299 v298) (eq v299 v298) (eql v299 v298)
                                 (logand v299 v298) (logior v299 v298) (logxor v299 v298)
                                 (ash v299 1) (rem v299 4) (cons v299 v298)
                                 (if (eq v299 v297) :same :different)
                                 (catch v299 (throw v299 :thrown))
                                 (block out (funcall (lambda () (return-from out :out))))
                                 (let ((cell v299))
                                   (funcall (lambda () cell))
                                   (setq cell 7)
                                   cell)
                                 (multiple-value-list (values v299 v298))
                                 (multiple-value-bind (q r) (floor v299 4) (list q r)))
                          6)
                '(12 0 36 nil t t t t 6 6 0 12 2 (6 . 6) :same :thrown :out 7 (6 6) (1 2))))
  (check (equal (%distant '(list (svref v299 0) (setf (svref v299 1) 9) (svref v298 1))
                          (vector 1 2))
                '(1 9 9)))
  (check (equal (%distant '(list (progn (rplaca v299 0) (car v298))
                                 (progn (rplacd v299 nil) (cdr v298)))
                          (list 1 2))
                '(0 nil)))
  (check (equal (%distant '(list (schar v299 1) (char= (schar v298 0) #\a)) "ab")
                '(#\b t)))
  ;; Widening the branch over LIST must leave V299 in a scratch register.
  (check (eql 42 (%distant `(progn
                              (setq v299 42)
                              (if (eq v299 x) (list ,@*distant-variables*) v299))
                            1)))
  ;; Areas and PROTECT's register use the wide forms of their instructions.
  (check (equal (%distant '(list (apply #'list v299 v298 (list v297))
                                 (multiple-value-call #'+ (values v299 v298))
                                 (multiple-value-list (values v299 v298 v297))
                                 (multiple-value-bind (a b c) (values v299 v298 v297) (list a b c))
                                 (let ((cleaned nil))
                                   (list (unwind-protect v299 (setq cleaned t)) cleaned))
                                 (block out (unwind-protect (return-from out v298) (setq v297 0))))
                          6)
                '((6 6 6) 12 (6 6 6) (6 6 6) (6 t) 6))))

(deftest long-protected-bodies
  ;; CATCH, UNWIND-PROTECT, and exit points reach targets beyond 32 KB of code.
  (let ((body (mapcar (lambda (i) `(identity ,i)) (%numbers 6000))))
    (check (eql (%run `(lambda () (catch 'tag ,@body (throw 'tag 1)))) 1))
    (check (equal (%run `(lambda ()
                           (let ((cleaned nil))
                             (list (unwind-protect (progn ,@body 1) (setq cleaned t)) cleaned))))
                  '(1 t)))
    ;; NOTINLINE keeps the lambda a closure, so that RETURN-FROM uses an exit point.
    (check (eql (%run `(lambda (x)
                         (declare (notinline mapc))
                         (block out
                           (mapc (lambda (y) (when y (return-from out y))) (list x))
                           ,@body
                           3))
                      2)
                2))))

(deftest many-parameters
  ;; The parameters in the highest narrow registers move to free them for
  ;; scratch registers.
  (let ((parameters (mapcar (lambda (i) (make-symbol (format nil "P~D" i))) (%numbers 300))))
    (check (equal (apply (compile nil `(lambda ,parameters (list ,@parameters))) (%numbers 300))
                  (%numbers 300)))
    (check (equal (apply (compile nil `(lambda (&optional ,@(mapcar (lambda (p) `(,p (identity 7)))
                                                                    parameters))
                                         (list ,@parameters)))
                         (%numbers 255))
                  (append (%numbers 255) (make-list 45 :initial-element 7))))))

(deftest lambda-parameter-limit
  (let* ((count (1- lambda-parameters-limit))
         (parameters (loop :repeat count :collect (gensym))))
    (check (%signals program-error (compile nil `(lambda (,@parameters extra) nil))))
    (check (= (apply (compile nil `(lambda (,@parameters &aux (extra 42))
                                     (declare (ignore ,@parameters))
                                     extra))
                     (make-list count))
              42))
    (dolist (section '(&optional &key))
      (check (%signals program-error
               (compile nil `(lambda (,@(rest parameters) ,section (x nil supplied-p)) nil)))))))

(defstruct (%vertex (:constructor %make-vertex (x y))) x (y 0 :read-only t))

(defstruct (%vertex3 (:include %vertex) (:constructor %make-vertex3 (x y z))) z)

(defparameter *%specials*
  (mapcar (lambda (i) (intern (format nil "*%SPECIAL-~D*" i) '#:miser-internal/tests/lisp/compiler))
          (%numbers 300))
  "Special variables, more than a narrow constant operand can name.")

(deftest many-closed-variables-and-constants
  ;; A closure can close over more than 255 variables.
  (let ((variables (mapcar (lambda (i) (make-symbol (format nil "V~D" i))) (%numbers 300))))
    (check (equal (funcall (%run `(lambda (v)
                                    (let ,(mapcar (lambda (var i) `(,var (svref v ,i)))
                                                   variables (%numbers 300))
                                      (lambda () (list ,@variables))))
                                 (coerce (%numbers 300) 'simple-vector)))
                  (%numbers 300))))
  ;; A function can name more than 256 special variables, global functions,
  ;; and structures.
  (proclaim `(special ,@*%specials*))
  (let ((vertex (%make-vertex 1 2)))
    (check (equal (%run `(lambda (v)
                           (let ,(mapcar (lambda (special) `(,special 1)) *%specials*)
                             (setq ,@(mapcan (lambda (special) (list special 2)) *%specials*))
                             (list (+ ,@*%specials*) #'identity
                                   (miser-internal/kernel/primitives:%struct-ref v '%vertex 0)
                                   (miser-internal/kernel/primitives:%struct-set v '%vertex 0 9)
                                   (miser-internal/kernel/primitives:%struct-typep v '%vertex))))
                        vertex)
                  (list 600 #'identity 1 9 t)))
    (check (= (%vertex-x vertex) 9))
    (check (not (boundp (first *%specials*))))))

(deftest apply-rest-arguments
  (flet ((collect (first &optional second &rest tail) (list first second tail))
         (keyed (&rest tail &key x) (list x tail)))
    (check (equal '(1 2 (3 4)) (apply #'collect 1 2 3 '(4))))
    (check (equal '(1 2 (3 4)) (apply #'collect 1 '(2 3 4))))
    (check (equal '(1 nil nil) (apply #'collect '(1))))
    (check (equal '(2 (:x 2 :x 3)) (apply #'keyed :x '(2 :x 3))))
    (check (%signals program-error (apply #'keyed '(:x))))))

(deftest apply-limits
  ;; APPLY of a circular list, or of a list that makes CALL-ARGUMENTS-LIMIT
  ;; arguments or more, is a program error.
  (let ((circular (list 1 2)))
    (setf (cddr circular) circular)
    (check (%signals program-error (apply #'+ circular))))
  (check (%signals program-error (apply #'list 1 (make-list (1- call-arguments-limit)))))
  (check (%signals program-error (apply #'%count-arguments 1 (make-list (1- call-arguments-limit)))))
  (check (= (length (apply #'list 1 (make-list (- call-arguments-limit 2))))
            (1- call-arguments-limit))))

(defun %signals-type-error-p (function datum expected-type)
  "True if calling FUNCTION signals a TYPE-ERROR with DATUM and EXPECTED-TYPE."
  (handler-case (progn (funcall function) nil)
    (type-error (condition)
      (and (eql (type-error-datum condition) datum)
           (equal (type-error-expected-type condition) expected-type)))))

(deftest structure-instructions
  ;; Accessors, writers, and predicates of structures compiled before are
  ;; open-coded as STRUCT-REF, STRUCT-SET, and STRUCT-TYPEP.
  (let ((p (%make-vertex 1 2))
        (q (%make-vertex3 3 4 5)))
    (check (= (%vertex-x p) 1))
    (check (= (%vertex-y q) 4))
    (check (= (%vertex3-z q) 5))
    (check (eql (setf (%vertex-x q) 7) 7))
    (check (= (%vertex-x q) 7))
    (check (= (funcall '%vertex3-x q) 7))
    (check (%vertex-p q))
    (check (not (%vertex3-p p)))
    (check (not (%vertex-p 5)))
    (check (%signals-type-error-p (lambda () (%vertex3-z p)) p '%vertex3))
    (check (%signals-type-error-p (lambda () (setf (%vertex-x 5) 1)) 5 '%vertex))
    (check (%signals-type-error-p (lambda () (%vertex-y nil)) nil '%vertex))))

(deftest literal-mapping-functions
  ;; MAPC and MAPCAR of a literal lambda and one list loop in place: the list
  ;; is evaluated once, each element is bound afresh, exits reach the caller's
  ;; blocks and tags, and a list that ends in an atom other than NIL is a type
  ;; error after its elements.
  (check (equal (mapcar (lambda (x) (* x 2)) '(1 2 3)) '(2 4 6)))
  (let ((list (list 1 2))
        (sum 0))
    (check (eq (mapc #'(lambda (x) (incf sum x)) (progn (incf sum 10) list)) list))
    (check (= sum 13)))
  (let ((cells (mapcar (lambda (x) (cons (lambda () x) (lambda (y) (setq x y)))) '(1 2 3))))
    (funcall (cdr (first cells)) 10)
    (check (equal (mapcar (lambda (cell) (funcall (car cell))) cells) '(10 2 3))))
  (check (equal (mapcar 'funcall (%run '(lambda (list) (mapcar (lambda (x) (lambda () x)) list))
                                       '(1 2)))
                '(1 2)))
  (let ((seen '()))
    (check (%signals-type-error-p (lambda () (mapc (lambda (x) (push x seen)) '(1 2 . 3))) 3 'list))
    (check (equal seen '(2 1))))
  (check (%signals-type-error-p (lambda () (mapcar (lambda (x) (list x)) 5)) 5 'list))
  (check (%signals-type-error-p
          (lambda () (mapc (lambda (x) (declare (ignore x)) nil) '(1 . 2))) 2 'list))
  (check (eq (block nil (mapc (lambda (x) (return x)) '(a b)) 'after) 'a))
  (let ((count 0))
    (tagbody
       (mapcar (lambda (x) (when (= x 2) (go out)) (incf count)) '(1 2 3))
     out)
    (check (= count 1)))
  (check (equal (labels ((double (tree)
                           (mapcar (lambda (x) (cond ((consp x) (double x)) (t (* x 2)))) tree)))
                  (double '(1 (2 (3)) 4)))
                '(2 (4 (6)) 8))))

(defvar *%cleaned* nil
  "True once the cleanup of %RETURN-THROUGH-CLEANUP has run.")

(defun %return-through-cleanup (x)
  "Return 1 from a block through a cleanup if X is true."
  (block nil
    (unwind-protect (when x (return 1))
      (setq *%cleaned* t))))

(defun %return-from-cleanup ()
  (block b (unwind-protect 1 (return-from b 2))))

(defun %go-from-cleanup ()
  (let ((n 0))
    (tagbody
     top
       (unwind-protect (incf n)
         (when (< n 3) (go top))))
    n))

(defun %call-from-cleanup ()
  (block done
    (labels ((leave (v) (return-from done v)))
      (unwind-protect 1 (leave 99)))))

(defun %return-from-cleanup-of-throw ()
  ;; The exit from the cleanup abandons the throw that runs it.
  (block b
    (catch 'tag
      (unwind-protect (throw 'tag 1)
        (return-from b 2)))))

(deftest cleanup-depth
  ;; A cleanup defers interrupts while it runs, and an exit within the
  ;; function through it, or out of it, must undo that.
  (check (eql (%return-through-cleanup t) 1))
  (check *%cleaned*)
  (check (eql (%return-from-cleanup) 2))
  (check (eql (%go-from-cleanup) 3))
  (check (eql (%call-from-cleanup) 99))
  (check (eql (%return-from-cleanup-of-throw) 2))
  (check (eql (miser-internal/kernel/primitives:%primitive 'cleanup-depth) 0))
  (let ((taken nil))
    (require "miser-thread")
    (funcall (find-symbol "INTERRUPT-THREAD" "MISER-THREAD")
             (funcall (find-symbol "MAIN-THREAD" "MISER-THREAD"))
             (lambda () (setq taken t)))
    (dotimes (i 1000)
      (identity i))
    (check taken)))

(deftest macro-and-function-definitions
  (eval '(defmacro %redefined () 1))
  (eval '(defun %redefined () 2))
  (check (null (macro-function '%redefined)))
  (check (= (eval '(%redefined)) 2))
  (eval '(defmacro %redefined () 3))
  (check (= (eval '(%redefined)) 3))
  (check (handler-case (progn (funcall '%redefined) nil)
           (undefined-function () t)))
  (setf (macro-function '%set-macro) (lambda (form environment)
                                       (declare (ignore form environment))
                                       4))
  (check (= (eval '(%set-macro)) 4))
  (check (eq (compile '%set-macro) '%set-macro)))

(deftest macroexpand-all-environment
  ;; Macrostep puts a probe in the source and exits from its expander.
  (check (equal
          (multiple-value-list
           (catch 'expansion
             (miser-ext:macroexpand-all
              '(macrolet ((probe (form &environment env)
                            (throw 'expansion (macroexpand-1 form env)))
                          (emit (x) `(list '1+ ,x)))
                 (macrolet ((bump (x) (emit x)))
                   (let ((n 0)) (probe (bump (bump n)))))))))
          '((1+ (bump n)) t)))
  (check (equal
          (eval '(macrolet ((expand (form &environment env)
                              (list 'quote (miser-ext:macroexpand-all form env)))
                            (bump (x) `(1+ ,x)))
                   (symbol-macrolet ((n 40)) (expand (bump (bump n))))))
          '(1+ (1+ 40)))))

(deftest macroexpand-all-bindings
  (let ((form '(symbol-macrolet ((x 1) (y 2) (p 3) (z 4))
                 (let ((x y) (y x)) (declare (ignore y)) x)
                 (let* ((x y) (y x)) (setq x y))
                 ((lambda (x) (list x y)) x)
                 #'(lambda (&optional (x x p) &key ((:key y) (list x p)) &aux (z y))
                     (list x p y z))
                 (locally (declare (special x)) (list x y)))))
    (check (equal (cddr (miser-ext:macroexpand-all form))
                  '((let ((x 2) (y 1)) (declare (ignore y)) x)
                    (let* ((x 2) (y x)) (setq x y))
                    ((lambda (x) (list x 2)) 1)
                    #'(lambda (&optional (x 1 p) &key ((:key y) (list x p)) &aux (z y))
                        (list x p y z))
                    (locally (declare (special x)) (list x 2))))))
  (let ((form '(macrolet ((m (x) `(list ,x)))
                 (flet ((m (x) (m x))) (m 1))
                 (labels ((m (x) (m x))) (m 2))
                 (m '(m 3)))))
    (check (equal (cddr (miser-ext:macroexpand-all form))
                  '((flet ((m (x) (list x))) (m 1))
                    (labels ((m (x) (m x))) (m 2))
                    (list '(m 3))))))
  ;; Run the expanded assignments without the original symbol macro.
  (let ((form '(symbol-macrolet ((x (car cell))) (setq n x x (1+ n)))))
    (check (equal (eval `(let ((cell (list 41)) n)
                           ,(third (miser-ext:macroexpand-all form))
                           (list n (car cell))))
                  '(41 42)))))

(deftest macroexpand-all-syntax
  (let ((form '(symbol-macrolet ((x 7))
                 (block x (tagbody (go x) x (and 1))
                   (return-from x (the (member x t nil) (oddp x))))
                 (eval-when (:compile-toplevel :execute) (throw 'unexpected (and x)))
                 (load-time-value (throw 'unexpected (and x)) t)
                 (list 'x #'(setf x))))
        (seen '()))
    (let ((*macroexpand-hook* (lambda (expander form env)
                                (when (symbolp form) (push form seen))
                                (funcall expander form env))))
      (check (equal (cddr (miser-ext:macroexpand-all form))
                    '((block x (tagbody (go x) x (progn 1))
                        (return-from x (the (member x t nil) (oddp 7))))
                      (eval-when (:compile-toplevel :execute) (throw 'unexpected 7))
                      (load-time-value (throw 'unexpected x) t)
                      (list 'x #'(setf x))))))
    (check (equal seen '(x x))))
  ;; DEFUN expands to a named lambda, whose parameters also shadow symbol macros.
  (let ((form '(symbol-macrolet ((x 7)) (defun sample (x) (and x)))))
    (check (equal (third (miser-ext:macroexpand-all form))
                  (macroexpand '(defun sample (x) x))))))

(deftest keyword-arguments
  ;; More parameters than supplied arguments: keep the rest list and all
  ;; defaults intact while installing the last keyword in a hot call.
  (let ((run (compile nil '(lambda (f)
                             (let ((result nil))
                               (dotimes (i 1024 result)
                                 (setq result (funcall f :d i))))))))
    (check (equal (funcall run (lambda (&rest args &key (a 1) (b 2) (c 3) d)
                                 (list a b c d args)))
                  '(1 2 3 1023 (:d 1023)))))
  (eval '(defmacro %keyed (&key x) `',x))
  (check (eql (eval '(%keyed :x 1 :allow-other-keys nil)) 1))
  (check (eql (destructuring-bind (&key x) '(:allow-other-keys nil :x 2) x) 2))
  (check (handler-case (progn (destructuring-bind (&key x) '(:y 1 :allow-other-keys nil) x) nil)
           (error () t)))
  ;; The keys are checked before the &AUX variables are bound.
  (check (eq (handler-case (destructuring-bind (&key x &aux (y (list x))) '(:z 1) y)
               (error () ':caught))
             ':caught)))

(deftest proclamations
  (check (handler-case (progn (proclaim '(optimize . speed)) nil) (error () t)))
  (check (handler-case (progn (proclaim '(type integer . x)) nil) (error () t)))
  (check (handler-case (progn (proclaim '()) nil) (error () t))))

(defparameter *directory* "build/lisp-test-compiler/")

(defvar *%loaded-from*)

(deftest loading-streams
  ;; A file stream over a descriptor has no pathname.
  (let ((source (merge-pathnames "loaded.lisp" *directory*)))
    (ensure-directories-exist *directory*)
    (with-open-file (out source :direction :output :if-exists :supersede)
      (write-line "(setq miser-internal/tests/lisp/compiler::*%loaded-from*
                         (list *load-pathname* *load-truename*))"
                  out))
    (with-open-file (in source)
      (check (load (miser-internal/streams/fd:make-fd-stream (miser-internal/streams/fd:file-stream-fd in))))
      (check (equal *%loaded-from* '(nil nil))))))

(defvar *%compiled-literal*)

(defvar *%compiled-flags*)

(defun %note-flags (&rest flags)
  (setq *%compiled-flags* flags))

(defun %load-without-compiler (tape)
  "Load TAPE while functions of the compiler that loading must not need are
undefined."
  (let* ((names '(miser-internal/compiler/assemble:make-template miser-internal/compiler/ir:make-cell
                  miser-internal/compiler/ir:make-cold-string miser-internal/compiler/eval::%materialize))
         (functions (mapcar 'fdefinition names)))
    (unwind-protect
         (progn
           (mapc 'fmakunbound names)
           (load tape))
      (mapc (lambda (name function) (setf (fdefinition name) function)) names functions))))

(defun %float-bits (float)
  "Return the exact bits of FLOAT."
  (cond ((typep float 'single-float) (miser-internal/kernel/primitives:%primitive 'single-bits float))
        (t (miser-internal/kernel/primitives:%primitive 'double-bits float))))

(defvar *%compiled-tables*)

(deftest compiling-hash-tables
  ;; A hash table keeps its test, size, weakness, synchronization, rehash size
  ;; and threshold, and entries, which can refer to the table itself and to an
  ;; object that contains it.
  (let ((source (merge-pathnames "tables.lisp" *directory*)))
    (ensure-directories-exist *directory*)
    (with-open-file (out source :direction :output :if-exists :supersede)
      (write-string "(in-package #:miser-internal/tests/lisp/compiler)
(setq *%compiled-tables*
      '(#.(let ((table (make-hash-table :test 'eq :size 100)))
            (setf (gethash 'a table) 1 (gethash :self table) table)
            table)
        #.(let ((table (make-hash-table)))
            (setf (gethash 1.5d0 table) 'float (gethash 2 table) 'two)
            table)
        #.(let ((table (make-hash-table :test 'equal)))
            (setf (gethash \"com\" table) t (gethash '(1 \"x\") table) 'list)
            table)
        #.(let ((table (make-hash-table :test 'equalp)))
            (setf (gethash \"KEY\" table) 'key (gethash #(1 2) table) 'vector)
            table)
        #.(let* ((table (make-hash-table :test 'equal))
                 (cell (list table)))
            (setf (gethash (list cell) table) 'parent)
            cell)
        #.(let ((table (make-hash-table :weakness ':key :synchronized t :rehash-size 3.0
                                        :rehash-threshold 0.5)))
            (setf (gethash 'weak table) 'strong)
            table)))" out))
    (multiple-value-bind (tape warnings-p failure-p) (compile-file source)
      (check (and (not warnings-p) (not failure-p)))
      (check (%load-without-compiler tape)))
    (destructuring-bind (eq-table eql-table equal-table equalp-table cell weak-table)
        *%compiled-tables*
      (check (eq (hash-table-test eq-table) 'eq))
      (check (= (hash-table-size eq-table)
                (hash-table-size (make-hash-table :test 'eq :size 100))))
      (check (eql (gethash 'a eq-table) 1))
      (check (eq (gethash :self eq-table) eq-table))
      (check (eq (hash-table-test eql-table) 'eql))
      (check (eq (gethash 1.5d0 eql-table) 'float))
      (check (eq (gethash 2 eql-table) 'two))
      (check (eq (hash-table-test equal-table) 'equal))
      (check (eq (gethash (copy-seq "com") equal-table) t))
      (check (eq (gethash (list 1 "x") equal-table) 'list))
      (check (eq (hash-table-test equalp-table) 'equalp))
      (check (eq (gethash "key" equalp-table) 'key))
      (check (eq (gethash (vector 1 2) equalp-table) 'vector))
      (check (eq (gethash (list cell) (first cell)) 'parent))
      (check (eq (miser-ext:hash-table-weakness weak-table) ':key))
      (check (miser-ext:hash-table-synchronized-p weak-table))
      (check (eql (hash-table-rehash-size weak-table) 3.0))
      (check (eql (hash-table-rehash-threshold weak-table) 0.5))
      (check (eq (gethash 'weak weak-table) 'strong)))))

(deftest compiling-files
  (let ((source (merge-pathnames "compiled.lisp" *directory*)))
    (ensure-directories-exist *directory*)
    (with-open-file (out source :direction :output :if-exists :supersede)
      (write-string "(in-package #:miser-internal/tests/lisp/compiler)
(defmacro %twice (form) `(list ,form ,form))
(defun %compiled-twice (x) (%twice (* x 2)))
(setq *%compiled-literal* '(#1=(a) #1# #2A((1 2) (3 4))))
(defvar *%compiled-documented* nil \"Compiled.\")
(defun %compiled-floats ()
  '(#.(miser-internal/kernel/primitives:%primitive 'bits-double #x7FF0000000000000)
    #.(miser-internal/kernel/primitives:%primitive 'bits-double #xFFF0000000000000)
    #.(miser-internal/kernel/primitives:%primitive 'bits-double #x7FF8000000000001)
    #.(miser-internal/kernel/primitives:%primitive 'bits-single #x7F800000)
    -0d0 -0f0))
(defun %compiled-pathname () #.(make-pathname :directory '(:relative \"x\") :name \"a.b\"))
(%note-flags t :key)" out))
    (multiple-value-bind (tape warnings-p failure-p) (compile-file source)
      (check (and (not warnings-p) (not failure-p)))
      (check (equal tape (truename (compile-file-pathname source))))
      (check (%load-without-compiler tape))
      (check (equal (%compiled-twice 3) '(6 6)))
      (check (eq (first *%compiled-literal*) (second *%compiled-literal*)))
      (check (= (aref (third *%compiled-literal*) 1 0) 3))
      (check (equal (mapcar '%float-bits (%compiled-floats))
                    '(#x7FF0000000000000 #xFFF0000000000000 #x7FF8000000000001 #x7F800000
                      #x8000000000000000 #x80000000)))
      (check (equal (documentation '*%compiled-documented* 'variable) "Compiled."))
      ;; Its namestring, x/a.b, would read back with the name a and the type b.
      (let ((pathname (%compiled-pathname)))
        (check (equal (list (pathname-directory pathname) (pathname-name pathname)
                            (pathname-type pathname))
                      '((:relative "x") "a.b" nil))))
      (check (equal *%compiled-flags* '(t :key))))
    (check (load (make-pathname :type nil :defaults source)))
    (check (null (load (merge-pathnames "missing.lisp" *directory*) :if-does-not-exist nil)))
    (check (with-input-from-string
               (stream "(setq miser-internal/tests/lisp/compiler::*%compiled-literal* :streamed)")
             (load stream)))
    (check (eq *%compiled-literal* ':streamed))
    (let ((script (merge-pathnames "script.lisp" *directory*)))
      (with-open-file (out script :direction :output :if-exists :supersede)
        (write-string "(setq miser-internal/tests/lisp/compiler::*%compiled-literal* *load-truename*)" out))
      (with-open-file (in script)
        (load in))
      (check (equal *%compiled-literal* (truename script))))
    (provide "MISER-TEST-MODULE")
    (check (null (require "MISER-TEST-MODULE" source)))))

(defun %write-source (name text)
  "Write TEXT to the file NAME in *DIRECTORY*, and return its pathname."
  (let ((source (merge-pathnames name *directory*)))
    (ensure-directories-exist source)
    (with-open-file (out source :direction :output :if-exists :supersede)
      (write-string text out))
    source))

(deftest compile-file-and-load-messages
  (let* ((source (truename (%write-source "merged.lisp" "(setq *a* '#.*compile-file-pathname*)")))
         (*default-pathname-defaults* (truename *directory*))
         (*package* (find-package '#:miser-internal/tests/lisp/compiler))
         (*a* nil))
    (load (compile-file "merged.lisp"))
    (check (equal *a* (merge-pathnames "merged.lisp")))
    (check (equal *a* source))
    (with-input-from-string (in "(setq *a* 'loaded)")
      (check (search "; loading " (with-output-to-string (*standard-output*)
                                    (load in :verbose t)))))
    (check (eq *a* 'loaded))))

(deftest function-callees
  (let ((factory (compile nil '(lambda (x)
                                 (declare (optimize (debug 0)))
                                 (lambda () (%documented x))))))
    (check (null (miser-ext:function-callees factory)))
    (check (equal (miser-ext:function-callees (funcall factory 7)) '(%documented))))
  (check (null (miser-ext:function-callees (compile nil '(lambda (x) (%square x))))))
  ;; Put both an ordinary and a tail call beyond the first 256 constants.
  (let ((wide (compile nil `(lambda ()
                              ,@(loop :for i :from 256 :below 516 :collect `(%documented ,i))
                              (%fixnum-identity 1)
                              (%take-two 2)))))
    (check (equal (miser-ext:function-callees wide) '(%documented %fixnum-identity %take-two)))))

(deftest who-calls
  (let ((source (%write-source "calls.lisp" "(in-package #:miser-internal/tests/lisp/compiler)
(defun %xref-target (x) x)
(defun %xref-first (x) (%xref-target x))
(defun %xref-second (x) (list (%xref-target x) (%xref-target x)))
(defun %xref-references (args) (list '%xref-target #'%xref-target (apply #'%xref-target args)))
(defun %xref-local (x) (flet ((%xref-target (y) y)) (%xref-target x)))
(defmacro %xref-macro () (list 'quote (%xref-second 0)))
(defun (setf %xref-target) (value x) (declare (ignore x)) (%xref-first value))
(defun %xref-write (x) (setf (%xref-target x) x))")))
    (check (load (compile-file source)))
    (let ((callers (sort (miser-ext:who-calls '%xref-target) 'string< :key 'symbol-name)))
      (check (equal callers '(%xref-first %xref-second)))
      (dolist (caller callers)
        (check (equal (miser-ext:function-callees caller) '(%xref-target)))
        (multiple-value-bind (file position) (miser-ext:definition-source caller)
          (check (equal (truename file) (truename source)))
          (check (equal (%source-head file position) (list 'defun caller))))))
    (check (equal (miser-ext:who-calls '%xref-first) '((setf %xref-target))))
    (check (equal (miser-ext:who-calls '(setf %xref-target)) '(%xref-write)))
    (check (equal (miser-ext:function-callees '%xref-write) '((setf %xref-target))))
    (check (equal (miser-ext:who-calls '%xref-second) '(%xref-macro)))
    (check (member '%xref-second (miser-ext:function-callees '%xref-macro)))
    (let ((old (fdefinition '%xref-first)))
      (compile '%xref-first '(lambda (x) x))
      (check (null (miser-ext:function-callees '%xref-first)))
      (check (equal (miser-ext:function-callees old) '(%xref-target)))
      (check (equal (miser-ext:who-calls '%xref-target) '(%xref-second))))
    (fmakunbound '%xref-target)
    (check (equal (miser-ext:who-calls '%xref-target) '(%xref-second)))))

(deftest undefined-functions-in-files
  ;; A function that a file defines, with any definition macro, even after it
  ;; is called and before the file is loaded, is not undefined. One that it
  ;; calls but does not define is, even in a top-level call.
  (multiple-value-bind (names values)
      (%undefined-functions
       (lambda ()
         (compile-file
          (%write-source "definitions.lisp" "(in-package #:miser-internal/tests/lisp/compiler)
(defun %cf-caller ()
  (list (%cf-later 1) (%cf-point-x (%cf-make-point)) #'copy-%cf-point (%cf-point-p 1)
        (setf (%cf-point-y (%cf-make-point)) 2) (%cf-generic 1) (%cf-method 1)
        (%cf-reader 1) (setf (%cf-accessor 1) 2) (%cf-condition-reader 1)
        (setf (%cf-place 1) 2) (%cf-nested) (%cf-undefined 1)))
(defun %cf-later (x) x)
(defstruct (%cf-point (:constructor %cf-make-point)) x y)
(defgeneric %cf-generic (x))
(defmethod %cf-method ((x integer)) x)
(defclass %cf-class () ((a :reader %cf-reader) (b :accessor %cf-accessor)))
(define-condition %cf-condition (error) ((a :reader %cf-condition-reader)))
(defun (setf %cf-place) (value x) (declare (ignore x)) value)
(let ((count 0)) (defun %cf-nested () (incf count)))
(%cf-toplevel-undefined 1 \"two\")"))))
    (check (equal names '(%cf-undefined %cf-toplevel-undefined)))
    (check (equal (rest values) '(t nil))))
  ;; Within one unit, a file may call what a later file defines.
  (let ((first (%write-source "first.lisp" "(in-package #:miser-internal/tests/lisp/compiler)
(defun %cf-first () (%cf-second))"))
        (second (%write-source "second.lisp" "(in-package #:miser-internal/tests/lisp/compiler)
(defun %cf-second () 2)")))
    (check (null (%undefined-functions (lambda ()
                                         (with-compilation-unit ()
                                           (compile-file first)
                                           (compile-file second))))))
    (check (equal (%undefined-functions (lambda () (compile-file first))) '(%cf-second)))))

(defmacro %frame-locals ()
  "Return the lexical variables that the frame of the function around the form
shows, which only code compiled at DEBUG 3 records."
  '(miser-debug:call-with-debugging-environment
    (lambda () (miser-debug:frame-locals (first (miser-debug:compute-backtrace))))
    :skip 0))

(deftest file-policies
  ;; An optimize proclamation in a file applies to the rest of the file and
  ;; ends with it, when the file is compiled and when it is loaded. The other
  ;; proclamations of the same DECLAIM stay in effect.
  (let ((policy (miser-internal/kernel/primitives:%global-policy))
        (source (%write-source "policy.lisp" "(in-package #:miser-internal/tests/lisp/compiler)
(defun %policy-before (x) (list x (%frame-locals)))
(declaim (special *%policy-special*) (optimize (debug 3)) (inline %policy-inline))
(defun %policy-after (x) (list x (%frame-locals)))
(defun %policy-inline (x) (list x))")))
    (let ((tape (compile-file source)))
      (check (equal (miser-internal/kernel/primitives:%global-policy) policy))
      ;; Forget what compiling proclaimed, so that only loading proclaims it.
      (setf (symbol-plist '*%policy-special*) '()
            (symbol-plist '%policy-inline) '())
      (check (load tape)))
    (check (equal (miser-internal/kernel/primitives:%global-policy) policy))
    (check (equal (%policy-before 5) '(5 nil)))
    (check (equal (%policy-after 5) '(5 ((:name x :id 0 :value 5)))))
    (check (miser-internal/kernel/primitives:%global-special-p '*%policy-special*))
    (check (eq (miser-internal/kernel/primitives:%global-inline '%policy-inline) 'inline))
    (check (load source))
    (check (equal (miser-internal/kernel/primitives:%global-policy) policy))
    (check (equal (%policy-after 5) '(5 ((:name x :id 0 :value 5)))))
    ;; Outside a file, PROCLAIM and DECLAIM change the global policy.
    (unwind-protect
         (progn
           (proclaim '(optimize (debug 3)))
           (check (eql (miser-internal/compiler/env:policy nil 'debug) 3))
           (eval '(declaim (optimize (debug 0))))
           (check (eql (miser-internal/compiler/env:policy nil 'debug) 0)))
      (miser-internal/kernel/primitives:%set-global-policy policy))))

(deftest compilation-policy
  (let ((initial (miser-internal/kernel/primitives:%global-policy))
        (calls 0))
    (check (equal
            (multiple-value-list
             (miser-ext:with-compilation-policy ((progn (incf calls) '((debug . 3) (speed . 1))))
               (catch 'done
                 (miser-ext:with-compilation-policy (nil)
                   (proclaim '(optimize (debug 0)))
                   (throw 'done nil)))
               (miser-ext:with-compilation-policy ('((speed . 2)))
                 (values (miser-internal/compiler/env:policy nil 'debug)
                         (miser-internal/compiler/env:policy nil 'speed)))))
            '(3 2)))
    (check (= calls 1))
    (check (equal (miser-internal/kernel/primitives:%global-policy) initial))
    (check (handler-case (miser-ext:with-compilation-policy ('((debug . 4))) nil)
             (type-error (condition) (equal (type-error-datum condition) '(debug . 4)))))))

(deftest compiling-strings
  (let ((*package* (find-package '#:cl-user))
        (*a* 0)
        (*b* 0))
    ;; The macro's compile-time effect precedes the next read, but the
    ;; load-time assignment must not happen until after the last read.
    (check (equal
            (multiple-value-list
             (miser-ext:compile-and-load-string
              "(in-package #:miser-internal/tests/lisp/compiler)
(macrolet ((compile-only (form) `(eval-when (:compile-toplevel) ,form)))
  (compile-only (setq *a* 40)))
(eval-when (:load-toplevel :execute) (setq *a* 2))
(defun %string-caller () (%string-probe))
(defun %string-probe () (+ #.*a* (load-time-value (progn (incf *b*) *a*))))"))
            '(t nil nil)))
    (check (eq *package* (find-package '#:cl-user)))
    (check (= 42 (%string-caller)))
    (setq *a* 100)
    (check (= 42 (%string-caller)))
    (check (= 1 *b*))))

(deftest string-compilation-bindings
  (let* ((package (find-package '#:miser-internal/tests/lisp/compiler))
         (*package* package)
         (*readtable* (copy-readtable nil))
         (path (merge-pathnames "unsaved.lisp" *directory*))
         (*a* nil)
         (*b* nil))
    (miser-ext:with-compilation-policy ('((debug . 1)))
      (miser-ext:compile-and-load-string
       "(eval-when (:compile-toplevel)
  (set-syntax-from-char #\\! #\\')
  (proclaim '(optimize (debug 3)))
  (setq *a* (list *compile-file-pathname* *compile-file-truename*)))
(setq *b* (list !ok *load-pathname* *load-truename* *package*
                (get-macro-character #\\!) (miser-internal/compiler/env:policy nil 'debug)))
(set-syntax-from-char #\\! #\\')
(proclaim '(optimize (debug 0)))
(in-package #:cl-user)" :pathname path)
      (check (equal *a* (list path nil)))
      (check (equal *b* (list 'ok path nil package nil 1)))
      (check (eq *package* package))
      (check (null (get-macro-character #\!)))
      (check (= 1 (miser-internal/compiler/env:policy nil 'debug))))))

(deftest string-source-locations
  (let* ((*package* (find-package '#:miser-internal/tests/lisp/compiler))
         (*error-output* (make-broadcast-stream))
         (miser-ext:*source-tracking-translations* (list (cons (truename ".") "portable/")))
         (name "swank-buffer:23:11:sample.lisp")
         (path (merge-pathnames "sample.lisp" (truename ".")))
         (text (format nil "; ~C~%(progn (defun %string-undefined ()
                #+miser `(result ,(%string-missing 5)))
              (setq *a* (multiple-value-list (miser-ext:compiler-source-location))))"
                       (code-char #x3bb)))
         (call (search "(%string-missing" text))
         (warning-location nil)
         (warning-file nil)
         (*a* nil))
    (flet ((capture (condition)
             (setq warning-location (multiple-value-list (miser-ext:compiler-source-location))
                   warning-file (miser-internal/compiler/ir:undefined-function-warning-file
                                 condition))))
      (handler-bind ((miser-internal/compiler/ir:undefined-function-warning #'capture))
        (check (equal (multiple-value-list
                       (miser-ext:compile-and-load-string text :source-name name))
                      '(t t nil)))
        (check (equal warning-location (list name call)))
        (check (null warning-file))
        (check (equal (multiple-value-list (miser-ext:definition-source '%string-undefined))
                      (list name (search "(defun" text))))
        (check (equal *a* (list name (search "(setq" text))))
        (with-compilation-unit ()
          (miser-ext:compile-and-load-string text :source-name name :pathname path))
        (check (equal warning-location (list name call)))
        (check (equal warning-file "portable/sample.lisp"))
        (let ((*load-pathname* (pathname "outer.lisp")))
          (miser-ext:compile-and-load-string text)
          (check (equal warning-location (list nil call))))
        (let ((miser-ext:*source-tracking-policy* nil))
          (miser-ext:compile-and-load-string text :source-name name)
          (check (equal warning-location (list name nil))))))))

(deftest undefined-function-locations
  ;; Report the first reference in the unit. A call introduced by a macro
  ;; belongs to the macro use, not the definition that contains it.
  (let ((*package* (find-package '#:miser-internal/tests/lisp/compiler))
        (text "(defun %location-probe ()
  (macrolet ((missing () (list '%generated-missing)))
    (list (missing) (function %missing-object))))")
        (locations '()))
    (handler-bind ((miser-internal/compiler/ir:undefined-function-warning
                     (lambda (condition)
                       (push (multiple-value-list (miser-ext:compiler-source-location)) locations)
                       (muffle-warning condition))))
      (with-compilation-unit ()
        (miser-ext:compile-and-load-string text :source-name "first")
        (miser-ext:compile-and-load-string "(defun %again () (%generated-missing 1))"
                                           :source-name "second")
        (check (null locations))))
    (check (equal (nreverse locations)
                  (list (list "first" (search "(missing)" text))
                        (list "first" (search "(function" text)))))))

(deftest nested-reader-locations
  (let* ((*package* (find-package '#:miser-internal/tests/lisp/compiler))
         (*a* (format nil "(setq *b* t) #|~C|# )" (code-char #x3bb)))
         (*b* nil)
         (path (%write-source "reader-error.lisp" *a*)))
    (flet ((location (form)
             (handler-bind ((reader-error
                              (lambda (condition)
                                (declare (ignore condition))
                                (return-from location
                                  (multiple-value-list (miser-ext:compiler-source-location))))))
               (miser-ext:compile-and-load-string
                (format nil "(eval-when (:compile-toplevel) ~A)" form) :source-name "outer"))))
      (check (equal (location "(miser-ext:compile-and-load-string *a* :source-name \"inner\")")
                    (list "inner" (1- (length *a*)))))
      (check (null *b*))
      (check (equal (location (format nil "(compile-file ~S)" path))
                    (list (namestring path) (1- (length (miser-ext:string-to-octets *a*)))))))))

(defvar *%concatenated* '()
  "What the concatenated tapes of CONCATENATED-TAPES record, latest first.")

(deftest concatenated-tapes
  (let* ((first (compile-file (%write-source "cat-first.lisp" "(in-package #:miser-internal/tests/lisp/compiler)
(declaim (optimize (debug 3)))
(push (list :first (package-name *package*)) *%concatenated*)
(in-package #:cl-user)")))
         (second (compile-file (%write-source "cat-second.lisp"
                                              "(push (list :second (package-name *package*)
            (miser-internal/compiler/env:policy nil 'debug))
      miser-internal/tests/lisp/compiler::*%concatenated*)")))
         (both (miser-ext:concatenate-tapes (merge-pathnames "cat-both" *directory*)
                                            (list first second) :if-exists :supersede))
         (*package* (find-package '#:keyword)))
    (check (equal (pathname-type both) "tape"))
    (setq *%concatenated* '())
    (load both)
    ;; Each tape starts in the package and with the policy that LOAD bound, as
    ;; if loaded alone.
    (check (equal (reverse *%concatenated*)
                  '((:first "MISER-INTERNAL/TESTS/LISP/COMPILER") (:second "KEYWORD" 1))))
    (check (eq *package* (find-package '#:keyword)))
    ;; A concatenation can be concatenated again.
    (let ((three (miser-ext:concatenate-tapes (merge-pathnames "cat-three.tape" *directory*)
                                              (list both first) :if-exists :supersede)))
      (setq *%concatenated* '())
      (load three)
      (check (equal (mapcar 'first (reverse *%concatenated*)) '(:first :second :first)))
      (flet ((fails (thunk) (handler-case (progn (funcall thunk) nil) (error () t))))
        (check (fails (lambda () (miser-ext:concatenate-tapes three (list three)
                                                              :if-exists :supersede))))
        (check (handler-case (progn (miser-ext:concatenate-tapes
                                     (merge-pathnames "cat-bad" *directory*)
                                     (list first (merge-pathnames "cat-first.lisp" *directory*))
                                     :if-exists :supersede)
                                    nil)
                 (miser-ext:invalid-tape () t)))
        ;; Bytes after the last tape that start no tape are an error.
        (with-open-file (out three :direction :output :element-type '(unsigned-byte 8)
                                   :if-exists :append)
          (write-byte 0 out))
        (check (fails (lambda () (load three))))))))

(defun %file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun %retape (from to abi version)
  "Copy the tape FROM to TO with a header that names ABI and VERSION, and return
TO."
  (let* ((octets (%file-octets from))
         (body (subseq octets (miser-internal/compiler/load::%tape-header-end octets 0 from)))
         (header (miser-internal/compiler/tape::%call-with-output
                  (lambda ()
                    (loop :for char :across miser-internal/compiler/load:*tape-magic*
                          :do (miser-internal/compiler/tape::%byte (char-code char)))
                    (miser-internal/compiler/tape::%uint miser-internal/compiler/load:+tape-version+)
                    (miser-internal/compiler/tape::%uint abi)
                    (miser-internal/compiler/tape::%text version))
                  64)))
    (with-open-file (out to :direction :output :element-type '(unsigned-byte 8)
                            :if-exists :supersede)
      (write-sequence header out)
      (write-sequence body out))
    to))

(deftest tapes-belong-to-their-miser
  ;; A tape's header names the ABI and the version of the Miser that wrote it,
  ;; and no other Miser loads it.
  (let* ((source (compile-file (%write-source "own.lisp" "(defun %own-tape () 'own)")))
         (abi miser-internal/compiler/load:+tape-abi-fingerprint+)
         (version (lisp-implementation-version))
         (same (%retape source (merge-pathnames "same.tape" *directory*) abi version)))
    (check (load same))
    (dolist (other (list (%retape source (merge-pathnames "other-abi.tape" *directory*)
                                  (logxor abi 1) version)
                         (%retape source (merge-pathnames "other-version.tape" *directory*)
                                  abi (concatenate 'string version ".1"))))
      (let ((condition (handler-case (progn (load other) nil)
                         (miser-ext:invalid-tape (condition) condition))))
        (check (typep condition 'file-error))
        (check (file-error-pathname condition)))
      (check (handler-case (progn (miser-ext:concatenate-tapes
                                   (merge-pathnames "joined" *directory*) (list same other)
                                   :if-exists :supersede)
                                  nil)
               (miser-ext:invalid-tape () t)))))
  ;; A file of type tape is loaded as a tape, whatever its first bytes.
  (let ((damaged (%write-source "damaged.tape" "(defun %damaged-tape () 'source)")))
    (check (handler-case (progn (load damaged) nil)
             (miser-ext:invalid-tape () t)))
    (check (not (fboundp '%damaged-tape)))))

(defvar *%captured-source-loc* nil)

(deftest compiler-source-location-and-map-readtable
  ;; Outside compilation, compiler-source-location returns (values nil nil).
  (check (equal (multiple-value-list (miser-ext:compiler-source-location)) '(nil nil)))
  ;; Inside compile-file, compiler-source-location reports file and byte offset.
  (let ((source (%write-source "src-loc.lisp" "(in-package #:miser-internal/tests/lisp/compiler)
(eval-when (:compile-toplevel)
  (setq *%captured-source-loc* (multiple-value-list (miser-ext:compiler-source-location))))")))
    (setq *%captured-source-loc* nil)
    (compile-file source)
    (check (stringp (first *%captured-source-loc*)))
    (check (integerp (second *%captured-source-loc*)))
    (check (> (second *%captured-source-loc*) 0)))
  ;; The file offset of a deferred warning counts bytes, not characters.
  (let ((source (%write-source "undef-loc.lisp"
                               (format nil "; ~C~%(in-package #:miser-internal/tests/lisp/compiler)
(defun %undef-loc-target () (list (%definitely-missing-fn 1)))" (code-char #x3bb))))
        (captured nil))
    (handler-bind ((miser-internal/compiler/ir:undefined-function-warning
                     (lambda (w)
                       (check (equal (miser-internal/compiler/ir:undefined-function-warning-file w)
                                     (namestring source)))
                       (setq captured (multiple-value-list (miser-ext:compiler-source-location)))
                       (muffle-warning w))))
      (compile-file source))
    (check (equal (first captured) (namestring source)))
    (check (equal (apply '%source-head captured) '(%definitely-missing-fn 1))))
  ;; dynamic-usage returns (values used held) with positive integers.
  (multiple-value-bind (used held) (miser-ext:dynamic-usage)
    (check (and (integerp used) (> used 0)))
    (check (and (integerp held) (> held 0))))
  ;; map-readtable enumerates macro and dispatch characters without groveling.
  (let ((rt (copy-readtable nil))
        (seen '())
        (hash-entry nil))
    (set-macro-character (code-char #x03BB) (lambda (s c) (declare (ignore s c)) 'lambda) nil rt)
    (miser-ext:map-readtable
     (lambda (ch fn ntp disp alist)
       (declare (ignore fn ntp))
       (push ch seen)
       (when (char= ch #\#)
         (setq hash-entry (list disp alist))))
     rt)
    (check (member #\( seen :test 'char=))
    (check (member #\# seen :test 'char=))
    (check (member (code-char #x03BB) seen :test 'char=))
    (check (first hash-entry))
    (check (assoc #\' (second hash-entry) :test 'char=))))

(deftest sequence-scan-load-time-value
  ;; Open-coded FIND-IF / SOME / EVERY must evaluate LOAD-TIME-VALUE inside a
  ;; literal predicate exactly once, not once per branch.
  (let ((*a* 0))
    (let ((fn-find (compile nil '(lambda (seq)
                                   (find-if (lambda (x) (eql x (load-time-value (incf *a*)))) seq))))
          (fn-some (compile nil '(lambda (seq)
                                   (some (lambda (x) (and (eql x (load-time-value (incf *a*))) x)) seq))))
          (fn-every (compile nil '(lambda (seq)
                                    (every (lambda (x) (eql x (load-time-value (incf *a*)))) seq)))))
      (check (= *a* 3))
      (check (eql (funcall fn-find '(0 1 2)) 1))
      (check (eql (funcall fn-find #(0 1 2)) 1))
      (check (eql (funcall fn-some '(0 2 3)) 2))
      (check (eql (funcall fn-some #(0 2 3)) 2))
      (check (funcall fn-every '(3 3)))
      (check (funcall fn-every #(3 3)))
      (check (not (funcall fn-every '(3 4))))
      (check (= *a* 3)))
    ;; Also inside globally inlined functions under (OPTIMIZE (DEBUG 3)).
    ;; DEFUN evaluates once (4), and the inlined CALLER evaluates once (5) shared across both branches.
    (eval '(declaim (inline %debug3-find-ltv)))
    (eval '(defun %debug3-find-ltv (seq)
             (declare (optimize (debug 3)))
             (find-if (lambda (x) (eql x (load-time-value (incf *a*)))) seq)))
    (let ((caller (compile nil '(lambda (seq)
                                  (declare (optimize (debug 3)))
                                  (%debug3-find-ltv seq)))))
      (check (= *a* 5))
      (check (eql (funcall caller '(0 4 5)) 5))
      (check (eql (funcall caller #(0 4 5)) 5))
      (check (= *a* 5)))))

(deftest type-conflict-warnings
  (let ((warnings '())
        (*error-output* (make-broadcast-stream))
        (form '(lambda (a b)
                 (declare (double-float a b))
                 (let ((x (+ a b))) (declare (fixnum x)) x))))
    (multiple-value-bind (fn warnings-p failure-p)
        (handler-bind ((miser-ext:type-conflict-warning (lambda (w) (push w warnings))))
          (compile nil form))
      (check (and warnings-p failure-p (= 1 (length warnings))))
      (let ((w (first warnings)))
        (check (eq (miser-ext:type-conflict-warning-derived-type w) 'double-float))
        (check (eq (miser-ext:type-conflict-warning-declared-type w) 'fixnum))
        (check (eq (miser-ext:type-conflict-warning-variable w) 'x))
        (check (eq (miser-ext:type-conflict-warning-context w) ':binding)))
      (check (handler-case (progn (funcall fn 1d0 2d0) nil)
               (type-error (e) (and (eql 3d0 (type-error-datum e))
                                    (eq 'fixnum (type-error-expected-type e)))))))
    (multiple-value-bind (fn warnings-p failure-p)
        (handler-bind ((miser-ext:type-conflict-warning #'muffle-warning)) (compile nil form))
      (check (and (functionp fn) (not warnings-p) (not failure-p))))
    (let ((source (%write-source "type-conflict.lisp"
                                 "(defun assign (x) (declare (fixnum x)) (setq x 1d0))")))
      (multiple-value-bind (output warnings-p failure-p)
          (handler-bind ((miser-ext:type-conflict-warning (lambda (w) (push w warnings))))
            (compile-file source :verbose nil :print nil))
        (check (and output warnings-p failure-p (= 2 (length warnings))))
        (let ((w (first warnings)))
          (check (eq (miser-ext:type-conflict-warning-context w) ':assignment))
          (check (equal (miser-ext:type-conflict-warning-file w) (namestring source)))
          (check (eql 0 (miser-ext:type-conflict-warning-position w))))))))

(deftest guarded-type-conflicts
  ;; RETURN-FROM emits a second copy of the cleanup. The copy that
  ;; sees a character is unreachable; the other one sees 42.
  (multiple-value-bind (fn warnings-p failure-p)
      (compile nil '(lambda ()
                      (let ((x 42))
                        (block out
                          (unwind-protect
                               (when (characterp x)
                                 (setq x #\a)
                                 (return-from out x))
                            (the fixnum x)))
                        x)))
    (check (not (or warnings-p failure-p)))
    (check (= 42 (funcall fn))))
  ;; Checking a saved predicate can rule out one of its outcomes.
  (multiple-value-bind (fn warnings-p failure-p)
      (compile nil '(lambda (x)
                      (declare (integer x))
                      (let ((ok (typep x 'fixnum)))
                        (when (the null ok) (the string x)))))
    (check (not (or warnings-p failure-p)))
    (check (null (funcall fn (1+ most-positive-fixnum))))
    (check (%signals-type-error-p (lambda () (funcall fn 1)) t 'null)))
  (multiple-value-bind (fn warnings-p failure-p)
      (compile nil '(lambda (s)
                      (declare (string s))
                      (cond ((simple-string-p s) 1)
                            ((miser-internal/arrays/storage:header-p s) 2)
                            (t (the fixnum s)))))
    (check (not (or warnings-p failure-p)))
    (check (= 1 (funcall fn "abc")))
    (check (= 2 (funcall fn (make-array 3 :element-type 'character :fill-pointer 1)))))
  (let ((name (gensym "PARSE"))
        (predicate (gensym "IS-STRING"))
        (nonempty (gensym "NONEMPTY"))
        (kind (gensym "KIND")))
    (proclaim `(ftype (function (string) fixnum) ,name))
    (proclaim `(ftype (function (t) boolean) ,predicate))
    (compile name '(lambda (s) (length s)))
    (compile predicate '(lambda (x) (stringp x)))
    (compile nonempty '(lambda (x) (plusp (length x))))
    (compile kind '(lambda (x) (if (stringp x) 1 0)))
    (dolist (body `((typecase x (string (,name x)) (fixnum (1+ x)))
                    (typecase x
                      ((and (satisfies ,predicate) (satisfies ,nonempty)) (,name x))
                      (fixnum (1+ x)))
                    (let ((ok (typep x '(and (integer 0 10) (satisfies ,predicate)))))
                      (if ok (,name x) (1+ x)))
                    (if (or (,predicate x) (< x 0)) (,name x) (1+ x))
                    (if (= (,kind x) 1) (,name x) (1+ x))))
      (multiple-value-bind (fn warnings-p failure-p)
          (compile nil `(lambda () (let ((x 42)) ,body)))
        (check (not (or warnings-p failure-p)))
        (check (= 43 (funcall fn)))))))

(deftest value-guarded-assertions
  ;; Inlining can expose both a constant selector and a conflicting
  ;; assertion in an arm the selector never takes.
  (let ((range (gensym "BY-RANGE"))
        (mode (gensym "BY-MODE")))
    (proclaim `(inline ,range ,mode))
    (eval `(defun ,range (tag x)
             (etypecase tag
               ((unsigned-byte 8) (the string x))
               (integer (the fixnum x)))))
    (eval `(defun ,mode (x &key (kind ':fixnum))
             (ecase kind (:string (the string x)) (:fixnum (the fixnum x)))))
    (dolist (form `((lambda () (,range -1 42))
                    (lambda () (,range 1000 42))
                    (lambda () (,range ,(ash 1 64) 42))
                    (lambda () (,mode 42))
                    (lambda () (let ((x 42)) (if (oddp x) (the string x) x)))
                    (lambda () (declare (notinline oddp))
                      (let ((x 42)) (if (oddp x) (the string x) x)))))
      (multiple-value-bind (fn warnings-p failure-p) (compile nil form)
        (check (not (or warnings-p failure-p)))
        (check (= 42 (funcall fn)))))))

(deftest impossible-checks
  ;; The first check signals. A later assertion cannot be reached
  ;; through it, even if its inferred input would have the wrong type.
  (let ((big (1+ most-positive-fixnum)))
    (multiple-value-bind (fn warnings-p failure-p)
        (compile nil '(lambda (x)
                        (declare (integer x))
                        (unless (typep x 'fixnum)
                          (let ((y (the (unsigned-byte 8) x))) (the string y)))))
      (check (not (or warnings-p failure-p)))
      (check (null (funcall fn 1)))
      (check (%signals-type-error-p (lambda () (funcall fn big)) big '(unsigned-byte 8))))
    (multiple-value-bind (fn warnings-p failure-p)
        (compile nil '(lambda (x)
                        (declare (integer x))
                        (let ((ok (typep x 'fixnum)))
                          (when (the fixnum ok) (the string x)))))
      (check (not (or warnings-p failure-p)))
      (check (%signals-type-error-p (lambda () (funcall fn 1)) t 'fixnum))
      (check (%signals-type-error-p (lambda () (funcall fn big)) nil 'fixnum)))))

(deftest proclaimed-function-types
  (let ((name (gensym "PROCLAIMED"))
        (*error-output* (make-broadcast-stream))
        (warnings '()))
    (proclaim `(ftype (function (double-float) (values double-float symbol)) ,name))
    (compile name '(lambda (x) (values (+ x 1d0) 'extra)))
    (check (equal (multiple-value-list (funcall name 2d0)) '(3d0 extra)))
    (check (%signals-type-error-p (lambda () (funcall name 1)) 1 'double-float))
    (let ((caller (compile nil `(lambda (x) (+ (,name x) 1d0)))))
      (check (= 4d0 (funcall caller 2d0)))
      ;; The current binding need not have been compiled with this FTYPE.
      (setf (symbol-function name) (lambda (x) (declare (ignore x)) 1))
      (check (%signals-type-error-p (lambda () (funcall caller 2d0)) 1 'double-float))
      ;; Even a checked return may establish a different class.
      (setf (symbol-function name) (lambda (x) (the fixnum (truncate x))))
      (check (%signals-type-error-p (lambda () (funcall caller 2d0)) 2 'double-float)))
    (handler-bind ((miser-ext:type-conflict-warning (lambda (w) (push w warnings))))
      (check (nth-value 2 (compile nil `(lambda () (,name #\a)))))
      (check (nth-value 2 (compile name '(lambda (x) (declare (ignore x)) 42)))))
    (check (equal (mapcar #'miser-ext:type-conflict-warning-context warnings) '(:result :argument)))
    (check (every (lambda (w) (eq name (miser-ext:type-conflict-warning-function w))) warnings))
    (check (eql 1 (miser-ext:type-conflict-warning-argument (second warnings))))
    (check (%signals-type-error-p (lambda () (funcall name 1d0)) 42 'double-float))
    ;; A shared return check can also be reached with more than one value.
    (compile name '(lambda (x)
                     (block done
                       (when (zerop x) (return-from done (values x 'extra)))
                       (+ x 1d0))))
    (let ((forward (compile nil `(lambda (x) (,name x)))))
      (check (equal (multiple-value-list (funcall forward 0d0)) '(0d0 extra)))
      (check (equal (multiple-value-list (funcall forward 2d0)) '(3d0)))))
  (eval '(declaim (inline %inline-ftype)
                  (ftype (function (character) fixnum) %inline-ftype)))
  (eval '(defun %inline-ftype (c) (declare (ignore c)) 7))
  (let ((caller (compile nil '(lambda (x) (%inline-ftype x)))))
    (check (= 7 (funcall caller #\x)))
    (check (%signals-type-error-p (lambda () (funcall caller 1)) 1 'character))))

(deftest ftype-derived-types
  (eval '(deftype %any-datum () 't))
  (eval '(deftype %unary-op () '(function (list &key &allow-other-keys) list)))
  (eval '(deftype %tagged-result () '(values fixnum symbol &optional)))
  (eval '(deftype %arrow (args &optional values) `(function ,args ,@(when values (list values)))))
  (let ((setter (gensym "SET-OP"))
        (maybe (gensym "MAYBE-OP"))
        (arrow (gensym "ARROW"))
        (warnings '()))
    (proclaim `(ftype (function ((%unary-op) symbol) (%unary-op)) ,setter))
    (proclaim `(ftype (function (symbol (or null %unary-op))
                                (values %unary-op &optional))
                      ,maybe))
    (proclaim `(ftype (%arrow (%any-datum fixnum) %tagged-result) ,arrow))
    (compile setter '(lambda (fn name &optional extra)
                       (declare (ignore name extra))
                       fn))
    (compile maybe '(lambda (name &optional default)
                      (declare (ignore name))
                      (or default #'identity)))
    (compile arrow '(lambda (ignored n)
                      (declare (ignore ignored))
                      (values (1+ n) 'ok)))
    (let ((sample (lambda (clauses &key &allow-other-keys) clauses)))
      (check (eq sample (funcall setter sample 'tag)))
      (check (eq sample (funcall maybe 'tag sample)))
      (check (functionp (funcall maybe 'tag nil))))
    (check (%signals-type-error-p (lambda () (funcall setter 42 'tag)) 42 'function))
    (check (%signals-type-error-p (lambda () (funcall maybe 'tag 42)) 42 '(or null function)))
    (check (equal (multiple-value-list (funcall arrow "anything" 4)) '(5 ok)))
    (check (%signals-type-error-p (lambda () (funcall arrow 'ok 'bad)) 'bad 'fixnum))
    (handler-bind ((miser-ext:type-conflict-warning
                     (lambda (w) (push w warnings) (muffle-warning w))))
      (compile nil `(lambda () (,setter 42 'tag))))
    (check (and (= 1 (length warnings))
                (eq setter (miser-ext:type-conflict-warning-function (first warnings)))
                (eql 1 (miser-ext:type-conflict-warning-argument (first warnings))))))
  ;; Conses and negations containing compound FUNCTION types remain checkable
  ;; without rejecting functions of other signatures under NOT.
  (let ((pair-check (compile nil '(lambda (x) (first (list (the (cons symbol %unary-op) x))))))
        (not-op (compile nil '(lambda (x) (first (list (the (not %unary-op) x))))))
        (not-str-or-op (compile nil '(lambda (x) (first (list (the (not (or string %unary-op)) x))))))
        (double-neg (compile nil '(lambda (x) (first (list (the (not (not %unary-op)) x))))))
        (bad-pair (cons 'k 3))
        (bad-str "bad"))
    (check (equal (car (funcall pair-check (cons 'k #'identity))) 'k))
    (check (%signals-type-error-p (lambda () (funcall pair-check bad-pair))
                                  bad-pair '(cons symbol function)))
    (check (eq #'car (funcall not-op #'car)))
    (check (eq #'car (funcall not-str-or-op #'car)))
    (check (%signals-type-error-p (lambda () (funcall not-str-or-op bad-str))
                                  bad-str '(not string)))
    (check (eq #'car (funcall double-neg #'car)))
    (check (%signals-type-error-p (lambda () (funcall double-neg 3))
                                  3 '(not (not function))))))

(deftest ftype-expander-names
  (let ((source (%write-source "ftype-expanders.lisp"
                               "(in-package #:miser-internal/tests/lisp/compiler)
(declaim (ftype (function (fixnum fixnum) fixnum) %ftype-add))
(defun %ftype-add (x y) (+ x y))
(define-compiler-macro %ftype-add (x y) (list '+ x y))
(deftype %ftype-add () 'cons)
(defun %ftype-expanded (x) (%ftype-add x 1))")))
    (multiple-value-bind (out warnings-p failure-p) (compile-file source :verbose nil :print nil)
      (check (not (or warnings-p failure-p)))
      (load out))
    (check (= 4 (funcall '%ftype-expanded 3)))
    (check (typep '(a) '%ftype-add))
    (check (%signals-type-error-p (lambda () (funcall (symbol-function '%ftype-add) 1d0 2))
                                  1d0 'fixnum)))
  (let ((name (gensym "READER")))
    (proclaim `(ftype (function (cons) fixnum) ,name))
    (compile name '(lambda (cell) (car cell)))
    (eval `(define-setf-expander ,name (cell)
             (let ((tmp (gensym)) (new (gensym)))
               (values (list tmp) (list cell) (list new)
                       (list 'setf (list 'car tmp) new) (list 'car tmp)))))
    (let ((write (compile nil `(lambda (cell) (setf (,name cell) 17) (,name cell))))
          (shadow (compile nil `(lambda (x) (macrolet ((,name (y) (list 'list y))) (,name x))))))
      (check (= 17 (funcall write (list 0))))
      (check (equal '(3) (funcall shadow 3)))))
  (let ((name (gensym "EXPANDER")))
    (proclaim `(ftype (function (fixnum fixnum) fixnum) ,name))
    (eval `(defmacro ,name () 7))
    (check (= 7 (eval `(,name))))
    (compile name '(lambda (form env) (declare (ignore form env)) '(quote expanded)))
    (check (eq 'expanded (eval `(,name))))))

(deftest ftype-entry-and-assignment
  (let ((name (gensym "GROW")))
    (proclaim `(ftype (function (fixnum) integer) ,name))
    (compile name '(lambda (x) (dotimes (i 100 x) (setq x (* x 2)))))
    (check (= (ash 1 100) (funcall name 1)))
    (check (%signals-type-error-p (lambda () (funcall name 1d0)) 1d0 'fixnum))
    ;; A local TYPE declaration, unlike an input constraint, covers SETQ.
    (compile name '(lambda (x) (declare (fixnum x)) (setq x (* x 2))))
    (check (%signals-type-error-p (lambda () (funcall name (ash 1 60))) (ash 1 61) 'fixnum)))
  (let ((name (gensym "CHANGE")))
    (proclaim `(ftype (function (fixnum) string) ,name))
    (proclaim `(inline ,name))
    (eval `(defun ,name (x) (setq x "changed") x))
    (multiple-value-bind (caller warnings-p failure-p)
        (compile nil `(lambda (x)
                        (flet ((change (y) (,name y)))
                          (declare (inline change))
                          (change x))))
      (check (not (or warnings-p failure-p)))
      (check (string= "changed" (funcall caller 1)))
      (check (%signals-type-error-p (lambda () (funcall caller 1d0)) 1d0 'fixnum))))
  ;; Even a default can assign X before the body runs.
  (let ((name (gensym "DEFAULT")))
    (proclaim `(ftype (function (fixnum) string) ,name))
    (compile name '(lambda (x &optional (y (setq x "default")))
                     (declare (ignore y))
                     x))
    (check (string= "default" (funcall name 1)))
    (check (%signals-type-error-p (lambda () (funcall name 1d0)) 1d0 'fixnum))))

(deftest ftype-inline-arity
  (let ((name (gensym "MISMATCH"))
        (warnings '()))
    (proclaim `(inline ,name))
    (proclaim `(ftype (function (fixnum fixnum) t) ,name))
    (handler-bind ((ir:ftype-arity-warning
                     (lambda (w)
                       (push (ir:ftype-arity-warning-context w) warnings)
                       (muffle-warning w))))
      (eval `(defun ,name (x) x))
      (let ((caller (compile nil `(lambda (x) (,name x)))))
        (check (equal warnings '(:call :definition)))
        (check (eq 'value (funcall (symbol-function name) 'value)))
        (check (eq 'value (funcall caller 'value))))
      (setq warnings nil)
      (compile name '(lambda (&optional x) x))
      (compile name '(lambda (x &key y) (list x y)))
      (check (equal warnings '(:definition :definition))))))

(deftest ftype-positional-inputs
  (let ((name (gensym "OPTIONAL")))
    (proclaim `(ftype (function (t fixnum) t) ,name))
    (compile name '(lambda (x &optional (y 'default))
                     (declare (optimize (safety 3)) (ignore x))
                     y))
    (check (= 3 (funcall name nil 3)))
    (check (eq 'default (funcall name nil)))
    (check (%signals-type-error-p (lambda () (funcall name nil 'bad)) 'bad 'fixnum))
    ;; The supplied-p flag has no argument position. A later default
    ;; may overwrite the checked input, but cannot hide a bad argument.
    (compile name '(lambda (&optional (x nil xp) y (z (setq y 'changed)))
                     (declare (ignore x z))
                     (list xp y)))
    (check (equal '(t changed) (funcall name nil 3)))
    (check (%signals-type-error-p (lambda () (funcall name nil nil)) nil 'fixnum))
    (compile name '(lambda (x &optional y) (declare (optimize (safety 0)) (ignore x)) y))
    (check (eq 'unchecked (funcall name nil 'unchecked))))
  (let ((name (gensym "REST")))
    (proclaim `(ftype (function (symbol fixnum symbol (integer 0 9)) t) ,name))
    (compile name '(lambda (&rest args) args))
    (check (equal '(:a 2 :a 3) (apply name '(:a 2 :a 3))))
    (check (%signals-type-error-p (lambda () (apply name '(:a 2 :a 10))) 10 '(integer 0 9)))
    ;; A duplicate keyword is ignored for binding, not for the contract.
    (compile name '(lambda (&key a) a))
    (check (= 2 (funcall name :a 2 :a 3)))
    (check (%signals-type-error-p (lambda () (funcall name :a 2 :a 10)) 10 '(integer 0 9)))))

(deftest ftype-inline-policy
  (let ((name (gensym "INLINE"))
        (helper (gensym "HELPER")))
    (proclaim `(inline ,name))
    (proclaim `(ftype (function (fixnum t) (values fixnum symbol)) ,name))
    (compile helper '(lambda (x) (values x 'extra)))
    (eval `(defun ,name (x y) (declare (ignore x)) (,helper y)))
    ;; Use the caller's policy but not its local definition of HELPER.
    (let ((checked
            (miser-ext:with-compilation-policy ('((safety . 0)))
              (compile nil `(lambda (x y)
                              (declare (optimize (safety 3)))
                              (flet ((,helper (z) (values z 'shadow)))
                                (,name x y))))))
          (unchecked
            (miser-ext:with-compilation-policy ('((safety . 3)))
              (compile nil `(lambda (x y)
                              (declare (optimize (safety 0)))
                              (funcall #',name x y))))))
      (check (equal (multiple-value-list (funcall checked 1 2)) '(2 extra)))
      (check (%signals-type-error-p (lambda () (funcall checked 'bad 2)) 'bad 'fixnum))
      (check (%signals-type-error-p (lambda () (funcall checked 1 'bad)) 'bad 'fixnum))
      (check (equal (multiple-value-list (funcall unchecked 'a 'b)) '(b extra))))
    ;; Observe the ignored input before a later argument can change it.
    (dolist (case `((null (,name nil 2))
                    (character (let ((x #\a)) (,name x (setq x 2))))))
      (let ((warnings '()))
        (handler-bind ((miser-ext:type-conflict-warning
                         (lambda (w) (push w warnings) (muffle-warning w))))
          (miser-ext:with-compilation-policy ('((safety . 0)))
            (compile nil `(lambda () ,(second case)))))
        (check (= 1 (length warnings)))
        (let ((w (first warnings)))
          (check (eq ':argument (miser-ext:type-conflict-warning-context w)))
          (check (eq name (miser-ext:type-conflict-warning-function w)))
          (check (eql 1 (miser-ext:type-conflict-warning-argument w)))
          (check (eq (first case) (miser-ext:type-conflict-warning-derived-type w))))))
    ;; Even a matching declaration in an unchecked body can't discharge
    ;; the caller's input check. Only the body governs the assignment.
    (handler-bind ((miser-ext:type-conflict-warning #'muffle-warning))
      (eval `(defun ,name (x y)
               (declare (optimize (safety 0)) (fixnum x))
               (setq x 'extra)
               (values y x)))
      (let ((caller (compile nil `(lambda (x y)
                                    (declare (optimize (safety 3)))
                                    (,name x y)))))
        (check (equal (multiple-value-list (funcall caller 1 2)) '(2 extra)))
        (check (%signals-type-error-p (lambda () (funcall caller 'bad 2)) 'bad 'fixnum))
        (check (%signals-type-error-p (lambda () (funcall caller 1 'bad)) 'bad 'fixnum))))
    (eval `(defun ,name (x y)
             (declare (optimize (safety 3)) (symbol y))
             (values x y)))
    (let ((caller (compile nil `(lambda (x y)
                                  (declare (optimize (safety 0)))
                                  (,name x y)))))
      (check (equal (multiple-value-list (funcall caller 'a 'b)) '(a b)))
      (check (%signals-type-error-p (lambda () (funcall caller 1 2)) 2 'symbol)))))

(deftest ftype-inline-aux
  (let ((name (gensym "WITH-AUX")))
    (proclaim `(inline ,name))
    (proclaim `(ftype (function (fixnum) t) ,name))
    (eval `(defun ,name (x &aux (y (setq x 'changed))) (list x y)))
    (let ((fn (compile nil `(lambda (x) (,name x)))))
      (check (not (member name (miser-ext:function-callees fn))))
      (check (equal '(changed changed) (funcall fn 1)))
      (check (%signals-type-error-p (lambda () (funcall fn 'bad)) 'bad 'fixnum)))))

(deftest ftype-compound-result
  (let ((name (gensym "MULTIPLE")))
    (proclaim `(ftype (function (t) (values (integer 0 9) symbol)) ,name))
    (compile name '(lambda (n) (values n 'extra)))
    ;; The generated range checks must neither make the CHARACTER
    ;; assertion reachable nor hide the independent STRING conflict.
    (let ((types nil))
      (handler-bind ((miser-ext:type-conflict-warning
                       (lambda (w)
                         (push (miser-ext:type-conflict-warning-declared-type w) types)
                         (muffle-warning w))))
        (compile nil `(lambda (x)
                        (declare (type (integer 0 9) x))
                        (let ((y (,name x)))
                          (unless (typep y '(unsigned-byte 8)) (the character y))
                          (the string x)))))
      (check (equal '(string) types)))
    (let ((caller (compile nil `(lambda (x) (multiple-value-list (,name x))))))
      (check (equal '(5 extra) (funcall caller 5)))
      (check (%signals-type-error-p (lambda () (funcall name 10)) 10 '(integer 0 9)))
      (setf (symbol-function name) (lambda (n) (values n 'extra)))
      (check (%signals-type-error-p (lambda () (funcall caller -1)) -1 '(integer 0 9))))))

(deftest ftype-toplevel-call
  (let ((source (%write-source "ftype-call.lisp"
                               "(in-package #:miser-internal/tests/lisp/compiler)
(declaim (ftype (function (fixnum) fixnum) %ftype-called))
(%ftype-called #\\x)"))
        (*error-output* (make-broadcast-stream))
        (warnings '()))
    (multiple-value-bind (out warnings-p failure-p)
        (handler-bind ((miser-ext:type-conflict-warning (lambda (w) (push w warnings))))
          (compile-file source :verbose nil :print nil))
      (check (and out warnings-p failure-p (= 1 (length warnings))))
      (let ((w (first warnings)))
        (check (eq (miser-ext:type-conflict-warning-function w) '%ftype-called))
        (check (eql 1 (miser-ext:type-conflict-warning-argument w)))
        (check (eq 'character (miser-ext:type-conflict-warning-derived-type w)))))))

(deftest muffled-compiler-warnings
  ;; Muffled warnings must not set WARNINGS-P or FAILURE-P in COMPILE or COMPILE-FILE.
  (multiple-value-bind (fn warnings-p failure-p)
      (handler-bind ((warning #'muffle-warning))
        (compile nil '(lambda () (macrolet ((m () (warn "full") 1)) (m)))))
    (check (functionp fn))
    (check (null warnings-p))
    (check (null failure-p)))
  (let ((*error-output* (make-broadcast-stream)))
    (multiple-value-bind (fn warnings-p failure-p)
        (compile nil '(lambda () (macrolet ((m () (warn "full") 1)) (m))))
      (check (functionp fn))
      (check warnings-p)
      (check failure-p)))
  (let* ((text "(eval-when (:compile-toplevel) (warn \"compile-time-full\"))")
         (source (%write-source "muffle-warn.lisp" text)))
    (check (equal (handler-bind ((warning #'muffle-warning))
                    (multiple-value-list (miser-ext:compile-and-load-string text)))
                  '(t nil nil)))
    (multiple-value-bind (out warnings-p failure-p)
        (handler-bind ((warning #'muffle-warning))
          (compile-file source :verbose nil :print nil))
      (check (pathnamep out))
      (check (null warnings-p))
      (check (null failure-p)))
    (let ((*error-output* (make-broadcast-stream)))
      (check (equal (multiple-value-list (miser-ext:compile-and-load-string text)) '(t t t)))
      (multiple-value-bind (out warnings-p failure-p)
          (compile-file source :verbose nil :print nil)
        (check (pathnamep out))
        (check warnings-p)
        (check failure-p))))
  ;; Directly SIGNAL-ed warnings (without WARN) also set WARNINGS-P / FAILURE-P
  ;; unless a handler transfers control via MUFFLE-WARNING.
  (multiple-value-bind (fn warnings-p failure-p)
      (compile nil '(lambda () (macrolet ((m () (signal (make-condition 'simple-warning
                                                                         :format-control "sig")) 1))
                                 (m))))
    (check (functionp fn))
    (check warnings-p)
    (check failure-p))
  (multiple-value-bind (fn warnings-p failure-p)
      (handler-bind ((warning #'muffle-warning))
        (compile nil '(lambda () (macrolet ((m ()
                                              (restart-case
                                                  (signal (make-condition 'simple-warning
                                                                          :format-control "sig"))
                                                (muffle-warning () nil))
                                              1))
                                   (m)))))
    (check (functionp fn))
    (check (null warnings-p))
    (check (null failure-p))))

(deftest direct-self-calls
  ;; Deep tail self-calls (including FTYPE return types, FUNCALL #'self,
  ;; SETF functions, RETURN-FROM, and non-contified LABELS) run in constant stack.
  (let ((n 300000))
    (let ((f (gensym "SC-SUM")))
      (eval `(defun ,f (k acc) (if (zerop k) acc (,f (1- k) (+ acc k)))))
      (check (= (/ (* n (1+ n)) 2) (funcall f n 0))))
    (let ((f (gensym "SC-FTYPE")))
      (proclaim `(ftype (function (fixnum fixnum) (values fixnum symbol)) ,f))
      (eval `(defun ,f (k acc)
               (if (zerop k) (values acc ':done) (,f (1- k) (+ acc k)))))
      (check (equal (list (/ (* n (1+ n)) 2) ':done)
                    (multiple-value-list (funcall f n 0))))
      ;; Entry checks still catch mid-loop overflow to bignum.
      (let ((g (gensym "SC-OVERFLOW")))
        (proclaim `(ftype (function (fixnum fixnum) fixnum) ,g))
        (eval `(defun ,g (k x) (if (zerop k) x (,g (1- k) (* x 2)))))
        (check (%signals-type-error-p (lambda () (funcall g 70 1)) (ash 1 61) 'fixnum)))
      ;; Base-case return type mismatch still signals TYPE-ERROR after looping.
      (let ((h (gensym "SC-BAD-RET")))
        (proclaim `(ftype (function (fixnum) fixnum) ,h))
        (eval `(defun ,h (k) (if (zerop k) ':bad (,h (1- k)))))
        (check (%signals-type-error-p (lambda () (funcall h 1000)) ':bad 'fixnum))))
    (let ((f (gensym "SC-FUNCALL")))
      (eval `(defun ,f (k acc)
               (loop
                 (when (zerop k) (return-from ,f acc))
                 (return-from ,f (funcall #',f (1- k) (+ acc 1))))))
      (check (= n (funcall f n 0))))
    (let ((f (gensym "SC-SETF")))
      (eval `(defun (setf ,f) (val k)
               (if (zerop k) val (setf (,f (1- k)) (1+ val)))))
      (check (= n (funcall (fdefinition `(setf ,f)) 0 n))))
    (let ((f (gensym "SC-OPT-DEEP")))
      (eval `(defun ,f (k &optional (acc 0))
               (if (zerop k) acc (,f (1- k) (+ acc 1)))))
      (check (= n (funcall f n))))
    (let ((f (gensym "SC-OPT-FTYPE")))
      (proclaim `(ftype (function (t &optional fixnum) fixnum) ,f))
      (eval `(defun ,f (k &optional (acc 0))
               (if (zerop k) acc (,f (1- k) (+ acc 1)))))
      (check (= n (funcall f n)))))
  ;; Non-contified LABELS compiles tail self-calls as loops.
  (let ((list (let ((acc nil)) (dotimes (i 200000 acc) (push i acc)))))
    (check (= 200000
              (funcall (compile nil '(lambda (root)
                                       (let ((count 0))
                                         (labels ((walk (node)
                                                    (when (consp node)
                                                      (when (consp (car node)) (walk (car node)))
                                                      (incf count)
                                                      (walk (cdr node)))))
                                           (walk root))
                                         count)))
                       list))))
  ;; NOTINLINE, DEBUG 2, and quoted FUNCALL still see redefinition.
  (dolist (mode '(:notinline :debug2 :quoted))
    (let ((f (gensym "SC-REDEF")))
      (eval (case mode
              ((:notinline)
               `(defun ,f (n)
                  (declare (notinline ,f))
                  (if (zerop n) 0
                      (progn (setf (symbol-function ',f) (lambda (x) (+ x 100)))
                             (,f (1- n))))))
              ((:debug2)
               `(defun ,f (n)
                  (declare (optimize (debug 2)))
                  (if (zerop n) 0
                      (progn (setf (symbol-function ',f) (lambda (x) (+ x 100)))
                             (,f (1- n))))))
              (otherwise
               `(defun ,f (n)
                  (if (zerop n) 0
                      (progn (setf (symbol-function ',f) (lambda (x) (+ x 100)))
                             (funcall ',f (1- n))))))))
      (check (= 100 (funcall f 1)))))
  ;; Closures capturing immutable and mutable parameters get per-iteration bindings.
  (let ((imm (gensym "SC-CAP-IMM"))
        (mut (gensym "SC-CAP-MUT"))
        (pass (gensym "SC-CAP-PASS")))
    (eval `(defun ,imm (n acc)
             (if (zerop n) acc (,imm (1- n) (cons (lambda () n) acc)))))
    (check (equal '(1 2 3 4) (mapcar #'funcall (funcall imm 4 nil))))
    (eval `(defun ,mut (n acc)
             (if (zerop n) acc (,mut (1- n) (cons (lambda () (incf n)) acc)))))
    (let ((fns (funcall mut 3 nil)))
      (check (equal '(2 3 4) (mapcar #'funcall fns)))
      (check (equal '(3 4 5) (mapcar #'funcall fns))))
    (eval `(defun ,pass (n k acc)
             (if (zerop k) acc (,pass n (1- k) (cons (lambda () (incf n)) acc)))))
    (let ((fns (funcall pass 10 3 nil)))
      (check (equal '(11 11 11) (mapcar #'funcall fns)))
      (check (equal '(12 12 12) (mapcar #'funcall fns)))))
  ;; Left-to-right argument evaluation when a later argument assigns an earlier parameter.
  (let ((f (gensym "SC-ARG-MUT")))
    (eval `(defun ,f (k y acc)
             (if (zerop k) acc
                 (,f (1- k) y (progn (setq y (* y 10)) (cons y acc))))))
    (check (equal '(10 10 10) (funcall f 3 1 nil))))
  ;; General-entry keyword ordering, duplicates, &rest, :allow-other-keys, and errors.
  (let ((f (gensym "SC-KW"))
        (box (list '())))
    (eval `(defun ,f (step box &rest r &key a b)
             (cond ((eq step ':done) (list a b r))
                   (t (,f ':done box
                          :b (progn (push 1 (car box)) ':b1)
                          :a (progn (push 2 (car box)) ':a1)
                          :a (progn (push 3 (car box)) ':a2)
                          :extra (progn (push 4 (car box)) ':ex)
                          :allow-other-keys t)))))
    (check (equal '(:a1 :b1 (:b :b1 :a :a1 :a :a2 :extra :ex :allow-other-keys t))
                  (funcall f ':go box)))
    (check (equal '(1 2 3 4) (nreverse (car box)))))
  (let ((f (gensym "SC-KW-ERR")))
    (eval `(defun ,f (mode &key a)
             (case mode
               ((:ok) a)
               ((:odd) (,f ':ok :a))
               ((:unknown) (,f ':ok :b 1))
               ((:aok-nil-first) (,f ':ok :b 1 :allow-other-keys nil :allow-other-keys t))
               ((:aok-t-first) (,f ':ok :b 1 :allow-other-keys t :allow-other-keys nil))
               ((:dyn-kw) (,f ':ok (if mode ':a ':b) 7))
               (otherwise (,f ':ok :a 9)))))
    (check (= 9 (funcall f ':go)))
    (check (= 7 (funcall f ':dyn-kw)))
    (check (null (funcall f ':aok-t-first)))
    (dolist (bad '(:odd :unknown :aok-nil-first))
      (check (handler-case (progn (funcall f bad) nil) (program-error () t)))))
  ;; Mutating defaults and shared LOAD-TIME-VALUE in defaults.
  (let ((f (gensym "SC-MUT-DEF"))
        (ref (gensym "SC-MUT-DEF-REF")))
    (eval `(defun ,f (x &optional (y (incf x) yp) (z (+ x y)))
             (if (<= x 0) (list x y yp z) (,f (- x 10)))))
    (eval `(defun ,ref (x &optional (y (incf x) yp) (z (+ x y)))
             (declare (notinline ,ref))
             (if (<= x 0) (list x y yp z) (,ref (- x 10)))))
    (check (equal (funcall ref 5) (funcall f 5)))
    (check (equal '(-3 -3 nil -6) (funcall f 5))))
  (let* ((source (%write-source "self-ltv.lisp"
                                "(in-package #:miser-internal/tests/lisp/compiler)
(defun %sc-ltv-def (n &optional (box (load-time-value (list :once))))
  (if (zerop n) (list box) (cons box (%sc-ltv-def (1- n)))))"))
         (tape (compile-file source :verbose nil :print nil)))
    (check (load tape))
    (let ((boxes (funcall '%sc-ltv-def 3)))
      (check (= 4 (length boxes)))
      (check (every (lambda (b) (eq b (first boxes))) boxes))))
  ;; Split XEP+worker still reports callees through FUNCTION-CALLEES and WHO-CALLS,
  ;; while a separately compiled local function with the same name is not mistaken for a worker.
  (check (member 'miser-internal/kernel/lists::satisfies-test-p
                 (miser-ext:function-callees 'tree-equal)))
  (check (member 'tree-equal
                 (miser-ext:who-calls 'miser-internal/kernel/lists::satisfies-test-p)))
  (let ((f (gensym "SC-SAME-LOCAL")))
    (eval `(defun ,f (x &optional y)
             (labels ((,f (z) (if z (cons (,f (cdr z)) (write-line "x")) y)))
               (,f x)
               y)))
    (check (null (miser-ext:function-callees f))))
  ;; Closures in default forms share the parameter binding with assignments in the body.
  (let ((f (gensym "SC-DEF-CLOS")))
    (eval `(defun ,f (x again &optional (getter (lambda () x)))
             (setq x (* x 10))
             (if again (,f x nil) (funcall getter))))
    (check (= 50 (funcall f 5 nil)))
    (check (= 500 (funcall f 5 t))))
  ;; Nested and safety-0 self-calls in FTYPE-checked general-entry functions check return values.
  (let ((f (gensym "SC-OPT-FTYPE-NESTED")))
    (proclaim `(ftype (function (t &optional t) fixnum) ,f))
    (eval `(defun ,f (x &optional y)
             (declare (ignorable y))
             (cond ((eq x ':bad) ':not-a-fixnum)
                   ((eq x ':direct) (,f ':bad))
                   ((eq x ':unsafe) (locally (declare (optimize (safety 0))) (,f ':bad)))
                   (t (flet ((g () (,f ':bad)))
                        (length (list (funcall (identity #'g)) (funcall (identity #'g)))))))))
    (dolist (arg '(:direct :unsafe 1))
      (check (%signals-type-error-p (lambda () (funcall f arg)) ':not-a-fixnum 'fixnum))))
  ;; Self-tail-recursive functions preserve type-conflict warnings at function entry.
  (let ((f (gensym "SC-TC-WARN"))
        (warnings '())
        (*error-output* (make-broadcast-stream)))
    (multiple-value-bind (fn warnings-p failure-p)
        (handler-bind ((miser-ext:type-conflict-warning (lambda (w) (push w warnings))))
          (compile f `(lambda (x n)
                        (if (zerop n)
                            (if (integerp x) (list (the string x)) x)
                            (funcall #',f (car x) (1- n))))))
      (declare (ignore fn))
      (check (and warnings-p failure-p (= 1 (length warnings)))))
    (let ((warnings2 '())
          (g (gensym "SC-TC-DEFUN")))
      (handler-bind ((miser-ext:type-conflict-warning
                       (lambda (w) (push w warnings2) (muffle-warning w))))
        (eval `(defun ,g (x n)
                 (if (zerop n)
                     (if (integerp x) (list (the string x)) x)
                     (,g (car x) (1- n))))))
      (check (= 1 (length warnings2))))
    ;; Contified &optional workers keep entry warnings; split &rest workers do not
    ;; treat &rest or supplied-p parameters as unconstrained free inputs.
    (let ((warnings3 '())
          (warnings4 '())
          (opt-fn (gensym "SC-TC-OPT"))
          (rest-fn (gensym "SC-TC-REST")))
      (handler-bind ((miser-ext:type-conflict-warning
                       (lambda (w) (push w warnings3) (muffle-warning w))))
        (eval `(defun ,opt-fn (x n &optional acc)
                 (if (zerop n)
                     (if (integerp x) (list (the string x)) acc)
                     (,opt-fn (car x) (1- n) acc)))))
      (check (= 1 (length warnings3)))
      (handler-bind ((miser-ext:type-conflict-warning
                       (lambda (w) (push w warnings4) (muffle-warning w))))
        (eval `(defun ,rest-fn (x &rest r)
                 (if (consp x)
                     (cons (,rest-fn (car x)) (,rest-fn (cdr x)))
                     (if (functionp r) (list (the list r)) r)))))
      (check (null warnings4))))
  ;; Local functions inside a split worker still contify instead of allocating closures.
  (unwind-protect
       (progn
         (eval '(defun %sc-walk-helper (x) x))
         (eval '(defun %sc-walk (x &optional (depth 0))
                  (flet ((down (y) (%sc-walk-helper y) (%sc-walk y (1+ depth))))
                    (cond ((consp x) (+ (%sc-walk (car x) depth) (down (cdr x))))
                          (t depth)))))
         (check (member '%sc-walk-helper (miser-ext:function-callees '%sc-walk)))
         (check (equal '(%sc-walk) (miser-ext:who-calls '%sc-walk-helper)))
         (check (= 2 (funcall '%sc-walk '((a . b) . c)))))
    (fmakunbound '%sc-walk)
    (fmakunbound '%sc-walk-helper)))

(defstruct (%dx-circle-pair (:print-object %print-dx-circle-pair)) a b)

(defun %print-dx-circle-pair (pair stream)
  (format stream "~@<#<~;~S ~S~;>~:>" (%dx-circle-pair-a pair) (%dx-circle-pair-b pair)))

(defun %dx-sum-list (xs)
  (let ((s 0))
    (dolist (x xs s) (incf s x))))

(defun %dx-call-fn (fn x)
  (funcall fn x))

(deftest dynamic-extent-runtime
  (flet ((no-heap-growth-p (thunk)
           ;; GET-BYTES-CONSED allocates one 56-byte vector (possibly advancing
           ;; across one 128-byte hole), whereas 1000+ un-DX'd iterations would
           ;; allocate tens to hundreds of kilobytes.
           (let ((before (miser-ext:get-bytes-consed)))
             (funcall thunk)
             (< (- (miser-ext:get-bytes-consed) before) 512))))
    ;; Condition macros (part c): HANDLER-CASE / IGNORE-ERRORS allocate zero heap
    ;; bytes in the normal path while preserving signaling and unwinding.
    (let ((hc (compile nil '(lambda (n)
                              (let ((s 0))
                                (dotimes (i n s)
                                  (incf s (handler-case i
                                            (error (c) (declare (ignore c)) -1)))))))))
      (funcall hc 10)
      (check (no-heap-growth-p (lambda () (check (= (funcall hc 5000) 12497500))))))
    ;; HANDLER-CASE still catches errors and unwinds DX cleanly on nonlocal exit.
    (check (eq (handler-case (error "boom") (error () 'caught)) 'caught))
    ;; RESTART-CASE keeps restart structs on the heap so saved restarts remain
    ;; valid after leaving RESTART-CASE and across GC.
    (let ((saved nil))
      (restart-case (setq saved (find-restart 'my-restart))
        (my-restart () 'invoked))
      (miser-ext:gc :full t)
      (check (eq (restart-name saved) 'my-restart)))
    ;; Automatic DX (part b): downward closures + cells, non-escaping &rest, and
    ;; dummy-head lists allocate zero heap bytes.
    (let ((ht (make-hash-table))
          (sum-ht (compile nil '(lambda (table)
                                  (let ((total 0))
                                    (maphash (lambda (k v)
                                               (declare (ignore k))
                                               (incf total v))
                                             table)
                                    total))))
          (rest-sum (compile nil '(lambda (&rest args)
                                    (let ((s 0)) (dolist (x args s) (incf s x)))))))
      (dotimes (i 10) (setf (gethash i ht) i))
      (funcall sum-ht ht)
      (check (no-heap-growth-p (lambda ()
                                 (dotimes (i 1000)
                                   (check (= (funcall sum-ht ht) 45))))))
      (funcall rest-sum 1 2 3)
      (check (no-heap-growth-p (lambda ()
                                 (dotimes (i 2000)
                                   (check (= (funcall rest-sum 1 2 3 4) 10)))))))
    ;; User DX at safety 0 (part a): lists, vectors, MAKE-ARRAY, MAKE-STRING,
    ;; closures, and &rest allocate zero heap bytes across unknown callees and
    ;; survive GC triggered inside the DX scope.
    (let ((work (compile nil
                  '(lambda (n)
                     (declare (optimize (safety 0)))
                     (let ((total 0))
                       (dotimes (i n total)
                         (let ((xs (list 1 2 3))
                               (v (make-array 8 :element-type '(unsigned-byte 8) :initial-element 5))
                               (s (make-string 8 :initial-element #\a)))
                           (declare (dynamic-extent xs v s))
                           (flet ((add (k) (+ k i)))
                             (declare (dynamic-extent #'add))
                             (incf total (+ (%dx-sum-list xs) (aref v 0)
                                            (char-code (schar s 0)) (%dx-call-fn #'add 1)))))))))))
      (funcall work 10)
      (check (no-heap-growth-p (lambda ()
                                 (check (= (funcall work 1000)
                                           (+ (* 1000 (+ 6 5 (char-code #\a) 1))
                                              (/ (* 999 1000) 2))))))))
  ;; Large DX MAKE-ARRAY (> 64 KB) falls back to the heap seamlessly.
  (let ((big (compile nil '(lambda ()
                             (declare (optimize (safety 0)))
                             (let ((v (make-array 20000 :element-type 'double-float
                                                        :initial-element 1.5d0)))
                               (declare (dynamic-extent v))
                               (aref v 19999))))))
    (check (= (funcall big) 1.5d0)))
  ;; Provably escaping safety 0 DX declaration stays on the heap and survives GC.
  (let* ((bad (compile nil '(lambda (a b)
                              (declare (optimize (safety 0)))
                              (let ((x (list a b)))
                                (declare (dynamic-extent x))
                                x))))
         (result (funcall bad 10 20)))
    (miser-ext:gc :full t)
    (check (equal result '(10 20))))
  ;; Backtraces captured inside a DX closure remain valid after leaving it + GC.
  (let ((snap nil))
    (let ((k 7))
      (flet ((capture (x)
               (setq snap (miser-debug:call-with-debugging-environment
                           (lambda () (miser-debug:compute-backtrace 0 4))
                           :skip 0))
               (+ x k)))
        (declare (optimize (safety 0)) (dynamic-extent #'capture))
        (check (= (%dx-call-fn #'capture 5) 12))))
    (miser-ext:gc :full t)
    (check (and snap (every (lambda (frame) (functionp (miser-debug:frame-function frame))) snap))))
  ;; Safety 0 trusted type declarations specialize and compute exact results,
  ;; while provably wrong declarations still execute safely.
  (let ((f-ok (compile nil '(lambda (a b)
                              (declare (optimize (safety 0)) (double-float a b))
                              (* (+ a b) 0.5d0))))
        (f-bad (handler-bind ((miser-ext:type-conflict-warning #'muffle-warning))
                 (compile nil '(lambda ()
                                 (declare (optimize (safety 0)))
                                 (let ((x "hi"))
                                   (declare (fixnum x))
                                   (length x)))))))
    (check (= (funcall f-ok 2.0d0 4.0d0) 3.0d0))
    (check (= (funcall f-bad) 2)))
  ;; Regressions: fallible operations never leak popped DX objects into
  ;; conditions; inner DX LET contours never pop outer allocations; cleanups
  ;; abandoning an exit never pop outer saved values; contified :RETURN groups
  ;; restore DX; nested wrapper LETs compile in linear time.
  (let ((c1 (nth-value 1 (ignore-errors (let ((v (vector 'a 'b 'c))) (aref v 10)))))
        (c2 (nth-value 1 (ignore-errors (let ((k 1)) (mapcar (lambda (x y) (+ x y k)) '(1 2))))))
        (c3 (nth-value 1 (ignore-errors (let ((k 1))
                                          (handler-bind ((error (lambda (a b) (+ a b k))))
                                            (error "boom"))))))
        (c4 (nth-value 1 (ignore-errors (let ((x (list 1 2))) (the fixnum x))))))
    (miser-ext:gc :full t)
    (check (typep c1 'type-error))
    (check (typep c2 'program-error))
    (check (typep c3 'program-error))
    (check (equal (type-error-datum c4) '(1 2))))
  (let ((nested (compile nil '(lambda (a b)
                                (let ((x (let ((w (list a b))) (list (car w) (cadr w)))))
                                  (let ((y (vector 10 20 30 40 50 60 70 80 90)))
                                    (+ (car x) (second x) (svref y 0))))))))
    (check (= (funcall nested 1 2) 13)))
  (check (= 1 (handler-bind ((warning (let ((n 0)) (lambda (w) (incf n) (muffle-warning w)))))
                (warn "x") 1)))
  (let ((abandon (compile nil '(lambda (a)
                                 (block outer
                                   (unwind-protect (values 1 2)
                                     (block inner
                                       (unwind-protect (return-from outer (values 3 4))
                                         (return-from inner nil)))
                                     (ignore-errors (list a))))))))
    (check (equal (multiple-value-list (funcall abandon 5)) '(1 2))))
  (let ((rec-rest (compile nil '(lambda (&rest vectors)
                                  (labels ((rec (l acc)
                                             (if l (rec (cdr l) (+ acc (length (car l)))) acc)))
                                    (rec vectors 0))))))
    (dotimes (i 100)
      (check (= (funcall rec-rest (make-array 200)) 200))))
  (let ((form '(list 1 2)))
    (dotimes (i 22)
      (let ((v (gensym "V")))
        (setq form `(let ((,v ,form)) (car ,v) ,v))))
    (check (equal (funcall (compile nil `(lambda () ,form))) '(1 2))))
  ;; Self-escaping LABELS closures, thrown DX tags, inlined FTYPE entry checks,
  ;; and FORMAT logical blocks under *PRINT-CIRCLE* stay safe.
  (let* ((make-counter (compile nil '(lambda (step)
                                       (let ((n 0))
                                         (labels ((self (op)
                                                    (case op
                                                      (:next (incf n step))
                                                      (:me #'self))))
                                           (list (self :me)))))))
         (counter (first (funcall make-counter 10))))
    (miser-ext:gc :full t)
    (check (= (funcall counter ':next) 10))
    (check (= (funcall counter ':next) 20)))
  (let* ((thrower (compile nil '(lambda (n)
                                  (let ((tag (list 'my-tag n)))
                                    (car tag)
                                    (throw tag 5)))))
         (cond-obj (handler-case (funcall thrower 7)
                     (control-error (e) e))))
    (miser-ext:gc :full t)
    (check (typep cond-obj 'control-error))
    (check (equal (first (simple-condition-format-arguments cond-obj)) '(my-tag 7))))
  (let* ((*print-circle* t)
         (out (write-to-string (list (make-%dx-circle-pair :a 1 :b 2)
                                     (make-%dx-circle-pair :a 3 :b 4)))))
    (check (string= out "(#<1 2> #<3 4>)")))
  ;; FORMAT ~@{~} must keep its argument list on the heap when passed to a user function.
  (let ((saved '()))
    (flet ((keep (stream &rest args)
             (push args saved)
             (princ (car args) stream)
             (cdr args)))
      (format nil "~@{~}" #'keep 1 2 3)
      (format nil "~@{~}" #'keep 41 42 43)
      (miser-ext:gc :full t)
      (check (equal (reverse saved) '((1 2 3) (2 3) (3) (41 42 43) (42 43) (43))))))
  ;; APPLY of a DX list to a heap-&rest callee (LIST) must copy onto the heap.
  (let* ((fn (compile nil '(lambda (a b c)
                             (declare (optimize (safety 0)))
                             (let ((xs (list a b c)))
                               (declare (dynamic-extent xs))
                               (apply #'list xs)))))
         (copied (funcall fn 10 20 30)))
    (miser-ext:gc :full t)
    (check (equal copied '(10 20 30))))
  ;; FORMATTER still returns unused arguments on the heap (surviving GC).
  (let* ((fmt (formatter "~A"))
         (rest (let ((s (make-string-output-stream)))
                 (funcall fmt s 1 2 3))))
    (miser-ext:gc :full t)
    (check (equal rest '(2 3))))
  ;; Standard sequence, hash-table iterator, and varargs operations avoid heap
  ;; allocations for temporary closures, scratch vectors, and &rest lists.
  (flet ((no-heap-growth-p (thunk)
           (funcall thunk)
           (let ((before (miser-ext:get-bytes-consed)))
             (funcall thunk)
             (< (- (miser-ext:get-bytes-consed) before) 512))))
    (let ((lst (list 1 2 3 4 5 6 7 8 9 10))
          (vec (vector 1 2 3 4 5 6 7 8 9 10))
          (u8 (make-array 10 :element-type '(unsigned-byte 8)
                             :initial-contents '(9 1 8 2 7 3 6 4 5 0)))
          (arr3 (make-array '(2 2 2) :initial-element 7))
          (ht (make-hash-table)))
      (dotimes (i 10) (setf (gethash i ht) i))
      (check (no-heap-growth-p
              (lambda ()
                (dotimes (i 500)
                  (check (eq (remove 99 lst) lst))
                  (check (= (count 5 vec) 1))
                  (check (= (search '(4 5 6) lst) 3))
                  (check (every #'eql vec vec))
                  (sort u8 #'<)
                  (check (= (aref arr3 1 1 1) 7))
                  (check (= (let ((s 0))
                              (loop :for k :being :the :hash-keys :of ht :do (incf s k))
                              s)
                            45))))))))
  ;; Direct tail self-calls with automatic DX run in constant heap and constant DX stack,
  ;; while a valid safety 0 user DX binding enclosing a recursive self-call stays live
  ;; until the recursive call returns.
  (let ((loop-fn (gensym "DX-SELF"))
        (same-fn (gensym "DX-SAME"))
        (rec-fn (gensym "DX-SELF-REC")))
    (eval `(defun ,loop-fn (n acc)
             (if (zerop n)
                 acc
                 (let ((tmp (list n)))
                   (,loop-fn (1- n) (+ acc (car tmp)))))))
    (funcall loop-fn 10 0)
    (let ((before (miser-ext:get-bytes-consed)))
      (check (= (funcall loop-fn 200000 0) 20000100000))
      (check (< (- (miser-ext:get-bytes-consed) before) 512)))
    (eval `(defun ,same-fn (x) x))
    (eval `(defun ,rec-fn (prev n)
             (declare (optimize (safety 0)))
             (let ((y (list n)))
               (declare (dynamic-extent y))
               (if (= n 0)
                   (car prev)
                   (,rec-fn (,same-fn y) (1- n))))))
    (check (= (funcall rec-fn nil 1) 1))
    (check (= (funcall rec-fn nil 5) 1)))
  ;; A cleanup abandoning a RETURN-FROM that crossed a DX contour must still restore it.
  (let ((fn (compile nil '(lambda ()
                            (block top
                              (unwind-protect
                                   (let ((x (list (make-array 5000) 1)))
                                     (when (car x) (return-from top 1)))
                                (return-from top 2)))))))
    (miser-ext:gc :full t)
    (miser-ext:gc :full t)
    (let ((before (svref (miser-internal/kernel/primitives:%primitive 'heap-statistics) 2)))
      (dotimes (i 100)
        (check (= (funcall fn) 2)))
      (miser-ext:gc :full t)
      (miser-ext:gc :full t)
      (let ((after (svref (miser-internal/kernel/primitives:%primitive 'heap-statistics) 2)))
        (check (< (- after before) 100000)))))))
