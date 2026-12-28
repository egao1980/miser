(defpackage #:miser-internal/numbers/arithmetic
  (:use #:cl)
  (:import-from #:miser-internal/kernel/objects #:mark-specialization)
  (:import-from #:miser-internal/kernel/primitives #:divide2)
  (:local-nicknames (#:rep #:miser-internal/numbers/representation)
                    (#:prim #:miser-internal/kernel/primitives)
                    (#:traps #:miser-internal/kernel/traps))
  (:export #:add2 #:subtract2 #:multiply2 #:divide2 #:compare2 #:equal2
           #:quotient-remainder #:generic-arithmetic)
  (:documentation
   "Generic arithmetic and VM slow paths. One dispatch selects rational,
floating, or complex arithmetic; operand pairs do not have a dispatch matrix.
The VM passes the operands directly to the arithmetic handlers without
consing a rest list."))

(in-package #:miser-internal/numbers/arithmetic)

(declaim (inline %factor %without-factor))

(defun %factor (a b)
  "Return the greatest common divisor of A and B, integers that are often 1."
  (if (or (eql a 1) (eql b 1)) 1 (rep:i-gcd a b)))

(defun %without-factor (a factor)
  "Return A divided by its divisor FACTOR."
  (if (eql factor 1) a (values (rep:i-divide a factor))))

(defun %rational-op (op a b)
  "Add, subtract, multiply, or divide the rationals A and B. As in Knuth's
TAOCP 4.5.1, the GCDs are taken of the factors before they are multiplied, so
the result is in lowest terms without the GCD of its large terms."
  (let ((an (numerator a)) (ad (denominator a))
        (bn (numerator b)) (bd (denominator b)))
    (case op
      ((:add :subtract)
       (let* ((g (%factor ad bd))
              (x (%without-factor ad g)) (y (%without-factor bd g))
              (left (rep:i* an y)) (right (rep:i* bn x))
              (sum (if (eq op ':add) (rep:i+ left right) (rep:i- left right))))
         (if (eql g 1)
             (rep:%make-reduced-ratio sum (rep:i* ad bd))
             (let ((h (%factor sum g)))
               (rep:%make-reduced-ratio (%without-factor sum h)
                                        (rep:i* x (%without-factor bd h)))))))
      ((:multiply)
       (let ((x (%factor an bd)) (y (%factor bn ad)))
         (rep:%make-reduced-ratio (rep:i* (%without-factor an x) (%without-factor bn y))
                                  (rep:i* (%without-factor ad y) (%without-factor bd x)))))
      (otherwise
       (when (eql bn 0)
         (error 'division-by-zero :operation '/ :operands (list a b)))
       (let* ((x (%factor an bn)) (y (%factor ad bd))
              (numerator (rep:i* (%without-factor an x) (%without-factor bd y)))
              (denominator (rep:i* (%without-factor ad y) (%without-factor bn x))))
         (if (eql (rep:i-compare denominator 0) -1)
             (rep:%make-reduced-ratio (rep:i-negate numerator) (rep:i-negate denominator))
             (rep:%make-reduced-ratio numerator denominator)))))))

(defun %float-op (op a b format)
  (let ((x (rep:to-float a format)) (y (rep:to-float b format)))
    (case op
      ((:add) (prim:%primitive 'float-add x y))
      ((:subtract) (prim:%primitive 'float-subtract x y))
      ((:multiply) (prim:%primitive 'float-multiply x y))
      (otherwise (prim:%primitive 'float-divide x y)))))

(defun %finite-real-p (x)
  (or (rationalp x) (< (rep:float-category x) 3)))

(defun %signed-unit (x format)
  (cond ((floatp x)
         (float-sign x (rep:to-float (if (eql (rep:float-category x) 0) 0 1) format)))
        (t (rep:to-float (cond ((eql x 0) 0) ((minusp x) -1) (t 1)) format))))

(defun %complex-op (op a b ak bk)
  ;; Use the arithmetic instructions on the real components. When either
  ;; operand is a complex float, contagion already gives both results the
  ;; same float format. Only rational results can collapse to a real.
  (let* ((complex-a (rep:complex-kind-p ak))
         (complex-b (rep:complex-kind-p bk))
         (ar (if complex-a (prim:%primitive 'complex-part a 0) a))
         (ai (if complex-a (prim:%primitive 'complex-part a 1) (imagpart a)))
         (br (if complex-b (prim:%primitive 'complex-part b 0) b))
         (bi (if complex-b (prim:%primitive 'complex-part b 1) (imagpart b))))
    (cond
      ((not (eq op ':divide))
       (multiple-value-bind (real imag)
           (case op
             ((:add) (values (+ ar br) (+ ai bi)))
             ((:subtract) (values (- ar br) (- ai bi)))
             (otherwise (values (- (* ar br) (* ai bi)) (+ (* ar bi) (* ai br)))))
         (if (or (rep:complex-float-kind-p ak) (rep:complex-float-kind-p bk))
             (prim:%primitive 'float-complex real imag)
             (complex real imag))))
      (t
       (let* ((format (rep:float-format ak bk))
              (exact (and (%finite-real-p ar) (%finite-real-p ai)
                          (%finite-real-p br) (%finite-real-p bi))))
         ;; Exact intermediates avoid spurious float overflow and underflow
         ;; in complex division; only the two final components are rounded.
         (when exact
           (setq ar (rational ar) ai (rational ai)
                 br (rational br) bi (rational bi)))
         (let* ((den (add2 (multiply2 br br) (multiply2 bi bi)))
                (real (divide2 (add2 (multiply2 ar br) (multiply2 ai bi)) den))
                (imag (divide2 (subtract2 (multiply2 ai br) (multiply2 ar bi)) den)))
           (when (and format exact (or (zerop real) (zerop imag)))
             ;; Rational intermediates discard zero signs. Unit magnitudes
             ;; recover them without overflowing the original float products.
             (let ((x (%signed-unit (realpart a) format))
                   (y (%signed-unit (imagpart a) format))
                   (u (%signed-unit (realpart b) format))
                   (v (%signed-unit (imagpart b) format)))
               (when (zerop real)
                 (setq real (%float-op ':add (%float-op ':multiply x u format)
                                       (%float-op ':multiply y v format) format)))
               (when (zerop imag)
                 (setq imag (%float-op ':subtract (%float-op ':multiply y u format)
                                       (%float-op ':multiply x v format) format)))))
           (if format
               (complex (rep:to-float real format) (rep:to-float imag format))
               (complex real imag))))))))

(defun %binary (op a b)
  (let ((ak (rep:kind a)) (bk (rep:kind b)))
    (when (< ak 0)
      (error 'type-error :datum a :expected-type 'number))
    (when (< bk 0)
      (error 'type-error :datum b :expected-type 'number))
    (cond ((or (rep:complex-kind-p ak) (rep:complex-kind-p bk)) (%complex-op op a b ak bk))
          ((and (eql ak 0) (eql bk 0))
           (case op
             ((:add) (rep:i+ a b))
             ((:subtract) (rep:i- a b))
             ((:multiply) (rep:i* a b))
             (otherwise (%rational-op op a b))))
          (t (let ((format (rep:float-format ak bk)))
               (if format (%float-op op a b format) (%rational-op op a b)))))))

(defun add2 (a b)
  "Add two numbers, including VM fast-path overflows."
  (%binary ':add a b))

(defun subtract2 (a b)
  "Subtract two numbers."
  (%binary ':subtract a b))

(defun multiply2 (a b)
  "Multiply two numbers."
  (%binary ':multiply a b))

;; Describe the paths from generic traps to the complex, integer, and float
;; kernels. The VM follows the live bindings and declines if any link has
;; changed. The complex and float kernels name their operations and give the
;; kinds of their single and double operands. In place of a kernel the VM also
;; does the conversions that it would call.
(mark-specialization #'add2 '#(:add %binary))
(mark-specialization #'subtract2 '#(:subtract %binary))
(mark-specialization #'multiply2 '#(:multiply %binary))
(mark-specialization #'%binary '#(rep::*kinds* %complex-op rep:i+ rep:i- rep:i* %float-op
                                  %rational-op))
;; For rationals with fixnum parts: the kinds of integers and ratios.
(mark-specialization #'%rational-op '#(:add :subtract :multiply 0 1))

(mark-specialization #'%float-op '#(:add :subtract :multiply 2 3))
(mark-specialization #'%complex-op '#(:add :subtract :multiply 5 6))

(defun divide2 (a b)
  "Divide two numbers, retaining exact rational results."
  (cond ((and (prim:%typep a ':fixnum) (prim:%typep b ':fixnum))
         (cond ((eql b 1) a)
               (t (or (prim:%primitive 'divide-rationals a b)
                      (%binary ':divide a b)))))
        ((or (and (prim:%typep a ':double-float) (prim:%typep b ':double-float))
             (and (prim:%typep a ':single-float) (prim:%typep b ':single-float)))
         (prim:%primitive 'float-divide a b))
        ((and (prim:%typep a ':double-float) (prim:%typep b ':fixnum))
         (prim:%primitive 'float-divide a (prim:%primitive 'integer-to-double b)))
        ((and (prim:%typep a ':fixnum) (prim:%typep b ':double-float))
         (prim:%primitive 'float-divide (prim:%primitive 'integer-to-double a) b))
        (t (or (prim:%primitive 'divide-rationals a b)
               (%binary ':divide a b)))))

(defun %negate (x)
  (rep:check-number x)
  (case (rep:kind x)
    ((0) (rep:i-negate x))
    ((1) (rep:%make-reduced-ratio (rep:i-negate (numerator x)) (denominator x)))
    ((2 3) (prim:%primitive 'float-multiply x (float -1 x)))
    (otherwise (complex (%negate (realpart x)) (%negate (imagpart x))))))

(defun + (&rest numbers)
  "Return the sum of NUMBERS, or zero with no arguments."
  (cond ((null numbers) 0)
        (t (let ((result (rep:check-number (car numbers))))
             (dolist (x (cdr numbers) result)
               (setq result (+ result x)))))))

(defun * (&rest numbers)
  "Return the product of NUMBERS, or one with no arguments."
  (cond ((null numbers) 1)
        (t (let ((result (rep:check-number (car numbers))))
             (dolist (x (cdr numbers) result)
               (setq result (* result x)))))))

(defun - (number &rest more)
  "Negate NUMBER, or subtract MORE from it in order."
  (cond ((null more) (%negate number))
        (t (let ((result (rep:check-number number)))
             (dolist (x more result)
               (setq result (- result x)))))))

(defun / (number &optional (divisor nil supplied-p) &rest more)
  "Return NUMBER's reciprocal, or divide it by DIVISOR and then MORE in order."
  (cond ((not supplied-p) (divide2 1 number))
        (t (let ((result (divide2 number divisor)))
             (dolist (x more result)
               (setq result (divide2 result x)))))))

(defun 1+ (number)
  "Add one to NUMBER."
  (+ number 1))

(defun 1- (number)
  "Subtract one from NUMBER."
  (- number 1))

(defun %parts (x)
  "Return the sign of the finite real X, -1, 0, or 1, and nonnegative integers M,
E, and D such that the magnitude of X is M times two to the E divided by D."
  (cond ((floatp x)
         (let ((parts (prim:%primitive 'float-decode x)))
           (values (cond ((eql (svref parts 0) 0) 0) (t (svref parts 2)))
                   (svref parts 0) (svref parts 1) 1)))
        (t (let ((n (numerator x)))
             (values (rep:i-compare n 0) (rep:i-abs n) 0 (denominator x))))))

(defun %compare-scaled (a ea b eb)
  "Compare A times two to the EA with B times two to the EB, for positive
integers A and B, returning -1, 0, or 1."
  (let ((la (+ (integer-length a) ea))
        (lb (+ (integer-length b) eb)))
    (cond ((< la lb) -1)
          ((> la lb) 1)
          ((>= ea eb) (rep:i-compare (rep:i-ash a (- ea eb)) b))
          (t (rep:i-compare a (rep:i-ash b (- eb ea)))))))

(defun %single-key (x)
  "Return an integer that orders the finite single-float X as its value does."
  (let ((bits (prim:%primitive 'single-bits x)))
    (cond ((< bits #x80000000) bits)
          (t (- #x80000000 bits)))))

(defun compare2 (a b)
  "Compare reals exactly, returning -1/0/1, or NIL for an unordered NaN."
  (when (and (integerp a) (integerp b))
    (return-from compare2 (rep:i-compare a b)))
  (rep:check-real a)
  (rep:check-real b)
  (let ((ac (and (floatp a) (rep:float-category a)))
        (bc (and (floatp b) (rep:float-category b))))
    (cond ((or (eql ac 4) (eql bc 4)) nil)
          ((and ac (eql b 0))
           (cond ((eql ac 0) 0) ((rep:float-negative-p a) -1) (t 1)))
          ((and bc (eql a 0))
           (cond ((eql bc 0) 0) ((rep:float-negative-p b) 1) (t -1)))
          ((eql ac 3)
           (if (eql bc 3)
               (cond ((eq (rep:float-negative-p a) (rep:float-negative-p b)) 0)
                     ((rep:float-negative-p a) -1)
                     (t 1))
               (if (rep:float-negative-p a) -1 1)))
          ((eql bc 3) (if (rep:float-negative-p b) 1 -1))
          ((and (eql (rep:kind a) 2) (eql (rep:kind b) 2))
           (let ((x (%single-key a)) (y (%single-key b)))
             (cond ((< x y) -1) ((> x y) 1) (t 0))))
          (t (multiple-value-bind (as am ae ad) (%parts a)
               (multiple-value-bind (bs bm be bd) (%parts b)
                 (cond ((not (eql as bs)) (if (< as bs) -1 1))
                       ((eql as 0) 0)
                       (t (let ((c (%compare-scaled (rep:i* am bd) ae (rep:i* bm ad) be)))
                            (if (eql as 1) c (- c)))))))))))

(defun equal2 (a b)
  "Return true if numbers A and B have equal mathematical values."
  (rep:check-number a)
  (rep:check-number b)
  (cond ((or (complexp a) (complexp b))
         (and (eql (compare2 (realpart a) (realpart b)) 0)
              (eql (compare2 (imagpart a) (imagpart b)) 0)))
        (t (eql (compare2 a b) 0))))

(defun %less2 (a b)
  (eql (compare2 a b) -1))

(defun %greater2 (a b)
  (eql (compare2 a b) 1))

(defun %less-equal2 (a b)
  (case (compare2 a b) ((-1 0) t)))

(defun %greater-equal2 (a b)
  (case (compare2 a b) ((0 1) t)))

(defun %chain (op first next supplied-p more)
  ;; Keep the first pair out of the rest list. Each binary comparison
  ;; compiles to a VM instruction whose slow path calls a binary handler.
  (unless supplied-p
    (if (eq op ':equal) (rep:check-number first) (rep:check-real first))
    (return-from %chain t))
  (loop
    (unless (case op
              ((:equal) (= first next))
              ((:less) (< first next))
              ((:greater) (> first next))
              ((:less-equal) (<= first next))
              ((:greater-equal) (>= first next)))
      ;; A failed pair doesn't excuse an invalid argument later on.
      (dolist (x more)
        (if (eq op ':equal) (rep:check-number x) (rep:check-real x)))
      (return nil))
    (unless more (return t))
    (setq first next
          next (pop more))))

(defun = (number &optional (next nil supplied-p) &rest more)
  "Return true if every argument has the same mathematical value."
  (%chain ':equal number next supplied-p more))

(defun /= (number &optional (next nil supplied-p) &rest more)
  "Return true if the arguments have pairwise distinct values."
  (cond ((not supplied-p) (rep:check-number number) t)
        ((null more) (not (= number next)))
        (t (let ((numbers (list* number next more)))
             (dolist (x numbers) (rep:check-number x))
             (do ((tail numbers (cdr tail)))
                 ((null tail) t)
               (dolist (x (cdr tail))
                 (when (= (car tail) x) (return-from /= nil))))))))

(defun < (number &optional (next nil supplied-p) &rest more)
  "Return true if the real arguments are strictly increasing."
  (%chain ':less number next supplied-p more))

(defun > (number &optional (next nil supplied-p) &rest more)
  "Return true if the real arguments are strictly decreasing."
  (%chain ':greater number next supplied-p more))

(defun <= (number &optional (next nil supplied-p) &rest more)
  "Return true if the real arguments are nondecreasing."
  (%chain ':less-equal number next supplied-p more))

(defun >= (number &optional (next nil supplied-p) &rest more)
  "Return true if the real arguments are nonincreasing."
  (%chain ':greater-equal number next supplied-p more))

(defun min (number &optional (next nil supplied-p) &rest more)
  "Return the least argument unchanged, choosing the first on ties."
  (cond ((not supplied-p) (rep:check-real number))
        (t (let ((result (cond ((> number next) next) (t number))))
             (dolist (x more result)
               (when (> result x)
                 (setq result x)))))))

(defun max (number &optional (next nil supplied-p) &rest more)
  "Return the greatest argument unchanged, choosing the first on ties."
  (cond ((not supplied-p) (rep:check-real number))
        (t (let ((result (cond ((< number next) next) (t number))))
             (dolist (x more result)
               (when (< result x)
                 (setq result x)))))))

(defun zerop (number)
  "Return true if NUMBER is zero."
  (= number 0))

(defun plusp (real)
  "Return true if REAL is positive."
  (> real 0))

(defun minusp (real)
  "Return true if REAL is negative."
  (< real 0))

(defun evenp (integer)
  "Return true if INTEGER is even."
  (eql 0 (prim:%primitive 'integer-logand integer 1)))

(defun oddp (integer)
  "Return true if INTEGER is odd."
  (not (evenp integer)))

(defun abs (number)
  "Return the nonnegative magnitude of NUMBER without squaring large floats."
  (when (prim:%typep number ':fixnum)
    (return-from abs (cond ((< number 0) (- number)) (t number))))
  (flet ((float-abs (x)
           ;; Multiplying by -1 or negating turns negative zero into positive
           ;; zero, but could quiet a signaling NaN. Change only a NaN's sign.
           (let ((class (prim:%primitive 'float-classify x)))
             (cond ((< class 8) x)
                   ((eql class 12) (float-sign 1f0 x))
                   (t (- x))))))
    (declare (inline float-abs))
    (let ((kind (rep:kind number)))
      (when (< kind 0)
        (error 'type-error :datum number :expected-type 'number))
      (cond
        ((rep:float-kind-p kind) (float-abs number))
        ((rep:complex-float-kind-p kind)
         (let* ((a (float-abs (prim:%primitive 'complex-part number 0)))
                (b (float-abs (prim:%primitive 'complex-part number 1)))
                (double (rep:double-kind-p kind))
                (zero (if double 0d0 0f0)))
           (cond ((= a zero) b)
                 ((= b zero) a)
                 ;; As for MAX and MIN, keep A on an unordered comparison.
                 (t (let* ((large (if (> b a) b a))
                           (small (if (< b a) b a))
                           (ratio (prim:%primitive 'float-divide small large))
                           (one (if double 1d0 1f0)))
                      (* large (prim:%primitive 'float-sqrt (+ one (* ratio ratio)))))))))
        ((rep:complex-kind-p kind)
         (let ((a (realpart number)) (b (imagpart number)))
           (sqrt (+ (* a a) (* b b)))))
        (t (if (minusp number) (%negate number) number))))))

(defun signum (number)
  "Return NUMBER if zero, otherwise the number with the same phase and unit size."
  (rep:check-number number)
  (cond ((zerop number) number)
        ((complexp number) (divide2 number (abs number)))
        ((floatp number) (float-sign number))
        ((minusp number) -1)
        (t 1)))

(defun %integer-quotient-remainder (operation number divisor)
  "Return the quotient of the integer NUMBER by the nonzero integer DIVISOR,
rounded as OPERATION says, and the remainder."
  (multiple-value-bind (q r) (rep:i-divide number divisor)
    (let ((same-sign (eq (< r 0) (< divisor 0))))
      (cond ((eql r 0) (values q r))
            ((case operation
               ((floor) (not same-sign))
               ((ceiling) same-sign)
               ((round)
                (let ((comparison (rep:i-compare (rep:i-ash (rep:i-abs r) 1)
                                                 (rep:i-abs divisor))))
                  (or (eql comparison 1) (and (eql comparison 0) (oddp q)))))
               (otherwise nil))
             ;; Move the quotient one step toward NUMBER/DIVISOR.
             (cond (same-sign (values (+ q 1) (- r divisor)))
                   (t (values (- q 1) (+ r divisor)))))
            (t (values q r))))))

(defun %float-quotient (operation float floating)
  "Return the quotient of the finite FLOAT by one, rounded as OPERATION says,
as an integer, or as a float of FLOAT's format if FLOATING; and the remainder."
  (let* ((down (case operation
                 ((floor) t)
                 ((ceiling) nil)
                 (otherwise (>= float 0))))
         (q (if down
                (prim:%primitive 'float-floor float)
                (prim:%primitive 'float-ceiling float)))
         (r (if (= q 0) float (prim:%primitive 'float-subtract float q))))
    ;; Start ROUND with TRUNCATE so R is exact even for tiny negative inputs.
    ;; With a fractional part, both neighboring integers are representable.
    (when (and (eq operation 'round)
               (or (> r .5f0) (< r -.5f0)
                   (and (= r (if down .5f0 -.5f0))
                        (oddp (prim:%primitive 'float-to-integer q)))))
      (let ((step (if down 1f0 -1f0)))
        (setq q (prim:%primitive 'float-add q step)
              r (prim:%primitive 'float-subtract r step))))
    (values (cond ((not floating) (prim:%primitive 'float-to-integer q))
                  ;; Give zero the sign and format of FLOAT.
                  ((= q 0) (prim:%primitive 'float-multiply float 0f0))
                  (t q))
            r)))

(defun %rational-quotient-remainder (operation number divisor)
  "Return the quotient of the rational NUMBER by the nonzero rational DIVISOR,
rounded as OPERATION says, and the remainder."
  (let ((dn (denominator number)))
    (cond ((integerp divisor)
           ;; The remainder by one has the denominator of NUMBER, in lowest terms.
           (let ((unit (eql divisor 1)))
             (multiple-value-bind (q r)
                 (%integer-quotient-remainder operation (numerator number)
                                              (if unit dn (rep:i* divisor dn)))
               (values q (cond ((or (eql r 0) (eql dn 1)) r)
                               (unit (rep:%make-reduced-ratio r dn))
                               (t (divide2 r dn)))))))
          (t
           ;; NUMBER / DIVISOR is A / B, and the remainder that of A by B, scaled.
           (let ((dd (denominator divisor)))
             (multiple-value-bind (q r)
                 (%integer-quotient-remainder operation (rep:i* (numerator number) dd)
                                              (rep:i* (numerator divisor) dn))
               (values q (if (eql r 0) 0 (divide2 r (rep:i* dn dd))))))))))

(defun quotient-remainder (operation number divisor &optional floating)
  "Round NUMBER/DIVISOR exactly, optionally returning a float quotient.
Convert a float remainder only after computing the exact rational result."
  (when (and (integerp number) (integerp divisor) (not floating))
    (when (eql divisor 0)
      (error 'division-by-zero :operation operation :operands (list number divisor)))
    (return-from quotient-remainder
      (%integer-quotient-remainder operation number divisor)))
  (when (and (eql divisor 1) (floatp number) (< (rep:float-category number) 3))
    (return-from quotient-remainder (%float-quotient operation number floating)))
  (rep:check-real number)
  (rep:check-real divisor)
  (when (zerop divisor)
    (error 'division-by-zero :operation operation :operands (list number divisor)))
  (when (and (rationalp number) (rationalp divisor) (not floating))
    (return-from quotient-remainder
      (%rational-quotient-remainder operation number divisor)))
  (let* ((format (rep:float-format (rep:kind number) (rep:kind divisor)))
         (a (rational number))
         (b (rational divisor)))
    (multiple-value-bind (q remainder) (%rational-quotient-remainder operation a b)
      (when floating
        (let ((result-format (or format 2)))
          (setq q (rep:to-float q result-format))
          (when (eql (rep:float-category q) 0)
            (setq q (float-sign
                     (%float-op ':multiply (%signed-unit number result-format)
                                (%signed-unit divisor result-format) result-format)
                     q)))))
      (values q
              (if format
                  (rep:to-float (if (zerop number) number remainder) format)
                  remainder)))))

(defun generic-arithmetic (operation a b)
  "Handle the VM's arithmetic opcodes without reexecuting the trapping instruction."
  (case operation
    ((#.(miser-internal/layout:opcode 'miser-internal/layout::quotient))
     (values (quotient-remainder 'truncate a b)))
    ((#.(miser-internal/layout:opcode 'miser-internal/layout::remainder))
     (multiple-value-bind (q r) (quotient-remainder 'truncate a b)
       (declare (ignore q))
       r))
    ((#.(miser-internal/layout:opcode 'miser-internal/layout::logand))
     (prim:%primitive 'integer-logand a b))
    ((#.(miser-internal/layout:opcode 'miser-internal/layout::logior))
     (prim:%primitive 'integer-logior a b))
    ((#.(miser-internal/layout:opcode 'miser-internal/layout::logxor))
     (prim:%primitive 'integer-logxor a b))
    ((#.(miser-internal/layout:opcode 'miser-internal/layout::ash)) (rep:i-ash a b))
    (otherwise (error "Unknown arithmetic opcode ~S." operation))))

(mark-specialization #'generic-arithmetic
                     '#(#.(miser-internal/layout:opcode 'miser-internal/layout::logand)
                        #.(miser-internal/layout:opcode 'miser-internal/layout::logior)
                        #.(miser-internal/layout:opcode 'miser-internal/layout::logxor)
                        #.(miser-internal/layout:opcode 'miser-internal/layout::ash)))

(traps:set-trap-handler 'generic-add 'add2)
(traps:set-trap-handler 'generic-sub 'subtract2)
(traps:set-trap-handler 'generic-negate '%negate)
(traps:set-trap-handler 'generic-mul 'multiply2)
(traps:set-trap-handler 'generic-less '%less2)
(traps:set-trap-handler 'generic-greater '%greater2)
(traps:set-trap-handler 'generic-less-eq '%less-equal2)
(traps:set-trap-handler 'generic-greater-eq '%greater-equal2)
(traps:set-trap-handler 'generic-num-eq 'equal2)
(traps:set-trap-handler 'generic-arithmetic 'generic-arithmetic)
