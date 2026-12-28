(defpackage #:miser-internal/numbers/real
  (:use #:cl)
  (:local-nicknames (#:rep #:miser-internal/numbers/representation)
                    (#:ar #:miser-internal/numbers/arithmetic)
                    (#:prim #:miser-internal/kernel/primitives))
  (:documentation
   "Real quotient/remainder operations, exact integer algorithms, float
inquiry, and interval-based rationalization. Floating quotients follow float
contagion; rational quotients and their rounding are exact."))

(in-package #:miser-internal/numbers/real)

(defmacro %with-fixnum-division ((q r number divisor) form otherwise)
  "Evaluate FORM with Q and R bound to the truncated quotient and remainder of
two fixnums, and OTHERWISE for a zero divisor or any other numbers."
  `(cond ((and (prim:%typep ,number ':fixnum) (prim:%typep ,divisor ':fixnum)
               (not (eql ,divisor 0)))
          (let ((,q (prim:%quotient ,number ,divisor))
                (,r (rem ,number ,divisor)))
            ,form))
         (t ,otherwise)))

(defun floor (number &optional (divisor 1))
  "Return the quotient rounded down and NUMBER minus quotient times DIVISOR."
  (%with-fixnum-division (q r number divisor)
                         (cond ((or (eql r 0) (eq (< r 0) (< divisor 0))) (values q r))
                               (t (values (- q 1) (+ r divisor))))
                         (ar:quotient-remainder 'floor number divisor)))

(defun ceiling (number &optional (divisor 1))
  "Return the quotient rounded up and NUMBER minus quotient times DIVISOR."
  (%with-fixnum-division (q r number divisor)
                         (cond ((or (eql r 0) (not (eq (< r 0) (< divisor 0)))) (values q r))
                               (t (values (+ q 1) (- r divisor))))
                         (ar:quotient-remainder 'ceiling number divisor)))

(defun truncate (number &optional (divisor 1))
  "Return the quotient rounded toward zero and its remainder."
  (%with-fixnum-division (q r number divisor)
                         (values q r)
                         (ar:quotient-remainder 'truncate number divisor)))

(defun round (number &optional (divisor 1))
  "Return the nearest integer quotient, ties to even, and its remainder."
  (%with-fixnum-division (q r number divisor)
                         ;; Compare R with the rest of DIVISOR: twice R may not be a fixnum.
                         (let* ((below (if (< r 0) (- r) r))
                                (above (- (if (< divisor 0) (- divisor) divisor) below)))
                           (cond ((or (< below above) (and (eql below above) (not (oddp q)))) (values q r))
                                 ((eq (< r 0) (< divisor 0)) (values (+ q 1) (- r divisor)))
                                 (t (values (- q 1) (+ r divisor)))))
                         (ar:quotient-remainder 'round number divisor)))

(defun %floating-quotient (operation number divisor)
  (ar:quotient-remainder operation number divisor t))

(defun ffloor (number &optional (divisor 1))
  "Return FLOOR's quotient as a float, and its remainder."
  (%floating-quotient 'floor number divisor))

(defun fceiling (number &optional (divisor 1))
  "Return CEILING's quotient as a float, and its remainder."
  (%floating-quotient 'ceiling number divisor))

(defun ftruncate (number &optional (divisor 1))
  "Return TRUNCATE's quotient as a float, and its remainder."
  (%floating-quotient 'truncate number divisor))

(defun fround (number &optional (divisor 1))
  "Return ROUND's quotient as a float, and its remainder."
  (%floating-quotient 'round number divisor))

(defun mod (number divisor)
  "Return FLOOR's remainder, with DIVISOR's sign unless zero."
  (cond ((and (prim:%typep number ':fixnum) (prim:%typep divisor ':fixnum)
              (not (eql divisor 0)))
         (let ((r (rem number divisor)))
           (cond ((or (eql r 0) (eq (< r 0) (< divisor 0))) r)
                 (t (+ r divisor)))))
        (t (multiple-value-bind (q r) (ar:quotient-remainder 'floor number divisor)
             (declare (ignore q))
             r))))

(defun rem (number divisor)
  "Return TRUNCATE's remainder, with NUMBER's sign unless zero."
  (cond ((and (prim:%typep number ':fixnum) (prim:%typep divisor ':fixnum)
              (not (eql divisor 0)))
         (rem number divisor))
        (t (multiple-value-bind (q r) (ar:quotient-remainder 'truncate number divisor)
             (declare (ignore q))
             r))))

(defun gcd (&optional (a 0) (b 0) &rest integers)
  "Return the nonnegative greatest common divisor, or zero with no arguments."
  (let ((result (rep:i-gcd (rep:check-integer a) (rep:check-integer b))))
    (dolist (x integers result)
      (setq result (rep:i-gcd result (rep:check-integer x))))))

(defun lcm (&rest integers)
  "Return the nonnegative least common multiple, or one with no arguments."
  (let ((result 1))
    (dolist (x integers result)
      (rep:check-integer x)
      (setq result (if (or (eql x 0) (eql result 0)) 0
                      (rep:i-abs (rep:i* (rep:i-divide result (rep:i-gcd result x)) x)))))))

(defun %isqrt-estimate (n bits)
  "Return an integer differing from the square root of positive N by less than one.
BITS is the bit length of the floor of the root."
  (cond ((prim:%typep n ':fixnum)
         (let ((x (ash 1 bits)))
           (loop
             (let ((next (ash (+ x (prim:%quotient n x)) -1)))
               (when (>= next x)
                 (return x))
               (setq x next)))))
        (t
         ;; The high root X, shifted up K bits, misses by less than 2^K.
         ;; Since X >= 2^(K-1), one Newton step misses by less than one
         ;; before rounding down. Shift the dividend instead of the divisor.
         (let* ((k (ash bits -1))
                (x (%isqrt-estimate (rep:i-ash n (* -2 k)) (- bits k))))
           (rep:i+ (rep:i-ash x (1- k))
                   (rep:i-divide (rep:i-ash n (- (1+ k))) x))))))

(defun isqrt (integer)
  "Return the floor of the square root of the nonnegative INTEGER."
  (rep:check-integer integer)
  (when (minusp integer)
    (error 'type-error :datum integer :expected-type '(integer 0 *)))
  (cond ((eql integer 0) 0)
        (t (let ((x (%isqrt-estimate integer (ash (1+ (integer-length integer)) -1))))
             (if (and (not (prim:%typep integer ':fixnum))
                      (eql (rep:i-compare (rep:i* x x) integer) 1))
                 (1- x)
                 x)))))

(defun integer-decode-float (float)
  "Return FLOAT's integer significand, binary exponent, and sign.
Subnormal significands are not left-normalized; the exponent accounts for it."
  (let ((parts (prim:%primitive 'float-decode float)))
    (values (svref parts 0) (svref parts 1) (svref parts 2))))

(defun decode-float (float)
  "Return FLOAT's nonnegative normalized fraction, exponent, and float sign."
  (multiple-value-bind (significand exponent sign) (integer-decode-float float)
    (let ((length (integer-length significand)))
      (values (scale-float (float significand float) (- length))
              (if (eql significand 0) 0 (+ exponent length))
              (float sign float)))))

(defun scale-float (float integer)
  "Multiply FLOAT by two to the INTEGER power, retaining its format."
  (prim:%primitive 'float-scale float integer))

(defun float-radix (float)
  "Return the binary radix of FLOAT."
  (rep:check-float float)
  2)

(defun float-digits (float)
  "Return FLOAT's normal significand width."
  (rep:check-float float)
  (if (eql (rep:kind float) 2) 24 53))

(defun float-precision (float)
  "Return FLOAT's actual significand width, including subnormals and zeros."
  (integer-length (svref (prim:%primitive 'float-decode float) 0)))

(defun %simplest (low high closed)
  (let ((integer (ceiling low)))
    (when (and (not closed) (= integer low))
      (setq integer (1+ integer)))
    (cond ((or (< integer high) (and closed (= integer high))) integer)
          (t (let* ((whole (floor low))
                    (a (- low whole)) (b (- high whole))
                    (reciprocal (/ 1 b)))
               (+ whole
                  (/ 1 (cond ((zerop a)
                              (let ((n (ceiling reciprocal)))
                                (if (and (not closed) (= n reciprocal)) (1+ n) n)))
                             (t (%simplest reciprocal (/ 1 a) closed))))))))))

(defun rationalize (real)
  "Return the simplest rational in REAL's round-to-nearest rounding interval."
  (rep:check-real real)
  (cond ((rationalp real) real)
        ((zerop real) 0)
        ((> (rep:float-category real) 2) (rational real))
        ((not (minusp (svref (prim:%primitive 'float-decode real) 1))) (rational real))
        (t
         (let* ((negative (minusp real))
                (x (abs real)) (single (eql (rep:kind x) 2))
                (bits (if single (prim:%primitive 'single-bits x)
                          (prim:%primitive 'double-bits x)))
                (before (if single (prim:%primitive 'bits-single (rep:i- bits 1))
                            (prim:%primitive 'bits-double (rep:i- bits 1))))
                (after (if single (prim:%primitive 'bits-single (rep:i+ bits 1))
                           (prim:%primitive 'bits-double (rep:i+ bits 1))))
                (exact (rational x))
                (lower (/ (+ exact (rational before)) 2))
                (upper (if (eql (rep:float-category after) 3)
                           (+ exact (/ (- exact (rational before)) 2))
                           (/ (+ exact (rational after)) 2)))
                (result (%simplest lower upper (evenp bits))))
           (if negative (- result) result)))))
