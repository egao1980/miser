(defpackage #:miser-internal/numbers/representation
  (:use #:cl)
  (:import-from #:miser-ext #:defglobal)
  (:import-from #:miser-internal/kernel/objects #:mark-specialization)
  (:import-from #:miser-internal/kernel/primitives #:%complex1 #:%complex2)
  (:local-nicknames (#:prim #:miser-internal/kernel/primitives)
                    (#:tags #:miser-internal/kernel/widetags))
  (:export
   #:kind #:complex-kind-p #:complex-float-kind-p #:float-kind-p #:double-kind-p #:float-format
   #:check-number #:check-real #:check-integer #:check-float
   #:i+ #:i- #:i* #:i-negate #:i-compare #:i-divide #:i-ash
   #:i-abs #:i-gcd #:make-ratio #:%make-reduced-ratio #:to-float #:coerce-float
   #:float-category #:float-negative-p)
  (:documentation
   "Numeric representation, canonical construction, and the integer C boundary.
Kinds are integer 0, ratio 1, single 2, double 3, and rational/single/double
complex 4/5/6; -1 is not a number. Only this file inspects numeric widetags."))

(in-package #:miser-internal/numbers/representation)

(defglobal *kinds*
  (let ((table (prim:%allocate-vector ':s8-vector 256)))
    (dotimes (i 256)
      (prim:%set-aref1 table i -1))
    (prim:%set-aref1 table tags:+type-code-fixnum+ 0)
    (prim:%set-aref1 table tags:+widetag-bignum+ 0)
    (prim:%set-aref1 table tags:+widetag-ratio+ 1)
    (prim:%set-aref1 table tags:+type-code-single-float+ 2)
    (prim:%set-aref1 table tags:+type-code-flonum+ 3)
    (prim:%set-aref1 table tags:+widetag-double-float+ 3)
    (prim:%set-aref1 table tags:+widetag-complex-rational+ 4)
    (prim:%set-aref1 table tags:+widetag-complex-single-float+ 5)
    (prim:%set-aref1 table tags:+widetag-complex-double-float+ 6)
    table)
  "The numeric kind of each type code, including both representations of a double.")

(declaim (inline kind))
(defun kind (x)
  "Return the representation kind of X, or -1 for a non-number."
  (prim:%aref1 *kinds* (prim:%type-code x)))

(declaim (inline complex-kind-p complex-float-kind-p float-kind-p double-kind-p))

(defun complex-kind-p (kind)
  "True if KIND represents a complex number."
  (> kind 3))

(defun complex-float-kind-p (kind)
  "True if KIND represents a complex number with floating-point parts."
  (> kind 4))

(defun float-kind-p (kind)
  "True if KIND represents a real floating-point number."
  (or (eql kind 2) (eql kind 3)))

(defun double-kind-p (kind)
  "True if KIND represents a double-float or a complex of double-floats."
  (or (eql kind 3) (eql kind 6)))

(defun float-format (ak bk)
  "Return the common float kind for operands of kinds AK and BK, or NIL
when both have rational components."
  (cond ((or (double-kind-p ak) (double-kind-p bk)) 3)
        ((or (eql ak 2) (eql bk 2) (eql ak 5) (eql bk 5)) 2)
        (t nil)))

(defun %check (x maximum type)
  (let ((kind (kind x)))
    (when (or (eql kind -1) (> kind maximum))
      (error 'type-error :datum x :expected-type type)))
  x)

(defun check-number (x)
  "Require a number and return X."
  (%check x 6 'number))

(defun check-real (x)
  "Require a real number and return X."
  (%check x 3 'real))

(defun check-integer (x)
  "Require an integer and return X."
  (%check x 0 'integer))

(defun check-float (x)
  "Require a float and return X."
  (unless (float-kind-p (kind x))
    (error 'type-error :datum x :expected-type 'float))
  x)

(defun i+ (a b)
  "Add integers without invoking generic arithmetic."
  (prim:%primitive 'integer-add a b))

(defun i- (a b)
  "Subtract integers without invoking generic arithmetic."
  (prim:%primitive 'integer-subtract a b))

(defun i* (a b)
  "Multiply integers without invoking generic arithmetic."
  (prim:%primitive 'integer-multiply a b))

(mark-specialization #'i+ '#(:add #.(miser-internal/layout:opcode 'miser-internal/layout::add)))
(mark-specialization #'i- '#(:subtract #.(miser-internal/layout:opcode 'miser-internal/layout::sub)))
(mark-specialization #'i* '#(:multiply #.(miser-internal/layout:opcode 'miser-internal/layout::mul)))

(defun i-negate (a)
  "Negate an integer without invoking generic arithmetic."
  (prim:%primitive 'integer-negate a))

(defun i-compare (a b)
  "Compare integers, returning -1, 0, or 1."
  (prim:%primitive 'integer-compare a b))

(declaim (inline %short-divide))
(defun %short-divide (a b)
  (let ((pair (prim:%primitive 'integer-truncate a b)))
    (values (car pair) (cdr pair))))

(defun i-ash (a count)
  "Shift an integer without invoking generic arithmetic."
  (prim:%primitive 'integer-ash a count))

(defun integer-length (integer)
  "Return the number of bits excluding redundant sign bits."
  (prim:%primitive 'integer-length integer))

(defun i-abs (a)
  "Return the absolute value of an integer."
  (if (eql (i-compare a 0) -1) (i-negate a) a))

(defconstant +division-leaf-bits+ 8192
  "Maximum divisor length in bits at a leaf of a recursive division.")

(defun %divide-2n (a b n)
  "Divide nonnegative A of at most 2N bits by positive B of exactly N bits."
  (cond ((<= n +division-leaf-bits+) (%short-divide a b))
        (t
         (let* ((k (ash n -1))
                (mask (i- (i-ash 1 k) 1))
                (high (i-ash b (- k)))
                (low (prim:%primitive 'integer-logand b mask)))
           ;; Divide PREFIX by HIGH to estimate the quotient of
           ;; (PREFIX * 2^K + DIGIT) by B. Restoring the low parts can
           ;; only lower the estimate: the new remainder is less than B
           ;; and greater than -4B, since Q < 2^(N-K+1) and LOW < 2^K.
           (flet ((quotient-block (prefix digit)
                    (multiple-value-bind (q r) (%divide-2n prefix high (- n k))
                      (setq r (i- (i+ (i-ash r k) digit) (i* q low)))
                      (loop
                        (unless (eql (i-compare r 0) -1)
                          (return (values q r)))
                        (setq q (i- q 1) r (i+ r b))))))
             (multiple-value-bind (upper remainder)
                 (quotient-block (i-ash a (* -2 k))
                                 (prim:%primitive 'integer-logand (i-ash a (- k)) mask))
               (multiple-value-bind (lower rest)
                   (quotient-block remainder (prim:%primitive 'integer-logand a mask))
                 (values (i+ (i-ash upper k) lower) rest))))))))

(defun i-divide (a b)
  "Return the integer quotient and remainder of A divided by B."
  ;; Avoid a temporary pair for fixnums. Leave zero and the possible
  ;; overflow of MOST-NEGATIVE-FIXNUM / -1 to the primitive.
  (when (and (prim:%typep a ':fixnum) (prim:%typep b ':fixnum)
             (not (eql b 0)) (not (eql b -1)))
    (return-from i-divide (values (prim:%quotient a b) (rem a b))))
  ;; Split only when both halves are at least a leaf wide. Leave short
  ;; quotients and very uneven divisions to Algorithm D.
  (unless (and (eql (prim:%type-code b) tags:+widetag-bignum+)
               (eql (prim:%type-code a) tags:+widetag-bignum+)
               (let ((n (integer-length b)))
                 (and (>= n (* 2 +division-leaf-bits+))
                      (<= (+ n (ash n -1)) (integer-length a) (* 3 n)))))
    (return-from i-divide (%short-divide a b)))
  (let* ((negative-a (eql (i-compare a 0) -1))
         (negative-b (eql (i-compare b 0) -1))
         (x (if negative-a (i-negate a) a))
         (y (if negative-b (i-negate b) b))
         (n (integer-length y))
         ;; Scale both arguments equally until the dividend fits in 2N bits.
         (pad (max 0 (- (integer-length x) (* 2 n)))))
    (multiple-value-bind (q r) (%divide-2n (i-ash x pad) (i-ash y pad) (+ n pad))
      (setq r (i-ash r (- pad)))
      (values (if (eq negative-a negative-b) q (i-negate q))
              (if negative-a (i-negate r) r)))))

(defun i-gcd (a b)
  "Return the nonnegative greatest common divisor of two integers."
  (prim:%primitive 'integer-gcd a b))

(defun make-ratio (numerator denominator)
  "Construct a reduced rational with a positive denominator, demoting integers."
  (check-integer numerator)
  (check-integer denominator)
  (when (eql denominator 0)
    (error 'division-by-zero :operation '/ :operands (list numerator denominator)))
  (when (eql (i-compare denominator 0) -1)
    (setq numerator (i-negate numerator) denominator (i-negate denominator)))
  (let ((gcd (i-gcd numerator denominator)))
    (setq numerator (i-divide numerator gcd) denominator (i-divide denominator gcd)))
  (%make-reduced-ratio numerator denominator))

(defun %make-reduced-ratio (numerator denominator)
  "Construct the rational NUMERATOR/DENOMINATOR, integers already in lowest
terms with DENOMINATOR positive, demoting it to an integer if DENOMINATOR is 1."
  (cond ((eql denominator 1) numerator)
        (t (let ((ratio (prim:%allocate ':ratio 0)))
             (prim:%object-set ratio ':ratio ':numerator numerator)
             (prim:%object-set ratio ':ratio ':denominator denominator)
             ratio))))

(defun numberp (x)
  "Return true if X is a number."
  (prim:%typep x ':number))

(defun integerp (x)
  "Return true if X is an integer."
  (prim:%typep x ':integer))

(defun rationalp (x)
  "Return true if X is an integer or ratio."
  (let ((kind (kind x)))
    (or (eql kind 0) (eql kind 1))))

(defun realp (x)
  "Return true if X is a real number."
  (let ((kind (kind x)))
    (or (eql kind 0) (eql kind 1) (eql kind 2) (eql kind 3))))

(defun floatp (x)
  "Return true if X is a single or double float."
  (float-kind-p (kind x)))

(defun complexp (x)
  "Return true if X is any of the three complex representations."
  (complex-kind-p (kind x)))

(defun numerator (x)
  "Return the numerator of the rational X."
  (%check x 1 'rational)
  (if (eql (kind x) 0) x (prim:%object-ref x ':ratio ':numerator)))

(defun denominator (x)
  "Return the positive denominator of the rational X."
  (%check x 1 'rational)
  (if (eql (kind x) 0) 1 (prim:%object-ref x ':ratio ':denominator)))

(defun float-category (x)
  "Return 0 zero, 1 subnormal, 2 normal, 3 infinity, or 4 NaN."
  (prim:%primitive 'integer-logand (prim:%primitive 'float-classify x) 7))

(defun float-negative-p (x)
  "Return true if the sign bit of X is set, including negative zero."
  (not (eql 0 (prim:%primitive 'integer-logand
                              (prim:%primitive 'float-classify x) 8))))

(defun rational (x)
  "Return the exact rational value of the real X."
  (check-real x)
  (cond ((rationalp x) x)
        (t (let* ((parts (prim:%primitive 'float-decode x))
                  (significand (i* (svref parts 0) (svref parts 2)))
                  (exponent (svref parts 1)))
             (if (eql (i-compare exponent 0) -1)
                 (make-ratio significand (i-ash 1 (i-negate exponent)))
                 (i-ash significand exponent))))))

(defun %integer-float (x format)
  (if (eql format 2)
      (prim:%primitive 'integer-to-single x)
      (prim:%primitive 'integer-to-double x)))

(defun %ratio-float (x format)
  (let* ((n (i-abs (numerator x)))
         (d (denominator x))
         (precision (if (eql format 2) 24 53))
         (minimum (if (eql format 2) -126 -1022))
         (exponent (i- (integer-length n) (integer-length d))))
    (when (eql (if (eql (i-compare exponent 0) -1)
                  (i-compare (i-ash n (i-negate exponent)) d)
                  (i-compare n (i-ash d exponent)))
               -1)
      (setq exponent (i- exponent 1)))
    (let ((result
            (cond ((< exponent (i- minimum precision)) (%integer-float 0 format))
                  ((> exponent (if (eql format 2) 127 1023))
                   (prim:%primitive 'float-scale (%integer-float 1 format) exponent))
                  (t
                   ;; Round on the target format's grid, including subnormals.
                   (let ((shift (i- (i- precision 1)
                                    (if (< exponent minimum) minimum exponent))))
                     (cond ((< shift 0) (setq d (i-ash d (i-negate shift))))
                           (t (setq n (i-ash n shift))))
                     (multiple-value-bind (q r) (i-divide n d)
                       (let ((comparison (i-compare (i-ash r 1) d)))
                         (when (or (eql comparison 1)
                                   (and (eql comparison 0)
                                        (not (eql 0 (prim:%primitive 'integer-logand q 1)))))
                           (setq q (i+ q 1))))
                       (prim:%primitive 'float-scale (%integer-float q format)
                                        (i-negate shift))))))))
      (if (eql (i-compare (numerator x) 0) -1)
          (prim:%primitive 'float-multiply result (%integer-float -1 format))
          result))))

(defun to-float (x format)
  "Convert real X to kind FORMAT (2 single, 3 double), rounding only once."
  (check-real x)
  (case (kind x)
    ((0) (%integer-float x format))
    ((1) (%ratio-float x format))
    (otherwise
     (if (eql format 2)
         (prim:%primitive 'float-to-single x)
         (prim:%primitive 'float-to-double x)))))

(defun float (x &optional (prototype nil prototype-p))
  "Convert real X to PROTOTYPE's format, or preserve floats/default to single."
  (cond ((and (prim:%typep x ':fixnum) (prim:%typep prototype ':double-float))
         (prim:%primitive 'integer-to-double x))
        (t (check-real x)
           (let ((format (cond (prototype-p (kind (check-float prototype)))
                               ((floatp x) (kind x))
                               (t 2))))
             (to-float x format)))))

(defun coerce-float (x result-type)
  "Coerce real X to a float RESULT-TYPE, for the type system's COERCE dispatch."
  (case result-type
    ((float) (float x))
    ((single-float short-float) (to-float x 2))
    ((double-float long-float) (to-float x 3))
    (otherwise (error "Not a float result type: ~S." result-type))))

(defun %complex2 (real imag)
  "COMPLEX of two arguments."
  (cond ((or (and (prim:%typep real ':double-float) (prim:%typep imag ':double-float))
             (and (prim:%typep real ':single-float) (prim:%typep imag ':single-float)))
         (prim:%primitive 'float-complex real imag))
        ((and (prim:%typep real ':double-float) (prim:%typep imag ':fixnum))
         (prim:%primitive 'float-complex real (prim:%primitive 'integer-to-double imag)))
        ((and (prim:%typep real ':fixnum) (prim:%typep imag ':double-float))
         (prim:%primitive 'float-complex (prim:%primitive 'integer-to-double real) imag))
        (t
         (check-real real)
         (check-real imag)
         (let ((format (float-format (kind real) (kind imag))))
           (cond (format
                  (prim:%primitive 'float-complex (to-float real format) (to-float imag format)))
                 ((eql imag 0) real)
                 (t (let ((z (prim:%allocate ':complex-rational 0)))
                      (prim:%object-set z ':complex-rational ':real real)
                      (prim:%object-set z ':complex-rational ':imag imag)
                      z)))))))

(defun %complex1 (real)
  "COMPLEX of one argument. The missing part is a positive zero."
  (cond ((prim:%typep real ':double-float) (prim:%primitive 'float-complex real 0d0))
        ((prim:%typep real ':single-float) (prim:%primitive 'float-complex real 0f0))
        (t (%complex2 real 0))))

(defun complex (real &optional (imag 0))
  "Construct a canonical complex, coercing float parts to a common format."
  (%complex2 real imag))

(defun realpart (x)
  "Return the real component of X."
  (check-number x)
  (if (complexp x) (prim:%primitive 'complex-part x 0) x))

(defun imagpart (x)
  "Return the imaginary component, or a zero of a real X's type."
  ;; Use a zero of the known format. The multiplication preserves the
  ;; sign of zero and the usual treatment of infinities and NaNs.
  (cond ((prim:%typep x ':double-float) (prim:%primitive 'float-multiply x 0d0))
        ((prim:%typep x ':single-float) (prim:%primitive 'float-multiply x 0f0))
        (t (check-number x)
           (if (complexp x) (prim:%primitive 'complex-part x 1) 0))))

(defun float-sign (x &optional (y (float 1 x)))
  "Return Y's magnitude with X's sign bit, preserving signed zeros."
  (check-float x)
  (check-float y)
  (let* ((single (eql (kind y) 2))
         (bits (if single (prim:%primitive 'single-bits y)
                   (prim:%primitive 'double-bits y)))
         (sign (i-ash 1 (if single 31 63)))
         (magnitude (prim:%primitive 'integer-logand bits (i- sign 1)))
         (result (if (float-negative-p x) (i+ magnitude sign) magnitude)))
    (if single (prim:%primitive 'bits-single result)
        (prim:%primitive 'bits-double result))))
