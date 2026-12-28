(defpackage #:miser-internal/format/digits
  (:use #:cl)
  (:export #:float-text #:shortest-digits #:fixed-digits #:unsigned-digits #:negative-p)
  (:documentation
   "Exact decimal digit generation shared by FORMAT and the Lisp printer.

The free-format algorithm generates the shortest digits that read back as
the float with the integer interval/margin method of Steele and White, How
to Print Floating-Point Numbers Accurately (1990), and Burger and Dybvig,
Printing Floating-Point Numbers Quickly and Accurately (PLDI 1996), sections
2-4 and 6: https://www.burgerrg.com/FP-Printing-PLDI96.pdf

Boundaries, scaling, and rounding are exact, in integers: there are no
cached powers of ten, and no calls to the host's floating-point printing."))

(in-package #:miser-internal/format/digits)

#-miser-xc-host
(defun %long-digits (integer base)
  "Return the digits of a nonnegative INTEGER in BASE, splitting it in halves by
powers of BASE down to integers that INTEGER-DIGITS converts."
  (let* ((width (floor 3840 (integer-length (1- base))))
         (powers (list (expt base width)))
         (texts '()))
    ;; The square of the last power is greater than INTEGER.
    (loop
      (let ((power (car powers)))
        (when (> (* 2 (integer-length power)) (1+ (integer-length integer)))
          (return))
        (push (* power power) powers)))
    (labels ((walk (integer powers padded)
               (cond ((null powers)
                      (let ((text (miser-internal/kernel/primitives:%primitive 'integer-digits integer base)))
                        (when (and padded (< (length text) width))
                          (push (make-string (- width (length text)) :initial-element #\0) texts))
                        (push text texts)))
                     (t (multiple-value-bind (high low) (truncate integer (car powers))
                          (cond ((or padded (plusp high))
                                 (walk high (cdr powers) padded)
                                 (walk low (cdr powers) t))
                                (t (walk low (cdr powers) nil))))))))
      (walk integer powers nil))
    (miser-internal/kernel/primitives:%primitive 'concatenated-string (nreverse texts))))

(defun unsigned-digits (integer base)
  "Return the digits of a nonnegative INTEGER in BASE."
  (unless (<= 2 base 36)
    (error "Invalid FORMAT radix: ~S." base))
  #-miser-xc-host
  (or (miser-internal/kernel/primitives:%primitive 'integer-digits integer base)
      (%long-digits integer base))
  #+miser-xc-host
  (let ((characters '()))
    (loop
      (multiple-value-bind (quotient remainder) (floor integer base)
        (push (digit-char remainder base) characters)
        (setq integer quotient))
      (when (zerop integer)
        (return (coerce characters 'string))))))

(defun negative-p (number)
  "True if NUMBER is negative, including a floating-point negative zero."
  (cond ((floatp number)
         #-miser-xc-host
         (not (eql 0 (logand 8 (miser-internal/kernel/primitives:%primitive 'float-classify number))))
         #+miser-xc-host
         (minusp (float-sign number)))
        (t (minusp number))))

(defun float-digit-list (float)
  "Return the shortest list of decimal digit characters of a finite nonzero
FLOAT's magnitude and the position of its decimal point. R/S is its scaled
value; MARGIN/S is the lower margin and also the upper unless UNEQUAL,
when the upper margin is twice as wide. Include the boundaries for even
significands. When two digits round-trip, choose the nearer, or the even
digit on a tie."
  (multiple-value-bind (significand exponent) (integer-decode-float float)
    (let* ((precision (float-digits float))
           (minimum (if (= precision 24) -149 -1074)))
      ;; Some hosts left-normalize subnormals; Miser returns their raw bits.
      #-miser
      (when (< exponent minimum)
        (setq significand (ash significand (- exponent minimum)) exponent minimum))
      (let* ((unequal (and (= significand (ash 1 (1- precision))) (> exponent minimum)))
             (shift (if unequal 2 1))
             (k (ceiling (* (+ exponent (integer-length significand) -1) 30103) 100000))
             ;; Dividing by 10^k shifts the binary exponent by -k, leaving
             ;; only the power of five to multiply into the numerator or denominator.
             (binary (- exponent k))
             (r (ash significand (+ shift (max binary 0))))
             (s (ash (if (plusp k) (expt 5 k) 1) (+ shift (max (- binary) 0))))
             (margin (ash 1 (max binary 0)))
             (even (evenp significand))
             (digits '()))
        (when (minusp k)
          (let ((scale (expt 5 (- k))))
            (setq r (* r scale) margin (* margin scale))))
        ;; Make k the least exponent for which the upper bound is below 10^k.
        (loop
          (let ((high (+ r (if unequal (* margin 2) margin))))
            (cond ((if even (>= high s) (> high s))
                   (setq s (* s 10) k (1+ k)))
                  ((if even (< (* high 10) s) (<= (* high 10) s))
                   (setq r (* r 10) margin (* margin 10) k (1- k)))
                  (t (return)))))
        (loop
          (multiple-value-bind (digit remainder) (truncate (* r 10) s)
            (setq r remainder margin (* margin 10))
            (let* ((upper (+ r (if unequal (* margin 2) margin)))
                   (low (if even (<= r margin) (< r margin)))
                   (high (if even (>= upper s) (> upper s))))
              (when (and high (or (not low)
                                  (let ((twice (* r 2)))
                                    (or (> twice s) (and (= twice s) (oddp digit))))))
                (incf digit))
              (push (digit-char digit) digits)
              (when (or low high)
                (return (values (nreverse digits) k))))))))))

(defun float-text (float)
  "Return the string of the shortest decimal digits of a finite nonzero FLOAT's
magnitude and the position of its decimal point."
  #-miser-xc-host
  (let ((pair (miser-internal/kernel/primitives:%primitive 'float-decimal float)))
    (values (car pair) (cdr pair)))
  #+miser-xc-host
  (multiple-value-bind (digits point) (float-digit-list float)
    (values (coerce digits 'string) point)))

(defun shortest-digits (number)
  "Return the shortest round-tripping decimal representation of finite NUMBER.
The three values are an unsigned digit string, the decimal point's
position relative to its start, and a negative-sign flag (including -0).
Thus 12.5 returns \"125\", 2, NIL. Ties are rounded to an even last digit.
NUMBER must be a binary single- or double-float."
  (unless (floatp number)
    (error 'type-error :datum number :expected-type 'float))
  (let ((negative-p (negative-p number)))
    (cond ((zerop number) (values "0" 1 negative-p))
          (t (multiple-value-bind (digits point) (float-text number)
               (values digits point negative-p))))))

(defun %scaled-float (float places)
  "Return the magnitude of FLOAT, which is less than 10^18, times 10^PLACES, where
PLACES isn't negative, rounded to an integer, ties to even."
  (multiple-value-bind (significand exponent) (integer-decode-float float)
    (let ((scaled (* significand (expt 10 places)))
          (shift (- exponent)))
      (cond ((<= shift 0) (ash scaled exponent))
            ((> shift (1+ (integer-length scaled))) 0)
            (t (let* ((quotient (ash scaled exponent))
                      (rest (- scaled (ash quotient shift)))
                      (half (ash 1 (1- shift))))
                 (cond ((or (> rest half) (and (= rest half) (oddp quotient)))
                        (1+ quotient))
                       (t quotient))))))))

(defun fixed-digits (number places)
  "Round finite real NUMBER to PLACES fractional decimal digits, ties to even.
Return an unsigned digit string, its decimal point position, and a
negative-sign flag. Trailing zeros are retained; leading fractional zeros
are represented by a zero or negative point position. Negative PLACES
rounds to the left of the decimal point. No floating-point scaling occurs."
  (unless (realp number)
    (error 'type-error :datum number :expected-type 'real))
  (unless (integerp places)
    (error 'type-error :datum places :expected-type 'integer))
  (let ((digits
          (or
           #-miser-xc-host
           (and (floatp number) (>= places 0)
                (miser-internal/kernel/primitives:%primitive 'float-fixed number places))
           (unsigned-digits
            (cond
              ((and (floatp number) (>= places 0) (< -1f18 number 1f18))
               (%scaled-float number places))
              (t
               (let ((exact (abs (rational number)))
                     (power (expt 10 (abs places))))
                 (cond ((minusp places)
                        (values (round (numerator exact) (* (denominator exact) power))))
                       (t (values (round (* (numerator exact) power) (denominator exact))))))))
            10))))
    (values digits (- (length digits) places) (negative-p number))))
