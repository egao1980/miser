(defpackage #:miser-internal/numbers/powers
  (:use #:cl)
  (:local-nicknames (#:rep #:miser-internal/numbers/representation)
                    (#:ar #:miser-internal/numbers/arithmetic)
                    (#:real #:miser-internal/numbers/real)
                    (#:prim #:miser-internal/kernel/primitives))
  (:export #:power-format #:rational-exponent #:shift-rational
           #:integer-power #:rational-root #:positive-sqrt)
  (:documentation
   "Powers and roots needed even without transcendental functions.
The reader and decimal printer use integer powers; ABS of a rational complex
number uses SQRT."))

(in-package #:miser-internal/numbers/powers)

(defun power-format (x &optional y)
  (or (rep:float-format (rep:kind x) (rep:kind y)) 2))

(defun rational-exponent (x)
  (if (zerop x) 0
      (- (integer-length (rep:i-abs (numerator x))) (integer-length (denominator x)))))

(defun shift-rational (x count)
  (if (minusp count)
      (rep:make-ratio (numerator x) (rep:i-ash (denominator x) (- count)))
      (rep:make-ratio (rep:i-ash (numerator x) count) (denominator x))))

(defun integer-power (base exponent)
  (when (zerop exponent)
    (return-from integer-power
      (cond ((or (rationalp base) (eql (rep:kind base) 4)) 1)
            ((floatp base) (float 1 base))
            ((complexp base) (complex (float 1 (realpart base))
                                     (float 0 (realpart base))))
            (t 1))))
  (when (minusp exponent)
    ;; Squaring a rounded reciprocal compounds its error. Use POW when
    ;; conversion to the base's format cannot lose the exponent's parity.
    (when (and (floatp base) (<= (integer-length exponent) (float-digits base)))
      (return-from integer-power (prim:%primitive 'float-pow base (float exponent base))))
    (setq base (/ 1 base) exponent (- exponent)))
  (let ((result nil))
    (loop
      (when (oddp exponent)
        (setq result (cond (result (* result base))
                           (t base))))
      (setq exponent (rep:i-ash exponent -1))
      (when (zerop exponent) (return result))
      (setq base (* base base)))))

#+miser-no-transcendentals
(defun expt (base power)
  "Raise BASE to the integer POWER."
  (rep:check-number base)
  (check-type power integer)
  (integer-power base power))

(defun %integer-root (number degree)
  (cond ((< number 2) (values number t))
        ((= degree 2)
         (let ((root (isqrt number))) (values root (= (* root root) number))))
        ((> degree (integer-length number)) (values 1 nil))
        (t (let ((low 0) (high (rep:i-ash 1 (ceiling (integer-length number) degree))))
             (loop
               (when (= (- high low) 1)
                 (return (values low (= (integer-power low degree) number))))
               (let* ((middle (rep:i-ash (+ low high) -1))
                      (power (integer-power middle degree)))
                 (cond ((> power number) (setq high middle))
                       ((< power number) (setq low middle))
                       (t (return (values middle t))))))))))

(defun rational-root (number degree)
  (multiple-value-bind (n exact-n) (%integer-root (numerator number) degree)
    (multiple-value-bind (d exact-d) (%integer-root (denominator number) degree)
      (values (rep:make-ratio n d) (and exact-n exact-d)))))

(defun positive-sqrt (number format)
  (cond ((floatp number) (prim:%primitive 'float-sqrt number))
        (t (multiple-value-bind (root exact) (rational-root number 2)
             (cond (exact root)
                   (t (let* ((shift (floor (rational-exponent number) 2))
                             (scaled (rep:to-float (shift-rational number (* -2 shift)) format)))
                        (scale-float (prim:%primitive 'float-sqrt scaled) shift))))))))

(defun %complex-sqrt (z)
  (let ((a (realpart z)) (b (imagpart z)) (format (power-format z)))
    (when (and (rationalp a) (rationalp b))
      (multiple-value-bind (norm exact-norm) (rational-root (+ (* a a) (* b b)) 2)
        (when exact-norm
          (multiple-value-bind (u exact-u) (rational-root (/ (+ norm a) 2) 2)
            (multiple-value-bind (v exact-v) (rational-root (/ (- norm a) 2) 2)
              (when (and exact-u exact-v)
                (return-from %complex-sqrt (complex u (if (minusp b) (- v) v)))))))))
    (cond ((zerop b)
           (if (minusp a)
               (complex (rep:to-float 0 format)
                        (float-sign (rep:to-float b format) (positive-sqrt (- a) format)))
               (complex (abs (positive-sqrt a format)) (rep:to-float b format))))
          (t
           (let* ((ra (rational a)) (rb (rational b))
                  (exponent (max (rational-exponent ra) (rational-exponent rb)))
                  (shift (floor exponent 2))
                  (x (rep:to-float (shift-rational ra (* -2 shift)) format))
                  (y (rep:to-float (shift-rational rb (* -2 shift)) format))
                  (u (prim:%primitive 'float-sqrt
                                      (/ (+ (abs (complex x y)) (abs x)) (float 2 x))))
                  (large (scale-float u shift))
                  (small (rep:to-float (shift-rational (/ (abs rb) (* 2 (rational u))) (- shift))
                                      format)))
             (if (minusp a)
                 (complex small (float-sign (rep:to-float b format) large))
                 (complex large (float-sign (rep:to-float b format) small))))))))

(defun sqrt (number)
  "Return the principal square root, retaining perfect rational squares."
  (rep:check-number number)
  (cond ((complexp number) (%complex-sqrt number))
        ((minusp number) (complex (if (floatp number) (float 0 number) 0)
                                  (positive-sqrt (- number) (power-format number))))
        (t (positive-sqrt number (power-format number)))))

(defun conjugate (number)
  "Return the complex conjugate, or the real NUMBER unchanged."
  (rep:check-number number)
  (if (complexp number) (complex (realpart number) (- (imagpart number))) number))
