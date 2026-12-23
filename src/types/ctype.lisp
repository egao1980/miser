(defpackage #:miser-internal/types/ctype
  (:use #:cl)
  (:import-from #:miser-internal/kernel/primitives
                #:%typep
                #:%type-code
                #:%header-info
                #:%object-ref
                #:%primitive)
  (:import-from #:miser-internal/kernel/widetags
                #:+widetag-complex-single-float+
                #:+widetag-complex-double-float+
                #:+widetag-funcallable-instance+)
  (:import-from #:miser-internal/numbers/representation
                #:float-category
                #:float-negative-p)
  (:import-from #:miser-internal/arrays/storage
                #:known-element-type-code
                #:code-element-type)
  (:import-from #:miser-internal/types/deftype
                #:*deftype-epoch*
                #:type-expander
                #:type-expand-1
                #:type-expand)
  (:import-from #:miser-internal/types/classes
                #:class-specifier-p
                #:normalize-class-specifier
                #:class-subtype-p
                #:classes-disjoint-p
                #:class-instance-typep)
  (:import-from #:miser-ext #:type-name-p #:type-specifier-p)
  (:export
   #:parse-type
   #:forget-type-caches
   #:valid-type-specifier-p
   #:ctype-empty-p
   #:ctype-top-p
   #:ctype-definitely-inhabited-p
   #:ctype-has-uncertain-class-clause-p
   #:*class-clause-overflow-p*
   #:*unknown-types-uncertain-p*
   #:spec-equal-p
   #:ctype-subtype-p
   #:ctype-member-p
   #:ctype-union
   #:ctype-intersection
   #:ctype-negate
   #:ctype-subtract
   #:complex-part-representations
   #:target-upgraded-array-element-type
   #:target-upgraded-complex-part-type
   #:%parse-bound
   #:%parse-dimensions-spec
   #:%dims-subsumes-p
   #:%equal
   #:%proper-list-p
   #:%length
   #:%float-nan-p
   #:%float-infinity-p
   #:%real<
   #:%real<=
   #:%real>
   #:%real>=
   #:%object-array-info)
  (:documentation
   "Canonical type representation, boolean algebra, parser, and compiler queries."))

(in-package #:miser-internal/types/ctype)

;;;; List utilities and numeric predicates and comparisons

(defun %float-nan-p (x)
  (and (typep x 'float) (= (float-category x) 4)))

(defun %float-infinity-p (x)
  (and (typep x 'float) (= (float-category x) 3)))

;;; The comparisons and arithmetic of integers, which are often bignums here,
;;; call the integer primitives, which generic arithmetic reaches only through
;;; a trap.

(defun %int-cmp (a b)
  (cond ((and (%typep a ':fixnum) (%typep b ':fixnum))
         (cond ((< a b) -1) ((= a b) 0) (t 1)))
        (t (%primitive 'integer-compare a b))))

(defun %int= (a b) (= (%int-cmp a b) 0))
(defun %int< (a b) (< (%int-cmp a b) 0))
(defun %int<= (a b) (<= (%int-cmp a b) 0))
(defun %int> (a b) (> (%int-cmp a b) 0))

(defun %int1+ (a)
  (cond ((and (%typep a ':fixnum) (< a most-positive-fixnum)) (1+ a))
        (t (%primitive 'integer-add a 1))))

(defun %int1- (a)
  (cond ((and (%typep a ':fixnum) (> a most-negative-fixnum)) (1- a))
        (t (%primitive 'integer-subtract a 1))))

(defun %real-cmp (a b)
  "Return -1, 0, or 1 as the real A is less than, equal to, or greater than the
real B, or NIL if either is a NaN."
  (cond ((and (integerp a) (integerp b)) (%int-cmp a b))
        ((or (%float-nan-p a) (%float-nan-p b)) nil)
        ((and (typep a 'double-float) (typep b 'double-float))
         (cond ((< a b) -1) ((= a b) 0) (t 1)))
        ((or (%float-infinity-p a) (%float-infinity-p b))
         (flet ((rank (x)
                  (cond ((not (%float-infinity-p x)) 0)
                        ((float-negative-p x) -1)
                        (t 1))))
           (%int-cmp (rank a) (rank b))))
        (t (let* ((a (cond ((typep a 'float) (rational a)) (t a)))
                  (b (cond ((typep b 'float) (rational b)) (t b)))
                  (na (cond ((integerp a) a) (t (%object-ref a ':ratio ':numerator))))
                  (da (cond ((integerp a) 1) (t (%object-ref a ':ratio ':denominator))))
                  (nb (cond ((integerp b) b) (t (%object-ref b ':ratio ':numerator))))
                  (db (cond ((integerp b) 1) (t (%object-ref b ':ratio ':denominator)))))
             (%int-cmp (%primitive 'integer-multiply na db)
                       (%primitive 'integer-multiply nb da))))))

(defun %real= (a b) (eql (%real-cmp a b) 0))
(defun %real< (a b) (eql (%real-cmp a b) -1))
(defun %real<= (a b) (let ((c (%real-cmp a b))) (or (eql c -1) (eql c 0))))
(defun %real> (a b) (eql (%real-cmp a b) 1))
(defun %real>= (a b) (let ((c (%real-cmp a b))) (or (eql c 1) (eql c 0))))


(defun %member-eql (item list)
  (let ((cursor list))
    (loop
      (cond ((null cursor) (return nil))
            ((eql (car cursor) item) (return t))
            (t (setq cursor (cdr cursor)))))))

(defun %member-equal (item list)
  (let ((cursor list))
    (loop
      (cond ((null cursor) (return nil))
            ((%equal (car cursor) item) (return t))
            (t (setq cursor (cdr cursor)))))))

(defun %equal (a b)
  (cond ((eql a b) t)
        ((and (consp a) (consp b))
         (and (%equal (car a) (car b))
              (%equal (cdr a) (cdr b))))
        (t nil)))

(defun %reverse (list)
  (let ((acc '())
        (cursor list))
    (loop
      (when (null cursor) (return acc))
      (setq acc (cons (car cursor) acc))
      (setq cursor (cdr cursor)))))

(defun %append (a b)
  (let ((rev (%reverse a))
        (res b))
    (dolist (x rev res)
      (setq res (cons x res)))))

(defun %length (list)
  (let ((n 0)
        (cursor list))
    (loop
      (when (null cursor) (return n))
      (setq n (1+ n))
      (setq cursor (cdr cursor)))))

(defun %proper-list-p (object)
  (do ((slow object (cdr slow))
       (fast object (cddr fast)))
      ((atom fast) (null fast))
    (when (atom (cdr fast))
      (return (null (cdr fast))))
    (when (eq slow (cdr fast))
      (return nil))))

(defun %adjoin-eql (item list)
  (cond ((%member-eql item list) list)
        (t (cons item list))))

(defun %union-eql (a b)
  (let ((res b))
    (dolist (x a res)
      (setq res (%adjoin-eql x res)))))

(defun %intersection-eql (a b)
  (let ((acc '()))
    (dolist (x a (%reverse acc))
      (when (%member-eql x b)
        (setq acc (cons x acc))))))

(defun %set-difference-eql (a b)
  (let ((acc '()))
    (dolist (x a (%reverse acc))
      (unless (%member-eql x b)
        (setq acc (cons x acc))))))

;;;; Finite / cofinite EQL sets: (:members . list) or (:all-except . list)

(defparameter *fc-empty* (cons ':members '())
  "Empty finite/cofinite set.")

(defparameter *fc-full* (cons ':all-except '())
  "Universal cofinite set.")

(defun %fc-empty-p (fc)
  (and (eq (car fc) ':members) (null (cdr fc))))

(defun %fc-member-p (item fc)
  (cond ((eq (car fc) ':members) (%member-eql item (cdr fc)))
        (t (not (%member-eql item (cdr fc))))))

(defun %fc-singleton (item)
  (cons ':members (list item)))

(defun %fc-negate (fc)
  (cond ((eq (car fc) ':members) (cons ':all-except (cdr fc)))
        (t (cons ':members (cdr fc)))))

(defun %fc-union (a b)
  (let ((ma (car a)) (ia (cdr a))
        (mb (car b)) (ib (cdr b)))
    (cond ((and (eq ma ':members) (eq mb ':members))
           (cons ':members (%union-eql ia ib)))
          ((and (eq ma ':all-except) (eq mb ':all-except))
           (cons ':all-except (%intersection-eql ia ib)))
          ((eq ma ':all-except)
           (cons ':all-except (%set-difference-eql ia ib)))
          (t
           (cons ':all-except (%set-difference-eql ib ia))))))

(defun %fc-intersection (a b)
  (%fc-negate (%fc-union (%fc-negate a) (%fc-negate b))))

(defun %fc-subtract (a b)
  (%fc-intersection a (%fc-negate b)))

;;;; Closed integer intervals: sorted list of (low . high), low/high integer or '*

(defun %int-low-< (a b)
  (cond ((eq a '*) (not (eq b '*)))
        ((eq b '*) nil)
        (t (%int< a b))))

(defun %int-high-< (a b)
  (cond ((eq b '*) (not (eq a '*)))
        ((eq a '*) nil)
        (t (%int< a b))))

(defun %int-interval-valid-p (low high)
  (or (eq low '*) (eq high '*) (%int<= low high)))

(defun %int-high-max (a b)
  (cond ((%int-high-< a b) b) (t a)))

(defun %int-insert (interval list)
  (let ((low (car interval))
        (high (cdr interval)))
    (cond ((null list) (list interval))
          (t
           (let ((first-int (car list))
                 (rest-ints (cdr list)))
             (cond ((and (not (eq high '*))
                         (not (eq (car first-int) '*))
                         (%int< (%int1+ high) (car first-int)))
                    (cons interval list))
                   ((and (not (eq (cdr first-int) '*))
                         (not (eq low '*))
                         (%int< (%int1+ (cdr first-int)) low))
                    (cons first-int (%int-insert interval rest-ints)))
                   (t
                    (let ((new-low (cond ((%int-low-< low (car first-int)) low)
                                         (t (car first-int))))
                          (new-high (%int-high-max high (cdr first-int))))
                      (%int-insert (cons new-low new-high) rest-ints)))))))))

(defun %int-union (a b)
  (let ((res b))
    (dolist (iv a res)
      (setq res (%int-insert iv res)))))

(defun %int-negate (intervals)
  (cond ((null intervals) (list (cons '* '*)))
        (t
         (let ((acc '())
               (cursor-low '*)
               (rest intervals))
           (loop
             (when (null rest)
               (unless (eq cursor-low '*)
                 (setq acc (cons (cons cursor-low '*) acc)))
               (return (%reverse acc)))
             (let* ((iv (car rest))
                    (lo (car iv))
                    (hi (cdr iv)))
               (unless (eq lo '*)
                 (when (or (eq cursor-low '*) (%int<= cursor-low (%int1- lo)))
                   (setq acc (cons (cons cursor-low (%int1- lo)) acc))))
               (cond ((eq hi '*)
                      (setq cursor-low '*)
                      (return (%reverse acc)))
                     (t
                      (setq cursor-low (%int1+ hi))
                      (setq rest (cdr rest))))))))))

(defun %int-intersection (a b)
  (%int-negate (%int-union (%int-negate a) (%int-negate b))))

(defun %int-subtract (a b)
  (%int-intersection a (%int-negate b)))

;;;; Character intervals: closed intervals in [0, char-code-limit - 1]

(defparameter *char-full*
  (list (cons 0 (1- char-code-limit)))
  "All character codes.")

(defun %char-negate (intervals)
  (%int-intersection *char-full* (%int-negate intervals)))

;;;; Continuous intervals (low low-open-p high high-open-p) for ratios and floats

(defun %make-cont-iv (low low-open-p high high-open-p)
  (list low (not (null low-open-p)) high (not (null high-open-p))))

(defun %civ-low (iv) (car iv))
(defun %civ-low-open-p (iv) (cadr iv))
(defun %civ-high (iv) (car (cddr iv)))
(defun %civ-high-open-p (iv) (cadr (cddr iv)))

(defun %ratio-normalize-iv (low low-open-p high high-open-p)
  "Normalize a rational interval over the non-integer ratios Q \\ Z."
  (let ((lo-open (or low-open-p (eq low '*) (integerp low)))
        (hi-open (or high-open-p (eq high '*) (integerp high))))
    (cond ((or (eq low '*) (eq high '*))
           (%make-cont-iv low lo-open high hi-open))
          ((%real< low high)
           (%make-cont-iv low lo-open high hi-open))
          ((and (%real= low high) (not lo-open) (not hi-open))
           (%make-cont-iv low nil high nil))
          (t nil))))

(defun %cont-iv-valid-p (low low-open-p high high-open-p)
  (cond ((or (%float-nan-p low) (%float-nan-p high)) nil)
        ((or (eq low '*) (eq high '*)) t)
        ((%real< low high) t)
        ((%real= low high) (and (not low-open-p) (not high-open-p)))
        (t nil)))

(defun %cont-before-separate-p (iv1 iv2)
  "True if IV1 is strictly to the left of IV2 with a non-empty gap between them."
  (let ((h1 (%civ-high iv1))
        (h1-open (%civ-high-open-p iv1))
        (l2 (%civ-low iv2))
        (l2-open (%civ-low-open-p iv2)))
    (cond ((or (eq h1 '*) (eq l2 '*)) nil)
          ((%real< h1 l2) t)
          ((%real= h1 l2) (and h1-open l2-open))
          (t nil))))

(defun %cont-merge-bounds (iv1 iv2)
  (let ((l1 (%civ-low iv1)) (lo1 (%civ-low-open-p iv1))
        (h1 (%civ-high iv1)) (ho1 (%civ-high-open-p iv1))
        (l2 (%civ-low iv2)) (lo2 (%civ-low-open-p iv2))
        (h2 (%civ-high iv2)) (ho2 (%civ-high-open-p iv2)))
    (multiple-value-bind (low low-open)
        (cond ((eq l1 '*) (values '* t))
              ((eq l2 '*) (values '* t))
              ((%real< l1 l2) (values l1 lo1))
              ((%real> l1 l2) (values l2 lo2))
              (t (values l1 (and lo1 lo2))))
      (multiple-value-bind (high high-open)
          (cond ((eq h1 '*) (values '* t))
                ((eq h2 '*) (values '* t))
                ((%real> h1 h2) (values h1 ho1))
                ((%real< h1 h2) (values h2 ho2))
                (t (values h1 (and ho1 ho2))))
        (%make-cont-iv low low-open high high-open)))))

(defun %cont-insert (iv list)
  (cond ((null iv) list)
        ((null list) (list iv))
        (t
         (let ((first-iv (car list))
               (rest-ivs (cdr list)))
           (cond ((%cont-before-separate-p iv first-iv)
                  (cons iv list))
                 ((%cont-before-separate-p first-iv iv)
                  (cons first-iv (%cont-insert iv rest-ivs)))
                 (t
                  (%cont-insert (%cont-merge-bounds iv first-iv) rest-ivs)))))))

(defun %cont-union (a b)
  (let ((res b))
    (dolist (iv a res)
      (setq res (%cont-insert iv res)))))

(defun %cont-negate (intervals ratio-mode-p)
  (cond ((null intervals)
         (list (%make-cont-iv '* t '* t)))
        (t
         (let ((acc '())
               (cur-low '*)
               (cur-open t)
               (rest intervals))
           (loop
             (when (null rest)
               (unless (eq cur-low '*)
                 (let ((tail (cond (ratio-mode-p
                                    (%ratio-normalize-iv cur-low cur-open '* t))
                                   (t
                                    (%make-cont-iv cur-low cur-open '* t)))))
                   (when tail (setq acc (cons tail acc)))))
               (return (%reverse acc)))
             (let* ((iv (car rest))
                    (lo (%civ-low iv))
                    (lo-open (%civ-low-open-p iv))
                    (hi (%civ-high iv))
                    (hi-open (%civ-high-open-p iv)))
               (unless (eq lo '*)
                 (let ((seg (cond (ratio-mode-p
                                   (%ratio-normalize-iv cur-low cur-open lo (not lo-open)))
                                  ((%cont-iv-valid-p cur-low cur-open lo (not lo-open))
                                   (%make-cont-iv cur-low cur-open lo (not lo-open)))
                                  (t nil))))
                   (when seg (setq acc (cons seg acc)))))
               (cond ((eq hi '*)
                      (setq cur-low '*)
                      (return (%reverse acc)))
                     (t
                      (setq cur-low hi)
                      (setq cur-open (not hi-open))
                      (setq rest (cdr rest))))))))))

(defun %cont-intersection (a b ratio-mode-p)
  (cond ((or (null a) (null b)) '())
        (t (%cont-negate (%cont-union (%cont-negate a ratio-mode-p)
                                      (%cont-negate b ratio-mode-p))
                         ratio-mode-p))))

(defun %cont-subtract (a b ratio-mode-p)
  (cond ((null a) '())
        ((null b) a)
        (t (%cont-intersection a (%cont-negate b ratio-mode-p) ratio-mode-p))))

;;;; Float sets: (pos-zero-p neg-zero-p nan-fc . non-zero-index-intervals)
;;;; Non-zero finite floats are mapped monotonically and bijectively to signed
;;;; integer magnitude indices in [-max-idx, -1] U [1, max-idx], infinities to
;;;; -(max-idx+1) and +(max-idx+1), +0.0 and -0.0 to the first two booleans,
;;;; and NaN values to the finite/cofinite set NAN-FC.

(defparameter *float-empty* (list nil nil *fc-empty*)
  "Empty float set.")

(defparameter *single-float-max-index* 2139095039
  "Magnitude index of MOST-POSITIVE-SINGLE-FLOAT (#x7F7FFFFF).")

(defparameter *double-float-max-index* (1- (ash 2047 52))
  "Magnitude index of MOST-POSITIVE-DOUBLE-FLOAT (#x7FEFFFFFFFFFFFFF).")

(defun %float-max-index (zero)
  (cond ((typep zero 'single-float) *single-float-max-index*)
        (t *double-float-max-index*)))

(defun %float-full (zero)
  (let* ((max-idx (%float-max-index zero))
         (inf-idx (%int1+ max-idx))
         (neg-inf-idx (%primitive 'integer-negate inf-idx)))
    (list t t *fc-full*
          (cons neg-inf-idx -1)
          (cons 1 inf-idx))))

(defun %float-empty-p (fset)
  (and (null (car fset))
       (null (cadr fset))
       (%fc-empty-p (caddr fset))
       (null (cdddr fset))))

(defun %negative-zero-p (x)
  (let ((c (%primitive 'float-classify x)))
    (= c 8)))

(defun %float-index (x)
  "Map a non-zero non-NaN float X to its signed magnitude index."
  (cond ((%float-nan-p x) nil)
        ((%float-infinity-p x)
         (let* ((single-p (typep x 'single-float))
                (inf-idx (%int1+ (cond (single-p *single-float-max-index*)
                                       (t *double-float-max-index*)))))
           (cond ((float-negative-p x) (%primitive 'integer-negate inf-idx))
                 (t inf-idx))))
        (t
         (let* ((dec (%primitive 'float-decode x))
                (sig (svref dec 0))
                (exp (svref dec 1))
                (sign (svref dec 2))
                (single-p (typep x 'single-float))
                (e-min (cond (single-p -149) (t -1074)))
                (shift (cond (single-p 23) (t 52)))
                (mag (cond ((< exp e-min)
                            (%primitive 'integer-ash sig (- exp e-min)))
                           (t
                            (%primitive 'integer-add
                                        (%primitive 'integer-ash (- exp e-min) shift)
                                        sig)))))
           (cond ((< sign 0) (%primitive 'integer-negate mag))
                 (t mag))))))

(defun %pos-rational-float-bracket (n d single-p)
  "For positive integers N and D, return (values lo-mag hi-mag) where LO-MAG in
[0, max-idx] is the largest float magnitude index <= N/D and HI-MAG in
[1, max-idx+1] is the smallest float magnitude index >= N/D."
  (let* ((shift (cond (single-p 23) (t 52)))
         (e-min (cond (single-p -149) (t -1074)))
         (max-exp (cond (single-p 127) (t 1023)))
         (max-idx (cond (single-p *single-float-max-index*)
                        (t *double-float-max-index*)))
         (exponent (- (%primitive 'integer-length n)
                      (%primitive 'integer-length d))))
    (when (cond ((< exponent 0)
                 (%int< (%primitive 'integer-ash n (- exponent)) d))
                (t
                 (%int< n (%primitive 'integer-ash d exponent))))
      (setq exponent (1- exponent)))
    (cond ((< exponent e-min)
           (values 0 1))
          ((> exponent max-exp)
           (values max-idx (%int1+ max-idx)))
          (t
           (let* ((exp (cond ((< (- exponent shift) e-min) e-min)
                             (t (- exponent shift))))
                  (qr (cond ((< exp 0)
                             (%primitive 'integer-truncate
                                         (%primitive 'integer-ash n (- exp))
                                         d))
                            (t
                             (%primitive 'integer-truncate
                                         n
                                         (%primitive 'integer-ash d exp)))))
                  (sig (car qr))
                  (rem (cdr qr))
                  (lo-mag (%primitive 'integer-add
                                      (%primitive 'integer-ash (- exp e-min) shift)
                                      sig)))
             (cond ((%int= rem 0) (values lo-mag lo-mag))
                   (t (values lo-mag (%int1+ lo-mag)))))))))

(defun %real-float-bracket (r zero)
  "For any non-NaN real number R, return (values lo-idx hi-idx) around R in ZERO's format."
  (cond ((%float-infinity-p r)
         (let* ((inf-idx (%int1+ (%float-max-index zero)))
                (idx (cond ((float-negative-p r) (%primitive 'integer-negate inf-idx))
                           (t inf-idx))))
           (values idx idx)))
        ((%real= r 0)
         (values 0 0))
        ((or (and (typep zero 'single-float) (typep r 'single-float))
             (and (typep zero 'double-float) (typep r 'double-float)))
         (let ((idx (%float-index r)))
           (values idx idx)))
        (t
         (let* ((q (rational r))
                (num (cond ((integerp q) q)
                           (t (%object-ref q ':ratio ':numerator))))
                (den (cond ((integerp q) 1)
                           (t (%object-ref q ':ratio ':denominator))))
                (neg-p (%int< num 0))
                (abs-num (cond (neg-p (%primitive 'integer-negate num))
                               (t num))))
           (multiple-value-bind (lo-mag hi-mag)
               (%pos-rational-float-bracket abs-num den (typep zero 'single-float))
             (cond (neg-p
                    (values (%primitive 'integer-negate hi-mag)
                            (%primitive 'integer-negate lo-mag)))
                   (t
                    (values lo-mag hi-mag))))))))

(defun %float-make-range (low low-open-p high high-open-p zero)
  "Construct a float set for (float-type low high), splitting at ZERO."
  (cond ((not (%cont-iv-valid-p low low-open-p high high-open-p))
         *float-empty*)
        ((and (eq low '*) (eq high '*))
         (let* ((max-idx (%float-max-index zero))
                (inf-idx (%int1+ max-idx))
                (neg-inf-idx (%primitive 'integer-negate inf-idx)))
           (list t t *fc-empty*
                 (cons neg-inf-idx -1)
                 (cons 1 inf-idx))))
        (t
         ;; A bound of * includes the infinity on its side.
         (let* ((has-zero
                  (and (or (eq low '*) (%real< low 0) (and (%real= low 0) (not low-open-p)))
                       (or (eq high '*) (%real> high 0) (and (%real= high 0) (not high-open-p)))))
                (inf-idx (%int1+ (%float-max-index zero)))
                (neg-inf-idx (%primitive 'integer-negate inf-idx))
                (lo-idx (cond ((eq low '*) neg-inf-idx)
                              (t
                               (multiple-value-bind (b-lo b-hi)
                                   (%real-float-bracket low zero)
                                 (cond (low-open-p (%int1+ b-lo))
                                       (t b-hi))))))
                (hi-idx (cond ((eq high '*) inf-idx)
                              (t
                               (multiple-value-bind (b-lo b-hi)
                                   (%real-float-bracket high zero)
                                 (cond (high-open-p (%int1- b-hi))
                                       (t b-lo))))))
                (neg-lo (cond ((%int< lo-idx neg-inf-idx) neg-inf-idx) (t lo-idx)))
                (neg-hi (cond ((%int> hi-idx -1) -1) (t hi-idx)))
                (pos-lo (cond ((%int< lo-idx 1) 1) (t lo-idx)))
                (pos-hi (cond ((%int> hi-idx inf-idx) inf-idx) (t hi-idx)))
                (ivs '()))
           (when (%int<= pos-lo pos-hi)
             (setq ivs (cons (cons pos-lo pos-hi) ivs)))
           (when (%int<= neg-lo neg-hi)
             (setq ivs (cons (cons neg-lo neg-hi) ivs)))
           (list* has-zero has-zero *fc-empty* ivs)))))

(defun %float-singleton (x zero)
  (cond ((%float-nan-p x)
         (list nil nil (%fc-singleton x)))
        ((%real= x zero)
         (cond ((%negative-zero-p x) (list nil t *fc-empty*))
               (t (list t nil *fc-empty*))))
        (t
         (let ((idx (%float-index x)))
           (list nil nil *fc-empty* (cons idx idx))))))

(defun %float-union (a b)
  (list* (or (car a) (car b))
         (or (cadr a) (cadr b))
         (%fc-union (caddr a) (caddr b))
         (%int-union (cdddr a) (cdddr b))))

(defun %float-negate (fset zero)
  (let* ((full-ivs (cdddr (%float-full zero)))
         (comp-ivs (%int-intersection full-ivs (%int-negate (cdddr fset)))))
    (list* (not (car fset))
           (not (cadr fset))
           (%fc-negate (caddr fset))
           comp-ivs)))

(defun %float-intersection (a b zero)
  (%float-negate (%float-union (%float-negate a zero) (%float-negate b zero)) zero))

(defun %float-subtract (a b zero)
  (%float-intersection a (%float-negate b zero) zero))

;;;; Symbol sets: (nil-p keywords . other-symbols)

(defparameter *sym-empty*
  (cons nil (cons *fc-empty* *fc-empty*))
  "Empty symbol set.")

(defparameter *sym-full*
  (cons t (cons *fc-full* *fc-full*))
  "All symbols.")

(defun %sym-empty-p (sset)
  (and (null (car sset))
       (%fc-empty-p (cadr sset))
       (%fc-empty-p (cddr sset))))

(defun %sym-union (a b)
  (cons (or (car a) (car b))
        (cons (%fc-union (cadr a) (cadr b))
              (%fc-union (cddr a) (cddr b)))))

(defun %sym-negate (sset)
  (cons (not (car sset))
        (cons (%fc-negate (cadr sset))
              (%fc-negate (cddr sset)))))

(defun %sym-intersection (a b)
  (cons (and (car a) (car b))
        (cons (%fc-intersection (cadr a) (cadr b))
              (%fc-intersection (cddr a) (cddr b)))))

(defun %sym-subtract (a b)
  (%sym-intersection a (%sym-negate b)))

;;;; Array sets: list of slices (etag-list simple-p complex-p dims neg-dims)
;;;; The 14 upgraded element types partition all arrays.

(defparameter *upgraded-etag-list*
  '(nil
    bit
    (unsigned-byte 8)
    (signed-byte 8)
    (unsigned-byte 16)
    (signed-byte 16)
    (unsigned-byte 32)
    (signed-byte 32)
    (unsigned-byte 64)
    (signed-byte 64)
    character
    single-float
    double-float
    t)
  "Ordered list of all upgraded array element types in Miser.")

(defun %make-array-slice (etags simple-p complex-p dims neg-dims)
  (list etags (not (null simple-p)) (not (null complex-p)) dims neg-dims))

(defun %as-etags (s) (car s))
(defun %as-simple-p (s) (cadr s))
(defun %as-complex-p (s) (car (cddr s)))
(defun %as-dims (s) (cadr (cddr s)))
(defun %as-neg-dims (s) (car (cddr (cddr s))))

(defun %etag-intersection (a b)
  (let ((acc '()))
    (dolist (e a (%reverse acc))
      (when (%member-equal e b)
        (setq acc (cons e acc))))))

(defun %etag-complement (a)
  (let ((acc '()))
    (dolist (e *upgraded-etag-list* (%reverse acc))
      (unless (%member-equal e a)
        (setq acc (cons e acc))))))

(defun %dims-subsumes-p (d-super d-sub)
  "True if dimension specification D-SUPER covers every array shape in D-SUB."
  (cond ((eq d-super '*) t)
        ((eq d-sub '*) nil)
        ((not (= (%length d-super) (%length d-sub))) nil)
        (t
         (let ((c1 d-super)
               (c2 d-sub))
           (loop
             (when (null c1) (return t))
             (unless (or (eq (car c1) '*) (eql (car c1) (car c2)))
               (return nil))
             (setq c1 (cdr c1))
             (setq c2 (cdr c2)))))))

(defun %dims-intersect (d1 d2)
  "Return the intersection of dimension specs D1 and D2, or ':EMPTY if disjoint."
  (cond ((eq d1 '*) d2)
        ((eq d2 '*) d1)
        ((not (= (%length d1) (%length d2))) ':empty)
        (t
         (let ((c1 d1)
               (c2 d2)
               (acc '()))
           (loop
             (when (null c1) (return (%reverse acc)))
             (let ((a (car c1))
                   (b (car c2)))
               (cond ((eq a '*) (setq acc (cons b acc)))
                     ((eq b '*) (setq acc (cons a acc)))
                     ((eql a b) (setq acc (cons a acc)))
                     (t (return ':empty))))
             (setq c1 (cdr c1))
             (setq c2 (cdr c2)))))))

(defun %normalize-array-slice (etags simple-p complex-p dims neg-dims)
  (cond ((or (null etags)
             (and (not simple-p) (not complex-p))
             (eq dims ':empty))
         nil)
        (t
         (let ((filtered-neg '())
               (exhausted nil))
           (dolist (nd neg-dims)
             (let ((inter (%dims-intersect dims nd)))
               (cond ((eq inter ':empty) nil)
                     ((%dims-subsumes-p nd dims)
                      (setq exhausted t))
                     (t
                      (unless (%member-equal inter filtered-neg)
                        (setq filtered-neg (cons inter filtered-neg)))))))
           (cond (exhausted nil)
                 (t (%make-array-slice etags simple-p complex-p dims
                                       (%reverse filtered-neg))))))))

(defun %array-slice-intersect (s1 s2)
  (let ((etags (%etag-intersection (%as-etags s1) (%as-etags s2)))
        (simple-p (and (%as-simple-p s1) (%as-simple-p s2)))
        (complex-p (and (%as-complex-p s1) (%as-complex-p s2)))
        (dims (%dims-intersect (%as-dims s1) (%as-dims s2)))
        (neg-dims (%append (%as-neg-dims s1) (%as-neg-dims s2))))
    (%normalize-array-slice etags simple-p complex-p dims neg-dims)))

(defun %array-slice-negate (s)
  "Return the list of array slices representing the complement of slice S."
  (let ((etags (%as-etags s))
        (comp-etags (%etag-complement (%as-etags s)))
        (simple-p (%as-simple-p s))
        (complex-p (%as-complex-p s))
        (dims (%as-dims s))
        (neg-dims (%as-neg-dims s))
        (res '()))
    ;; 1. Arrays with element types outside ETAGS.
    (let ((s-etag (%normalize-array-slice comp-etags t t '* '())))
      (when s-etag (setq res (cons s-etag res))))
    ;; 2. Arrays with ETAGS but opposite simplicity.
    (when (not simple-p)
      (let ((s-simp (%normalize-array-slice etags t nil '* '())))
        (when s-simp (setq res (cons s-simp res)))))
    (when (not complex-p)
      (let ((s-comp (%normalize-array-slice etags nil t '* '())))
        (when s-comp (setq res (cons s-comp res)))))
    ;; 3. Arrays with ETAGS and matching simplicity, but dimensions outside DIMS.
    (unless (eq dims '*)
      (let ((s-dim (%normalize-array-slice etags simple-p complex-p '* (list dims))))
        (when s-dim (setq res (cons s-dim res)))))
    ;; 4. Arrays with ETAGS, matching simplicity, and dimensions in NEG-DIMS.
    (dolist (nd neg-dims)
      (let ((s-nd (%normalize-array-slice etags simple-p complex-p nd '())))
        (when s-nd (setq res (cons s-nd res)))))
    (%reverse res)))

(defun %array-slice-subsumes-p (super sub)
  "Return T if array slice SUPER contains every array in slice SUB."
  (and (or (not (%as-simple-p sub)) (%as-simple-p super))
       (or (not (%as-complex-p sub)) (%as-complex-p super))
       (%dims-subsumes-p (%as-dims super) (%as-dims sub))
       (let ((super-etags (%as-etags super)))
         (dolist (e (%as-etags sub) t)
           (unless (%member-equal e super-etags)
             (return nil))))
       (let ((sub-dims (%as-dims sub))
             (sub-negs (%as-neg-dims sub)))
         (dolist (nd-super (%as-neg-dims super) t)
           (let ((inter (%dims-intersect sub-dims nd-super)))
             (unless (or (eq inter ':empty)
                         (dolist (nd-sub sub-negs nil)
                           (when (%dims-subsumes-p nd-sub inter)
                             (return t))))
               (return nil)))))))

(defun %array-adjoin-slice (slice slices)
  (dolist (existing slices)
    (when (%array-slice-subsumes-p existing slice)
      (return-from %array-adjoin-slice slices)))
  (let ((acc '()))
    (dolist (existing slices (%append (%reverse acc) (list slice)))
      (unless (%array-slice-subsumes-p slice existing)
        (setq acc (cons existing acc))))))

(defun %array-union (a b)
  (let ((acc a))
    (dolist (s b acc)
      (setq acc (%array-adjoin-slice s acc)))))

(defun %array-intersection (a b)
  (let ((acc '()))
    (dolist (s1 a acc)
      (dolist (s2 b)
        (let ((inter (%array-slice-intersect s1 s2)))
          (when inter
            (setq acc (%array-adjoin-slice inter acc))))))))

(defun %array-negate (slices)
  (let ((res (list (%make-array-slice *upgraded-etag-list* t t '* '()))))
    (dolist (s slices res)
      (setq res (%array-intersection res (%array-slice-negate s))))))

(defun %array-subtract (a b)
  (%array-intersection a (%array-negate b)))

;;;; Class and function sets
;;;; Ordinary functions (non-generic) are tracked by a finite/cofinite set.
;;;; Classes (including generic-function, standard-object, structure-object,
;;;; conditions, streams, user defstructs, CLOS classes) are represented as a
;;;; union of clauses (pos-classes . neg-classes).

(defun %normalize-class-clause (pos neg)
  (let ((norm-pos '())
        (norm-neg '())
        (contradiction nil))
    (dolist (c pos)
      (let ((nc (normalize-class-specifier c)))
        (unless (%member-equal nc norm-pos)
          (setq norm-pos (cons nc norm-pos)))))
    (dolist (d neg)
      (let ((nd (normalize-class-specifier d)))
        (unless (%member-equal nd norm-neg)
          (setq norm-neg (cons nd norm-neg)))))
    ;; Check pairwise disjointness in POS.
    (let ((c1 norm-pos))
      (loop
        (when (or contradiction (null c1)) (return nil))
        (let ((c2 (cdr c1)))
          (loop
            (when (null c2) (return nil))
            (when (classes-disjoint-p (car c1) (car c2))
              (setq contradiction t)
              (return nil))
            (setq c2 (cdr c2))))
        (setq c1 (cdr c1))))
    ;; Check if any POS is a subtype of any NEG.
    (unless contradiction
      (dolist (p norm-pos)
        (dolist (n norm-neg)
          (when (class-subtype-p p n)
            (setq contradiction t)))))
    (cond (contradiction nil)
          (t
           ;; Drop supertypes in POS that are implied by a more specific POS.
           (let ((min-pos '()))
             (dolist (p norm-pos)
               (let ((redundant nil))
                 (dolist (other norm-pos)
                   (when (and (not (equal p other))
                              (class-subtype-p other p))
                     (setq redundant t)))
                 (unless redundant
                   (setq min-pos (cons p min-pos)))))
             ;; Drop NEG entries that are disjoint from some POS entry.
             (let ((min-neg '()))
               (dolist (n norm-neg)
                 (let ((disjoint nil))
                   (dolist (p min-pos)
                     (when (classes-disjoint-p p n)
                       (setq disjoint t)))
                   (unless disjoint
                     (setq min-neg (cons n min-neg)))))
               (cons (%reverse min-pos) (%reverse min-neg))))))))

(defparameter *top-classes*
  '(structure-object standard-object condition restart
    stream package hash-table pathname readtable random-state
    miser-ext:weak-pointer miser-ext:weak-vector)
  "Top-level roots of the class/instance sort.")

(defparameter *max-class-clauses* 64
  "Maximum number of DNF class clauses before flagging overflow.")

(defvar *class-clause-overflow-p* nil
  "Set to T when class-clause expansion exceeds *MAX-CLASS-CLAUSES*.")

(defun %classes-full ()
  (mapcar (lambda (root) (cons (list root) '())) *top-classes*))

(defun %class-clause-subsumes-p (super sub)
  "Return T if class clause SUPER = (pos1 . neg1) contains every instance in SUB = (pos2 . neg2)."
  (let ((pos1 (car super))
        (neg1 (cdr super))
        (pos2 (car sub))
        (neg2 (cdr sub)))
    (and (dolist (p1 pos1 t)
           (unless (dolist (p2 pos2 nil)
                     (when (class-subtype-p p2 p1)
                       (return t)))
             (return nil)))
         (dolist (n1 neg1 t)
           (unless (or (dolist (n2 neg2 nil)
                         (when (class-subtype-p n1 n2)
                           (return t)))
                       (dolist (p2 pos2 nil)
                         (when (classes-disjoint-p p2 n1)
                           (return t))))
             (return nil))))))

(defun %classes-adjoin-clause (clause clauses)
  (dolist (existing clauses)
    (when (%class-clause-subsumes-p existing clause)
      (return-from %classes-adjoin-clause clauses)))
  (let ((acc '())
        (count 1))
    (dolist (existing clauses)
      (unless (%class-clause-subsumes-p clause existing)
        (setq acc (cons existing acc))
        (setq count (1+ count))))
    (when (> count *max-class-clauses*)
      (setq *class-clause-overflow-p* t)
      (return-from %classes-adjoin-clause (%reverse acc)))
    (%append (%reverse acc) (list clause))))

(defun %class-clause-subtract-one (clause sub)
  "Subtract class clause SUB from CLAUSE without expanding *TOP-CLASSES*."
  (let ((pos (car clause))
        (neg (cdr clause))
        (sub-pos (car sub))
        (sub-neg (cdr sub))
        (res '()))
    (dolist (p sub-pos)
      (let ((c (%normalize-class-clause pos (cons p neg))))
        (when c (setq res (cons c res)))))
    (dolist (n sub-neg)
      (let ((c (%normalize-class-clause (cons n pos) neg)))
        (when c (setq res (cons c res)))))
    (%reverse res)))

(defun %classes-intersection (a b)
  (let ((acc '()))
    (dolist (c1 a acc)
      (dolist (c2 b)
        (when *class-clause-overflow-p*
          (return-from %classes-intersection acc))
        (let ((inter (%normalize-class-clause (%append (car c1) (car c2))
                                              (%append (cdr c1) (cdr c2)))))
          (when inter
            (setq acc (%classes-adjoin-clause inter acc))))))))

(defun %classes-subtract (a b)
  (let ((current a)
        (unit-subs '())
        (complex-subs '()))
    ;; Subtract positive-only clauses first so negative literals accumulate
    ;; before branching on negated literals in complex clauses.
    (dolist (sub b)
      (cond ((null (cdr sub))
             (setq unit-subs (cons sub unit-subs)))
            (t
             (setq complex-subs (cons sub complex-subs)))))
    (dolist (sub (%append (%reverse unit-subs) (%reverse complex-subs)) current)
      (when (or (null current) *class-clause-overflow-p*)
        (return current))
      (let ((next '()))
        (dolist (c current)
          (when *class-clause-overflow-p*
            (return nil))
          (dolist (piece (%class-clause-subtract-one c sub))
            (when *class-clause-overflow-p*
              (return nil))
            (setq next (%classes-adjoin-clause piece next))))
        (setq current next)))))

(defun %classes-negate (clauses)
  (%classes-subtract (%classes-full) clauses))

(defun %classes-union (a b)
  (let ((acc a))
    (dolist (c b acc)
      (when *class-clause-overflow-p*
        (return acc))
      (setq acc (%classes-adjoin-clause c acc)))))

;;;; Master CTYPE representation and Cons rectangle algebra

(defparameter *lits-empty* (cons '() '())
  "Empty literal pair (pos-lits . neg-lits).")

(defstruct (ctype (:constructor %make-ctype
                      (integers ratios single-floats double-floats complex-rationals
                       complex-singles complex-doubles characters symbols conses arrays
                       functions classes &optional (literals *lits-empty*)))
                  (:constructor %ctype)
                  (:conc-name %ct-) (:copier nil) (:predicate nil))
  "A canonical type: its members of each sort of object, as the sections above
represent them, and LITERALS, (members . non-members), objects listed apart
from their sorts. The keyword constructor %CTYPE makes a type with no members
but those of the sorts given."
  (integers '())
  (ratios '())
  (single-floats *float-empty*)
  (double-floats *float-empty*)
  (complex-rationals *fc-empty*)
  (complex-singles *fc-empty*)
  (complex-doubles *fc-empty*)
  (characters '())
  (symbols *sym-empty*)
  (conses '())
  (arrays '())
  (functions *fc-empty*)
  (classes '())
  (literals *lits-empty*))

(defun %ct-pos-lits (ct) (car (%ct-literals ct)))
(defun %ct-neg-lits (ct) (cdr (%ct-literals ct)))

(defparameter *ctype-empty* (%ctype)
  "Canonical empty type (NIL).")

;; Forward declaration of *ctype-top* initialized after cons helpers.
(defvar *ctype-top* nil
  "Canonical universal type (T).")

(defun %rect-car (rect)
  (let ((x (car rect)))
    (cond ((eq x ':top) *ctype-top*)
          (t x))))

(defun %rect-cdr (rect)
  (let ((x (cdr rect)))
    (cond ((eq x ':top) *ctype-top*)
          (t x))))

(defun ctype-empty-p (ct)
  "Return true if the canonical type CT has no inhabitants."
  (and (null (%ct-integers ct))
       (null (%ct-ratios ct))
       (%float-empty-p (%ct-single-floats ct))
       (%float-empty-p (%ct-double-floats ct))
       (%fc-empty-p (%ct-complex-rationals ct))
       (%fc-empty-p (%ct-complex-singles ct))
       (%fc-empty-p (%ct-complex-doubles ct))
       (null (%ct-characters ct))
       (%sym-empty-p (%ct-symbols ct))
       (null (%ct-conses ct))
       (null (%ct-arrays ct))
       (%fc-empty-p (%ct-functions ct))
       (null (%ct-classes ct))
       (null (%ct-pos-lits ct))))

(defun ctype-has-uncertain-class-clause-p (ct)
  "Return true if CT contains a conjunction of multiple non-disjoint classes."
  (dolist (clause (%ct-classes ct) nil)
    (when (consp (cdar clause))
      (return t))))

(defun ctype-definitely-inhabited-p (ct)
  "Return true if CT has at least one concrete sort or single-class clause."
  (or (not (null (%ct-integers ct)))
      (not (null (%ct-ratios ct)))
      (not (%float-empty-p (%ct-single-floats ct)))
      (not (%float-empty-p (%ct-double-floats ct)))
      (not (%fc-empty-p (%ct-complex-rationals ct)))
      (not (%fc-empty-p (%ct-complex-singles ct)))
      (not (%fc-empty-p (%ct-complex-doubles ct)))
      (not (null (%ct-characters ct)))
      (not (%sym-empty-p (%ct-symbols ct)))
      (not (null (%ct-conses ct)))
      (not (null (%ct-arrays ct)))
      (not (%fc-empty-p (%ct-functions ct)))
      (not (null (%ct-pos-lits ct)))
      (dolist (clause (%ct-classes ct) nil)
        (when (and (consp (car clause)) (null (cdar clause)))
          (return t)))))

;;;; Membership testing on canonical types (used for cons/array/instance literals)

(defun %int-member-p (n intervals)
  (let ((rest intervals))
    (loop
      (when (null rest) (return nil))
      (let* ((iv (car rest))
             (lo (car iv))
             (hi (cdr iv)))
        (when (and (or (eq lo '*) (%int<= lo n))
                   (or (eq hi '*) (%int<= n hi)))
          (return t)))
      (setq rest (cdr rest)))))

(defun %cont-member-p (x intervals)
  (let ((rest intervals))
    (loop
      (when (null rest) (return nil))
      (let* ((iv (car rest))
             (lo (%civ-low iv))
             (lo-open (%civ-low-open-p iv))
             (hi (%civ-high iv))
             (hi-open (%civ-high-open-p iv)))
        (when (and (or (eq lo '*) (cond (lo-open (%real< lo x)) (t (%real<= lo x))))
                   (or (eq hi '*) (cond (hi-open (%real< x hi)) (t (%real<= x hi)))))
          (return t)))
      (setq rest (cdr rest)))))

(defun %float-member-p (x fset zero)
  (cond ((%float-nan-p x) (%fc-member-p x (caddr fset)))
        ((%real= x zero)
         (cond ((%negative-zero-p x) (cadr fset))
               (t (car fset))))
        (t (%int-member-p (%float-index x) (cdddr fset)))))

(defun %header-dimensions (header)
  (let ((rank (%header-info header))
        (dims '()))
    (dotimes (i rank)
      (setq dims (cons (miser-internal/arrays/storage:header-dimension header (- rank 1 i)) dims)))
    dims))

(defun %object-array-info (object)
  "If OBJECT is an array, return (values T upgraded-etag simple-p dimensions).
Otherwise return (values NIL NIL NIL NIL)."
  (cond ((miser-internal/arrays/storage:data-vector-p object)
         (values t
                 (miser-internal/arrays/storage:code-element-type (%type-code object))
                 t
                 (list (%header-info object))))
        ((miser-internal/arrays/storage:header-p object)
         (let* ((simp (miser-internal/arrays/storage:simple-array-p object))
                (data (miser-internal/arrays/storage:array-data object))
                (etag (cond ((null data) 'nil)
                            (t (miser-internal/arrays/storage:code-element-type (%type-code data))))))
           (values t etag simp (%header-dimensions object))))
        (t
         (values nil nil nil nil))))

(defun %structural-member-p (object ct)
  "Test if OBJECT is in the structural (non-literal) part of CT."
  (cond ((consp object)
         (let ((rest (%ct-conses ct)))
           (loop
             (when (null rest) (return nil))
             (let ((rect (car rest)))
               (when (and (or (eq (car rect) ':top)
                              (ctype-member-p (car object) (car rect)))
                          (or (eq (cdr rect) ':top)
                              (ctype-member-p (cdr object) (cdr rect))))
                 (return t)))
             (setq rest (cdr rest)))))
        (t
         (multiple-value-bind (arr-p et simp dims)
             (%object-array-info object)
           (cond (arr-p
                  (let ((rest (%ct-arrays ct)))
                    (loop
                      (when (null rest) (return nil))
                      (let ((s (car rest)))
                        (when (and (%member-equal et (%as-etags s))
                                   (cond (simp (%as-simple-p s)) (t (%as-complex-p s)))
                                   (%dims-subsumes-p (%as-dims s) dims)
                                   (let ((excluded nil))
                                     (dolist (nd (%as-neg-dims s) (not excluded))
                                       (when (%dims-subsumes-p nd dims)
                                         (setq excluded t)))))
                          (return t)))
                      (setq rest (cdr rest)))))
                 (t
                  (let ((rest (%ct-classes ct)))
                    (loop
                      (when (null rest) (return nil))
                      (let* ((clause (car rest))
                             (pos (car clause))
                             (neg (cdr clause))
                             (ok t))
                        (dolist (p pos)
                          (unless (class-instance-typep object p)
                            (setq ok nil)))
                        (when ok
                          (dolist (n neg)
                            (when (class-instance-typep object n)
                              (setq ok nil))))
                        (when ok (return t)))
                      (setq rest (cdr rest))))))))))

(defun %funcallable-instance-p (object)
  (eq (%type-code object) +widetag-funcallable-instance+))

(defun ctype-member-p (object ct)
  "Return T if OBJECT is an inhabitant of canonical type CT."
  (cond ((eq ct *ctype-top*) t)
        ((eq ct *ctype-empty*) nil)
        ((integerp object)
         (%int-member-p object (%ct-integers ct)))
        ((typep object 'ratio)
         (%cont-member-p object (%ct-ratios ct)))
        ((typep object 'single-float)
         (%float-member-p object (%ct-single-floats ct) 0.0f0))
        ((typep object 'double-float)
         (%float-member-p object (%ct-double-floats ct) 0.0d0))
        ((typep object 'complex)
         (let ((tc (%type-code object)))
           (cond ((eq tc +widetag-complex-single-float+)
                  (%fc-member-p object (%ct-complex-singles ct)))
                 ((eq tc +widetag-complex-double-float+)
                  (%fc-member-p object (%ct-complex-doubles ct)))
                 (t
                  (%fc-member-p object (%ct-complex-rationals ct))))))
        ((characterp object)
         (%int-member-p (char-code object) (%ct-characters ct)))
        ((null object)
         (car (%ct-symbols ct)))
        ((keywordp object)
         (%fc-member-p object (cadr (%ct-symbols ct))))
        ((symbolp object)
         (%fc-member-p object (cddr (%ct-symbols ct))))
        ((and (functionp object) (not (%funcallable-instance-p object)))
         (%fc-member-p object (%ct-functions ct)))
        (t
         (or (%member-eql object (%ct-pos-lits ct))
             (and (%structural-member-p object ct)
                  (not (%member-eql object (%ct-neg-lits ct))))))))

;;;; Cons rectangle operations: list of (car-ctype . cdr-ctype) where both non-empty

(defun %make-cons-rect (car-ct cdr-ct)
  (cond ((or (ctype-empty-p car-ct) (ctype-empty-p cdr-ct)) nil)
        (t (cons (cond ((or (eq car-ct *ctype-top*)
                            (and *ctype-top* (ctype-top-p car-ct)))
                        ':top)
                       (t car-ct))
                 (cond ((or (eq cdr-ct *ctype-top*)
                            (and *ctype-top* (ctype-top-p cdr-ct)))
                        ':top)
                       (t cdr-ct))))))

(defun %cons-subtract-one (rect sub)
  "Subtract rectangle SUB = (C . D) from RECT = (A . B), returning 0, 1, or 2 rectangles."
  (let* ((a (%rect-car rect))
         (b (%rect-cdr rect))
         (c (%rect-car sub))
         (d (%rect-cdr sub))
         (a-minus-c (ctype-subtract a c))
         (a-inter-c (ctype-intersection a c))
         (b-minus-d (ctype-subtract b d))
         (r1 (%make-cons-rect a-minus-c b))
         (r2 (%make-cons-rect a-inter-c b-minus-d))
         (res '()))
    (when r2 (setq res (cons r2 res)))
    (when r1 (setq res (cons r1 res)))
    res))

(defun %cons-subtract (rects1 rects2)
  (let ((current rects1))
    (dolist (sub rects2 current)
      (let ((next '()))
        (dolist (r current)
          (setq next (%append next (%cons-subtract-one r sub))))
        (setq current next)))))

(defun %cons-negate (rects)
  (%cons-subtract (list (cons ':top ':top)) rects))

(defun %cons-union (rects1 rects2)
  ;; Keep rectangles disjoint to prevent blowup on repeated unions/negations.
  (%append rects1 (%cons-subtract rects2 rects1)))

(defun %cons-intersection (rects1 rects2)
  (let ((acc '()))
    (dolist (r1 rects1 acc)
      (dolist (r2 rects2)
        (let ((inter (%make-cons-rect (ctype-intersection (%rect-car r1) (%rect-car r2))
                                      (ctype-intersection (%rect-cdr r1) (%rect-cdr r2)))))
          (when inter
            (setq acc (%cons-union acc (list inter)))))))))

(setq *ctype-top*
      (%make-ctype (list (cons '* '*))
                   (list (%make-cont-iv '* t '* t))
                   (%float-full 0.0f0)
                   (%float-full 0.0d0)
                   *fc-full*
                   *fc-full*
                   *fc-full*
                   *char-full*
                   *sym-full*
                   (list (cons ':top ':top))
                   (list (%make-array-slice *upgraded-etag-list* t t '* '()))
                   *fc-full*
                   (%classes-full)))

(defun %reconcile-binary-literals (a b merged-struct mode)
  (let ((candidates (%union-eql (%union-eql (%ct-pos-lits a) (%ct-neg-lits a))
                                (%union-eql (%ct-pos-lits b) (%ct-neg-lits b))))
        (pos '())
        (neg '()))
    (dolist (x candidates (cons (%reverse pos) (%reverse neg)))
      (let ((in-target (case mode
                         ((:union) (or (ctype-member-p x a) (ctype-member-p x b)))
                         ((:intersection) (and (ctype-member-p x a) (ctype-member-p x b)))
                         ((:subtract) (and (ctype-member-p x a) (not (ctype-member-p x b))))))
            (in-struct (%structural-member-p x merged-struct)))
        (cond ((and in-target (not in-struct))
               (setq pos (cons x pos)))
              ((and (not in-target) in-struct)
               (setq neg (cons x neg))))))))

(defun %with-literals (merged a b mode)
  "Return MERGED, the MODE of the sorts of A and B, which is :UNION,
:INTERSECTION, or :SUBTRACT, with the literals of A and B that it keeps."
  (when (or (%ct-pos-lits a) (%ct-neg-lits a) (%ct-pos-lits b) (%ct-neg-lits b))
    (setf (%ct-literals merged) (%reconcile-binary-literals a b merged mode)))
  merged)

(defun ctype-union (a b)
  "Return the canonical union of CTYPEs A and B."
  (cond ((eq a b) a)
        ((or (eq a *ctype-top*) (eq b *ctype-top*)) *ctype-top*)
        ((ctype-empty-p a) b)
        ((ctype-empty-p b) a)
        (t
         (let ((merged (%make-ctype (%int-union (%ct-integers a) (%ct-integers b))
                                    (%cont-union (%ct-ratios a) (%ct-ratios b))
                                    (%float-union (%ct-single-floats a) (%ct-single-floats b))
                                    (%float-union (%ct-double-floats a) (%ct-double-floats b))
                                    (%fc-union (%ct-complex-rationals a) (%ct-complex-rationals b))
                                    (%fc-union (%ct-complex-singles a) (%ct-complex-singles b))
                                    (%fc-union (%ct-complex-doubles a) (%ct-complex-doubles b))
                                    (%int-union (%ct-characters a) (%ct-characters b))
                                    (%sym-union (%ct-symbols a) (%ct-symbols b))
                                    (%cons-union (%ct-conses a) (%ct-conses b))
                                    (%array-union (%ct-arrays a) (%ct-arrays b))
                                    (%fc-union (%ct-functions a) (%ct-functions b))
                                    (%classes-union (%ct-classes a) (%ct-classes b)))))
           (%with-literals merged a b ':union)))))

(defun ctype-negate (ct)
  "Return the canonical complement of CTYPE CT within T."
  (cond ((eq ct *ctype-empty*) *ctype-top*)
        ((eq ct *ctype-top*) *ctype-empty*)
        (t
         (%make-ctype (%int-negate (%ct-integers ct))
                      (%cont-negate (%ct-ratios ct) t)
                      (%float-negate (%ct-single-floats ct) 0.0f0)
                      (%float-negate (%ct-double-floats ct) 0.0d0)
                      (%fc-negate (%ct-complex-rationals ct))
                      (%fc-negate (%ct-complex-singles ct))
                      (%fc-negate (%ct-complex-doubles ct))
                      (%char-negate (%ct-characters ct))
                      (%sym-negate (%ct-symbols ct))
                      (%cons-negate (%ct-conses ct))
                      (%array-negate (%ct-arrays ct))
                      (%fc-negate (%ct-functions ct))
                      (%classes-negate (%ct-classes ct))
                      (cons (%ct-neg-lits ct) (%ct-pos-lits ct))))))

(defun ctype-intersection (a b)
  "Return the canonical intersection of CTYPEs A and B."
  (cond ((eq a b) a)
        ((eq a *ctype-top*) b)
        ((eq b *ctype-top*) a)
        ((or (ctype-empty-p a) (ctype-empty-p b)) *ctype-empty*)
        (t
         (let ((merged (%make-ctype
                        (let ((ia (%ct-integers a)) (ib (%ct-integers b)))
                          (cond ((or (null ia) (null ib)) '()) (t (%int-intersection ia ib))))
                        (let ((ra (%ct-ratios a)) (rb (%ct-ratios b)))
                          (cond ((or (null ra) (null rb)) '()) (t (%cont-intersection ra rb t))))
                        (let ((fa (%ct-single-floats a)) (fb (%ct-single-floats b)))
                          (cond ((or (%float-empty-p fa) (%float-empty-p fb)) *float-empty*)
                                (t (%float-intersection fa fb 0.0f0))))
                        (let ((fa (%ct-double-floats a)) (fb (%ct-double-floats b)))
                          (cond ((or (%float-empty-p fa) (%float-empty-p fb)) *float-empty*)
                                (t (%float-intersection fa fb 0.0d0))))
                        (let ((ca (%ct-complex-rationals a)) (cb (%ct-complex-rationals b)))
                          (cond ((or (%fc-empty-p ca) (%fc-empty-p cb)) *fc-empty*)
                                (t (%fc-intersection ca cb))))
                        (let ((ca (%ct-complex-singles a)) (cb (%ct-complex-singles b)))
                          (cond ((or (%fc-empty-p ca) (%fc-empty-p cb)) *fc-empty*)
                                (t (%fc-intersection ca cb))))
                        (let ((ca (%ct-complex-doubles a)) (cb (%ct-complex-doubles b)))
                          (cond ((or (%fc-empty-p ca) (%fc-empty-p cb)) *fc-empty*)
                                (t (%fc-intersection ca cb))))
                        (let ((ca (%ct-characters a)) (cb (%ct-characters b)))
                          (cond ((or (null ca) (null cb)) '()) (t (%int-intersection ca cb))))
                        (let ((sa (%ct-symbols a)) (sb (%ct-symbols b)))
                          (cond ((or (%sym-empty-p sa) (%sym-empty-p sb)) *sym-empty*)
                                (t (%sym-intersection sa sb))))
                        (let ((ca (%ct-conses a)) (cb (%ct-conses b)))
                          (cond ((or (null ca) (null cb)) '()) (t (%cons-intersection ca cb))))
                        (let ((aa (%ct-arrays a)) (ab (%ct-arrays b)))
                          (cond ((or (null aa) (null ab)) '()) (t (%array-intersection aa ab))))
                        (let ((fa (%ct-functions a)) (fb (%ct-functions b)))
                          (cond ((or (%fc-empty-p fa) (%fc-empty-p fb)) *fc-empty*)
                                (t (%fc-intersection fa fb))))
                        (let ((cla (%ct-classes a)) (clb (%ct-classes b)))
                          (cond ((or (null cla) (null clb)) '())
                                (t (%classes-intersection cla clb)))))))
           (%with-literals merged a b ':intersection)))))

(defun ctype-subtract (a b)
  "Return the canonical set difference A \\ B."
  (cond ((eq a b) *ctype-empty*)
        ((eq b *ctype-top*) *ctype-empty*)
        ((ctype-empty-p a) *ctype-empty*)
        ((ctype-empty-p b) a)
        ((eq a *ctype-top*) (ctype-negate b))
        (t
         (let ((merged (%make-ctype
                        (let ((ia (%ct-integers a)) (ib (%ct-integers b)))
                          (cond ((null ia) '()) ((null ib) ia) (t (%int-subtract ia ib))))
                        (let ((ra (%ct-ratios a)) (rb (%ct-ratios b)))
                          (cond ((null ra) '()) ((null rb) ra) (t (%cont-subtract ra rb t))))
                        (let ((fa (%ct-single-floats a)) (fb (%ct-single-floats b)))
                          (cond ((%float-empty-p fa) *float-empty*)
                                ((%float-empty-p fb) fa)
                                (t (%float-subtract fa fb 0.0f0))))
                        (let ((fa (%ct-double-floats a)) (fb (%ct-double-floats b)))
                          (cond ((%float-empty-p fa) *float-empty*)
                                ((%float-empty-p fb) fa)
                                (t (%float-subtract fa fb 0.0d0))))
                        (let ((ca (%ct-complex-rationals a)) (cb (%ct-complex-rationals b)))
                          (cond ((%fc-empty-p ca) *fc-empty*)
                                ((%fc-empty-p cb) ca)
                                (t (%fc-subtract ca cb))))
                        (let ((ca (%ct-complex-singles a)) (cb (%ct-complex-singles b)))
                          (cond ((%fc-empty-p ca) *fc-empty*)
                                ((%fc-empty-p cb) ca)
                                (t (%fc-subtract ca cb))))
                        (let ((ca (%ct-complex-doubles a)) (cb (%ct-complex-doubles b)))
                          (cond ((%fc-empty-p ca) *fc-empty*)
                                ((%fc-empty-p cb) ca)
                                (t (%fc-subtract ca cb))))
                        (let ((ca (%ct-characters a)) (cb (%ct-characters b)))
                          (cond ((null ca) '()) ((null cb) ca) (t (%int-subtract ca cb))))
                        (let ((sa (%ct-symbols a)) (sb (%ct-symbols b)))
                          (cond ((%sym-empty-p sa) *sym-empty*)
                                ((%sym-empty-p sb) sa)
                                (t (%sym-subtract sa sb))))
                        (let ((ca (%ct-conses a)) (cb (%ct-conses b)))
                          (cond ((null ca) '()) ((null cb) ca) (t (%cons-subtract ca cb))))
                        (let ((aa (%ct-arrays a)) (ab (%ct-arrays b)))
                          (cond ((null aa) '()) ((null ab) aa) (t (%array-subtract aa ab))))
                        (let ((fa (%ct-functions a)) (fb (%ct-functions b)))
                          (cond ((%fc-empty-p fa) *fc-empty*)
                                ((%fc-empty-p fb) fa)
                                (t (%fc-subtract fa fb))))
                        (let ((cla (%ct-classes a)) (clb (%ct-classes b)))
                          (cond ((null cla) '())
                                ((null clb) cla)
                                (t (%classes-subtract cla clb)))))))
           (%with-literals merged a b ':subtract)))))

(defun ctype-subtype-p (a b)
  "Return T if canonical type A is a subset of canonical type B."
  (ctype-empty-p (ctype-subtract a b)))

(defun ctype-top-p (ct)
  "Return T if canonical type CT equals the universal type T."
  (ctype-empty-p (ctype-negate ct)))

;;;; Parsing numeric bounds and EQL singletons

(defun %bound-p (object name)
  "True if OBJECT can be a bound of the numeric type NAME."
  (case name
    ((integer) (integerp object))
    ((rational) (typep object 'rational))
    ((float) (typep object 'float))
    ((single-float) (typep object 'single-float))
    ((double-float) (typep object 'double-float))
    (otherwise (typep object 'real))))

(defun %parse-bound (bound name)
  (cond ((eq bound '*) (values '* nil))
        ((and (consp bound) (null (cdr bound)) (%bound-p (car bound) name))
         (values (car bound) t))
        ((%bound-p bound name)
         (values bound nil))
        (t
         (error "Invalid bound ~S in ~S type specifier." bound name))))

(defun %ratio-ceiling (q)
  (let ((qr (%primitive 'integer-truncate (%object-ref q ':ratio ':numerator)
                        (%object-ref q ':ratio ':denominator))))
    (cond ((%int> (cdr qr) 0) (%int1+ (car qr)))
          (t (car qr)))))

(defun %ratio-floor (q)
  (let ((qr (%primitive 'integer-truncate (%object-ref q ':ratio ':numerator)
                        (%object-ref q ':ratio ':denominator))))
    (cond ((%int< (cdr qr) 0) (%int1- (car qr)))
          (t (car qr)))))

(defun %rational-int-range (low low-open high high-open)
  (let ((lo (cond ((eq low '*) '*)
                  ((integerp low) (cond (low-open (%int1+ low)) (t low)))
                  (t (%ratio-ceiling low))))
        (hi (cond ((eq high '*) '*)
                  ((integerp high) (cond (high-open (%int1- high)) (t high)))
                  (t (%ratio-floor high)))))
    (cond ((%int-interval-valid-p lo hi) (list (cons lo hi)))
          (t '()))))

(defun %rational-bound (bound)
  "Return the bound of the rationals bounded by the real BOUND."
  (cond ((or (eq bound '*) (%float-infinity-p bound)) '*)
        (t (rational bound))))

(defun %parse-range (name low-spec high-spec)
  "Return the canonical type of (NAME LOW-SPEC HIGH-SPEC), where NAME is INTEGER,
RATIONAL, REAL, FLOAT, SINGLE-FLOAT, or DOUBLE-FLOAT."
  (multiple-value-bind (low low-open)
      (%parse-bound low-spec name)
    (multiple-value-bind (high high-open)
        (%parse-bound high-spec name)
      (let ((ct (%ctype)))
        (when (and (member name '(integer rational real))
                   (%cont-iv-valid-p low low-open high high-open)
                   ;; No rational is above positive or below negative infinity.
                   (not (and (%float-infinity-p low) (not (float-negative-p low))))
                   (not (and (%float-infinity-p high) (float-negative-p high))))
          (let ((low (%rational-bound low))
                (high (%rational-bound high)))
            (setf (%ct-integers ct) (%rational-int-range low low-open high high-open))
            (unless (eq name 'integer)
              (let ((ratios (%ratio-normalize-iv low low-open high high-open)))
                (setf (%ct-ratios ct) (and ratios (list ratios)))))))
        (when (member name '(single-float float real))
          (setf (%ct-single-floats ct) (%float-make-range low low-open high high-open 0.0f0)))
        (when (member name '(double-float float real))
          (setf (%ct-double-floats ct) (%float-make-range low low-open high high-open 0.0d0)))
        ct))))

(defun %eql-pair (object)
  "Return (values lower-ctype upper-ctype exact-p) for (EQL OBJECT)."
  (cond ((integerp object)
         (let ((ct (%ctype :integers (list (cons object object)))))
           (values ct ct t)))
        ((typep object 'ratio)
         (let ((ct (%ctype :ratios (list (%make-cont-iv object nil object nil)))))
           (values ct ct t)))
        ((typep object 'single-float)
         (let ((ct (%ctype :single-floats (%float-singleton object 0.0f0))))
           (values ct ct t)))
        ((typep object 'double-float)
         (let ((ct (%ctype :double-floats (%float-singleton object 0.0d0))))
           (values ct ct t)))
        ((typep object 'complex)
         (let* ((tc (%type-code object))
                (ct (cond ((eq tc +widetag-complex-single-float+)
                           (%ctype :complex-singles (%fc-singleton object)))
                          ((eq tc +widetag-complex-double-float+)
                           (%ctype :complex-doubles (%fc-singleton object)))
                          (t
                           (%ctype :complex-rationals (%fc-singleton object))))))
           (values ct ct t)))
        ((characterp object)
         (let* ((code (char-code object))
                (ct (%ctype :characters (list (cons code code)))))
           (values ct ct t)))
        ((null object)
         (let ((ct (%ctype :symbols (cons t (cons *fc-empty* *fc-empty*)))))
           (values ct ct t)))
        ((keywordp object)
         (let ((ct (%ctype :symbols (cons nil (cons (%fc-singleton object) *fc-empty*)))))
           (values ct ct t)))
        ((symbolp object)
         (let ((ct (%ctype :symbols (cons nil (cons *fc-empty* (%fc-singleton object))))))
           (values ct ct t)))
        ((and (functionp object) (not (%funcallable-instance-p object)))
         (let ((ct (%ctype :functions (%fc-singleton object))))
           (values ct ct t)))
        (t
         (let ((ct (%ctype :literals (cons (list object) '()))))
           (values ct ct t)))))

;;;; Upgraded element types for arrays and complexes

(defparameter *upgraded-etag-ctypes*
  (list (cons 'bit (%ctype :integers (list (cons 0 1))))
        (cons '(unsigned-byte 8) (%ctype :integers (list (cons 0 255))))
        (cons '(signed-byte 8) (%ctype :integers (list (cons -128 127))))
        (cons '(unsigned-byte 16) (%ctype :integers (list (cons 0 65535))))
        (cons '(signed-byte 16) (%ctype :integers (list (cons -32768 32767))))
        (cons '(unsigned-byte 32) (%ctype :integers (list (cons 0 4294967295))))
        (cons '(signed-byte 32)
              (%ctype :integers (list (cons -2147483648 2147483647))))
        (cons '(unsigned-byte 64)
              (%ctype :integers (list (cons 0 18446744073709551615))))
        (cons '(signed-byte 64)
              (%ctype :integers (list (cons -9223372036854775808 9223372036854775807))))
        (cons 'character (%ctype :characters *char-full*))
        (cons 'single-float (%ctype :single-floats (%float-full 0.0f0)))
        (cons 'double-float (%ctype :double-floats (%float-full 0.0d0))))
  "Precomputed (etag . ctype) pairs for specialized array element types.")

(defvar *upgraded-etag-cache* nil
  "EQUAL hash-table cache mapping type specifiers to upgraded array element types.")

(defvar *upgraded-etag-cache-epoch* -1
  "Value of *DEFTYPE-EPOCH* when *UPGRADED-ETAG-CACHE* was last populated.")

(defun forget-type-caches ()
  "Empty the cache of upgraded array element types, which holds the type
specifiers it was asked about, so that stripping does not keep them."
  (setq *upgraded-etag-cache* nil))

(defun target-upgraded-array-element-type (type-specifier &optional environment)
  "Return the upgraded array element type for TYPE-SPECIFIER in Miser."
  (let ((code (known-element-type-code type-specifier)))
    (cond ((not (eq code ':unknown)) (code-element-type code))
          (t
           (when (null environment)
             (cond ((null *upgraded-etag-cache*)
                    (setq *upgraded-etag-cache* (make-hash-table :test 'equal))
                    (setq *upgraded-etag-cache-epoch* *deftype-epoch*))
                   ((not (eql *upgraded-etag-cache-epoch* *deftype-epoch*))
                    (clrhash *upgraded-etag-cache*)
                    (setq *upgraded-etag-cache-epoch* *deftype-epoch*)))
             (multiple-value-bind (cached found-p)
                 (gethash type-specifier *upgraded-etag-cache*)
               (when found-p
                 (return-from target-upgraded-array-element-type cached))))
           (multiple-value-bind (lower upper)
               (parse-type type-specifier environment)
             (declare (ignore lower))
             (let ((result
                     (cond ((ctype-empty-p upper) 'nil)
                           (t
                            (let ((rest *upgraded-etag-ctypes*))
                              (loop
                                (when (null rest) (return 't))
                                (let ((entry (car rest)))
                                  (when (ctype-subtype-p upper (cdr entry))
                                    (return (car entry))))
                                (setq rest (cdr rest))))))))
               (when (null environment)
                 (setf (gethash type-specifier *upgraded-etag-cache*) result))
               result))))))

(defun %parse-dimensions-spec (dims-spec name)
  (cond ((eq dims-spec '*) '*)
        ((and (integerp dims-spec) (>= dims-spec 0))
         (let ((acc '()))
           (dotimes (i dims-spec acc)
             (setq acc (cons '* acc)))))
        ((%proper-list-p dims-spec)
         (dolist (d dims-spec dims-spec)
           (unless (or (eq d '*) (and (integerp d) (>= d 0)))
             (error "Invalid dimension ~S in ~S type specifier." d name))))
        (t
         (error "Invalid dimensions ~S in ~S type specifier." dims-spec name))))

(defun %parse-array-spec (simple-only-p element-spec dims-spec environment name)
  (let* ((etags (cond ((eq element-spec '*) *upgraded-etag-list*)
                      (t (list (target-upgraded-array-element-type element-spec environment)))))
         (dims (%parse-dimensions-spec dims-spec name))
         (slice (%normalize-array-slice etags t (not simple-only-p) dims '())))
    (cond (slice (%ctype :arrays (list slice)))
          (t *ctype-empty*))))

;;;; Master type parser: returns (values lower-ctype upper-ctype exact-p)

(defparameter *null-ctype*
  (%ctype :symbols (cons t (cons *fc-empty* *fc-empty*)))
  "Canonical CTYPE for NULL.")

(defparameter *keyword-ctype*
  (%ctype :symbols (cons nil (cons *fc-full* *fc-empty*)))
  "Canonical CTYPE for KEYWORD.")

(defparameter *symbol-ctype*
  (%ctype :symbols *sym-full*)
  "Canonical CTYPE for SYMBOL.")

(defparameter *boolean-ctype*
  (%ctype :symbols (cons t (cons *fc-empty* (%fc-singleton 't))))
  "Canonical CTYPE for BOOLEAN.")

(defparameter *cons-ctype*
  (%ctype :conses (list (cons ':top ':top)))
  "Canonical CTYPE for CONS.")

(defparameter *list-ctype*
  (ctype-union *null-ctype* *cons-ctype*)
  "Canonical CTYPE for LIST.")

(defparameter *atom-ctype*
  (ctype-negate *cons-ctype*)
  "Canonical CTYPE for ATOM.")

(defparameter *integer-ctype*
  (%ctype :integers (list (cons '* '*)))
  "Canonical CTYPE for INTEGER.")

(defparameter *fixnum-ctype*
  (%ctype :integers (list (cons most-negative-fixnum most-positive-fixnum)))
  "Canonical CTYPE for FIXNUM.")

(defparameter *bignum-ctype*
  (%ctype :integers (list (cons '* (1- most-negative-fixnum))
                          (cons (1+ most-positive-fixnum) '*)))
  "Canonical CTYPE for BIGNUM.")

(defparameter *bit-ctype*
  (%ctype :integers (list (cons 0 1)))
  "Canonical CTYPE for BIT.")

(defparameter *ratio-ctype*
  (%ctype :ratios (list (%make-cont-iv '* t '* t)))
  "Canonical CTYPE for RATIO.")

(defparameter *rational-ctype*
  (ctype-union *integer-ctype* *ratio-ctype*)
  "Canonical CTYPE for RATIONAL.")

(defparameter *single-float-ctype*
  (%ctype :single-floats (%float-full 0.0f0))
  "Canonical CTYPE for SINGLE-FLOAT.")

(defparameter *double-float-ctype*
  (%ctype :double-floats (%float-full 0.0d0))
  "Canonical CTYPE for DOUBLE-FLOAT.")

(defparameter *float-ctype*
  (ctype-union *single-float-ctype* *double-float-ctype*)
  "Canonical CTYPE for FLOAT.")

(defparameter *real-ctype*
  (ctype-union *rational-ctype* *float-ctype*)
  "Canonical CTYPE for REAL.")

(defparameter *complex-ctype*
  (%ctype :complex-rationals *fc-full* :complex-singles *fc-full* :complex-doubles *fc-full*)
  "Canonical CTYPE for COMPLEX.")

(defparameter *number-ctype*
  (ctype-union *real-ctype* *complex-ctype*)
  "Canonical CTYPE for NUMBER.")

(defparameter *character-ctype*
  (%ctype :characters *char-full*)
  "Canonical CTYPE for CHARACTER.")

(defparameter *standard-char-ctype*
  (%ctype :characters (list (cons 10 10) (cons 32 126)))
  "Canonical CTYPE for STANDARD-CHAR.")

(defparameter *array-ctype*
  (%ctype :arrays (list (%make-array-slice *upgraded-etag-list* t t '* '())))
  "Canonical CTYPE for ARRAY.")

(defparameter *simple-array-ctype*
  (%ctype :arrays (list (%make-array-slice *upgraded-etag-list* t nil '* '())))
  "Canonical CTYPE for SIMPLE-ARRAY.")

(defparameter *vector-ctype*
  (%ctype :arrays (list (%make-array-slice *upgraded-etag-list* t t '(*) '())))
  "Canonical CTYPE for VECTOR.")

(defparameter *simple-vector-ctype*
  (%ctype :arrays (list (%make-array-slice '(t) t nil '(*) '())))
  "Canonical CTYPE for SIMPLE-VECTOR.")

(defparameter *simple-string-ctype*
  (%ctype :arrays (list (%make-array-slice '(character) t nil '(*) '())))
  "Canonical CTYPE for SIMPLE-STRING.")

(defparameter *string-ctype*
  (%ctype :arrays (list (%make-array-slice '(character) t t '(*) '())))
  "Canonical CTYPE for STRING.")

(defparameter *bit-vector-ctype*
  (%ctype :arrays (list (%make-array-slice '(bit) t t '(*) '())))
  "Canonical CTYPE for BIT-VECTOR.")

(defparameter *simple-bit-vector-ctype*
  (%ctype :arrays (list (%make-array-slice '(bit) t nil '(*) '())))
  "Canonical CTYPE for SIMPLE-BIT-VECTOR.")

(defparameter *sequence-ctype*
  (ctype-union *list-ctype* *vector-ctype*)
  "Canonical CTYPE for SEQUENCE.")

(defparameter *function-ctype*
  (%ctype :functions *fc-full*
          :classes (list (cons (list 'standard-object 'function) '())))
  "Canonical CTYPE for FUNCTION and COMPILED-FUNCTION.")

(defun %exact-pair (ct)
  (values ct ct t))

(defun %builtin-atomic-ctype (name)
  "Return the precomputed CTYPE for built-in atomic type symbol NAME, or NIL."
  (case name
    ((t) *ctype-top*)
    ((nil extended-char) *ctype-empty*)
    ((null) *null-ctype*)
    ((keyword) *keyword-ctype*)
    ((symbol) *symbol-ctype*)
    ((boolean) *boolean-ctype*)
    ((cons) *cons-ctype*)
    ((list) *list-ctype*)
    ((atom) *atom-ctype*)
    ((integer) *integer-ctype*)
    ((fixnum) *fixnum-ctype*)
    ((bignum) *bignum-ctype*)
    ((bit) *bit-ctype*)
    ((ratio) *ratio-ctype*)
    ((rational) *rational-ctype*)
    ((single-float short-float) *single-float-ctype*)
    ((double-float long-float) *double-float-ctype*)
    ((float) *float-ctype*)
    ((real) *real-ctype*)
    ((complex) *complex-ctype*)
    ((number) *number-ctype*)
    ((character base-char) *character-ctype*)
    ((standard-char) *standard-char-ctype*)
    ((array) *array-ctype*)
    ((simple-array) *simple-array-ctype*)
    ((vector) *vector-ctype*)
    ((simple-vector) *simple-vector-ctype*)
    ((string base-string) *string-ctype*)
    ((simple-string simple-base-string) *simple-string-ctype*)
    ((bit-vector) *bit-vector-ctype*)
    ((simple-bit-vector) *simple-bit-vector-ctype*)
    ((sequence) *sequence-ctype*)
    ((function compiled-function) *function-ctype*)
    (otherwise nil)))

;;;; Upgraded complex part types

(defun complex-part-representations (type-specifier &optional environment)
  "Validate that TYPE-SPECIFIER is a subtype of REAL and return
(values has-rational-p has-single-float-p has-double-float-p)."
  (multiple-value-bind (lower upper)
      (parse-type type-specifier environment)
    (declare (ignore lower))
    (unless (ctype-subtype-p upper *real-ctype*)
      (error "COMPLEX part type ~S is not a subtype of REAL." type-specifier))
    (values (not (ctype-empty-p (ctype-intersection upper *rational-ctype*)))
            (not (ctype-empty-p (ctype-intersection upper *single-float-ctype*)))
            (not (ctype-empty-p (ctype-intersection upper *double-float-ctype*))))))

(defun target-upgraded-complex-part-type (type-specifier &optional environment)
  "Return the upgraded complex part type for TYPE-SPECIFIER in Miser."
  (multiple-value-bind (has-rat has-sfl has-dfl)
      (complex-part-representations type-specifier environment)
    (cond ((and has-rat has-sfl has-dfl) 'real)
          ((and (not has-rat) has-sfl has-dfl) 'float)
          ((and has-rat (not has-sfl) (not has-dfl)) 'rational)
          ((and (not has-rat) has-sfl (not has-dfl)) 'single-float)
          ((and (not has-rat) (not has-sfl) has-dfl) 'double-float)
          ((and has-rat has-sfl (not has-dfl)) '(or rational single-float))
          ((and has-rat (not has-sfl) has-dfl) '(or rational double-float))
          (t 'nil))))

(defun %parse-complex-spec (part-spec environment)
  (cond ((eq part-spec '*) *complex-ctype*)
        (t
         (multiple-value-bind (has-rat has-sfl has-dfl)
             (complex-part-representations part-spec environment)
           (cond ((not (or has-rat has-sfl has-dfl)) *ctype-empty*)
                 (t
                  (%ctype :complex-rationals (cond (has-rat *fc-full*) (t *fc-empty*))
                          :complex-singles (cond (has-sfl *fc-full*) (t *fc-empty*))
                          :complex-doubles (cond (has-dfl *fc-full*) (t *fc-empty*)))))))))

(defun %class-ctype (spec)
  (let ((clause (%normalize-class-clause (list (normalize-class-specifier spec)) '())))
    (cond (clause (%ctype :classes (list clause)))
          (t *ctype-empty*))))

(defun parse-type (type-specifier &optional environment)
  "Parse TYPE-SPECIFIER into canonical lower and upper bounds.
Return (values lower-ctype upper-ctype exact-p)."
  (when (symbolp type-specifier)
    (let ((fast (%builtin-atomic-ctype type-specifier)))
      (when fast
        (return-from parse-type (%exact-pair fast)))))
  (let ((expanded (type-expand type-specifier environment)))
    (cond ((symbolp expanded)
           (%parse-atomic-type expanded environment))
          ((consp expanded)
           (%parse-compound-type expanded environment))
          ((class-specifier-p expanded environment)
           (let ((norm (normalize-class-specifier expanded environment)))
             (cond ((and (symbolp norm) (not (eq norm expanded)))
                    (parse-type norm environment))
                   (t
                    (%exact-pair (%class-ctype expanded))))))
          (t
           (error "Invalid type specifier: ~S" type-specifier)))))

(defvar *unknown-types-uncertain-p* nil
  "True if an unknown type specifier parses as an uncertain type, as SATISFIES
does, rather than signaling an error. SUBTYPEP binds it, so that it answers
NIL, NIL for a type that is not defined yet, as a macro may ask about a type
that a later form of its file defines.")

(defun %uncertain-pair ()
  (values *ctype-empty* *ctype-top* nil))

(defun %parse-atomic-type (name environment)
  (let ((fast (%builtin-atomic-ctype name)))
    (cond (fast (%exact-pair fast))
          ((class-specifier-p name environment)
           (%exact-pair (%class-ctype name)))
          (*unknown-types-uncertain-p* (%uncertain-pair))
          (t
           (error "Unknown type specifier: ~S" name)))))

(defun %opt-arg (args index default)
  (let ((cursor args)
        (i 0))
    (loop
      (cond ((null cursor) (return default))
            ((= i index) (return (car cursor)))
            (t (setq cursor (cdr cursor))
               (setq i (1+ i)))))))

(defun %check-max-args (spec max-args)
  (unless (and (%proper-list-p (cdr spec))
               (<= (%length (cdr spec)) max-args))
    (error "Invalid compound type specifier: ~S" spec)))

(defun %eql-list-p (a b)
  (loop
    (cond ((and (null a) (null b)) (return t))
          ((or (atom a) (atom b)) (return (eql a b)))
          ((not (eql (car a) (car b))) (return nil))
          (t (setq a (cdr a))
             (setq b (cdr b))))))

(defun spec-equal-p (a b)
  "Return T if type specifiers A and B are structurally identical with EQL literals."
  (cond ((eql a b) t)
        ((and (consp a) (consp b))
         (cond ((or (eq (car a) 'eql) (eq (car a) 'member))
                (and (eq (car a) (car b))
                     (%eql-list-p (cdr a) (cdr b))))
               (t
                (and (spec-equal-p (car a) (car b))
                     (spec-equal-p (cdr a) (cdr b))))))
        (t nil)))

(defun %not-form-target (spec environment)
  "If SPEC expands to (NOT X), return (values X T); otherwise (values NIL NIL)."
  (let ((exp (type-expand spec environment)))
    (cond ((and (consp exp) (eq (car exp) 'not) (consp (cdr exp)) (null (cddr exp)))
           (values (cadr exp) t))
          (t
           (values nil nil)))))

(defun %same-type-spec-p (a b environment)
  (or (spec-equal-p a b)
      (spec-equal-p (type-expand a environment)
                    (type-expand b environment))))

(defun %find-complement-target (args environment)
  "If ARGS contains both (NOT X) and X (before or after expansion), return (values X T)."
  (dolist (sub args (values nil nil))
    (multiple-value-bind (target not-p)
        (%not-form-target sub environment)
      (when not-p
        (dolist (other args)
          (when (%same-type-spec-p target other environment)
            (return-from %find-complement-target (values target t))))))))

(defun %complement-member-p (sub target environment)
  (or (%same-type-spec-p sub target environment)
      (multiple-value-bind (neg-target not-p)
          (%not-form-target sub environment)
        (and not-p (%same-type-spec-p neg-target target environment)))))

(defun %parse-compound-type (spec environment)
  (unless (%proper-list-p spec)
    (error "Malformed compound type specifier: ~S" spec))
  (let ((head (car spec))
        (args (cdr spec)))
    (case head
      ((integer rational real float single-float double-float)
       (%check-max-args spec 2)
       (%exact-pair (%parse-range head (%opt-arg args 0 '*) (%opt-arg args 1 '*))))
      ((complex)
       (%check-max-args spec 1)
       (%exact-pair (%parse-complex-spec (%opt-arg args 0 '*) environment)))
      ((cons)
       (%check-max-args spec 2)
       (let ((car-spec (%opt-arg args 0 '*))
             (cdr-spec (%opt-arg args 1 '*)))
         (multiple-value-bind (car-lo car-hi car-ex)
             (cond ((eq car-spec '*) (%exact-pair *ctype-top*))
                   (t (parse-type car-spec environment)))
           (multiple-value-bind (cdr-lo cdr-hi cdr-ex)
               (cond ((eq cdr-spec '*) (%exact-pair *ctype-top*))
                     (t (parse-type cdr-spec environment)))
             (let ((lo-rect (%make-cons-rect car-lo cdr-lo))
                   (hi-rect (%make-cons-rect car-hi cdr-hi)))
               (values (cond (lo-rect (%ctype :conses (list lo-rect))) (t *ctype-empty*))
                       (cond (hi-rect (%ctype :conses (list hi-rect))) (t *ctype-empty*))
                       (or (null hi-rect) (and car-ex cdr-ex))))))))
      ((array)
       (%check-max-args spec 2)
       (%exact-pair (%parse-array-spec nil
                                       (%opt-arg args 0 '*)
                                       (%opt-arg args 1 '*)
                                       environment
                                       'array)))
      ((simple-array)
       (%check-max-args spec 2)
       (%exact-pair (%parse-array-spec t
                                       (%opt-arg args 0 '*)
                                       (%opt-arg args 1 '*)
                                       environment
                                       'simple-array)))
      ((eql)
       (unless (and (consp args) (null (cdr args)))
         (error "Invalid EQL type specifier: ~S" spec))
       (%eql-pair (car args)))
      ((member)
       (let ((lo *ctype-empty*)
             (hi *ctype-empty*)
             (exact t))
         (dolist (item args (values lo hi exact))
           (multiple-value-bind (item-lo item-hi item-ex)
               (%eql-pair item)
             (setq lo (ctype-union lo item-lo))
             (setq hi (ctype-union hi item-hi))
             (unless item-ex (setq exact nil))))))
      ((not)
       (unless (and (consp args) (null (cdr args)))
         (error "Invalid NOT type specifier: ~S" spec))
       (multiple-value-bind (sub-lo sub-hi sub-ex)
           (parse-type (car args) environment)
         (values (ctype-negate sub-hi)
                 (ctype-negate sub-lo)
                 sub-ex)))
      ((and or)
       (multiple-value-bind (comp comp-p)
           (%find-complement-target args environment)
         (let* ((andp (eq head 'and))
                (combine (cond (andp 'ctype-intersection) (t 'ctype-union)))
                ;; X and (NOT X) make an AND empty and an OR everything.
                (skip-comp (and comp-p (nth-value 2 (parse-type comp environment))))
                (lo (cond ((eq andp (not skip-comp)) *ctype-top*) (t *ctype-empty*)))
                (hi lo)
                (exact t))
           (dolist (sub args)
             (unless (and skip-comp (%complement-member-p sub comp environment))
               (multiple-value-bind (sub-lo sub-hi sub-ex)
                   (parse-type sub environment)
                 (unless skip-comp
                   (setq lo (funcall combine lo sub-lo))
                   (setq hi (funcall combine hi sub-hi)))
                 (unless sub-ex (setq exact nil)))))
           (values lo hi (or exact (cond (andp (ctype-empty-p hi)) (t (ctype-top-p lo))))))))
      ((satisfies)
       (unless (and (consp args) (null (cdr args)) (symbolp (car args)))
         (error "Invalid SATISFIES type specifier: ~S" spec))
       (values *ctype-empty* *ctype-top* nil))
      ((function)
       (%check-max-args spec 2)
       (let ((arg-spec (%opt-arg args 0 '*))
             (val-spec (%opt-arg args 1 '*))
             (fn-ct *function-ctype*))
         (cond ((and (eq arg-spec '*) (eq val-spec '*))
                (%exact-pair fn-ct))
               (t
                (values *ctype-empty* fn-ct nil)))))
      ((values)
       (error "VALUES type specifier ~S is not valid in this context." spec))
      (otherwise
       (cond (*unknown-types-uncertain-p* (%uncertain-pair))
             (t (error "Unknown compound type specifier: ~S" spec)))))))

;;;; Type recognition

(defun type-name-p (object &optional environment)
  "True if OBJECT is a symbol naming a type in ENVIRONMENT, including names
like MOD and EQL that need arguments. Never calls a DEFTYPE expander."
  (and (symbolp object)
       (or (%builtin-atomic-ctype object)
           (type-expander object)
           (member object '(and or not eql member satisfies values))
           (class-specifier-p object environment))
       t))

(defun type-specifier-p (object &optional environment)
  "True if OBJECT is a type specifier for TYPEP in ENVIRONMENT. This excludes
compound FUNCTION and VALUES specifiers. Errors during DEFTYPE expansion,
including errors in the arguments to a derived type, propagate."
  (valid-type-specifier-p object environment nil))

(defun valid-type-specifier-p (object &optional environment (allow-function t))
  "True if OBJECT is a recognized type specifier. A compound FUNCTION type
can describe an array element, for instance, but TYPEP cannot test it."
  (when (and (consp object) (not (%proper-list-p object)))
    (return-from valid-type-specifier-p nil))
  (multiple-value-bind (type expanded-p) (type-expand-1 object environment)
    (cond (expanded-p (valid-type-specifier-p type environment allow-function))
          ((consp type) (%valid-compound-spec-p type environment allow-function))
          ((%builtin-atomic-ctype type) t)
          (t (class-specifier-p type environment)))))

(defun %valid-compound-spec-p (spec environment allow-function)
  (let ((head (car spec))
        (args (cdr spec)))
    (case head
      ((integer rational single-float double-float float real)
       (and (<= (%length args) 2)
            (%valid-bound-p (%opt-arg args 0 '*) head)
            (%valid-bound-p (%opt-arg args 1 '*) head)))
      ((complex)
       (and (<= (%length args) 1)
            (let ((part (%opt-arg args 0 '*)))
              (or (eq part '*)
                  (and (valid-type-specifier-p part environment)
                       (multiple-value-bind (lo hi)
                           (parse-type part environment)
                         (declare (ignore lo))
                         (ctype-subtype-p hi *real-ctype*)))))))
      ((cons)
       (and (<= (%length args) 2)
            (let ((a (%opt-arg args 0 '*))
                  (b (%opt-arg args 1 '*)))
              (and (or (eq a '*) (valid-type-specifier-p a environment allow-function))
                   (or (eq b '*) (valid-type-specifier-p b environment allow-function))))))
      ((array simple-array)
       (and (<= (%length args) 2)
            (let ((et (%opt-arg args 0 '*))
                  (dims (%opt-arg args 1 '*)))
              (and (or (eq et '*) (valid-type-specifier-p et environment))
                   (%valid-dims-p dims)))))
      ((eql)
       (and (consp args) (null (cdr args))))
      ((member) t)
      ((not)
       (and (consp args)
            (null (cdr args))
            (valid-type-specifier-p (car args) environment allow-function)))
      ((and or)
       (dolist (sub args t)
         (unless (valid-type-specifier-p sub environment allow-function)
           (return nil))))
      ((satisfies)
       (and (consp args) (null (cdr args)) (car args) (symbolp (car args))))
      ((function)
       (and allow-function (<= (%length args) 2)))
      (otherwise nil))))

(defun %valid-bound-p (bound name)
  (or (eq bound '*)
      (and (consp bound) (null (cdr bound)) (%bound-p (car bound) name))
      (%bound-p bound name)))

(defun %valid-dims-p (dims)
  (or (eq dims '*)
      (and (integerp dims) (>= dims 0))
      (and (%proper-list-p dims)
           (let ((ok t))
             (dolist (d dims ok)
               (unless (or (eq d '*) (and (integerp d) (>= d 0)))
                 (setq ok nil)))))))
