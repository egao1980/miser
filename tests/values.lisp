;;;; Run with build/miser tests/values.lisp.

(defpackage #:miser-internal/tests/values
  (:use #:cl)
  (:import-from #:miser-ext #:defvalue #:make-value-array #:value-ref
                #:value-field #:value-slice #:value-axpy!))
(in-package #:miser-internal/tests/values)

(defvalue vec3 (x single-float) (y single-float) (z single-float))
(defvalue particle (pos vec3) (vel vec3) (mass single-float) (id (unsigned-byte 32)))

(defmacro fails (form)
  `(assert (handler-case (progn ,form nil) (error () t))))

(fails (macroexpand-1 '(defvalue bad (a single-float extra))))

(fails (macroexpand-1 '(defvalue bad (a string))))
(fails (macroexpand-1 '(defvalue bad (a single-float) (a single-float))))
(fails (make-value-array 'particle 3 :layout ':other))
(assert (not (fboundp '(setf vec3-x))))

(defun exercise (layout n)
  (let ((a (make-value-array 'particle n :layout layout)))
    (multiple-value-bind (v offset stride) (value-slice a '(mass))
      (assert (= (length v) (* n stride)))
      (ecase layout
        (:aos (assert (and (= stride 8) (= offset 6)
                           (typep v '(simple-array (unsigned-byte 32) (*))))))
        (:soa (assert (and (= stride 1) (zerop offset)
                           (typep v '(simple-array single-float (*))))))))
    (fails (value-field particle a -1 pos x))
    (fails (setf (value-field particle a n id) 1))
    (fails (value-axpy! a '(mass) 1.0 '(id)))
    (dotimes (i n)
      (setf (value-ref particle a i)
            (make-particle (make-vec3 1.0 -0.0 3.0)
                           (make-vec3 (float i 1.0) 4.0 5.0) 6.0 #xffffffff)))
    (value-axpy! a '(pos x) 0.5 '(vel x))
    (value-axpy! a '(mass) 2.0 '(mass))
    (dotimes (i n)
      (let ((p (value-ref particle a i)))
        (assert (= (vec3-x (particle-pos p)) (+ 1.0 (* 0.5 i))))
        (assert (minusp (float-sign (vec3-y (particle-pos p)))))
        (assert (= (particle-mass p) 18.0))
        (assert (= (particle-id p) #xffffffff))
        (setf (value-field particle a i mass) 9.0)
        (assert (= (value-field particle a i mass) 9.0))
        (assert (= (particle-mass p) 18.0))))
    (when (plusp n)
      (fails (setf (value-field particle a 0 mass) 1))
      (fails (setf (value-field particle a 0 id) -1))
      (fails (value-field vec3 a 0 x))
      (let ((j 0))
        (incf (value-field particle a (prog1 j (incf j)) mass))
        (assert (= j 1))
        (assert (= (value-field particle a 0 mass) 10.0))))))

(defun check-reduction (layout)
  (let ((a (make-value-array 'particle 4101 :layout layout)))
    (fails (value-field particle a 1/8 pos x))
    (fails (miser-ext:value-sum a '(id)))
    (setf (value-field particle a 4095 mass) 16777216.0
          (value-field particle a 4096 mass) 1.0
          (value-field particle a 4097 mass) -16777216.0
          (value-field particle a 4100 mass) 3.0)
    (assert (= 3.0 (miser-ext:value-sum a '(mass))))
    ;; Arithmetic after the first exceptional lane must not be committed.
    (dotimes (i 130)
      (setf (value-field particle a i pos x) 1.0
            (value-field particle a i vel x) 2.0))
    (setf (value-field particle a 67 vel x) most-positive-single-float)
    (assert (handler-case (progn (value-axpy! a '(pos x) 2.0 '(vel x)) nil)
              (floating-point-overflow () t)))
    (assert (= 5.0 (value-field particle a 66 pos x)))
    (assert (= 1.0 (value-field particle a 67 pos x)
               (value-field particle a 68 pos x)))
    (setf (value-field particle a 0 mass) most-positive-single-float
          (value-field particle a 1 mass) most-positive-single-float)
    (assert (handler-case (progn (miser-ext:value-sum a '(mass)) nil)
              (floating-point-overflow () t)))))

(dolist (layout '(:aos :soa))
  (dolist (n '(0 1 7 16 257 4099))
    (exercise layout n))
  (check-reduction layout))
(write-line "Packed value tests passed.")
