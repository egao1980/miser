;;;; build/miser examples/particles.lisp
(defpackage #:miser-internal/examples/particles
  (:use #:cl)
  (:import-from #:miser-ext #:defvalue #:make-value-array #:value-field #:value-axpy!))
(in-package #:miser-internal/examples/particles)

(defvalue vec3 (x single-float) (y single-float) (z single-float))
(defvalue particle (pos vec3) (vel vec3) (mass single-float) (id (unsigned-byte 32)))

(defstruct body x vx mass)

(defun measure (label n rounds kernel)
  (funcall kernel)
  (let* ((bytes (miser-ext:get-bytes-consed))
         (start (get-internal-real-time))
         (result nil))
    (dotimes (r rounds)
      (setf result (funcall kernel)))
    (let* ((ticks (- (get-internal-real-time) start))
           (allocated (- (miser-ext:get-bytes-consed) bytes)))
      (format t "~A  ~,5F ns/record  ~D bytes~%" label
              (/ (* 1d9 ticks) internal-time-units-per-second rounds n) allocated))
    result))

(defun packed-run (layout n rounds)
  (let ((a (make-value-array 'particle n :layout layout)))
    (dotimes (i n)
      (setf (value-field particle a i vel x) 2.0
            (value-field particle a i mass) 1.0))
    (measure layout n rounds (lambda () (value-axpy! a '(pos x) 0.5 '(vel x))))
    (assert (= (1+ rounds) (value-field particle a (1- n) pos x)))
    (assert (= n (measure "mass" n rounds
                          (lambda ()
                            (loop for i below n sum (value-field particle a i mass)
                                  of-type single-float)))))
    (assert (= n (measure "VM mass" n rounds
                          (lambda () (miser-ext:value-sum a '(mass))))))
    (loop for i below n sum (value-field particle a i pos x) of-type single-float)))

(defun vectors (n rounds)
  (let ((x (make-array n :element-type 'single-float :initial-element 0.0))
        (vx (make-array n :element-type 'single-float :initial-element 2.0))
        (mass (make-array n :element-type 'single-float :initial-element 1.0)))
    (measure "vectors" n rounds
             (lambda ()
               (dotimes (i n) (incf (aref x i) (* 0.5 (aref vx i))))))
    (assert (= n (measure "mass" n rounds
                          (lambda () (loop for v across mass sum v of-type single-float)))))
    (loop for v across x sum v of-type single-float)))

(defun structures (n rounds)
  (let ((a (make-array n)))
    (dotimes (i n)
      (setf (aref a i) (make-body :x 0.0 :vx 2.0 :mass 1.0)))
    (measure "defstruct" n rounds
             (lambda ()
               (loop for b across a do (incf (body-x b) (* 0.5 (body-vx b))))))
    (assert (= n (measure "mass" n rounds
                          (lambda () (loop for b across a sum (body-mass b)
                                           of-type single-float)))))
    (loop for b across a sum (body-x b) of-type single-float)))

(defun benchmark (n rounds)
  (format t "~D particles, ~D measured passes after warm-up~%" n rounds)
  (assert (= (* n (1+ rounds)) (packed-run ':aos n rounds)
             (packed-run ':soa n rounds) (vectors n rounds) (structures n rounds)))
  (format t "x checksum ~D, mass checksum ~D~%" (* n (1+ rounds)) n))

(benchmark 4096 128)
(benchmark 131072 32)

(defun step-comparison (n passes steps)
  ;; Both runs start with zero positions and one warm-up batch.
  (let* ((a (make-value-array 'particle n :layout ':soa))
         (rounds (truncate passes steps))
         (expected (+ passes steps)))
    (fill (miser-ext:value-slice a '(vel x)) 2.0)
    (measure "SoA single" (* n steps) rounds
             (lambda ()
               (dotimes (i steps)
                 (value-axpy! a '(pos x) 0.5 '(vel x)))))
    (assert (every (lambda (x) (= x expected)) (miser-ext:value-slice a '(pos x))))
    (fill (miser-ext:value-slice a '(pos x)) 0.0)
    (measure "SoA batch" (* n steps) rounds
             (lambda () (value-axpy! a '(pos x) 0.5 '(vel x) :steps steps)))
    (assert (every (lambda (x) (= x expected)) (miser-ext:value-slice a '(pos x))))
    (format t "~D passes in groups of ~D, checksum ~D~%" passes steps (* n expected))))

(step-comparison 131072 1024 32)
