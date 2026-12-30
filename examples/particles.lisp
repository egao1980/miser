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

(require "miser-thread")

(defun parallel-passes (a sources passes warmup)
  ;; One shared count. Neither slice can start the next pass before
  ;; both finish this one. A failing worker releases its peer.
  (let* ((n (length a))
         (half (floor n 2))
         (gate (list 0)))
    (labels ((run (lo hi)
               (let ((start nil) (finished nil))
                 (unwind-protect
                      (progn
                        (dotimes (r (+ passes warmup))
                          (when (= r warmup) (setf start (get-internal-real-time)))
                          (value-axpy! a '(pos x) 0.5 (aref sources r) :start lo :end hi)
                          (miser-thread:atomic-incf (car gate))
                          (loop for count = (miser-thread:compare-and-swap (car gate) nil nil)
                                until (>= count (* 2 (1+ r)))
                                when (minusp count) do (error "Peer failed.")))
                        (setf finished t)
                        (- (get-internal-real-time) start))
                   (unless finished (miser-thread:atomic-decf (car gate) (1+ (* 2 (length sources)))))))))
      (let ((worker (miser-thread:make-thread (lambda () (run half n))))
            (ticks nil))
        (unwind-protect (setf ticks (run 0 half))
          (let ((peer (miser-thread:join-thread worker)))
            (when ticks
              (format t "Parallel  ~,5F ns/record~%"
                      (/ (* 1d9 (max ticks peer)) internal-time-units-per-second n passes)))))))))

(defun sliding-window (a sources initial passes steps)
  ;; Move the active range by one particle each pass, exercising all
  ;; four float offsets within a 16-byte vector.
  (let* ((x (miser-ext:value-slice a '(pos x)))
         (width (- (length a) 3))
         (r 0))
    (replace x initial)
    (measure "Sliding single" (* width steps) (truncate passes steps)
             (lambda ()
               (dotimes (i steps)
                 (let ((lo (mod r 4)))
                   (value-axpy! a '(pos x) 0.5 (aref sources r)
                                :start lo :end (+ lo width)))
                 (incf r))))
    (format t "Sliding checksum ~,6F~%"
            (loop for p across x sum (float p 1d0) of-type double-float))))

(defun varying-passes (n passes warmup)
  ;; X and Y store samples of horizontal velocity under two wind conditions.
  (let* ((a (make-value-array 'particle n :layout ':soa))
         (x (miser-ext:value-slice a '(pos x)))
         (vx (miser-ext:value-slice a '(vel x)))
         (wind (miser-ext:value-slice a '(vel y)))
         (initial (copy-seq x))
         (sources (make-array (+ passes warmup) :initial-element '(vel x))))
    (fill vx 2.0)
    (parallel-passes a sources passes warmup)
    (assert (every (lambda (p) (= p (+ passes warmup))) x))
    (dotimes (i n)
      (setf (aref initial i) (/ (- (mod (* 37 i) 65521) 32760) 127.0)
            (aref vx i) (/ (- (mod (* 48271 i) 65521) 32760) 4093.0)
            (aref wind i) (+ (aref vx i) 0.375)))
    (dotimes (i (length sources))
      (when (oddp (floor i warmup)) (setf (aref sources i) '(vel y))))
    (replace x initial)
    (let ((r 0))
      (measure "Varying single" (* n warmup) (truncate passes warmup)
               (lambda ()
                 (dotimes (i warmup)
                   (value-axpy! a '(pos x) 0.5 (aref sources r))
                   (incf r)))))
    (let ((expected (copy-seq x)) (r 0)
          (columns (make-array (length sources))))
      ;; Resolve the two field paths once. Like the C harness, select
      ;; the source by indexing an array of columns on each pass.
      (dotimes (i (length sources))
        (setf (aref columns i) (if (evenp (floor i warmup)) vx wind)))
      (replace x initial)
      (measure "Varying columns" (* n warmup) (truncate passes warmup)
               (lambda ()
                 (dotimes (i warmup)
                   (miser-ext:single-float-axpy! x 0.5 (aref columns r))
                   (incf r))))
      (assert (equalp x expected))
      ;; Revisit the last 112 KiB of the two active columns first.
      ;; Every pass still updates every particle exactly once.
      (setf r 0)
      (replace x initial)
      (measure "Varying wrapped" (* n warmup) (truncate passes warmup)
               (lambda ()
                 (dotimes (i warmup)
                   (miser-ext:single-float-axpy! x 0.5 (aref columns r)
                                                 :start (mod (* r -14336) n))
                   (incf r))))
      (assert (equalp x expected))
      (setf r 0)
      (replace x initial)
      (measure "Varying batch" (* n warmup) (truncate passes warmup)
               (lambda ()
                 (value-axpy! a '(pos x) 0.5 (aref sources r) :steps warmup)
                 (incf r warmup)))
      (assert (equalp x expected))
      (replace x initial)
      (parallel-passes a sources passes warmup)
      (assert (equalp x expected))
      (format t "Varying checksum ~,6F~%" (loop for p across x sum (float p 1d0) of-type double-float))
      (sliding-window a sources initial passes warmup))))

(varying-passes 131072 1024 32)
