;;;; sbcl --script tests/bench/particles-sbcl.lisp
;;;; Match the varying single pass in particles.c, including the warm-up.
#+arm64 (require :sb-simd)

(defpackage #:miser-bench/particles-sbcl
  (:use #:cl)
  #+arm64 (:local-nicknames (#:neon #:sb-simd-neon)))
(in-package #:miser-bench/particles-sbcl)

(deftype column () '(simple-array single-float (*)))

(defun scalar (x vx)
  (declare (type column x vx) (optimize (speed 3) (safety 0) (debug 0)))
  (dotimes (i (length x))
    (incf (aref x i) (* 0.5 (aref vx i)))))

#+arm64
(defun simd (x vx)
  (declare (type column x vx) (optimize (speed 3) (safety 0) (debug 0)))
  (let ((half (neon:f32.4-broadcast 0.5)))
    (flet ((update (i)
             (declare (type fixnum i))
             (setf (neon:f32.4-aref x i)
                   (neon:f32.4+ (neon:f32.4-aref x i)
                                (neon:f32.4* half (neon:f32.4-aref vx i))))))
      (declare (inline update))
      (loop for i of-type fixnum from 0 below (length x) by 16
            do (update i) (update (+ i 4)) (update (+ i 8)) (update (+ i 12))))))

#+arm64
(declaim (inline simd-range))

#+arm64
(defun simd-range (x vx start end)
  ;; SBCL 2.6.11 retains an index check at each public SIMD access.
  ;; For a second comparison use its internal NEON operations, after
  ;; checking the equal column lengths and complete blocks in BENCHMARK.
  (declare (type column x vx) (type fixnum start end) (optimize (speed 3) (safety 0) (debug 0)))
  (let ((half (neon:f32.4-broadcast 0.5)))
    (flet ((update (i)
             (declare (type fixnum i))
             (neon::%f32.4-store
              (neon:f32.4+ (neon::%f32.4-load x i 0)
                           (neon:f32.4* half (neon::%f32.4-load vx i 0)))
              x i 0)))
      (declare (inline update))
      (loop for i of-type fixnum from start below end by 16
            do (update i) (update (+ i 4)) (update (+ i 8)) (update (+ i 12))))))

#+arm64
(defun simd-direct (x vx)
  (declare (type column x vx) (optimize (speed 3) (safety 0) (debug 0)))
  (simd-range x vx 0 (length x)))

#+arm64
(defun simd-wrapped (x vx start)
  (declare (type column x vx) (type fixnum start)
           (optimize (speed 3) (safety 0) (debug 0)))
  (simd-range x vx start (length x))
  (unless (zerop start) (simd-range x vx 0 start)))

(defun now ()
  (multiple-value-bind (seconds ns) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* seconds 1000000000) ns)))

(defun benchmark ()
  (let* ((n 131072) (warmup 32) (passes 1024)
         (x (make-array n :element-type 'single-float))
         (vx (make-array n :element-type 'single-float))
         (wind (make-array n :element-type 'single-float))
         (sources (make-array (+ passes warmup)))
         (expected nil))
    (assert (and (= (length x) (length vx) (length wind)) (zerop (mod n 16)) (zerop (mod 14336 16))))
    (dotimes (i n)
      (setf (aref vx i) (/ (- (mod (* 48271 i) 65521) 32760) 4093.0)
            (aref wind i) (+ (aref vx i) 0.375)))
    (dotimes (r (length sources))
      (setf (aref sources r) (if (evenp (floor r warmup)) vx wind)))
    (dolist (kernel '(scalar #+arm64 simd #+arm64 simd-direct #+arm64 simd-wrapped))
      (dotimes (i n)
        (setf (aref x i) (/ (- (mod (* 37 i) 65521) 32760) 127.0)))
      (let ((update (symbol-function kernel)))
        (flet ((pass (r)
                 (if (eq kernel 'simd-wrapped)
                     (funcall update x (aref sources r) (mod (* r -14336) n))
                     (funcall update x (aref sources r)))))
          (dotimes (r warmup) (pass r))
          (let ((start (now)))
            (loop for r from warmup below (+ passes warmup) do (pass r))
            (format t "SBCL ~A ~,5F ns/record~%" kernel (/ (- (now) start) 1d0 n passes)))))
      (if expected (assert (equalp x expected)) (setf expected (copy-seq x))))
    (format t "Varying checksum ~,6F~%" (loop for p across x sum (float p 1d0) of-type double-float))))

(benchmark)
