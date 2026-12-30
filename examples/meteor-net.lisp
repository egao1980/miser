;;;; Meteor Net. Run with build/miser examples/meteor-net.lisp.
(defpackage #:miser-internal/examples/meteor-net
  (:use #:cl)
  (:import-from #:miser-ext #:defvalue #:make-value-array #:value-axpy! #:value-field))
(in-package #:miser-internal/examples/meteor-net)

(defvalue meteor (x single-float) (y single-float)
  (vx single-float) (vy single-float))

(defun spawn-wave (n layout)
  (let ((wave (make-value-array 'meteor n :layout layout)))
    (dotimes (i n wave)
      (setf (aref wave i)
            (make-meteor (float (mod (* 53 i) 256) 1.0)
                         (float (- (mod (* 71 i) 128)) 1.0)
                         (* 8.0 (- (mod (* 7 i) 11) 5))
                         (* 8.0 (+ 4 (mod i 9))))))))

(defun advance (wave net)
  ;; One tick at 64 Hz. Catch meteors crossing y = 0 and recycle
  ;; them 128 units above the net, preserving their overshoot.
  (value-axpy! wave '(x) (/ 1.0 64) '(vx))
  (value-axpy! wave '(y) (/ 1.0 64) '(vy))
  (let ((caught 0) (missed 0))
    (dotimes (i (length wave))
      (let ((x (value-field meteor wave i x)))
        (cond ((minusp x) (incf (value-field meteor wave i x) 256.0))
              ((>= x 256.0) (decf (value-field meteor wave i x) 256.0))))
      (when (>= (value-field meteor wave i y) 0.0)
        (if (<= (abs (- (value-field meteor wave i x) net)) 16.0)
            (incf caught)
            (incf missed))
        (decf (value-field meteor wave i y) 128.0)))
    (values caught missed)))

(defun replay (layout)
  (let ((wave (spawn-wave 1024 layout))
        (net 128.0) (score 0) (misses 0))
    ;; Recorded input sweeps the net back and forth between x = 32 and 224.
    (dotimes (tick 384)
      (incf net (if (evenp (floor (+ tick 48) 96)) 2.0 -2.0))
      (multiple-value-bind (hits lost) (advance wave net)
        (incf score hits)
        (incf misses lost))
      (when (zerop (mod (1+ tick) 64))
        (format t "~A tick ~D  caught ~D  missed ~D~%" layout (1+ tick) score misses)))
    (assert (and (= score 396) (= misses 2674)
                 (= (value-field meteor wave 0 x) 16.0)
                 (= (value-field meteor wave 0 y) -64.0)))))

(replay ':aos)
(replay ':soa)
