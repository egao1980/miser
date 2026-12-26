(defpackage #:miser-internal/tools/benchmark
  (:use #:cl)
  (:documentation
   "Small original workloads for comparing Miser and the host Lisp.

Load this file in the release REPL, or run sbcl --script tools/benchmark.lisp.
Each workload is warmed once, then timed without reading or compilation.
Times are microseconds; the work counts are identical on both Lisps."))

(in-package #:miser-internal/tools/benchmark)

(defun %fixnums (count)
  (let ((sum 0))
    (dotimes (i count sum)
      (incf sum i))))

(defun %fib (n)
  (cond ((< n 2) n)
        (t (+ (%fib (- n 1)) (%fib (- n 2))))))

(defun %tak (x y z)
  (cond ((<= x y) z)
        (t (%tak (%tak (- x 1) y z)
                 (%tak (- y 1) z x)
                 (%tak (- z 1) x y)))))

(defun %consing (count)
  (let ((list '()) (sum 0))
    (dotimes (i count)
      (push i list))
    (dolist (i list)
      (incf sum i))
    sum))

(defun %strings (count)
  (length (with-output-to-string (stream)
            (dotimes (i count)
              (write-string "miser;" stream)))))

(defun %floats (count)
  (let ((x 1.0d0))
    (dotimes (i count)
      (setq x (* (+ x 0.25d0) 0.5d0)))
    x))

(defun %double-sum (vector)
  (declare (type (simple-array double-float (*)) vector))
  (let ((sum 0d0))
    (dotimes (i (length vector) sum)
      (incf sum (aref vector i)))))

(defun %measure (name function iterations expected)
  (let ((result (funcall function)))
    (unless (eql result expected)
      (error "~A returned ~S, expected ~S." name result expected))
    (let ((real (get-internal-real-time))
          (run (get-internal-run-time)))
      (dotimes (i iterations)
        (setq result (funcall function)))
      (setq run (- (get-internal-run-time) run)
            real (- (get-internal-real-time) real))
      (unless (eql result expected)
        (error "~A returned ~S, expected ~S." name result expected))
      (format t "~A,~A,~D,~D,~D~%"
              (lisp-implementation-type) name iterations
              (round (* real 1000000) internal-time-units-per-second)
              (round (* run 1000000) internal-time-units-per-second)))))

(format t "~&implementation,benchmark,iterations,real_us,run_us~%")
(%measure "fixnums" (lambda () (%fixnums 1000000)) 10 499999500000)
(let ((v (make-array 100000 :initial-element 3)))
  (%measure "vector" (lambda ()
                       (let ((sum 0))
                         (dotimes (i (length v) sum)
                           (incf sum (aref v i)))))
            50 300000))
(%measure "fib" (lambda () (%fib 28)) 3 317811)
(%measure "tak" (lambda () (%tak 18 12 6)) 3 7)
(%measure "consing" (lambda () (%consing 10000)) 50 49995000)
(%measure "strings" (lambda () (%strings 10000)) 20 60000)
(%measure "floats" (lambda () (%floats 1000000)) 1 0.25d0)
(let ((vector (make-array 100000 :element-type 'double-float :initial-element 0.25d0)))
  (%measure "double-vector" (lambda () (%double-sum vector)) 50 25000d0))

(cond
  ((and (macro-function 'defgeneric) (macro-function 'defmethod))
   (eval '(defgeneric %increment (object)))
   (eval '(defmethod %increment ((object integer)) (+ object 1)))
   (eval '(defun %generic-loop ()
            (let ((sum 0))
              (dotimes (i 100000 sum)
                (incf sum (%increment i))))))
   (%measure "generic" (symbol-function '%generic-loop) 3 5000050000))
  (t (format t "; generic dispatch unavailable: CLOS is not loaded.~%")))
