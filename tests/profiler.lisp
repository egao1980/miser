;;;; Run as: build/miser tests/profiler.lisp

(defpackage #:miser-internal/tests/profiler
  (:use #:cl)
  (:documentation "Exercise the optional profiler tape in a release build."))

(in-package #:miser-internal/tests/profiler)

(assert (not (find-package "MISER-PROF")))
(assert (not (find-package "MISER-THREAD")))
(require "miser-prof")
(assert (null (require ':miser-prof)))
(assert (miser-ext:package-locked-p "MISER-PROF"))
(assert (miser-ext:package-locked-p "MISER-THREAD"))

;; A coarse Windows condition timeout can round every short randomized
;; delay to the same 15.6 ms tick. Check for sub-tick gaps, allowing for
;; individual late wakes and for the sampler to start after the sleeper.
#+windows
(let ((profile (miser-prof:profile (:interval 0.002 :max-samples 32) (sleep 0.5)))
      (previous nil)
      (short-gap nil))
  (miser-prof:map-samples
   (lambda (sample)
     (let ((time (miser-prof:sample-time sample)))
       (when (and previous (< 0 (- time previous) 0.012))
         (setq short-gap t))
       (setq previous time)))
   profile)
  (assert short-gap))

(defun recording-fails-p (operation recording)
  (handler-case (progn (funcall operation recording) nil)
    (miser-prof:recording-error (condition)
      (eq recording (miser-prof:recording-error-recording condition)))))

(let ((r (miser-prof:make-recording)))
  (assert (recording-fails-p 'miser-prof:stop r))
  (assert (equal '(1 2) (multiple-value-list
                         (miser-prof:with-recording (r)
                           (assert (recording-fails-p 'miser-prof:start r))
                           (assert (recording-fails-p 'miser-prof:result r))
                           (values 1 2)))))
  (assert (eq (miser-prof:result r) (miser-prof:stop r)))
  (assert (recording-fails-p 'miser-prof:start r)))

(let ((r (miser-prof:make-recording :max-depth 1 :max-samples 2)))
  (assert (eq 'done (catch 'end
                      (miser-prof:with-recording (r)
                        (sleep 0.2)
                        (throw 'end 'done)))))
  (let ((p (miser-prof:result r)))
    (assert (miser-prof:profile-full-p p))
    (assert (= 2 (miser-prof:profile-sample-count p) (miser-prof:profile-truncated p)))
    (assert (= 2 (miser-prof:map-samples
                  (lambda (sample)
                    (assert (miser-prof:sample-truncated-p sample))
                    (assert (= 1 (length (miser-prof:sample-frames sample)))))
                  p :state ':system)))))

(let ((outer (miser-prof:make-recording)))
  (let ((inner (miser-prof:with-recording (outer)
                 (miser-prof:profile () (sleep 0.1)))))
    (assert (not (eq inner (miser-prof:result outer))))
    (assert (plusp (miser-prof:profile-sample-count inner)))
    (assert (plusp (miser-prof:profile-sample-count (miser-prof:result outer))))))

;; Use real templates but deterministic VM records for exact counts. Each
;; buffer is one snapshot. An ID is local to a capture, not a function name.
(defun fixture (&rest buffers)
  (let ((collector (miser-prof::make-collector)))
    (loop :for buffer :in buffers :for time :from 1 :do
      (miser-prof::%record collector buffer (length buffer) (* 100000 time) 100))
    (miser-prof::%finish collector (miser-prof:make-recording :max-depth 3 :max-samples 100)
                         1000000 10)))

(defun samples (p)
  (let ((result '()))
    (miser-prof:map-samples (lambda (s) (push s result)) p)
    (nreverse result)))

(defun row (name rows)
  (find name rows :key #'miser-prof:entry-name :test #'equal))

(let* ((p (fixture (vector 1 nil -3 #'car 100 #'car 10 #'cdr 20 #'car 30
                           2 t 1 nil 0 #'sleep 40)
                   (vector 1 nil 1 #'cons 1000 #'cdr 25)
                   (vector 1 nil 1 #'cons 0 #'cdr 25)))
       (observed (miser-prof:flat p :attribution ':observed))
       (estimated (miser-prof:flat p))
       (tree (miser-prof:call-tree p))
       (calls (miser-prof:callers p 'car))
       (car-info (miser-prof:entry-function (row "COMMON-LISP:CAR" observed))))
  (assert (equalp #(1 2) (miser-prof:profile-threads p)))
  (assert (= 3 (miser-prof:profile-snapshots p)))
  (assert (= 4 (miser-prof:profile-sample-count p)))
  (assert (= 1 (miser-prof:map-samples #'identity p :start 1/5 :end 3/10)))
  (assert (= 2 (miser-prof:map-samples #'identity p :end 1/5)))
  (assert (= 1 (miser-prof:map-samples #'identity p :state ':system :thread 2)))
  (assert (zerop (length (miser-prof:flat p :thread 2))))
  (assert (equal "COMMON-LISP" (miser-prof:function-info-package car-info)))
  (assert (= 1 (miser-prof:entry-total-samples (row "COMMON-LISP:CAR" observed))))
  (assert (= 2 (miser-prof:entry-samples (aref observed 0))))
  (assert (= 1 (miser-prof:entry-samples (row "COMMON-LISP:CDR" estimated))))
  (assert (= 1 (miser-prof:entry-estimated-samples (row "COMMON-LISP:CONS" estimated))))
  (assert (zerop (miser-prof:entry-total-samples (row "COMMON-LISP:CONS" estimated))))
  (assert (= 2 (miser-prof:entry-samples
                (aref (miser-prof:hotspots p :limit 1 :threshold-us 2000) 0))))
  (assert (= 3 (reduce #'+ estimated :key #'miser-prof:entry-samples)))
  (assert (= 2 (length tree)))
  (assert (not (row "COMMON-LISP:CONS" tree)))
  (assert (= 1 (length calls) (miser-prof:entry-samples (aref calls 0))))
  (assert (equalp calls (miser-prof:callees p car-info)))
  (assert (equal "COMMON-LISP:CDR" (miser-prof:entry-name (aref calls 0))))
  (let* ((frames (miser-prof:sample-frames (first (samples p))))
         (name (miser-prof:function-info-name car-info)))
    (assert (equalp #(10 20 30) (map 'vector #'miser-prof:frame-offset frames)))
    (setf (aref frames 0) nil (char name 0) #\x)
    (assert (eq car-info (miser-prof:frame-function
                          (aref (miser-prof:sample-frames (first (samples p))) 0))))
    (assert (equal "COMMON-LISP:CAR" (miser-prof:function-info-name car-info))))
  (let* ((q (fixture (vector 1 nil 1 nil 0 #'cdr 25)
                     (vector 1 nil 1 nil 0 #'car 10)))
         (comparison (miser-prof:compare p q :attribution ':observed))
         (change (find "COMMON-LISP:CAR" (miser-prof:comparison-changes comparison)
                       :key (lambda (c) (miser-prof:entry-name (miser-prof:change-before c)))
                       :test #'equal)))
    (assert (= 1/3 (miser-prof:change-before-share change)))
    (assert (= 1/2 (miser-prof:change-after-share change)))
    (assert (= 1/6 (miser-prof:change-delta change)))
    (miser-prof:print-comparison comparison :stream (make-broadcast-stream)))
  (let ((empty (miser-prof:profile-function #'values :interval 60)))
    (assert (zerop (miser-prof:profile-sample-count empty)))
    (assert (every #'null (map 'vector #'miser-prof:change-delta
                               (miser-prof:comparison-changes (miser-prof:compare empty p))))))
  (let ((file "build/test-profiler.prof")
        (json "build/test-profiler.speedscope.json"))
    (unwind-protect
         (let ((copy (miser-prof:load-profile (miser-prof:save-profile p file))))
           (assert (equalp (samples p) (samples copy)))
           (assert (equalp estimated (miser-prof:flat copy)))
           (assert (every #'zerop (map 'vector #'miser-prof:change-delta
                                       (miser-prof:comparison-changes (miser-prof:compare p copy)))))
           (miser-prof:write-speedscope copy json :state ':all)
           (miser-prof:print-report copy :stream (make-broadcast-stream))
           (miser-prof:print-report copy :type ':graph :stream (make-broadcast-stream))
           (with-open-file (out file :direction ':output :if-exists ':append
                                     :element-type '(unsigned-byte 8))
             (write-byte 0 out))
           (assert (handler-case (progn (miser-prof:load-profile file) nil)
                     (miser-prof:invalid-profile () t)))
           (with-open-file (out file :direction ':output :if-exists ':supersede
                                     :element-type '(unsigned-byte 8))
             (write-sequence #(77 80 82 70 1 1 1 1 0 0 0 0 0 0 1 2 255 0 0 0 0 0) out))
           (assert (handler-case (progn (miser-prof:load-profile file) nil)
                     (miser-prof:invalid-profile () t))))
      (when (probe-file file) (delete-file file))
      (when (probe-file json) (delete-file json)))))
