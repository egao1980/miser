;;;; build/miser examples/particles.lisp
(defpackage #:miser-internal/examples/particles
  (:use #:cl)
  (:local-nicknames (#:prim #:miser-internal/kernel/primitives))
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

(defun run-slices (updates n passes warmup label &optional schedule)
  ;; Each worker has its own cursor into the read-only sequence of
  ;; wind/start pairs. Unscheduled workers receive the tick number.
  ;; No slice starts the next pass until all have finished this one.
  ;; A failing worker (including a failed launch) releases its peers.
  (let* ((count (length updates))
         (rounds (+ passes warmup))
         ;; Only the owner writes its counter. Space the counters apart
         ;; to reduce cache line contention on the test machine.
         (gates (loop repeat count collect (make-list 8 :initial-element 0)))
         (workers nil)
         (ticks nil)
         (failure nil))
    (labels ((run (update gate)
               (let ((start nil) (finished nil))
                 (unwind-protect
                      (let ((peers (remove gate gates)) (step schedule))
                        (dotimes (r rounds)
                          (when (= r warmup) (setf start (get-internal-real-time)))
                          (if step
                              (funcall update (car step) (cadr step))
                              (funcall update r))
                          (setf (car gate) (1+ r))
                          (when step (setf step (cddr step)))
                          (dolist (peer peers)
                            ;; A counter is never NIL. A failed CAS reads it
                            ;; with the ordering needed before the next tick.
                            (loop for x = (miser-thread:compare-and-swap (car peer) nil nil)
                                  until (> x r)
                                  when (minusp x) do (return-from run nil))))
                        (setf finished t)
                        (- (get-internal-real-time) start))
                   (unless finished (setf (car gate) -1))))))
      (unwind-protect
           (progn
             (loop for update in (rest updates) for gate in (rest gates)
                   do (let ((fn update) (g gate))
                        (push (miser-thread:make-thread
                               (lambda () (handler-case (run fn g) (error (e) e))))
                              workers)))
             (setf ticks (run (first updates) (first gates))))
        (unless ticks (setf (car (first gates)) -1))
        (dolist (worker workers)
          (let ((peer (miser-thread:join-thread worker :default nil)))
            (when (typep peer 'error) (setf failure peer))
            (setf ticks (and ticks peer (null failure) (max ticks peer))))))
      (when failure (error failure))
      (unless ticks (error "Worker aborted."))
      (format t "~A  ~,7F ns/record~%" label
              (/ (* 1d9 ticks) internal-time-units-per-second n passes)))))

(defun parallel-passes (a sources passes warmup)
  (let* ((n (length a)) (half (floor n 2)))
    (flet ((slice (lo hi)
             (lambda (r)
               (value-axpy! a '(pos x) 0.5 (aref sources r) :start lo :end hi))))
      (run-slices (list (slice 0 half) (slice half n)) n passes warmup "Parallel"))))

(defun local-passes (initial vx wind expected passes warmup)
  ;; Each worker owns its columns across ticks. Split and verify outside
  ;; the timed loop. Both orders use the same three vectors per worker.
  (let* ((n (length initial))
         (width (ceiling n 4))
         (slices (loop for lo from 0 below n by width
                       for hi = (min n (+ lo width))
                       collect (list (subseq initial lo hi) (subseq vx lo hi) (subseq wind lo hi)))))
    (flet ((update (dst calm gust hop)
             (let ((sources (make-array (+ passes warmup))))
               (dotimes (r (length sources))
                 (setf (aref sources r) (if (evenp (floor r warmup)) calm gust)))
               (lambda (r)
                 (miser-ext:single-float-axpy! dst 0.5 (aref sources r)
                                               :start (mod (* r (- hop)) (length dst)))))))
      (dolist (hop '(0 14336))
        (let ((updates (loop for (x v w) in slices for lo from 0 by width
                             do (replace x initial :start2 lo)
                             collect (update x v w hop))))
          (run-slices updates n passes warmup (if (zerop hop) "Local forward" "Local wrapped")))
        (loop for (x) in slices for lo from 0 by width
              do (assert (not (mismatch x expected :start2 lo :end2 (+ lo (length x))))))))))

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

(defun try-pack (source scale units bias &optional (codes 40))
  (let ((n (length source)))
    (check-type codes (member 32 40))
    (when (and units (plusp n) (zerop (mod n 64)))
      (let* ((size (+ 16 (* (- 256 (* 2 codes)) (truncate n 64))))
             (bytes (make-array size :element-type '(unsigned-byte 8))))
        (loop for i = 0 then (prim:%primitive 'f32-pack source bytes i scale units bias)
              while i
              when (= i n) return bytes)))))

(defun prepare-motion (positions calm wind scale &key units (wind-bias 0.0) (codes 40))
  ;; Work on private columns. Changing the original vectors or a snapshot
  ;; cannot invalidate the range checks. One thread owns the simulation.
  (check-type scale single-float)
  (check-type wind-bias single-float)
  (check-type units (or null single-float))
  (unless (<= most-negative-single-float scale most-positive-single-float)
    (error "Scale must be finite."))
  (let ((n (length positions)) (limit (scale-float 1.0 102)))
    (flet ((column (source bias)
             (check-type source (simple-array single-float (*)))
             (unless (= n (length source)) (error "Unequal column lengths."))
             (when bias
               (let ((packed (try-pack source scale units bias codes)))
                 (when packed (return-from column packed))))
             (let ((data (copy-seq source)))
               (dotimes (i n data)
                 (let ((v (aref data i)))
                   (unless (and (<= most-negative-single-float v most-positive-single-float)
                                (or (not bias) (<= (- limit) (* scale v) limit)))
                     (error "Unsafe motion at index ~D." i)))))))
      (let* ((x (column positions nil)) (v (column calm 0.0)) (w (column wind wind-bias))
             (packed-v (typep v '(simple-array (unsigned-byte 8) (*))))
             (packed-w (typep w '(simple-array (unsigned-byte 8) (*)))))
        ;; With round-to-nearest, the overflow threshold is 2^103
        ;; above the largest finite single. Adding at most 2^102 in
        ;; magnitude keeps every position finite on every tick.
        (flet ((advance (src i end)
                 (loop while (< i end)
                       do (let ((done (prim:%primitive 'f32-axpy-finite
                                                       x i 1 (- end i) scale src i)))
                            (when (zerop done) (error "Expected finite arithmetic."))
                            (incf i (abs done))))))
          (values (lambda (windp start)
                    (unless (and (integerp start) (<= 0 start n))
                      (error "Invalid start ~S." start))
                    (let ((src (if windp w v)))
                      (cond ((if windp packed-w packed-v)
                             (loop with left = n
                                   for done = (prim:%primitive 'f32-add-packed x src start left)
                                   until (= left done)
                                   do (decf left done)
                                      (setf start (mod (+ start done) n))))
                            (t (advance src start n)
                               (unless (zerop start) (advance src 0 start)))))
                    nil)
                  (lambda () (copy-seq x))))))))

(let* ((n 67)
       (x (make-array n :element-type 'single-float :initial-element most-positive-single-float))
       (v (make-array n :element-type 'single-float :initial-element (scale-float 1.0 102))))
  ;; Mutating the inputs and the returned snapshot must leave the proof valid.
  (multiple-value-bind (tick snapshot) (prepare-motion x v v 1.0)
    (fill x 0.0)
    (fill v most-positive-single-float)
    (fill (funcall snapshot) 0.0)
    (funcall tick t 33)
    (funcall tick nil 0)
    (assert (every (lambda (p) (= p most-positive-single-float)) (funcall snapshot))))
  (assert (handler-case (progn (prepare-motion x x v 1.0) nil) (error () t)))
  (setf (aref v 0) miser-ext:single-float-positive-infinity)
  (assert (handler-case (progn (prepare-motion v x x 1.0) nil) (error () t))))

(let* ((n 8256)
       (v (make-array n :element-type 'single-float))
       (x (make-array n :element-type 'single-float))
       (expected (make-array n :element-type 'single-float)))
  (dotimes (i n)
    (setf (aref v i) (+ 0.375 (/ (- (mod (* 48271 i) 65521) 32760) 4093.0))
          (aref x i) (float (- (mod i 17) 8) 1.0)
          (aref expected i) (aref x i)))
  (assert (try-pack v 0.5 4093.0 0.375))
  (multiple-value-bind (tick snapshot) (prepare-motion x v v 0.5 :units 4093.0 :wind-bias 0.375)
    (dolist (i '(0 1 39 40 63 64 65 4095 4096 4097 8255 8256))
      (miser-ext:single-float-axpy! expected 0.5 v :start i)
      (funcall tick t i)
      (assert (equalp expected (funcall snapshot)))))
  ;; A single off-grid sample in the last block requires a dense column.
  (setf (aref v 8193) 0.1234567)
  (assert (null (try-pack v 0.5 4093.0 0.375)))
  (multiple-value-bind (tick snapshot) (prepare-motion x v v 0.5 :units 4093.0 :wind-bias 0.375)
    (miser-ext:single-float-axpy! x 0.5 v)
    (funcall tick t 47)
    (assert (equalp x (funcall snapshot)))))

(defun prepared-passes (initial vx wind expected passes warmup &optional units)
  (let ((n (length initial)))
    (dolist (wrap '(nil t))
      (let ((start (get-internal-real-time)) (r 0))
        (multiple-value-bind (tick snapshot)
            (prepare-motion initial vx wind 0.5 :units units :wind-bias 0.375)
          (format t "~A setup  ~,3F ms~%" (if units "Packed" "Private")
                  (/ (* 1000d0 (- (get-internal-real-time) start)) internal-time-units-per-second))
          (measure (if units
                       (if wrap "Packed wrapped" "Packed forward")
                       (if wrap "Private wrapped" "Private forward"))
                   (* n warmup)
                   (truncate passes warmup)
                   (lambda ()
                     (let ((windp (oddp (floor r warmup))))
                       (dotimes (i warmup)
                         (funcall tick windp (if wrap (mod (* r -14336) n) 0))
                         (incf r)))))
          (assert (equalp (funcall snapshot) expected)))))))

(let* ((n 8256)
       (v (make-array n :element-type 'single-float :initial-element 1.0))
       (x (copy-seq v)))
  ;; Lane 32 is stored directly in a 32-code block and coded in a 40-code block.
  (setf (aref v 32) 1.125)
  (assert (null (try-pack v 0.5 1.0 0.0 40)))
  (assert (try-pack v 0.5 1.0 0.0 32))
  (multiple-value-bind (tick snapshot) (prepare-motion x v v 0.5 :units 1.0 :codes 32)
    (dolist (i '(0 1 31 32 33 63 64 65 4095 4096 4097 8255 8256))
      (miser-ext:single-float-axpy! x 0.5 v :start i)
      (funcall tick t i)
      (assert (equalp x (funcall snapshot))))))

(defun wind-at (i warmup irregular)
  (if irregular (logbitp 15 (* i 40503)) (oddp (floor i warmup))))

(defun motion-schedule (span hop warmup rounds &optional irregular)
  ;; Bit 15 of an odd multiple of the tick repeats after 65536 ticks.
  ;; In the regular case the wind alternates every WARMUP ticks. Starts repeat
  ;; after SPAN / GCD(HOP, SPAN) ticks. Store one joint cycle at most.
  (let* ((period (lcm (if irregular 65536 (* 2 warmup)) (/ span (gcd hop span))))
         (steps (loop for i below (min rounds period)
                      collect (wind-at i warmup irregular)
                      collect (mod (* i (- hop)) span))))
    (when (< period rounds) (setf (cdr (last steps)) steps))
    steps))

(let ((step (motion-schedule 12 8 5 73)))
  ;; The starts repeat every three ticks and the wind every ten.
  ;; Check two full cycles and a partial one.
  (dotimes (i 73)
    (assert (eq (car step) (oddp (floor i 5))))
    (assert (= (cadr step) (mod (* i -8) 12)))
    (setf step (cddr step))))

(defun packed-slices (x vx wind expected passes warmup hop label &key irregular)
  ;; A worker owns its positions and its two packed velocity fields.
  ;; Partition and verify outside the per-pass timing.
  (let* ((n (length x)) (span (ceiling n 4)) (updates nil) (snapshots nil)
         (start (get-internal-real-time))
         (schedule (when (zerop (mod n span))
                     (motion-schedule span hop warmup (+ passes warmup) irregular))))
    (loop for lo from 0 below n by span for hi = (min n (+ lo span))
          do (multiple-value-bind (tick snapshot)
                 (prepare-motion (subseq x lo hi) (subseq vx lo hi) (subseq wind lo hi) 0.5
                                 :units (if irregular 6143.0 4093.0) :wind-bias 0.375
                                 :codes (if (zerop hop) 40 32))
               (if schedule
                   (push tick updates)
                   (let ((width (- hi lo)))
                     (push (lambda (r)
                             (funcall tick (wind-at r warmup irregular) (mod (* r (- hop)) width)))
                           updates)))
               (push snapshot snapshots)))
    (format t "Four-worker setup  ~,3F ms~%"
            (/ (* 1000d0 (- (get-internal-real-time) start)) internal-time-units-per-second))
    (run-slices (nreverse updates) n passes warmup label schedule)
    (loop for snapshot in (nreverse snapshots) for lo from 0 by span
          for result = (funcall snapshot)
          do (assert (not (mismatch expected result :start1 lo :end1 (+ lo (length result))))))))

(defun irregular-passes (n passes warmup &optional (orders '(nil t t nil t nil nil t)))
  ;; Two independent fields. The source changes on about 76% of ticks.
  (let* ((a (make-value-array 'particle n :layout ':soa))
         (x (miser-ext:value-slice a '(pos x)))
         (vx (miser-ext:value-slice a '(vel x)))
         (wind (miser-ext:value-slice a '(vel y))))
    (dotimes (i n)
      (setf (aref vx i) (/ (- (ldb (byte 16 16) (+ (* 1103515245 i) 12345)) 32768) 6143.0)
            (aref wind i) (+ (/ (- (ldb (byte 16 16) (+ (* 1664525 i) 1013904223)) 32768)
                                6143.0)
                             0.375)
            (aref x i) (/ (- (mod (* 37 i) 65521) 32760) 127.0)))
    (let ((reference (copy-seq x)))
      (dotimes (r (+ passes warmup))
        (miser-ext:single-float-axpy! reference 0.5 (if (wind-at r warmup t) wind vx)))
      (dolist (wrap orders)
        (packed-slices x vx wind reference passes warmup (if wrap 14336 0)
                       (if wrap "Irregular wrapped" "Irregular forward") :irregular t))
      (format t "Irregular checksum ~,6F~%"
              (loop for p across reference sum (float p 1d0) of-type double-float)))))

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
      (prepared-passes initial vx wind expected passes warmup)
      (prepared-passes initial vx wind expected passes warmup 4093.0)
      (local-passes initial vx wind expected passes warmup)
      (packed-slices initial vx wind expected passes warmup 0 "Four packed forward")
      (packed-slices initial vx wind expected passes warmup 14336 "Four packed wrapped")
      (format t "Varying checksum ~,6F~%" (loop for p across x sum (float p 1d0) of-type double-float))
      (sliding-window a sources initial passes warmup))))

(varying-passes 131072 1024 32)

(irregular-passes 131072 1024 32 '(nil t))
