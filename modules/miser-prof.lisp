(eval-when (:compile-toplevel :load-toplevel :execute)
  (require "miser-thread"))

(defpackage #:miser-prof
  (:use #:cl)
  (:import-from #:miser-internal/kernel/primitives #:%primitive)
  (:local-nicknames (#:mt #:miser-thread))
  (:export
   #:recording #:make-recording #:start #:stop #:result #:with-recording
   #:recording-error #:recording-error-recording #:recording-error-operation
   #:profile #:profile-function #:profile-interval #:profile-max-depth #:profile-max-samples
   #:profile-elapsed #:profile-gc-time #:profile-snapshots #:profile-late #:profile-dropped
   #:profile-truncated #:profile-full-p #:profile-sample-count #:profile-functions #:profile-threads
   #:map-samples #:sample #:sample-time #:sample-snapshot #:sample-thread #:sample-state
   #:sample-truncated-p #:sample-saved-function #:sample-delay-us #:sample-frames
   #:frame #:frame-function #:frame-offset
   #:function-info #:function-info-id #:function-info-name #:function-info-package
   #:function-info-source-location
   #:flat #:hotspots #:call-tree #:callers #:callees #:entry #:entry-function #:entry-name
   #:entry-source-location #:entry-self-samples #:entry-estimated-samples
   #:entry-total-samples #:entry-samples #:entry-children #:print-report
   #:save-profile #:load-profile #:invalid-profile #:write-speedscope
   #:compare #:comparison #:comparison-before #:comparison-after #:comparison-changes
   #:change #:change-before #:change-after #:change-before-share #:change-after-share
   #:change-delta #:print-comparison)
  (:documentation
   "Statistical profiling of Lisp programs.

Recording a run

  (defparameter *run* (miser-prof:profile () (compile-file \"foo.lisp\")))
  (miser-prof:print-report *run*)

For a short operation, repeat it inside PROFILE to collect more samples.
The sampler periodically stops the other threads. Each snapshot contributes
one sample per thread with a Lisp stack. A profile of several threads can
therefore have many more samples than snapshots.

Sampling intervals are randomized. On Windows the sampler uses a
high-resolution waitable timer (Windows 10 version 1803 or later).

To keep the values of the form you profile, use WITH-RECORDING:

  (let ((r (miser-prof:make-recording :max-samples 5000)))
    (multiple-value-prog1
        (miser-prof:with-recording (r) (compile-file \"foo.lisp\"))
      (miser-prof:save-profile (miser-prof:result r) \"compile.prof\")))

To record across REPL commands, call START and STOP on the same recording.
STOP returns the profile. Use a fresh recording for each run. Overlapping
recordings also sample each other's sampler threads. Stop all recordings
before saving a world.

Reading a report

Percentages are shares of the selected thread samples. By default the
report covers active threads. Use :STATE ':SYSTEM to see waits, system
calls and foreign calls, or :STATE ':ALL for both. A foreign call can
consume CPU time even though its thread counts as being in the system.

Stop self counts samples in which a function was the innermost frame.
On stack counts samples in which it appeared anywhere on the stack,
once per sample even for recursion. To see the paths through the callers:

  (miser-prof:print-report *run* :type ':graph :limit 30)

A thread normally stops at a function entry or backward jump. An expensive
primitive can finish and its caller return before the thread stops. In
that case the enclosing loop or the next function called can get the
credit. Est. self uses the function the thread last saved at the time of
the request if it took at least 20 microseconds to reach a poll. This
often identifies the caller of a long primitive. The saved function can
be stale, especially if the thread was descheduled in a tight Lisp loop.

Compare the two rankings with :ATTRIBUTION ':OBSERVED and ':ESTIMATED.
The call tree always uses observed frames. Tail calls replace frames and
the depth limit cuts off outer callers.

Querying a profile

  (miser-prof:hotspots *run* :limit 5)
  (miser-prof:callees *run* 'compile-file)
  (miser-prof:flat *run* :state ':system)

Use :THREAD with an ID from PROFILE-THREADS to restrict a query to one
thread. :START and :END select a time range in seconds from the start of
the recording, including START and excluding END. MAP-SAMPLES visits
individual samples in recording order and defaults to all thread states.
For example, to find the longest delay between a request and a poll:

  (let ((longest 0))
    (miser-prof:map-samples
     (lambda (s) (setq longest (max longest (miser-prof:sample-delay-us s))))
     *run*)
    longest)

Saving and comparing runs

  (miser-prof:save-profile *run* \"before.prof\")
  (miser-prof:write-speedscope *run* \"before.speedscope.json\")

LOAD-PROFILE reads a saved profile in any Miser process, even without
the profiled program. Open the JSON file in Speedscope to explore the
observed stacks by thread. To compare a new run with the saved one:

  (miser-prof:print-comparison
   (miser-prof:compare (miser-prof:load-profile \"before.prof\")
                       (miser-prof:profile () (compile-file \"foo.lisp\"))))

The change in a function's share is in percentage points. Its share
can grow simply because other functions got faster. Check the elapsed
and garbage collection times for the two runs as well."))

(in-package #:miser-prof)

;;;; Profiles

(defstruct (function-info (:constructor %function (id name package file position))
                          (:conc-name %info-)
                          (:copier nil) (:print-object %print-function))
  "A function's profile-local identity, name and source location, if known."
  (id 0 :read-only t)
  (name nil :read-only t)
  (package nil :read-only t)
  (file nil :read-only t)
  (position nil :read-only t))

(defun function-info-id (info)
  "Return the one-based ID unique to this function within its profile."
  (%info-id info))

(defun function-info-name (info)
  "Return the qualified name as a string, or NIL for an anonymous function."
  (when (%info-name info) (copy-seq (%info-name info))))

(defun function-info-package (info)
  "Return the package name as a string, or NIL if not known."
  (when (%info-package info) (copy-seq (%info-package info))))

(defun %print-function (info stream)
  (print-unreadable-object (info stream :type t)
    (format stream "~D ~A" (function-info-id info) (or (function-info-name info) "(lambda)"))))

(defun function-info-source-location (info)
  "Return the source file and top-level file position, or NILs if unknown."
  (values (when (%info-file info) (copy-seq (%info-file info))) (%info-position info)))

(defun %name (name)
  "Use the same spelling regardless of the caller's package or printer settings."
  (when name
    (with-standard-io-syntax
      (let ((*package* (find-package "KEYWORD"))
            (*print-readably* nil))
        (prin1-to-string name)))))

(defun %describe-function (template id)
  (let* ((name (nth-value 2 (function-lambda-expression template)))
         (symbol (cond ((symbolp name) name)
                       ((and (consp name) (eq (first name) 'setf)) (second name))))
         (package (and symbol (symbolp symbol) (symbol-package symbol))))
    (multiple-value-bind (file position) (miser-ext:definition-source template)
      (%function id (%name name) (and package (copy-seq (package-name package)))
                 (and file (copy-seq file)) position))))

;; Stack links are triples (parent, function, byte offset), outermost first
;; in construction order. Link and function IDs start at 1; 0 means absent.
;; Sample records: snapshot, time in microseconds, thread, flags, innermost
;; link, last saved function, delay in microseconds.
(defconstant +sample-width+ 7)

(defstruct (profile (:constructor %make-profile) (:copier nil) (:print-object %print-profile))
  "The samples, function descriptions and statistics of a completed recording."
  (interval-us 0 :read-only t)
  (max-depth 0 :read-only t)
  (max-samples 0 :read-only t)
  (elapsed-us 0 :read-only t)
  (gc-us 0 :read-only t)
  (snapshots 0 :read-only t)
  (late 0 :read-only t)
  (dropped 0 :read-only t)
  (truncated 0 :read-only t)
  (infos #() :read-only t)
  (links #() :read-only t)
  (data #() :read-only t))

(setf (documentation 'profile-max-depth 'function)
      "Return the maximum number of innermost frames kept per stack."
      (documentation 'profile-max-samples 'function)
      "Return the recording's limit on the number of thread samples."
      (documentation 'profile-snapshots 'function)
      "Return the number of successful snapshots of the threads."
      (documentation 'profile-late 'function)
      "Count snapshots completed more than one interval after their scheduled time."
      (documentation 'profile-dropped 'function)
      "Count snapshots discarded because the sampler had to grow its buffer."
      (documentation 'profile-truncated 'function)
      "Count stacks cut short by the depth limit.")

(defun profile-interval (profile)
  "Return the requested mean sampling interval in seconds."
  (/ (profile-interval-us profile) internal-time-units-per-second))

(defun profile-elapsed (profile)
  "Return elapsed seconds during collection."
  (/ (profile-elapsed-us profile) internal-time-units-per-second))

(defun profile-gc-time (profile)
  "Return seconds spent collecting garbage during the run."
  (/ (profile-gc-us profile) internal-time-units-per-second))

(defun profile-sample-count (profile)
  "Return the number of thread samples, not the number of snapshots."
  (/ (length (profile-data profile)) +sample-width+))

(defun profile-full-p (profile)
  "True if collection reached its sample limit."
  (= (profile-sample-count profile) (profile-max-samples profile)))

(defun profile-functions (profile)
  "Return a fresh vector of function descriptions in profile-local ID order."
  (copy-seq (profile-infos profile)))

(defun profile-threads (profile)
  "Return a sorted vector of the thread IDs sampled."
  (let ((data (profile-data profile))
        (ids (make-hash-table)))
    (loop :for i :from 2 :below (length data) :by +sample-width+ :do
      (setf (gethash (aref data i) ids) t))
    (coerce (sort (loop :for id :being :the :hash-keys :of ids :collect id) #'<) 'vector)))

(defun %print-profile (profile stream)
  (print-unreadable-object (profile stream :type t)
    (format stream "~,3F s, ~D samples, ~D functions~:[~; (full)~]"
            (profile-elapsed profile) (profile-sample-count profile)
            (length (profile-infos profile)) (profile-full-p profile))))

;;;; Collection

(defstruct (recording (:constructor %make-recording (interval-us max-depth max-samples))
                      (:copier nil) (:print-object %print-recording))
  "A single run of the sampler, from MAKE-RECORDING through START and STOP."
  interval-us max-depth max-samples
  (lock (mt:make-mutex))
  (done (list nil))
  thread outcome)

(defun %print-recording (recording stream)
  (print-unreadable-object (recording stream :type t :identity t)
    (write-string (cond ((recording-thread recording) "started")
                        ((recording-outcome recording) "stopped")
                        (t "new")) stream)))

(define-condition recording-error (error)
  ((recording :initarg :recording :reader recording-error-recording)
   (operation :initarg :operation :reader recording-error-operation))
  (:documentation "An operation was attempted on a recording in the wrong state.")
  (:report (lambda (condition stream)
             (format stream "Cannot perform ~A on ~S in its current state."
                     (recording-error-operation condition) (recording-error-recording condition)))))

(setf (documentation 'recording-error-recording 'function)
      "Return the recording that signaled the error."
      (documentation 'recording-error-operation 'function)
      "Return the name of the operation that failed: START, STOP or RESULT.")

(defun make-recording (&key (interval 0.01) (max-depth 64) (max-samples 100000))
  "Make a single-use recording. Sample all other threads, waiting on average
INTERVAL seconds between snapshots. INTERVAL must be at least one microsecond.
Keep the innermost MAX-DEPTH frames per thread. At MAX-SAMPLES thread samples
the sampler finishes, possibly partway through a snapshot. Call STOP to obtain
the profile. Both limits must be positive fixnums."
  (check-type interval (real (0) *))
  (check-type max-depth (integer 1 #.most-positive-fixnum))
  (check-type max-samples (integer 1 #.most-positive-fixnum))
  (let ((us (* interval internal-time-units-per-second)))
    (unless (<= 1 us (floor most-positive-fixnum 2))
      (error "Sampling interval out of range: ~S seconds." interval))
    (%make-recording (round us) max-depth max-samples)))

(defun %words ()
  (make-array 128 :element-type '(unsigned-byte 64) :adjustable t :fill-pointer 0))

(defstruct (collector (:copier nil))
  (functions (make-hash-table :test 'eq))
  (paths (make-hash-table :test 'equal))
  (links (%words))
  (data (%words))
  (snapshots 0) (late 0) (dropped 0) (truncated 0))

(defun %function-id (collector template)
  (let ((table (collector-functions collector)))
    (cond ((null template) 0)
          ((gethash template table))
          (t (setf (gethash template table) (1+ (hash-table-count table)))))))

(defun %link (collector parent id offset)
  (let ((key (list parent id offset))
        (paths (collector-paths collector))
        (links (collector-links collector)))
    (or (gethash key paths)
        (progn
          (dolist (word key)
            (vector-push-extend word links))
          (setf (gethash key paths) (1+ (hash-table-count paths)))))))

(defun %record (collector buffer end time limit)
  "Intern a snapshot and return true when the thread sample budget is full."
  (let ((snapshot (incf (collector-snapshots collector)))
        (data (collector-data collector))
        (i 0))
    (loop :while (< i end) :do
      (let* ((count (svref buffer (+ i 2)))
             (first (+ i 5))
             (next (+ first (* 2 (abs count))))
             (parent 0))
        (loop :for j :downfrom (- next 2) :to first :by 2 :do
          (setq parent (%link collector parent (%function-id collector (svref buffer j))
                              (svref buffer (1+ j)))))
        (when (minusp count)
          (incf (collector-truncated collector)))
        (vector-push-extend snapshot data)
        (vector-push-extend time data)
        (vector-push-extend (svref buffer i) data)
        (vector-push-extend (+ (if (svref buffer (1+ i)) 1 0) (if (minusp count) 2 0)) data)
        (vector-push-extend parent data)
        (vector-push-extend (%function-id collector (svref buffer (+ i 3))) data)
        (vector-push-extend (svref buffer (+ i 4)) data)
        (when (= (length data) (* limit +sample-width+))
          (return t))
        (setq i next)))))

(defun %finish (collector recording elapsed gc)
  ;; Resolve names after sampling. Neither the template table nor the
  ;; interning table is reachable from the resulting profile.
  (let* ((table (collector-functions collector))
         (infos (make-array (hash-table-count table))))
    (maphash (lambda (template id)
               (setf (svref infos (1- id)) (%describe-function template id)))
             table)
    (%make-profile :interval-us (recording-interval-us recording)
                   :max-depth (recording-max-depth recording)
                   :max-samples (recording-max-samples recording)
                   :elapsed-us elapsed :gc-us gc
                   :snapshots (collector-snapshots collector) :late (collector-late collector)
                   :dropped (collector-dropped collector) :truncated (collector-truncated collector)
                   :infos infos :links (copy-seq (collector-links collector))
                   :data (copy-seq (collector-data collector)))))

(defun %gc-time ()
  (svref (%primitive 'heap-statistics) 4))

(defun %wait-for-stop (done deadline)
  "Wait until DONE is set or DEADLINE passes. Unrelated wakes in the
same parking bucket must not trigger an early sample."
  (loop
    (when (car done)
      (return t))
    (let ((remaining (- deadline (get-internal-real-time))))
      (unless (plusp remaining)
        (return nil))
      (let ((wake (%primitive 'park-precise done 0 nil remaining)))
        (when (integerp wake)
          (error "Cannot wait for a profiler sample: ~A" (%primitive 'os-error-message wake)))))))

(defun %collect (recording)
  (let ((collector (make-collector))
        (buffer (make-array 512 :initial-element nil))
        (state (make-random-state t))
        (interval (recording-interval-us recording))
        (start (get-internal-real-time))
        (gc (%gc-time)))
    (loop
      (let* ((delay (* interval (+ 0.75d0 (random 0.5d0 state))))
             (deadline (+ (get-internal-real-time) (round delay))))
        (when (%wait-for-stop (recording-done recording) deadline)
          (return))
        (let* ((time (- (get-internal-real-time) start))
               (end (%primitive 'thread-frames buffer (recording-max-depth recording))))
          (cond (end
                 (when (> (get-internal-real-time) (+ deadline interval))
                   (incf (collector-late collector)))
                 (when (%record collector buffer end time (recording-max-samples recording))
                   (return)))
                (t
                 (incf (collector-dropped collector))
                 (setq buffer (make-array (* 2 (length buffer)) :initial-element nil)))))))
    (%finish collector recording (- (get-internal-real-time) start) (- (%gc-time) gc))))

(defun start (recording)
  "Start RECORDING and return it. Signal RECORDING-ERROR if it has already started."
  (check-type recording recording)
  (mt:without-interrupts
    (mt:with-mutex ((recording-lock recording))
      (unless (or (recording-thread recording) (recording-outcome recording))
        (setf (recording-thread recording)
              (mt:make-thread (lambda ()
                                ;; Keep the profile out of the VM's list of
                                ;; ended threads waiting to be reaped.
                                (setf (recording-outcome recording)
                                      (handler-case (%collect recording)
                                        (error (condition) condition)))
                                (values))
                              :name "Profiler"))
        (return-from start recording))))
  (error 'recording-error :operation 'start :recording recording))

(defun %outcome (recording operation)
  (check-type recording recording)
  (let ((outcome
          (mt:without-interrupts
            (mt:with-mutex ((recording-lock recording))
              (when (and (eq operation 'stop) (recording-thread recording))
                (setf (car (recording-done recording)) t)
                (%primitive 'unpark (recording-done recording) 0)
                (handler-case (mt:join-thread (recording-thread recording))
                  (mt:join-thread-error (condition)
                    (setf (recording-outcome recording) condition)))
                (setf (recording-thread recording) nil))
              (unless (recording-thread recording)
                (recording-outcome recording))))))
    (unless outcome
      (error 'recording-error :operation operation :recording recording))
    (when (typep outcome 'error)
      (error outcome))
    outcome))

(defun stop (recording)
  "End RECORDING and return its profile. Repeated calls return the same profile.
Signal RECORDING-ERROR if RECORDING has never started. If the sampler failed,
signal its error."
  (%outcome recording 'stop))

(defun result (recording)
  "Return the profile of a stopped RECORDING or signal the sampler's error.
Signal RECORDING-ERROR if STOP has not been called."
  (%outcome recording 'result))

(defmacro with-recording ((recording) &body body)
  "Start RECORDING, evaluate BODY, and stop even on unwinding. Return BODY's values."
  (let ((r (gensym "RECORDING")))
    `(let ((,r ,recording))
       (mt:without-interrupts
         (start ,r)
         (unwind-protect
              (mt:with-local-interrupts (locally ,@body))
           (stop ,r))))))

(defun profile-function (function &rest options)
  "Call FUNCTION with no arguments and return a profile. OPTIONS are as for MAKE-RECORDING."
  (let ((recording (apply #'make-recording options)))
    (with-recording (recording) (funcall function))
    (result recording)))

(defmacro profile ((&rest options) &body body)
  "Profile BODY and return its profile without printing. OPTIONS are as for MAKE-RECORDING."
  `(profile-function (lambda () ,@body) ,@options))

;;;; Traversal

(defstruct (frame (:constructor %frame (function offset)) (:copier nil))
  "A function and bytecode offset on an observed Lisp stack."
  (function nil :read-only t)
  (offset 0 :read-only t))

(defstruct (sample (:constructor %sample (snapshot time thread state truncated-p saved-function
                                          delay-us frames)) (:copier nil))
  "One thread's stack and the circumstances of its capture."
  (snapshot 0 :read-only t)
  (time 0 :read-only t)
  (thread 0 :read-only t)
  (state nil :read-only t)
  (truncated-p nil :read-only t)
  (saved-function nil :read-only t)
  (delay-us 0 :read-only t)
  (frames #() :read-only t))

(setf (documentation 'frame-function 'function)
      "Return the FUNCTION-INFO of the function running in this frame."
      (documentation 'frame-offset 'function)
      "Return the byte offset of the next instruction in the function's bytecode."
      (documentation 'sample-snapshot 'function)
      "Return the one-based snapshot number shared by threads sampled together."
      (documentation 'sample-time 'function)
      "Return the time of the snapshot request in seconds since recording began."
      (documentation 'sample-thread 'function)
      "Return the sampled thread's numeric ID."
      (documentation 'sample-state 'function)
      "Return :SYSTEM for a thread in the system or a foreign call, otherwise :ACTIVE."
      (documentation 'sample-truncated-p 'function)
      "True if the depth limit omitted outer frames."
      (documentation 'sample-saved-function 'function)
      "Return the FUNCTION-INFO last saved at the request, possibly stale, or NIL if unavailable."
      (documentation 'sample-delay-us 'function)
      "Return the microseconds from the request to the poll, or zero if unavailable."
      (documentation 'sample-frames 'function)
      "Return the vector of observed frames, innermost first.")

(defun %frames (profile link)
  (let ((links (profile-links profile))
        (infos (profile-infos profile))
        (frames '()))
    (loop :until (zerop link) :do
      (let ((i (* 3 (1- link))))
        (push (%frame (aref infos (1- (aref links (+ i 1)))) (aref links (+ i 2))) frames)
        (setq link (aref links i))))
    (coerce (nreverse frames) 'vector)))

(defun map-samples (function profile &key (state ':all) thread (start 0) end)
  "Call FUNCTION on each matching sample in recording order. STATE is :ALL,
:ACTIVE or :SYSTEM. THREAD is an ID or NIL for all. START (inclusive) and
END (exclusive) are seconds from the start of the recording. SAMPLE-FRAMES
is a fresh vector, innermost first. Return the number of matching samples."
  (check-type state (member :active :system :all))
  (check-type thread (or null (integer 1)))
  (check-type start (real 0))
  (check-type end (or null (real 0)))
  (when (and end (< end start))
    (error "The end of the sampling range precedes its start."))
  (let ((data (profile-data profile))
        (n 0))
    (loop :for i :from 0 :below (length data) :by +sample-width+
          :for time = (/ (aref data (+ i 1)) internal-time-units-per-second)
          :for id = (aref data (+ i 2))
          :for flags = (aref data (+ i 3))
          :for kind = (if (logbitp 0 flags) ':system ':active)
          :until (and end (>= time end)) :do
      (when (and (>= time start) (or (null thread) (= thread id))
                 (or (eq state ':all) (eq kind state)))
        (let ((saved (aref data (+ i 5))))
          (funcall function
                   (%sample (aref data i) time id kind (logbitp 1 flags)
                            (unless (zerop saved) (aref (profile-infos profile) (1- saved)))
                            (aref data (+ i 6)) (%frames profile (aref data (+ i 4)))))
          (incf n))))
    n))

;;;; Analysis

(defstruct (entry (:constructor %entry (function)) (:copier nil) (:print-object %print-entry))
  "A row in a query result. Counts are of samples, never invocations."
  function
  (self-samples 0)
  (estimated-samples 0)
  (total-samples 0)
  (samples 0)
  (children #()))

(setf (documentation 'entry-function 'function)
      "Return the FUNCTION-INFO this entry describes."
      (documentation 'entry-self-samples 'function)
      "Count samples in which this entry was the innermost observed frame."
      (documentation 'entry-estimated-samples 'function)
      "Return the estimated self count for a flat entry, or zero for other queries."
      (documentation 'entry-total-samples 'function)
      "Count observed stacks containing this function, calling path or edge."
      (documentation 'entry-samples 'function)
      "Return the ranking count: selected self count for FLAT and HOTSPOTS,
inclusive count for CALL-TREE, or edge count for CALLERS and CALLEES."
      (documentation 'entry-children 'function)
      "Return a vector of direct callees in a call tree, empty for other queries.")

(defun entry-name (entry)
  "Return the qualified function name, or NIL."
  (function-info-name (entry-function entry)))

(defun entry-source-location (entry)
  "Return the source file and file position of the definition, if known."
  (function-info-source-location (entry-function entry)))

(defun %label (info)
  (or (function-info-name info) (format nil "(lambda #~D)" (function-info-id info))))

(defun %print-entry (entry stream)
  (print-unreadable-object (entry stream :type t)
    (format stream "~A ~D sample~:P" (%label (entry-function entry)) (entry-samples entry))))

(defun %row (table info)
  (or (gethash info table)
      (setf (gethash info table) (%entry info))))

(defun %rank (entries)
  (sort (coerce entries 'vector)
        (lambda (a b)
          (cond ((/= (entry-samples a) (entry-samples b))
                 (> (entry-samples a) (entry-samples b)))
                ((/= (entry-total-samples a) (entry-total-samples b))
                 (> (entry-total-samples a) (entry-total-samples b)))
                (t (< (function-info-id (entry-function a))
                      (function-info-id (entry-function b))))))))

(defun %estimated-leaf (sample threshold-us)
  ;; A loop polls frequently but can go a long time without saving. A
  ;; primitive saves on entry but may take a long time to reach a poll.
  (or (and (eq (sample-state sample) ':active)
           (>= (sample-delay-us sample) threshold-us)
           (sample-saved-function sample))
      (frame-function (aref (sample-frames sample) 0))))

(defun flat (profile &key (state ':active) thread (start 0) end
                        (attribution ':estimated) (threshold-us 20))
  "Return entries ranked by :ESTIMATED or :OBSERVED self samples, and the
number of selected samples. Count recursive frames once per stack in the
observed total. THRESHOLD-US selects the minimum delay to favor a saved
function. The collection itself is never changed."
  (check-type attribution (member :estimated :observed))
  (check-type threshold-us (integer 0))
  (let ((table (make-hash-table :test 'eq))
        (seen (make-hash-table :test 'eq))
        (index 0))
    (flet ((visit (sample)
             (incf index)
             (let ((frames (sample-frames sample)))
               (incf (entry-self-samples (%row table (frame-function (aref frames 0)))))
               (incf (entry-estimated-samples (%row table (%estimated-leaf sample threshold-us))))
               (loop :for frame :across frames :for info = (frame-function frame) :do
                 (unless (eql index (gethash info seen))
                   (setf (gethash info seen) index)
                   (incf (entry-total-samples (%row table info))))))))
      (let ((count (map-samples #'visit profile :state state :thread thread :start start :end end)))
        (values (%rank (loop :for row :being :the :hash-values :of table
                             :do (setf (entry-samples row)
                                       (ecase attribution
                                         (:estimated (entry-estimated-samples row))
                                         (:observed (entry-self-samples row))))
                             :collect row))
                count)))))

(defun hotspots (profile &rest options &key (limit 10) &allow-other-keys)
  "Return at most LIMIT rows with positive self counts, with FLAT's options."
  (check-type limit (integer 0))
  (let ((args (copy-list options)))
    (remf args :limit)
    (let ((rows (apply #'flat profile args)))
      (subseq rows 0 (min limit (or (position 0 rows :key #'entry-samples) (length rows)))))))

(defun call-tree (profile &key (state ':active) thread (start 0) end)
  "Return a vector of observed outermost entries and the sample count.
Each entry's children are ranked by inclusive samples. No callers are inferred."
  (let ((roots '()))
    (labels ((visit (sample)
               (let ((parent nil))
                 (loop :for frame :across (reverse (sample-frames sample))
                       :for info = (frame-function frame)
                       :for siblings = (if parent (entry-children parent) roots)
                       :for row = (find info siblings :key #'entry-function) :do
                   (unless row
                     (setq row (%entry info))
                     (setf (entry-children row) '())
                     (cond (parent (push row (entry-children parent)))
                           (t (push row roots))))
                   (incf (entry-total-samples row))
                   (setq parent row))
                 (incf (entry-self-samples parent))))
             (finish (rows)
               (dolist (row rows)
                 (setf (entry-samples row) (entry-total-samples row)
                       (entry-children row) (finish (entry-children row))))
               (%rank rows)))
      (let ((count (map-samples #'visit profile :state state :thread thread :start start :end end)))
        (values (finish roots) count)))))

(defun %neighbors (profile function step &key (state ':active) thread (start 0) end)
  (let ((table (make-hash-table :test 'eq))
        (seen (make-hash-table :test 'eq))
        (index 0)
        (name (etypecase function
                (function-info nil)
                (string function)
                ((or symbol cons) (%name function)))))
    (flet ((visit (sample)
             (incf index)
             (let ((frames (sample-frames sample)))
               (loop :for i :from 0 :below (length frames)
                     :for j = (+ i step)
                     :for info = (frame-function (aref frames i)) :do
                 (when (and (<= 0 j) (< j (length frames))
                            (or (eq function info) (and name (equal name (%info-name info)))))
                   (let* ((other (frame-function (aref frames j)))
                          (row (%row table other)))
                     (unless (eql index (gethash other seen))
                       (setf (gethash other seen) index)
                       (incf (entry-samples row))
                       (incf (entry-total-samples row))
                       (when (zerop j) (incf (entry-self-samples row))))))))))
      (map-samples #'visit profile :state state :thread thread :start start :end end))
    (%rank (loop :for row :being :the :hash-values :of table :collect row))))

(defun callers (profile function &rest filters)
  "Rank direct callers by stacks containing the edge. FUNCTION is a
FUNCTION-INFO, Lisp name or qualified name string. Filters are as for MAP-SAMPLES,
defaulting to active stacks."
  (apply #'%neighbors profile function 1 filters))

(defun callees (profile function &rest filters)
  "Like CALLERS, for direct callees."
  (apply #'%neighbors profile function -1 filters))

;;;; Comparisons

(defstruct (comparison (:constructor %comparison (before after changes))
                       (:copier nil) (:print-object %print-comparison))
  "Two profiles and the changes in their functions' shares of self samples."
  before after changes)

(defun %print-comparison (comparison stream)
  (print-unreadable-object (comparison stream :type t)
    (format stream "~,3F -> ~,3F s, ~D entries"
            (profile-elapsed (comparison-before comparison))
            (profile-elapsed (comparison-after comparison))
            (length (comparison-changes comparison)))))

(defstruct (change (:constructor %change (before after before-share after-share)) (:copier nil))
  "The entries and sample shares for one function in a comparison."
  before after before-share after-share)

(setf (documentation 'comparison-before 'function) "Return the first profile passed to COMPARE."
      (documentation 'comparison-after 'function) "Return the second profile passed to COMPARE."
      (documentation 'comparison-changes 'function)
      "Return a vector of changes in descending order of absolute difference in sample share."
      (documentation 'change-before 'function)
      "Return the entry in the first profile, or NIL if unmatched on that side."
      (documentation 'change-after 'function)
      "Return the entry in the second profile, or NIL if unmatched on that side."
      (documentation 'change-before-share 'function)
      "Return the fraction of selected samples in the first run, or NIL for an empty selection."
      (documentation 'change-after-share 'function)
      "Return the fraction of selected samples in the second run, or NIL for an empty selection.")

(defun change-delta (change)
  "Return the difference in sample shares (after minus before), or NIL if
either selection had no samples."
  (when (and (change-before-share change) (change-after-share change))
    (- (change-after-share change) (change-before-share change))))

(defun %match-key (entry same-capture)
  ;; Don't match anonymous functions or uninterned names by accident.
  (let ((info (entry-function entry)))
    (cond (same-capture (function-info-id info))
          ((and (%info-name info) (%info-package info))
           (list (%info-name info) (%info-file info))))))

(defun %index (rows same-capture)
  (let ((table (make-hash-table :test 'equal)))
    (loop :for row :across rows :for key = (%match-key row same-capture)
          :when key :do (push row (gethash key table)))
    table))

(defun %same-capture-p (before after)
  ;; Re-reading a profile preserves even anonymous IDs. EQUALP alone
  ;; ignores case in the names and source paths.
  (or (eq before after)
      (and (equalp before after)
           (every (lambda (a b)
                    (and (equal (%info-name a) (%info-name b))
                         (equal (%info-file a) (%info-file b))))
                  (profile-infos before) (profile-infos after)))))

(defun compare (before after &rest options)
  "Compare self sample shares with FLAT's options. Match unique names in
the same source file, not profile-local IDs. Leave ambiguous definitions
and anonymous functions separate. Changes are ordered by absolute delta."
  (multiple-value-bind (old n) (apply #'flat before options)
    (multiple-value-bind (new m) (apply #'flat after options)
      (let* ((same (%same-capture-p before after))
             (left (%index old same))
             (right (%index new same))
             (used (make-hash-table :test 'eq))
             (changes '()))
        (flet ((add (a b)
                 (push (%change a b (when (plusp n) (/ (if a (entry-samples a) 0) n))
                                    (when (plusp m) (/ (if b (entry-samples b) 0) m)))
                       changes)))
          (loop :for row :across old :for key = (%match-key row same)
                :for candidates = (gethash key right)
                :for match = (and (null (cdr (gethash key left))) (null (cdr candidates))
                                  (first candidates)) :do
            (when match (setf (gethash match used) t))
            (add row match))
          (loop :for row :across new :unless (gethash row used) :do (add nil row)))
        (%comparison before after
                     (coerce (stable-sort (nreverse changes) #'>
                                          :key (lambda (row) (abs (or (change-delta row) 0))))
                             'vector))))))

;;;; Text reports

(defun print-report (profile &key (stream *standard-output*) (limit 15) (type ':flat)
                               (state ':active) thread (start 0) end
                               (attribution ':estimated) (threshold-us 20))
  "Print up to LIMIT rows of a :FLAT or observed :GRAPH report. NIL means all rows."
  (check-type limit (or null (integer 0)))
  (multiple-value-bind (rows count)
      (ecase type
        (:flat (flat profile :attribution attribution :threshold-us threshold-us
                             :state state :thread thread :start start :end end))
        (:graph (call-tree profile :state state :thread thread :start start :end end)))
    (format stream "~&~,3F s (~,3F s GC), ~D sample~:P (~A)~:[~; (full)~]~%"
            (profile-elapsed profile) (profile-gc-time profile) count state (profile-full-p profile))
    (format stream "~D late, ~D dropped snapshots; ~D truncated stacks.~%"
            (profile-late profile) (profile-dropped profile) (profile-truncated profile))
    (let ((scale (/ 100d0 (max 1 count)))
          (shown 0))
      (ecase type
        (:flat
         (format stream "Est. self   Samples  Stop self  On stack  Function (ranked by ~A self)~%"
                 attribution)
         (loop :for row :across rows :repeat (or limit (length rows)) :do
           (format stream "~8,2F%  ~8D  ~8,2F%  ~7,2F%  ~A~%"
                   (* scale (entry-estimated-samples row)) (entry-samples row)
                   (* scale (entry-self-samples row)) (* scale (entry-total-samples row))
                   (%label (entry-function row)))))
        (:graph
         (format stream "   Self    Total  Function~%")
         (labels ((walk (children indent)
                    (loop :for row :across children :until (and limit (>= shown limit)) :do
                      (incf shown)
                      (format stream "~6,2F%  ~6,2F%  ~V@T~A~%"
                              (* scale (entry-self-samples row)) (* scale (entry-total-samples row))
                              indent (%label (entry-function row)))
                      (walk (entry-children row) (+ indent 2)))))
           (walk rows 0))))))
  (values))

(defun print-comparison (comparison &key (stream *standard-output*) (limit 15))
  "Print elapsed and GC times and changes in self share in percentage points."
  (check-type limit (or null (integer 0)))
  (let ((before (comparison-before comparison))
        (after (comparison-after comparison))
        (rows (comparison-changes comparison)))
    (format stream "~&Elapsed: ~,3F -> ~,3F s; GC: ~,3F -> ~,3F s~%"
            (profile-elapsed before) (profile-elapsed after)
            (profile-gc-time before) (profile-gc-time after))
    (format stream " Before %   After %  Delta (pp)  Function~%")
    (flet ((percent (value)
             (if value (format nil "~,2F" (* 100 value)) "n/a")))
      (loop :for row :across rows :repeat (or limit (length rows)) :do
        (format stream "~9@A  ~8@A  ~10@A  ~A~A~%"
                (percent (change-before-share row)) (percent (change-after-share row))
                (percent (change-delta row))
                (%label (entry-function (or (change-before row) (change-after row))))
                (cond ((null (change-before row)) " (new)")
                      ((null (change-after row)) " (gone)")
                      (t ""))))))
  (values))

;;;; Native files

;; MPRF, version, counters, descriptions, stack links, samples. Unsigned
;; base-128 integers, low group first. Optional lengths and source positions
;; are biased by one, leaving zero for NIL. No Lisp reader or package lookup.
(define-condition invalid-profile (file-error)
  ((reason :initarg :reason :reader %reason))
  (:documentation "LOAD-PROFILE found a malformed profile or an unsupported file version.")
  (:report (lambda (condition stream)
             (format stream "Invalid profile ~A: ~A."
                     (file-error-pathname condition) (%reason condition)))))

(defun save-profile (profile path)
  "Write PROFILE to PATH as a versioned binary file. Return the pathname."
  (check-type profile profile)
  (with-open-file (out path :direction ':output :if-exists ':supersede
                            :element-type '(unsigned-byte 8))
    (labels ((uint (value)
               (loop :while (>= value 128) :do
                 (write-byte (logior 128 (logand value 127)) out)
                 (setq value (ash value -7)))
               (write-byte value out))
             (text (string)
               (cond (string
                      (let ((bytes (miser-ext:string-to-octets string)))
                        (uint (1+ (length bytes)))
                        (write-sequence bytes out)))
                     (t (uint 0))))
             (words (vector)
               (uint (length vector))
               (map nil #'uint vector)))
      (map nil (lambda (c) (uint (char-code c))) "MPRF")
      (uint 1)
      (uint (profile-interval-us profile))
      (uint (profile-max-depth profile))
      (uint (profile-max-samples profile))
      (uint (profile-elapsed-us profile))
      (uint (profile-gc-us profile))
      (uint (profile-snapshots profile))
      (uint (profile-late profile))
      (uint (profile-dropped profile))
      (uint (profile-truncated profile))
      (uint (length (profile-infos profile)))
      (loop :for info :across (profile-infos profile) :do
        (text (%info-name info))
        (text (%info-package info))
        (text (%info-file info))
        (uint (1+ (or (%info-position info) -1))))
      (words (profile-links profile))
      (words (profile-data profile))))
  (truename path))

(defun %validate (profile path)
  (let* ((functions (length (profile-infos profile)))
         (links (profile-links profile))
         (stacks (truncate (length links) 3))
         (depths (make-array (1+ stacks) :element-type '(unsigned-byte 32) :initial-element 0))
         (data (profile-data profile))
         (time 0)
         (snapshot 0)
         (truncated 0))
    (unless (and (plusp (profile-interval-us profile))
                 (plusp (profile-max-depth profile))
                 (plusp (profile-max-samples profile))
                 (<= (profile-sample-count profile) (profile-max-samples profile))
                 (<= (profile-late profile) (profile-snapshots profile)))
      (error 'invalid-profile :pathname path :reason "invalid recording counters"))
    (loop :for i :from 0 :below (length links) :by 3 :for id :from 1
          :for parent = (aref links i) :do
      (unless (and (< parent id) (< (aref depths parent) (profile-max-depth profile))
                   (<= 1 (aref links (+ i 1)) functions))
        (error 'invalid-profile :pathname path :reason "invalid stack link"))
      (setf (aref depths id) (1+ (aref depths parent))))
    (loop :for i :from 0 :below (length data) :by +sample-width+ :do
      (unless (and (<= (max 1 snapshot) (aref data i) (profile-snapshots profile))
                   (<= time (aref data (+ i 1)) (profile-elapsed-us profile))
                   (plusp (aref data (+ i 2)))
                   (< (aref data (+ i 3)) 4)
                   (<= 1 (aref data (+ i 4)) stacks)
                   (<= (aref data (+ i 5)) functions)
                   (or (/= snapshot (aref data i)) (= time (aref data (+ i 1))))
                   (or (not (logbitp 1 (aref data (+ i 3))))
                       (= (aref depths (aref data (+ i 4))) (profile-max-depth profile))))
        (error 'invalid-profile :pathname path :reason "invalid sample"))
      (when (logbitp 1 (aref data (+ i 3))) (incf truncated))
      (setq snapshot (aref data i) time (aref data (+ i 1))))
    (unless (= truncated (profile-truncated profile))
      (error 'invalid-profile :pathname path :reason "invalid truncation count")))
  profile)

(defun load-profile (path)
  "Read a native profile from PATH. No recorded code or packages need be loaded."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((remaining (file-length in)))
      (labels ((invalid (reason)
                 (error 'invalid-profile :pathname path :reason reason))
               (uint ()
                 (loop :with n = 0 :for shift :from 0 :by 7
                       :for b = (read-byte in nil) :do
                   (unless b (invalid "unexpected end of file"))
                   (decf remaining)
                   (when (and (= shift 63) (> b 1)) (invalid "oversized integer"))
                   (setq n (logior n (ash (logand b 127) shift)))
                   (when (< b 128) (return n))))
               (size (n)
                 (unless (and (<= n remaining) (< n array-dimension-limit))
                   (invalid "invalid length"))
                 n)
               (text ()
                 (let ((n (uint)))
                   (when (plusp n)
                     (let ((bytes (make-array (size (1- n)) :element-type '(unsigned-byte 8))))
                       (unless (= (read-sequence bytes in) (length bytes))
                         (invalid "short string"))
                       (decf remaining (length bytes))
                       (handler-case (miser-ext:octets-to-string bytes)
                         (error () (invalid "invalid UTF-8")))))))
               (description (id)
                 (let ((name (text)) (package (text)) (file (text)) (position (uint)))
                   (%function id name package file (when (plusp position) (1- position)))))
               (words (width)
                 (let ((n (size (uint))))
                   (unless (zerop (mod n width)) (invalid "incomplete record"))
                   (let ((vector (make-array n :element-type '(unsigned-byte 64))))
                     (dotimes (i n vector)
                       (setf (aref vector i) (uint)))))))
        (unless (every (lambda (c) (= (uint) (char-code c))) "MPRF")
          (invalid "not a Miser profile"))
        (unless (= (uint) 1) (invalid "unknown version"))
        (let* ((interval (uint)) (depth (uint)) (limit (uint))
               (elapsed (uint)) (gc (uint)) (snapshots (uint))
               (late (uint)) (dropped (uint)) (truncated (uint))
               (n (size (uint))))
          (when (> (* n 4) remaining) (invalid "short function table"))
          (let ((infos (make-array n)))
            (dotimes (i n) (setf (svref infos i) (description (1+ i))))
            (let ((links (words 3)) (data (words +sample-width+)))
              (unless (zerop remaining) (invalid "trailing data"))
              (%validate (%make-profile :interval-us interval :max-depth depth :max-samples limit
                                        :elapsed-us elapsed :gc-us gc :snapshots snapshots
                                        :late late :dropped dropped :truncated truncated
                                        :infos infos :links links :data data)
                         path))))))))

;;;; Speedscope

(defun %json-string (string out)
  (write-char #\" out)
  (loop :for c :across string :for code = (char-code c) :do
    (cond ((or (char= c #\") (char= c #\\))
           (write-char #\\ out)
           (write-char c out))
          ((or (< code 32) (<= #xD800 code #xDFFF))
           (format out "\\u~4,'0X" code))
          (t (write-char c out))))
  (write-char #\" out))

(defun write-speedscope (profile path &key (state ':active) thread (start 0) end)
  "Export observed stacks as Speedscope JSON, one track per selected thread.
Weights are sample counts, not elapsed time. Return the pathname."
  (let ((tracks (make-hash-table)))
    (map-samples (lambda (sample)
                   (push (map 'vector (lambda (frame) (1- (function-info-id (frame-function frame))))
                              (reverse (sample-frames sample)))
                         (gethash (sample-thread sample) tracks)))
                 profile :state state :thread thread :start start :end end)
    (with-open-file (out path :direction ':output :if-exists ':supersede :external-format ':utf-8)
      (write-string "{\"$schema\":\"https://www.speedscope.app/file-format-schema.json\"," out)
      (write-string "\"shared\":{\"frames\":[" out)
      (loop :for info :across (profile-functions profile) :for i :from 0 :do
        (unless (zerop i) (write-char #\, out))
        (write-string "{\"name\":" out)
        (%json-string (%label info) out)
        (let ((file (function-info-source-location info)))
          (when file
            (write-string ",\"file\":" out)
            (%json-string file out)))
        (write-char #\} out))
      (write-string "]},\"profiles\":[" out)
      (loop :for id :in (sort (loop :for id :being :the :hash-keys :of tracks :collect id) #'<)
            :for stacks = (reverse (gethash id tracks)) :for i :from 0 :do
        (unless (zerop i) (write-char #\, out))
        (format out "{\"type\":\"sampled\",\"name\":\"Thread ~D\",\"unit\":\"none\"," id)
        (format out "\"startValue\":0,\"endValue\":~D,\"samples\":[" (length stacks))
        (loop :for stack :in stacks :for j :from 0 :do
          (unless (zerop j) (write-char #\, out))
          (write-char #\[ out)
          (loop :for index :across stack :for k :from 0 :do
            (unless (zerop k) (write-char #\, out))
            (format out "~D" index))
          (write-char #\] out))
        (write-string "],\"weights\":[" out)
        (loop :for j :below (length stacks) :do
          (unless (zerop j) (write-char #\, out))
          (write-char #\1 out))
        (write-string "]}" out))
      (write-string "]}" out)))
  (truename path))

(miser-ext:lock-package "MISER-PROF")
(provide "miser-prof")
(provide "MISER-PROF")
