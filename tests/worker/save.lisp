;;;; Save the world that tests/worker/run.js calls.
;;;;
;;;; Run as: build/miser-vm build/miser.mir tests/worker/save.lisp WORLD LEVEL

(require "miser-fiber")

(defpackage #:worker-test
  (:use #:cl)
  (:export #:echo #:count #:events #:say #:fail #:depth #:recurse #:leave #:abort #:number
           #:host #:host-error #:through-host #:park #:unpark #:other-world
           #:one-thread #:share #:hold #:background #:stop-background #:in-turn
           #:failing-thread #:leaving-thread #:aborting-thread #:thread-host #:thread-hosts
           #:late-host #:late-hold #:late-answer #:thread-say #:time-out #:park-in-thread
           #:unpark-in-thread)
  (:shadow #:count #:abort #:number))

(in-package #:worker-test)

(defvar *count* 0)

(defvar *events* '()
  "What the hooks and cleanups recorded, latest first.")

(defvar *depth* 0
  "Bound by the calls that fail.")

(defun echo (text) text)

(defun hidden (text)
  (declare (ignore text))
  "hidden")

(defun number (text)
  (declare (ignore text))
  42)

(defun count (text)
  (declare (ignore text))
  (princ-to-string (incf *count*)))

(defun events (text)
  (declare (ignore text))
  (prin1-to-string *events*))

(defun say (text)
  (write-line text)
  "")

(defun fail (text)
  (let ((*depth* (+ *depth* 1)))
    (unwind-protect (error "Failed: ~A" text)
      (setq *events* '(:cleanup :init)))))

(defun depth (text)
  (declare (ignore text))
  (princ-to-string *depth*))

(defun recurse (text)
  (concatenate 'string (recurse text) "x"))

(defun leave (text)
  (unwind-protect (miser-sys:exit :code (parse-integer text))
    (setq *events* '(:cleanup :init))))

(defun abort (text)
  (declare (ignore text))
  (miser-sys:exit :abort t))

(defun host (text)
  "Call the host function that the first word of TEXT names with the rest."
  (let ((space (or (position #\Space text) (length text))))
    (miser-sys:host-call (subseq text 0 space)
                         (subseq text (min (length text) (+ space 1))))))

(defun host-error (name)
  "Describe the error of calling the host function NAME."
  (handler-case (miser-sys:host-call name "")
    (miser-sys:host-call-error (condition)
      (format nil "~A: ~A" (miser-sys:host-call-error-name condition) condition))))

(defun through-host (text)
  (miser-sys:host-call "identity" text))

(defvar *parked* '()
  "The suspended fibers, latest first.")

(defun park (text)
  "Start a fiber that suspends itself until UNPARK."
  (unless (miser-fiber:current-fiber)
    (miser-fiber:make-main-fiber :name "main"))
  (let ((fiber (miser-fiber:make-fiber
                (lambda ()
                  (let ((answer (miser-fiber:yield-fiber (format nil "parked ~A" text))))
                    (when (string= text "fail")
                      (error "Failed: ~A" answer))
                    (format nil "done ~A ~A" text answer))))))
    (push fiber *parked*)
    (miser-fiber:resume-fiber fiber)))

(defun unpark (text)
  (miser-fiber:resume-fiber (pop *parked*) text))

(defun other-world (file)
  (miser-exe:run-world file))

;;; For the VM with threads.

(defun in-threads (count function)
  "Call FUNCTION with 0 to COUNT - 1, each in a thread of its own, and return
the list of what it returned."
  (mapcar #'miser-thread:join-thread
          (loop for i below count
                collect (miser-thread:make-thread function :arguments (list i)))))

(defun one-thread (text)
  "Echo TEXT from a thread, or describe why there is none."
  (handler-case (first (in-threads 1 (lambda (i) (declare (ignore i)) text)))
    (error (condition) (princ-to-string condition))))

(defun share (text)
  "Count to 40000 in four threads atomically, and again under a mutex. Then pass
a turn back and forth between two threads 500 times."
  (declare (ignore text))
  (let ((atomic (list 0))
        (locked 0)
        (mutex (miser-thread:make-mutex))
        (ping (miser-thread:make-semaphore))
        (pong (miser-thread:make-semaphore)))
    (in-threads 4 (lambda (i)
                    (declare (ignore i))
                    (dotimes (n 10000)
                      (miser-thread:atomic-incf (car atomic))
                      (miser-thread:with-mutex (mutex)
                        (incf locked)))))
    (format nil "~D ~D ~{~D~^ ~}" (car atomic) locked
            (in-threads 2 (lambda (i)
                            (let ((turns 0))
                              (dotimes (n 500 turns)
                                (when (= i 0)
                                  (miser-thread:signal-semaphore ping))
                                (miser-thread:wait-on-semaphore (if (= i 0) pong ping))
                                (when (= i 1)
                                  (miser-thread:signal-semaphore pong))
                                (incf turns))))))))

(defun hold (text)
  "In each of four threads, hold as many mebibytes as TEXT says, in vectors of
64 KiB, between short-lived lists, and count the vectors that changed."
  (flet ((element (i n)
           (mod (+ i n) 251)))
    (let ((vectors (* 16 (parse-integer text))))
      (format nil "~{~D~^ ~}"
              (in-threads 4 (lambda (i)
                              (loop for vector in (loop for n below vectors
                                                        do (make-list 1000)
                                                        collect (make-array
                                                                 65536
                                                                 :element-type '(unsigned-byte 8)
                                                                 :initial-element (element i n)))
                                    for n from 0
                                    count (find (element i n) vector :test #'/=))))))))

(defvar *background* nil
  "A list of a flag that ends the thread that BACKGROUND started, and the thread.")

(defvar *beats* 0)

(defun background (text)
  "Start a thread that goes on after the call, allocating, unless it runs, and
return how often it has gone round."
  (declare (ignore text))
  (unless *background*
    (let ((stop (list nil)))
      (setq *beats* 0
            *background*
            (list stop
                  (miser-thread:make-thread
                   (lambda ()
                     (loop until (car stop)
                           do (make-list 20000)
                              (incf *beats*)
                              (sleep 1/1000))))))))
  (princ-to-string *beats*))

(defun stop-background (text)
  (declare (ignore text))
  (destructuring-bind (stop thread) (shiftf *background* nil)
    (setf (car stop) t)
    (miser-thread:join-thread thread))
  (princ-to-string *beats*))

(defun in-turn (text)
  "Make and join as many threads as TEXT says, one after the other."
  (let ((sum 0))
    (dotimes (n (parse-integer text) (princ-to-string sum))
      (incf sum (first (in-threads 1 #'1+))))))

(defun problem (thread)
  "Wait for THREAD, and say how it ended."
  (handler-case (princ-to-string (miser-thread:join-thread thread))
    (miser-thread:join-thread-error (condition)
      (prin1-to-string (miser-thread:join-thread-problem condition)))))

(defun failing-thread (text)
  "Return how a thread ended that signals an error, and how one beside it did."
  (let* ((semaphore (miser-thread:make-semaphore))
         (other (miser-thread:make-thread (lambda ()
                                            (miser-thread:wait-on-semaphore semaphore)
                                            "finished")))
         (failing (miser-thread:make-thread (lambda ()
                                              (unwind-protect (error "Failed: ~A" text)
                                                (push ':cleanup *events*))))))
    (let ((problem (problem failing)))
      (miser-thread:signal-semaphore semaphore)
      (format nil "~A ~A" problem (problem other)))))

(defun leaving-thread (text)
  (problem (miser-thread:make-thread (lambda () (miser-sys:exit :code (parse-integer text))))))

(defun aborting-thread (text)
  "Start a thread that ends the program, during the call or after it."
  (let ((thread (miser-thread:make-thread (lambda ()
                                            (when (string= text "later")
                                              (sleep 1/20))
                                            (miser-sys:exit :abort t :code 4)))))
    (if (string= text "later") "started" (problem thread))))

(defun thread-host (text)
  "HOST, in a thread."
  (first (in-threads 1 (lambda (i)
                         (declare (ignore i))
                         (handler-case (host text)
                           (miser-sys:host-call-error (condition) (princ-to-string condition)))))))

(defun thread-hosts (text)
  "Call the host function COUNT 200 times in each of four threads, while they and
this one allocate, and return the sum of its answers."
  (declare (ignore text))
  (flet ((call (i)
           (loop for n below 200
                 for text = (format nil "~D ~D" i n)
                 do (make-list 2000)
                    (assert (string= text (miser-sys:host-call "identity" text)))
                 sum (parse-integer (miser-sys:host-call "count" "")))))
    (let ((threads (loop for i below 4
                         collect (miser-thread:make-thread #'call :arguments (list i)))))
      (princ-to-string (reduce #'+ threads :key #'miser-thread:join-thread
                                           :initial-value (call 4))))))

(defvar *late* nil)

(defun late-host (text)
  "Start a thread that calls the host function TEXT once the call has returned."
  (setq *late* nil)
  (miser-thread:make-thread (lambda ()
                              (sleep 1/20)
                              (setq *late*
                                    (handler-case (host text)
                                      (miser-sys:host-call-error (condition)
                                        (princ-to-string condition))))))
  "started")

(defun late-hold (text)
  "HOLD, in a thread that starts once the call has returned."
  (setq *late* nil)
  (miser-thread:make-thread (lambda ()
                              (sleep 1/20)
                              (setq *late* (hold text))))
  "started")

(defun late-answer (text)
  (declare (ignore text))
  (or *late* ""))

(defun thread-say (text)
  "Write a line from a thread."
  (first (in-threads 1 (lambda (i)
                         (declare (ignore i))
                         (write-line text)
                         (finish-output)
                         ""))))

(defun time-out (text)
  "Wait for what never comes, in a thread, until the time is up."
  (declare (ignore text))
  (first (in-threads 1 (lambda (i)
                         (declare (ignore i))
                         (handler-case
                             (miser-thread:with-timeout 1/20
                               (miser-thread:wait-on-semaphore (miser-thread:make-semaphore)))
                           (miser-thread:timeout () "timed out"))))))

(defvar *turn* (miser-thread:make-semaphore))

(defvar *thread-with-fiber* nil)

(defun park-in-thread (text)
  "Start a thread that parks a fiber of its own, and waits for UNPARK-IN-THREAD."
  (let ((ready (miser-thread:make-semaphore)))
    (setq *thread-with-fiber*
          (miser-thread:make-thread
           (lambda ()
             (miser-fiber:make-main-fiber :name "thread")
             (let ((fiber (miser-fiber:make-fiber
                           (lambda ()
                             (format nil "~A ~A" text (miser-fiber:yield-fiber nil))))))
               (miser-fiber:resume-fiber fiber)
               (miser-thread:signal-semaphore ready)
               (miser-thread:wait-on-semaphore *turn*)
               (miser-fiber:resume-fiber fiber "resumed")))))
    (miser-thread:wait-on-semaphore ready)
    "parked"))

(defun unpark-in-thread (text)
  (declare (ignore text))
  (miser-thread:signal-semaphore *turn*)
  (miser-thread:join-thread *thread-with-fiber*))

(push (lambda () (push ':init *events*)) miser-sys:*init-hooks*)
(push (lambda () (push ':exit *events*)) miser-sys:*exit-hooks*)

(destructuring-bind (world level) (miser-sys:program-arguments)
  (miser-exe:save-the-world world
                            :toplevel (lambda () (write-line "The toplevel ran."))
                            :level (parse-integer level)
                            :keep-packages '("WORKER-TEST")
                            :run-hooks nil
                            :exit t))
