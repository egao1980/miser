(defpackage #:miser-internal/threads/threads
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/kernel/traps #:trap-handler #:set-trap-handler)
  (:import-from #:miser-internal/kernel/system #:*other-threads-hook* #:*system-init-functions*)
  (:import-from #:miser-internal/kernel/setf #:vm-root)
  (:import-from #:miser-internal/kernel/defstruct
                #:layout-of #:layout-parent #:layout-slots
                #:slot-description-index #:slot-description-read-only #:slot-description-accessor)
  #-miser-no-clos
  (:import-from #:miser-internal/clos/storage #:instance-kind #:raw-slots)
  #-miser-no-clos
  (:import-from #:miser-internal/clos/metaobjects
                #:current-wrapper #:wrapper-slots #:s-name #:s-allocation #:s-location)
  (:import-from #:miser-internal/kernel/hash-tables #:run-pending-finalizers #:published)
  (:import-from #:miser-sys #:exit)
  (:import-from #:miser-thread
                #:thread #:threadp #:thread-name #:thread-alive-p #:*current-thread*
                #:main-thread #:main-thread-p #:list-all-threads #:make-thread
                #:join-thread #:thread-yield #:interrupt-thread #:terminate-thread
                #:abort-thread #:thread-error #:thread-error-thread #:join-thread-error
                #:join-thread-problem #:interrupt-thread-error #:mutex #:mutexp
                #:make-mutex #:mutex-name #:mutex-owner #:grab-mutex
                #:release-mutex #:holding-mutex-p #:with-mutex #:with-recursive-lock
                #:waitqueue #:make-waitqueue #:waitqueue-name #:condition-wait
                #:condition-notify #:condition-broadcast #:semaphore #:semaphorep
                #:make-semaphore #:semaphore-name #:semaphore-count #:signal-semaphore
                #:wait-on-semaphore #:try-semaphore
                #:with-timeout #:timeout #:timeout-seconds
                #:compare-and-swap #:atomic-incf #:atomic-decf
                #:without-interrupts #:with-interrupts #:allow-with-interrupts
                #:with-local-interrupts)
  (:documentation
   "Threads: threads, mutexes, condition variables, and semaphores, made of the
VM's threads, PARK and UNPARK, and compare-and-swap, and the atomic updates
of places, COMPARE-AND-SWAP, ATOMIC-INCF, and ATOMIC-DECF. Special bindings
are already per thread in the VM.

A mutex is a word that holds NIL or its owner, which a thread takes with
compare-and-swap, parking while another thread holds it. A condition variable
is a counter that waiters park on and notifiers increment. A semaphore is a
count that waiters decrease with compare-and-swap. A thread's state word,
which JOIN-THREAD parks on, is :RUNNING until it ends, :FINISHED or :ABORTED.
The VM's thread is joined exactly once, when JOIN-THREAD first succeeds or
when MAKE-THREAD reaps the threads that ended, so threads need not be joined.
Timeouts are in seconds."))

(in-package #:miser-internal/threads/threads)

;;;; Words

;;; Compare-and-swap and PARK address the words of an object from its header,
;;; so the first slot of a structure is word 2, after the header and layout.
;;; Adding zero reads a counter atomically.

(defun %deadline (timeout)
  "Return the internal real time at which TIMEOUT seconds from now end, or NIL
if TIMEOUT is."
  (and timeout (+ (get-internal-real-time) (round (* timeout internal-time-units-per-second)))))

(defun %park (object index expected deadline)
  "Wait while word INDEX of OBJECT is EXPECTED, until it is unparked or
DEADLINE passes. Return NIL if DEADLINE passed, else T, which can also happen
for no reason."
  (cond ((null deadline) (%primitive 'park object index expected nil))
        (t (let ((left (- deadline (get-internal-real-time))))
             (and (> left 0)
                  (%primitive 'park object index expected left))))))

(defmacro %push-atomically (item symbol)
  "Push ITEM onto the global value of SYMBOL, a list, with compare-and-swap."
  (let ((old (gensym "OLD")))
    `(loop
       (let ((,old ,symbol))
         (when (eq (%primitive 'cas-symbol-value ',symbol ,old (cons ,item ,old)) ,old)
           (return))))))

;;;; Threads

(defstruct (thread (:constructor %make-thread (name &optional id ready))
                   (:predicate threadp)
                   (:copier nil)
                   (:print-object %print-thread))
  "A thread of the program."
  (state ':running)
  (interrupts '())
  (joined nil)
  (name nil :read-only t)
  (id nil)
  (values '())
  (ready nil)
  (deferred nil))

(%set-documentation 'threadp 'function (%cold-string "True if OBJECT is a thread."))
(%set-documentation 'thread-name 'function
                    (%cold-string "Return the name of INSTANCE, a thread, as MAKE-THREAD gave it."))

(defconstant +thread-state+ 2)
(defconstant +thread-interrupts+ 3)
(defconstant +thread-joined+ 4)

(defun %print-thread (thread stream)
  (print-unreadable-object (thread stream :type t :identity t)
    (format stream "~S ~A" (thread-name thread) (string-downcase (thread-state thread)))))

(defvar *main-thread* (%make-thread "main thread" (%primitive 'current-thread) t)
  "The thread that started the program.")

(defvar *current-thread* *main-thread*
  "The thread that is running. Each thread binds it.")

(defvar *all-threads* (list *main-thread*)
  "The threads that have not ended.")

(defvar *ended* '()
  "The threads that ended and that the VM has not yet joined.")

(define-condition thread-error (error)
  ((thread :initarg :thread :reader thread-error-thread))
  (:documentation "An error that concerns a thread."))

(define-condition join-thread-error (thread-error)
  ((problem :initarg :problem :reader join-thread-problem))
  (:report (lambda (condition stream)
             (format stream "Joining ~S failed: ~A." (thread-error-thread condition)
                     (string-downcase (join-thread-problem condition)))))
  (:documentation "Signaled when a thread cannot be joined, with a problem of
:TIMEOUT, :ABORT, or :SELF-JOIN."))

(define-condition interrupt-thread-error (thread-error) ()
  (:report (lambda (condition stream)
             (format stream "~S cannot be interrupted, since it has ended."
                     (thread-error-thread condition))))
  (:documentation "Signaled when the thread to interrupt has ended."))

(%set-documentation 'thread-error-thread 'function
                    (%cold-string "Return the thread that OBJECT, a THREAD-ERROR, concerns."))
(%set-documentation 'join-thread-problem 'function
                    (%cold-string "Return why joining a thread failed, for OBJECT, a JOIN-THREAD-ERROR:
:TIMEOUT, :ABORT, or :SELF-JOIN."))

(defun main-thread ()
  "Return the thread that started the program."
  *main-thread*)

(defun main-thread-p (&optional (thread *current-thread*))
  "True if THREAD is the thread that started the program."
  (eq thread *main-thread*))

(defun %check-thread (thread)
  (unless (threadp thread)
    (error 'type-error :datum thread :expected-type 'thread)))

(defun thread-alive-p (thread)
  "True if THREAD has not ended."
  (%check-thread thread)
  (eq (%primitive 'compare-and-swap thread +thread-state+ ':running ':running) ':running))

(defun list-all-threads ()
  "Return a fresh list of the threads that have not ended."
  (copy-list (published *all-threads*)))

(defun %remove-thread (thread)
  (loop
    (let ((old (published *all-threads*)))
      (when (eq (%primitive 'cas-symbol-value '*all-threads* old (remove thread old)) old)
        (return)))))

(defun %join (thread)
  "Release the VM's thread of THREAD, which has ended or is ending, unless that
was done, and return true; or return NIL if the VM cannot release it yet, so
that it can be tried again."
  (loop
    (case (%primitive 'compare-and-swap thread +thread-joined+ nil ':joining)
      ((nil)
       (let ((joined (and (thread-id thread)
                          (eq (%primitive 'join-thread (thread-id thread)) t))))
         (%primitive 'compare-and-swap thread +thread-joined+ ':joining joined)
         (return joined)))
      ((t) (return t))
      ;; Another thread is releasing it, and may fail to.
      (otherwise (thread-yield)))))

(defun %reap ()
  "Release the VM's threads of the threads that ended, keeping those it cannot
release yet for the next time."
  (let ((ended *ended*))
    (when (and ended (eq (%primitive 'cas-symbol-value '*ended* ended '()) ended))
      (dolist (thread ended)
        (unless (%join thread)
          (%push-atomically thread *ended*))))))

(defun %run (thread function arguments)
  "Call FUNCTION on ARGUMENTS as the body of THREAD, and record how it ended.
THREAD is among the threads that ended before it leaves *ALL-THREADS*, and
before it stops being alive, so that a thread that is not alive can always be
joined."
  ;; THREAD records its VM thread before it can end, which MAKE-THREAD might
  ;; not have done yet.
  (setf (thread-id thread) (%primitive 'current-thread))
  (let ((*current-thread* thread)
        (state ':aborted))
    (unwind-protect
         (catch '%abort-thread
           (with-simple-restart (abort "Terminate ~S." thread)
             (setf (thread-ready thread) t)
             (%run-interrupts thread)
             (%run-due-finalizers)
             (setf (thread-values thread) (multiple-value-list (apply function arguments)))
             (setq state ':finished)))
      (%push-atomically thread *ended*)
      (%remove-thread thread)
      (%primitive 'compare-and-swap thread +thread-state+ ':running state)
      (%primitive 'unpark thread +thread-state+))))

(defun make-thread (function &key name arguments)
  "Start a thread that calls FUNCTION with ARGUMENTS, a list, and return it.
The thread has its own special bindings, and sees the global values of the
variables it does not bind."
  (%reap)
  (let ((thread (%make-thread name)))
    (%push-atomically thread *all-threads*)
    (let ((id (%primitive 'make-thread (lambda () (%run thread function arguments)))))
      (when (< id 0)
        ;; The thread never ran: it was aborted, and has nothing to join.
        (setf (thread-joined thread) t)
        (%remove-thread thread)
        (%primitive 'compare-and-swap thread +thread-state+ ':running ':aborted)
        (%primitive 'unpark thread +thread-state+)
        (error "A thread cannot be made: ~A" (%primitive 'os-error-message id)))
      (setf (thread-id thread) id)
      thread)))

(defun join-thread (thread &key (default nil default-p) timeout)
  "Wait until THREAD ends, for at most TIMEOUT seconds if it is given, and
return the values of its function. If it was aborted or the time ran out,
return DEFAULT if it is given, or else signal JOIN-THREAD-ERROR."
  (flet ((fail (problem)
           (cond (default-p (return-from join-thread default))
                 (t (error 'join-thread-error :thread thread :problem problem)))))
    (when (eq thread *current-thread*)
      (fail ':self-join))
    (let ((deadline (%deadline timeout)))
      (loop
        (unless (thread-alive-p thread)
          (return))
        (unless (%park thread +thread-state+ ':running deadline)
          (fail ':timeout))))
    (%join thread)
    (cond ((eq (thread-state thread) ':finished) (values-list (thread-values thread)))
          (t (fail ':abort)))))

(defun thread-yield ()
  "Let other threads run."
  (%primitive 'thread-yield))

(defun interrupt-thread (thread function)
  "Make THREAD call FUNCTION, a function of no arguments, at its next
safepoint, and return T."
  (loop
    (let ((old (thread-interrupts thread)))
      (when (eq (%primitive 'compare-and-swap thread +thread-interrupts+ old (cons function old)) old)
        (return))))
  (loop
    (unless (thread-alive-p thread)
      (error 'interrupt-thread-error :thread thread))
    (when (thread-id thread)
      (return))
    (thread-yield))
  (unless (%primitive 'interrupt-thread (thread-id thread))
    (error 'interrupt-thread-error :thread thread))
  t)

(defun abort-thread (&key allow-exit)
  "End the current thread, unwinding its stack. In the main thread, exit
instead if ALLOW-EXIT, or else signal an error."
  (cond ((not (main-thread-p)) (throw '%abort-thread nil))
        (allow-exit (exit :code 1))
        (t (error "The main thread cannot be aborted."))))

(defun terminate-thread (thread)
  "Make THREAD abort at its next safepoint."
  (interrupt-thread thread 'abort-thread))

(defvar *interactive-interrupt* (trap-handler 'interrupt)
  "The handler of the INTERRUPT trap for when no function waits to be called,
which handles Ctrl-C.")

(defun %run-interrupts (thread)
  "Call the functions that INTERRUPT-THREAD left for THREAD, in the order they
were left, and return true if there were any."
  (loop
    (let ((functions (thread-interrupts thread)))
      (when (eq (%primitive 'compare-and-swap thread +thread-interrupts+ functions '()) functions)
        (dolist (function (reverse functions))
          (funcall function))
        (return functions)))))

(defvar *interrupts-enabled* t
  "True if interrupts are handled when they arrive, and NIL within
WITHOUT-INTERRUPTS, which defers them.")

(defvar *allow-with-interrupts* t
  "True if WITH-INTERRUPTS may enable interrupts.")

(defun %take-interrupt (thread cause)
  "Call the functions that INTERRUPT-THREAD left for THREAD, and then handle
Ctrl-C if CAUSE is :CTRL-C, or if it is T, for an interrupt whose cause the VM
did not tell, and there were no functions."
  (let ((ran (%run-interrupts thread)))
    (when (or (eq cause ':ctrl-c) (and (eq cause t) (not ran)))
      (funcall *interactive-interrupt*))))

(defun %merge-causes (cause other)
  "Return the cause of an interrupt for two, CAUSE and OTHER, either of which
can be NIL for none: :CTRL-C if either is, else T if either is, else
:FUNCTIONS if either is, else NIL."
  (cond ((or (eq cause ':ctrl-c) (eq other ':ctrl-c)) ':ctrl-c)
        ((or (eq cause t) (eq other t)) t)
        ((or cause other) ':functions)))

(defun %interrupt (&optional (ctrl-c nil ctrl-c-p))
  "Handle the INTERRUPT trap, for INTERRUPT-THREAD and, if CTRL-C, Ctrl-C, unless
interrupts are deferred; then record its cause, to handle it when they are
enabled. A VM that does not pass CTRL-C leaves its cause to be inferred. The
thread is found by its VM id, since it can be interrupted before it binds
*CURRENT-THREAD*; until it is ready, it ignores the trap and later calls the
functions itself. With interrupts enabled, the trap also handles what was
deferred, which WITHOUT-INTERRUPTS leaves to it when its body exits."
  (let ((thread (find (%primitive 'current-thread) (published *all-threads*) :key 'thread-id))
        (cause (cond ((not ctrl-c-p) t)
                     (ctrl-c ':ctrl-c)
                     (t ':functions))))
    (cond ((or (null thread) (not (thread-ready thread))) nil)
          ((not *interrupts-enabled*)
           (setf (thread-deferred thread) (%merge-causes (thread-deferred thread) cause)))
          (t (%run-deferred thread cause))))
  nil)

(defun %run-deferred (&optional (thread *current-thread*) cause)
  "Run the finalizers that a thread deferred, and handle the interrupts that
arrived while THREAD, the current thread, deferred them, together with one of
CAUSE, if it is not NIL."
  (%run-due-finalizers)
  (let ((deferred (thread-deferred thread)))
    (when deferred
      (setf (thread-deferred thread) nil))
    (let ((cause (%merge-causes deferred cause)))
      (when cause
        (%take-interrupt thread cause)))))

(defvar *finalizers-due* nil
  "True if a thread deferred running the finalizers of the objects that died.")

(defun %run-due-finalizers ()
  "Run the finalizers that a thread deferred, if any."
  (when *finalizers-due*
    (setq *finalizers-due* nil)
    (run-pending-finalizers)))

(defun %rearm-deferred ()
  "Make the current thread, whose interrupts are enabled again, take the
interrupts that it deferred, and run the finalizers that came due, at its
next safepoint, which is once no cleanup runs."
  (let ((thread *current-thread*))
    (when (or (thread-deferred thread) *finalizers-due*)
      (%primitive 'interrupt-thread (thread-id thread)))))

(defun %finalizers-pending ()
  "Run the finalizers of the objects that died, unless the current thread is not
ready or defers interrupts; then it, or another thread, runs them when it next
enables interrupts or starts."
  (let ((thread (find (%primitive 'current-thread) (published *all-threads*) :key 'thread-id)))
    (cond ((and thread (thread-ready thread) *interrupts-enabled*) (run-pending-finalizers))
          (t (setq *finalizers-due* t))))
  nil)

(set-trap-handler 'finalizers-pending '%finalizers-pending)

(defmacro without-interrupts (&body body)
  "Evaluate BODY with interrupts deferred until it ends, and return its values.
Within it, WITH-LOCAL-INTERRUPTS evaluates forms with interrupts enabled again,
and so does WITH-INTERRUPTS within ALLOW-WITH-INTERRUPTS, if they were enabled
outside. However BODY ends, if interrupts were enabled outside, what was
deferred is handled once it has ended."
  (let ((outer (gensym "OUTER")))
    `(let ((,outer *interrupts-enabled*))
       (unwind-protect
            (macrolet ((allow-with-interrupts (&body forms)
                         (list* 'let (list (list '*allow-with-interrupts* ',outer)) forms))
                       (with-local-interrupts (&body forms)
                         (list* 'let* (list (list '*allow-with-interrupts* ',outer)
                                            (list '*interrupts-enabled* ',outer))
                                (list 'when ',outer '(%run-deferred))
                                forms)))
              (let ((*interrupts-enabled* nil)
                    (*allow-with-interrupts* nil))
                ,@body))
         (when ,outer
           (%rearm-deferred))))))

(defmacro allow-with-interrupts (&body body)
  "Within WITHOUT-INTERRUPTS, evaluate BODY so that WITH-INTERRUPTS may enable
interrupts."
  (declare (ignore body))
  (error "~S is valid only within ~S." 'allow-with-interrupts 'without-interrupts))

(defmacro with-local-interrupts (&body body)
  "Within WITHOUT-INTERRUPTS, evaluate BODY with interrupts enabled again."
  (declare (ignore body))
  (error "~S is valid only within ~S." 'with-local-interrupts 'without-interrupts))

(defmacro with-interrupts (&body body)
  "Evaluate BODY with interrupts enabled, handling those that were deferred, if
they are allowed, and return its values."
  `(let ((*interrupts-enabled* (or *interrupts-enabled* *allow-with-interrupts*)))
     (when *interrupts-enabled*
       (%run-deferred))
     ,@body))

(set-trap-handler 'interrupt '%interrupt)

;;;; Mutexes

(defstruct (mutex (:constructor make-mutex (&key name))
                  (:predicate mutexp)
                  (:copier nil))
  "A lock that one thread at a time can hold."
  (owner nil)
  (waiters 0)
  (name nil))

(%set-documentation 'mutexp 'function (%cold-string "True if OBJECT is a mutex."))
(%set-documentation 'make-mutex 'function
                    (%cold-string "Return a new mutex, which no thread holds, named NAME."))
(%set-documentation 'mutex-name 'function
                    (%cold-string "Return the name of INSTANCE, a mutex."))
(%set-documentation 'mutex-owner 'function
                    (%cold-string "Return the thread that holds INSTANCE, a mutex, or NIL."))

(defconstant +mutex-owner+ 2)
(defconstant +mutex-waiters+ 3)

(defun holding-mutex-p (mutex)
  "True if the current thread holds MUTEX."
  (eq (mutex-owner mutex) *current-thread*))

(defun grab-mutex (mutex &key (waitp t) timeout)
  "Take MUTEX for the current thread, waiting while another thread holds it if
WAITP, for at most TIMEOUT seconds if it is given. Return true if the thread
took it."
  (let ((self *current-thread*)
        (deadline (%deadline timeout)))
    (when (eq (mutex-owner mutex) self)
      (error "~S is already held by ~S." mutex self))
    (loop
      (let ((owner (%primitive 'compare-and-swap mutex +mutex-owner+ nil self)))
        (cond ((null owner) (return t))
              ((not waitp) (return nil))
              (t (%primitive 'atomic-add mutex +mutex-waiters+ 1)
                 (let ((woken (unwind-protect
                                   ;; Waiting may be interrupted, if allowed.
                                   (with-interrupts (%park mutex +mutex-owner+ owner deadline))
                                (%primitive 'atomic-add mutex +mutex-waiters+ -1))))
                   (unless woken
                     (return nil)))))))))

(defun %wake (mutex)
  "Wake the threads that wait for MUTEX, if there may be any."
  (when (> (%primitive 'atomic-add mutex +mutex-waiters+ 0) 0)
    (%primitive 'unpark mutex +mutex-owner+)))

(defun release-mutex (mutex &key (if-not-owner ':punt))
  "Let MUTEX go, waking the threads that wait for it. If the current thread
does not hold it, IF-NOT-OWNER says what to do: :PUNT nothing, :WARN warn,
:ERROR signal an error, and :FORCE let it go anyway."
  (let ((self *current-thread*))
    (unless (mutexp mutex)
      (error 'type-error :datum mutex :expected-type 'mutex))
    (cond ((eq (%primitive 'compare-and-swap mutex +mutex-owner+ self nil) self) (%wake mutex))
          ((eq if-not-owner ':force)
           (setf (mutex-owner mutex) nil)
           (%wake mutex))
          ((eq if-not-owner ':warn) (warn "~S is not held by ~S." mutex self))
          ((eq if-not-owner ':error) (error "~S is not held by ~S." mutex self))))
  nil)

(defun %call-with-mutex (function mutex waitp timeout)
  "Call FUNCTION holding MUTEX, if GRAB-MUTEX takes it. Interrupts are deferred
from the moment the mutex is taken until FUNCTION is called, and while it is
released, so that an interrupt that unwinds cannot leave it held."
  (let ((taken nil))
    (without-interrupts
      (unwind-protect
           (when (setq taken (allow-with-interrupts
                               (grab-mutex mutex :waitp waitp :timeout timeout)))
             (with-local-interrupts (funcall function)))
        (when taken
          (release-mutex mutex))))))

(defmacro with-mutex ((mutex &key (wait-p t) timeout) &body body)
  "Evaluate BODY holding MUTEX, and return its values, or return NIL without
evaluating it if MUTEX could not be taken, as GRAB-MUTEX says."
  `(%call-with-mutex (lambda () ,@body) ,mutex ,wait-p ,timeout))

(defmacro with-recursive-lock ((mutex &key (wait-p t) timeout) &body body)
  "Like WITH-MUTEX, except that if the current thread holds MUTEX already, just
evaluate BODY."
  (let ((function (gensym "FUNCTION"))
        (lock (gensym "MUTEX")))
    `(let ((,function (lambda () ,@body))
           (,lock ,mutex))
       (cond ((holding-mutex-p ,lock) (funcall ,function))
             (t (%call-with-mutex ,function ,lock ,wait-p ,timeout))))))

;;;; Condition variables

(defstruct (waitqueue (:constructor make-waitqueue (&key name))
                      (:copier nil))
  "A condition variable, which threads wait on until another notifies them."
  (counter 0)
  (name nil))

(%set-documentation 'make-waitqueue 'function
                    (%cold-string "Return a new condition variable named NAME."))
(%set-documentation 'waitqueue-name 'function
                    (%cold-string "Return the name of INSTANCE, a condition variable."))

(defconstant +waitqueue-counter+ 2)

(defun %check-waitqueue (queue)
  (unless (waitqueue-p queue)
    (error 'type-error :datum queue :expected-type 'waitqueue)))

(defun condition-wait (queue mutex &key timeout)
  "Let MUTEX, which the current thread must hold, go, wait on QUEUE until
CONDITION-NOTIFY or CONDITION-BROADCAST, or for no reason, take MUTEX again,
and return T. If TIMEOUT seconds pass first, counting the time to take MUTEX
again, return NIL without it. If an interrupt unwinds out of the wait, MUTEX
is taken again first."
  (%check-waitqueue queue)
  (unless (holding-mutex-p mutex)
    (error "~S is not held by ~S." mutex *current-thread*))
  (let ((deadline (%deadline timeout))
        (counter (%primitive 'atomic-add queue +waitqueue-counter+ 0))
        (released nil))
    (without-interrupts
      (unwind-protect
           (progn
             (release-mutex mutex)
             (setq released t)
             (cond ((and (with-local-interrupts
                           (%park queue +waitqueue-counter+ counter deadline))
                         (allow-with-interrupts
                           (grab-mutex mutex
                                       :timeout (and deadline
                                                     (/ (max 0 (- deadline (get-internal-real-time)))
                                                        internal-time-units-per-second)))))
                    (setq released nil)
                    t)
                   (t (setq released nil)
                      nil)))
        (when released
          (grab-mutex mutex))))))

(defun condition-notify (queue &optional (n 1))
  "Wake at least N of the threads that wait on QUEUE."
  (declare (ignore n))
  (condition-broadcast queue))

(defun condition-broadcast (queue)
  "Wake the threads that wait on QUEUE."
  (%check-waitqueue queue)
  (%primitive 'atomic-add queue +waitqueue-counter+ 1)
  (%primitive 'unpark queue +waitqueue-counter+)
  nil)

;;;; Semaphores

(defstruct (semaphore (:constructor %make-semaphore (name count))
                      (:predicate semaphorep)
                      (:copier nil))
  "A count that threads wait to decrease."
  (count 0)
  (waiters 0)
  (name nil))

(%set-documentation 'semaphorep 'function (%cold-string "True if OBJECT is a semaphore."))
(%set-documentation 'semaphore-name 'function
                    (%cold-string "Return the name of INSTANCE, a semaphore."))
(%set-documentation 'semaphore-count 'function
                    (%cold-string "Return the count of INSTANCE, a semaphore."))

(defconstant +semaphore-count+ 2)
(defconstant +semaphore-waiters+ 3)

(deftype %semaphore-count ()
  "The type of the count of a semaphore."
  `(integer 0 ,most-positive-fixnum))

(defun %check-semaphore (semaphore n)
  "Signal a TYPE-ERROR unless SEMAPHORE is a semaphore and N a positive
integer."
  (unless (semaphorep semaphore)
    (error 'type-error :datum semaphore :expected-type 'semaphore))
  (unless (typep n '(integer 1))
    (error 'type-error :datum n :expected-type '(integer 1))))

(defun make-semaphore (&key name (count 0))
  "Return a semaphore with COUNT, a nonnegative fixnum."
  (check-type count %semaphore-count)
  (%make-semaphore name count))

(defun signal-semaphore (semaphore &optional (n 1))
  "Increase the count of SEMAPHORE by N, a positive integer, waking the threads
that wait on it. Signal a TYPE-ERROR, leaving the count, if it would exceed
MOST-POSITIVE-FIXNUM."
  (%check-semaphore semaphore n)
  (loop
    (let* ((count (%primitive 'atomic-add semaphore +semaphore-count+ 0))
           (new (+ count n)))
      (unless (typep new '%semaphore-count)
        (error 'type-error :datum new :expected-type '%semaphore-count))
      (when (eql (%primitive 'compare-and-swap semaphore +semaphore-count+ count new) count)
        (return))))
  (when (> (%primitive 'atomic-add semaphore +semaphore-waiters+ 0) 0)
    (%primitive 'unpark semaphore +semaphore-count+))
  nil)

(defun try-semaphore (semaphore &optional (n 1))
  "Decrease the count of SEMAPHORE by N, a positive integer, if it is at least
N, without waiting, and return the new count; else return NIL."
  (%check-semaphore semaphore n)
  (loop
    (let ((count (%primitive 'atomic-add semaphore +semaphore-count+ 0)))
      (when (< count n)
        (return nil))
      (when (eql (%primitive 'compare-and-swap semaphore +semaphore-count+ count (- count n)) count)
        (return (- count n))))))

(defun wait-on-semaphore (semaphore &key (n 1) timeout)
  "Decrease the count of SEMAPHORE by N, a positive integer, waiting until it
is at least N, for at most TIMEOUT seconds if it is given, and return the new
count, or NIL if the time ran out."
  (%check-semaphore semaphore n)
  (let ((deadline (%deadline timeout)))
    (loop
      (let ((count (%primitive 'atomic-add semaphore +semaphore-count+ 0)))
        (cond ((< count n)
               (%primitive 'atomic-add semaphore +semaphore-waiters+ 1)
               (let ((woken (unwind-protect (%park semaphore +semaphore-count+ count deadline)
                              (%primitive 'atomic-add semaphore +semaphore-waiters+ -1))))
                 (unless woken
                   (return nil))))
              ((eql (%primitive 'compare-and-swap semaphore +semaphore-count+ count (- count n))
                    count)
               (return (- count n))))))))

;;;; Timeouts

(define-condition timeout (serious-condition)
  ((seconds :initarg :seconds :initform nil :reader timeout-seconds))
  (:report (lambda (condition stream)
             (format stream "The time ran out after ~A seconds." (timeout-seconds condition))))
  (:documentation "Signaled by WITH-TIMEOUT when its time runs out."))

(%set-documentation 'timeout-seconds 'function
                    (%cold-string "Return the seconds that WITH-TIMEOUT allowed, for OBJECT, a TIMEOUT."))

;;; One thread, the timer, times the timeouts of every WITH-TIMEOUT. It starts
;;; when a timeout is set and none runs, and ends once none has been set for
;;; +TIMER-IDLE+ seconds, or when the world is about to be saved or replaced
;;; and none is set.

(defconstant +timer-idle+ 10
  "The seconds that the timer waits for a timeout before it ends.")

(defvar *timer-lock* (make-mutex :name "timeouts")
  "The mutex of *TIMEOUTS* and of the state of the timer.")

(defvar *timer-queue* (make-waitqueue :name "timeouts")
  "The condition variable that the timer waits on for a new timeout or to stop.")

(defvar *timeouts* '()
  "The timeouts that are set, each a vector of its deadline in internal real
time, its thread, its seconds, and whether it is active.")

(defvar *timer* nil
  "The thread that times *TIMEOUTS*, or NIL.")

(defvar *timer-wake* nil
  "The internal real time until which the timer waits, or NIL if it is not
waiting.")

(defvar *timer-stopping* nil
  "True if the timer should end.")

(defun %expire (timeout)
  "Make the thread of TIMEOUT signal TIMEOUT, if it is still active when the
thread takes the interrupt."
  (let ((seconds (svref timeout 2)))
    (handler-case (interrupt-thread (svref timeout 1)
                                    (lambda ()
                                      (when (svref timeout 3)
                                        (error 'timeout :seconds seconds))))
      (interrupt-thread-error () nil))))

(defun %time-timeouts ()
  "The body of the timer: expire each timeout as its deadline passes, and end
when told to, or when no timeout has been set for +TIMER-IDLE+ seconds."
  (with-mutex (*timer-lock*)
    (let ((idle-since nil))
      (loop
        (let ((now (get-internal-real-time))
              (next nil))
          (dolist (timeout *timeouts*)
            (let ((deadline (svref timeout 0)))
              (cond ((<= deadline now)
                     (setq *timeouts* (remove timeout *timeouts*))
                     (%expire timeout))
                    ((or (null next) (< deadline next)) (setq next deadline)))))
          (setq idle-since (cond (*timeouts* nil) (t (or idle-since now))))
          (when (or *timer-stopping*
                    (and idle-since
                         (>= (- now idle-since) (* +timer-idle+ internal-time-units-per-second))))
            (setq *timer* nil
                  *timer-stopping* nil)
            (return))
          (let ((until (or next (+ idle-since (* +timer-idle+ internal-time-units-per-second)))))
            (setq *timer-wake* until)
            (unless (condition-wait *timer-queue* *timer-lock*
                                    :timeout (/ (max 0 (- until now)) internal-time-units-per-second))
              ;; The time ran out, and the mutex was not taken again.
              (grab-mutex *timer-lock*))
            (setq *timer-wake* nil)))))))

(defun %stop-timer ()
  "End the timer, if no timeout is set, and wait until it has."
  (let ((timer (with-mutex (*timer-lock*)
                 (when (and *timer* (null *timeouts*))
                   (setq *timer-stopping* t)
                   (condition-broadcast *timer-queue*)
                   *timer*))))
    (when timer
      (join-thread timer :default nil))))

(defun %call-with-timeout (seconds function)
  (when (null seconds)
    (return-from %call-with-timeout (funcall function)))
  (let ((timeout (vector (%deadline seconds) *current-thread* seconds t)))
    (with-mutex (*timer-lock*)
      (push timeout *timeouts*)
      (cond ((null *timer*)
             (setq *timer* (make-thread '%time-timeouts :name "timeout")))
            ;; The timer need only wake for a timeout that ends before it would.
            ((or (null *timer-wake*) (< (svref timeout 0) *timer-wake*))
             (condition-broadcast *timer-queue*))))
    (unwind-protect (funcall function)
      (with-mutex (*timer-lock*)
        (setf (svref timeout 3) nil)
        (setq *timeouts* (remove timeout *timeouts*))))))

(defmacro with-timeout (seconds &body body)
  "Evaluate BODY and return its values, but signal TIMEOUT in it if it takes
more than SECONDS. The timeout interrupts BODY as INTERRUPT-THREAD does, so it
waits while interrupts are deferred and for a call into the system other than
a wait of this package's or SLEEP, such as reading a stream, to return."
  `(%call-with-timeout ,seconds (lambda () ,@body)))

;;;; Atomic places

;;; Each supported place is a word of an object that the VM's COMPARE-AND-SWAP
;;; and ATOMIC-ADD address, or a symbol's value in the current thread, which
;;; CAS-SYMBOL-VALUE addresses. Fixnums wrap around as ATOMIC-ADD's do.

(defun %wrap-fixnum (integer)
  "Return INTEGER wrapped around into the range of fixnums."
  (let ((range (- most-positive-fixnum most-negative-fixnum -1)))
    (+ (mod (- integer most-negative-fixnum) range) most-negative-fixnum)))

(defun %cons-word (cons index)
  "Return CONS and INDEX, 0 for its car or 1 for its cdr, as an object and a word."
  (unless (consp cons)
    (error 'type-error :datum cons :expected-type 'cons))
  (values cons index))

(defun %svref-word (vector index)
  "Return VECTOR and the word of its element INDEX."
  (unless (simple-vector-p vector)
    (error 'type-error :datum vector :expected-type 'simple-vector))
  (unless (and (integerp index) (< -1 index (length vector)))
    (error 'type-error :datum index :expected-type `(integer 0 (,(length vector)))))
  (values vector (+ index 1)))

(defun %slot-word (accessor instance)
  "Return INSTANCE and the word of the slot of its structure that ACCESSOR, a
symbol, reads, which must not be read-only."
  (unless (layout-of instance)
    (error 'type-error :datum instance :expected-type 'structure-object))
  (do ((layout (layout-of instance) (layout-parent layout)))
      ((null layout)
       (error "~S is not an accessor of a slot of ~S." accessor instance))
    (let ((slot (find accessor (layout-slots layout) :key 'slot-description-accessor)))
      (when slot
        (when (slot-description-read-only slot)
          (error "The slot that ~S reads is read-only." accessor))
        (return (values instance (+ (slot-description-index slot) 2)))))))

#-miser-no-clos
(defun %clos-slot-word (instance slot-name)
  "Return the storage object and word index for slot SLOT-NAME of CLOS INSTANCE."
  (unless (instance-kind instance)
    (error 'type-error :datum instance :expected-type 'standard-object))
  (let* ((wrapper (current-wrapper instance))
         (slot (find slot-name (wrapper-slots wrapper) :key #'s-name)))
    (unless slot
      (error "No slot named ~S in ~S." slot-name instance))
    (let ((loc (s-location slot)))
      (cond ((eq (s-allocation slot) ':instance)
             (values (raw-slots instance) (+ loc 1)))
            ((and (eq (s-allocation slot) ':class) (consp loc))
             (values loc 0))
            (t (error "Slot ~S of ~S does not support atomic access." slot-name instance))))))

(defun %check-variable (symbol)
  (unless (symbolp symbol)
    (error 'type-error :datum symbol :expected-type 'symbol))
  (when (constantp symbol)
    (error "~S names a constant." symbol))
  (unless (boundp symbol)
    (error 'unbound-variable :name symbol)))

(defun %cas-word (object index old new)
  (%primitive 'compare-and-swap object index old new))

(defun %cas-symbol-value (symbol old new)
  (%check-variable symbol)
  (%primitive 'cas-symbol-value symbol old new))

(defun %add-word (object index delta)
  "Add DELTA to the fixnum in word INDEX of OBJECT atomically, and return the
fixnum it held before."
  (%wrap-fixnum (- (%primitive 'atomic-add object index delta) delta)))

(defun %add-symbol-value (symbol delta)
  "Add DELTA to the fixnum value of SYMBOL in the current thread atomically, and
return the value it had before."
  (%check-variable symbol)
  (unless (typep delta 'fixnum)
    (error 'type-error :datum delta :expected-type 'fixnum))
  (loop
    (let ((old (symbol-value symbol)))
      (unless (typep old 'fixnum)
        (error 'type-error :datum old :expected-type 'fixnum))
      (when (eq (%primitive 'cas-symbol-value symbol old (%wrap-fixnum (+ old delta))) old)
        (return old)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %atomic-place (place operation)
    "Return a form that evaluates the subforms of PLACE and returns the object
and word of PLACE, or NIL for (SYMBOL-VALUE form), and that form's subform."
    (unless (and (consp place) (consp (cdr place)) (symbolp (car place)))
      (error "~S is not a place that ~S supports." place operation))
    (destructuring-bind (head object &rest more) place
      (cond ((member head '(car first)) (values `(%cons-word ,object 0) nil))
            ((member head '(cdr rest)) (values `(%cons-word ,object 1) nil))
            ((and (eq head 'svref) (= (length more) 1))
             (values `(%svref-word ,object ,(car more)) nil))
            #-miser-no-clos
            ((and (eq head 'slot-value) (= (length more) 1))
             (values `(%clos-slot-word ,object ,(car more)) nil))
            ((and (eq head 'symbol-value) (null more)) (values nil object))
            ((null more) (values `(%slot-word ',head ,object) nil))
            (t (error "~S is not a place that ~S supports." place operation)))))

  (defun %atomic-add-form (place delta operation)
    "Return the expansion of ATOMIC-INCF or ATOMIC-DECF, the OPERATION, which adds
the value of the form DELTA to PLACE."
    (multiple-value-bind (word symbol) (%atomic-place place operation)
      (let ((object (gensym "OBJECT"))
            (index (gensym "INDEX")))
        (cond (word `(multiple-value-bind (,object ,index) ,word
                       (%add-word ,object ,index ,delta)))
              (t `(%add-symbol-value ,symbol ,delta)))))))

(defmacro compare-and-swap (place old new)
  "If PLACE holds an object EQ to OLD, set it to NEW atomically. Return the
previous value of PLACE whether or not it was set. OLD and NEW may be any
Lisp objects.

PLACE is (CAR form), (FIRST form), (CDR form), (REST form), (SVREF form form),
(SYMBOL-VALUE form) for the symbol's value in the current thread, or
(ACCESSOR form) for a writable structure slot. With CLOS, PLACE may also be
(SLOT-VALUE instance slot-name) for an instance or class slot. The subforms
of PLACE, OLD, and NEW are evaluated in order."
  (multiple-value-bind (word symbol) (%atomic-place place 'compare-and-swap)
    (let ((object (gensym "OBJECT"))
          (index (gensym "INDEX")))
      (cond (word `(multiple-value-bind (,object ,index) ,word
                     (%cas-word ,object ,index ,old ,new)))
            (t `(%cas-symbol-value ,symbol ,old ,new))))))

(defmacro atomic-incf (place &optional (delta 1))
  "Atomically add DELTA (a fixnum, default 1) to the fixnum in PLACE and return
the previous value. The sum wraps around at the fixnum limits. PLACE is one
of the places of COMPARE-AND-SWAP."
  (%atomic-add-form place delta 'atomic-incf))

(defmacro atomic-decf (place &optional (delta 1))
  "Atomically subtract DELTA (a fixnum, default 1) from the fixnum in PLACE and
return the previous value. The difference wraps around at the fixnum limits.
PLACE is one of the places of COMPARE-AND-SWAP."
  (%atomic-add-form place `(%negate-delta ,delta) 'atomic-decf))

(defun %negate-delta (delta)
  (unless (typep delta 'fixnum)
    (error 'type-error :datum delta :expected-type 'fixnum))
  (%wrap-fixnum (- delta)))

;;;; Worlds

(defvar *epoch* (vm-root relocation-counter)
  "The image root RELOCATION-COUNTER when the program's thread was last made
the only one. A saved world's is 2 more than the saving process's, which never
changes it.")

(defun %reset ()
  "Make the program's thread the only one, when a world starts. The process
that saved the world, which SAVE-THE-WORLD can let go on, keeps the threads
that it has not joined and the interrupts that it has not run."
  (let ((epoch (vm-root relocation-counter)))
    (unless (eql epoch *epoch*)
      (setf (thread-id *main-thread*) (%primitive 'current-thread)
            (thread-interrupts *main-thread*) '()
            *all-threads* (list *main-thread*)
            *ended* '()
            *timer-lock* (make-mutex :name "timeouts")
            *timeouts* '()
            *timer* nil
            *timer-wake* nil
            *timer-stopping* nil
            *epoch* epoch))))

(defun %other-threads ()
  "Return the threads other than the current one that have not ended, having
ended the timer if no timeout is set. If there are none, first release the
VM's threads of those that ended, which the VM counts until then, waiting for
any that are still ending."
  (%stop-timer)
  (let ((others (remove *current-thread* (published *all-threads*))))
    (unless others
      (do () ((null *ended*))
        (%reap)
        (when *ended*
          (thread-yield))))
    others))

(pushnew '%reset *system-init-functions*)
(setq *other-threads-hook* '%other-threads)
(miser-ext:lock-package "MISER-THREAD")
(provide "miser-thread")
(provide "MISER-THREAD")
