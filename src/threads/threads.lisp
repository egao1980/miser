(defpackage #:miser-internal/threads/threads
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/kernel/traps #:trap-handler #:set-trap-handler)
  (:import-from #:miser-internal/kernel/system
                #:*other-threads-hook* #:*system-init-functions* #:with-exit-catch #:*serving*)
  (:import-from #:miser-internal/conditions/debugger #:*abandon-callback*)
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
                #:release-mutex #:holding-mutex-p #:with-mutex
                #:recursive-lock #:recursive-lock-p #:make-recursive-lock #:recursive-lock-name
                #:grab-recursive-lock #:release-recursive-lock #:with-recursive-lock
                #:waitqueue #:make-waitqueue #:waitqueue-name #:condition-wait
                #:condition-notify #:condition-broadcast #:semaphore #:semaphorep
                #:make-semaphore #:semaphore-name #:semaphore-count #:signal-semaphore
                #:wait-on-semaphore #:try-semaphore
                #:with-timeout #:timeout #:timeout-seconds
                #:compare-and-swap #:atomic-incf #:atomic-decf
                #:without-interrupts #:with-interrupts #:allow-with-interrupts
                #:with-local-interrupts)
  (:documentation
   "Implement MISER-THREAD using the VM's thread and atomic primitives.
The VM maintains each thread's special bindings.

A thread uses compare-and-swap to claim a free mutex and parks on the
owner slot while another thread holds it. Only the owner updates a
recursive lock's acquisition count. Each waiter on a condition variable
parks on its own notification flag. Semaphore waiters use compare-and-swap
to decrement a shared count.

JOIN-THREAD waits for the thread's state to change from :RUNNING to
:FINISHED or :ABORTED. Either JOIN-THREAD or a later MAKE-THREAD joins
the underlying VM thread, so callers need not join every thread."))

(in-package #:miser-internal/threads/threads)

;;;; Words

;;; Compare-and-swap and PARK address the words of an object from its header,
;;; so the first slot of a structure is word 2, after the header and layout.
;;; Adding zero reads a counter atomically.

(defun %deadline (timeout)
  "Convert TIMEOUT in seconds to a deadline in internal real time.
Return NIL if TIMEOUT is NIL."
  (and timeout (+ (get-internal-real-time) (round (* timeout internal-time-units-per-second)))))

(defun %park (object index expected deadline)
  "Wait while word INDEX of OBJECT holds EXPECTED. Return NIL when DEADLINE
expires and T on a wakeup, which can be spurious."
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
  (deferred nil)
  ;; The main fiber for this thread's own stacks, for MISER-FIBER.
  (fiber nil))

(%set-documentation 'threadp 'function (%cold-string "True if OBJECT is a thread."))
(%set-documentation 'thread-name 'function
                    (%cold-string "Return the thread's name, or NIL if the thread is unnamed."))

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

(defun %call-in-thread (thread function arguments)
  "Call FUNCTION on ARGUMENTS as the body of THREAD, and return true, or NIL if
THREAD is aborted."
  (catch '%abort-thread
    (with-simple-restart (abort "Terminate ~S." thread)
      (setf (thread-ready thread) t)
      (%run-interrupts thread)
      (%run-due-finalizers)
      (setf (thread-values thread) (multiple-value-list (apply function arguments)))
      t)))

(defun %run (thread function arguments)
  "Call FUNCTION on ARGUMENTS as the body of THREAD, and record how it ended.
THREAD is among the threads that ended before it leaves *ALL-THREADS*, and
before it stops being alive, so that a thread that is not alive can always be
joined. In a VM that serves calls, an unhandled error or EXIT aborts THREAD
rather than ending the program."
  ;; THREAD records its VM thread before it can end, which MAKE-THREAD might
  ;; not have done yet.
  (setf (thread-id thread) (%primitive 'current-thread))
  (let ((*current-thread* thread)
        (state ':aborted))
    (unwind-protect
         (cond (*serving*
                (with-exit-catch
                    (let ((*abandon-callback* (lambda () (exit :code 1))))
                      (when (%call-in-thread thread function arguments)
                        (setq state ':finished)))))
               ((%call-in-thread thread function arguments)
                (setq state ':finished)))
      (%push-atomically thread *ended*)
      (%remove-thread thread)
      (%primitive 'compare-and-swap thread +thread-state+ ':running state)
      (%primitive 'unpark thread +thread-state+))))

(defun make-thread (function &key name arguments)
  "Start a thread that runs (APPLY FUNCTION ARGUMENTS) and return the thread.
NAME must be a string or NIL. NIL, the default, leaves the thread unnamed.
The new thread does not inherit the caller's special bindings. It sees the
global values of variables it does not bind."
  (check-type name (or null string))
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
  "Wait for THREAD to finish and return the values of its function.
TIMEOUT is in seconds; NIL means wait indefinitely. On timeout, abort,
or self-join, return DEFAULT if supplied. Otherwise these failures
signal JOIN-THREAD-ERROR."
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
  "Ask THREAD to call FUNCTION with no arguments at its next interruptible
safepoint. Return T on success. Signal INTERRUPT-THREAD-ERROR if THREAD
has already ended."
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
  "Use INTERRUPT-THREAD to request that THREAD call ABORT-THREAD."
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

(defvar *defer-interrupt-hook* nil
  "When MISER-FIBER is loaded, a function of no arguments returning true when
the running fiber has no visible condition handler and should defer interrupts.")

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
          ((or (not *interrupts-enabled*)
               (and *defer-interrupt-hook* (funcall *defer-interrupt-hook*)))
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

(defun %deferred-p ()
  (or (thread-deferred *current-thread*) *finalizers-due*))

(defun %rearm-deferred ()
  "Arrange for the current thread to handle deferred interrupts and
finalizers at its next safepoint outside a cleanup or interrupt hold."
  (when (%deferred-p)
    (%primitive 'interrupt-thread (thread-id *current-thread*))))

(defun %poll-interrupts ()
  nil)

(declaim (notinline %poll-interrupts))

(defun %deliver-deferred ()
  "Deliver deferred interrupts and finalizers now unless a cleanup or
fiber interrupt hold defers them in the VM. Call only when *INTERRUPTS-ENABLED*
is true."
  (when (%deferred-p)
    (%primitive 'interrupt-thread (thread-id *current-thread*))
    (%poll-interrupts)))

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
  "Defer interrupts while evaluating BODY and return its values.
If interrupts were enabled on entry, resume delivery on normal or nonlocal
exit. Within BODY, use WITH-LOCAL-INTERRUPTS to restore the prior interrupt
state or ALLOW-WITH-INTERRUPTS to let called functions do so."
  (let ((outer (gensym "OUTER")))
    `(let ((,outer *interrupts-enabled*))
       (unwind-protect
            (macrolet ((allow-with-interrupts (&body forms)
                         (list* 'let (list (list '*allow-with-interrupts* ',outer)) forms))
                       (with-local-interrupts (&body forms)
                         (list* 'let* (list (list '*allow-with-interrupts* ',outer)
                                            (list '*interrupts-enabled* ',outer))
                                (list 'when ',outer '(%deliver-deferred))
                                forms)))
              (let ((*interrupts-enabled* nil)
                    (*allow-with-interrupts* nil))
                ,@body))
         (when ,outer
           (%rearm-deferred))))))

(defmacro allow-with-interrupts (&body body)
  "Permit WITH-INTERRUPTS in BODY or in functions it calls to enable interrupts
if they were enabled on entry to the enclosing WITHOUT-INTERRUPTS. This
does not itself enable interrupts."
  (declare (ignore body))
  (error "~S is valid only within ~S." 'allow-with-interrupts 'without-interrupts))

(defmacro with-local-interrupts (&body body)
  "Evaluate BODY with the interrupt state in effect on entry to the
enclosing WITHOUT-INTERRUPTS."
  (declare (ignore body))
  (error "~S is valid only within ~S." 'with-local-interrupts 'without-interrupts))

(defmacro with-interrupts (&body body)
  "If allowed, enable interrupts and handle deferred interrupts before
evaluating BODY. Otherwise leave interrupts deferred. Return BODY's values."
  `(let ((*interrupts-enabled* (or *interrupts-enabled* *allow-with-interrupts*)))
     (when *interrupts-enabled*
       (%deliver-deferred))
     ,@body))

(set-trap-handler 'interrupt '%interrupt)

;;;; Foreign threads

;;; C can call a callback on a thread that it made. The VM gives such a thread
;;; what Lisp needs at its first callback, and takes it back when the thread
;;; ends. In between it is among the threads that have not ended.

(defun %finish-foreign-thread (thread)
  "Record that THREAD, which C made, has ended."
  (%remove-thread thread)
  (%primitive 'compare-and-swap thread +thread-state+ ':running ':finished)
  (%primitive 'unpark thread +thread-state+))

(defun %call-on-foreign-thread (thread function arguments)
  "Return the value of (APPLY FUNCTION ARGUMENTS), or no value if THREAD, the
current one, is aborted or has an error that nothing handles. THREAD is ready
for interrupts only during its outermost callback."
  (let ((outermost (not (thread-ready thread)))
        (*current-thread* thread)
        (*abandon-callback* (lambda () (throw '%abort-thread nil))))
    (unwind-protect
         (block nil
           (catch '%abort-thread
             (with-simple-restart (abort "Return zero from the callback on ~S." thread)
               (when outermost
                 (setf (thread-ready thread) t)
                 (%run-interrupts thread)
                 (%run-due-finalizers))
               (return (values (apply function arguments)))))
           (values))
      (when outermost
        (setf (thread-ready thread) nil)))))

(defun %foreign-thread (function &rest arguments)
  "Handle the FOREIGN-THREAD trap: call FUNCTION, that of a callback, on
ARGUMENTS, or if it is NIL, record that the current thread ends."
  (let* ((id (%primitive 'current-thread))
         (thread (find id (published *all-threads*) :key 'thread-id)))
    (cond (function
           (unless thread
             (setq thread (%make-thread nil id))
             ;; Only C can join it.
             (setf (thread-joined thread) t)
             (%push-atomically thread *all-threads*))
           (%call-on-foreign-thread thread function arguments))
          (thread (%finish-foreign-thread thread)))))

(set-trap-handler 'foreign-thread '%foreign-thread)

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
  "Acquire MUTEX and return T. Signal an error if this thread already holds it.
If another thread holds MUTEX, wait up to TIMEOUT seconds (NIL means
indefinitely) or try once with :WAITP NIL. Return NIL on failure."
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

(defmacro %with-lock-held ((acquire release) &body body)
  "Defer interrupts while recording a successful acquisition and during
RELEASE. Allow them while waiting and in BODY if enabled on entry."
  (let ((taken (gensym "TAKEN")))
    `(let ((,taken nil))
       (without-interrupts
         (unwind-protect
              (when (setq ,taken (allow-with-interrupts ,acquire))
                (with-local-interrupts ,@body))
           (when ,taken ,release))))))

(defun %call-with-mutex (function mutex waitp timeout)
  (%with-lock-held ((grab-mutex mutex :waitp waitp :timeout timeout)
                    (release-mutex mutex))
    (funcall function)))

(defmacro with-mutex ((mutex &key (wait-p t) timeout) &body body)
  "Evaluate BODY holding MUTEX and return its values. Release MUTEX even
if BODY exits nonlocally. Return NIL without evaluating BODY if the wait
times out or if WAIT-P is false and MUTEX is unavailable."
  (let ((fn (gensym "MUTEX-BODY")))
    `(flet ((,fn () ,@body))
       (declare (%trusted-dynamic-extent #',fn))
       (%call-with-mutex #',fn ,mutex ,wait-p ,timeout))))

;;;; Recursive locks

(defstruct (recursive-lock (:constructor %make-recursive-lock (mutex))
                           (:copier nil))
  "A lock that its owner can acquire repeatedly without blocking.
Each acquisition requires a matching release."
  (mutex nil :read-only t)
  (depth 0))

(%set-documentation 'recursive-lock-p 'function
                    (%cold-string "True if OBJECT is a recursive lock."))

(defun make-recursive-lock (&key name)
  "Return a new, unlocked recursive lock with the optional name NAME."
  (%make-recursive-lock (make-mutex :name name)))

(defun recursive-lock-name (lock)
  "Return the name supplied when LOCK was created, or NIL if omitted."
  (mutex-name (recursive-lock-mutex lock)))

;; Only the owner of the mutex reads or changes the depth.
(defun %grab-recursive-lock (lock waitp timeout)
  (let ((mutex (recursive-lock-mutex lock)))
    (when (or (holding-mutex-p mutex)
              (grab-mutex mutex :waitp waitp :timeout timeout))
      (incf (recursive-lock-depth lock))
      t)))

(defun grab-recursive-lock (lock &key (waitp t) timeout)
  "Acquire LOCK and return T. If this thread already holds LOCK, count
another acquisition without waiting. Each success requires a release.

If another thread holds LOCK, wait up to TIMEOUT seconds (NIL means
indefinitely) or try once with :WAITP NIL. Return NIL on failure."
  ;; A second WITHOUT-INTERRUPTS would mask the caller's ALLOW-WITH-INTERRUPTS.
  (cond (*interrupts-enabled*
         (without-interrupts
           (allow-with-interrupts (%grab-recursive-lock lock waitp timeout))))
        (t (%grab-recursive-lock lock waitp timeout))))

(defun %release-recursive-lock (lock)
  (let ((mutex (recursive-lock-mutex lock)))
    (unless (holding-mutex-p mutex)
      (error "~S is not held by ~S." lock *current-thread*))
    (when (zerop (decf (recursive-lock-depth lock)))
      (release-mutex mutex))))

(defun release-recursive-lock (lock)
  "Release one acquisition of LOCK. Only the last release lets another
thread acquire it. Signal an error if the current thread does not hold LOCK."
  (without-interrupts (%release-recursive-lock lock)))

(defun %call-with-recursive-lock (function lock waitp timeout)
  (cond ((mutexp lock) (%call-with-mutex function lock waitp timeout))
        (t (%with-lock-held ((%grab-recursive-lock lock waitp timeout)
                             (%release-recursive-lock lock))
             (funcall function)))))

(defmacro with-recursive-lock ((lock &key (wait-p t) timeout) &body body)
  "Evaluate BODY holding LOCK and return its values. Release one acquisition
even if BODY exits nonlocally. Return NIL without evaluating BODY if the
wait times out or if WAIT-P is false and LOCK is unavailable.

LOCK can also be an ordinary mutex. If this thread already holds that
mutex, evaluate BODY without acquiring or releasing it."
  (let ((function (gensym "FUNCTION"))
        (value (gensym "LOCK")))
    `(flet ((,function () ,@body))
       (declare (%trusted-dynamic-extent #',function))
       (let ((,value ,lock))
         (cond ((and (mutexp ,value) (holding-mutex-p ,value)) (,function))
               (t (%call-with-recursive-lock #',function ,value ,wait-p ,timeout)))))))

;;;; Condition variables

(defstruct (waitqueue (:constructor make-waitqueue (&key name))
                      (:copier nil))
  "A condition variable for threads waiting for a change in shared state."
  (lock (make-mutex) :read-only t)
  (waiters '())
  (name nil))

(%set-documentation 'make-waitqueue 'function
                    (%cold-string "Return a new condition variable named NAME."))
(%set-documentation 'waitqueue-name 'function
                    (%cold-string "Return the name of INSTANCE, a condition variable."))

(defun %check-waitqueue (queue)
  (unless (waitqueue-p queue)
    (error 'type-error :datum queue :expected-type 'waitqueue)))

(defmacro %with-queue-locked ((queue) &body body)
  "Hold the queue's private mutex. The caller already defers interrupts."
  (let ((lock (gensym "LOCK")))
    `(let ((,lock (waitqueue-lock ,queue)))
       (grab-mutex ,lock)
       (unwind-protect (progn ,@body)
         (release-mutex ,lock)))))

;; One cons per wait. Its CAR is the word to park on, its CDR the older
;; waiters. PARK may return just because an unrelated word shares its bucket.
(defun %notify-waiters (waiters n)
  "With the queue locked, notify up to N waiters, skipping those already
notified. NIL means all remaining waiters."
  (do ((waiter waiters (cdr waiter)))
      ((or (null waiter) (eql n 0)))
    (unless (car waiter)
      (setf (car waiter) t)
      (%primitive 'unpark waiter 0)
      (when n (decf n)))))

(defun %unlink-waiter (queue waiter success)
  (do ((tail (waitqueue-waiters queue) (cdr tail))
       (previous nil tail))
      ((null tail))
    (when (eq tail waiter)
      (cond (previous (setf (cdr previous) (cdr tail)))
            (t (setf (waitqueue-waiters queue) (cdr tail))))
      ;; Pass a cancelled notification only to a thread that was already
      ;; waiting when it was sent. Newer arrivals are ahead of WAITER.
      (when (and (not success) (car waiter))
        (%notify-waiters (cdr waiter) 1))
      (return))))

(defun %remove-waiter (queue waiter success)
  ;; An interrupt deferred while taking either mutex can still cancel the
  ;; wait. Try delivering once outside the queue lock with WAITER still
  ;; linked; if a cleanup or interrupt hold still defers it, unlink anyway.
  (let ((tried nil))
    (loop
      (%with-queue-locked (queue)
        (when (or tried (not (and *allow-with-interrupts* (%deferred-p))))
          (%unlink-waiter queue waiter success)
          (return)))
      (setq tried t)
      (with-interrupts))))

(defun condition-wait (queue mutex &key timeout reacquire-on-timeout)
  "Atomically release MUTEX and start waiting for notification on QUEUE.
The caller must hold MUTEX. On success, return T with MUTEX held.
Recheck the protected state: another thread may have changed it.

TIMEOUT is in seconds; NIL means wait indefinitely. By default it covers
both waiting for notification and reacquiring MUTEX. If either wait times
out, return NIL without holding MUTEX.

With :REACQUIRE-ON-TIMEOUT T, only the wait for notification is timed.
Reacquire MUTEX even on timeout. In either mode, an interrupt that
aborts the wait leaves the caller holding MUTEX."
  (%check-waitqueue queue)
  (unless (holding-mutex-p mutex)
    (error "~S is not held by ~S." mutex *current-thread*))
  (let ((deadline (%deadline timeout))
        (waiter nil)
        (success nil)
        (completed nil)
        (enabled *interrupts-enabled*)
        ;; Keep the caller's permission to enable interrupts while blocked.
        (*interrupts-enabled* nil))
    (unwind-protect
         (progn
           (%with-queue-locked (queue)
             (setq waiter (cons nil (waitqueue-waiters queue)))
             (setf (waitqueue-waiters queue) waiter)
             (release-mutex mutex))
           (when (with-interrupts
                   (loop
                     (unless (%park waiter 0 nil deadline)
                       (return nil))
                     (when (car waiter)
                       (return t))))
             (let ((remaining (and deadline (not reacquire-on-timeout)
                                   (/ (max 0 (- deadline (get-internal-real-time)))
                                      internal-time-units-per-second))))
               (setq success (grab-mutex mutex :timeout remaining))))
           (%remove-waiter queue waiter success)
           (setq completed t))
      ;; On an unwind there is no normal return to rearm deferred work.
      (unless completed
        (setq *interrupts-enabled* enabled))
      (when (or (not completed) (and (not success) reacquire-on-timeout))
        (without-interrupts
          (when (and waiter (not completed))
            (%remove-waiter queue waiter nil))
          (unless (holding-mutex-p mutex)
            (grab-mutex mutex)))))
    ;; CLEANUP-END polls before returning. Keep interrupts deferred through
    ;; that poll once the wait has committed, then rearm them for the caller.
    (when enabled (%rearm-deferred))
    success))

(defun %notify-queue (queue n)
  (%check-waitqueue queue)
  (when (waitqueue-waiters queue)
    (without-interrupts
      (%with-queue-locked (queue)
        (let ((waiters (waitqueue-waiters queue)))
          (unless n (setf (waitqueue-waiters queue) '()))
          (%notify-waiters waiters n)))))
  nil)

(defun condition-notify (queue &optional (n 1))
  "Notify up to N threads waiting on QUEUE and return NIL. N must be a
nonnegative integer and defaults to one. If a selected waiter times out
or unwinds, another thread already waiting when the notification was sent
can receive it instead. Notifications are not saved for future waiters."
  (check-type n (integer 0))
  (%notify-queue queue n))

(defun condition-broadcast (queue)
  "Notify all threads currently waiting on QUEUE and return NIL."
  (%notify-queue queue nil))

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
time, its thread, its seconds, whether it is active, and a weak pointer to the
non-main fiber that set it or NIL.")

(defvar *timer* nil
  "The thread that times *TIMEOUTS*, or NIL.")

(defvar *timer-wake* nil
  "The internal real time until which the timer waits, or NIL if it is not
waiting.")

(defvar *timer-stopping* nil
  "True if the timer should end.")

(defvar *current-fiber-hook* nil
  "When MISER-FIBER is loaded, a function of no arguments returning the current
non-main fiber (and recording that it armed a timeout), or NIL on main stacks.")

(defvar *expire-fiber-timeout-hook* nil
  "When MISER-FIBER is loaded, a function (fiber thread seconds timeout) that
delivers an expired WITH-TIMEOUT to FIBER.")

(defun %expire (timeout)
  "Make the thread or fiber of TIMEOUT signal TIMEOUT, if it is still active."
  (let ((thread (svref timeout 1))
        (seconds (svref timeout 2))
        (fiber (svref timeout 4)))
    (cond ((and fiber *expire-fiber-timeout-hook*)
           (funcall *expire-fiber-timeout-hook* fiber thread seconds timeout))
          (t
           (handler-case (interrupt-thread thread
                                           (lambda ()
                                             (when (svref timeout 3)
                                               (error 'timeout :seconds seconds))))
             (interrupt-thread-error () nil))))))

(defun %prune-dead-fiber-timeouts (&optional target)
  "Under *TIMER-LOCK*, deactivate and remove timeouts whose fiber is TARGET
or was reclaimed by GC."
  (let ((kept '()))
    (dolist (timeout *timeouts*)
      (let ((weak (svref timeout 4)))
        (cond ((and weak
                    (let ((f (miser-ext:weak-pointer-value weak)))
                      (or (null f) (eq f target))))
               (setf (svref timeout 3) nil))
              (t (push timeout kept)))))
    (setq *timeouts* (nreverse kept))))

(defun %cancel-fiber-timeouts (fiber)
  "Deactivate and remove any pending WITH-TIMEOUT entries armed by FIBER."
  (with-mutex (*timer-lock*)
    (%prune-dead-fiber-timeouts fiber)
    (when (null *timeouts*)
      (condition-broadcast *timer-queue*))))

(defun %time-timeouts ()
  "The body of the timer: expire each timeout as its deadline passes, and end
when told to, or when no timeout has been set for +TIMER-IDLE+ seconds."
  (with-mutex (*timer-lock*)
    (let ((idle-since nil))
      (loop
        (%prune-dead-fiber-timeouts)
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
            (condition-wait *timer-queue* *timer-lock*
                            :timeout (/ (max 0 (- until now)) internal-time-units-per-second)
                            :reacquire-on-timeout t)
            (setq *timer-wake* nil)))))))

(defun %stop-timer ()
  "End the timer, if no timeout is set, and wait until it has."
  (let ((timer (with-mutex (*timer-lock*)
                 (%prune-dead-fiber-timeouts)
                 (when (and *timer* (null *timeouts*))
                   (setq *timer-stopping* t)
                   (condition-broadcast *timer-queue*)
                   *timer*))))
    (when timer
      (join-thread timer :default nil))))

(defun %call-with-timeout (seconds function)
  (when (null seconds)
    (return-from %call-with-timeout (funcall function)))
  (let* ((fiber (and *current-fiber-hook* (funcall *current-fiber-hook*)))
         (timeout (vector (%deadline seconds) *current-thread* seconds t
                          (and fiber (miser-ext:make-weak-pointer fiber)))))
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
  (let ((fn (gensym "TIMEOUT-BODY")))
    `(flet ((,fn () ,@body))
       (declare (%trusted-dynamic-extent #',fn))
       (%call-with-timeout ,seconds #',fn))))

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
