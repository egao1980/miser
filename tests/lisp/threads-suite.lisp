(defpackage #:miser-internal/tests/lisp/threads-suite
  (:use #:cl #:miser-internal/tests/lisp/harness)
  (:local-nicknames (#:mt #:miser-thread))
  (:export #:run-thread-suite)
  (:documentation "Runtime test suite for the on-demand MISER-THREAD module."))

(in-package #:miser-internal/tests/lisp/threads-suite)

(defvar *special* ':global
  "A special variable for the tests.")

(miser-ext:defglobal **shared-global** 0
  "A global variable shared by all threads.")

(defun register-garbage (box)
  (miser-ext:finalize (list 1 2 3) (lambda () (setf (car box) ':finalized)))
  nil)

(defstruct (atomic-box (:constructor make-atomic-box (count)))
  count
  (fixed 0 :read-only t))

(defstruct (atomic-sub-box (:include atomic-box) (:constructor make-atomic-sub-box (count))))

(defvar *atomic-count* 0)

(defun %snapshot (buffer depth)
  (miser-internal/kernel/primitives:%primitive 'thread-frames buffer depth))

(defun %wait-for-snapshot (ready done)
  (mt:without-interrupts
    (mt:signal-semaphore ready)
    (loop :until (mt:try-semaphore done))
    (mt:wait-on-semaphore done)))

(defun %check-thread-frames ()
  (let ((buffer (make-array 512)))
    (check (zerop (%snapshot buffer 1)))
    (check (handler-case (progn (%snapshot buffer 0) nil) (type-error () t)))
    (check (handler-case (progn (%snapshot "not a vector of objects" 1) nil) (type-error () t)))
    (let* ((ready (mt:make-semaphore))
           (done (mt:make-semaphore))
           (thread (mt:make-thread (lambda () (%wait-for-snapshot ready done)))))
      (unwind-protect
           (progn
             (mt:wait-on-semaphore ready)
             ;; Check the saved function on the first stop after READY.
             ;; A second stop can catch the worker before it resumes.
             (check (= 7 (%snapshot buffer 1)))
             (check (= (svref buffer 0) (miser-internal/threads/threads::thread-id thread)))
             (check (null (svref buffer 1)))
             (check (= -1 (svref buffer 2)))
             (check (functionp (svref buffer 3)))
             (check (typep (svref buffer 4) '(integer 0 *)))
             (check (null (%snapshot (make-array 6) 1)))
             ;; The same thread, first running with interrupts deferred, then parked.
             (mt:signal-semaphore done)
             (let ((limit (+ (get-internal-real-time) (* 5 internal-time-units-per-second))))
               (loop :until (and (%snapshot buffer 64) (svref buffer 1))
                     :do (when (> (get-internal-real-time) limit)
                           (error "The worker did not park."))
                         (mt:thread-yield)))
             (check (plusp (svref buffer 2)))
             (check (null (svref buffer 3)))
             (check (zerop (svref buffer 4)))
             (miser-ext:gc :full t)
             (check (loop :for i :from 5 :by 2 :repeat (svref buffer 2)
                          :thereis (eq (svref buffer i) #'%wait-for-snapshot)))
             (check (loop :for i :from 5 :by 2 :repeat (svref buffer 2)
                          :always (and (functionp (svref buffer i))
                                       (plusp (svref buffer (1+ i)))))))
        (mt:signal-semaphore done 2)
        (mt:join-thread thread)))
    (check (zerop (%snapshot buffer 1)))))

(defun run-thread-suite ()
  ;; Suppression is local to this thread and survives a nested unwind.
  (let ((enabled (miser-jit:jit-enabled-p)))
    (check (equal (multiple-value-list
                   (miser-jit:without-jit
                     (catch 'out (miser-jit:without-jit (throw 'out nil)))
                     (values (miser-jit:jit-enabled-p)
                             (mt:join-thread (mt:make-thread #'miser-jit:jit-enabled-p)))))
                  (list nil enabled)))
    (check (eq enabled (miser-jit:jit-enabled-p))))

  ;; thread-basics
  (let ((thread (mt:make-thread (lambda (a b) (values (+ a b) mt:*current-thread*))
                                :name "adder" :arguments '(1 2))))
    (multiple-value-bind (sum self) (mt:join-thread thread)
      (check (= sum 3))
      (check (eq self thread)))
    (check (not (mt:thread-alive-p thread)))
    (check (not (member thread (mt:list-all-threads))))
    (check (mt:main-thread-p))
    (check (eq (mt:join-thread mt:*current-thread* :default ':self) ':self)))

  ;; thread-joining
  (let ((threads (loop :repeat 50
                       :collect (mt:make-thread
                                 (lambda () (miser-internal/threads/threads::thread-id mt:*current-thread*))))))
    (dolist (thread threads)
      (check (eql (mt:join-thread thread) (miser-internal/threads/threads::thread-id thread)))))
  (let ((thread (miser-internal/threads/threads::%make-thread "unstarted")))
    (check (null (miser-internal/threads/threads::%join thread)))
    (check (null (miser-internal/threads/threads::thread-joined thread))))

  (%check-thread-frames)

  ;; synchronized-hash-tables
  (let* ((table (make-hash-table :synchronized t))
         (threads (loop :for k :below 4
                        :collect (mt:make-thread (lambda (k)
                                                   (dotimes (i 2000)
                                                     (setf (gethash (+ (* k 2000) i) table) i)))
                                                 :arguments (list k)))))
    (mapc 'mt:join-thread threads)
    (check (miser-ext:hash-table-synchronized-p table))
    (check (= (hash-table-count table) 8000))
    (check (loop :for k :below 8000 :always (eql (gethash k table) (mod k 2000)))))
  (let* ((table (make-hash-table))
         (threads (loop :repeat 4
                        :collect (mt:make-thread (lambda ()
                                                   (dotimes (i 1000)
                                                     (miser-ext:with-locked-hash-table (table)
                                                       (incf (gethash 'count table 0)))))))))
    (mapc 'mt:join-thread threads)
    (check (not (miser-ext:hash-table-synchronized-p table)))
    (check (= (gethash 'count table) 4000)))

  ;; interrupt-causes
  (let ((log '())
        (self mt:*current-thread*)
        (handler miser-internal/threads/threads::*interactive-interrupt*))
    (setf miser-internal/threads/threads::*interactive-interrupt* (lambda () (push ':ctrl-c log)))
    (unwind-protect
         (progn
           (push (lambda () (push ':function log)) (miser-internal/threads/threads::thread-interrupts self))
           (mt:without-interrupts
             (miser-internal/threads/threads::%interrupt t)
             (check (null log)))
           (check (equal (reverse log) '(:function :ctrl-c))))
      (setf miser-internal/threads/threads::*interactive-interrupt* handler)))

  ;; deferred-finalizers
  (let ((box (list nil)))
    (mt:join-thread (mt:make-thread 'register-garbage :arguments (list box)))
    (mt:without-interrupts
      (miser-internal/kernel/primitives:%gc nil)
      (miser-internal/threads/threads::%finalizers-pending)
      (check (null (car box))))
    (check (eq (car box) ':finalized)))

  ;; thread-local-specials
  (let ((*special* ':outer))
    (check (eq (mt:join-thread (mt:make-thread (lambda () *special*))) ':global))
    (check (eq (mt:join-thread (mt:make-thread (lambda ()
                                                 (let ((*special* ':inner))
                                                   *special*))))
               ':inner))
    (check (eq *special* ':outer)))

  ;; shared-defglobal
  (setq **shared-global** ':initial)
  (check (eq (mt:join-thread (mt:make-thread (lambda ()
                                               (let ((seen **shared-global**))
                                                 (setq **shared-global** ':updated)
                                                 seen))))
             ':initial))
  (check (eq **shared-global** ':updated))
  (setq **shared-global** 0)
  (mapc 'mt:join-thread
        (loop :repeat 4
              :collect (mt:make-thread (lambda ()
                                         (dotimes (i 1000)
                                           (mt:atomic-incf (symbol-value '**shared-global**)))))))
  (check (eql **shared-global** 4000))
  ;; Concurrent DEFGLOBAL runs the initializer once and never overwrites a
  ;; published value.
  (let* ((sym (make-symbol "CONCURRENT-GLOBAL"))
         (entered (mt:make-semaphore))
         (release (mt:make-semaphore))
         (runs (list 0))
         (t1 (mt:make-thread
              (lambda ()
                (eval `(miser-ext:defglobal ,sym
                         (progn
                           (mt:atomic-incf (car ',runs))
                           (mt:signal-semaphore ,entered)
                           (mt:wait-on-semaphore ,release)
                           11))))))
         (t2 nil))
    (mt:wait-on-semaphore entered)
    (setq t2 (mt:make-thread
              (lambda ()
                (eval `(miser-ext:defglobal ,sym
                         (progn
                           (mt:atomic-incf (car ',runs))
                           22))))))
    (sleep 0.02)
    (mt:signal-semaphore release)
    (mt:join-thread t1)
    (mt:join-thread t2)
    (check (eql (car runs) 1))
    (check (eql (symbol-value sym) 11)))
  ;; Direct SET + update while another thread is inside DEFGLOBAL's initializer
  ;; is preserved by atomic publish-if-unbound.
  (let* ((sym (make-symbol "RACE-SET-GLOBAL"))
         (entered (mt:make-semaphore))
         (release (mt:make-semaphore))
         (t1 (mt:make-thread
              (lambda ()
                (eval `(miser-ext:defglobal ,sym
                         (progn
                           (mt:signal-semaphore ,entered)
                           (mt:wait-on-semaphore ,release)
                           1)))))))
    (mt:wait-on-semaphore entered)
    (set sym 20)
    (mt:atomic-incf (symbol-value sym))
    (mt:signal-semaphore release)
    (mt:join-thread t1)
    (check (eql (symbol-value sym) 21)))

  ;; mutexes
  (let ((mutex (mt:make-mutex :name "counter"))
        (count 0))
    (dolist (thread (loop :repeat 4
                          :collect (mt:make-thread (lambda ()
                                                     (dotimes (i 1000)
                                                       (mt:with-mutex (mutex)
                                                         (setq count (+ count 1))))))))
      (mt:join-thread thread))
    (check (= count 4000))
    (check (mt:grab-mutex mutex))
    (check (mt:holding-mutex-p mutex))
    (check (null (mt:join-thread (mt:make-thread (lambda () (mt:grab-mutex mutex :waitp nil))))))
    (check (null (mt:join-thread (mt:make-thread (lambda () (mt:grab-mutex mutex :timeout 0.01))))))
    (check (eq (mt:with-recursive-lock (mutex) (mt:with-recursive-lock (mutex) ':nested)) ':nested))
    (let ((waiter (mt:make-thread (lambda () (mt:with-mutex (mutex) ':taken)))))
      (sleep 0.05)
      (mt:terminate-thread waiter)
      (check (eq (mt:join-thread waiter :default ':aborted) ':aborted))
      (check (mt:holding-mutex-p mutex)))
    (mt:release-mutex mutex)
    (check (null (mt:mutex-owner mutex))))

  ;; condition-variables
  (let ((mutex (mt:make-mutex))
        (queue (mt:make-waitqueue))
        (items '()))
    (let ((consumer (mt:make-thread (lambda ()
                                      (mt:with-mutex (mutex)
                                        (loop :until items
                                              :do (mt:condition-wait queue mutex))
                                        (pop items))))))
      (mt:with-mutex (mutex)
        (push ':item items)
        (mt:condition-notify queue))
      (check (eq (mt:join-thread consumer) ':item)))
    (mt:grab-mutex mutex)
    (check (null (mt:condition-wait queue mutex :timeout 0.01)))
    (check (null (mt:mutex-owner mutex)))
    (check (handler-case (progn (mt:condition-wait queue mutex :timeout 0.01) nil)
             (error () t)))
    (let* ((ready (mt:make-semaphore))
           (held nil)
           (waiter (mt:make-thread
                    (lambda ()
                      (catch 'out
                        (mt:with-mutex (mutex)
                          (unwind-protect
                               (progn (mt:signal-semaphore ready)
                                      (mt:condition-wait queue mutex))
                            (setq held (mt:holding-mutex-p mutex)))))))))
      (mt:wait-on-semaphore ready)
      (mt:interrupt-thread waiter (lambda () (throw 'out nil)))
      (mt:join-thread waiter)
      (check held)
      (check (null (mt:mutex-owner mutex)))))

  ;; semaphores-and-timed-joins
  (let* ((semaphore (mt:make-semaphore :count 1))
         (thread (mt:make-thread (lambda () (mt:wait-on-semaphore semaphore :n 2)))))
    (check (eq (mt:join-thread thread :timeout 0.01 :default ':waiting) ':waiting))
    (check (null (mt:try-semaphore semaphore 2)))
    (mt:signal-semaphore semaphore)
    (check (eql (mt:join-thread thread) 0))
    (check (null (mt:wait-on-semaphore semaphore :timeout 0.01)))
    (mt:signal-semaphore semaphore 3)
    (check (eql (mt:try-semaphore semaphore 2) 1))
    (check (eql (mt:semaphore-count semaphore) 1)))
  (let ((semaphore (mt:make-semaphore :count most-positive-fixnum)))
    (check (handler-case (progn (mt:signal-semaphore semaphore) nil)
             (type-error () t)))
    (check (eql (mt:semaphore-count semaphore) most-positive-fixnum))
    (check (handler-case (progn (mt:make-semaphore :count (1+ most-positive-fixnum)) nil)
             (type-error () t)))
    (check (handler-case (progn (mt:try-semaphore semaphore -1) nil)
             (type-error () t))))

  ;; thread-operations-check-their-arguments
  (let ((vector (vector 10 20 30)))
    (dolist (function (list (lambda () (mt:condition-broadcast vector))
                            (lambda () (mt:signal-semaphore vector))
                            (lambda () (mt:try-semaphore vector))
                            (lambda () (mt:wait-on-semaphore vector))
                            (lambda () (mt:release-mutex vector))
                            (lambda () (mt:thread-alive-p vector))
                            (lambda () (mt:compare-and-swap (atomic-box-count vector) 20 21))))
      (check (handler-case (progn (funcall function) nil)
               (type-error (condition) (eq (type-error-datum condition) vector)))))
    (check (equalp vector #(10 20 30))))

  ;; interrupts
  (let* ((semaphore (mt:make-semaphore))
         (thread (mt:make-thread (lambda () (mt:wait-on-semaphore semaphore) ':woken))))
    (mt:interrupt-thread thread (lambda () (mt:signal-semaphore semaphore)))
    (check (eq (mt:join-thread thread) ':woken))
    (let ((waiter (mt:make-thread (lambda () (loop (mt:wait-on-semaphore semaphore))))))
      (mt:terminate-thread waiter)
      (check (eq (mt:join-thread waiter :default ':aborted) ':aborted))
      (check (handler-case (progn (mt:join-thread waiter) nil)
               (mt:join-thread-error (condition)
                 (eq (mt:join-thread-problem condition) ':abort))))))

  ;; deferred-interrupts
  (let ((events '()))
    (mt:without-interrupts
      (mt:interrupt-thread mt:*current-thread* (lambda () (push ':interrupt events)))
      (mt:thread-yield)
      (push ':body events))
    (check (equal events '(:interrupt :body)))
    (mt:without-interrupts
      (mt:interrupt-thread mt:*current-thread* (lambda () (push ':local events)))
      (mt:thread-yield)
      (mt:with-local-interrupts
        (push ':inside events)))
    (check (equal (subseq events 0 2) '(:inside :local))))
  (let ((events '()))
    (block out
      (mt:without-interrupts
        (mt:interrupt-thread mt:*current-thread* (lambda () (push ':interrupt events)))
        (mt:thread-yield)
        (return-from out)))
    (check (equal events '(:interrupt)))
    (catch 'out
      (mt:without-interrupts
        (mt:interrupt-thread mt:*current-thread* (lambda () (push ':thrown events)))
        (mt:thread-yield)
        (throw 'out nil)))
    (check (equal events '(:thrown :interrupt))))

  ;; timeouts
  (check (eq (mt:with-timeout 1 ':quick) ':quick))
  (check (eql (handler-case (mt:with-timeout 0.01
                              (loop (sleep 0.001)))
                (mt:timeout (condition) (mt:timeout-seconds condition)))
              0.01))
  (let ((start (get-internal-real-time)))
    (check (handler-case (progn (mt:with-timeout 0.05 (sleep 10)) nil)
             (mt:timeout () t)))
    (check (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second))))
  (mt:with-timeout 1
    (mt:with-timeout 1
      (check (= (count "timeout" (mt:list-all-threads) :key 'mt:thread-name :test 'equal) 1))))
  (check (null (funcall miser-internal/kernel/system:*other-threads-hook*)))
  (check (null miser-internal/threads/threads::*timer*))

  ;; atomic-places
  (let ((cons (cons 'a 'b))
        (vector (vector 1 2))
        (box (make-atomic-box 0))
        (sub (make-atomic-sub-box 5)))
    (check (eq (mt:compare-and-swap (car cons) 'a 'c) 'a))
    (check (eq (mt:compare-and-swap (cdr cons) 'x 'd) 'b))
    (check (equal cons '(c . b)))
    (check (eql (mt:compare-and-swap (svref vector 1) 2 3) 2))
    (check (equalp vector #(1 3)))
    (check (eql (mt:compare-and-swap (atomic-box-count box) 0 4) 0))
    (check (eql (atomic-box-count box) 4))
    (check (eql (mt:compare-and-swap (atomic-box-count sub) 5 6) 5))
    (check (eql (mt:compare-and-swap (atomic-sub-box-count sub) 6 7) 6))
    (check (eql (atomic-box-count sub) 7))
    (let ((*atomic-count* 1))
      (check (eql (mt:compare-and-swap (symbol-value '*atomic-count*) 1 2) 1))
      (check (eql *atomic-count* 2)))
    (check (eql *atomic-count* 0))
    (check (handler-case (progn (mt:compare-and-swap (atomic-box-fixed box) 0 1) nil)
             (error () t)))
    (check (handler-case (progn (mt:compare-and-swap (svref vector 2) 0 1) nil)
             (type-error () t)))
    (check (eql (mt:atomic-incf (atomic-box-count box)) 4))
    (check (eql (mt:atomic-decf (svref vector 1) 5) 3))
    (check (eql (svref vector 1) -2))
    (setf (car cons) most-positive-fixnum)
    (check (eql (mt:atomic-incf (car cons)) most-positive-fixnum))
    (check (eql (car cons) most-negative-fixnum))
    (check (eql (mt:atomic-incf (symbol-value '*atomic-count*) 3) 0))
    (setq *atomic-count* 0)
    (setf (atomic-box-count box) 0)
    (mapc 'mt:join-thread
          (loop :repeat 4
                :collect (mt:make-thread (lambda ()
                                           (dotimes (i 1000)
                                             (mt:atomic-incf (atomic-box-count box)))))))
    (check (eql (atomic-box-count box) 4000))))
