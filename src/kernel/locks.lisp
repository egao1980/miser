(defpackage #:miser-internal/kernel/locks
  (:use #:cl #:miser-internal/kernel/primitives)
  (:export
   #:cas-car
   #:make-lock
   #:lock-owner
   #:lock-payload
   #:try-grab-lock
   #:release-lock
   #:wait-lock-released
   #:call-with-lock
   #:with-lock
   #:with-deferred-interrupts
   #:call-with-system-lock)
  (:documentation
   "Low-level atomic compare-and-swap helpers and futex-backed internal locks
built directly on the VM's COMPARE-AND-SWAP, ATOMIC-ADD, PARK, and UNPARK
primitives, usable without loading MISER-THREAD."))

(in-package #:miser-internal/kernel/locks)

;;;; Atomic compare-and-swap

(declaim (inline cas-car))

(defun cas-car (cons old new)
  "Atomically replace the CAR of CONS with NEW if it is EQ to OLD, and return
the previous CAR."
  (%primitive 'compare-and-swap cons 0 old new))

;;;; Interrupt deferral

(defmacro with-deferred-interrupts (&body body)
  "Evaluate BODY with asynchronous interrupts and finalizers deferred,
restoring the previous deferral depth and polling pending interrupts on exit."
  (let ((depth (gensym "DEPTH")))
    `(let ((,depth (%primitive 'cleanup-depth)))
       (unwind-protect
            (progn
              (%primitive 'set-cleanup-depth (+ ,depth 1))
              ,@(or body '(nil)))
         ;; CLEANUP-END decrements cleanup-depth by 1 after this cleanup form.
         (%primitive 'set-cleanup-depth (+ ,depth 1))))))

;;;; Internal locks
;;;
;;; A lock is a 3-word simple vector of the VM id of the thread that holds it
;;; (or NIL), the number of waiting threads, and an optional caller payload
;;; (such as a hash table's synchronized flag).

(defconstant +lock-owner+ 1)
(defconstant +lock-waiters+ 2)
(defconstant +lock-payload+ 3)

(defun make-lock (&optional payload)
  "Return a new internal lock with optional caller PAYLOAD."
  (let ((lock (%allocate-vector ':simple-vector 3)))
    (%object-set-x lock +lock-waiters+ 0)
    (%object-set-x lock +lock-payload+ payload)
    lock))

(declaim (inline lock-owner lock-payload))

(defun lock-owner (lock)
  "Return the VM thread id currently holding LOCK, or NIL."
  (%object-ref-x lock +lock-owner+))

(defun lock-payload (lock)
  "Return the caller payload word stored in LOCK."
  (%object-ref-x lock +lock-payload+))

(defun try-grab-lock (lock self)
  "Try once to take LOCK for VM thread id SELF; return T if acquired, else NIL."
  (null (%primitive 'compare-and-swap lock +lock-owner+ nil self)))

(defun %park-lock (lock owner &optional timeout)
  "Park on LOCK while its owner remains OWNER, for at most TIMEOUT internal
time units (or indefinitely if NIL), maintaining the waiter count even on
nonlocal exit."
  (let ((waiting nil))
    (unwind-protect
         (progn
           (setq waiting (%primitive 'atomic-add lock +lock-waiters+ 1))
           (%primitive 'park lock +lock-owner+ owner timeout))
      (when waiting
        (%primitive 'atomic-add lock +lock-waiters+ -1)))))

(defun grab-lock (lock self)
  "Take LOCK for VM thread id SELF, parking while another thread holds it."
  (loop
    (let ((owner (%primitive 'compare-and-swap lock +lock-owner+ nil self)))
      (when (null owner)
        (return t))
      (%park-lock lock owner))))

(defun release-lock (lock self)
  "Release LOCK if VM thread id SELF holds it, waking any waiters."
  (when (and (eql (%primitive 'compare-and-swap lock +lock-owner+ self nil) self)
             (> (%primitive 'atomic-add lock +lock-waiters+ 0) 0))
    (%primitive 'unpark lock +lock-owner+)))

(defun wait-lock-released (lock timeout)
  "Wait up to TIMEOUT internal time units for LOCK to have no owner. Return T
if LOCK became free, or NIL if TIMEOUT elapsed first."
  (let ((deadline (+ (get-internal-real-time) timeout)))
    (loop
      (let ((owner (%object-ref-x lock +lock-owner+)))
        (unless owner
          (return t))
        (let ((left (- deadline (get-internal-real-time))))
          (when (<= left 0)
            (return nil))
          (%park-lock lock owner left))))))

(defun call-with-lock (lock function &key (wait-p t))
  "Call FUNCTION while holding LOCK (re-entrant for the owning thread) and
return its values. If WAIT-P is NIL and another thread holds LOCK, return NIL
without calling FUNCTION."
  (let ((self (%primitive 'current-thread)))
    (cond ((eql (%object-ref-x lock +lock-owner+) self)
           (funcall function))
          (t
           (unwind-protect
                (cond (wait-p
                       (grab-lock lock self)
                       (funcall function))
                      ((try-grab-lock lock self)
                       (funcall function))
                      (t nil))
             (release-lock lock self))))))

(defmacro with-lock ((lock &key (wait-p t)) &body body)
  "Evaluate BODY while holding LOCK, returning its values (or NIL if WAIT-P is
false and LOCK is held by another thread)."
  (let ((fn (gensym "LOCK-BODY")))
    `(flet ((,fn () ,@body))
       (declare (%trusted-dynamic-extent #',fn))
       (call-with-lock ,lock #',fn :wait-p ,wait-p))))

(defun call-with-system-lock (lock function)
  "Call FUNCTION while holding LOCK (re-entrant for the owning thread), with
interrupts and finalizers deferred while LOCK is taken, held, and released,
while still parking interruptibly if another thread holds LOCK."
  (let ((self (%primitive 'current-thread)))
    (cond ((eql (%object-ref-x lock +lock-owner+) self)
           (funcall function))
          (t (let ((depth (%primitive 'cleanup-depth))
                   (taken nil))
               (unwind-protect
                    (progn
                      (loop
                        (%primitive 'set-cleanup-depth (+ depth 1))
                        (let ((owner (%primitive 'compare-and-swap lock +lock-owner+ nil self)))
                          (when (null owner)
                            (setq taken t)
                            (return))
                          (%primitive 'set-cleanup-depth depth)
                          (%park-lock lock owner)))
                      (funcall function))
                 (when taken
                   (release-lock lock self))))))))
