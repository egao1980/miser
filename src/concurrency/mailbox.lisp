(defpackage #:miser-internal/concurrency/mailbox
  (:use #:cl)
  (:local-nicknames (#:mt #:miser-thread))
  (:import-from #:miser-internal/kernel/primitives #:%set-documentation)
  (:import-from #:miser-ext #:lock-package #:unlock-package)
  (:import-from #:miser-concurrency
                #:mailbox
                #:mailboxp
                #:make-mailbox
                #:mailbox-name
                #:mailbox-empty-p
                #:mailbox-count
                #:send-message
                #:receive-message
                #:receive-message-no-hang
                #:receive-pending-messages)
  (:documentation
   "Thread-safe FIFO mailboxes for MISER-CONCURRENCY."))

(in-package #:miser-internal/concurrency/mailbox)

;; Allow explicit reloads of miser-concurrency.tape; re-locked at the end.
(unlock-package "MISER-CONCURRENCY")

(defstruct (mailbox (:constructor %make-mailbox (name))
                    (:conc-name %mailbox-)
                    (:predicate mailboxp)
                    (:copier nil)
                    (:print-object %print-mailbox))
  "A thread-safe FIFO queue of messages."
  (lock (mt:make-mutex :name "mailbox"))
  (queue (mt:make-waitqueue :name "mailbox"))
  (head '())
  (tail '())
  (count 0)
  (name nil))

(%set-documentation 'mailboxp 'function "True if OBJECT is a mailbox.")

(defun %print-mailbox (mailbox stream)
  (print-unreadable-object (mailbox stream :type t :identity t)
    (format stream "~@[~S ~](~D)" (%mailbox-name mailbox) (%mailbox-count mailbox))))

(defun %check-mailbox (mailbox)
  (unless (mailboxp mailbox)
    (error 'type-error :datum mailbox :expected-type 'mailbox)))

(defun %deadline (timeout)
  (when timeout
    (unless (and (realp timeout) (>= timeout 0))
      (error 'type-error :datum timeout :expected-type '(or null (real 0))))
    (+ (get-internal-real-time) (round (* timeout internal-time-units-per-second)))))

(defun make-mailbox (&key name initial-contents)
  "Return a new FIFO mailbox, optionally named NAME and pre-populated with
the elements of INITIAL-CONTENTS in sequence order."
  (let ((mailbox (%make-mailbox name)))
    (when initial-contents
      (map nil (lambda (item) (send-message mailbox item)) initial-contents))
    mailbox))

(defun mailbox-name (mailbox)
  "Return the name of MAILBOX, or NIL."
  (%check-mailbox mailbox)
  (%mailbox-name mailbox))

(defun mailbox-empty-p (mailbox)
  "True if MAILBOX currently contains no messages."
  (%check-mailbox mailbox)
  (mt:with-mutex ((%mailbox-lock mailbox))
    (null (%mailbox-head mailbox))))

(defun mailbox-count (mailbox)
  "Return the number of messages currently queued in MAILBOX."
  (%check-mailbox mailbox)
  (mt:with-mutex ((%mailbox-lock mailbox))
    (%mailbox-count mailbox)))

(defun send-message (mailbox message)
  "Append MESSAGE to MAILBOX, notify one waiting receiver if any, and
return MESSAGE."
  (%check-mailbox mailbox)
  (let ((cell (list message)))
    (mt:with-mutex ((%mailbox-lock mailbox))
      (let ((tail (%mailbox-tail mailbox)))
        (cond (tail (setf (cdr tail) cell
                          (%mailbox-tail mailbox) cell))
              (t (setf (%mailbox-head mailbox) cell
                       (%mailbox-tail mailbox) cell))))
      (setf (%mailbox-count mailbox) (+ (%mailbox-count mailbox) 1))
      (mt:condition-notify (%mailbox-queue mailbox))))
  message)

(defun %pop-mailbox-locked (mailbox)
  (let* ((cell (%mailbox-head mailbox))
         (next (cdr cell)))
    (setf (%mailbox-head mailbox) next)
    (unless next
      (setf (%mailbox-tail mailbox) nil))
    (setf (%mailbox-count mailbox) (- (%mailbox-count mailbox) 1))
    (car cell)))

(defun receive-message-no-hang (mailbox)
  "Remove the oldest message from MAILBOX and return (VALUES MESSAGE T).
Return (VALUES NIL NIL) if MAILBOX is empty. This can wait for the mailbox
lock but never waits for a message."
  (%check-mailbox mailbox)
  (mt:with-mutex ((%mailbox-lock mailbox))
    (cond ((%mailbox-head mailbox) (values (%pop-mailbox-locked mailbox) t))
          (t (values nil nil)))))

(defun receive-message (mailbox &key timeout)
  "Remove the oldest message from MAILBOX and return (VALUES MESSAGE T).
Return (VALUES NIL NIL) on timeout. TIMEOUT is in seconds and includes
time spent waiting for the mailbox lock. Use NIL to wait indefinitely
or zero to try once without waiting."
  (%check-mailbox mailbox)
  (let ((deadline (%deadline timeout))
        (lock (%mailbox-lock mailbox))
        (queue (%mailbox-queue mailbox))
        (held nil))
    (mt:without-interrupts
      (unwind-protect
           (progn
             (setq held
                   (cond ((null deadline)
                          (mt:allow-with-interrupts (mt:grab-mutex lock)))
                         ((zerop timeout)
                          (mt:grab-mutex lock :waitp nil))
                         (t
                          (let ((left (- deadline (get-internal-real-time))))
                            (cond ((<= left 0)
                                   (mt:grab-mutex lock :waitp nil))
                                  (t (mt:allow-with-interrupts
                                       (mt:grab-mutex lock :timeout (/ left internal-time-units-per-second)))))))))
             (unless held
               (return-from receive-message (values nil nil)))
             (loop
               (when (%mailbox-head mailbox)
                 (return (values (%pop-mailbox-locked mailbox) t)))
               (cond ((null deadline)
                      (mt:allow-with-interrupts (mt:condition-wait queue lock)))
                     (t (let ((left (- deadline (get-internal-real-time))))
                          (when (<= left 0)
                            (return (values nil nil)))
                          (unless (mt:allow-with-interrupts
                                    (mt:condition-wait queue lock
                                                       :timeout (/ left internal-time-units-per-second)))
                            ;; Timed out without reacquiring LOCK.
                            (setq held nil)
                            (return (values nil nil))))))))
        (when held
          (mt:release-mutex lock))))))

(defun receive-pending-messages (mailbox &optional n)
  "Remove and return up to N (or all, when N is NIL) pending messages from
MAILBOX in FIFO order without blocking."
  (%check-mailbox mailbox)
  (when n
    (unless (and (integerp n) (>= n 0))
      (error 'type-error :datum n :expected-type '(integer 0))))
  (mt:with-mutex ((%mailbox-lock mailbox))
    (cond ((or (null (%mailbox-head mailbox)) (eql n 0)) '())
          ((or (null n) (>= n (%mailbox-count mailbox)))
           (prog1 (%mailbox-head mailbox)
             (setf (%mailbox-head mailbox) nil
                   (%mailbox-tail mailbox) nil
                   (%mailbox-count mailbox) 0)))
          (t (let ((result '()))
               (dotimes (i n (nreverse result))
                 (push (%pop-mailbox-locked mailbox) result)))))))

(lock-package "MISER-CONCURRENCY")
(provide "miser-concurrency")
(provide "MISER-CONCURRENCY")
