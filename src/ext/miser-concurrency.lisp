(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "MISER-THREAD")
    (require "miser-thread")))

(defpackage #:miser-concurrency
  (:use)
  (:export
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
   "Miser's concurrent data structures: thread-safe FIFO mailboxes and related
synchronization collections built on MISER-THREAD."))
