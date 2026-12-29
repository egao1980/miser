(defpackage #:miser-fiber
  (:use)
  (:export
   #:fiber
   #:fiberp
   #:*default-fiber-stack-size*
   #:current-fiber
   #:make-fiber
   #:make-main-fiber
   #:with-fiber-thread
   #:with-fiber
   #:release-fiber
   #:fiber-name
   #:fiber-thread
   #:fiber-return-fiber
   #:fiber-state
   #:fiber-alive-p
   #:fiber-main-p
   #:fiber-released-p
   #:switch-fiber
   #:resume-fiber
   #:yield-fiber
   #:join-fiber
   #:interrupt-fiber
   #:with-fiber-pinned
   #:fiber-pinned-p
   #:fiber-pin-count
   #:fiber-migrate
   #:fiber-error
   #:fiber-error-fiber
   #:dead-fiber-error
   #:pinned-fiber-error
   #:pinned-fiber-error-depth
   #:fiber-thread-mismatch-error
   #:fiber-thread-mismatch-error-role
   #:fiber-state-error
   #:fiber-state-error-state
   #:fiber-state-error-expected
   #:no-current-fiber-error
   #:no-current-fiber-error-operation
   #:current-fiber-error
   #:current-fiber-error-operation
   #:fiber-callback-error
   #:fiber-storage-error
   #:fiber-return-error
   #:fiber-return-error-target
   #:fiber-return-error-condition)
  (:documentation
   "Miser's fibers: cooperatively scheduled stacks that a thread switches between.
A fiber has its own special bindings above those of the thread that runs it."))

;; The module's tape loads MISER-THREAD first, which fibers use for thread
;; identity, migration, and abort propagation. Only the tape does, since the
;; host loads this file for its package alone.
(eval-when (:load-toplevel)
  (require "miser-thread"))
