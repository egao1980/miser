(defpackage #:miser-internal/threads/fibers
  (:use #:cl #:miser-internal/kernel/primitives)
  ;; *CURRENT-THREAD* is defined there, and a thread holds its main fiber and VM id.
  (:import-from #:miser-internal/threads/threads
                #:thread-fiber #:thread-id #:%abort-thread
                #:*interrupts-enabled* #:*allow-with-interrupts*
                #:%rearm-deferred #:%deliver-deferred #:%cancel-fiber-timeouts
                #:*defer-interrupt-hook*
                #:*current-fiber-hook* #:*expire-fiber-timeout-hook*)
  (:import-from #:miser-internal/kernel/system #:*exit-catch* #:%exit)
  (:import-from #:miser-internal/compiler/target #:*switch-failures*)
  (:import-from #:miser-internal/conditions/signals #:*handler-clusters*)
  (:import-from #:miser-internal/conditions/restarts #:*restart-clusters* #:*condition-restarts*)
  (:import-from #:miser-thread #:*current-thread* #:threadp #:thread-alive-p
                #:thread-yield #:interrupt-thread #:interrupt-thread-error
                #:timeout #:make-mutex #:with-mutex #:without-interrupts)
  (:import-from #:miser-fiber
                #:fiber #:fiberp #:*default-fiber-stack-size* #:current-fiber #:make-fiber
                #:make-main-fiber #:with-fiber-thread #:with-fiber #:release-fiber
                #:fiber-name #:fiber-thread #:fiber-return-fiber #:fiber-state
                #:fiber-alive-p #:fiber-main-p #:fiber-released-p #:switch-fiber
                #:resume-fiber #:yield-fiber #:join-fiber #:interrupt-fiber
                #:with-fiber-pinned #:fiber-pinned-p #:fiber-pin-count #:fiber-migrate
                #:fiber-error #:fiber-error-fiber #:dead-fiber-error #:pinned-fiber-error
                #:pinned-fiber-error-depth #:fiber-thread-mismatch-error
                #:fiber-thread-mismatch-error-role #:fiber-state-error
                #:fiber-state-error-state #:fiber-state-error-expected
                #:no-current-fiber-error #:no-current-fiber-error-operation
                #:current-fiber-error #:current-fiber-error-operation
                #:fiber-callback-error #:fiber-storage-error #:fiber-return-error
                #:fiber-return-error-target #:fiber-return-error-condition)
  (:documentation
   "Fibers, built on the VM's first-class STACK object and six primitives:
MAKE-STACK, SWITCH-STACK, RELEASE-STACK, STACK-STATE, MIGRATE-STACK, and
FIBER-CLEANUP-HOLD.

The VM owns each stack's lifecycle state (NEW, SUSPENDED, RUNNING, DEAD) and
owning OS thread id. Switching passes a list of values directly without extra
cell rotation, and finishing a fiber unwinds its bindings and frees its OS
stacks right inside SWITCH-STACK. Unreachable parked fibers are also reclaimed
automatically by the collector; RELEASE-FIBER frees OS stacks eagerly.

A thread's own stacks are a main fiber held by the thread. Its special bindings
stay in place while the thread runs other fibers, which see them under their
own; a non-main fiber's bindings leave the thread when it is suspended."))

(in-package #:miser-internal/threads/fibers)

(defvar *default-fiber-stack-size* nil
  "The size in bytes of the register stack of a fiber that MAKE-FIBER makes,
or NIL for the VM's default (8 MB on 64-bit targets, 256 KB on 32-bit and
WebAssembly). A stack commits the memory that it uses, not its full size.")

(defvar *fiber* nil
  "The non-main fiber whose stacks currently run, or NIL on a thread's own stacks.")

(defvar *in-return-error* nil
  "True while signaling FIBER-RETURN-ERROR so interrupts stay deliverable in its debugger.")

(defvar *entry-handlers* (list '())
  "Private empty-cluster sentinel for *HANDLER-CLUSTERS* inside %ENTRY, distinct
from the NIL binding used by the standard debugger.")

(defvar *migrate-lock* (make-mutex :name "fiber-migrate")
  "Serializes concurrent FIBER-MIGRATE calls so FIBER-THREAD never lags MIGRATE-STACK.")

(defvar *escape* (list ':escape)
  "Private sentinel tagging an unhandled condition or thread abort passed back
across SWITCH-STACK when a fiber ends abnormally.")

(defvar *resume* (list ':resume)
  "Private sentinel tagging a resume payload so the resumed fiber records its
new RETURN-FIBER and CALLER only after SWITCH-STACK has atomically claimed it.")

(defvar *inherit* (list ':inherit)
  "Private sentinel tagging a finishing switch into a parked sibling so the
recipient inherits the exiting fiber's CALLER and CALL-DEPTH.")

(defstruct (fiber (:constructor %make-fiber (function name stack thread))
                  (:predicate fiberp)
                  (:copier nil)
                  (:print-object %print-fiber))
  "A cooperatively scheduled stack that a thread can switch to."
  ;; Pending conditions queued by INTERRUPT-FIBER, newest first, updated with CAS.
  (pending '())
  ;; Expired WITH-TIMEOUT entries (TIMEOUT . THUNK), updated with CAS; kept
  ;; until delivered so migration while deferring interrupts never loses them.
  (timeouts '())
  (function nil :read-only t)
  (name nil :read-only t)
  (stack nil :read-only t)
  (thread nil)
  (return-fiber nil)
  ;; Acyclic active call-stack link and depth (0 for main, >= 1 while active on
  ;; the thread's call stack, NIL while parked off the active chain).
  (caller nil)
  (call-depth nil)
  (pin-count 0)
  ;; True once %ENTRY has ended the fiber normally or via an escaping condition.
  (finished nil)
  ;; True once RELEASE-FIBER has explicitly released the fiber.
  (released nil)
  ;; True once this fiber has armed a WITH-TIMEOUT, so RELEASE-FIBER skips
  ;; scanning *TIMEOUTS* for fibers that never used timeouts.
  (has-timeout nil))

(defconstant +fiber-pending+ 2
  "The word of a fiber that holds its pending conditions.")

(defconstant +fiber-timeouts+ 3
  "The word of a fiber that holds its expired WITH-TIMEOUT entries.")

(defconstant +timeout-active-word+ 4
  "The word of a MISER-THREAD timeout vector that holds its active flag (slot 3).")

;;;; Conditions

(define-condition fiber-error (error)
  ((fiber :initarg :fiber :initform nil :reader fiber-error-fiber))
  (:documentation "An error that concerns a fiber."))

(define-condition dead-fiber-error (fiber-error) ()
  (:report (lambda (condition stream)
             (format stream "~S has ended or was released." (fiber-error-fiber condition))))
  (:documentation "Signaled by an operation on a fiber that has ended or was released."))

(define-condition pinned-fiber-error (fiber-error)
  ((depth :initarg :depth :reader pinned-fiber-error-depth))
  (:report (lambda (condition stream)
             (format stream "~S is pinned ~D deep, and cannot be suspended."
                     (fiber-error-fiber condition) (pinned-fiber-error-depth condition))))
  (:documentation "Signaled when a pinned fiber is asked to switch away."))

(define-condition fiber-thread-mismatch-error (fiber-error)
  ((role :initarg :role :reader fiber-thread-mismatch-error-role))
  (:report (lambda (condition stream)
             (format stream "~S, the fiber to switch ~(~A~), belongs to another thread; ~
                             FIBER-MIGRATE moves a suspended fiber."
                     (fiber-error-fiber condition)
                     (fiber-thread-mismatch-error-role condition))))
  (:documentation "Signaled when a switch names a fiber of another thread, with a role of
:FROM or :TO."))

(define-condition fiber-state-error (fiber-error)
  ((state :initarg :state :reader fiber-state-error-state)
   (expected :initarg :expected :reader fiber-state-error-expected))
  (:report (lambda (condition stream)
             (format stream "~S is ~(~A~), but must be ~{~(~A~)~^ or ~}."
                     (fiber-error-fiber condition) (fiber-state-error-state condition)
                     (fiber-state-error-expected condition))))
  (:documentation "Signaled when a fiber is not in a state that an operation accepts."))

(define-condition no-current-fiber-error (fiber-error)
  ((operation :initarg :operation :initform nil :reader no-current-fiber-error-operation))
  (:report (lambda (condition stream)
             (format stream "~@[~A: ~]the thread runs no fiber; MAKE-MAIN-FIBER or ~
                             WITH-FIBER-THREAD gives it one."
                     (no-current-fiber-error-operation condition))))
  (:documentation "Signaled by an operation that needs a current fiber on a thread without one."))

(define-condition current-fiber-error (fiber-error)
  ((operation :initarg :operation :initform nil :reader current-fiber-error-operation))
  (:report (lambda (condition stream)
             (format stream "~@[~A: ~]the thread already runs ~S."
                     (current-fiber-error-operation condition) (fiber-error-fiber condition))))
  (:documentation "Signaled by an operation that needs a thread without a current fiber."))

(define-condition fiber-callback-error (fiber-error) ()
  (:report (lambda (condition stream)
             (format stream "~S cannot be suspended inside a foreign callback."
                     (fiber-error-fiber condition))))
  (:documentation "Signaled when a fiber is asked to switch away while a foreign function
that it called is calling back into Lisp."))

(define-condition fiber-storage-error (fiber-error storage-condition) ()
  (:report (lambda (condition stream)
             (format stream "There is no memory for the stacks of ~S."
                     (fiber-error-fiber condition))))
  (:documentation "Signaled when the stacks of a new fiber cannot be made."))

(define-condition fiber-return-error (fiber-error)
  ((target :initarg :target :reader fiber-return-error-target)
   (code :initarg :code :initform nil :reader fiber-return-error-code)
   (condition :initarg :condition :initform nil :reader fiber-return-error-condition))
  (:report (lambda (condition stream)
             (format stream "~S ended~@[ with ~A~], but cannot return to ~S~@[ (the VM's code is ~D)~]."
                     (fiber-error-fiber condition)
                     (fiber-return-error-condition condition)
                     (fiber-return-error-target condition)
                     (fiber-return-error-code condition))))
  (:documentation "Signaled in a fiber that ended when the fiber that resumed it last
cannot be continued."))

;;;; Accessor documentation

(%set-documentation 'fiberp 'function
                    (%cold-string "True if OBJECT is a fiber."))
(%set-documentation 'fiber-name 'function
                    (%cold-string "Return the name of FIBER, or NIL if it has none."))
(%set-documentation 'fiber-thread 'function
                    (%cold-string "Return the thread that FIBER belongs to, or NIL if it was released."))
(%set-documentation 'fiber-return-fiber 'function
                    (%cold-string "Return the fiber that resumed FIBER last, or NIL if none has."))
(%set-documentation 'fiber-pin-count 'function
                    (%cold-string "Return how many WITH-FIBER-PINNED forms pin FIBER."))
(%set-documentation 'fiber-error-fiber 'function
                    (%cold-string "Return the fiber that the FIBER-ERROR concerns, or NIL."))
(%set-documentation 'pinned-fiber-error-depth 'function
                    (%cold-string "Return how many pins the fiber of the PINNED-FIBER-ERROR had."))
(%set-documentation 'fiber-thread-mismatch-error-role 'function
                    (%cold-string "Return which fiber of the switch belongs to another thread, :FROM or :TO."))
(%set-documentation 'fiber-state-error-state 'function
                    (%cold-string "Return the state that the fiber of the FIBER-STATE-ERROR was in."))
(%set-documentation 'fiber-state-error-expected 'function
                    (%cold-string "Return a list of the states that the operation accepts."))
(%set-documentation 'no-current-fiber-error-operation 'function
                    (%cold-string "Return the name of the operation that needed a current fiber, or NIL."))
(%set-documentation 'fiber-return-error-target 'function
                    (%cold-string "Return the fiber that the fiber of the FIBER-RETURN-ERROR could not return to."))
(%set-documentation 'fiber-return-error-condition 'function
                    (%cold-string "Return the serious condition that ended the fiber of the FIBER-RETURN-ERROR, or NIL."))
(%set-documentation 'current-fiber-error-operation 'function
                    (%cold-string "Return the name of the operation that needed a thread without a fiber, or NIL."))

;;;; States

(defun %check-fiber (fiber)
  (unless (fiberp fiber)
    (error 'type-error :datum fiber :expected-type 'fiber)))

(defun fiber-released-p (fiber)
  "True if FIBER was released. The fibers of the process that saved a world
are released in the world."
  (%check-fiber fiber)
  (or (fiber-released fiber)
      (and (not (fiber-finished fiber))
           (eql (%primitive 'stack-state (fiber-stack fiber)) 3))))

(defun current-fiber ()
  "Return the fiber that the current thread runs, or NIL if it runs none."
  (or *fiber*
      (let ((main (thread-fiber *current-thread*)))
        (and main (not (fiber-released-p main)) main))))

(defun fiber-main-p (fiber)
  "True if FIBER stands for a thread's own stacks."
  (%check-fiber fiber)
  (null (fiber-function fiber)))

(defun fiber-state (fiber)
  "Return the state of FIBER: :NEW, :RUNNABLE, :RUNNING, or :DEAD."
  (%check-fiber fiber)
  (cond ((fiber-released fiber) ':dead)
        (t (case (%primitive 'stack-state (fiber-stack fiber))
             (0 ':new)
             (1 ':runnable)
             (2 ':running)
             (t ':dead)))))

(defun fiber-alive-p (fiber)
  "True if FIBER has not ended and was not released."
  (not (eq (fiber-state fiber) ':dead)))

(defun fiber-pinned-p (fiber)
  "True if FIBER is pinned, so that it cannot switch away."
  (%check-fiber fiber)
  (plusp (fiber-pin-count fiber)))

(defun %print-fiber (fiber stream)
  (print-unreadable-object (fiber stream :type t :identity t)
    (format stream "~@[~S ~]~(~A~)" (fiber-name fiber) (fiber-state fiber))))

;;;; Making and releasing

(defun %cas-push (fiber word reader item)
  "Atomically cons ITEM onto the list stored at WORD of FIBER."
  (loop
    (let ((old (funcall reader fiber)))
      (when (eq (%primitive 'compare-and-swap fiber word old (cons item old)) old)
        (return item)))))

(defun %unpack-resume (fiber payload)
  "If PAYLOAD starts with *RESUME*, update FIBER's RETURN-FIBER and CALLER /
CALL-DEPTH from it and return the remaining values list; else return PAYLOAD."
  (cond ((and (consp payload) (eq (car payload) *resume*))
         (let ((from (cadr payload))
               (set-return (caddr payload))
               (set-caller (cadddr payload)))
           (when set-return
             (setf (fiber-return-fiber fiber) from))
           (when set-caller
             (setf (fiber-caller fiber) from
                   (fiber-call-depth fiber) (1+ (or (fiber-call-depth from) 0))))
           (cddddr payload)))
        (t payload)))

(defun %remove-expired-timeout (fiber entry)
  "Atomically remove ENTRY (and any already-inactive entries) from FIBER's timeout list."
  (loop
    (let ((old (fiber-timeouts fiber)))
      (when (null old)
        (return))
      (let ((new (remove-if (lambda (item)
                              (or (eq item entry) (not (svref (car item) 3))))
                            old)))
        (when (eq (%primitive 'compare-and-swap fiber +fiber-timeouts+ old new) old)
          (return))))))

(defun %deliver-expired-timeouts (fiber)
  "Prune inactive timeout entries on FIBER and post any still-active expired
timeouts to *CURRENT-THREAD* via INTERRUPT-THREAD so normal cleanup, hold, and
WITHOUT-INTERRUPTS deferral rules apply. Active entries stay listed until the
deliver thunk actually fires, so migrating while deferred never loses them."
  (let ((entries (fiber-timeouts fiber)))
    (when entries
      (let ((active nil)
            (stale nil))
        (dolist (entry entries)
          (cond ((svref (car entry) 3) (push entry active))
                (t (setq stale t))))
        (when stale
          (%remove-expired-timeout fiber nil))
        (when active
          (dolist (entry active)
            (interrupt-thread *current-thread* (cdr entry)))
          (when *interrupts-enabled*
            (%deliver-deferred)))))))

(defun %deliver-pending (fiber)
  "Deliver expired timeouts (respecting deferral) and signal the oldest
condition that INTERRUPT-FIBER left for FIBER. Other queued conditions stay
for later resumes."
  (%deliver-expired-timeouts fiber)
  (loop
    (let ((pending (fiber-pending fiber)))
      (when (null pending)
        (return))
      (let ((rest (butlast pending))
            (oldest (car (last pending))))
        (when (eq (%primitive 'compare-and-swap fiber +fiber-pending+ pending rest)
                  pending)
          (error oldest))))))

(defun %unwind-call-chain (from to)
  "Clear FIBER-CALL-DEPTH on FROM and its callers strictly above TO; return an
alist of (fiber . old-depth) to restore if SWITCH-STACK fails."
  (let ((saved '()))
    (do ((cur from (fiber-caller cur)))
        ((or (null cur) (eq cur to) (fiber-main-p cur)
             (not (eq (fiber-thread cur) *current-thread*)))
         saved)
      (let ((d (fiber-call-depth cur)))
        (when d
          (push (cons cur d) saved)
          (setf (fiber-call-depth cur) nil))))))

(defun %restore-call-chain (saved)
  (dolist (entry saved)
    (setf (fiber-call-depth (car entry)) (cdr entry))))

(defun %splice-from-caller-chain (target same-thread-p)
  "Remove TARGET from the active CALLER chain without severing links to
ancestors above TARGET."
  (setf (fiber-call-depth target) nil)
  (when same-thread-p
    (let ((next (fiber-caller target)))
      (do ((cur (current-fiber) (fiber-caller cur)))
          ((null cur))
        (when (eq (fiber-caller cur) target)
          (setf (fiber-caller cur) next)
          (return))))
    (setf (fiber-caller target) nil)))

(defun %fallback-target (fiber skip)
  "Return the nearest live, runnable caller of FIBER owned by *CURRENT-THREAD*
other than SKIP, falling back to the current thread's main fiber."
  (do ((cur (fiber-caller fiber) (fiber-caller cur)))
      ((null cur)
       (let ((main (thread-fiber *current-thread*)))
         (and main (not (eq main skip)) (not (fiber-released-p main)) main)))
    (when (and (not (eq cur skip))
               (not (fiber-released-p cur))
               (eq (fiber-thread cur) *current-thread*)
               (eq (fiber-state cur) ':runnable))
      (return cur))))

(defun %finish-switch (fiber target exit-payload)
  "Switch away from finishing FIBER to TARGET with EXIT-PAYLOAD. If TARGET is a
parked sibling off the active chain, pass FIBER's CALLER and CALL-DEPTH so
TARGET inherits FIBER's place on the chain without referencing dead FIBER."
  (%rearm-deferred)
  (let* ((inheriting (and (not (fiber-main-p target))
                          (null (fiber-call-depth target))))
         (payload (cond (inheriting
                         (list* *inherit* (fiber-caller fiber) (fiber-call-depth fiber)
                                exit-payload))
                        (t exit-payload)))
         (unwound (cond (inheriting '())
                        (t (%unwind-call-chain fiber target)))))
    (setf (fiber-finished fiber) t)
    (let ((code (%primitive 'switch-stack (fiber-stack target) payload t)))
      ;; Only reached if the switch failed.
      (setf (fiber-finished fiber) nil)
      (%restore-call-chain unwound)
      code)))

(defun %entry (fiber payload)
  "The entry function of FIBER's stacks, called with the payload passed to the
switch that starts it. The VM starts the stack at cleanup depth 1 so interrupts
wait until the catch, restart, and handler contours are established and while
exiting after they unwind. This never returns."
  (let ((*fiber* fiber)
        (*handler-clusters* *entry-handlers*)
        (*restart-clusters* '())
        (*condition-restarts* '())
        (*interrupts-enabled* t)
        (*allow-with-interrupts* t)
        (initial-values (%unpack-resume fiber payload)))
    (let* ((escaped nil)
           (escape-kind nil)
           (values (block run
                     (let ((exit-code
                             (catch '%exit
                               (catch '%abort-thread
                                 (return-from run
                                   (handler-case
                                       (restart-case
                                           (prog1
                                               (multiple-value-list
                                                (progn
                                                  (%primitive 'set-cleanup-depth 0)
                                                  (when *interrupts-enabled*
                                                    (%deliver-deferred))
                                                  (%deliver-pending fiber)
                                                  (apply (fiber-function fiber) initial-values)))
                                             (%primitive 'set-cleanup-depth 1))
                                         (abort ()
                                           :report (lambda (stream)
                                                     (format stream "Terminate ~S." fiber))
                                           (setq escape-kind ':abort)
                                           '()))
                                     ;; Catch serious conditions including stack exhaustion.
                                     (serious-condition (condition)
                                       (setq escape-kind ':condition
                                             escaped condition)
                                       '()))))
                               (setq escape-kind ':abort-thread)
                               (return-from run '()))))
                       (setq escape-kind ':exit
                             escaped exit-code)
                       '())))
           (target (fiber-return-fiber fiber))
           (exit-payload (case escape-kind
                           (:abort-thread (cons *escape* ':abort-thread))
                           (:abort (cons *escape* ':abort))
                           (:exit (cons *escape* (cons ':exit escaped)))
                           (:condition (cons *escape* (cons ':condition escaped)))
                           (t values)))
           (code nil))
      (when (and target (not (fiber-released-p target)))
        (setq code (%finish-switch fiber target exit-payload)))
      ;; For thread/process escapes and timeouts, fall back to the nearest live
      ;; caller on this thread (and ultimately main) when RETURN-FIBER is dead.
      (when (or (member escape-kind '(:abort-thread :exit :abort))
                (and (eq escape-kind ':condition) (typep escaped 'timeout)))
        (let ((fallback (%fallback-target fiber target)))
          (when fallback
            (setq code (%finish-switch fiber fallback exit-payload)))))
      ;; No direct return fiber was reachable: keep EXIT, ABORT-THREAD, and
      ;; ABORT restart active while signaling FIBER-RETURN-ERROR, routing any
      ;; escape to the nearest live caller (or main).
      (let ((fallback-payload
              (block done
                (let ((exit-code
                        (catch '%exit
                          (catch '%abort-thread
                            (restart-case
                                (let ((*in-return-error* t))
                                  (%primitive 'set-cleanup-depth 0)
                                  (%primitive 'fiber-cleanup-hold nil)
                                  (unwind-protect
                                       (progn
                                         (when *interrupts-enabled*
                                           (%deliver-deferred))
                                         (error 'fiber-return-error
                                                :fiber fiber :target target :code code
                                                :condition (cond ((eq escape-kind ':condition) escaped)
                                                                 (t nil))))
                                    (%primitive 'fiber-cleanup-hold t)))
                              (abort ()
                                :report (lambda (stream)
                                          (format stream "Terminate ~S." fiber))
                                (return-from done (cons *escape* ':abort)))))
                          (return-from done (cons *escape* ':abort-thread)))))
                  (cons *escape* (cons ':exit exit-code))))))
        (%primitive 'set-cleanup-depth 1)
        (let ((fallback (%fallback-target fiber nil)))
          (when fallback
            (%finish-switch fiber fallback fallback-payload)))))))

(defun make-main-fiber (&key name)
  "Make a fiber that stands for the current thread's own stacks, make it the
thread's current fiber, and return it. The thread must run no fiber."
  (let ((existing (current-fiber)))
    (when existing
      (error 'current-fiber-error :fiber existing :operation 'make-main-fiber)))
  (let ((main (%make-fiber nil name (%primitive 'make-stack nil nil) *current-thread*)))
    (setf (fiber-call-depth main) 0
          (thread-fiber *current-thread*) main)))

(defun make-fiber (function &key name (stack-size *default-fiber-stack-size*))
  "Make a fiber that calls FUNCTION with the values passed to its first resume,
and return it. When FUNCTION returns, the fiber is dead, and its values go to
the fiber that resumed it last. If that fiber cannot be continued, because it
was released or given to another thread, the fiber that ends signals
FIBER-RETURN-ERROR on its own stacks, where nothing handles it. The current
thread must run a fiber: see MAKE-MAIN-FIBER and WITH-FIBER-THREAD."
  (unless (current-fiber)
    (error 'no-current-fiber-error :operation 'make-fiber))
  (unless (or (functionp function) (and (symbolp function) (not (null function))))
    (error 'type-error :datum function :expected-type '(or function (and symbol (not null)))))
  (check-type stack-size (or null (and fixnum (integer 1))))
  (let* ((fiber nil)
         (stack (%primitive 'make-stack
                            (lambda (initial-values)
                              (%entry fiber initial-values))
                            stack-size)))
    (setq fiber (%make-fiber function name stack *current-thread*))
    fiber))

(defun %fiber-state-error (fiber expected)
  "Signal FIBER-STATE-ERROR for an operation rejected on FIBER, distinguishing
main fibers and fibers active on another thread's call chain from idle runnable
ones."
  (let ((state (fiber-state fiber)))
    (error 'fiber-state-error
           :fiber fiber
           :state (cond ((fiber-main-p fiber) ':main)
                        ((and (eq state ':runnable)
                              (not (eq (fiber-thread fiber) *current-thread*))
                              (fiber-call-depth fiber))
                         ':active)
                        (t state))
           :expected expected)))

(defun release-fiber (fiber)
  "Release FIBER, which is not running unless it is the current thread's main
fiber, and return T. The cleanup forms of UNWIND-PROTECT in a suspended fiber
do not run. Releasing a fiber twice does nothing."
  (unless (fiber-released-p fiber)
    (cond ((fiber-main-p fiber)
           (unless (and (null *fiber*) (eq fiber (thread-fiber *current-thread*)))
             (error 'fiber-state-error :fiber fiber :state (fiber-state fiber)
                                       :expected '(:current)))
           (setf (thread-fiber *current-thread*) nil
                 (fiber-released fiber) t
                 (fiber-thread fiber) nil))
          (t
           (let ((saved-depth (%primitive 'cleanup-depth)))
             (%primitive 'set-cleanup-depth (+ saved-depth 1))
             (let* ((same-thread (eq (fiber-thread fiber) *current-thread*))
                    (done (or (fiber-finished fiber)
                              (%primitive 'release-stack (fiber-stack fiber)))))
               (when done
                 (setf (fiber-released fiber) t
                       (fiber-thread fiber) nil)
                 (%splice-from-caller-chain fiber same-thread))
               (%primitive 'set-cleanup-depth saved-depth)
               (unless done
                 (%fiber-state-error fiber '(:new :runnable :dead)))
               (when (fiber-has-timeout fiber)
                 (%cancel-fiber-timeouts fiber)
                 (%remove-expired-timeout fiber nil)))))))
  t)

(defmacro with-fiber-thread ((&key name) &body body)
  "Evaluate BODY with a main fiber for the current thread, made here and
released afterwards unless the thread already runs a fiber."
  (let ((created (gensym "CREATED")))
    `(let ((,created (and (null (current-fiber)) (make-main-fiber :name ,name))))
       (unwind-protect (progn ,@body)
         (when ,created
           (release-fiber ,created))))))

(defmacro with-fiber ((variable function &rest arguments) &body body)
  "Evaluate BODY with VARIABLE bound to a fiber made of FUNCTION and
ARGUMENTS as MAKE-FIBER makes it, and release the fiber afterwards."
  `(let ((,variable (make-fiber ,function ,@arguments)))
     (unwind-protect (progn ,@body)
       (release-fiber ,variable))))

;;;; Switching

(defun %check-switch (from to)
  (%check-fiber from)
  (%check-fiber to)
  (unless (eq from (current-fiber))
    (cond ((fiber-released-p from)
           (error 'dead-fiber-error :fiber from))
          ((eq (fiber-thread from) *current-thread*)
           (error 'fiber-state-error :fiber from :state (fiber-state from)
                                     :expected '(:running)))
          (t
           (error 'fiber-thread-mismatch-error :fiber from :role ':from))))
  (when (fiber-released-p to)
    (error 'dead-fiber-error :fiber to))
  (unless (zerop (fiber-pin-count from))
    (error 'pinned-fiber-error :fiber from :depth (fiber-pin-count from)))
  (unless (eq (fiber-thread to) *current-thread*)
    (error 'fiber-thread-mismatch-error :fiber to :role ':to))
  (let ((state (fiber-state to)))
    (unless (or (eq state ':new) (eq state ':runnable))
      (error 'fiber-state-error :fiber to :state state :expected '(:runnable :new)))))

(defun %switch (from to values returnp)
  "Suspend FROM, which runs, and continue TO with VALUES. If RETURNP, TO
returns to FROM. Return the values that the switch back to FROM delivers."
  (%check-switch from to)
  ;; Hold async interrupts across CALL-DEPTH bookkeeping on both sides of
  ;; SWITCH-STACK so a timeout or preemption cannot abort mid-unwind or leave
  ;; CALL-DEPTH/CALLER stale. Restore the real depth right before SWITCH-STACK
  ;; (only CALL_PRIM runs between them, with no safepoint).
  (let ((saved-depth (%primitive 'cleanup-depth)))
    (%primitive 'set-cleanup-depth (+ saved-depth 1))
    (let* ((returning (or (fiber-main-p to)
                          (and (fiber-call-depth to)
                               (eq (fiber-thread to) *current-thread*))))
           (calling (not returning))
           (mode (cond ((not calling) nil)
                       ((not *interrupts-enabled*) 1)
                       (t 0)))
           (unwound (cond (returning (%unwind-call-chain from to))
                          (t '())))
           (payload (cond ((or returnp calling)
                           (list* *resume* from returnp calling values))
                          (t values))))
      (%primitive 'set-cleanup-depth saved-depth)
      (let ((received (%primitive 'switch-stack (fiber-stack to) payload mode)))
        (%primitive 'set-cleanup-depth (+ saved-depth 1))
        (when (integerp received)
          (%restore-call-chain unwound)
          (%primitive 'set-cleanup-depth saved-depth)
          (case (nth (- -1 received) *switch-failures*)
            (:no-memory
             (error 'fiber-storage-error :fiber to))
            (:in-callback
             (error 'fiber-callback-error :fiber from))
            (:other-thread
             (error 'fiber-thread-mismatch-error :fiber to :role ':to))
            (:dead
             (cond ((fiber-released-p to)
                    (error 'dead-fiber-error :fiber to))
                   (t
                    (error 'fiber-state-error :fiber to :state ':dead
                                              :expected '(:runnable :new)))))
            (t
             (error 'fiber-state-error :fiber to :state (fiber-state to)
                                       :expected '(:runnable :new)))))
        ;; FROM runs again.
        (setq received (%unpack-resume from received))
        (when (and (consp received) (eq (car received) *inherit*))
          (setf (fiber-caller from) (cadr received)
                (fiber-call-depth from) (caddr received))
          (setq received (cdddr received)))
        (%primitive 'set-cleanup-depth saved-depth)
        (when (and (consp received) (eq (car received) *escape*))
          (let ((tag (cdr received)))
            (cond ((eq tag ':abort-thread)
                   (throw '%abort-thread nil))
                  ((eq tag ':abort)
                   (let ((restart (find-restart 'abort)))
                     (cond (restart (invoke-restart restart))
                           (t (return-from %switch (values))))))
                  ((and (consp tag) (eq (car tag) ':exit))
                   (throw '%exit (cdr tag)))
                  ((and (consp tag) (eq (car tag) ':condition))
                   (error (cdr tag))))))
        (when *interrupts-enabled*
          (%deliver-deferred))
        (%deliver-pending from)
        (values-list received)))))

(defun switch-fiber (from to &rest values)
  "Suspend FROM, the current fiber, and continue TO, which gets VALUES as the
values of the switch that suspended it (or as arguments to its function if TO
is new), and returns to FROM when it yields or ends. Return the values that the
next switch to FROM delivers."
  (%switch from to values t))

(defun resume-fiber (to &rest values)
  "Suspend the current fiber and continue TO, as SWITCH-FIBER does."
  (%switch (or (current-fiber) (error 'no-current-fiber-error :operation 'resume-fiber))
           to values t))

(defun yield-fiber (&rest values)
  "Suspend the current fiber and continue the fiber that resumed it last,
which gets VALUES. Return the values that the next switch here delivers."
  (let ((self (current-fiber)))
    (unless self
      (error 'no-current-fiber-error :operation 'yield-fiber))
    (let ((target (fiber-return-fiber self)))
      (unless target
        (error 'fiber-state-error :fiber self :state ':running :expected '(:resumed)))
      (%switch self target values nil))))

(defun join-fiber (fiber)
  "Resume FIBER until it ends, and return the values of its function."
  (%check-fiber fiber)
  (let ((values '()))
    (loop
      (unless (fiber-alive-p fiber)
        (return (values-list values)))
      (setq values (multiple-value-list (resume-fiber fiber))))))

(defun interrupt-fiber (fiber condition)
  "Make FIBER signal CONDITION, as ERROR does, when it next runs: at its next
resume, or before its function if it is new. A fiber with several conditions
signals one each time it is continued, the oldest first. Any thread may call
this. Return FIBER."
  (check-type condition condition)
  (unless (fiber-alive-p fiber)
    (error 'dead-fiber-error :fiber fiber))
  (%cas-push fiber +fiber-pending+ #'fiber-pending condition)
  fiber)

(defmacro with-fiber-pinned (() &body body)
  "Evaluate BODY with the current fiber pinned: a switch away from it signals
PINNED-FIBER-ERROR. Pins nest."
  (let ((fiber (gensym "FIBER")))
    `(let ((,fiber (or (current-fiber)
                       (error 'no-current-fiber-error :operation 'with-fiber-pinned))))
       (incf (fiber-pin-count ,fiber))
       (unwind-protect (progn ,@body)
         (decf (fiber-pin-count ,fiber))))))

(defun fiber-migrate (fiber thread)
  "Give FIBER, which is new or suspended and not a main fiber, to THREAD, which
alone can resume it from then on, and return FIBER."
  (unless (threadp thread)
    (error 'type-error :datum thread :expected-type 'miser-thread:thread))
  (when (fiber-released-p fiber)
    (error 'dead-fiber-error :fiber fiber))
  (let ((target-id (loop
                     (let ((id (thread-id thread)))
                       (when id
                         (return id)))
                     (unless (thread-alive-p thread)
                       (error 'fiber-state-error :fiber fiber :state (fiber-state fiber)
                                                 :expected '(:new :runnable)))
                     (thread-yield)))
        (ok nil))
    (without-interrupts
      (with-mutex (*migrate-lock*)
        (let ((saved-depth (%primitive 'cleanup-depth)))
          (%primitive 'set-cleanup-depth (+ saved-depth 1))
          (let ((same-thread (eq (fiber-thread fiber) *current-thread*)))
            (setq ok (and (not (fiber-main-p fiber))
                          (%primitive 'migrate-stack (fiber-stack fiber) target-id)))
            (when ok
              ;; Splice only when the owning thread gives the fiber away; the VM
              ;; already refuses cross-thread migration of active-chain fibers.
              (when (and same-thread (not (eq thread *current-thread*)))
                (%splice-from-caller-chain fiber t))
              (setf (fiber-thread fiber) thread)))
          (%primitive 'set-cleanup-depth saved-depth))))
    (unless ok
      (%fiber-state-error fiber '(:new :runnable))))
  fiber)

(defun %fiber-on-active-chain-p (fiber)
  "True if non-main FIBER is currently on this thread's active call stack
(O(1) via FIBER-CALL-DEPTH)."
  (and (fiber-call-depth fiber)
       (eq (fiber-thread fiber) *current-thread*)))

(defun %arm-fiber-timeout ()
  "Record that the running non-main fiber armed a WITH-TIMEOUT and return it,
or NIL on a thread's main stacks so main fibers use the thread timeout path."
  (let ((fiber *fiber*))
    (when fiber
      (setf (fiber-has-timeout fiber) t)
      fiber)))

(defun %expire-fiber-timeout (fiber-weak thread seconds timeout)
  "Deliver an expired WITH-TIMEOUT to the fiber in FIBER-WEAK: keep one
active-checked entry queued until the single winning CAS claims TIMEOUT, and
use that same thunk for both the immediate thread interrupt and resume delivery."
  (let ((fiber (miser-ext:weak-pointer-value fiber-weak)))
    (when (and fiber (svref timeout 3) (fiber-alive-p fiber))
      (let ((entry nil))
        (let ((deliver
                (lambda ()
                  (when (%fiber-on-active-chain-p fiber)
                    (%remove-expired-timeout fiber entry)
                    (when (eq (%primitive 'compare-and-swap timeout +timeout-active-word+ t nil) t)
                      (error 'timeout :seconds seconds))))))
          (setq entry (cons timeout deliver))
          (%cas-push fiber +fiber-timeouts+ #'fiber-timeouts entry)
          (let ((owner (or (fiber-thread fiber) thread)))
            (handler-case (interrupt-thread owner deliver)
              (interrupt-thread-error () nil))))))))

(defun %defer-fiber-interrupt-p ()
  "True while a non-main fiber is dispatching %ENTRY's escaping-condition
handler (whose outer *HANDLER-CLUSTERS* is *ENTRY-HANDLERS*, distinct from the
debugger's NIL), so an async interrupt defers until handoff to the resumer."
  (and *fiber* (eq *handler-clusters* *entry-handlers*) (not *in-return-error*)))

(setq *defer-interrupt-hook* #'%defer-fiber-interrupt-p
      *current-fiber-hook* #'%arm-fiber-timeout
      *expire-fiber-timeout-hook* #'%expire-fiber-timeout)

(miser-ext:lock-package "MISER-FIBER")
(provide "miser-fiber")
(provide "MISER-FIBER")
