(defpackage #:miser-internal/tests/lisp/fibers-suite
  (:use #:cl #:miser-internal/tests/lisp/harness)
  (:import-from #:miser-internal/tests/lisp/worlds #:*directory* #:%file #:%run-world)
  (:import-from #:miser-internal/kernel/primitives #:%primitive)
  (:import-from #:miser-internal/kernel/system #:*pointer-bytes* #:with-exit-catch)
  (:local-nicknames (#:mf #:miser-fiber) (#:mt #:miser-thread)
                    (#:exe #:miser-exe) (#:sys #:miser-sys)
                    (#:ffi #:miser-ffi) (#:jit #:miser-jit))
  (:export #:run-fiber-suite)
  (:documentation "Runtime test suite for the on-demand MISER-FIBER module."))

(in-package #:miser-internal/tests/lisp/fibers-suite)

(defvar *special* ':global
  "A special variable for the tests.")

(defun stack-primitives ()
  ;; Low-level VM stack primitives: MAKE-STACK, SWITCH-STACK, RELEASE-STACK,
  ;; and STACK-STATE.
  (let* ((main (%primitive 'make-stack nil nil))
         (log '())
         (stack (%primitive 'make-stack
                            (lambda (value)
                              (push value log)
                              (push (%primitive 'switch-stack main ':first nil) log)
                              (%primitive 'switch-stack main ':done t))
                            nil)))
    (check (eql (%primitive 'stack-state main) 2))
    (check (eql (%primitive 'stack-state stack) 0))
    (check (eq (%primitive 'switch-stack stack ':start nil) ':first))
    (check (eql (%primitive 'stack-state stack) 1))
    (check (eq (%primitive 'switch-stack stack ':resume nil) ':done))
    (check (equal log '(:resume :start)))
    ;; Finishing freed the stack atomically.
    (check (eql (%primitive 'stack-state stack) 3))
    (check (null (%primitive 'release-stack stack)))
    (check (eql (%primitive 'switch-stack stack nil nil) -3)))
  ;; Releasing an unstarted stack frees it without allocating OS stacks.
  (let ((stack (%primitive 'make-stack (lambda (value) value) nil)))
    (check (eql (%primitive 'stack-state stack) 0))
    (check (eq (%primitive 'release-stack stack) t))
    (check (eql (%primitive 'stack-state stack) 3))
    (check (null (%primitive 'release-stack stack))))
  ;; Explicit register stack size.
  (let* ((main (%primitive 'make-stack nil nil))
         (stack (%primitive 'make-stack
                            (lambda (value)
                              (%primitive 'switch-stack main value t))
                            65536)))
    (check (eq (%primitive 'switch-stack stack ':sized nil) ':sized))
    (check (eql (%primitive 'stack-state stack) 3)))
  (check (typep (handler-case (%primitive 'make-stack (lambda (value) value) 0)
                  (type-error (c) c))
                'type-error))
  (check (typep (handler-case (%primitive 'switch-stack ':not-a-stack nil nil)
                  (type-error (c) c))
                'type-error)))

(defun fiber-basics ()
  (check (null (mf:current-fiber)))
  (mf:with-fiber-thread (:name "main")
    (let ((main (mf:current-fiber)))
      (check (mf:fiber-main-p main))
      (check (eq (mf:fiber-state main) ':running))
      (mf:with-fiber (fiber (lambda ()
                              (let ((a (mf:yield-fiber 1 2)))
                                (let ((b (mf:yield-fiber (+ a 1))))
                                  (values (list a b) (mf:current-fiber)))))
                            :name "worker")
        (check (eq (mf:fiber-state fiber) ':new))
        (check (equal (multiple-value-list (mf:resume-fiber fiber)) '(1 2)))
        (check (eq (mf:fiber-state fiber) ':runnable))
        (check (eq (mf:fiber-return-fiber fiber) main))
        (check (eql (mf:resume-fiber fiber 10) 11))
        (multiple-value-bind (list self) (mf:resume-fiber fiber 20)
          (check (equal list '(10 20)))
          (check (eq self fiber)))
        (check (eq (mf:fiber-state fiber) ':dead))
        (check (not (mf:fiber-alive-p fiber)))
        (check (eq (mf:current-fiber) main))
        (check (typep (handler-case (mf:resume-fiber fiber) (mf:fiber-state-error (c) c))
                      'mf:fiber-state-error)))))
  (check (null (mf:current-fiber))))

(defun fiber-initial-arguments ()
  ;; Values passed to the first RESUME-FIBER are applied to the fiber's function.
  (mf:with-fiber-thread ()
    (mf:with-fiber (fiber (lambda (x y &optional (z 100))
                            (let ((extra (mf:yield-fiber (+ x y z))))
                              (values x y z extra))))
      (check (eql (mf:resume-fiber fiber 3 4) 107))
      (check (equal (multiple-value-list (mf:resume-fiber fiber 99)) '(3 4 100 99))))))

(defun fiber-join-and-nesting ()
  (mf:with-fiber-thread ()
    (let* ((inner (mf:make-fiber (lambda () (mf:yield-fiber ':inner-1) ':inner-2)))
           (outer (mf:make-fiber (lambda ()
                                   (let ((first (mf:resume-fiber inner)))
                                     (mf:yield-fiber first)
                                     (list first (mf:join-fiber inner)))))))
      (check (eq (mf:resume-fiber outer) ':inner-1))
      (check (equal (mf:join-fiber outer) '(:inner-1 :inner-2)))
      (mf:release-fiber inner)
      (mf:release-fiber outer)
      (check (mf:fiber-released-p outer))
      (check (typep (handler-case (mf:resume-fiber outer) (mf:dead-fiber-error (c) c))
                    'mf:dead-fiber-error)))))

(defun fibers-switch-out-of-turn ()
  (mf:with-fiber-thread ()
    (let* ((main (mf:current-fiber))
           (a nil)
           (b (mf:make-fiber (lambda ()
                               (let ((got (mf:resume-fiber a ':from-b)))
                                 (list got (mf:yield-fiber ':b-yields)))))))
      (setq a (mf:make-fiber (lambda ()
                               (let* ((first (mf:resume-fiber b))
                                      (second (mf:yield-fiber ':a-yields))
                                      (third (mf:switch-fiber a main ':to-main)))
                                 (list first second third)))))
      (check (eq (mf:resume-fiber a) ':to-main))
      (check (eq (mf:fiber-return-fiber main) a))
      (check (eq (mf:fiber-state a) ':runnable))
      (check (eq (mf:fiber-state b) ':runnable))
      (check (equal (mf:resume-fiber b ':m1) '(:a-yields :m1)))
      (check (eq (mf:fiber-state b) ':dead))
      (check (equal (mf:resume-fiber a ':m2) '(:from-b :b-yields :m2)))
      (check (eq (mf:fiber-state a) ':dead))
      (mf:release-fiber a)
      (mf:release-fiber b))))

(defun fiber-special-bindings ()
  ;; A fiber's bindings leave the thread with it, and it sees the bindings of
  ;; the thread that runs it under its own.
  (mf:with-fiber-thread ()
    (let* ((a (mf:make-fiber (lambda ()
                               (let ((*special* ':a))
                                 (mf:yield-fiber *special*)
                                 (setq *special* ':a-2)
                                 (mf:yield-fiber *special*)
                                 *special*))))
           (b (mf:make-fiber (lambda ()
                               (let ((seen *special*))
                                 (progv '(*special*) '(:b)
                                   (mf:yield-fiber (list seen *special*))
                                   *special*))))))
      (let ((*special* ':thread))
        (check (eq (mf:resume-fiber a) ':a))
        (check (eq *special* ':thread))
        (check (equal (mf:resume-fiber b) '(:thread :b)))
        (check (eq *special* ':thread))
        (check (eq (mf:resume-fiber a) ':a-2))
        (setq *special* ':thread-2)
        (check (eq (mf:resume-fiber b) ':b))
        (check (eq (mf:resume-fiber a) ':a-2))
        (check (eq *special* ':thread-2)))
      (check (eq *special* ':global))
      (mf:release-fiber a)
      (mf:release-fiber b))))

(defun fiber-dynamic-state ()
  ;; Catch tags, cleanups, and handlers belong to the fiber that made them.
  (mf:with-fiber-thread ()
    (let* ((log '())
           (fiber (mf:make-fiber
                   (lambda ()
                     (catch 'tag
                       (unwind-protect
                            (handler-case
                                (progn (mf:yield-fiber ':in-handler-case)
                                       (error "inside"))
                              (error () (mf:yield-fiber ':handled) (throw 'tag ':thrown)))
                         (push ':cleanup log)))))))
      (check (eq (catch 'tag (mf:resume-fiber fiber)) ':in-handler-case))
      (check (eq (handler-case (mf:resume-fiber fiber) (error () ':wrong)) ':handled))
      (check (null log))
      (check (eq (mf:resume-fiber fiber) ':thrown))
      (check (equal log '(:cleanup)))
      (mf:release-fiber fiber))
    ;; An exit to a block of another fiber is not valid there.
    (let* ((escape nil)
           (maker (mf:make-fiber (lambda ()
                                   (block home
                                     (setq escape (lambda () (return-from home ':escaped)))
                                     (mf:yield-fiber)
                                     ':finished)))))
      (mf:resume-fiber maker)
      (check (typep (handler-case (funcall escape) (control-error (c) c)) 'control-error))
      (check (eq (mf:resume-fiber maker) ':finished))
      (mf:release-fiber maker))))

(defun fiber-errors-escape-to-the-resumer ()
  (mf:with-fiber-thread ()
    (mf:with-fiber (fiber (lambda () (mf:yield-fiber 1) (error 'program-error)))
      (check (eql (mf:resume-fiber fiber) 1))
      (check (typep (handler-case (mf:resume-fiber fiber) (program-error (c) c))
                    'program-error))
      (check (eq (mf:fiber-state fiber) ':dead)))
    ;; A throw to a tag of the resumer does not leave the fiber.
    (mf:with-fiber (fiber (lambda () (throw 'outside 1)))
      (check (typep (catch 'outside (handler-case (mf:resume-fiber fiber) (control-error (c) c)))
                    'control-error)))))

(defun fiber-interrupts ()
  (mf:with-fiber-thread ()
    (mf:with-fiber (fiber (lambda ()
                            (handler-case (mf:yield-fiber ':waiting)
                              (program-error () ':interrupted))))
      (check (eq (mf:resume-fiber fiber) ':waiting))
      (mf:interrupt-fiber fiber (make-condition 'program-error))
      (check (eq (mf:resume-fiber fiber) ':interrupted)))
    ;; Several interrupts are signaled one each time the fiber is continued,
    ;; the oldest first.
    (mf:with-fiber (fiber (lambda ()
                            (let ((seen '()))
                              (loop :repeat 3
                                    :do (handler-case (mf:yield-fiber ':waiting)
                                          (program-error () (push ':program seen))
                                          (control-error () (push ':control seen))))
                              (reverse seen))))
      (check (eq (mf:resume-fiber fiber) ':waiting))
      (mf:interrupt-fiber fiber (make-condition 'program-error))
      (mf:interrupt-fiber fiber (make-condition 'control-error))
      (check (eq (mf:resume-fiber fiber) ':waiting))
      (check (eq (mf:resume-fiber fiber) ':waiting))
      (check (equal (mf:resume-fiber fiber) '(:program :control)))
      (check (typep (handler-case (mf:interrupt-fiber fiber ':not-a-condition)
                      (type-error (c) c))
                    'type-error)))
    ;; What is not a fiber is refused as such.
    (dolist (function (list #'mf:fiber-state #'mf:fiber-alive-p #'mf:fiber-main-p
                            #'mf:fiber-pinned-p #'mf:fiber-released-p #'mf:release-fiber
                            #'mf:resume-fiber #'mf:join-fiber))
      (check (eq (handler-case (funcall function ':not-a-fiber)
                   (type-error (c) (type-error-expected-type c)))
                 'mf:fiber)))
    ;; A new fiber's interrupt comes before its function.
    (let ((ran nil))
      (mf:with-fiber (fiber (lambda () (setq ran t)))
        (mf:interrupt-fiber fiber (make-condition 'program-error))
        (check (typep (handler-case (mf:resume-fiber fiber) (program-error (c) c))
                      'program-error))
        (check (not ran))))))

(defun fiber-pinning ()
  (mf:with-fiber-thread ()
    (mf:with-fiber (fiber (lambda ()
                            (mf:with-fiber-pinned ()
                              (handler-case (mf:yield-fiber ':no)
                                (mf:pinned-fiber-error (c) (mf:pinned-fiber-error-depth c))))))
      (check (eql (mf:resume-fiber fiber) 1)))))

(defun fibers-need-a-current-fiber ()
  (check (typep (handler-case (mf:make-fiber (lambda ())) (mf:no-current-fiber-error (c) c))
                'mf:no-current-fiber-error))
  (check (typep (handler-case (mf:yield-fiber) (mf:no-current-fiber-error (c) c))
                'mf:no-current-fiber-error))
  (mf:with-fiber-thread ()
    (check (typep (handler-case (mf:make-main-fiber) (mf:current-fiber-error (c) c))
                  'mf:current-fiber-error))
    (check (typep (handler-case (mf:yield-fiber) (mf:fiber-state-error (c) c))
                  'mf:fiber-state-error))))

(defun %recurse (n)
  (+ 1 (%recurse (+ n 1))))

(defun %descend (n)
  (if (zerop n) 0 (+ 1 (%descend (- n 1)))))

(defun fiber-stack-exhaustion ()
  ;; A fiber's stack ends before the thread's, and the fiber goes on.
  (mf:with-fiber-thread ()
    (mf:with-fiber (fiber (lambda ()
                            (let ((first (handler-case (%recurse 0) (storage-condition () ':first))))
                              (mf:yield-fiber first)
                              (handler-case (%recurse 0) (storage-condition () ':second))))
                          :stack-size 65536)
      (check (eq (mf:resume-fiber fiber) ':first))
      (check (eq (mf:resume-fiber fiber) ':second)))))

(defun fiber-default-stack ()
  ;; A fiber's default stack handles deep recursion appropriate to the target
  ;; pointer width (8 MB on 64-bit, 256 KB on 32-bit).
  (let ((depth (cond ((>= *pointer-bytes* 8) 100000)
                     (t 5000))))
    (mf:with-fiber-thread ()
      (mf:with-fiber (fiber (lambda () (%descend depth)))
        (check (eql (mf:resume-fiber fiber) depth)))
      (let ((mf:*default-fiber-stack-size* 65536))
        (mf:with-fiber (fiber (lambda () (handler-case (%descend 100000)
                                           (storage-condition () ':exhausted))))
          (check (eq (mf:resume-fiber fiber) ':exhausted)))))))

(defun fiber-serious-conditions-escape ()
  ;; A fiber that uses up its stack and does not handle that ends, and the
  ;; fiber that resumed it signals the condition, which is not an error.
  (mf:with-fiber-thread ()
    (mf:with-fiber (fiber (lambda () (%recurse 0)) :stack-size 65536)
      (let ((condition (handler-case (mf:resume-fiber fiber) (serious-condition (c) c))))
        (check (typep condition 'storage-condition))
        (check (not (typep condition 'error))))
      (check (eq (mf:fiber-state fiber) ':dead)))
    ;; The thread goes on, and so do its other fibers.
    (mf:with-fiber (fiber (lambda () (mf:yield-fiber 1) 2))
      (check (eql (mf:resume-fiber fiber) 1))
      (check (eql (mf:resume-fiber fiber) 2)))))

(defun %holder (i)
  "A function for a fiber that keeps a list and a binding across switches."
  (lambda ()
    (let ((list (loop :for j :below 50 :collect (cons i j)))
          (*special* (list ':bound i)))
      (mf:yield-fiber)
      (dotimes (k 3)
        (setq list (reverse list))
        (mf:yield-fiber))
      (list (length list) (car (first list)) (second *special*)))))

(defun parked-fibers-and-young-collections ()
  ;; Each fiber parks with an object that only its stack holds, and one that only
  ;; its binding holds. Allocation makes collections that leave old objects alone.
  ;; Every third fiber stays parked from round to round.
  (mf:with-fiber-thread ()
    (let ((fibers (make-array 300)) (wrong 0))
      (dotimes (i 300)
        (let ((i i))
          (setf (svref fibers i)
                (mf:make-fiber (lambda ()
                                 (dotimes (round 8)
                                   (let ((local (list i round (copy-seq "local")))
                                         (*special* (list i round (copy-seq "bound"))))
                                     (mf:yield-fiber round)
                                     (unless (and (equal local (list i round "local"))
                                                  (equal *special* (list i round "bound")))
                                       (incf wrong))))
                                 ':done)))))
      (dotimes (round 6)
        (dotimes (i 300)
          (when (or (zerop round) (plusp (mod i 3)))
            (mf:resume-fiber (svref fibers i))))
        (let ((junk nil))
          (dotimes (i 200000)
            (setq junk (list i junk (make-string 8)))
            (when (zerop (mod i 100))
              (setq junk nil)))))
      (dotimes (i 300)
        (loop until (eq (mf:resume-fiber (svref fibers i)) ':done)))
      (check (eql wrong 0)))))

(defun fibers-and-collections ()
  ;; What only a suspended fiber's stack, bindings, or registers refer to
  ;; survives collections.
  (mf:with-fiber-thread ()
    (let ((fibers '()))
      (dotimes (i 200)
        (push (mf:make-fiber (%holder (- 199 i))) fibers))
      (dolist (fiber fibers)
        (mf:resume-fiber fiber))
      (dotimes (round 3)
        (miser-ext:gc)
        (make-list 20000)
        (dolist (fiber fibers)
          (mf:resume-fiber fiber)))
      (miser-ext:gc)
      (let ((i 0))
        (dolist (fiber fibers)
          (check (equal (mf:resume-fiber fiber) (list 50 i i)))
          (mf:release-fiber fiber)
          (incf i))))
    ;; ROOM and (ROOM T) account for parked fiber stacks and trace objects held
    ;; only on those stacks (so weak pointers to them are live, not pending dead).
    (miser-ext:gc)
    (let* ((before (%primitive 'room-statistics t))
           (box (cons ':parked-only nil))
           (weak (miser-ext:make-weak-pointer box)))
      (mf:with-fiber (fiber (lambda (held)
                              (mf:yield-fiber ':parked)
                              held))
        (check (eq (mf:resume-fiber fiber box) ':parked))
        (setq box nil)
        (let ((during (%primitive 'room-statistics t)))
          (check (> (svref during 12) (svref before 12)))
          (check (eql (svref during 61) (svref before 61)))
          (check (plusp (length (with-output-to-string (*standard-output*)
                                  (room)
                                  (room t))))))
        (let ((returned (mf:resume-fiber fiber)))
          (check (eq (car returned) ':parked-only))
          (check (eq (miser-ext:weak-pointer-value weak) returned)))))))

(defun %make-abandoned-weak ()
  ;; Create a suspended fiber holding a heap object only on its stack, and
  ;; drop the fiber without calling RELEASE-FIBER.
  (let* ((box (cons ':abandoned nil))
         (weak (miser-ext:make-weak-pointer box))
         (fiber (mf:make-fiber (lambda (held)
                                 (mf:yield-fiber ':parked)
                                 held))))
    (check (eq (mf:resume-fiber fiber box) ':parked))
    (setq box nil
          fiber nil)
    weak))

(defun %make-abandoned-timeout-weak ()
  ;; An abandoned fiber parked inside a long WITH-TIMEOUT is still reclaimable
  ;; because *TIMEOUTS* holds the fiber weakly.
  (let* ((fiber (mf:make-fiber (lambda ()
                                 (mt:with-timeout 3600
                                   (mf:yield-fiber ':parked)))))
         (weak (miser-ext:make-weak-pointer fiber)))
    (check (eq (mf:resume-fiber fiber) ':parked))
    (setq fiber nil)
    weak))

(defun abandoned-fibers-are-reclaimed ()
  ;; Unreachable parked fibers are reclaimed by GC without leaking their stacks
  ;; or pinning objects held only on those stacks.
  (mf:with-fiber-thread ()
    (let ((weak (%make-abandoned-weak))
          (timeout-weak (%make-abandoned-timeout-weak)))
      (miser-ext:gc)
      (miser-ext:gc)
      (check (null (nth-value 1 (miser-ext:weak-pointer-value weak))))
      (check (null (nth-value 1 (miser-ext:weak-pointer-value timeout-weak)))))))

(defun fiber-churn ()
  (mf:with-fiber-thread ()
    (mf:with-fiber (counter (lambda () (let ((n 0)) (loop (mf:yield-fiber (incf n))))))
      (let ((last 0))
        (dotimes (i 100000)
          (setq last (mf:resume-fiber counter)))
        (check (eql last 100000))))
    (let ((sum 0))
      (dotimes (i 5000)
        (mf:with-fiber (fiber (lambda () i))
          (incf sum (mf:join-fiber fiber))))
      (check (eql sum (/ (* 5000 4999) 2))))))

(defun fiber-migration ()
  (mf:with-fiber-thread ()
    (let* ((fiber (mf:make-fiber
                   (lambda ()
                     (let ((*special* ':fiber))
                       (let ((first mt:*current-thread*))
                         (mf:yield-fiber first)
                         (list (eq first mt:*current-thread*) *special*))))))
           (home (mf:resume-fiber fiber)))
      (check (eq home mt:*current-thread*))
      ;; Another thread cannot resume it until it is given to that thread, and
      ;; the refused resume does not disturb its return-fiber or state.
      (let ((saved-return (mf:fiber-return-fiber fiber)))
        (check (typep (mt:join-thread
                       (mt:make-thread
                        (lambda ()
                          (mf:with-fiber-thread ()
                            (handler-case (mf:resume-fiber fiber)
                              (mf:fiber-thread-mismatch-error (c) c))))))
                      'mf:fiber-thread-mismatch-error))
        (check (eq (mf:fiber-return-fiber fiber) saved-return))
        (check (eq (mf:fiber-state fiber) ':runnable)))
      (let ((thread (mt:make-thread
                     (lambda ()
                       (loop :until (and (eq (mf:fiber-thread fiber) mt:*current-thread*)
                                         (eq (mf:fiber-state fiber) ':runnable))
                             :do (mt:thread-yield))
                       (mf:with-fiber-thread ()
                         (let ((*special* ':other-thread))
                           (prog1 (mf:resume-fiber fiber)
                             (mf:release-fiber fiber))))))))
        (mf:fiber-migrate fiber thread)
        (check (equal (mt:join-thread thread) '(nil :fiber)))
        (check (mf:fiber-released-p fiber))))
    ;; A :NEW fiber can also be migrated to another thread before first run.
    (let* ((fresh (mf:make-fiber (lambda (x) (list mt:*current-thread* (* x 2)))))
           (worker (mt:make-thread
                    (lambda ()
                      (loop :until (eq (mf:fiber-thread fresh) mt:*current-thread*)
                            :do (mt:thread-yield))
                      (mf:with-fiber-thread ()
                        (prog1 (mf:resume-fiber fresh 21)
                          (mf:release-fiber fresh)))))))
      (mf:fiber-migrate fresh worker)
      (check (equal (mt:join-thread worker) (list worker 42))))
    ;; Another thread cannot migrate or release a fiber waiting on this
    ;; thread's active call chain (main -> S -> P -> X -> W).
    (let* ((main (mf:current-fiber))
           (s nil) (p nil) (x nil) (w nil))
      (setq w (mf:make-fiber
               (lambda ()
                 (let ((th (mt:make-thread
                            (lambda ()
                              (list (handler-case (mf:fiber-migrate x mt:*current-thread*)
                                      (mf:fiber-state-error (c) (mf:fiber-state-error-state c)))
                                    (handler-case (mf:release-fiber x)
                                      (mf:fiber-state-error (c) (mf:fiber-state-error-state c))))))))
                   (check (equal (mt:join-thread th) '(:active :active))))
                 (mf:switch-fiber (mf:current-fiber) s ':to-s))))
      (setq x (mf:make-fiber (lambda () (mf:resume-fiber w))))
      (setq p (mf:make-fiber (lambda ()
                               (mf:resume-fiber x)
                               (mf:yield-fiber ':p-yielded))))
      (setq s (mf:make-fiber (lambda ()
                               (check (eq (mf:resume-fiber p) ':to-s))
                               (check (eq (mf:resume-fiber p) ':p-yielded))
                               (mf:switch-fiber (mf:current-fiber) main ':chain-ok))))
      (check (eq (mf:resume-fiber s) ':chain-ok))
      (mf:release-fiber w)
      (mf:release-fiber x)
      (mf:release-fiber p)
      (mf:release-fiber s))
    ;; Migrating a fiber to the thread that already owns it from another thread
    ;; must not clear CALL-DEPTH while the owner resumes it.
    (let* ((job nil)
           (n 0)
           (stop nil)
           (owner (mt:make-thread
                   (lambda ()
                     (mf:with-fiber-thread ()
                       (setq job (mf:make-fiber
                                  (lambda ()
                                    (loop
                                      (mf:with-fiber (g (lambda () (loop (mf:yield-fiber))))
                                        (mf:resume-fiber g)
                                        (mf:resume-fiber g))
                                      (incf n)
                                      (mf:yield-fiber)))))
                       (loop :until stop :do (mf:resume-fiber job))
                       (mf:release-fiber job))))))
      (loop :until (plusp n) :do (mt:thread-yield))
      (dotimes (i 200)
        (handler-case (mf:fiber-migrate job owner)
          (mf:fiber-state-error () nil))
        (mt:thread-yield))
      (let ((before n)
            (deadline (+ (get-internal-real-time)
                         (* 2 internal-time-units-per-second))))
        (loop :until (or (> n before) (>= (get-internal-real-time) deadline))
              :do (sleep 0.005))
        (check (> n before)))
      (setq stop t)
      (mt:join-thread owner))
    ;; A failed FIBER-MIGRATE releases *MIGRATE-LOCK* before signaling, so a
    ;; handler or debugger can call FIBER-MIGRATE without deadlocking.
    (mf:with-fiber (other (lambda () ':ok))
      (let ((migrated-in-handler nil))
        (handler-case
            (handler-bind ((mf:fiber-state-error
                             (lambda (c)
                               (declare (ignore c))
                               (mf:fiber-migrate other mt:*current-thread*)
                               (setq migrated-in-handler t))))
              (mf:fiber-migrate (mf:current-fiber) mt:*current-thread*))
          (mf:fiber-state-error () nil))
        (check migrated-in-handler)))))

(defun %allocator (i k)
  "A function for a fiber that allocates between switches."
  (lambda ()
    (let ((sum 0))
      (dotimes (j 200)
        (incf sum (length (make-list (+ i 10))))
        (mf:yield-fiber))
      (+ sum k))))

(defun %run-allocators (k)
  (mf:with-fiber-thread ()
    (let ((fibers '())
          (sum 0))
      (dotimes (i 20)
        (push (mf:make-fiber (%allocator i k)) fibers))
      (dolist (fiber fibers)
        (incf sum (mf:join-fiber fiber))
        (mf:release-fiber fiber))
      sum)))

(defun fibers-on-many-threads ()
  (let ((threads '())
        (expected 0))
    (dotimes (i 20)
      (incf expected (* 200 (+ i 10))))
    (dotimes (k 4)
      (push (cons k (mt:make-thread '%run-allocators :arguments (list k))) threads))
    (dolist (entry threads)
      (check (eql (mt:join-thread (cdr entry)) (+ expected (* 20 (car entry))))))))

(defvar *saved-fiber* nil
  "A fiber of the process that saves a world.")

(defun %fibers-toplevel ()
  "The toplevel of a saved world: exit with status 5 if the fiber it was
saved with is released there, and it can make and run fibers of its own."
  (sys:exit :code (cond ((and (mf:fiber-released-p *saved-fiber*)
                              (null (mf:current-fiber))
                              (eql (mf:with-fiber-thread ()
                                     (mf:with-fiber (fiber (lambda () 7))
                                       (mf:join-fiber fiber)))
                                   7))
                         5)
                        (t 6))))

(defun saved-worlds-have-no-fibers ()
  (ensure-directories-exist *directory*)
  (mf:with-fiber-thread ()
    (mf:with-fiber (fiber (lambda () (mf:yield-fiber 1) 2))
      (check (eql (mf:resume-fiber fiber) 1))
      (setq *saved-fiber* fiber)
      (let ((world (exe:save-the-world (%file "fibers") :run-hooks nil
                                                        :toplevel '%fibers-toplevel)))
        (check (eql (%run-world world) 5))
        (delete-file world))
      (check (eql (mf:resume-fiber fiber) 2))))
  (setq *saved-fiber* nil))

(defun fiber-foreign-callbacks ()
  (when (ffi:foreign-callbacks-supported-p)
    (let* ((signature (ffi:make-foreign-signature ':int '(:int)))
           (increment (ffi:make-foreign-callback (lambda (n) (1+ n)) signature))
           (yield (ffi:make-foreign-callback
                   (lambda (n) (handler-case (progn (mf:yield-fiber) n)
                                 (mf:fiber-error () -1)))
                   signature)))
      (mf:with-fiber-thread ()
        (mf:with-fiber (fiber (lambda ()
                                (mf:yield-fiber (ffi:foreign-call increment signature 1))
                                (ffi:foreign-call increment signature 2)))
          (check (eql (mf:resume-fiber fiber) 2))
          (check (eql (mf:resume-fiber fiber) 3))
          (check (eq (mf:fiber-state fiber) ':dead)))
        (mf:with-fiber (fiber (lambda () (ffi:foreign-call yield signature 5)))
          (check (eql (mf:resume-fiber fiber) -1)))
        ;; A resume that is refused leaves the fiber as it was.
        (mf:with-fiber (fiber (lambda () 7))
          (let ((resume (ffi:make-foreign-callback
                         (lambda (n) (handler-case (progn (mf:resume-fiber fiber) n)
                                       (mf:fiber-error () -1)))
                         signature)))
            (check (eql (ffi:foreign-call resume signature 5) -1))
            (check (eq (mf:fiber-state fiber) ':new))
            (check (null (mf:fiber-return-fiber fiber)))
            (check (eql (mf:join-fiber fiber) 7))))))))

(defun fiber-errors-escape-before-interrupts ()
  (mf:with-fiber-thread ()
    (let ((main (mf:current-fiber))
          (interrupt (make-condition 'simple-error :format-control "interrupt")))
      (mf:with-fiber (fiber (lambda ()
                              (mf:interrupt-fiber main interrupt)
                              (error "escaped")))
        (check (not (eq (handler-case (mf:resume-fiber fiber) (error (c) c)) interrupt))))
      (mf:with-fiber (fiber (lambda () 1))
        (check (eq (handler-case (mf:resume-fiber fiber) (error (c) c)) interrupt))))))

(defun %quotient (x y)
  (handler-case (/ x y)
    (division-by-zero () ':trapped)))

(defun fiber-float-traps ()
  (mf:with-fiber-thread ()
    (mf:with-fiber (fiber (lambda ()
                            (miser-ext:with-float-traps-masked (:divide-by-zero)
                              (mf:yield-fiber (%quotient 1.0 0.0))
                              (%quotient 1.0 0.0))))
      (check (not (eq (mf:resume-fiber fiber) ':trapped)))
      (check (eq (%quotient 1.0 0.0) ':trapped))
      (check (not (eq (mf:resume-fiber fiber) ':trapped)))
      (check (eq (%quotient 1.0 0.0) ':trapped)))
    ;; A new fiber starts with the traps of the fiber that starts it.
    (miser-ext:with-float-traps-masked (:divide-by-zero)
      (mf:with-fiber (fiber (lambda () (%quotient 1.0 0.0)))
        (check (not (eq (mf:resume-fiber fiber) ':trapped)))))))

(defun %hot-sum (n)
  (let ((acc 0))
    (dotimes (i n acc)
      (incf acc i))))

(defun %hot-yielder (rounds)
  (let ((total 0))
    (dotimes (r rounds total)
      (incf total (%hot-sum 500))
      (mf:yield-fiber total))))

(defun fiber-jit-interaction ()
  ;; Hot JIT-compiled functions and loops work across fiber switches, and
  ;; WITHOUT-JIT inhibition stays isolated per fiber.
  (mf:with-fiber-thread ()
    (mf:with-fiber (a (lambda () (%hot-yielder 400)))
      (mf:with-fiber (b (lambda () (%hot-yielder 400)))
        (let ((last-a 0)
              (last-b 0))
          (dotimes (i 400)
            (setq last-a (mf:resume-fiber a))
            (setq last-b (mf:resume-fiber b)))
          (check (eql (mf:resume-fiber a) (* 400 (%hot-sum 500))))
          (check (eql (mf:resume-fiber b) (* 400 (%hot-sum 500))))
          (check (eql last-a (* 400 (%hot-sum 500))))
          (check (eql last-b (* 400 (%hot-sum 500)))))))
    (when (jit:jit-enabled-p)
      (mf:with-fiber (fiber (lambda ()
                              (jit:without-jit
                                (mf:yield-fiber (jit:jit-enabled-p))
                                (jit:jit-enabled-p))))
        (check (null (mf:resume-fiber fiber)))
        (check (jit:jit-enabled-p))
        (check (null (mf:resume-fiber fiber)))
        (check (jit:jit-enabled-p))))))

(defun fiber-thread-abort ()
  (let* ((unwound '())
         (thread (mt:make-thread
                  (lambda ()
                    (mf:with-fiber-thread ()
                      (mf:with-fiber (outer (lambda ()
                                              (mf:with-fiber (inner (lambda ()
                                                                      (unwind-protect (mt:abort-thread)
                                                                        (push ':inner unwound))))
                                                (unwind-protect (mf:resume-fiber inner)
                                                  (push ':outer unwound)))))
                        (unwind-protect (mf:resume-fiber outer)
                          (push ':thread unwound))))
                    ':returned))))
    (check (eq (mt:join-thread thread :default ':aborted) ':aborted))
    (check (equal unwound '(:thread :outer :inner)))))

(defun %deep-protect (n)
  (cond ((zerop n) ':ok)
        (t (unwind-protect (%deep-protect (- n 1))
             nil))))

(defun fiber-control-stack-scales-with-size ()
  ;; Requesting a larger :STACK-SIZE scales the control and binding stacks too.
  (mf:with-fiber-thread ()
    (mf:with-fiber (fiber (lambda () (%deep-protect 6000))
                          :stack-size (* 2 1024 1024))
      (check (eq (mf:resume-fiber fiber) ':ok)))))

(defun %large-frame-callee (yieldp)
  (miser-ext:gc)
  (when yieldp
    (mf:yield-fiber ':parked))
  (miser-ext:gc)
  42)

(defun %make-large-frame-fn (slots)
  (let ((vars (loop :for i :below slots :collect (gensym "R"))))
    (compile nil
             `(lambda (yieldp)
                (let ,(mapcar (lambda (v) (list v 1)) vars)
                  (let ((r (%large-frame-callee yieldp)))
                    (+ r ,(first vars) ,(car (last vars)))))))))

(defun fiber-large-frame-gc ()
  ;; Trimming a fiber stack during GC must preserve caller frames larger than
  ;; one commit page so returning to the caller does not fault, including when
  ;; GC runs inside a foreign callback.
  (let ((fn (%make-large-frame-fn 5000)))
    (mf:with-fiber-thread ()
      (mf:with-fiber (fiber (lambda () (funcall fn nil)))
        (check (eql (mf:resume-fiber fiber) 44)))
      (mf:with-fiber (fiber (lambda () (funcall fn t)))
        (check (eq (mf:resume-fiber fiber) ':parked))
        (miser-ext:gc)
        (check (eql (mf:resume-fiber fiber) 44)))
      (when (ffi:foreign-callbacks-supported-p)
        (let* ((sig (ffi:make-foreign-signature ':int '(:int)))
               (cb (ffi:make-foreign-callback (lambda (x) (miser-ext:gc) (1+ x)) sig))
               (vars (loop :for i :below 4500 :collect (gensym "C")))
               (cb-fn (compile nil
                               `(lambda ()
                                  (let ,(mapcar (lambda (v) (list v 1)) vars)
                                    (let ((r (ffi:foreign-call ,cb ,sig 41)))
                                      (+ r ,(first vars) ,(car (last vars)))))))))
          (mf:with-fiber (fiber cb-fn)
            (check (eql (mf:resume-fiber fiber) 44))))))))

(defun fiber-exit-and-validation ()
  ;; MAKE-FIBER rejects NIL and non-callable designators.
  (mf:with-fiber-thread ()
    (check (typep (handler-case (mf:make-fiber nil) (type-error (c) c)) 'type-error))
    (check (typep (handler-case (mf:make-fiber 123) (type-error (c) c)) 'type-error))
    ;; EXIT propagates out of nested fibers to the main stack's WITH-EXIT-CATCH.
    (let ((unwound '()))
      (check (eql (with-exit-catch
                    (mf:with-fiber (outer (lambda ()
                                            (mf:with-fiber (inner (lambda ()
                                                                    (unwind-protect
                                                                         (sys:exit :code 3)
                                                                      (push ':inner unwound))))
                                              (unwind-protect (mf:resume-fiber inner)
                                                (push ':outer unwound)))))
                      (unwind-protect (mf:resume-fiber outer)
                        (push ':main unwound))))
                  3))
      (check (equal unwound '(:main :outer :inner))))
    ;; EXIT from a switch-fiber pair whose direct return link dies still falls back to main.
    (check (eql (with-exit-catch
                  (let* ((worker nil)
                         (sched (mf:make-fiber
                                 (lambda ()
                                   (mf:switch-fiber (mf:current-fiber) worker ':go)
                                   (mf:switch-fiber (mf:current-fiber) worker ':exit)))))
                    (setq worker (mf:make-fiber
                                  (lambda (msg)
                                    (declare (ignore msg))
                                    (mf:switch-fiber (mf:current-fiber) sched ':back)
                                    (sys:exit :code 5))))
                    (unwind-protect (mf:resume-fiber sched)
                      (mf:release-fiber worker)
                      (mf:release-fiber sched))))
                5))
    ;; GET-BYTES-CONSED never decreases when a fiber finishes.
    (let ((before (miser-ext:get-bytes-consed)))
      (mf:with-fiber (f (lambda () 1))
        (check (eql (mf:resume-fiber f) 1)))
      (check (>= (miser-ext:get-bytes-consed) before)))
    ;; ABORT restart terminates the fiber cleanly and propagates to an outer ABORT restart.
    (let ((caught nil))
      (restart-case
          (mf:with-fiber (fiber (lambda () (invoke-restart 'abort)))
            (mf:resume-fiber fiber))
        (abort () (setq caught t)))
      (check caught))
    ;; FIBER-RETURN-ERROR retains the condition that ended the fiber.
    (let* ((main (mf:current-fiber))
           (caught-return-error nil)
           (middle nil)
           (inner (mf:make-fiber (lambda ()
                                   (mf:release-fiber middle)
                                   (error 'program-error)))))
      (setq middle (mf:make-fiber (lambda () (mf:resume-fiber inner))))
      (let ((miser-ext:*invoke-debugger-hook*
              (lambda (condition prev)
                (declare (ignore prev))
                (setq caught-return-error condition)
                (mf:switch-fiber (mf:current-fiber) main ':recovered))))
        (check (eq (mf:resume-fiber middle) ':recovered)))
      (check (typep caught-return-error 'mf:fiber-return-error))
      (check (eq (mf:fiber-return-error-target caught-return-error) middle))
      (check (typep (mf:fiber-return-error-condition caught-return-error) 'program-error))
      (mf:release-fiber inner)
      (mf:release-fiber middle))
    ;; ABORT-THREAD from a debugger hook on FIBER-RETURN-ERROR aborts cleanly.
    (let ((th (mt:make-thread
               (lambda ()
                 (mf:with-fiber-thread ()
                   (let* ((middle nil)
                          (inner (mf:make-fiber (lambda ()
                                                  (mf:release-fiber middle)
                                                  (error 'program-error)))))
                     (setq middle (mf:make-fiber (lambda () (mf:resume-fiber inner))))
                     (let ((miser-ext:*invoke-debugger-hook*
                             (lambda (condition prev)
                               (declare (ignore condition prev))
                               (mt:abort-thread))))
                       (mf:resume-fiber middle))))))))
      (check (eq (mt:join-thread th :default ':aborted) ':aborted)))
    ;; A thread sitting in FIBER-RETURN-ERROR's debugger can still be terminated.
    (let* ((in-debugger nil)
           (th (mt:make-thread
                (lambda ()
                  (mf:with-fiber-thread ()
                    (let* ((middle nil)
                           (inner (mf:make-fiber (lambda ()
                                                   (mf:release-fiber middle)
                                                   (error 'program-error)))))
                      (setq middle (mf:make-fiber (lambda () (mf:resume-fiber inner))))
                      (let ((miser-ext:*invoke-debugger-hook*
                              (lambda (condition prev)
                                (declare (ignore condition prev))
                                (setq in-debugger t)
                                (loop (sleep 0.005)))))
                        (mf:resume-fiber middle))))))))
      (loop :until in-debugger :do (mt:thread-yield))
      (mt:terminate-thread th)
      (check (eq (mt:join-thread th :default ':aborted) ':aborted)))))

(defvar *debug-signal* nil
  "Flag set by forms evaluated inside the standard debugger during fiber tests.")

(defun %call-in-debugger (commands)
  "Enter BREAK with *DEBUG-IO* reading COMMANDS and discarding output."
  (let ((*debug-io* (make-two-way-stream (make-string-input-stream commands)
                                         (make-string-output-stream)))
        (miser-ext:*invoke-debugger-hook* nil)
        (*debugger-hook* nil))
    (break)))

(defun fiber-debugger-and-holds ()
  ;; A fiber stopped inside the standard debugger (BREAK) still receives
  ;; TERMINATE-THREAD, including when resumed from an UNWIND-PROTECT cleanup.
  (setq *debug-signal* nil)
  (let ((th (mt:make-thread
             (lambda ()
               (mf:with-fiber-thread ()
                 (unwind-protect nil
                   (mf:with-fiber
                       (f (lambda ()
                            (%call-in-debugger
                             "(progn (setq miser-internal/tests/lisp/fibers-suite::*debug-signal* t) (loop (sleep 0.005)))
")))
                     (mf:resume-fiber f))))))))
    (loop :until *debug-signal* :do (mt:thread-yield))
    (mt:terminate-thread th)
    (check (eq (mt:join-thread th :default ':aborted) ':aborted)))
  ;; Nested holds: a cleanup resuming A, which resumes B inside
  ;; WITHOUT-INTERRUPTS, must NOT let B's BREAK debugger lift A's WITHOUT-INTERRUPTS hold.
  (setq *debug-signal* nil)
  (let* ((a-finished nil)
         (th (mt:make-thread
              (lambda ()
                (mf:with-fiber-thread ()
                  (unwind-protect (loop (sleep 0.005))
                    (mf:with-fiber
                        (a (lambda ()
                             (mt:without-interrupts
                               (mf:with-fiber
                                   (b (lambda ()
                                        (%call-in-debugger
                                         "(progn (setq miser-internal/tests/lisp/fibers-suite::*debug-signal* t) (dotimes (k 4) (sleep 0.005) (miser-fiber:yield-fiber)))
:continue
")))
                                 (mf:join-fiber b))
                               (setq a-finished t))))
                      (mf:join-fiber a))))))))
    (sleep 0.015)
    (mt:terminate-thread th)
    (loop :until *debug-signal* :do (mt:thread-yield))
    (mt:terminate-thread th)
    (check (eq (mt:join-thread th :default ':aborted) ':aborted))
    (check a-finished))
  ;; FIBER-RETURN-ERROR inside a fiber resumed from a cleanup is also terminable.
  (let* ((in-debugger nil)
         (th (mt:make-thread
              (lambda ()
                (mf:with-fiber-thread ()
                  (unwind-protect nil
                    (let* ((middle nil)
                           (inner (mf:make-fiber (lambda ()
                                                   (mf:release-fiber middle)
                                                   (error 'program-error)))))
                      (setq middle (mf:make-fiber (lambda () (mf:resume-fiber inner))))
                      (let ((miser-ext:*invoke-debugger-hook*
                              (lambda (condition prev)
                                (declare (ignore condition prev))
                                (setq in-debugger t)
                                (loop (sleep 0.005)))))
                        (mf:resume-fiber middle)))))))))
    (loop :until in-debugger :do (mt:thread-yield))
    (mt:terminate-thread th)
    (check (eq (mt:join-thread th :default ':aborted) ':aborted)))
  ;; Releasing a protected caller A while child B runs recomputes B's hold.
  (mf:with-fiber-thread ()
    (let ((main (mf:current-fiber))
          (a nil)
          (b nil))
      (setq b (mf:make-fiber
               (lambda ()
                 (mf:release-fiber a)
                 (mf:switch-fiber b main
                   (handler-case (mt:with-timeout 0.03 (sleep 0.4) ':not-fired)
                     (mt:timeout () ':fired))))))
      (setq a (mf:make-fiber (lambda () (unwind-protect nil (mf:resume-fiber b)))))
      (check (eq (mf:resume-fiber a) ':fired))
      (mf:release-fiber b)))
  ;; Yielding out of BREAK under a cleanup, leaving the cleanup, resuming
  ;; normally, and typing :CONTINUE must NOT leave the fiber held.
  (let* ((ready nil)
         (th (mt:make-thread
              (lambda ()
                (mf:with-fiber-thread ()
                  (mf:with-fiber
                      (f (lambda ()
                           (%call-in-debugger
                            "(miser-fiber:yield-fiber ':in-debug)
:continue
")
                           (setq ready t)
                           (loop (sleep 0.005))))
                    (unwind-protect nil
                      (check (eq (mf:resume-fiber f) ':in-debug)))
                    (mf:resume-fiber f)))))))
    (loop :until ready :do (mt:thread-yield))
    (mt:terminate-thread th)
    (check (eq (mt:join-thread th :default ':aborted) ':aborted)))
  ;; Yielding out of BREAK outside a cleanup and resuming it from inside a
  ;; cleanup must still accept interrupts at the BREAK prompt.
  (setq *debug-signal* nil)
  (let ((th (mt:make-thread
             (lambda ()
               (mf:with-fiber-thread ()
                 (mf:with-fiber
                     (f (lambda ()
                          (%call-in-debugger
                           "(miser-fiber:yield-fiber ':in-debug)
(progn (setq miser-internal/tests/lisp/fibers-suite::*debug-signal* t) (loop (sleep 0.005)))
")))
                   (check (eq (mf:resume-fiber f) ':in-debug))
                   (unwind-protect nil
                     (mf:resume-fiber f))))))))
    (loop :until *debug-signal* :do (mt:thread-yield))
    (mt:terminate-thread th)
    (check (eq (mt:join-thread th :default ':aborted) ':aborted))))

(defun fiber-with-timeout-isolation ()
  ;; WITH-TIMEOUT armed in a fiber that yields does not fire in the main fiber;
  ;; it fires in the fiber when that fiber resumes.
  (mf:with-fiber-thread ()
    (mf:with-fiber (fiber (lambda ()
                            (handler-case
                                (mt:with-timeout 0.03
                                  (mf:yield-fiber ':yielded)
                                  ':no-timeout)
                              (mt:timeout () ':timed-out))))
      (check (eq (mf:resume-fiber fiber) ':yielded))
      (let ((main-timed-out nil))
        (handler-case (sleep 0.08)
          (mt:timeout () (setq main-timed-out t)))
        (check (not main-timed-out)))
      (check (eq (mf:resume-fiber fiber) ':timed-out)))
    ;; Nested timeouts expiring while parked do not fire after both forms exit.
    (mf:with-fiber (fiber (lambda ()
                            (let ((first-result
                                    (handler-case
                                        (mt:with-timeout 0.02
                                          (mt:with-timeout 0.04
                                            (mf:yield-fiber ':parked)
                                            ':no-timeout))
                                      (mt:timeout () ':timed-out))))
                              (mf:yield-fiber first-result)
                              ':after-exiting-both)))
      (check (eq (mf:resume-fiber fiber) ':parked))
      (sleep 0.09)
      (check (eq (mf:resume-fiber fiber) ':timed-out))
      (check (eq (mf:resume-fiber fiber) ':after-exiting-both)))
    ;; A previous SWITCH-FIBER to main must not route a later fiber timeout to main.
    (let ((main (mf:current-fiber)))
      (mf:with-fiber (fiber (lambda ()
                              (mf:switch-fiber (mf:current-fiber) main ':hi)
                              (handler-case
                                  (mt:with-timeout 0.03
                                    (mf:yield-fiber ':parked)
                                    ':no-timeout)
                                (mt:timeout () ':fiber-timed-out))))
        (check (eq (mf:resume-fiber fiber) ':hi))
        (check (eq (mf:resume-fiber fiber) ':parked))
        (let ((main-timed-out nil))
          (handler-case (sleep 0.08)
            (mt:timeout () (setq main-timed-out t)))
          (check (not main-timed-out)))
        (check (eq (mf:resume-fiber fiber) ':fiber-timed-out))))
    ;; A timeout expiring while parked inside a cleanup or WITHOUT-INTERRUPTS
    ;; waits for that protected region to finish before signaling.
    (let ((cleanup-ran nil))
      (mf:with-fiber (fiber (lambda ()
                              (handler-case
                                  (mt:with-timeout 0.02
                                    (unwind-protect nil
                                      (mf:yield-fiber ':in-cleanup)
                                      (setq cleanup-ran t))
                                    (sleep 0.01)
                                    ':no-timeout)
                                (mt:timeout () ':timed-out))))
        (check (eq (mf:resume-fiber fiber) ':in-cleanup))
        (sleep 0.06)
        (check (eq (mf:resume-fiber fiber) ':timed-out))
        (check cleanup-ran)))
    (let ((body-ran nil))
      (mf:with-fiber (fiber (lambda ()
                              (handler-case
                                  (mt:with-timeout 0.02
                                    (mt:without-interrupts
                                      (mf:yield-fiber ':in-woi)
                                      (setq body-ran t))
                                    (sleep 0.01)
                                    ':no-timeout)
                                (mt:timeout () ':timed-out))))
        (check (eq (mf:resume-fiber fiber) ':in-woi))
        (sleep 0.06)
        (check (eq (mf:resume-fiber fiber) ':timed-out))
        (check body-ran)))
    ;; WITH-TIMEOUT around a switch-fiber pair fires in main.
    (let* ((worker nil)
           (sched (mf:make-fiber
                   (lambda ()
                     (loop (mf:switch-fiber (mf:current-fiber) worker ':a))))))
      (setq worker (mf:make-fiber
                    (lambda (m)
                      (declare (ignore m))
                      (loop (sleep 0.005)
                            (mf:switch-fiber (mf:current-fiber) sched ':b)))))
      (check (eq (handler-case
                     (mt:with-timeout 0.05 (mf:resume-fiber sched))
                   (mt:timeout () ':sched-timed-out))
                 ':sched-timed-out))
      (mf:release-fiber worker)
      (mf:release-fiber sched))
    ;; A timeout that expires while parked is not lost if the fiber migrates
    ;; while its old thread is deferring interrupts.
    (let* ((fiber (mf:make-fiber
                   (lambda ()
                     (handler-case
                         (mt:with-timeout 0.02
                           (mf:yield-fiber ':parked)
                           (sleep 0.2)
                           ':no-timeout)
                       (mt:timeout () ':migrated-timeout)))))
           (worker nil))
      (check (eq (mf:resume-fiber fiber) ':parked))
      (mt:without-interrupts
        (sleep 0.06)
        (setq worker (mt:make-thread
                      (lambda ()
                        (loop :until (eq (mf:fiber-thread fiber) mt:*current-thread*)
                              :do (mt:thread-yield))
                        (mf:with-fiber-thread ()
                          (prog1 (mf:resume-fiber fiber)
                            (mf:release-fiber fiber))))))
        (mf:fiber-migrate fiber worker))
      (check (eq (mt:join-thread worker) ':migrated-timeout)))
    ;; A timeout caught inside WITH-TIMEOUT must not fire a second time on a
    ;; subsequent switch.
    (mf:with-fiber (f (lambda () (loop (mf:yield-fiber))))
      (check (equal (mt:with-timeout 0.02
                      (list (handler-case (sleep 0.2) (mt:timeout () ':first))
                            (handler-case (progn (mf:resume-fiber f) ':ok)
                              (mt:timeout () ':again))))
                    '(:first :ok))))
    ;; A timeout expired while parked, resumed under WITHOUT-INTERRUPTS, and
    ;; then migrated still fires on the new thread.
    (let* ((fiber (mf:make-fiber
                   (lambda ()
                     (handler-case
                         (mt:with-timeout 0.02
                           (mt:without-interrupts
                             (mf:yield-fiber ':parked-1)
                             (mf:yield-fiber ':parked-2))
                           (sleep 0.2)
                           ':no-timeout)
                       (mt:timeout () ':migrated-after-woi)))))
           (worker nil))
      (check (eq (mf:resume-fiber fiber) ':parked-1))
      (sleep 0.06)
      (check (eq (mf:resume-fiber fiber) ':parked-2))
      (setq worker (mt:make-thread
                    (lambda ()
                      (loop :until (eq (mf:fiber-thread fiber) mt:*current-thread*)
                            :do (mt:thread-yield))
                      (mf:with-fiber-thread ()
                        (prog1 (mf:resume-fiber fiber)
                          (mf:release-fiber fiber))))))
      (mf:fiber-migrate fiber worker)
      (check (eq (mt:join-thread worker) ':migrated-after-woi)))
    ;; Non-main scheduler: worker switch-fiber to scheduler must not misroute
    ;; worker timeouts to scheduler, and scheduler WITH-TIMEOUT around a
    ;; switch-fiber pair fires cleanly in the scheduler.
    (let ((main (mf:current-fiber)))
      (mf:with-fiber (sched
                      (lambda ()
                        (let ((self (mf:current-fiber)))
                          (mf:with-fiber (w (lambda ()
                                              (mf:switch-fiber (mf:current-fiber) self ':hi)
                                              (handler-case
                                                  (mt:with-timeout 0.02
                                                    (mf:yield-fiber ':parked)
                                                    ':no-timeout)
                                                (mt:timeout () ':worker-timed-out))))
                            (check (eq (mf:resume-fiber w) ':hi))
                            (check (eq (mf:resume-fiber w) ':parked))
                            (let ((sched-hit nil))
                              (handler-case (sleep 0.06)
                                (mt:timeout () (setq sched-hit t)))
                              (check (not sched-hit)))
                            (check (eq (mf:resume-fiber w) ':worker-timed-out)))
                          (mf:switch-fiber self main ':sched-done))))
        (check (eq (mf:resume-fiber sched) ':sched-done))))
    (mf:with-fiber (sched
                    (lambda ()
                      (let* ((p2 nil)
                             (p1 (mf:make-fiber
                                  (lambda ()
                                    (loop (mf:switch-fiber (mf:current-fiber) p2 ':a))))))
                        (setq p2 (mf:make-fiber
                                  (lambda (m)
                                    (declare (ignore m))
                                    (loop (sleep 0.005)
                                          (mf:switch-fiber (mf:current-fiber) p1 ':b)))))
                        (prog1 (handler-case (mt:with-timeout 0.04 (mf:resume-fiber p1))
                                 (mt:timeout () ':sched-pair-timed-out))
                          (mf:release-fiber p2)
                          (mf:release-fiber p1)))))
      (check (eq (mf:resume-fiber sched) ':sched-pair-timed-out)))
    ;; Releasing a finished predecessor A that handed off to B must not sever
    ;; B's caller chain to main or misroute B's timeouts.
    (let ((main (mf:current-fiber))
          (a nil)
          (b nil))
      (setq b (mf:make-fiber
               (lambda ()
                 (mf:switch-fiber (mf:current-fiber) a ':back-to-a)
                 (mf:release-fiber a)
                 (let ((res (handler-case
                                (mt:with-timeout 0.02
                                  (mf:switch-fiber (mf:current-fiber) main ':b-parked)
                                  ':no-timeout)
                              (mt:timeout () ':b-timed-out))))
                   (mf:switch-fiber (mf:current-fiber) main res)))))
      (setq a (mf:make-fiber (lambda () (mf:resume-fiber b))))
      (check (eq (mf:resume-fiber a) ':b-parked))
      (let ((main-hit nil))
        (handler-case (sleep 0.06)
          (mt:timeout () (setq main-hit t)))
        (check (not main-hit)))
      (check (eq (mf:resume-fiber b) ':b-timed-out))
      (mf:release-fiber b))
    ;; Releasing a fiber parked in a long WITH-TIMEOUT deactivates its timeout
    ;; so the timer thread stops and SAVE-THE-WORLD succeeds without WORLD-SAVE-ERROR.
    (ensure-directories-exist *directory*)
    (let ((fiber (mf:make-fiber (lambda () (mt:with-timeout 3600 (mf:yield-fiber ':parked))))))
      (check (eq (mf:resume-fiber fiber) ':parked))
      (mf:release-fiber fiber)
      (let ((world (exe:save-the-world (%file "fibers-released-timeout") :run-hooks nil)))
        (check (probe-file world))
        (delete-file world)))
    ;; Rapid async timeouts landing during fiber switches must not corrupt
    ;; CALL-DEPTH or create a CALLER cycle. Start the fibers once before arming
    ;; the 0.5 ms timer so their HANDLER-CASE contours are already active.
    (flet ((stubborn (step)
             (lambda ()
               (loop (handler-case (loop (funcall step))
                       (mt:timeout () nil))))))
      (mf:with-fiber (w (stubborn #'mf:yield-fiber))
        (mf:with-fiber (f (stubborn (lambda () (mf:resume-fiber w) (mf:yield-fiber))))
          (mf:resume-fiber f)
          (dotimes (i 250)
            (handler-case (mt:with-timeout 0.0005 (dotimes (j 400) (mf:resume-fiber f)))
              (mt:timeout () nil))))))
    ;; Closely spaced nested timeouts escaping a fiber must not enter the debugger
    ;; while %ENTRY's handler is unwinding.
    (labels ((spin-poll () nil)
             (spin () (loop (spin-poll))))
      (dotimes (i 200)
        (mf:with-fiber (f #'spin)
          (check (member (handler-case
                             (mt:with-timeout 0.001
                               (handler-case (mt:with-timeout 0.00102 (mf:resume-fiber f))
                                 (mt:timeout () ':inner)))
                           (mt:timeout () ':outer))
                         '(:inner :outer)))))))
  ;; Releasing a main fiber while inside WITH-TIMEOUT must not disarm the
  ;; timeout on the running thread.
  (let ((main-timed-out nil)
        (m (mf:make-main-fiber)))
    (unwind-protect
         (handler-case
             (mt:with-timeout 0.03
               (mf:release-fiber m)
               (sleep 0.3))
           (mt:timeout () (setq main-timed-out t)))
      (mf:release-fiber m))
    (check main-timed-out)))

(defun fiber-interrupt-protection ()
  ;; Terminating a thread looping over fresh fibers must not crash at entry/exit.
  (dotimes (i 25)
    (let* ((started nil)
           (th (mt:make-thread
                (lambda ()
                  (mf:with-fiber-thread ()
                    (setq started t)
                    (loop
                      (mf:with-fiber (f (lambda () 1))
                        (mf:resume-fiber f))))))))
      (loop :until started :do (mt:thread-yield))
      (mt:terminate-thread th)
      (check (eq (mt:join-thread th :default ':aborted) ':aborted))))
  ;; A fiber resumed from an UNWIND-PROTECT cleanup or non-main WITHOUT-INTERRUPTS
  ;; keeps interrupts deferred until the protected region finishes.
  (let* ((in-cleanup nil)
         (cleanup-finished nil)
         (th (mt:make-thread
              (lambda ()
                (mf:with-fiber-thread ()
                  (unwind-protect (loop (sleep 0.005))
                    (setq in-cleanup t)
                    (mf:with-fiber (helper (lambda ()
                                             (dotimes (k 5)
                                               (sleep 0.005)
                                               (mf:yield-fiber))
                                             ':done))
                      (loop :while (mf:fiber-alive-p helper)
                            :do (mf:resume-fiber helper)))
                    (setq cleanup-finished t)))))))
    (sleep 0.015)
    (mt:terminate-thread th)
    (loop :until in-cleanup :do (mt:thread-yield))
    (mt:terminate-thread th)
    (check (eq (mt:join-thread th :default ':aborted) ':aborted))
    (check cleanup-finished))
  ;; Non-main WITHOUT-INTERRUPTS protects a resumed child fiber even when the
  ;; child uses WITH-MUTEX and CONDITION-WAIT (must neither leak nor spin).
  (let* ((in-protected nil)
         (protected-finished nil)
         (lock (mt:make-mutex :name "fiber-int-test"))
         (wq (mt:make-waitqueue :name "fiber-int-wq"))
         (th (mt:make-thread
              (lambda ()
                (mf:with-fiber-thread ()
                  (mf:with-fiber (outer (lambda ()
                                          (mt:without-interrupts
                                            (setq in-protected t)
                                            (mf:with-fiber (inner (lambda ()
                                                                    (mt:with-mutex (lock)
                                                                      (mt:condition-wait wq lock
                                                                                         :timeout 0.03
                                                                                         :reacquire-on-timeout t))
                                                                    (dotimes (k 3)
                                                                      (mt:with-mutex (lock)
                                                                        (sleep 0.005))
                                                                      (mf:yield-fiber))))
                                              (mf:join-fiber inner))
                                            (setq protected-finished t))))
                    (mf:join-fiber outer)))))))
    (loop :until in-protected :do (mt:thread-yield))
    (mt:terminate-thread th)
    (check (eq (mt:join-thread th :default ':aborted) ':aborted))
    (check protected-finished))
  ;; Main running a switch-fiber pair inside an UNWIND-PROTECT cleanup keeps
  ;; interrupts deferred across the pair until the cleanup ends.
  (let* ((in-cleanup nil)
         (cleanup-finished nil)
         (th (mt:make-thread
              (lambda ()
                (mf:with-fiber-thread ()
                  (let ((main (mf:current-fiber)))
                    (unwind-protect (loop (sleep 0.005))
                      (setq in-cleanup t)
                      (let* ((b nil)
                             (a (mf:make-fiber
                                 (lambda ()
                                   (dotimes (k 4)
                                     (sleep 0.005)
                                     (mf:switch-fiber (mf:current-fiber) b k))
                                   (mf:switch-fiber (mf:current-fiber) main ':done)))))
                        (setq b (mf:make-fiber
                                 (lambda (v)
                                   (declare (ignore v))
                                   (loop
                                     (sleep 0.005)
                                     (mf:switch-fiber (mf:current-fiber) a ':back)))))
                        (unwind-protect (mf:resume-fiber a)
                          (mf:release-fiber b)
                          (mf:release-fiber a)))
                      (setq cleanup-finished t))))))))
    (sleep 0.015)
    (mt:terminate-thread th)
    (loop :until in-cleanup :do (mt:thread-yield))
    (mt:terminate-thread th)
    (check (eq (mt:join-thread th :default ':aborted) ':aborted))
    (check cleanup-finished))
  ;; Main resuming A inside WITHOUT-INTERRUPTS, A switching to main, main
  ;; leaving WITHOUT-INTERRUPTS and yielding/resuming A must leave A interruptible
  ;; even if A entered WITH-MUTEX while main held WITHOUT-INTERRUPTS.
  (let* ((lock (mt:make-mutex :name "fiber-capture-test"))
         (ready nil)
         (th (mt:make-thread
              (lambda ()
                (mf:with-fiber-thread ()
                  (let ((main (mf:current-fiber)))
                    (mf:with-fiber (a (lambda ()
                                        (mt:with-mutex (lock)
                                          (mf:switch-fiber (mf:current-fiber) main ':back)
                                          (setq ready t)
                                          (loop (sleep 0.005)))))
                      (mt:without-interrupts
                        (mf:resume-fiber a))
                      (mf:yield-fiber))))))))
    (loop :until ready :do (mt:thread-yield))
    (mt:terminate-thread th)
    (check (eq (mt:join-thread th :default ':aborted) ':aborted)))
  ;; Non-main scheduler: worker switching back to scheduler from WITHOUT-INTERRUPTS
  ;; does not stick interrupt_hold on the scheduler.
  (let* ((ready nil)
         (th (mt:make-thread
              (lambda ()
                (mf:with-fiber-thread ()
                  (mf:with-fiber (sched
                                  (lambda ()
                                    (let ((self (mf:current-fiber)))
                                      (mf:with-fiber (w (lambda ()
                                                          (mt:without-interrupts
                                                            (mf:switch-fiber (mf:current-fiber) self ':back))))
                                        (check (eq (mf:resume-fiber w) ':back))
                                        (mf:resume-fiber w))
                                      (setq ready t)
                                      (loop (sleep 0.005)))))
                    (mf:resume-fiber sched)))))))
    (loop :until ready :do (mt:thread-yield))
    (mt:terminate-thread th)
    (check (eq (mt:join-thread th :default ':aborted) ':aborted)))
  ;; Returning straight past an interrupt-holding intermediate fiber X to a
  ;; shallower non-main scheduler clears X's hold so the scheduler is interruptible.
  (let* ((ready nil)
         (th (mt:make-thread
              (lambda ()
                (mf:with-fiber-thread ()
                  (mf:with-fiber (sched
                                  (lambda ()
                                    (let* ((self (mf:current-fiber))
                                           (w (mf:make-fiber
                                               (lambda ()
                                                 (mf:switch-fiber (mf:current-fiber) self ':bypassed))))
                                           (x (mf:make-fiber
                                               (lambda ()
                                                 (mt:without-interrupts
                                                   (mf:resume-fiber w))))))
                                      (unwind-protect
                                           (progn
                                             (check (eq (mf:resume-fiber x) ':bypassed))
                                             (setq ready t)
                                             (loop (sleep 0.005)))
                                        (mf:release-fiber w)
                                        (mf:release-fiber x)))))
                    (mf:resume-fiber sched)))))))
    (loop :until ready :do (mt:thread-yield))
    (mt:terminate-thread th)
    (check (eq (mt:join-thread th :default ':aborted) ':aborted)))
  ;; Switching to main from inside WITHOUT-INTERRUPTS does not leave main stuck
  ;; uninterruptible.
  (let ((th (mt:make-thread
             (lambda ()
               (mf:with-fiber-thread ()
                 (let ((main (mf:current-fiber)))
                   (mf:with-fiber (f (lambda ()
                                       (mt:without-interrupts
                                         (mf:switch-fiber (mf:current-fiber) main ':to-main))))
                     (check (eq (mf:resume-fiber f) ':to-main))
                     (mf:resume-fiber f)))
                 (loop (sleep 0.005)))))))
    (sleep 0.03)
    (mt:terminate-thread th)
    (check (eq (mt:join-thread th :default ':aborted) ':aborted)))
  ;; Main's WITH-TIMEOUT still fires promptly when a child repeatedly yields
  ;; while inside WITHOUT-INTERRUPTS (re-arming thread-deferred on switch).
  (mf:with-fiber-thread ()
    (mf:with-fiber (f (lambda ()
                        (mt:without-interrupts
                          (loop (sleep 0.005) (mf:yield-fiber)))))
      (check (eq (handler-case
                     (mt:with-timeout 0.05
                       (loop (mf:resume-fiber f)))
                   (mt:timeout () ':main-timed-out))
                 ':main-timed-out))))
  ;; TERMINATE-THREAD on a switch-fiber pair whose direct return link dies
  ;; cleanly aborts the thread via fallback to main.
  (let* ((ready nil)
         (th (mt:make-thread
              (lambda ()
                (mf:with-fiber-thread ()
                  (let* ((worker nil)
                         (sched (mf:make-fiber
                                 (lambda ()
                                   (loop (mf:switch-fiber (mf:current-fiber) worker ':tick))))))
                    (setq worker (mf:make-fiber
                                  (lambda (msg)
                                    (declare (ignore msg))
                                    (setq ready t)
                                    (loop
                                      (sleep 0.005)
                                      (mf:switch-fiber (mf:current-fiber) sched ':tock)))))
                    (mf:resume-fiber sched)))))))
    (loop :until ready :do (mt:thread-yield))
    (mt:terminate-thread th)
    (check (eq (mt:join-thread th :default ':aborted) ':aborted)))
  ;; Exiting WITH-LOCKED-HASH-TABLE inside a fiber resumed under WITHOUT-INTERRUPTS
  ;; re-arms FINALIZERS-PENDING rather than running finalizers under the hold.
  (mf:with-fiber-thread ()
    (let ((table (make-hash-table :synchronized t))
          (mutex (mt:make-mutex :name "finalizer-hold-mutex"))
          (ran nil))
      (flet ((arm ()
               (miser-ext:finalize (list 'trigger)
                                   (lambda ()
                                     (mt:with-mutex (mutex)
                                       (setq ran t))))
               nil))
        (mf:with-fiber (worker (lambda ()
                                 (miser-ext:with-locked-hash-table (table)
                                   (arm)
                                   (miser-internal/kernel/primitives:%primitive 'gc nil)
                                   (identity 1)
                                   (mf:yield-fiber ':parked))
                                 ':finished))
          (check (eq (mf:resume-fiber worker) ':parked))
          (mt:without-interrupts
            (mt:with-mutex (mutex)
              (check (eq (mf:resume-fiber worker) ':finished))
              (check (not ran))))
          (dotimes (i 8) (identity i))
          (check ran))))))

(defun fiber-dx-stacks ()
  ;; Live DX objects on suspended fibers survive yields, full GCs, ROOM
  ;; census walks, and cross-thread migration without corrupting either fiber.
  (mf:with-fiber-thread ()
    (let* ((f1 (mf:make-fiber
                (lambda (tag)
                  (declare (optimize (safety 0)))
                  (let ((xs (list (vector tag 10) (vector tag 20)))
                        (buf (make-array 4 :element-type '(unsigned-byte 8)
                                           :initial-element 7)))
                    (declare (dynamic-extent xs buf))
                    (mf:yield-fiber (aref (first xs) 0))
                    (miser-ext:gc :full t)
                    (mf:yield-fiber (+ (aref (second xs) 1) (aref buf 3)))
                    (list (aref (first xs) 0) (aref (first xs) 1) (aref buf 0))))))
           (f2 (mf:make-fiber
                (lambda (n)
                  (declare (optimize (safety 0)))
                  (let ((ys (list n (+ n 1) (+ n 2))))
                    (declare (dynamic-extent ys))
                    (mf:yield-fiber (apply #'+ ys))
                    (apply #'+ ys))))))
      (check (eq (mf:resume-fiber f1 'alpha) 'alpha))
      (check (= (mf:resume-fiber f2 100) 303))
      (miser-ext:gc :full t)
      (with-output-to-string (*standard-output*)
        (room t))
      (check (= (mf:resume-fiber f1) 27))
      (check (= (mf:resume-fiber f2) 303))
      ;; Migrate suspended f1 (with live DX conses & u8-vector) to another thread.
      (let* ((done nil)
             (result nil)
             (worker (mt:make-thread
                      (lambda ()
                        (mf:with-fiber-thread ()
                          (loop :until done :do (mt:thread-yield))
                          (setq result (mf:resume-fiber f1)))))))
        (mf:fiber-migrate f1 worker)
        (setq done t)
        (mt:join-thread worker)
        (check (equal result '(alpha 10 7))))
      (mf:release-fiber f1)
      (mf:release-fiber f2)))
  ;; Suspended fibers isolate *CONDITION-RESTARTS* from main's DX stack.
  (mf:with-fiber-thread ()
    (let* ((cond-f (make-condition 'simple-error :format-control "fiber"))
           (f (mf:make-fiber
               (lambda ()
                 (restart-bind ((fiber-r (lambda () 'fiber)))
                   (with-condition-restarts cond-f (car miser-internal/conditions/restarts:*restart-clusters*)
                     (mf:yield-fiber 'parked)
                     (mapcar #'restart-name (compute-restarts cond-f))))))))
      (let ((cond-m (make-condition 'simple-error :format-control "main")))
        (restart-bind ((main-r (lambda () 'main)))
          (with-condition-restarts cond-m (car miser-internal/conditions/restarts:*restart-clusters*)
            (check (eq (mf:resume-fiber f) 'parked)))))
      ;; Reuse/poison main's DX stack before resuming F.
      (let ((churn (compile nil '(lambda ()
                                   (declare (optimize (safety 0)))
                                   (let ((a (list 1 2 3 4)) (b (make-array 16)))
                                     (declare (dynamic-extent a b))
                                     (+ (car a) (length b)))))))
        (funcall churn))
      (miser-ext:gc :full t)
      (check (member 'fiber-r (mf:resume-fiber f)))
      (mf:release-fiber f)))
  ;; APPLY of a DX &rest list captured by a DX closure executed on another fiber
  ;; must copy onto the heap for a heap-&rest callee rather than dangling.
  (mf:with-fiber-thread ()
    (let* ((box (list '()))
           (note (compile nil `(lambda (&rest r) (push r (car ',box)) nil)))
           (caller (compile nil `(lambda (&rest args)
                                   (declare (optimize (safety 0)) (dynamic-extent args))
                                   (flet ((g () (apply ,note args)))
                                     (declare (dynamic-extent #'g))
                                     (mf:join-fiber (mf:make-fiber #'g)))))))
      (funcall caller 10 20 30)
      (miser-ext:gc :full t)
      (check (equal (car box) '((10 20 30))))))
  ;; A weak pointer into an abandoned suspended fiber's DX stack must be broken
  ;; before sweep_fibers frees that stack.
  (mf:with-fiber-thread ()
    (let ((wp nil))
      (let ((f (mf:make-fiber
                (lambda ()
                  (declare (optimize (safety 0)))
                  (let ((x (list 'abandoned-dx)))
                    (declare (dynamic-extent x))
                    (setq wp (miser-ext:make-weak-pointer x))
                    (mf:yield-fiber 'parked)
                    (car x))))))
        (check (eq (mf:resume-fiber f) 'parked))
        (setq f nil))
      (miser-ext:gc :full t)
      (miser-ext:gc :full t)
      (multiple-value-bind (val live) (miser-ext:weak-pointer-value wp)
        (check (and (null val) (null live))))))
  ;; Stale DX pointers into freed fiber/thread DX stacks must not crash GC,
  ;; and weak pointers into finished fibers' DX stacks must be broken cleanly.
  (mf:with-fiber-thread ()
    (let ((wp nil))
      (mf:join-fiber
       (mf:make-fiber
        (lambda ()
          (declare (optimize (safety 0)))
          (let ((x (list 1 2 3)))
            (declare (dynamic-extent x))
            (setq wp (miser-ext:make-weak-pointer x))
            (length x)))))
      (miser-ext:gc :full t)
      (check (null (nth-value 1 (miser-ext:weak-pointer-value wp))))))
  (let ((slot nil)
        (ready (mt:make-semaphore))
        (done (mt:make-semaphore)))
    (flet ((run-task (f)
             (setq slot f)
             (mt:signal-semaphore ready)
             (mt:wait-on-semaphore done)))
      (let ((worker (mt:make-thread
                     (lambda ()
                       (loop
                         (mt:wait-on-semaphore ready)
                         (let ((task (shiftf slot nil)))
                           (when (eq task ':stop)
                             (mt:signal-semaphore done)
                             (return))
                           (funcall task)
                           (mt:signal-semaphore done)))))))
        (check (= (mt:join-thread
                   (mt:make-thread
                    (lambda ()
                      (declare (optimize (safety 0)))
                      (let ((result 0))
                        (flet ((task () (setq result 49)))
                          (declare (dynamic-extent #'task))
                          (run-task #'task))
                        result))))
                  49))
        (miser-ext:gc :full t)
        (run-task ':stop)
        (mt:join-thread worker))))
  ;; A reachable DX object on an otherwise-unreferenced suspended fiber keeps
  ;; that fiber's DX stack alive across GC.
  (mf:with-fiber-thread ()
    (let ((holder (list nil)))
      (flet ((start ()
               (mf:resume-fiber
                (mf:make-fiber
                 (lambda ()
                   (declare (optimize (safety 0)))
                   (let ((x (list 1 2 3)))
                     (declare (dynamic-extent x))
                     (setf (car holder) x)
                     (mf:yield-fiber ':parked)
                     (setf (car holder) nil)))))
               nil))
        (start)
        (miser-ext:gc :full t)
        (miser-ext:gc :full t)
        (check (equal (car holder) '(1 2 3)))
        (setf (car holder) nil)
        (miser-ext:gc :full t))))
  ;; Ephemerons keyed on a suspended fiber's DX object wake when the fiber
  ;; itself becomes reachable through another ephemeron chain.
  (mf:with-fiber-thread ()
    (let ((t1 (make-hash-table :test 'eq :weakness ':key))
          (t2 (make-hash-table :test 'eq :weakness ':key))
          (t3 (make-hash-table :test 'eq :weakness ':key))
          (k2 (list ':k2)))
      (flet ((store (k)
               (setf (gethash k t1) (make-list 32 :initial-element 7))
               nil))
        (flet ((start ()
                 (let ((f (mf:make-fiber
                           (lambda ()
                             (declare (optimize (safety 0)))
                             (let ((x (list 1 2 3)))
                               (declare (dynamic-extent x))
                               (store x)
                               (mf:yield-fiber ':parked)
                               (multiple-value-bind (v found) (gethash x t1)
                                 (list found (and (listp v)
                                                  (equal v (make-list 32 :initial-element 7)))))))))
                       (k3 (list ':k3)))
                   (mf:resume-fiber f)
                   (setf (gethash k2 t2) k3
                         (gethash k3 t3) f)
                   nil)))
          (start)
          (miser-ext:gc :full t)
          (let ((junk '()))
            (dotimes (i 50) (push (make-list 200) junk))
            (check (equal (mf:resume-fiber (gethash (gethash k2 t2) t3)) '(t t))))))))
  ;; Running a fiber must not disable APPLY heap &rest tail sharing afterward.
  (let ((tail-share (compile nil '(lambda (xs)
                                    (labels ((walk (&rest args)
                                               (cond ((null args) t)
                                                     ((null (cdr args)) (car args))
                                                     ((car args) (apply #'walk (cdr args))))))
                                      (apply #'walk xs)))))
        (xs (make-list 500 :initial-element t)))
    (mf:with-fiber-thread ()
      (mf:join-fiber (mf:make-fiber (lambda () 1))))
    (funcall tail-share xs)
    (let ((before (miser-ext:get-bytes-consed)))
      (check (eq (funcall tail-share xs) t))
      (check (< (- (miser-ext:get-bytes-consed) before) 1024)))))

(defun dx-objects-and-young-collections ()
  ;; Objects on the DX stack of a running or parked fiber are all that refers to
  ;; young ones, also to those that another fiber stores there meanwhile.
  (let ((ballast (make-array 3000000 :initial-element 0)))
    (labels ((make-garbage ()
               (let ((junk nil))
                 (dotimes (i 300000)
                   (setq junk (list i junk (make-string 8)))
                   (when (zerop (mod i 100))
                     (setq junk nil)))))
             (contents (tag &rest rest)
               (declare (optimize (safety 0)) (dynamic-extent rest))
               (let ((pair (list (list tag 1) nil))
                     (vector (make-array 40 :initial-element nil)))
                 (declare (dynamic-extent pair vector))
                 (make-garbage)
                 (setf (second pair) (list tag 2)
                       (svref vector 39) (list tag 3))
                 (make-garbage)
                 (list (copy-tree rest) (copy-tree pair) (svref vector 39))))
             (expected (tag)
               (list (list (list tag 0)) (list (list tag 1) (list tag 2)) (list tag 3))))
      (miser-ext:gc)
      (check (equal (contents 'thread (list 'thread 0)) (expected 'thread)))
      (mf:with-fiber-thread ()
        (let* ((shared (make-array 3 :initial-element nil))
               (fiber (mf:make-fiber
                       (lambda (&rest rest)
                         (declare (optimize (safety 0)) (dynamic-extent rest))
                         (let ((list (list nil (list 'own 1)))
                               (vector (make-array 40 :initial-element nil)))
                           (declare (dynamic-extent list vector))
                           (setf (svref shared 0) list
                                 (svref shared 1) vector)
                           (mf:yield-fiber (contents 'fiber (list 'fiber 0)))
                           (list (copy-tree rest) (copy-tree list) (svref vector 39)))))))
          (check (equal (mf:resume-fiber fiber (list 'rest 0)) (expected 'fiber)))
          (miser-ext:gc)
          (dotimes (i 4)
            (setf (first (svref shared 0)) (list 'other i)
                  (svref (svref shared 1) 39) (list 'other (- i)))
            (make-garbage)
            (check (equal (svref shared 0) (list (list 'other i) '(own 1))))
            (check (equal (svref (svref shared 1) 39) (list 'other (- i)))))
          ;; A weak pointer that is old by the time the list goes.
          (setf (svref shared 2) (miser-ext:make-weak-pointer (svref shared 0)))
          (make-garbage)
          (check (equal (mf:resume-fiber fiber)
                        '(((rest 0)) ((other 3) (own 1)) (other -3))))
          (fill shared nil :end 2)
          (make-garbage)
          (make-garbage)
          (check (null (miser-ext:weak-pointer-value (svref shared 2)))))))
    (check (eql (length ballast) 3000000))))

(defun run-fiber-suite ()
  (stack-primitives)
  (fiber-basics)
  (fiber-initial-arguments)
  (fiber-join-and-nesting)
  (fibers-switch-out-of-turn)
  (fiber-special-bindings)
  (fiber-dynamic-state)
  (fiber-errors-escape-to-the-resumer)
  (fiber-interrupts)
  (fiber-errors-escape-before-interrupts)
  (fiber-pinning)
  (fiber-float-traps)
  (fiber-jit-interaction)
  (fiber-thread-abort)
  (fiber-control-stack-scales-with-size)
  (fiber-large-frame-gc)
  (fiber-exit-and-validation)
  (fiber-debugger-and-holds)
  (fiber-with-timeout-isolation)
  (fiber-interrupt-protection)
  (fibers-need-a-current-fiber)
  (fiber-stack-exhaustion)
  (fiber-default-stack)
  (fiber-serious-conditions-escape)
  (fibers-and-collections)
  (parked-fibers-and-young-collections)
  (abandoned-fibers-are-reclaimed)
  (fiber-churn)
  (fiber-migration)
  (fibers-on-many-threads)
  (fiber-foreign-callbacks)
  (saved-worlds-have-no-fibers)
  (fiber-dx-stacks)
  (dx-objects-and-young-collections))
