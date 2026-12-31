(defpackage #:miser-internal/tests/lisp/host-calls
  (:use #:cl #:miser-internal/tests/lisp/harness)
  (:local-nicknames (#:sys #:miser-sys))
  (:documentation
   "Tests of HOST-CALL on a VM with no host. tests/worker/run.js tests it on the
VM for a web worker."))

(in-package #:miser-internal/tests/lisp/host-calls)

(deftest no-host
  (let ((condition (handler-case (sys:host-call "clock" "")
                     (sys:host-call-error (condition) condition))))
    (check (typep condition 'sys:host-call-error))
    (check (equal (sys:host-call-error-name condition) "clock"))
    (check (search "no host" (princ-to-string condition))))
  (check (handler-case (progn (sys:host-call ':clock "") nil)
           (type-error () t))))
