(defpackage #:miser-internal/ext/jit
  (:use #:cl)
  (:import-from #:miser-internal/kernel/primitives #:%primitive)
  (:import-from #:miser-internal/compiler/load #:named-function)
  (:import-from #:miser-jit
                #:enable-jit #:disable-jit #:jit-enabled-p #:without-jit
                #:clear-cache #:compiled-p #:debug-info)
  (:documentation "The interface to the running VM's native code cache."))

(in-package #:miser-internal/ext/jit)

(defun enable-jit ()
  "Enable native execution process-wide if available. Return no values."
  (%primitive 'set-jit-enabled t)
  (values))

(defun disable-jit ()
  "Interpret bytecode process-wide without discarding cached code. Return no values."
  (%primitive 'set-jit-enabled nil)
  (values))

(defun jit-enabled-p ()
  "Return true if this thread may enter native code, false inside WITHOUT-JIT."
  (%primitive 'jit-enabled-p))

(defmacro without-jit (&body body)
  "Evaluate BODY in the interpreter in this thread only. Return its values and
restore the thread's previous setting on every exit."
  (let ((old (gensym "INHIBITED")))
    `(let ((,old nil))
       (unwind-protect
            (progn
              (setq ,old (%primitive 'set-jit-inhibited t))
              (locally ,@body))
         (%primitive 'set-jit-inhibited ,old)))))

(defun clear-cache ()
  "Discard all cached native code and warmup counts, without changing
enablement or cumulative statistics. Return no values."
  (%primitive 'jit-clear-cache)
  (values))

(defun compiled-p (function)
  "Return true if the VM has native code for the body or a loop of FUNCTION,
a function object or name. Closures over the same template share code."
  (let ((fn (named-function function)))
    (and fn (%primitive 'jit-compiled-p fn))))

(defun debug-info (&optional function)
  "Return an implementation-dependent diagnostic property list for the cache
or for FUNCTION, a function object or name. Return NIL if the VM has no JIT
or the name is undefined. :NATIVE-ENTRIES counts this thread's transfers
from the interpreter, including resumptions, not calls between native bodies."
  (let* ((fn (and function (named-function function)))
         (info (and (or (null function) fn) (%primitive 'jit-debug-info fn))))
    (cond ((null info) nil)
          (fn (list ':body-compiled-p (svref info 0)
                    ':compiled-loops (svref info 2)
                    ':bytecode-bytes (svref info 3)
                    ':code-bytes (svref info 1)
                    ':rejection-reason (case (svref info 4)
                                         ((1) ':debug-entry)
                                         ((2) ':body-too-large)
                                         ((3) ':declined))))
          (t (list ':compiled-blocks (svref info 0)
                   ':code-bytes (svref info 1)
                   ':compilations (svref info 2)
                   ':evictions (svref info 3)
                   ':native-entries (svref info 4))))))
