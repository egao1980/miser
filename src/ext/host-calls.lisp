(defpackage #:miser-internal/ext/host-calls
  (:use #:cl)
  (:import-from #:miser-internal/kernel/primitives #:%primitive)
  (:import-from #:miser-internal/kernel/strings #:ensure-simple-string)
  (:import-from #:miser-sys #:host-call #:host-call-error #:host-call-error-name)
  (:documentation
   "Calling the host of the VM. A VM built for a web worker has one, the
JavaScript that embeds it, which registers functions by name. This is all that
Lisp has to reach the browser with, since that VM has no foreign functions."))

(in-package #:miser-internal/ext/host-calls)

(define-condition host-call-error (error)
  ((name :initarg :name :reader host-call-error-name)
   (reason :initarg :reason :reader %reason))
  (:report (lambda (condition stream)
             (format stream "The host function ~S failed: ~A"
                     (host-call-error-name condition) (%reason condition))))
  (:documentation "The condition that HOST-CALL signals when it gets no string.
HOST-CALL-ERROR-NAME returns the name of the function."))

(setf (documentation 'host-call-error-name 'function)
      "Return the name that HOST-CALL was given.")

(defun host-call (name argument)
  "Call the function that the VM's host registered under the string NAME with the
string ARGUMENT, wait for it, and return the string it returns. Signal
HOST-CALL-ERROR if there is no such function, if it throws, if what it returns
is not a string, or if the VM has no host."
  (check-type name string)
  (check-type argument string)
  (let ((result (%primitive 'host-call (ensure-simple-string name)
                            (ensure-simple-string argument))))
    (cond ((stringp result) result)
          (t (error 'host-call-error
                    :name name
                    :reason (or (car result) "this VM has no host."))))))
