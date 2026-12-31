;;;; Save the world that tests/worker/run.js calls.
;;;;
;;;; Run as: build/miser-vm build/miser.mir tests/worker/save.lisp WORLD LEVEL

(require "miser-fiber")

(defpackage #:worker-test
  (:use #:cl)
  (:export #:echo #:count #:events #:say #:fail #:depth #:recurse #:leave #:abort #:number
           #:host #:host-error #:through-host #:park #:unpark #:other-world)
  (:shadow #:count #:abort #:number))

(in-package #:worker-test)

(defvar *count* 0)

(defvar *events* '()
  "What the hooks and cleanups recorded, latest first.")

(defvar *depth* 0
  "Bound by the calls that fail.")

(defun echo (text) text)

(defun hidden (text)
  (declare (ignore text))
  "hidden")

(defun number (text)
  (declare (ignore text))
  42)

(defun count (text)
  (declare (ignore text))
  (princ-to-string (incf *count*)))

(defun events (text)
  (declare (ignore text))
  (prin1-to-string *events*))

(defun say (text)
  (write-line text)
  "")

(defun fail (text)
  (let ((*depth* (+ *depth* 1)))
    (unwind-protect (error "Failed: ~A" text)
      (setq *events* '(:cleanup :init)))))

(defun depth (text)
  (declare (ignore text))
  (princ-to-string *depth*))

(defun recurse (text)
  (concatenate 'string (recurse text) "x"))

(defun leave (text)
  (unwind-protect (miser-sys:exit :code (parse-integer text))
    (setq *events* '(:cleanup :init))))

(defun abort (text)
  (declare (ignore text))
  (miser-sys:exit :abort t))

(defun host (text)
  "Call the host function that the first word of TEXT names with the rest."
  (let ((space (or (position #\Space text) (length text))))
    (miser-sys:host-call (subseq text 0 space)
                         (subseq text (min (length text) (+ space 1))))))

(defun host-error (name)
  "Describe the error of calling the host function NAME."
  (handler-case (miser-sys:host-call name "")
    (miser-sys:host-call-error (condition)
      (format nil "~A: ~A" (miser-sys:host-call-error-name condition) condition))))

(defun through-host (text)
  (miser-sys:host-call "identity" text))

(defvar *parked* '()
  "The suspended fibers, latest first.")

(defun park (text)
  "Start a fiber that suspends itself until UNPARK."
  (unless (miser-fiber:current-fiber)
    (miser-fiber:make-main-fiber :name "main"))
  (let ((fiber (miser-fiber:make-fiber
                (lambda ()
                  (let ((answer (miser-fiber:yield-fiber (format nil "parked ~A" text))))
                    (when (string= text "fail")
                      (error "Failed: ~A" answer))
                    (format nil "done ~A ~A" text answer))))))
    (push fiber *parked*)
    (miser-fiber:resume-fiber fiber)))

(defun unpark (text)
  (miser-fiber:resume-fiber (pop *parked*) text))

(defun other-world (file)
  (miser-exe:run-world file))

(push (lambda () (push ':init *events*)) miser-sys:*init-hooks*)
(push (lambda () (push ':exit *events*)) miser-sys:*exit-hooks*)

(destructuring-bind (world level) (miser-sys:program-arguments)
  (miser-exe:save-the-world world
                            :toplevel (lambda () (write-line "The toplevel ran."))
                            :level (parse-integer level)
                            :keep-packages '("WORKER-TEST")
                            :run-hooks nil
                            :exit t))
