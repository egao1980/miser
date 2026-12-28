;; Four threads fill a heap whose free pages went back to the system, until the system gives no more memory.
;; Running out of memory is a fair end. A crash, or an object with other contents, is not.
;; Run it with a limit on the memory of the process, see the README. LIMIT-MB holds the megabytes to try for.
(require "miser-thread")
(defvar *mb* (with-open-file (s "limit-mb") (read s)))
(defvar *rounds* 0) (defvar *full* 0) (defvar *bad* nil)
(defun piece (i) (list i (make-array 60 :initial-element i) (list i i)))
(defun intact (p) (let ((i (first p))) (and (every (lambda (e) (eql e i)) (second p)) (equal (third p) (list i i)))))
(defun fill-up (n)
  ;; Keep every third piece, which leaves holes between them.
  (let ((kept nil))
    (handler-case (dotimes (i n) (let ((p (piece i))) (when (zerop (mod i 3)) (push p kept))))
      (storage-condition () (setq *full* (1+ *full*))))
    (unless (every #'intact kept) (push (list :lost (length kept)) *bad*))
    (length kept)))
(let ((old (loop for i below 20000 collect (piece i))) (n (floor (* *mb* 1048576 3) (* 4 640))))
  (loop until (or *bad* (= *rounds* 40)) do
    (let ((ts (loop repeat 4 collect (miser-thread:make-thread (lambda () (fill-up n))))))
      (dolist (th ts) (handler-case (miser-thread:join-thread th) (error () nil))))
    (miser-ext:gc)                      ; gives the free pages back
    (unless (every #'intact old) (push :old *bad*))
    (incf *rounds*)))
(format t "~&memory-limit: rounds ~d, full ~d, bad ~d ~s~%" *rounds* *full* (length *bad*) *bad*)
