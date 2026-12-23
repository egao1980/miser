(defpackage #:miser-bench/mallet
  (:use #:cl)
  (:export #:run))

(in-package #:miser-bench/mallet)

(defparameter *files*
  (sort (directory "deps/miser/**/*.lisp") #'string< :key #'namestring))

(defun run ()
  (let* ((config (mallet/config:get-built-in-config ':default))
         (results (mallet/engine:lint-files *files* :config config))
         (count (loop for (file . violations) in results sum (length violations))))
    (unless (and (= 154 (length results)) (= 211 count))
      (error "Mallet returned ~D files and ~D diagnostics." (length results) count))))
