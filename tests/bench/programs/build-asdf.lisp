;;;; The half of build.lisp that needs ASDF.

(in-package #:miser-bench/build)

;;; The program as an ASDF system, so that ECL can link it. Its output,
;;; including ECL's executable, goes in the cache.
(defun define-program ()
  (let ((source (and *source* (truename *source*))))
    (eval `(asdf:defsystem "miser-bench-program"
             :pathname ,(truename (getenv "BENCH_CACHE"))
             :depends-on ,*systems*
             :components ,(and source `((:file "main" :pathname ,source)))
             :build-operation "program-op"
             :entry-point ,*entry*))))

(defun dump ()
  (setf uiop:*image-entry-point* (entry))
  #-miser
  (uiop:dump-image *output* :executable t
                            #+sbcl :compression #+sbcl (string= *variant* "compressed"))
  #+miser
  (if (string= *variant* "stripped")
      ;; UIOP:DUMP-IMAGE, with Miser's stripping options.
      (progn
        (uiop:call-image-dump-hook)
        (setf uiop:*image-dumped-p* ':executable
              uiop::*image-restored-p* nil)
        (apply #'miser-exe:save-executable *output* ':toplevel #'uiop:restore-image
               (miser-stripped-options)))
      (uiop:dump-image *output* :executable t)))

(define-program)
#+ecl (progn (asdf:load-system "miser-bench-program")
             (asdf:operate 'asdf:program-op "miser-bench-program")
             (uiop:copy-file (asdf:output-file 'asdf:program-op "miser-bench-program") *output*))
#-ecl (progn (asdf:load-system "miser-bench-program")
             (dump))
