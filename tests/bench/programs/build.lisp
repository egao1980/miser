;;;; Build one program as a standalone executable on the running Lisp.
;;;; tests/bench/sizes.py sets the BENCH_* environment variables.

(defpackage #:miser-bench/build
  (:use #:cl))

(in-package #:miser-bench/build)

(defun getenv (name)
  (let ((value #+miser (miser-sys:getenv name)
               #+sbcl (sb-ext:posix-getenv name)
               #+ccl (ccl:getenv name)
               #+(or clisp ecl) (ext:getenv name)))
    (and value (plusp (length value)) value)))

(defun words (string)
  (with-input-from-string (in (or string ""))
    (loop for word = (read in nil) while word collect (string-downcase (string word)))))

(defparameter *output* (getenv "BENCH_OUTPUT"))
(defparameter *variant* (getenv "BENCH_VARIANT"))
(defparameter *source* (getenv "BENCH_SOURCE"))
(defparameter *systems* (words (getenv "BENCH_SYSTEMS")))
(defparameter *entry* (getenv "BENCH_ENTRY"))
(defparameter *miser-options*
  (let ((options (getenv "BENCH_MISER_OPTIONS")))
    (and options (read-from-string options))))

(defun entry ()
  (symbol-function (read-from-string *entry*)))

(defun miser-stripped-options ()
  (append *miser-options* (list ':level 3)))

(defun load-compiled (source binary)
  (unless (probe-file binary)
    (multiple-value-bind (output warnings failure)
        (compile-file source :output-file binary)
      (declare (ignore warnings))
      (unless (and output (not failure))
        (error "Failed to compile ~A." source))))
  (load binary))

;;; A program without libraries doesn't load ASDF, and saves directly.
(defun save-plain ()
  (let ((main (entry)))
    (flet ((toplevel ()
             (funcall main)
             (finish-output)
             #+sbcl (sb-ext:exit :code 0)
             #+ccl (ccl:quit 0)
             #+clisp (ext:quit 0)))
      #+miser
      (apply #'miser-exe:save-executable *output* ':toplevel main
             (and (string= *variant* "stripped") (miser-stripped-options)))
      #+sbcl
      (sb-ext:save-lisp-and-die *output* :executable t :toplevel #'toplevel
                                         :compression (string= *variant* "compressed"))
      #+ccl
      (ccl:save-application *output* :prepend-kernel t :toplevel-function #'toplevel)
      #+clisp
      (ext:saveinitmem *output* :executable t :quiet t :norc t :init-function #'toplevel))))

#+ecl
(defun build-ecl-plain ()
  (let ((object (compile-file *source* :output-file (concatenate 'string *output* ".o")
                                       :system-p t)))
    (unless object
      (error "Failed to compile ~A." *source*))
    (c:build-program *output* :lisp-files (list object)
                              :epilogue-code `(progn (funcall (read-from-string ,*entry*))
                                                     (finish-output)
                                                     (ext:quit 0)))))

(defun load-systems ()
  (load-compiled "deps/asdf/build/asdf.lisp"
                 (compile-file-pathname
                  (merge-pathnames "asdf.lisp" (getenv "BENCH_TOOLS"))))
  (funcall (intern "INITIALIZE-SOURCE-REGISTRY" "ASDF")
           `(:source-registry
             ,@(loop for dep in (words (getenv "BENCH_DEPS"))
                     collect (list ':directory (truename (format nil "deps/~A/" dep))))
             :ignore-inherited-configuration))
  (funcall (intern "INITIALIZE-OUTPUT-TRANSLATIONS" "ASDF")
           `(:output-translations
             (,(namestring (truename "deps/")) ,(getenv "BENCH_CACHE"))
             (,(namestring (make-pathname :name nil :type nil :defaults *load-truename*))
              ,(concatenate 'string (getenv "BENCH_CACHE") "programs/"))
             :ignore-inherited-configuration))
  (let ((setup (getenv "BENCH_SETUP")))
    (when setup
      (load setup))))

(format t "~&BENCH-VERSION ~A~%" (lisp-implementation-version))
(finish-output)

(cond ((null *systems*)
       #+ecl (build-ecl-plain)
       #-ecl (progn (load (compile-file *source* :output-file
                                        (concatenate 'string *output* "-main.fasl")))
                    (save-plain)))
      (t
       (load-systems)
       ;; UIOP's symbols can be read only now.
       (load (merge-pathnames "build-asdf.lisp" *load-truename*))))
