(defpackage #:miser-internal/bootstrap/host
  (:use #:cl)
  (:local-nicknames (#:order #:miser-internal/build-order))
  (:export
   #:*root*
   #:host-package-name
   #:rewrite-defpackage
   #:load-cross-compiler)
  (:documentation
   "The host phase of the build.

LOAD-CROSS-COMPILER loads the cross-compiler into the host Lisp: first
src/layout.lisp and the names of src/kernel/primitives.lisp, which the
bootstrap itself needs, then the MISER-XC package and the cross-compiler's
environment, then every stage that src/build-order.lisp marks :host, and
finally genesis. Files of the stages are read with the host's reader and
evaluated form by form; each defpackage form is first rewritten to use
MISER-XC instead of COMMON-LISP."))

(in-package #:miser-internal/bootstrap/host)

(defvar *root* nil
  "The repository directory of the cross-compiler loaded into the host, or NIL.")

(defparameter *source-root*
  (merge-pathnames "../../" (make-pathname :name nil :type nil :version nil
                                           :defaults *load-truename*))
  "The repository directory that this file was loaded from.")

(defun host-package-name (name)
  "Return the name of the host package that stands for the target package NAME."
  (let ((name (string name)))
    (cond ((member name '("COMMON-LISP" "CL") :test 'string=) "MISER-XC")
          ((member name '("COMMON-LISP-USER" "CL-USER") :test 'string=) "MISER-XC-USER")
          (t name))))

(defun %rewrite-option (option)
  (case (first option)
    ((:use) (cons ':use (mapcar 'host-package-name (rest option))))
    ((:import-from :shadowing-import-from)
     (list* (first option) (host-package-name (second option)) (cddr option)))
    ((:local-nicknames)
     (cons ':local-nicknames (mapcar (lambda (entry)
                                       (list (first entry) (host-package-name (second entry))))
                                     (rest option))))
    (otherwise option)))

(defun rewrite-defpackage (form)
  "Rewrite the defpackage FORM to use MISER-XC in place of COMMON-LISP."
  (list* (first form) (second form) (mapcar '%rewrite-option (cddr form))))

(defun host-load-file (path)
  "Load the file at PATH into the host, form by form, rewriting defpackage forms.
The feature :MISER-XC-HOST is present while it is read, so that #+miser-xc-host
and #-miser-xc-host select the host's or Miser's version of a definition."
  (with-open-file (stream path :external-format ':utf-8)
    (let ((*package* (find-package '#:miser-xc-user))
          (*readtable* (copy-readtable nil))
          (*read-eval* t)
          (*read-base* 10)
          (*read-default-float-format* 'single-float)
          (*features* (cons ':miser-xc-host *features*)))
      (loop
        (let ((form (read stream nil stream)))
          (when (eq form stream)
            (return))
          (eval (cond ((and (consp form) (eq (first form) 'defpackage))
                       (rewrite-defpackage form))
                      (t form))))))))

(defparameter *preloaded* '("layout.lisp" "kernel/primitives.lisp")
  "Stage files that are loaded as ordinary host files before MISER-XC exists.")

(defparameter *genesis-files* '("bootstrap/genesis.lisp" "bootstrap/build.lisp")
  "Host-only files loaded after the cross-compiler.")

(defun %source (root name)
  (merge-pathnames name (merge-pathnames "src/" root)))

(defun %preloaded-p (root file)
  (member (namestring (truename file))
          (mapcar (lambda (name) (namestring (truename (%source root name)))) *preloaded*)
          :test 'string=))

(defun load-cross-compiler (&optional (root *source-root*))
  "Load the cross-compiler from the repository directory ROOT into the host,
unless it is already loaded. Return the root. Style warnings, such as those
about functions defined later in a file, are muffled."
  (unless *root*
    (let ((root (truename root)))
      (handler-bind ((style-warning 'muffle-warning))
        (with-standard-io-syntax
          (with-compilation-unit ()
            (dolist (name *preloaded*)
              (load (%source root name)))
            (load (%source root "bootstrap/miser-xc.lisp"))
            (load (%source root "bootstrap/xc-environment.lisp"))
            (dolist (file (order:build-files root :host t))
              (unless (%preloaded-p root file)
                (host-load-file file)))
            ;; The compiler's IEEE bit readers are now available.
            (host-load-file (%source root "numbers/constants.lisp"))
            (dolist (name *genesis-files*)
              (load (%source root name))))))
      (setf *root* root)))
  *root*)
