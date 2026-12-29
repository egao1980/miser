(defpackage #:miser-internal/tools/build-world
  (:use #:cl)
  (:documentation
   "Build the cold world of Miser with a host Lisp.

Run as: sbcl --script tools/build-world.lisp [--release]
or:     sbcl --script tools/build-world.lisp --implementation-subset NAME-OR-FILE [--strip]
or:     ccl --no-init --batch --load tools/build-world.lisp --eval '(quit)'

It writes build/cold.mir, and the cross-compiled tapes to build/xc/. With
--release, the cold world's last action saves the initialized REPL: running it
on the VM from the repository's directory writes build/miser.mir.
With --implementation-subset it builds separately under build/subsets/ and
runs the VM itself to save the initialized world, unstripped unless --strip
is given. It uses that world to compile matching on-demand thread and, with
CLOS, Gray stream modules.
SAVE-THE-WORLD supplies the restart entry point. The world's version is the
environment variable MISER_VERSION, or dev without it, as the VM's is."))

(in-package #:miser-internal/tools/build-world)

(defparameter *root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :version nil
                                                 :defaults *load-truename*))))

(with-standard-io-syntax
  (load (merge-pathnames "src/build-order.lisp" *root*))
  (load (merge-pathnames "src/bootstrap/host.lisp" *root*)))

(defparameter *presets* '(:complete :microcl))

(defun %recipe (argument)
  "Return the options of a preset or a file containing one data form."
  (let ((preset (find argument *presets* :test 'string-equal)))
    (when preset
      (return-from %recipe (list ':base preset ':name (string-downcase preset)))))
  (unless (probe-file argument)
    (error "Expected complete, microcl or a subset specification, not ~S." argument))
  (with-open-file (in argument :external-format ':utf-8)
    (with-standard-io-syntax
      (let* ((*read-eval* nil)
             (end (gensym))
             (form (read in nil end))
             (length (and (listp form) (list-length form))))
        (unless (and length (evenp length) (eq end (read in nil end)))
          (error "~A must contain a single subset property list." argument))
        (loop :with seen := '()
              :for key :in form :by #'cddr
              :do (unless (member key '(:name :base :enable :disable))
                    (error "Unknown subset option ~S." key))
                  (when (member key seen)
                    (error "Duplicate subset option ~S." key))
                  (push key seen))
        (let ((name (getf form ':name)))
          (unless (and (stringp name) (plusp (length name))
                       (every (lambda (ch) (or (char<= #\a ch #\z) (char<= #\0 ch #\9) (char= ch #\-)))
                              name)
                       (not (member name *presets* :test 'string-equal)))
            (error "Use a non-preset :NAME made of lowercase letters, digits and hyphens.")))
        form))))

(defparameter *arguments*
  #+sbcl (cdr sb-ext:*posix-argv*)
  #+ccl (or (cdr (member "--" ccl:*command-line-argument-list* :test 'equal))
            (member "--release" ccl:*command-line-argument-list* :test 'equal)))

(defvar *subset* nil)
(defvar *strip-p* nil)
(defvar *release-p* nil)
(defvar *relayout-p* nil)

(loop :with arguments := *arguments*
      :for option := (pop arguments)
      :while option
      :do (cond ((equal option "--release") (setq *release-p* t))
                ((equal option "--relayout") (setq *relayout-p* t))
                ((equal option "--implementation-subset")
                 (unless (and arguments (not *subset*))
                   (error "Give --implementation-subset once, followed by a preset or file."))
                 (setq *subset* (%recipe (pop arguments))))
                ((equal option "--strip") (setq *strip-p* t))
                (t (error "Unknown build option ~S." option))))

(when (and *release-p* *subset*)
  (error "Use either --release or --implementation-subset, not both."))
(when (and (or *strip-p* *relayout-p*) (not *subset*))
  (error "~A requires --implementation-subset." (if *strip-p* "--strip" "--relayout")))

(defparameter *name*
  (when *subset*
    (concatenate 'string (getf *subset* ':name) (if *strip-p* ".stripped" ""))))

(defparameter *directory*
  (merge-pathnames (if *name* (format nil "build/subsets/~A/" *name*) "build/") *root*))

(setq miser-internal/build-order:*omitted-features*
      (miser-internal/build-order:subset-omissions
       (getf *subset* ':base ':complete)
       :enable (getf *subset* ':enable) :disable (getf *subset* ':disable)))

(miser-internal/bootstrap/host:load-cross-compiler)

(defparameter *tapes*
  (miser-internal/bootstrap/build:cross-compile :output (merge-pathnames "xc/" *directory*))
  "The tapes of the target files, whose packages exist from now on.")

(let* ((world (if *name* (format nil "build/subsets/~A.mir" *name*) "build/miser.mir"))
       (cold (miser-internal/bootstrap/build:build-world
              :output (merge-pathnames "cold.mir" *directory*)
              :tapes *tapes*
              ;; The saved world keeps the system packages locked, so that
              ;; it does not lock them again each time it starts.
              :operations (when (or *release-p* *subset*)
                            `((:call miser-internal/kernel/system:reinitialize)
                              (:call miser-internal/kernel/packages:lock-system-packages)
                              (:call miser-exe:save-the-world ,world :exit t
                                     ,@(when *strip-p*
                                         '(:keep-documentation nil :keep-source-locations nil
                                           :keep-debug-info nil :keep-exe nil))))))))
  (cond (*subset*
         (require :asdf)
         (let ((vm #+(or win32 windows) "build/miser-vm.exe"
                   #-(or win32 windows) "build/miser-vm"))
           (labels ((run (&rest command)
                      (funcall (find-symbol "RUN-PROGRAM" '#:uiop) command
                               :directory *root* :output t :error-output t))
                    (module (name source)
                      (run vm world "tools/build-module.lisp"
                           (format nil "build/subsets/~A/modules/~A.tape" *name* name)
                           (format nil "src/ext/~A.lisp" name) source)))
             (run vm (namestring cold))
             (when *relayout-p*
               (run "sh" "tools/relayout.sh" world))
             (module "miser-thread" "src/threads/threads.lisp")
             (unless (member ':clos miser-internal/build-order:*omitted-features*)
               (module "miser-gray" "src/gray/streams.lisp"))))
         (format t "~&; wrote ~A (~:[unstripped~;stripped~]~@[; without ~{~(~A~)~^, ~}~])~%"
                 world *strip-p* miser-internal/build-order:*omitted-features*))
        (t (format t "~&; wrote ~A~:[~;; run it to save build/miser.mir~]~%" cold *release-p*))))
