(defpackage #:miser-internal/ext/worlds
  (:use #:cl)
  (:import-from #:miser-internal/kernel/primitives #:%primitive)
  (:import-from #:miser-internal/pathnames/pathnames #:native-namestring)
  (:import-from #:miser-internal/streams/composite #:synonym-stream-p)
  (:import-from #:miser-internal/streams/streams #:flush-standard-streams)
  (:import-from #:miser-internal/streams/fd
                #:file-stream-p #:file-stream-fd #:fd-open-p #:fd-pathname #:fd-input-p
                #:fd-output-p #:fd-finish-output #:fd-file-position #:fd-output-buffered-p
                #:fd-close-action-p #:*stdout* #:*stderr*)
  (:import-from #:miser-internal/kernel/system
                #:*other-threads-hook* #:*pointer-bytes* #:*system-init-functions* #:*system-save-functions*)
  (:import-from #:miser-internal/kernel/hash-tables
                #:call-deferring-finalizers #:run-pending-finalizers)
  (:import-from #:miser-internal/kernel/repl #:%interact)
  (:import-from #:miser-internal/ext/executables #:write-program)
  (:import-from #:miser-internal/ext/stripping
                #:plan-stripping #:plan-keeps-p #:stripping-destroys-p #:check-plan #:strip)
  (:import-from #:miser-ext #:gc)
  (:import-from #:miser-exe
                #:save-the-world #:world-pathname #:world-save-error #:save-executable #:run-world
                #:world-run-error #:*save-hooks*)
  (:import-from #:miser-sys #:*init-hooks* #:*exit-hooks*)
  (:documentation
   "Saving the running world: SAVE-THE-WORLD writes a world file, and
SAVE-EXECUTABLE an executable that holds a VM and the world's image. Either
can strip the world first, at a level from 0 to 4. RUN-WORLD replaces the
running world with another."))

(in-package #:miser-internal/ext/worlds)

(define-condition world-save-error (simple-error) ()
  (:documentation "Signaled by SAVE-THE-WORLD and SAVE-EXECUTABLE when they cannot save a
world, because other threads run or the file cannot be written, or should not,
because stripping removes the compiler that a generic function may need, which
the CONTINUE restart ignores. The program can go on, unless the world was
stripped."))

(define-condition world-run-error (simple-error) ()
  (:documentation "Signaled by RUN-WORLD when it cannot run a world, because other threads
run, or the VM cannot run it: the file is missing, is not a world, or was
built for another VM. The program goes on as it was, unless the error comes
after the exit hooks ran."))

(defun world-pathname (file-path)
  "Return the pathname that SAVE-THE-WORLD saves a world to for FILE-PATH, a
pathname designator: FILE-PATH, with the type mir if it has none."
  (merge-pathnames file-path (make-pathname :type "mir")))

(defun %check-stack-size (control-stack-size)
  "Return CONTROL-STACK-SIZE, which must be NIL or a number of megabytes."
  (let ((limit (if (= *pointer-bytes* 4) 2048 (expt 2 20))))
    (unless (or (null control-stack-size)
                (and (integerp control-stack-size) (< 0 control-stack-size limit)))
      (error 'type-error :datum control-stack-size :expected-type `(or null (integer 1 (,limit))))))
  control-stack-size)

(defun %executable-path ()
  "Return the native namestring of the running VM's file."
  (let ((path (%primitive 'os-executable-path)))
    (unless (stringp path)
      (error "The VM's file cannot be found: ~A" (%primitive 'os-error-message path)))
    path))

(defun %write-program (name toplevel control-stack-size writer runtime strip-symbols)
  "Write a program whose native namestring is NAME: the VM of the executable
whose native namestring is RUNTIME, without its symbol table if STRIP-SYMBOLS
is true, with an image that WRITER writes, whose program calls TOPLEVEL with
CONTROL-STACK-SIZE megabytes of control stack. Return NIL, or why it could
not be written."
  (let ((image (format nil "~A.~D.image" name (%primitive 'os-real-time))))
    (or (funcall writer image toplevel control-stack-size)
        (unwind-protect
             (handler-case (progn (write-program name image runtime
                                                 :strip-symbols strip-symbols)
                                  nil)
               (error (condition) (princ-to-string condition)))
          (%primitive 'os-delete-file image)))))

(defun %call-hooks (hooks)
  (dolist (hook hooks)
    (funcall hook)))

(defun %call-init-hooks (run-hooks)
  "Run *SYSTEM-INIT-FUNCTIONS* and, when RUN-HOOKS is true, *INIT-HOOKS*,
returning the user init hooks that ran."
  (%call-hooks *system-init-functions*)
  (when run-hooks
    (let ((hooks *init-hooks*))
      (%call-hooks hooks)
      hooks)))

(defun %other-threads ()
  "Return the list of other running threads, if threading is loaded, else NIL."
  (and *other-threads-hook* (funcall *other-threads-hook*)))

(defun %check-no-other-threads (condition-type verb name &optional before-error)
  "Signal CONDITION-TYPE if other threads are running, calling BEFORE-ERROR
first if given."
  (let ((others (%other-threads)))
    (when others
      (when before-error
        (funcall before-error))
      (error condition-type
             :format-control "The world ~A cannot be ~A while other threads run: ~S"
             :format-arguments (list name verb others)))))

(defun %write-hooks (label hooks)
  "Write LABEL and the names of HOOKS, or none, to the standard output."
  (write-string label)
  (cond ((null hooks) (write-string "none"))
        (t (prin1 (car hooks))
           (dolist (hook (cdr hooks))
             (write-string ", ")
             (prin1 hook)))))

(defun %save (pathname toplevel plan &key exit run-hooks verbose runtime control-stack-size)
  "Save the world to PATHNAME, an executable with the VM of the executable
whose native namestring is RUNTIME if there is one, else a world file, as
SAVE-THE-WORLD does, stripped as PLAN says."
  (let* ((start (get-internal-real-time))
         (name (native-namestring pathname))
         (save-hooks (and run-hooks *save-hooks*))
         (init-hooks '()))
    (when (and (stripping-destroys-p plan) (not exit))
      (error "The world ~A cannot be stripped without EXIT true, since stripping ~
              leaves the program unable to go on."
             name))
    (%check-no-other-threads 'world-save-error "saved" name)
    (check-plan plan)
    (%call-hooks save-hooks)
    (%call-hooks *system-save-functions*)
    ;; Run pending user finalizers before stripping, then verify no hook or
    ;; finalizer spawned another thread before deferring further finalizers.
    (gc :full t)
    (%check-no-other-threads 'world-save-error "saved" name
                             (lambda () (%call-init-hooks run-hooks)))
    (let ((problem
            (call-deferring-finalizers
             (lambda ()
               (let ((writer (strip plan toplevel)))
                 (finish-output *standard-output*)
                 (finish-output *error-output*)
                 (flush-standard-streams)
                 (cond (runtime (%write-program name toplevel control-stack-size
                                                writer runtime
                                                (not (plan-keeps-p plan ':debug-info))))
                       (t (funcall writer name toplevel control-stack-size))))))))
      (when (or problem (not exit))
        (run-pending-finalizers)
        (setq init-hooks (%call-init-hooks run-hooks)))
      (when problem
        (error 'world-save-error :format-control "The world ~A cannot be saved: ~A"
                                 :format-arguments (list name problem))))
    (let ((truename (truename pathname)))
      (when verbose
        (format t "~&; saved world ~A (~:D bytes) in ~,2F sec; "
                (native-namestring truename) (svref (%primitive 'os-stat name) 1)
                (/ (- (get-internal-real-time) start) (float internal-time-units-per-second)))
        (cond ((not run-hooks) (write-string "ran no hooks"))
              (t (%write-hooks "ran save hooks: " save-hooks)
                 (unless exit
                   (%write-hooks "; init hooks: " init-hooks))))
        (terpri))
      (cond (exit (finish-output *standard-output*)
                  (flush-standard-streams)
                  (%primitive 'exit 0))
            (t truename)))))

(defun save-the-world (file-path &rest options
                       &key (exit nil) (run-hooks t) (verbose nil) (toplevel '%interact) (level 0)
                         control-stack-size
                       &allow-other-keys)
  "Save the objects that the program can reach as a world named by FILE-PATH,
which gets the type mir if it has none (WORLD-PATHNAME). If EXIT is true, then
exit with status 0; otherwise return the world's truename, and the program
goes on. The world starts by setting up the process, which calls *INIT-HOOKS*,
and then calls TOPLEVEL, a function of no arguments, which runs the REPL by
default; it exits when TOPLEVEL returns or EXIT is called. Its main thread
gets a control stack of CONTROL-STACK-SIZE megabytes, or the running VM's
default if that is NIL. Finalizers registered with :DONT-SAVE are not saved.

LEVEL, from 0 to 4, strips the world of what a program may not need first:
level 1 removes docstrings and source locations; level 2 also the compiler,
except for loading tapes, the interactive debugger and MISER-DEBUG facilities,
debug info, and MISER-EXE. An unhandled error still reports a backtrace and exits.
Levels 3 and 4 also remove Miser's
implementation packages, symbols that nothing refers to, packages left with no
symbols of their own, the classes, condition types, and generic functions that
nothing refers to but each other, and the methods and pretty-printer entries
for classes and EQL specializers that nothing else refers to.
Each feature that DEFINE-EXECUTABLE-FEATURE defines has an option, :KEEP-
followed by its name, which keeps the feature if true and removes it if false,
whatever the level: :KEEP-DOCUMENTATION, :KEEP-SOURCE-LOCATIONS, :KEEP-COMPILER,
:KEEP-DEBUGGER, :KEEP-DEBUG-INFO, and :KEEP-EXE. Stripping docstrings, source
locations, or debug info rebuilds the cold section without the omitted fields
from reachable templates, and removing all three omits the cold section
altogether. At level 3, KEEP-PACKAGES, KEEP-SYMBOLS,
KEEP-FUNCTIONS, and KEEP-CLASSES, lists of names or T for all of a kind, keep
packages, and symbols that nothing refers to, and KEEP-ALL-METHODS, if true,
every generic function, method, class, and condition type. DROP-PACKAGES, a
list of package names, each of which may end in * to stand for every name that
starts with the rest, deletes those packages, other than locked ones, KEYWORD,
and COMMON-LISP-USER, and the definitions of their symbols, as libraries that
the program needs only to be built; it needs level 3 or 4. REPORT names a file
to write a summary of what was removed to, with the dropped definitions that
the program still refers to and the number of symbols that each package keeps.
Stripping that removes more than source locations, debug info, and MISER-EXE
leaves the program unable to go on, so it needs EXIT true, and signals an error
otherwise.

If RUN-HOOKS is true, call *SAVE-HOOKS* before stripping and saving, and,
unless EXIT is true, *INIT-HOOKS* after, to redo what they undid; Miser's own
work of saving and starting is done either way. If VERBOSE
is true, report the world's name and size, the time saving took, and the hooks
called.

Signal WORLD-SAVE-ERROR, before calling any hook, if other threads run, or if
stripping removes the compiler and a generic function has a method combination
that may need it to compute an effective method, which the CONTINUE restart
ignores, and, after calling *INIT-HOOKS* if RUN-HOOKS is true, if the file
cannot be written. Either way, the program can go on unless it was stripped."
  (%save (merge-pathnames (world-pathname file-path)) toplevel
         (plan-stripping level options
                         '(:exit :run-hooks :verbose :toplevel :level :control-stack-size))
         :exit exit :run-hooks run-hooks :verbose verbose
         :control-stack-size (%check-stack-size control-stack-size)))

(defun %executable-name (file)
  "Return FILE's pathname, defaulting the type to exe on Windows."
  (let ((pathname (pathname file)))
    (merge-pathnames
     (if (and (member ':windows *features*) (null (pathname-type pathname)))
         (make-pathname :type "exe" :defaults pathname)
         pathname))))

(defun save-executable (file &rest options
                        &key (toplevel '%interact) (level 0) control-stack-size
                        &allow-other-keys)
  "Save the world and a copy of the running VM as the executable FILE, then
exit. On Windows, FILE defaults to type exe.

The executable calls TOPLEVEL with no arguments and exits when it returns.
The default TOPLEVEL processes Miser's usual command line. With a custom
TOPLEVEL, MISER-SYS:PROGRAM-ARGUMENTS returns all command-line arguments.

CONTROL-STACK-SIZE, LEVEL (0 to 4), the :KEEP- options, :DROP-PACKAGES, and
:REPORT have the same meanings as for SAVE-THE-WORLD. Signal WORLD-SAVE-ERROR
as SAVE-THE-WORLD does."
  (%save (%executable-name file) toplevel
         (plan-stripping level options '(:toplevel :level :control-stack-size))
         :exit t :run-hooks t :control-stack-size (%check-stack-size control-stack-size)
         :runtime (%executable-path)))

(defun %resolve-synonym (object)
  "Resolve synonym streams without hanging on a cycle."
  (cond ((not (synonym-stream-p object)) object)
        (t (let ((slow object)
                 (fast object))
             (loop
               (setq fast (symbol-value (synonym-stream-symbol fast)))
               (unless (synonym-stream-p fast)
                 (return fast))
               (setq fast (symbol-value (synonym-stream-symbol fast)))
               (unless (synonym-stream-p fast)
                 (return fast))
               (setq slow (symbol-value (synonym-stream-symbol slow)))
               (when (eq slow fast)
                 (return object)))))))

(defun run-world (file &key arguments control-stack-size)
  "Replace the running world with the world in FILE and run its program.
FILE is a pathname designator or an open, readable file stream such as
MISER-SYS:OPEN-TEMPORARY-FILE returns. A pathname gets the type mir if it
has none and no file has its name. A stream must be seekable and not use a
standard descriptor. Flush its output and use the file from the beginning,
regardless of position. The VM takes ownership only on success.

The program's command-line arguments are the strings ARGUMENTS. Its main
thread gets a control stack of CONTROL-STACK-SIZE megabytes, or the size that
the world records if that is NIL. Never return. Signal WORLD-RUN-ERROR, with
the program as it was, if other threads run, if a foreign function that
called Lisp has not returned, or if the VM cannot run the world: if it is not
a world, is damaged, or was built for another VM. Otherwise call
*EXIT-HOOKS* and flush the standard streams first, as exiting does."
  (let* ((resolved (%resolve-synonym file))
         (open-file (and (file-stream-p resolved) (fd-open-p resolved) resolved))
         (stream (and open-file (fd-input-p open-file) open-file))
         (name (cond ((synonym-stream-p resolved) "<cyclic synonym stream>")
                     ((and open-file (null (fd-pathname open-file))) "<file stream>")
                     (open-file (native-namestring (fd-pathname open-file)))
                     (t (native-namestring (merge-pathnames resolved)))))
         (arguments (coerce arguments 'simple-vector)))
    (%check-stack-size control-stack-size)
    (unless (every 'stringp arguments)
      (error 'type-error :datum arguments :expected-type '(vector string)))
    (%check-no-other-threads 'world-run-error "run" name)
    (when (synonym-stream-p resolved)
      (error 'world-run-error
             :format-control "The world ~A cannot be resolved."
             :format-arguments (list name)))
    (when open-file
      (when (fd-close-action-p open-file)
        (error 'world-run-error
               :format-control "The world ~A must be closed before running ~
                                to finish replacing its file."
               :format-arguments (list name)))
      (unless stream
        (error 'world-run-error
               :format-control "The world ~A needs a readable file stream."
               :format-arguments (list name))))
    (flet ((try (start)
             ;; A hook may have written to the file or closed it.
             (let ((fd (and stream (file-stream-fd stream))))
               (when stream
                 (unless (and fd (> fd 2) (fd-file-position stream nil nil))
                   (error 'world-run-error
                          :format-control "The world ~A needs an open, seekable file ~
                                           other than a standard stream."
                          :format-arguments (list name)))
                 (when (fd-output-p stream)
                   (fd-finish-output stream)))
               (let ((problem (%primitive 'run-world name fd arguments control-stack-size start)))
                 (when problem
                   (error 'world-run-error :format-control "The world ~A cannot be run: ~A"
                                           :format-arguments (list name problem)))))))
      ;; When no exit hooks are installed and the standard streams are idle
      ;; file streams, validate and commit in a single VM call.
      (when (null *exit-hooks*)
        (let ((std-out (%resolve-synonym *standard-output*))
              (std-err (%resolve-synonym *error-output*)))
          (when (and (file-stream-p std-out)
                     (file-stream-p std-err)
                     (not (or (fd-output-buffered-p std-out)
                              (fd-output-buffered-p std-err)
                              (fd-output-buffered-p *stdout*)
                              (fd-output-buffered-p *stderr*))))
            (try t))))
      (try nil)
      (%call-hooks *exit-hooks*)
      (let ((out (%resolve-synonym *standard-output*))
            (err (%resolve-synonym *error-output*)))
        (unless (synonym-stream-p out)
          (finish-output out))
        (unless (synonym-stream-p err)
          (finish-output err)))
      (flush-standard-streams)
      ;; Release the threads that the hooks ran and that have ended.
      (%other-threads)
      (try t))))