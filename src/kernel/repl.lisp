(defpackage #:miser-internal/kernel/repl
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/streams/streams #:flush-standard-streams)
  (:import-from #:miser-internal/pathnames/pathnames #:parse-native-namestring)
  (:import-from #:miser-internal/kernel/hash-tables #:run-pending-finalizers #:call-saving)
  (:import-from #:miser-internal/kernel/packages
                #:lock-system-packages #:call-with-packed-package-tables)
  (:import-from #:miser-internal/kernel/system
                #:reinitialize #:with-exit-catch #:*serving* #:*platform-features*
                #:*program-arguments*)
  (:import-from #:miser-ext #:gc #:disable-debugger #:enable-debugger #:*invoke-debugger-hook*)
  (:import-from #:miser-exe #:run-world)
  (:import-from #:miser-internal/kernel/strings #:ensure-simple-string)
  (:import-from #:miser-internal/conditions/debugger #:*abandon-callback*)
  (:import-from #:miser-sys #:exit #:*command-line* #:getenv #:*exit-hooks*)
  (:export
   #:toplevel
   #:%interact
   #:program-entry
   #:write-world-image)
  (:documentation
   "The read-eval-print loop (section 25.1.1 of the standard), and the program
of the default world.

REPL reads forms with READ, evaluates them with EVAL, and prints their values,
keeping the history in *, **, ***, +, ++, +++, /, //, ///, and -. Its ABORT
restart returns to the loop from the debugger. TOPLEVEL runs %INTERACT on the
standard streams, and WRITE-WORLD-IMAGE, which MISER-EXE:SAVE-THE-WORLD
calls, writes an image whose program starts with it, or with another
function. Either way, the program starts with the system packages locked.

%INTERACT processes the command line, miser [OPTION...] [FILE [ARGUMENT...]].
FILE is a world, recognized by its first bytes, which runs in place of this
one with the ARGUMENTs, or else a tape or a source file, which is loaded,
skipping a first line that starts with #!; then Miser exits. The options,
before FILE, are -e or --eval FORM, -l or --load FILE, -i or --interactive,
-h or --help, --version, and --, which ends them. -e and -l run in order,
before FILE. Without FILE, -e, or -l, or with -i, the session is
interactive: the file that the environment variable MISER_PRELOAD names is
loaded first, the debugger is on, and the REPL runs last. Otherwise an
unhandled error prints a backtrace and exits with status 1.
MISER-SYS:PROGRAM-ARGUMENTS returns the ARGUMENTs, and *COMMAND-LINE* the
whole command line."))

(in-package #:miser-internal/kernel/repl)

(defvar * nil "The first value of the last form the REPL evaluated.")
(defvar ** nil "The previous value of *.")
(defvar *** nil "The previous value of **.")
(defvar + nil "The last form the REPL evaluated.")
(defvar ++ nil "The previous value of +.")
(defvar +++ nil "The previous value of ++.")
(defvar / nil "The values of the last form the REPL evaluated.")
(defvar // nil "The previous value of /.")
(defvar /// nil "The previous value of //.")
(defvar - nil "The form the REPL is evaluating.")

(defun %package-prompt ()
  "Return the shortest name of *PACKAGE*."
  (let ((name (package-name *package*)))
    (dolist (nickname (package-nicknames *package*) name)
      (when (< (%header-info nickname) (%header-info name))
        (setq name nickname)))))

(defun %eval-and-print (form output print)
  (setq - form)
  (let ((values (multiple-value-list (eval form))))
    (setq +++ ++ ++ + + form
          /// // // / / values
          *** ** ** * * (car values))
    (when print
      (dolist (value values)
        (fresh-line output)
        (prin1 value output))
      (fresh-line output))))

(defconstant +idle-allocation+ 32768
  "The bytes allocated since the last collection above which the REPL
collects before it waits for input.")

(defun %idle (input)
  "Collect the garbage of the forms evaluated so far, if they allocated more
than +IDLE-ALLOCATION+ bytes, unless INPUT already has more to read, since the
REPL is about to wait for it."
  (unless (or (listen input)
              (< (svref (%primitive 'heap-statistics) 0) +idle-allocation+))
    (gc)))

(defun %finish-line (input)
  "Discard the blanks that follow a form on INPUT through the end of its line, so
that what reads next, such as the debugger, starts on the next line, and
LISTEN tells whether more forms are waiting."
  (loop
    (let ((char (and (listen input) (peek-char nil input nil nil))))
      (cond ((member char '(#\Space #\Tab #\Return)) (read-char input))
            ((eql char #\Newline) (read-char input) (return))
            (t (return))))))

(defun repl (&key (input *standard-input*) (output *standard-output*) (prompt t) (print t))
  "Read forms from INPUT, evaluate them, and print their values on OUTPUT if
PRINT, until the end of INPUT. Show a prompt before each form if PROMPT. Before
waiting for a form, collect garbage, so that the garbage of the last form is
not resident while the REPL waits."
  (let ((end (list 'end)))
    (loop
      (with-simple-restart (abort "Return to the REPL.")
        (run-pending-finalizers)
        (when prompt
          (fresh-line output)
          (format output "~A> " (%package-prompt))
          (force-output output))
        (%idle input)
        (let ((form (read input nil end)))
          (when (eq form end)
            (fresh-line output)
            (return))
          (%finish-line input)
          (%eval-and-print form output print))))
    nil))

(defvar *running* nil
  "True within %RUN, which sets up the process only once.")

(defun %run (function)
  "Set up the process, which the first time locks the system packages, so that
every program starts with them locked, call FUNCTION, and exit when it
returns, with status 0, or when EXIT is called. FUNCTION runs with an EXIT
restart, the outermost, which exits too, so that the debugger offers a way to
leave the program. Within another %RUN, just call FUNCTION."
  (cond (*running* (funcall function))
        (t (let ((*running* t))
             (setq *serving* nil)
             (reinitialize)
             (lock-system-packages)
             (let ((code (with-exit-catch
                           (restart-case (funcall function)
                             (exit ()
                               :report "Exit the program."
                               (exit)))
                           0)))
               (dolist (hook *exit-hooks*)
                 (funcall hook))
               (finish-output *standard-output*)
               (finish-output *error-output*)
               (flush-standard-streams)
               (%primitive 'exit code))))))

(defun %named-function (name)
  "Return the symbol that the string NAME names, as PACKAGE:SYMBOL, or
PACKAGE::SYMBOL if it is not external, in either case, if it names a function."
  (let* ((colon (position #\: name))
         (start (and colon (+ colon 1)))
         (internal (and start (< start (length name)) (char= (char name start) #\:)))
         (package (and colon (find-package (string-upcase (subseq name 0 colon))))))
    (multiple-value-bind (symbol status)
        (and package
             (find-symbol (string-upcase (subseq name (if internal (+ start 1) start))) package))
      (cond ((and (if internal status (eq status ':external)) (fboundp symbol)) symbol)
            (t (error "~S names no function in this world." name))))))

(defun %serve (name &optional argument)
  "Answer a call from a VM that keeps the world loaded between calls, as in a web
worker. With NAME NIL, which comes first, set up the process as %RUN does, and
return an empty string. Else call the function that the string NAME names with
the string ARGUMENT, and return the string it returns. If an error is not
handled or EXIT is called, return a cons of the exit status and a string that
describes the error, or NIL. Either way the call is unwound and its output
written, and the world can answer more calls. The debugger is off, since nobody
can answer it."
  (unless *invoke-debugger-hook*
    (disable-debugger))
  (let* ((message nil)
         (answer
           (with-exit-catch
             (let* ((*running* t)
                    (*abandon-callback* (lambda () (exit :code 1)))
                    (report *invoke-debugger-hook*)
                    (*invoke-debugger-hook*
                      (lambda (condition hook)
                        (setq message (format nil "~S" (type-of condition)))
                        (ignore-errors (setq message (format nil "~A: ~A" message condition)))
                        (funcall report condition hook))))
               (restart-case
                   (cond ((null name)
                          (setq *serving* t)
                          (reinitialize)
                          (lock-system-packages)
                          "")
                         (t
                          (let ((answer (funcall (%named-function name) argument)))
                            (unless (stringp answer)
                              (error "~A returned ~S, which is not a string." name answer))
                            (ensure-simple-string answer))))
                 (exit ()
                   :report "End the call."
                   (exit)))))))
    (finish-output *standard-output*)
    (finish-output *error-output*)
    (flush-standard-streams)
    (cond ((stringp answer) answer)
          (t (cons answer message)))))

(defun %startup-error (control &rest arguments)
  "Report a mistake on the command line, and exit with status 1."
  (fresh-line *error-output*)
  (write-string "miser: " *error-output*)
  (apply 'format *error-output* control arguments)
  (terpri *error-output*)
  (exit :code 1))

(defparameter *usage*
  "Usage: miser [OPTION...] [FILE [ARGUMENT...]]
Run FILE, a Lisp source file, a tape, or a world, with the ARGUMENTs, and exit.
Without FILE, run the options and exit, or with no options, run the REPL.

  -e, --eval FORM      Evaluate FORM.
  -l, --load FILE      Load FILE, a source file or a tape.
  -i, --interactive    Run the REPL after the options and FILE.
  -h, --help           Print this help and exit.
      --version        Print the version and exit.
      --               End the options.

-e and -l run in order, before FILE. Before them, a session that runs the
REPL loads the file that the environment variable MISER_PRELOAD names.
"
  "What miser --help prints.")

(defun %parse-command-line (arguments)
  "Return the actions of the options at the start of the strings ARGUMENTS, in
order, as (:eval . string) and (:load . string); whether -i was given; and the
rest of ARGUMENTS, which start with FILE if there is one. For -h or --version,
print usage or the version and exit; for an unknown option or a missing
argument, report it and exit with status 1."
  (let ((actions '())
        (interactive nil))
    (flet ((value (option)
             (when (null arguments)
               (%startup-error "~A needs an argument; see miser --help." option))
             (pop arguments))
           (is (option &rest names)
             (member option names :test 'string=)))
      (loop
        (let ((option (car arguments)))
          (when (or (null arguments) (= (length option) 0) (char/= (char option 0) #\-))
            (return))
          (pop arguments)
          (cond ((is option "--") (return))
                ((is option "-e" "--eval") (push (cons ':eval (value option)) actions))
                ((is option "-l" "--load") (push (cons ':load (value option)) actions))
                ((is option "-i" "--interactive") (setq interactive t))
                ((is option "-h" "--help")
                 (write-string *usage*)
                 (exit))
                ((is option "--version")
                 (format t "miser ~A~%" (lisp-implementation-version))
                 (exit))
                (t (%startup-error "Unknown option ~A; see miser --help." option))))))
    (values (nreverse actions) interactive arguments)))

(defun %eval-string (string)
  "Read the forms of STRING and evaluate them in turn."
  (let ((stream (make-string-input-stream string))
        (end (list 'end)))
    (loop
      (let ((form (read stream nil end)))
        (when (eq form end)
          (return))
        (eval form)))))

(defun %file-start (pathname)
  "Return the first bytes of the file PATHNAME, at most 8, as a string of the
characters with those codes."
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (let ((bytes '()))
      (dotimes (i 8)
        (let ((byte (read-byte stream nil nil)))
          (unless byte
            (return))
          (push (code-char byte) bytes)))
      (coerce (nreverse bytes) 'string))))

(defun %world-start-p (start)
  "True if the string START holds the bytes that start every world's file: the
image magic, read as a little-endian word."
  (let ((magic #.(miser-internal/layout:constant-value 'miser-internal/layout::image-magic)))
    (and (= (length start) 8)
         (dotimes (i 8 t)
           (unless (= (char-code (char start i)) (ldb (byte 8 (* 8 i)) magic))
             (return nil))))))

(defun %run-file (name arguments)
  "Run the file whose native namestring is NAME: a world, which replaces this
one with the strings ARGUMENTS as its program's, or else a tape or a source
file, which is loaded, skipping a first line that starts with #!."
  (let ((pathname (parse-native-namestring name)))
    (unless (probe-file pathname)
      (%startup-error "~A does not exist." name))
    (let ((start (%file-start pathname)))
      (cond ((%world-start-p start) (run-world pathname :arguments arguments))
            ((and (>= (length start) 2) (string= start "#!" :end1 2))
             (with-open-file (stream pathname)
               (read-line stream)
               (load stream :verbose nil :print nil)))
            (t (load pathname :verbose nil :print nil))))))

(defun %preload ()
  "Load the file that the environment variable MISER_PRELOAD names, if it is set
and not empty, saying so; warn instead if there is no such file."
  (let ((name (getenv "MISER_PRELOAD")))
    (when (and name (> (length name) 0))
      (let ((pathname (parse-native-namestring name)))
        (cond ((probe-file pathname)
               (format *error-output* "~&; preloading ~A (MISER_PRELOAD)~%" name)
               (finish-output *error-output*)
               (load pathname))
              (t (warn "MISER_PRELOAD names ~A, which does not exist." name)))))))

(defun %interact ()
  "Process the command line as the package's documentation describes, and run
the REPL if the session is interactive."
  (multiple-value-bind (actions forced arguments) (%parse-command-line *program-arguments*)
    (let ((file (car arguments))
          (interactive (or forced (and (null arguments) (null actions)))))
      (setq *program-arguments* (cdr arguments))
      (cond (interactive (enable-debugger))
            (t (disable-debugger)))
      (flet ((run ()
               (when interactive
                 (%preload))
               (dolist (action actions)
                 (cond ((eq (car action) ':eval) (%eval-string (cdr action)))
                       (t (load (parse-native-namestring (cdr action))))))
               (when file
                 (%run-file file (cdr arguments)))))
        (cond (interactive
               (with-simple-restart (abort "Skip the rest of the command line, and run the REPL.")
                 (run))
               (repl :prompt (interactive-stream-p *standard-input*)))
              (t (run)))))))

(defun toplevel ()
  "Set up the process, lock the system packages, and process the command line
with %INTERACT, which runs the REPL on the standard streams if the session is
interactive, prompting if standard input is a terminal. Exit when that
returns, or when EXIT is called."
  (%run '%interact))

(defconstant +image-omit-cold+ #.(miser-internal/layout:constant-value 'miser-internal/layout::image-omit-cold)
  "The IMAGE- flag that leaves the cold section out of an image.")

(defconstant +image-omit-docstrings+
  #.(miser-internal/layout:constant-value 'miser-internal/layout::image-omit-docstrings)
  "The IMAGE- flag that omits docstrings from template debug info and rebuilds the cold section.")

(defconstant +image-omit-sources+
  #.(miser-internal/layout:constant-value 'miser-internal/layout::image-omit-sources)
  "The IMAGE- flag that omits source locations from template debug info and rebuilds the cold section.")

(defconstant +image-omit-lambda-lists+
  #.(miser-internal/layout:constant-value 'miser-internal/layout::image-omit-lambda-lists)
  "The IMAGE- flag that omits lambda lists from template debug info and rebuilds the cold section.")

(defun %save-image (name entry markers control-stack-size)
  "Write the image without the arguments, directory or features of this process.
The image writer saves global symbol values, not dynamic bindings. REINITIALIZE
sets these values in the new process."
  (flet ((global (symbol) (%object-ref symbol ':symbol ':value))
         (put (symbol value) (%object-set symbol ':symbol ':value value)))
    (let* ((symbols '(*command-line* *program-arguments* *default-pathname-defaults* *features*
                      *platform-features*))
           (saved (mapcar #'global symbols))
           (platform (global '*platform-features*))
           (features (remove-if (lambda (feature) (member feature platform)) (global '*features*)))
           (no-doc (member ':miser-no-documentation markers))
           (no-src (member ':miser-no-source-locations markers))
           (no-dbg (member ':miser-no-debug-info markers))
           (flags (cond ((and no-doc no-src no-dbg) +image-omit-cold+)
                        (t (logior (if no-doc +image-omit-docstrings+ 0)
                                   (if no-src +image-omit-sources+ 0)
                                   (if no-dbg +image-omit-lambda-lists+ 0))))))
      (dolist (marker markers)
        (pushnew marker features))
      (when (member ':miser-no-compiler features)
        (setq features (remove ':ansi-cl features)))
      (unwind-protect
           (progn
             (put '*command-line* nil)
             (put '*program-arguments* nil)
             (put '*default-pathname-defaults* (parse-native-namestring ""))
             (put '*features* features)
             (put '*platform-features* nil)
             (call-with-packed-package-tables
              (lambda () (%primitive 'write-image name entry flags control-stack-size))))
        (mapc #'put symbols saved)))))

(defun program-entry (toplevel)
  "Return the initial function of a world. With no arguments, its program sets up
the process and calls TOPLEVEL, a function designator, and exits when it
returns. A VM that keeps the world loaded calls it with those of %SERVE."
  (lambda (&rest call)
    (cond (call (apply '%serve call))
          (t (%run toplevel)))))

(defun write-world-image (name toplevel markers &optional control-stack-size)
  "Write an image to the file whose native namestring is NAME, whose program
sets up the process and calls TOPLEVEL, a function designator, and exits when
it returns, with a control stack of CONTROL-STACK-SIZE megabytes, or the VM's
default if it is NIL. MARKERS names stripped facilities to record in
*FEATURES*; :MISER-NO-DOCUMENTATION, :MISER-NO-SOURCE-LOCATIONS, and
:MISER-NO-DEBUG-INFO scrub their fields when rebuilding the cold section, and
all three together omit the cold section. Return NIL, or a string that says why
the image could not be written. Saving changes nothing in the heap, so the
program can go on."
  (let ((code (call-saving
               (lambda ()
                 (%save-image name (program-entry toplevel) markers (or control-stack-size 0))))))
    (and (not (eql code 0)) (%primitive 'os-error-message code))))