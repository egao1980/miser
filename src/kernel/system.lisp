(defpackage #:miser-internal/kernel/system
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/streams/streams #:reset-standard-streams #:flush-standard-streams)
  (:import-from #:miser-internal/streams/fd #:file-stream-p #:file-stream-fd)
  (:import-from #:miser-internal/kernel/hash-tables #:refresh-relocation-epoch)
  (:import-from #:miser-sys #:parse-native-namestring #:native-namestring)
  (:import-from #:miser-ext #:simple-file-error)
  (:import-from #:miser-internal/kernel/strings #:ensure-simple-string)
  (:import-from #:miser-internal/kernel/lists #:list-remove-if)
  (:import-from #:miser-internal/kernel/widetags #:+widetag-u8-vector+)
  (:import-from #:miser-exe #:*save-hooks*)
  (:import-from #:miser-sys #:*command-line* #:program-arguments #:getenv #:environment
                #:get-time-of-day #:getpid #:os-random-bytes #:fill-random-bytes
                #:make-fd-stream #:fd-stream-fd
                #:executable-pathname #:current-directory #:exit #:*init-hooks* #:*exit-hooks*)
  (:export
   #:*platform-features*
   #:*pointer-bytes*
   #:*program-arguments*
   #:*other-threads-hook*
   #:*system-init-functions*
   #:*system-save-functions*
   #:reinitialize
   #:with-exit-catch
   #:*serving*)
  (:documentation
   "The environment (chapter 25 of the standard) on the system interface: time
and SLEEP, the identification of the machine and the software, the process's
arguments and environment variables, the process's id, file, and current directory, and EXIT.

REINITIALIZE sets the state that depends on the platform and the process,
which is decided when Miser starts, never when its world is built: the
operating system and architecture in *FEATURES*, *DEFAULT-PATHNAME-DEFAULTS*,
*COMMAND-LINE*, the program's arguments, and the standard streams. It runs when this file is loaded at
cold init and when TOPLEVEL starts. It then calls Miser's own
*SYSTEM-INIT-FUNCTIONS*, and last the program's *INIT-HOOKS*, which the
program may change freely; SAVE-THE-WORLD calls *SYSTEM-SAVE-FUNCTIONS* after
the program's *SAVE-HOOKS*.

Local time is the system's, which it reports for each universal time."))

(in-package #:miser-internal/kernel/system)

;;;; Time

(defconstant internal-time-units-per-second 1000000
  "The number of internal time units in a second.")

(defun get-universal-time ()
  "Return the current time as a universal time: seconds since 1900 began, GMT."
  (%primitive 'os-universal-time))

(defun get-time-of-day ()
  "Return the current Unix time as two values: whole seconds since 1970 began,
GMT, and remaining microseconds (0 to 999999)."
  (floor (%primitive 'os-unix-time-microseconds) 1000000))

(defun get-internal-real-time ()
  "Return the real time in internal time units, from an arbitrary start."
  (%primitive 'os-real-time))

(defun get-internal-run-time ()
  "Return the processor time the process has used, in internal time units."
  (%primitive 'os-run-time))

(defun sleep (seconds)
  "Wait for SECONDS, a nonnegative real, and return NIL."
  (unless (and (realp seconds) (>= seconds 0))
    (error 'type-error :datum seconds :expected-type '(real 0)))
  (let ((deadline (+ (get-internal-real-time)
                     (values (round (* seconds internal-time-units-per-second))))))
    ;; An interrupt can end OS-SLEEP early; once it is handled, sleep again.
    (loop
      (let ((remaining (- deadline (get-internal-real-time))))
        (when (<= remaining 0)
          (return nil))
        (%primitive 'os-sleep (min remaining 3600000000))))))

(defun %standard-offset (universal-time offset)
  "Return how many seconds local standard time is behind universal time at
UNIVERSAL-TIME, when local daylight saving time, OFFSET seconds behind, is in
effect then."
  ;; Standard time is in effect half a year before or after, as a rule; if
  ;; not, daylight saving time is taken to be one hour ahead of it.
  (dolist (delta '(-15778800 15778800) (+ offset 3600))
    (let ((zone (%primitive 'os-local-time-zone (+ universal-time delta))))
      (when (and (simple-vector-p zone) (not (svref zone 1)))
        (return (svref zone 0))))))

(defun %local-zone (universal-time)
  "Return the local time zone at UNIVERSAL-TIME, in hours west of Greenwich not
counting daylight saving time, whether daylight saving time was in effect,
and how many seconds local time was behind universal time; or 0, NIL, and 0
if the system does not know."
  (let ((zone (%primitive 'os-local-time-zone universal-time)))
    (cond ((not (simple-vector-p zone)) (values 0 nil 0))
          ((svref zone 1)
           (values (/ (%standard-offset universal-time (svref zone 0)) 3600) t (svref zone 0)))
          (t (values (/ (svref zone 0) 3600) nil (svref zone 0))))))

;;; Dates are counted in days from 1 January 1900, a Monday. These convert
;;; between such a day and a date of the proleptic Gregorian calendar by
;;; counting years from 1 March, so that a leap day ends its year, in eras of
;;; 400 years, each of which has 146097 days. Day 0 is day 693901 counted
;;; from 1 March of the year 0.

(defun %date (day)
  "Return the year, month, and date of DAY."
  (let* ((day (+ day 693901))
         (era (floor day 146097))
         (day-of-era (- day (* era 146097)))
         (year-of-era (floor (- (+ day-of-era (floor day-of-era 36524))
                                (floor day-of-era 1460)
                                (floor day-of-era 146096))
                             365))
         (day-of-year (- day-of-era
                         (- (+ (* 365 year-of-era) (floor year-of-era 4))
                            (floor year-of-era 100))))
         (month-from-march (floor (+ (* 5 day-of-year) 2) 153))
         (date (+ (- day-of-year (floor (+ (* 153 month-from-march) 2) 5)) 1))
         (month (cond ((< month-from-march 10) (+ month-from-march 3))
                      (t (- month-from-march 9)))))
    (values (+ year-of-era (* era 400) (cond ((<= month 2) 1) (t 0)))
            month
            date)))

(defun %day (year month date)
  "Return the day of the YEAR, MONTH, and DATE."
  (let* ((year (cond ((<= month 2) (- year 1)) (t year)))
         (era (floor year 400))
         (year-of-era (- year (* era 400)))
         (day-of-year (+ (floor (+ (* 153 (cond ((> month 2) (- month 3)) (t (+ month 9)))) 2) 5)
                         (- date 1))))
    (- (+ (* era 146097) (* 365 year-of-era) (floor year-of-era 4) day-of-year)
       (floor year-of-era 100)
       693901)))

(defun decode-universal-time (universal-time &optional time-zone)
  "Return the second, minute, hour, date, month, year, day of the week (0 is
Monday), whether daylight saving time is in effect, and the time zone of
UNIVERSAL-TIME in TIME-ZONE, in hours west of Greenwich, or in local time."
  (multiple-value-bind (zone daylight offset)
      (cond (time-zone (values time-zone nil (* time-zone 3600)))
            (t (%local-zone universal-time)))
    (multiple-value-bind (day seconds) (floor (- universal-time offset) 86400)
      (multiple-value-bind (year month date) (%date day)
        (values (mod seconds 60) (mod (floor seconds 60) 60) (floor seconds 3600)
                date month year (mod day 7) daylight zone)))))

(defun get-decoded-time ()
  "Return the current time as DECODE-UNIVERSAL-TIME does."
  (decode-universal-time (get-universal-time)))

(defun %full-year (year)
  "Return YEAR, or if it is below 100, the year within 50 years of the current
one that it abbreviates."
  (cond ((>= year 100) year)
        (t (let* ((current (nth-value 5 (decode-universal-time (get-universal-time))))
                  (year (+ year (* 100 (floor current 100)))))
             (cond ((> (- year current) 49) (- year 100))
                   ((<= (- year current) -50) (+ year 100))
                   (t year))))))

(defun encode-universal-time (second minute hour date month year &optional time-zone)
  "Return the universal time of the SECOND, MINUTE, HOUR, DATE, MONTH, and YEAR
in TIME-ZONE, in hours west of Greenwich, or in local time."
  (let ((local (+ second (* 60 minute) (* 3600 hour)
                  (* 86400 (%day (%full-year year) month date)))))
    (cond (time-zone (+ local (* time-zone 3600)))
          (t ;; Find the zone in effect at the result: first guess it from the
             ;; local time as if it were universal, then correct it once.
             (let ((guess local))
               (dotimes (i 2 guess)
                 (setq guess (+ local (nth-value 2 (%local-zone guess))))))))))

;;;; The machine and the software

(defun %machine-info (index)
  "Return the system's name (0), the architecture (1), or the host name (2)."
  (svref (%primitive 'os-machine-info) index))

(defun machine-type ()
  "Return the architecture of the machine, such as \"X86-64\"."
  (string-upcase (%machine-info 1)))

(defun machine-version ()
  "Return the version of the machine, which is not known: NIL."
  nil)

(defun machine-instance ()
  "Return the name of the machine."
  (%machine-info 2))

(defun software-type ()
  "Return the name of the operating system, such as \"Linux\"."
  (string-capitalize (%machine-info 0)))

(defun software-version ()
  "Return the version of the operating system, which is not known: NIL."
  nil)

(defun lisp-implementation-type ()
  "Return \"Miser\"."
  "Miser")

(defun lisp-implementation-version ()
  "Return the version of Miser, which the build was given, such as \"0.1.0\",
or \"dev\" for a development build."
  #.miser-internal/build-order:*version*)

(defun short-site-name ()
  "Return the short name of the site, which is not known: NIL."
  nil)

(defun long-site-name ()
  "Return the long name of the site, which is not known: NIL."
  nil)

;;;; The process

(defvar *command-line* '()
  "The command line of the process, a list of strings that starts with the
program's name.")

(defvar *program-arguments* '()
  "The strings that PROGRAM-ARGUMENTS returns. REINITIALIZE sets them to the
arguments that the VM leaves to the world, and the default world's toplevel
to those after its own options and FILE.")

(defun program-arguments ()
  "Return the program's command-line arguments, a list of strings. A world or
executable with its own toplevel gets all the arguments that follow the VM's
options and the world's name, if any; the miser executable's program gets
those after FILE, or after the options if there is no FILE."
  *program-arguments*)

(defun getenv (name)
  "Return the value of the environment variable NAME, or NIL."
  (%primitive 'os-getenv (ensure-simple-string name)))

(defun (setf getenv) (value name)
  "Set the environment variable NAME to the string VALUE, or remove it if VALUE
is NIL, and return VALUE. Programs that the process starts afterward inherit
the change. A NAME that is empty or holds = cannot be set."
  (let ((code (%primitive 'os-setenv (ensure-simple-string name)
                          (and value (ensure-simple-string value)))))
    (when (< code 0)
      (error "Can't set the environment variable ~S: ~A" name
             (%primitive 'os-error-message code))))
  value)

(defun getpid ()
  "Return the id of the process."
  (%primitive 'os-process-id))

(defun fill-random-bytes (vector &key (start 0) end)
  "Fill elements START to END of VECTOR, a (SIMPLE-ARRAY (UNSIGNED-BYTE 8) (*)),
with cryptographically strong random bytes from the operating system, and return
VECTOR."
  (unless (= (%type-code vector) +widetag-u8-vector+)
    (error 'type-error :datum vector :expected-type '(simple-array (unsigned-byte 8) (*))))
  (let* ((length (%header-info vector))
         (end (or end length)))
    (unless (and (integerp start) (<= 0 start length))
      (error 'type-error :datum start :expected-type `(integer 0 ,length)))
    (unless (and (integerp end) (<= start end length))
      (error 'type-error :datum end :expected-type `(integer ,start ,length)))
    (let ((code (%primitive 'os-random-bytes vector start end)))
      (when (< code 0)
        (error "Can't read random bytes from the operating system: ~A"
               (%primitive 'os-error-message code)))))
  vector)

(defun os-random-bytes (count)
  "Return a new (SIMPLE-ARRAY (UNSIGNED-BYTE 8) (COUNT)) filled with
cryptographically strong random bytes from the operating system."
  (unless (and (integerp count) (<= 0 count) (< count array-dimension-limit))
    (error 'type-error :datum count :expected-type `(integer 0 (,array-dimension-limit))))
  (fill-random-bytes (%allocate-vector ':u8-vector count)))

(defun environment ()
  "Return the process environment as a list of \"NAME=VALUE\" strings."
  (let ((entries (%primitive 'os-environ)))
    (when (integerp entries)
      (error "Can't read the process environment: ~A" (%primitive 'os-error-message entries)))
    (%vector-list entries)))

(defun fd-stream-fd (stream)
  "Return the underlying OS descriptor of file STREAM, or NIL if it is closed.
Signal TYPE-ERROR if STREAM is not a file stream."
  (unless (file-stream-p stream)
    (error 'type-error :datum stream :expected-type 'file-stream))
  (file-stream-fd stream))

(defun make-fd-stream (fd &key (direction ':input direction-p) input output
                            (element-type 'character) pathname (buffering ':full)
                            (external-format ':default) (auto-close t) duplex)
  "Return a file stream over the descriptor FD. DIRECTION may be :INPUT, :OUTPUT,
or :IO, or omitted in favor of INPUT and OUTPUT booleans. When AUTO-CLOSE is
false, CLOSE does not close FD."
  (unless (and (integerp fd) (>= fd 0))
    (error 'type-error :datum fd :expected-type '(integer 0)))
  (let ((effective-direction
          (cond (direction-p direction)
                ((and input output) ':io)
                (output ':output)
                (t ':input))))
    (miser-internal/streams/fd:make-fd-stream
     fd :direction effective-direction :element-type element-type :pathname pathname
        :buffering buffering :external-format external-format :close-fd auto-close
        :duplex duplex)))

(defun executable-pathname ()
  "Return the pathname of the file the process runs: the miser executable, the
bare VM, or a saved executable. Return NIL if the system does not say."
  (let ((name (%primitive 'os-executable-path)))
    (and (stringp name) (values (parse-native-namestring name)))))

(defun %directory-error (pathname code)
  (error 'simple-file-error :pathname pathname
                            :format-control "Can't make ~A the current directory: ~A"
                            :format-arguments (list (namestring pathname)
                                                    (%primitive 'os-error-message code))))

(defun current-directory ()
  "Return the current directory of the process, an absolute directory pathname.
When Miser starts, *DEFAULT-PATHNAME-DEFAULTS* is the same directory."
  (let ((name (%primitive 'os-current-directory nil)))
    (when (integerp name)
      (error "Can't find the current directory: ~A" (%primitive 'os-error-message name)))
    (values (parse-native-namestring name nil *default-pathname-defaults* :as-directory t))))

(defun (setf current-directory) (directory)
  "Make the directory that DIRECTORY, merged with *DEFAULT-PATHNAME-DEFAULTS*,
names the current directory of the process, and return DIRECTORY. This changes
where the system looks for relative file names, as in the programs that
RUN-PROGRAM starts, but not *DEFAULT-PATHNAME-DEFAULTS*, with which Lisp merges
pathnames before it gives them to the system."
  (let* ((pathname (translate-logical-pathname (merge-pathnames directory)))
         (name (native-namestring pathname :as-file t))
         (code (%primitive 'os-current-directory (cond ((= (length name) 0) ".") (t name)))))
    (when (< code 0)
      (%directory-error pathname code)))
  directory)

(defun user-homedir-pathname (&optional host)
  "Return the pathname of the user's home directory, or NIL if it is not known."
  (declare (ignore host))
  (let ((home (or (getenv "HOME") (getenv "USERPROFILE"))))
    (and home (values (parse-native-namestring home nil *default-pathname-defaults*
                                               :as-directory t)))))

(defvar *init-hooks* '()
  "Functions of no arguments that are called in order when a world starts,
after Miser has set itself up, and that SAVE-THE-WORLD calls after it saves a
world without exiting, unless its RUN-HOOKS is false. Miser needs none of
them.")

(defvar *exit-hooks* '()
  "Functions of no arguments that EXIT calls in order, unless it aborts, before
it writes the buffered output of the standard streams. Miser needs none of
them.")

(defvar *save-hooks* '()
  "Functions of no arguments that SAVE-THE-WORLD calls in order before it saves a
world, unless its RUN-HOOKS is false, which may, for example, close files.
Unless it exits, SAVE-THE-WORLD then calls *INIT-HOOKS* and the program goes
on, so what a save hook undoes, an init hook must redo. Miser needs none of
them.")

(defvar *system-init-functions* '()
  "Functions of no arguments that set up Miser's own state when a world starts,
such as its threads, before *INIT-HOOKS*, and again after SAVE-THE-WORLD saves
a world without exiting, even if its RUN-HOOKS is false.")

(defvar *system-save-functions* '()
  "Functions of no arguments that SAVE-THE-WORLD calls before it saves a world,
after *SAVE-HOOKS*, even if its RUN-HOOKS is false, to leave the state of the
saving process out of the world.")

(defvar *other-threads-hook* nil
  "A function of no arguments that returns the threads other than the current
one that have not ended, or NIL, and then has the VM release the threads that
ended. The threads system sets it, and SAVE-THE-WORLD and RUN-WORLD call it,
since a saved world would lose those threads, and the VM replaces its world
only when no other thread is left.")

(defvar *platform-features* '()
  "The features of the operating system and architecture that REINITIALIZE
added to *FEATURES*, such as :X86-64 and :WIN32 or :UNIX and :LINUX. The other
features are the same on every platform, as in the cross-compiler.")

(defun %platform-keyword (index known)
  "Return the keyword for machine detail INDEX. All supported names in KNOWN
already occur in the cold world, so starting it does not add a platform-specific
symbol to the keyword package of a saved world."
  (let ((name (%machine-info index)))
    (or (car (member name known :key 'symbol-name :test 'string-equal))
        (intern (string-upcase name) "KEYWORD"))))

(defconstant +ffi-cap-libffi+
  #.(miser-internal/layout:constant-value 'miser-internal/layout::ffi-cap-libffi)
  "FFI-INFO capability bit: the VM is linked with libffi.")

(defconstant +ffi-cap-dynamic-loading+
  #.(miser-internal/layout:constant-value 'miser-internal/layout::ffi-cap-dynamic-loading)
  "FFI-INFO capability bit: the VM can load shared libraries.")

(defconstant +ffi-cap-pointer-32+ 4
  "FFI-INFO capability bit: the VM has 32-bit native pointers.")

(defvar *pointer-bytes* 8
  "The size of a native pointer, independent of the size of a Lisp word.")

(defun %platform-features (caps)
  "Return the features of the operating system, architecture, and VM: the
architecture, such as :X86-64, the system, such as :LINUX, the families
:UNIX, :BSD, and :WIN32 and :WINDOWS that the system belongs to,
:MISER-PROCESS-GROUPS, and the capabilities :MISER-FFI-LIBRARIES,
:MISER-FFI-FULL and :MISER-JIT of the running VM."
  (let* ((system (%platform-keyword 0 '(:windows :linux :darwin :freebsd :netbsd :openbsd :emscripten)))
         (architecture (%platform-keyword 1 '(:x86-64 :arm64 :x86 :arm :wasm32 :wasm64)))
         (ffi (append (and (not (= (logand caps +ffi-cap-dynamic-loading+) 0))
                           (list ':miser-ffi-libraries))
                      (and (not (= (logand caps +ffi-cap-libffi+) 0))
                           (list ':miser-ffi-full)))))
    (append (cons architecture
                  (case system
                    ((:windows) (list ':win32 system))
                    ((:darwin :freebsd :netbsd :openbsd) (list ':unix ':bsd system))
                    (otherwise (list ':unix system))))
            (list ':miser-process-groups)
            ffi
            (and (%primitive 'jit-available-p) (list ':miser-jit)))))

(defun %vector-list (vector)
  "Return the elements of the simple vector VECTOR as a list."
  (let ((list '()))
    (dotimes (i (%header-info vector) list)
      (push (svref vector (- (%header-info vector) i 1)) list))))

(defun reinitialize ()
  "Set the state that depends on the platform and the process, as when Miser
starts, and call the functions of *SYSTEM-INIT-FUNCTIONS* and then those of
*INIT-HOOKS*."
  (refresh-relocation-epoch)
  (reset-standard-streams)
  (let* ((caps (svref (%primitive 'ffi-info) 0))
         (features (%platform-features caps)))
    (setq *pointer-bytes* (if (logtest caps +ffi-cap-pointer-32+) 4 8)
          *features* (append (list-remove-if (lambda (feature) (member feature *platform-features*))
                                             *features*)
                             features)
          *platform-features* features))
  (setq *command-line* (%vector-list (%primitive 'os-command-line))
        *program-arguments* (%vector-list (%primitive 'image-arguments)))
  (let ((directory (%primitive 'os-current-directory nil)))
    (when (simple-string-p directory)
      (setq *default-pathname-defaults*
            (parse-native-namestring directory nil *default-pathname-defaults* :as-directory t))))
  (dolist (function *system-init-functions*)
    (funcall function))
  (dolist (hook *init-hooks*)
    (funcall hook)))

(defvar *exit-catch* nil
  "True within WITH-EXIT-CATCH, where EXIT unwinds before it exits.")

(defmacro with-exit-catch (&body body)
  "Evaluate BODY, and return its values; if EXIT is called within it, unwind to
here, and return the exit code."
  `(catch '%exit
     (let ((*exit-catch* t))
       ,@body)))

(defvar *serving* nil
  "True in a VM that keeps the world loaded between calls, as in a web worker.
There an unhandled error or EXIT ends the call, or the thread, not the process.")

(defun exit (&key (code 0) abort timeout)
  "Exit the process with the status CODE. Unless ABORT, unwind to the innermost
WITH-EXIT-CATCH if there is one, which exits; else call the functions of
*EXIT-HOOKS* and write the buffered output of the standard streams first."
  (declare (ignore timeout))
  (cond (abort (%primitive 'exit code))
        (*exit-catch* (throw '%exit code))
        (t (dolist (hook *exit-hooks*)
             (funcall hook))
           (finish-output *standard-output*)
           (finish-output *error-output*)
           (flush-standard-streams)
           (%primitive 'exit code))))

(reinitialize)
