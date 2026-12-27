(defpackage #:miser-internal/ext/processes
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/kernel/strings #:ensure-simple-string)
  (:import-from #:miser-internal/streams/streams #:make-fd-stream #:file-stream-fd)
  (:import-from #:miser-internal/pathnames/files #:*supersede-in-place*)
  (:import-from #:miser-ext #:finalize #:cancel-finalization #:simple-file-error
                #:stream-encoding-error #:stream-decoding-error)
  (:import-from #:miser-internal/kernel/locks #:make-lock #:with-lock)
  (:import-from #:miser-sys
                #:run-program #:process #:processp #:process-pid #:process-status
                #:process-exit-code #:process-wait #:process-alive-p #:process-kill
                #:process-input #:process-output #:process-error #:process-close
                #:program-not-found #:native-namestring #:parse-native-namestring #:getpid)
  (:documentation
   "Running other programs: RUN-PROGRAM and the processes it starts.

A process's standard streams are pipes, files, the null device, or the Lisp
process's own. A pipe to a Lisp stream that has no descriptor is copied by a
thread of its own, which PROCESS-WAIT waits for. Every process is waited for
once it has exited, by whatever asks about it first, or by the next
RUN-PROGRAM, so that none is left for the system to keep."))

(in-package #:miser-internal/ext/processes)

(defconstant +spawn-null+ #.(miser-internal/layout:constant-value 'miser-internal/layout::spawn-null)
  "The OS-SPAWN stream that is the null device.")

(defconstant +spawn-output+
  #.(miser-internal/layout:constant-value 'miser-internal/layout::spawn-output)
  "The OS-SPAWN error stream that goes wherever the output goes.")

(define-condition program-not-found (file-error)
  ()
  (:report (lambda (condition stream)
             (format stream "There is no program ~A." (file-error-pathname condition))))
  (:documentation "The condition that RUN-PROGRAM signals when the program it is to run does
not exist. FILE-ERROR-PATHNAME returns the program's name."))

;;; A process's STATUS is its exit status from OS-WAIT once it has exited, or
;;; NIL. SIGNAL is the signal PROCESS-KILL last sent it, OWNER the id of the
;;; process that started it, COPIERS the threads that copy its pipes to and
;;; from Lisp streams, and PROBLEM the first error one of them had.
(defstruct (process (:constructor %make-process (pid owner))
                    (:conc-name %process-)
                    (:predicate nil)
                    (:copier nil)
                    (:print-object %print-process))
  "A program that RUN-PROGRAM started."
  pid owner (input-stream nil) (output-stream nil) (error-stream nil) (copiers '())
  (problem nil)
  (status nil) (signal nil) (lock (make-lock)))

(defun processp (object)
  "True if OBJECT is a process."
  (typep object 'process))

(defun %signaled-p (process status)
  "True if the exit STATUS of PROCESS says that a signal ended it. On Windows,
only a process that PROCESS-KILL ended was ended by a signal."
  (and (>= status 256)
       (or (not (member ':windows *features*))
           (eql status (+ 256 (or (%process-signal process) -1))))))

(defun %print-process (process stream)
  (print-unreadable-object (process stream :type t)
    (let ((status (%process-status process)))
      (format stream "~D ~S" (%process-pid process)
              (cond ((null status) ':running)
                    ((%signaled-p process status) ':signaled)
                    (t ':exited))))))

(defvar *processes* '()
  "The processes that RUN-PROGRAM started that have not been seen to exit.")

(defvar *processes-lock* (make-lock)
  "The lock that guards *PROCESSES* and the processes' PROBLEMs.")

(defun %forget (process)
  (with-lock (*processes-lock*)
    (setq *processes* (remove process *processes*))))

(defun %wait (process block)
  "Record and return the exit status of PROCESS if it has exited, waiting for it
with BLOCK, or return NIL."
  (unless (eql (%process-owner process) (getpid))
    (error "~S was started by another process." process))
  (loop
    (let ((status (%primitive 'os-wait (%process-pid process) block)))
      (cond ((and (integerp status) (< status 0))
             (error "Can't wait for ~S: ~A" process (%primitive 'os-error-message status)))
            (status
             (setf (%process-status process) status)
             (%forget process)
             (return status))
            ;; Without BLOCK, it runs on; with it, an interrupt came first.
            ((not block) (return nil))))))

(defun %update (process block)
  "Return the exit status of PROCESS once it has exited, else NIL; with BLOCK,
wait for it to exit."
  (or (%process-status process)
      (with-lock ((%process-lock process) :wait-p block)
        (or (%process-status process) (%wait process block)))))

(defun %reap ()
  "Notice the processes that have exited, so that the system can let them go;
forget those that another process started, as in a saved world."
  (dolist (process (with-lock (*processes-lock*) (copy-list *processes*)))
    (cond ((eql (%process-owner process) (getpid)) (ignore-errors (%update process nil)))
          (t (%forget process)))))

;;;; The process's streams

(defun %file-stream (stream input)
  "Return the file stream with a descriptor that STREAM reads from, if INPUT,
or writes to, or NIL if there is none."
  (loop
    (cond ((typep stream 'synonym-stream)
           (setq stream (symbol-value (synonym-stream-symbol stream))))
          ((typep stream 'two-way-stream)
           (setq stream (cond (input (two-way-stream-input-stream stream))
                              (t (two-way-stream-output-stream stream)))))
          (t (return (and (typep stream 'file-stream) (file-stream-fd stream) stream))))))

(defun %stream (spec index if-exists if-does-not-exist)
  "Return the OS-SPAWN argument for the stream SPEC of RUN-PROGRAM for stream
INDEX of the process: 0 for its input, 1 for its output, and 2 for its error
output. Return, as a second value, a file stream that RUN-PROGRAM opened and
closes once the process has started, and as a third, :STREAM or a stream to
copy to or from through a pipe."
  (cond ((null spec) +spawn-null+)
        ((eq spec t) nil)
        ((eq spec ':stream) (values t nil ':stream))
        ((and (eq spec ':output) (= index 2)) +spawn-output+)
        ((streamp spec)
         (let ((file (%file-stream spec (= index 0))))
           (cond (file
                  (unless (= index 0)
                    (finish-output file))
                  (file-stream-fd file))
                 (t (values t nil spec)))))
        ((typep spec '(or string pathname))
         (let ((stream (cond ((= index 0)
                              (open spec :element-type '(unsigned-byte 8)
                                         :if-does-not-exist if-does-not-exist))
                             (t (let ((*supersede-in-place* t))
                                  (open spec :direction ':output :element-type '(unsigned-byte 8)
                                             :if-exists if-exists :if-does-not-exist ':create))))))
           (cond (stream (values (file-stream-fd stream) stream))
                 (t +spawn-null+))))
        (t (error 'type-error :datum spec
                              :expected-type (cond ((= index 2) '(or boolean (member :stream :output)
                                                                  stream string pathname))
                                                   (t '(or boolean (eql :stream) stream string
                                                        pathname)))))))

(defun %file-name (pathspec)
  "Return the native namestring of the file PATHSPEC names, merged with
*DEFAULT-PATHNAME-DEFAULTS*."
  (native-namestring (translate-logical-pathname (merge-pathnames pathspec))))

(defun %copy-type (stream)
  "Return the element type of a pipe copied to or from STREAM: integers if
STREAM's elements are, else characters."
  (let ((type (stream-element-type stream)))
    (cond ((subtypep type 'integer) type)
          (t 'character))))

(defun %pipe-stream (fd output element-type external-format)
  "Return a file stream on the descriptor FD of a pipe, which writes if OUTPUT,
and closes FD once it is collected if it has not been closed."
  (let ((stream (make-fd-stream fd :direction (cond (output ':output) (t ':input))
                                   :element-type element-type :external-format external-format
                                   :cleanup (lambda (stream abort)
                                              (declare (ignore abort))
                                              (cancel-finalization stream)))))
    (finalize stream (lambda () (%primitive 'os-close fd)) :dont-save t)
    stream))

(defun %copy (from to)
  "Copy the elements of the stream FROM to the stream TO until FROM ends."
  (let ((buffer (make-array 4096 :element-type (%copy-type from))))
    (loop
      (let ((end (read-sequence buffer from)))
        (write-sequence buffer to :end end)
        (when (< end (length buffer))
          (return))))
    (finish-output to)))

(defun %start-copier (process from to pipe)
  "Start a thread that copies the stream FROM to the stream TO for PROCESS, and
then closes PIPE, which is one of them. An error writing to the pipe, as
when the process ends without reading all its input, stops the copying;
another, such as input that the external format cannot decode, is kept for
PROCESS-WAIT to signal."
  (require "miser-thread")
  (push (funcall (find-symbol "MAKE-THREAD" "MISER-THREAD")
         (lambda ()
           (let ((problem nil))
             (unwind-protect
                  (handler-case (%copy from to)
                    (error (condition)
                      (setq problem condition)))
               ;; Closing the pipe first lets the process go on.
               (close pipe :abort (and problem t)))
             ;; Writing to a process that has stopped reading its input
             ;; fails, which is no problem.
             (unless (or (null problem)
                         (and (eq to pipe)
                              (typep problem 'stream-error)
                              (not (typep problem '(or stream-encoding-error
                                                    stream-decoding-error)))
                              (eq (stream-error-stream problem) pipe)))
               (with-lock (*processes-lock*)
                 (unless (%process-problem process)
                   (setf (%process-problem process) problem))))))
         :name "run-program copier")
        (%process-copiers process)))

(defun %close-stream (stream)
  "Close STREAM, a pipe of a process, discarding its output if the process has
stopped reading it."
  (handler-case (close stream)
    (stream-error () (close stream :abort t))))

;;;; Starting programs

(defun %program (program search)
  "Return the name of the file of PROGRAM, a pathname or a native namestring,
to give the system: PROGRAM itself if SEARCH is true and it has no directory,
so that the system looks for it, else its native namestring, merged with
*DEFAULT-PATHNAME-DEFAULTS*."
  (let ((pathname (cond ((pathnamep program) (translate-logical-pathname program))
                        (t (values (parse-native-namestring program))))))
    (cond ((not (and search (null (pathname-directory pathname))
                     (null (pathname-device pathname))))
           (native-namestring (merge-pathnames pathname)))
          ((stringp program) (ensure-simple-string program))
          (t (native-namestring pathname)))))

(defun %command (command search)
  "Return what OS-SPAWN runs for COMMAND, and the name of its program."
  (cond ((stringp command) (values (ensure-simple-string command) command))
        ((and (consp command) (typep (first command) '(or string pathname))
              (every 'stringp (rest command)))
         (let ((name (%program (first command) search)))
           (values (coerce (cons name (mapcar 'ensure-simple-string (rest command))) 'simple-vector)
                   name)))
        (t (error 'type-error :datum command
                              :expected-type '(or string (cons (or string pathname) list))))))

(defun %environment (environment)
  "Return the OS-SPAWN environment for the list of NAME=VALUE strings ENVIRONMENT."
  (unless (and (listp environment) (every 'stringp environment))
    (error 'type-error :datum environment :expected-type 'list))
  (coerce (mapcar 'ensure-simple-string environment) 'simple-vector))

(defun %directory (directory)
  "Return the native namestring of the directory DIRECTORY, merged with
*DEFAULT-PATHNAME-DEFAULTS*, which must exist."
  (let* ((pathname (translate-logical-pathname (merge-pathnames directory)))
         (name (native-namestring pathname :as-file t))
         (stat (%primitive 'os-stat name)))
    (unless (and (simple-vector-p stat) (= (svref stat 0) 1))
      (error 'simple-file-error :pathname pathname
                                :format-control "The directory ~A does not exist."
                                :format-arguments (list name)))
    name))

(defun run-program (command &key (search t) directory (environment nil environment-p)
                              ((:input input-spec) nil) ((:output output-spec) nil)
                              ((:error error-spec) nil) (if-input-does-not-exist ':error)
                              (if-output-exists ':supersede) (if-error-exists ':supersede)
                              (wait t) process-group (element-type 'character) (external-format ':default))
  "Run a program in a new process, and return the process.

COMMAND is a list of the program and its arguments, which are strings, or a
string, a command that the system's shell runs: /bin/sh -c, or on Windows
cmd.exe /d /s /c. The program is a pathname, or a string, the system's name for
its file; if it has no directory and SEARCH is true, the system looks for it, in
PATH, and on Windows adding .exe; otherwise it is merged with
*DEFAULT-PATHNAME-DEFAULTS*. Signal PROGRAM-NOT-FOUND if there is no such
program, and a FILE-ERROR if it cannot be run.

The process runs in DIRECTORY, if it is given, and otherwise in the current
directory. Its environment is the list of NAME=VALUE strings ENVIRONMENT, if it
is given, and otherwise the Lisp process's. If PROCESS-GROUP is true, it leads a
new process group, whose id is its own, so that a signal can reach it and the
processes that it starts at once.

INPUT, OUTPUT, and ERROR say where the process's standard input, output, and
error output go: NIL, the null device; T, the Lisp process's own; :STREAM, a new
pipe, the other end of which is a stream that PROCESS-INPUT, PROCESS-OUTPUT, or
PROCESS-ERROR returns; a pathname designator, a file, opened as OPEN does with
IF-INPUT-DOES-NOT-EXIST, IF-OUTPUT-EXISTS, or IF-ERROR-EXISTS; or a stream. A
file stream is passed on as it is; another stream is copied to or from through a
pipe. ERROR may also be :OUTPUT, for wherever the output goes; and so is an
ERROR stream that is the OUTPUT stream, or an ERROR file that is the OUTPUT
file. The streams that :STREAM makes have ELEMENT-TYPE and EXTERNAL-FORMAT.
Copying a stream that a thread does stops at an error, such as input that
the external format cannot decode, which PROCESS-WAIT then signals.

With WAIT, RUN-PROGRAM returns once the process has exited, as PROCESS-WAIT
says; WAIT must be false if a stream is :STREAM."
  (%reap)
  (when (or (and (eq error-spec output-spec)
                 (not (or (null output-spec) (eq output-spec t) (eq output-spec ':stream)
                          (and (streamp output-spec) (%file-stream output-spec nil)))))
            (and (typep error-spec '(or string pathname))
                 (typep output-spec '(or string pathname))
                 (equal (%file-name error-spec) (%file-name output-spec))))
    (setq error-spec ':output))
  (when (and wait (member ':stream (list input-spec output-spec error-spec)))
    (error "RUN-PROGRAM does not wait for a process whose streams are :STREAM."))
  (multiple-value-bind (program name) (%command command search)
    (let ((environment (and environment-p (%environment environment)))
          (directory (and directory (%directory directory)))
          (arguments '())
          (opened '())
          (uses '()))
      (unwind-protect
           (let ((result nil))
             (loop for spec in (list input-spec output-spec error-spec)
                   for index from 0
                   for exists in (list nil if-output-exists if-error-exists)
                   do (multiple-value-bind (argument file use)
                          (%stream spec index exists if-input-does-not-exist)
                        (push argument arguments)
                        (push use uses)
                        (when file
                          (push file opened))))
             (setq arguments (nreverse arguments)
                   uses (nreverse uses)
                   result (%primitive 'os-spawn program environment directory search
                                      (first arguments) (second arguments) (third arguments)
                                      process-group))
             (cond ((null result) (error 'program-not-found :pathname name))
                   ((integerp result)
                    (error 'simple-file-error :pathname name
                                              :format-control "Can't run ~A: ~A"
                                              :format-arguments
                                              (list name (%primitive 'os-error-message result)))))
             (let ((process (%make-process (svref result 0) (getpid))))
               (with-lock (*processes-lock*)
                 (push process *processes*))
               (loop for use in uses
                     for index from 0
                     for fd = (svref result (+ index 1))
                     when fd
                       do (let ((pipe (%pipe-stream fd (= index 0)
                                                    (cond ((streamp use) (%copy-type use))
                                                          (t element-type))
                                                    external-format)))
                            (cond ((streamp use)
                                   (cond ((= index 0) (%start-copier process use pipe pipe))
                                         (t (%start-copier process pipe use pipe))))
                                  ((= index 0) (setf (%process-input-stream process) pipe))
                                  ((= index 1) (setf (%process-output-stream process) pipe))
                                  (t (setf (%process-error-stream process) pipe)))))
               (when wait
                 (process-wait process))
               process))
        (dolist (file opened)
          (close file))))))

;;;; Processes

(defun process-pid (process)
  "Return the system's id of PROCESS."
  (%process-pid process))

(defun process-input (process)
  "Return the stream that writes to the standard input of PROCESS, if RUN-PROGRAM
made one for :INPUT :STREAM, or else NIL."
  (%process-input-stream process))

(defun process-output (process)
  "Return the stream that reads the standard output of PROCESS, if RUN-PROGRAM
made one for :OUTPUT :STREAM, or else NIL."
  (%process-output-stream process))

(defun process-error (process)
  "Return the stream that reads the standard error output of PROCESS, if
RUN-PROGRAM made one for :ERROR :STREAM, or else NIL."
  (%process-error-stream process))

(defun process-status (process)
  "Return :RUNNING if PROCESS has not exited, :SIGNALED if a signal ended it, or
:EXITED."
  (let ((status (%update process nil)))
    (cond ((null status) ':running)
          ((%signaled-p process status) ':signaled)
          (t ':exited))))

(defun process-alive-p (process)
  "True if PROCESS has not exited."
  (eq (process-status process) ':running))

(defun process-exit-code (process)
  "Return the exit code of PROCESS, or the number of the signal that ended it, or
NIL if it has not exited."
  (let ((status (%update process nil)))
    (cond ((null status) nil)
          ((%signaled-p process status) (- status 256))
          (t status))))

(defun process-wait (process)
  "Wait for PROCESS to exit, and for the threads that copy its streams to
finish, and return its exit code as PROCESS-EXIT-CODE does. If copying to or
from a stream failed, signal that error."
  (%update process t)
  (loop
    (let ((thread (with-lock ((%process-lock process))
                    (pop (%process-copiers process)))))
      (unless thread
        (return))
      (funcall (find-symbol "JOIN-THREAD" "MISER-THREAD") thread :default nil)))
  (let ((problem (with-lock (*processes-lock*)
                   (shiftf (%process-problem process) nil))))
    (when problem
      (error problem)))
  (process-exit-code process))

(defun process-kill (process &optional (signal 15))
  "Send the signal numbered SIGNAL, by default 15, SIGTERM, to PROCESS, and return
T; return NIL if it has already exited. On Windows, any signal ends the process,
and PROCESS-STATUS then says it was signaled."
  (unless (typep signal '(integer 1 127))
    (error 'type-error :datum signal :expected-type '(integer 1 127)))
  (cond ((%update process nil) nil)
        (t (setf (%process-signal process) signal)
           (let ((code (%primitive 'os-kill (%process-pid process) signal)))
             (cond ((>= code 0) t)
                   ((%update process nil) nil)
                   (t (error "Can't signal ~S: ~A" process (%primitive 'os-error-message code))))))))

(defun process-close (process)
  "Close the streams that RUN-PROGRAM made for PROCESS, and return T. The process
runs on if it has not exited."
  (dolist (stream (list (%process-input-stream process) (%process-output-stream process)
                        (%process-error-stream process)))
    (when stream
      (%close-stream stream)))
  t)
