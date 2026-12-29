;;;; Check UIOP's interface to the system on Miser, through the ported ASDF.
;;;;
;;;; Run as: build/miser tools/uiop-check.lisp
;;;; once sbcl --script tools/libraries.lisp asdf has ported ASDF, which
;;;; make test-libraries does. It compiles build/libraries/miser-asdf/asdf.lisp
;;;; into build/uiop-check/ if the tape there is missing or older, works in that
;;;; directory, prints a line for each check, and exits with status 1 if any
;;;; failed.
(defpackage #:miser-internal/tools/uiop-check
  (:use #:cl)
  (:documentation "Check UIOP's interface to the system on Miser."))

(in-package #:miser-internal/tools/uiop-check)

(defparameter *root*
  (make-pathname :directory (butlast (pathname-directory *load-truename*))
                 :name nil :type nil :version nil :defaults *load-truename*)
  "The root of the Miser source tree.")

(defparameter *work* (merge-pathnames "build/uiop-check/" *root*)
  "The directory the checks work in.")

(defparameter *asdf* (merge-pathnames "asdf.tape" *work*)
  "The compiled ASDF that the checks load.")

(let ((source (merge-pathnames "build/libraries/miser-asdf/asdf.lisp" *root*)))
  (ensure-directories-exist *work*)
  (unless (and (probe-file *asdf*) (>= (file-write-date *asdf*) (file-write-date source)))
    (let ((*compile-verbose* nil) (*compile-print* nil))
      (compile-file source :output-file *asdf*)))
  (load *asdf*))

(defvar *failures* 0)

(defmacro check (name form)
  `(let ((value (handler-case ,form
                  (error (condition)
                    (format t "~&  ~S: ~A~%" (type-of condition) condition)
                    nil))))
     (format t "~&~:[FAIL~;ok  ~] ~A~%" value ,name)
     (unless value
       (incf *failures*))))

(defun windows-p ()
  (uiop:os-windows-p))

(defun filter ()
  "A program that copies the lines of its input that hold x to its output."
  (cond ((windows-p) '("findstr" "x"))
        (t '("grep" "x"))))

(defun miser-file ()
  (uiop:native-namestring (miser-sys:executable-pathname)))

(defun write-file (name &rest lines)
  "Write LINES to the file NAME in the work directory, and return its native namestring."
  (let ((file (merge-pathnames name *work*)))
    (with-open-file (out file :direction :output :if-exists :supersede)
      (dolist (line lines)
        (write-line line out)))
    (uiop:native-namestring file)))

;;;; The process and its environment

(check "command-line-arguments" (equal (uiop:command-line-arguments)
                                       (miser-sys:program-arguments)))
(check "raw-command-line-arguments" (equal (uiop:raw-command-line-arguments)
                                           miser-sys:*command-line*))
(check "hostname" (equal (uiop:hostname) (machine-instance)))
(check "asdf-unicode" (and (uiop:featurep :asdf-unicode)
                           (eq uiop:*utf-8-external-format* :utf-8)))
(check "setf getenv" (progn (setf (uiop:getenv "UIOP_CHECK") "one")
                            (equal (uiop:getenv "UIOP_CHECK") "one")))
(check "unset getenv" (progn (setf (uiop:getenv "UIOP_CHECK") nil)
                             (null (uiop:getenv "UIOP_CHECK"))))
(check "getcwd" (equal (uiop:getcwd) (miser-sys:current-directory)))
(let ((start (uiop:getcwd))
      (sub (ensure-directories-exist (merge-pathnames "sub/" *work*))))
  (check "chdir" (progn (uiop:chdir sub)
                        (equal (truename (uiop:getcwd)) (truename sub))))
  (uiop:chdir start)
  (check "chdir back" (equal (uiop:getcwd) start))
  (check "with-current-directory"
         (equal (truename (uiop:with-current-directory (sub) (uiop:getcwd))) (truename sub)))
  (check "run-program :directory"
         (search "sub" (uiop:run-program (if (windows-p) "cd" "pwd") :directory sub
                                                                    :output :string))))

;;;; File names and directories

(check "program-op build pathname"
       (let ((system (make-instance 'asdf:system :name "miser-check" :pathname *work*
                                                 :build-operation 'asdf:program-op
                                                 :build-pathname "my-program")))
         (equal (file-namestring (asdf:output-file 'asdf:program-op system))
                (if (windows-p) "my-program.exe" "my-program"))))
(let ((pathname (merge-pathnames "a b/c.d" *work*)))
  (check "native-namestring" (equal (uiop:native-namestring pathname)
                                    (miser-sys:native-namestring pathname)))
  (check "native-namestring separator"
         (or (not (windows-p)) (search "\\a b\\c.d" (uiop:native-namestring pathname))))
  (check "parse-native-namestring"
         (equal (namestring (uiop:parse-native-namestring (uiop:native-namestring pathname)))
                (namestring pathname))))
(let* ((tree (merge-pathnames "tree/" *work*))
       (deep (merge-pathnames "a/b/" tree)))
  (ensure-directories-exist deep)
  (with-open-file (out (merge-pathnames "f.txt" deep) :direction :output :if-exists :supersede)
    (write-line "x" out))
  (check "directory-files" (= 1 (length (uiop:directory-files deep))))
  (check "subdirectories" (= 1 (length (uiop:subdirectories tree))))
  (check "delete-empty-directory"
         (let ((empty (ensure-directories-exist (merge-pathnames "empty/" tree))))
           (uiop:delete-empty-directory empty)
           (not (uiop:directory-exists-p empty))))
  (uiop:delete-directory-tree tree :validate t)
  (check "delete-directory-tree" (not (uiop:directory-exists-p tree))))

;;;; Running programs

(check "run-program :output :string"
       (equal (uiop:run-program (list (miser-file) "-e" "(princ 42)") :output :string) "42"))
(check "run-program shell :output :lines"
       (equal (mapcar (lambda (line) (string-right-trim '(#\Return #\Space) line))
                      (uiop:run-program (if (windows-p) "echo one& echo two" "echo one; echo two")
                                        :output :lines))
              '("one" "two")))
(check "run-program :input stream"
       (equal (uiop:run-program (filter) :input (make-string-input-stream (format nil "ax~%b~%"))
                                         :output '(:string :stripped t))
              "ax"))
(check "run-program :error-output :string"
       (search "err" (nth-value 1 (uiop:run-program "echo err 1>&2" :error-output :string))))
(check "run-program exit code"
       (eql 3 (nth-value 2 (uiop:run-program "exit 3" :ignore-error-status t))))
(check "subprocess-error"
       (handler-case (progn (uiop:run-program "exit 4") nil)
         (uiop:subprocess-error (condition) (eql (uiop:subprocess-error-code condition) 4))))
(check "run-program :output file"
       (let ((file (merge-pathnames "out.txt" *work*)))
         (uiop:run-program "echo filed" :output file)
         (prog1 (search "filed" (uiop:read-file-string file))
           (delete-file file))))
(let ((process (uiop:launch-program (filter) :input :stream :output :stream)))
  (check "process-info-pid" (integerp (uiop:process-info-pid process)))
  (check "process-alive-p" (uiop:process-alive-p process))
  (write-line "xyz" (uiop:process-info-input process))
  (close (uiop:process-info-input process))
  (check "process-info-output"
         (equal (string-right-trim '(#\Return) (read-line (uiop:process-info-output process)))
                "xyz"))
  (check "wait-process" (eql 0 (uiop:wait-process process)))
  (uiop:close-streams process))
(let ((process (uiop:launch-program (filter) :input :stream)))
  (uiop:terminate-process process)
  (check "terminate-process" (not (eql 0 (uiop:wait-process process))))
  (check "process-alive-p after exit" (not (uiop:process-alive-p process)))
  (uiop:close-streams process))

(let ((process (uiop:launch-program
                (cond ((windows-p) '("cmd.exe" "/d" "/c" "echo [%UIOP_CHECK%]"))
                      (t '("/bin/sh" "-c" "echo [$UIOP_CHECK]")))
                :output :stream
                :environment (list* "UIOP_CHECK=one" (miser-sys:environment)))))
  (check "launch-program environment"
         (search "[one]" (read-line (uiop:process-info-output process))))
  (uiop:wait-process process)
  (uiop:close-streams process))

(unless (uiop:os-windows-p)
  (flet ((group (&rest options)
           (apply 'uiop:run-program "kill -s 0 -- -$$ 2>/dev/null && echo own || echo shared"
                  :output '(:string :stripped t) options)))
    (check "run-program :process-group"
           (and (equal (group) "shared") (equal (group :process-group t) "own")))))

;;;; Backtraces, REQUIRE, quitting, and dumping images

(check "print-backtrace"
       (plusp (length (with-output-to-string (out) (uiop:print-backtrace :stream out :count 5)))))
(check "print-condition-backtrace"
       (search "boom" (with-output-to-string (out)
                        (uiop:print-condition-backtrace
                         (make-condition 'simple-error :format-control "boom")
                         :stream out :count 3))))
(check "require hook" (member (find-symbol "MODULE-PROVIDE-ASDF" "ASDF/FOOTER")
                              miser-ext:*module-provider-functions*))
(check "require asdf" (progn (require "asdf") t))

(defun miser (&rest arguments)
  "Run miser with the strings ARGUMENTS, and return its exit status and output."
  (multiple-value-bind (output error status)
      (uiop:run-program (cons (miser-file) arguments) :output :string :error-output :string
                                                      :ignore-error-status t)
    (declare (ignore error))
    (values status output)))

(let ((asdf (uiop:native-namestring *asdf*))
      (world (uiop:native-namestring (merge-pathnames "dumped.mir" *work*)))
      (program (uiop:native-namestring (merge-pathnames (if (windows-p) "dumped.exe" "dumped")
                                                        *work*))))
  (check "quit" (eql 7 (miser (write-file "quit.lisp" (format nil "(load ~S)" asdf)
                                          "(uiop:quit 7)"))))
  (let ((dump (write-file "dump.lisp" (format nil "(load ~S)" asdf)
                          "(setf uiop:*image-entry-point*"
                          "      (lambda () (princ (uiop:command-line-arguments)) (princ (uiop:argv0)) t))"
                          "(destructuring-bind (file kind) (miser-sys:program-arguments)"
                          "  (uiop:dump-image file :executable (equal kind \"executable\")))")))
    (miser dump world "world")
    (check "dump-image" (probe-file world))
    (check "dumped world" (equal (multiple-value-list (miser world "-e" "(princ 1)")) '(0 "1")))
    (miser dump program "executable")
    (check "dump-image :executable" (probe-file program))
    (multiple-value-bind (output error status)
        (uiop:run-program (list program "p" "q") :output :string :error-output :string
                                                 :ignore-error-status t)
      (declare (ignore error))
      (check "dumped executable" (and (eql status 0) (search "(p q)" output)))
      (check "argv0" (search "dumped" output)))))

(format t "~&~D failed.~%" *failures*)
(uiop:quit (if (zerop *failures*) 0 1))
