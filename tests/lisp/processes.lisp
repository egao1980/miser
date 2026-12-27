(defpackage #:miser-internal/tests/lisp/processes
  (:use #:cl #:miser-internal/tests/lisp/harness)
  (:local-nicknames (#:sys #:miser-sys))
  (:documentation
   "Tests of the process and its environment, and of running other programs, in
build/lisp-test-processes/. Programs run through the system's shell, or are
the ones every system has."))

(in-package #:miser-internal/tests/lisp/processes)

(defparameter *directory* "build/lisp-test-processes/")

(defun %file (name)
  (merge-pathnames (merge-pathnames name *directory*)))

(defun %windows-p ()
  (member ':windows *features*))

(defun %output (command &rest options)
  "Run COMMAND as RUN-PROGRAM does with OPTIONS, and return its exit code and its
output, without carriage returns or a final newline."
  (let* ((output (make-string-output-stream))
         (code (sys:process-exit-code (apply 'sys:run-program command :output output options))))
    (values code (string-right-trim '(#\Newline)
                                    (remove #\Return (get-output-stream-string output))))))

(defun %echo-variable (name)
  "Return a shell command that writes the value of the environment variable NAME."
  (cond ((%windows-p) (format nil "echo %~A%" name))
        (t (format nil "echo \"$~A\"" name))))

(deftest environment-variables
  (unwind-protect
       (progn
         (setf (sys:getenv "MISER_TEST_VARIABLE") "un été")
         (check (equal (sys:getenv "MISER_TEST_VARIABLE") "un été"))
         ;; The shell's output on Windows is not UTF-8.
         (setf (sys:getenv "MISER_TEST_VARIABLE") "summer")
         (check (equal (nth-value 1 (%output (%echo-variable "MISER_TEST_VARIABLE"))) "summer"))
         (check (null (setf (sys:getenv "MISER_TEST_VARIABLE") nil)))
         (check (null (sys:getenv "MISER_TEST_VARIABLE")))
         (check (handler-case (progn (setf (sys:getenv "A=B") "c") nil)
                  (error () t))))
    (setf (sys:getenv "MISER_TEST_VARIABLE") nil))
  ;; A process's environment can be the given one alone.
  (check (equal (multiple-value-list
                 (%output (%echo-variable "MISER_TEST_OTHER")
                          :environment (list "MISER_TEST_OTHER=solo")))
                '(0 "solo"))))

(deftest the-process
  (check (typep (sys:getpid) '(integer 1)))
  (check (probe-file (sys:executable-pathname)))
  (check (equal (truename (sys:current-directory)) (truename *default-pathname-defaults*)))
  (let ((start (sys:current-directory))
        (directory (ensure-directories-exist (%file "here/"))))
    (unwind-protect
         (progn
           (check (eq (setf (sys:current-directory) directory) directory))
           (check (equal (truename (sys:current-directory)) (truename directory)))
           ;; Programs start in the current directory.
           (check (equal (pathname-directory
                          (truename (sys:parse-native-namestring
                                     (nth-value 1 (%output (cond ((%windows-p) "cd")
                                                                 (t "pwd"))))
                                     nil *default-pathname-defaults* :as-directory t)))
                         (pathname-directory (truename directory)))))
      (setf (sys:current-directory) start))
    (check (equal (sys:current-directory) start))
    (check (handler-case (progn (setf (sys:current-directory) (%file "missing/")) nil)
             (file-error () t)))))

(deftest long-relative-file-name
  ;; The directory fits SetCurrentDirectoryW, but the file needs a long path.
  (when (%windows-p)
    (let* ((start (sys:current-directory))
           (base (sys:native-namestring (%file "")))
           (units (/ (length (miser-ext:string-to-octets base :external-format ':utf-16le)) 2)))
      (when (< units 255)
        (let* ((part (make-string (- 255 units) :initial-element #\a))
               (directory (sys:parse-native-namestring (concatenate 'string base part "/"))))
          (ensure-directories-exist directory)
          (unwind-protect
               (progn
                 (setf (sys:current-directory) directory)
                 (check (equal (sys:current-directory) directory))
                 (let ((*default-pathname-defaults* (pathname "")))
                   (with-open-file (out "relative.txt" :direction ':output :if-exists ':supersede)
                     (write-line "long" out))
                   (check (probe-file "relative.txt"))))
            (setf (sys:current-directory) start)
            (sys:delete-directory directory :recursive t)))))))

(deftest native-namestrings
  (let ((name (sys:native-namestring (%file "a b/c.d.lisp"))))
    (check (search (cond ((%windows-p) "\\a b\\c.d.lisp") (t "/a b/c.d.lisp")) name))
    (check (equal (namestring (sys:parse-native-namestring name))
                  (namestring (%file "a b/c.d.lisp"))))))

(deftest deleting-trees
  ;; Deleting a tree deletes a link in it to a directory outside it, not the
  ;; directory; on Windows the link is a junction, which anyone may make.
  (let ((tree (%file "tree/"))
        (outside (%file "outside/")))
    (ensure-directories-exist (merge-pathnames "sub/deeper/" tree))
    (ensure-directories-exist outside)
    (with-open-file (out (merge-pathnames "keep" outside) :direction ':output
                                                          :if-exists ':supersede)
      (write-string "kept" out))
    (with-open-file (out (merge-pathnames "sub/deeper/file" tree) :direction ':output
                                                                  :if-exists ':supersede)
      (write-string "gone" out))
    (let ((link (sys:native-namestring (merge-pathnames "sub/link" tree)))
          (target (sys:native-namestring outside :as-file t)))
      ;; Where no link can be made, the tree is deleted all the same.
      (when (eql (%output (cond ((%windows-p) (format nil "mklink /J \"~A\" \"~A\"" link target))
                                (t (format nil "ln -s '~A' '~A'" target link))))
                 0)
        (check (probe-file (merge-pathnames "sub/link/keep" tree)))))
    (check (handler-case (progn (sys:delete-directory tree) nil)
             (file-error () t)))
    ;; A file that is open in the tree is deleted with it.
    (with-open-file (in (merge-pathnames "sub/deeper/file" tree))
      (check (sys:delete-directory tree :recursive t)))
    (check (null (probe-file tree)))
    (check (probe-file (merge-pathnames "keep" outside)))
    (check (sys:delete-directory outside :recursive t))
    (check (null (probe-file outside)))))

(deftest running-programs
  (ensure-directories-exist *directory*)
  (check (equal (multiple-value-list (%output "echo hello")) '(0 "hello")))
  (let ((process (sys:run-program "exit 3")))
    (check (sys:processp process))
    (check (eq (sys:process-status process) ':exited))
    (check (eql (sys:process-exit-code process) 3))
    (check (not (sys:process-alive-p process)))
    (check (null (sys:process-kill process))))
  (check (handler-case (progn (sys:run-program '("miser-no-such-program")) nil)
           (sys:program-not-found (condition)
             (equal (file-error-pathname condition) "miser-no-such-program"))))
  (check (handler-case (progn (sys:run-program "exit 0" :directory (%file "missing/")) nil)
           (file-error () t)))
  ;; Input copied from a string stream, to a program named by a pathname, and
  ;; output and error output to one file.
  (let ((filter (cond ((%windows-p) '("findstr" "x")) (t '("grep" "x"))))
        (file (%file "out.txt")))
    (check (equal (multiple-value-list
                   (%output (cons (pathname (first filter)) (rest filter))
                            :input (make-string-input-stream (format nil "ax~%b~%xc~%"))))
                  (list 0 (format nil "ax~%xc"))))
    (check (eql (sys:process-exit-code
                 (sys:run-program (cond ((%windows-p) "echo one& echo two 1>&2")
                                        (t "echo one; echo two 1>&2"))
                                  :output file :error (namestring file)))
                0))
    (with-open-file (in file)
      (check (equal (remove #\Return (read-line in)) "one"))
      (check (equal (string-trim '(#\Return #\Space) (read-line in)) "two")))
    ;; Copying output that is not UTF-8 to a stream signals the error.
    (with-open-file (out file :direction ':output :if-exists ':supersede
                              :element-type '(unsigned-byte 8))
      (write-sequence #(111 107 10 255 10) out))
    (check (handler-case
               (progn (sys:run-program (format nil "~:[cat~;type~] \"~A\"" (%windows-p)
                                               (sys:native-namestring file))
                                       :output (make-string-output-stream))
                      nil)
             (miser-ext:stream-decoding-error () t)))
    (check (delete-file file))
    ;; Pipes both ways, and a process killed while it waits for its input.
    (let ((process (sys:run-program filter :input ':stream :output ':stream :wait nil)))
      (write-line "yxy" (sys:process-input process))
      (close (sys:process-input process))
      (check (equal (remove #\Return (read-line (sys:process-output process))) "yxy"))
      (check (eql (sys:process-wait process) 0))
      (check (sys:process-close process))
      (check (not (open-stream-p (sys:process-output process)))))
    (let ((process (sys:run-program filter :input ':stream :wait nil)))
      (check (sys:process-alive-p process))
      (check (sys:process-kill process))
      (check (eql (sys:process-wait process) 15))
      (check (eq (sys:process-status process) ':signaled))
      (check (sys:process-close process)))
    ;; Redirecting :OUTPUT / :ERROR to an existing file with :SUPERSEDE and
    ;; :WAIT NIL must truncate in place rather than staging a replacement that
    ;; conflicts while the child still holds the descriptor open.
    (let ((log (%file "existing-async.log")))
      (with-open-file (out log :direction ':output :if-exists ':supersede)
        (write-line "stale content" out))
      (let* ((cmd (cond ((%windows-p) "ping -n 2 127.0.0.1 >nul & echo fresh 1>&2")
                        (t "sleep 0.1; echo fresh 1>&2")))
             (process (sys:run-program cmd :error log :if-error-exists ':supersede :wait nil)))
        (check (eql (sys:process-wait process) 0))
        (check (sys:process-close process)))
      (with-open-file (in log)
        (check (equal (string-trim '(#\Return #\Space) (read-line in)) "fresh")))
      (check (delete-file log)))
    ;; Echo-stream outputs stay on the pipe-copying path so encoding conversion
    ;; runs rather than bypassing the stream to the underlying file descriptor.
    (let ((src (%file "echo-src.bin"))
          (dst (%file "echo-dst.bin")))
      (unwind-protect
           (progn
             (with-open-file (out src :direction ':output :if-exists ':supersede
                                      :element-type '(unsigned-byte 8))
               (write-sequence #(#xC3 #xA9) out))
             (with-open-file (out dst :direction ':output :if-exists ':supersede
                                      :external-format ':latin-1)
               (let ((echo (make-echo-stream (make-string-input-stream "") out)))
                 (check (eql (sys:process-exit-code
                              (sys:run-program
                               (format nil "~:[cat~;type~] \"~A\"" (%windows-p)
                                       (sys:native-namestring src))
                               :output echo :external-format ':utf-8))
                             0))))
             (with-open-file (in dst :element-type '(unsigned-byte 8))
               (check (eql (read-byte in nil ':eof) #xE9))
               (check (eq (read-byte in nil ':eof) ':eof))))
        (when (probe-file src) (delete-file src))
        (when (probe-file dst) (delete-file dst))))))

(deftest process-groups
  (check (member ':miser-process-groups *features*))
  (check (handler-case (progn (sys:run-program '("miser-no-such-program") :process-group t) nil)
           (sys:program-not-found () t)))
  (check (handler-case (progn (sys:run-program "exit 0" :directory (%file "missing/") :process-group t)
                         nil)
           (file-error () t)))
  (cond ((%windows-p)
         (check (equal (multiple-value-list (%output "echo hello" :process-group t)) '(0 "hello"))))
        (t
         ;; A shell can tell whether there is a group with its own id.
         (let ((own "kill -s 0 -- -$$ 2>/dev/null && echo own || echo shared"))
           (check (equal (multiple-value-list (%output own)) '(0 "shared")))
           (check (equal (multiple-value-list (%output own :process-group nil)) '(0 "shared")))
           (check (equal (multiple-value-list (%output own :process-group t)) '(0 "own")))
           ;; A signal to the group stops the program that the shell started too,
           ;; and not this process.
           (let* ((process (sys:run-program (format nil "~A; sleep 60 & echo $!; wait" own)
                                            :output ':stream :wait nil :process-group t))
                  (group (string-trim " " (read-line (sys:process-output process))))
                  (sleeper (parse-integer (read-line (sys:process-output process)))))
             (check (equal group "own"))
             (cond ((equal group "own")
                    (check (eql 0 (%output (format nil "kill -s TERM -- -~D" (sys:process-pid process))))))
                   (t (sys:process-kill process)))
             (check (eql (sys:process-wait process) 15))
             (check (eq (sys:process-status process) ':signaled))
             ;; Its end is seen once whoever inherits it has waited for it.
             (check (loop :repeat 100
                          :thereis (/= 0 (%output (format nil "kill -s 0 ~D 2>/dev/null" sleeper)))
                          :do (sleep 0.05)))
             (check (sys:process-close process)))))))
