(defpackage #:miser-internal/tests/lisp/worlds
  (:use #:cl #:miser-internal/tests/lisp/harness)
  (:import-from #:miser-internal/kernel/primitives #:%primitive)
  (:import-from #:miser-internal/pathnames/pathnames #:native-namestring #:parse-native-namestring)
  (:local-nicknames (#:ext #:miser-ext)
                    (#:exe #:miser-exe)
                    (#:pkg #:miser-internal/kernel/packages)
                    (#:sys #:miser-sys))
  (:documentation
   "Tests of SAVE-THE-WORLD, which saves worlds in build/lisp-test-worlds/: the
hooks it calls, the program going on after it, WORLD-SAVE-ERROR, and the
default type, and of the saved worlds, which run on a new VM, which finds
them by their names."))

(in-package #:miser-internal/tests/lisp/worlds)

(defparameter *directory* "build/lisp-test-worlds/")

(defun %file (name)
  (merge-pathnames name *directory*))

(defvar *events* '()
  "What the hooks of these tests recorded, latest first.")

(defun %save-hook ()
  (push ':save *events*))

(defun %init-hook ()
  (push ':init *events*))

(defun %call-with-hooks (function)
  "Call FUNCTION with *EVENTS* empty, and with the hooks of these tests in the
global values of *SAVE-HOOKS* and *INIT-HOOKS*, which a world keeps."
  (setq *events* '())
  (push '%save-hook exe:*save-hooks*)
  (push '%init-hook sys:*init-hooks*)
  (unwind-protect (funcall function)
    (setq exe:*save-hooks* (remove '%save-hook exe:*save-hooks*)
          sys:*init-hooks* (remove '%init-hook sys:*init-hooks*))))

(defun %events-toplevel ()
  "The toplevel of a saved world: exit with status 0 if it started with the
save hook's event and its init hook ran, 1 if only the init hook ran, and 2
otherwise."
  (sys:exit :code (cond ((equal *events* '(:init :save)) 0)
                        ((equal *events* '(:init)) 1)
                        (t 2))))

(defun %failing-save-toplevel ()
  "The toplevel of a saved world: save a world to a missing directory, with
EXIT true, and exit with status 3 if that signals WORLD-SAVE-ERROR."
  (handler-case (exe:save-the-world (%file "missing/world") :exit t)
    (exe:world-save-error () (sys:exit :code 3)))
  (sys:exit :code 4))

(defun %arguments-toplevel ()
  "The toplevel of a saved world: exit with status 0 if the program's
arguments are --x and y, 5 if there are none, and 6 otherwise."
  (let ((arguments (sys:program-arguments)))
    (sys:exit :code (cond ((equal arguments '("--x" "y")) 0)
                          ((null arguments) 5)
                          (t 6)))))

(defun %socket-toplevel ()
  "The toplevel of a saved world: exit with status 0 if it can open a socket,
and 7 otherwise."
  (sys:exit :code (handler-case
                      (let ((socket (funcall (find-symbol "UDP-OPEN" "MISER-SOCKET"))))
                        (funcall (find-symbol "SOCKET-CLOSE" "MISER-SOCKET") socket)
                        0)
                    (error () 7))))

(defun %run (program &rest arguments)
  "Run PROGRAM, a native namestring, with the strings ARGUMENTS, and return
its exit status."
  (sys:process-exit-code (sys:run-program (cons program arguments) :input t :output t :error t)))

(defun %run-world (world)
  "Run the world WORLD on a new VM, the running one's file, and return its
exit status."
  (%run (%primitive 'os-executable-path) (native-namestring world)))

(deftest world-pathnames
  (flet ((parts (file-path)
           (let ((pathname (exe:world-pathname file-path)))
             (list (pathname-directory pathname) (pathname-name pathname)
                   (pathname-type pathname)))))
    (check (equal (parts "app") '(nil "app" "mir")))
    (check (equal (parts "dir/app") '((:relative "dir") "app" "mir")))
    (check (equal (parts "app.mir") '(nil "app" "mir")))
    (check (equal (parts "app.img") '(nil "app" "img")))
    (check (equal (parts (make-pathname :name "app")) '(nil "app" "mir")))))

(deftest save-executable-rejects-platform
  ;; If the obsolete option is accepted, stop the save before it exits the test runner.
  (let ((exe:*save-hooks* (list (lambda () (throw 'saving nil)))))
    (check (catch 'saving
             (handler-case (exe:save-executable (%file "other") :platform (sys:executable-pathname))
               (simple-error () t))))))

(deftest save-and-go-on
  ;; The save hook runs before the world is written and the init hook after,
  ;; and the program goes on. The world starts with what the save hook did,
  ;; and runs its init hooks.
  (ensure-directories-exist *directory*)
  (%call-with-hooks
   (lambda ()
     (let ((world (exe:save-the-world (%file "hooks") :toplevel '%events-toplevel)))
       (check (equal *events* '(:init :save)))
       (check (equal (pathname-type world) "mir"))
       (check (equal world (truename (%file "hooks.mir"))))
       (check (eql (%run-world world) 0))
       (delete-file world))))
  ;; Address-hashed tables rebuild across SAVE-THE-WORLD in both the saved
  ;; world (including *INIT-HOOKS*) and the continuing process.
  (let* ((table (make-hash-table :test 'eq))
         (keys (loop :for i :below 32 :collect (cons i (- i))))
         (init-ok nil)
         (hook (lambda ()
                 (setq init-ok (every (lambda (k) (eql (gethash k table) (cdr k))) keys)))))
    (dolist (key keys)
      (setf (gethash key table) (cdr key)))
    (push hook sys:*init-hooks*)
    (unwind-protect
         (let ((world (exe:save-the-world
                       (%file "address-table")
                       :toplevel (lambda ()
                                   (sys:exit :code (cond ((and init-ok
                                                               (every (lambda (k)
                                                                        (eql (gethash k table) (cdr k)))
                                                                      keys))
                                                          0)
                                                         (t 1)))))))
           (check init-ok)
           (check (every (lambda (k) (eql (gethash k table) (cdr k))) keys))
           (check (eql (%run-world world) 0))
           (delete-file world))
      (setq sys:*init-hooks* (remove hook sys:*init-hooks*)))))

(defun %check-packed-tables (package a b)
  (let ((internal (pkg::%package-internal-symbols package))
        (external (pkg::%package-external-symbols package))
        (seen '()))
    (assert (and (pkg::%packed-table-p internal) (pkg::%packed-table-p external)))
    (assert (not (pkg::%packed-table-p (pkg::%package-external-symbols (find-package '#:cl)))))
    (assert (eq a (intern "costarring" package)))
    (assert (eq b (find-symbol "liquid" package)))
    (assert (equal (multiple-value-list (find-symbol "NIL" package)) '(nil :external)))
    (do-symbols (symbol package) (push symbol seen))
    (assert (and (= (length seen) 4) (subsetp (list a b nil t) seen)))
    (assert (eq internal (pkg::%package-internal-symbols package)))
    (ext:without-package-locks
      (assert (unintern a package))
      (assert (not (pkg::%packed-table-p (pkg::%package-internal-symbols package))))
      (assert (eq external (pkg::%package-external-symbols package)))
      (assert (eq b (find-symbol "liquid" package)))
      (export b package)
      (assert (eq (nth-value 1 (find-symbol "liquid" package)) ':external))
      (assert (eq t (find-symbol "T" package))))))

(deftest saved-package-tables
  ;; The two names have the same 32-bit FNV-1a hash.
  (let* ((package (make-package "MISER-INTERNAL/TESTS/PACKED" :use '()))
         (a (intern "costarring" package))
         (b (intern "liquid" package)))
    (unwind-protect
         (progn
           (import '(nil t) package)
           (export '(nil t) package)
           (unintern (intern "GONE" package) package)
           (let* ((original (pkg::%package-internal-symbols package))
                  (world (exe:save-the-world
                          (%file "packed") :toplevel (lambda () (%check-packed-tables package a b)))))
             (check (eq original (pkg::%package-internal-symbols package)))
             (check (eql (%run-world world) 0))
             (delete-file world)))
      (delete-package package))))

(deftest save-without-hooks
  ;; Without RUN-HOOKS, no hook runs while saving, but the world still runs its
  ;; init hooks when it starts.
  (%call-with-hooks
   (lambda ()
     (let ((world (exe:save-the-world (%file "no-hooks") :run-hooks nil
                                                         :toplevel '%events-toplevel)))
       (check (null *events*))
       (check (eql (%run-world world) 1))
       (delete-file world)))))

(deftest saved-worlds-open-sockets
  ;; A world saved with MISER-SOCKET in it can open a socket when it starts. On
  ;; Windows the new process has to start Winsock for itself.
  (require "miser-socket")
  (let ((world (exe:save-the-world (%file "sockets") :toplevel '%socket-toplevel)))
    (check (eql (%run-world world) 0))
    (delete-file world)))

(deftest save-with-a-type-and-a-report
  (let ((world nil))
    (with-output-to-string (*standard-output*)
      (setq world (exe:save-the-world (%file "typed.img") :verbose t)))
    (check (equal (pathname-type world) "img"))
    (check (null (probe-file (%file "typed.img.mir"))))
    (delete-file world)))

(deftest world-save-error-while-threads-run
  ;; Nothing happens: no hook runs and no file is written.
  (require "miser-thread")
  (let ((make-semaphore (find-symbol "MAKE-SEMAPHORE" "MISER-THREAD"))
        (wait-on-semaphore (find-symbol "WAIT-ON-SEMAPHORE" "MISER-THREAD"))
        (signal-semaphore (find-symbol "SIGNAL-SEMAPHORE" "MISER-THREAD"))
        (make-thread (find-symbol "MAKE-THREAD" "MISER-THREAD"))
        (join-thread (find-symbol "JOIN-THREAD" "MISER-THREAD")))
    (%call-with-hooks
     (lambda ()
       (let* ((semaphore (funcall make-semaphore))
              (thread (funcall make-thread (lambda () (funcall wait-on-semaphore semaphore)))))
         (unwind-protect
              (let ((condition (handler-case (progn (exe:save-the-world (%file "threads")) nil)
                                 (exe:world-save-error (condition) condition))))
                (check (typep condition 'exe:world-save-error))
                (check (null *events*))
                (check (null (probe-file (%file "threads.mir")))))
           (funcall signal-semaphore semaphore)
           (funcall join-thread thread)))))))

(deftest world-save-error-when-unwritable
  ;; The init hooks redo what the save hooks undid before the error, and even
  ;; with EXIT true, the program goes on, which a new world checks.
  (%call-with-hooks
   (lambda ()
     (let ((condition (handler-case (progn (exe:save-the-world (%file "missing/world")) nil)
                        (exe:world-save-error (condition) condition))))
       (check (typep condition 'exe:world-save-error))
       (check (equal *events* '(:init :save))))))
  (let ((world (exe:save-the-world (%file "failing") :run-hooks nil
                                                     :toplevel '%failing-save-toplevel)))
    (check (eql (%run-world world) 3))
    (delete-file world)))

(deftest save-releases-ended-threads
  ;; Saving releases the VM's threads of the threads that ended, which the
  ;; process that goes on can still join.
  (require "miser-thread")
  (let* ((ended-sym (find-symbol "*ENDED*" "MISER-INTERNAL/THREADS/THREADS"))
         (thread (funcall (find-symbol "MAKE-THREAD" "MISER-THREAD") (lambda () ':done))))
    (loop :repeat 10000
          :until (member thread (symbol-value ended-sym))
          :do (sleep 0.001))
    (check (member thread (symbol-value ended-sym)))
    (delete-file (exe:save-the-world (%file "ended")))
    (check (null (symbol-value ended-sym)))
    (check (eq (funcall (find-symbol "JOIN-THREAD" "MISER-THREAD") thread) ':done))))

(defun %other-toplevel ()
  "The toplevel of a saved world: exit with status 7."
  (sys:exit :code 7))

(defun %program-name (name)
  "Return the native namestring of the program NAME in the test directory, an
exe file on Windows."
  (native-namestring (%file (cond ((member ':windows *features*)
                                   (concatenate 'string name ".exe"))
                                  (t name)))))

(defun %file-bytes (name)
  (with-open-file (input (parse-native-namestring name) :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length input) :element-type '(unsigned-byte 8))))
      (read-sequence bytes input)
      bytes)))

(deftest sha256-digests
  ;; The SHA-256 primitive, which signs macOS programs, hashes a range of a
  ;; u8-vector or of a string's UTF-8 encoding.
  (flet ((hex (bytes) (format nil "~(~{~2,'0X~}~)" (coerce bytes 'list))))
    (check (string= (hex (%primitive 'sha256 "xabcx" 1 4))
                    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"))
    (check (string= (hex (%primitive 'sha256 (make-array 0 :element-type '(unsigned-byte 8)) 0 0))
                    "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"))))

(deftest worlds-and-programs-take-their-arguments
  ;; The bare VM, which runs these tests, loads foo.mir for the name foo, and
  ;; needs a name. A program, the VM with a world in its file, gets every
  ;; argument, even those that the bare VM would take as its options.
  (let* ((vm (%primitive 'os-executable-path))
         (named (exe:save-the-world (%file "named") :toplevel '%arguments-toplevel))
         (program (%program-name "program")))
    (miser-internal/ext/executables:write-program program (native-namestring named) vm)
    (check (eql (%run vm (native-namestring (%file "named")) "--x" "y") 0))
    (check (eql (%run vm "--x" "y") 1))
    (check (eql (%run program "--x" "y") 0))
    (check (eql (%run program) 5))
    (check (eql (%run program "--control-stack-size" "16" "--x" "y") 6))
    (check (eql (%run program "--version") 6))
    (delete-file named)
    (delete-file (parse-native-namestring program))))

(defvar *depth* 0
  "How deep %DIVE went.")

(defun %dive ()
  (setq *depth* (+ *depth* 1))
  (+ 1 (%dive)))

(defun %depth-toplevel ()
  "The toplevel of a saved world: recurse until the control stack runs out,
write how deep that was to the file that the first argument names, and exit."
  (handler-case (%dive)
    (sys:control-stack-exhausted () nil))
  (with-open-file (stream (parse-native-namestring
                           (car (sys:program-arguments)))
                          :direction ':output :if-exists ':supersede)
    (print *depth* stream))
  (sys:exit :code 0))

(defun %depth (program &rest arguments)
  "Run PROGRAM with ARGUMENTS and the name of a file, to which its world writes
how deep it recursed, and return that depth."
  (let ((file (native-namestring (%file "depth"))))
    (apply '%run program (append arguments (list file)))
    (prog1 (with-open-file (stream (parse-native-namestring file)) (read stream))
      (delete-file (parse-native-namestring file)))))

(deftest worlds-record-their-stack-size
  ;; A world records the size of its main thread's control stack; the bare
  ;; VM's option overrides it, as does RUN-WORLD's.
  (let* ((vm (%primitive 'os-executable-path))
         (small (exe:save-the-world (%file "small") :toplevel '%depth-toplevel
                                                    :control-stack-size 4))
         (large (exe:save-the-world (%file "large") :toplevel '%depth-toplevel
                                                    :control-stack-size 16))
         (program (%program-name "small-program"))
         (shallow (%depth vm (native-namestring small)))
         (deep (%depth vm (native-namestring large))))
    (miser-internal/ext/executables:write-program program (native-namestring small) vm)
    (check (> deep (* 3 shallow)))
    (check (< (abs (- (%depth program) shallow)) (floor shallow 10)))
    (check (> (%depth vm "--control-stack-size" "16" (native-namestring small)) (* 3 shallow)))
    (dolist (size (if (= 4 miser-internal/kernel/system:*pointer-bytes*) '(0 2048) '(0)))
      (check (handler-case (progn (exe:save-the-world (%file "bad") :control-stack-size size) nil)
               (type-error (c)
                 (and (eql size (type-error-datum c))
                      (not (typep size (type-error-expected-type c))))))))
    (delete-file small)
    (delete-file large)
    (delete-file (parse-native-namestring program))))

(defun %run-world-toplevel ()
  "The toplevel of a saved world: run the world that the first argument names,
with the rest of the arguments, and a control stack of 16 megabytes."
  (let ((arguments (sys:program-arguments)))
    (exe:run-world (parse-native-namestring (car arguments)) :arguments (cdr arguments)
                                                             :control-stack-size 16)))

(defun %run-temporary-world-toplevel ()
  "Run a temporary copy of the world named by the first argument."
  (let* ((arguments (sys:program-arguments))
         (bytes (%file-bytes (first arguments)))
         (last (1- (length bytes))))
    (with-open-stream (file (sys:open-temporary-file :element-type '(unsigned-byte 8)))
      ;; Leave the last byte buffered and the stream positioned at EOF.
      (write-sequence bytes file :end last)
      (write-byte (aref bytes last) file)
      (exe:run-world file :arguments (rest arguments) :control-stack-size 16))))

(defun %rejects-world-p (file)
  (handler-case (progn (exe:run-world file) nil)
    (exe:world-run-error () t)))

(defun %reopen-toplevel ()
  "Restart this world from an open file and check that its name survives."
  (let ((name (second sys:*command-line*))
        (arguments (sys:program-arguments)))
    (cond ((equal arguments '("reopen"))
           (with-open-file (file (parse-native-namestring name) :element-type '(unsigned-byte 8))
             (read-byte file)
             (exe:run-world file :arguments (list name))))
          (t (assert (equal arguments (list name)))))))

(deftest running-an-open-named-world
  (let ((world (exe:save-the-world (%file "reopen") :toplevel '%reopen-toplevel)))
    (check (eql (%run (%primitive 'os-executable-path) (native-namestring world) "reopen") 0))
    (delete-file world))
  ;; A stream opened with :SUPERSEDE or :RENAME-AND-DELETE must be closed
  ;; before RUN-WORLD so its staged replacement is not stranded.
  (let* ((replacement (exe:save-the-world (%file "replacement") :toplevel '%other-toplevel))
         (target (exe:save-the-world (%file "superseded")))
         (bytes (%file-bytes (native-namestring replacement)))
         (hook-ran nil))
    (let ((sys:*exit-hooks* (list (lambda () (setq hook-ran t)))))
      (with-open-file (file target :direction ':io :element-type '(unsigned-byte 8)
                                   :if-exists ':supersede)
        (write-sequence bytes file)
        (check (%rejects-world-p file))
        (let ((*staged-synonym* file))
          (declare (special *staged-synonym*))
          (check (%rejects-world-p (make-synonym-stream '*staged-synonym*))))
        (check (not (equalp (%file-bytes (native-namestring target)) bytes))))
      (check (equalp (%file-bytes (native-namestring target)) bytes))
      (with-open-file (file target :direction ':output :element-type '(unsigned-byte 8)
                                   :if-exists ':supersede)
        (write-sequence bytes file)
        (check (%rejects-world-p file)))
      (with-open-file (file replacement :element-type '(unsigned-byte 8))
        (check (handler-case
                   (progn (exe:run-world file :arguments (list (string (code-char 0))))
                          nil)
                 (exe:world-run-error () t)))))
    (check (not hook-ran))
    (delete-file replacement)
    (delete-file target)))

(defun %check-temporary-world-failure (bytes)
  ;; A failed check must leave the stream open and at its old position,
  ;; even if a hook changed the world after the first check.
  (with-open-stream (file (sys:open-temporary-file :element-type '(unsigned-byte 8)))
    (write-byte 0 file)
    (check (%rejects-world-p file))
    (check (eql (file-position file) 1))
    (file-position file ':start)
    (write-sequence bytes file)
    (let ((sys:*exit-hooks* (list (lambda ()
                                    (file-position file ':start)
                                    (write-byte 0 file)))))
      (check (%rejects-world-p file)))
    (check (eql (file-position file) 1))
    (file-position file ':start)
    (check (zerop (read-byte file)))
    ;; A check must preserve both the read-ahead buffer and its position.
    (check (%rejects-world-p file))
    (check (eql (file-position file) 1))
    (check (= (read-byte file) (aref bytes 1)))))

(defun %file-with-word (from to index word)
  "Copy the file whose native namestring is FROM to TO with its little-endian
word INDEX, such as 1, an image header's ABI fingerprint, replaced by WORD."
  (let ((bytes (%file-bytes from)))
    (dotimes (i 8)
      (setf (aref bytes (+ (* 8 index) i)) (ldb (byte 8 (* 8 i)) word)))
    (with-open-file (output to :direction ':output :element-type '(unsigned-byte 8)
                               :if-exists ':supersede)
      (write-sequence bytes output))
    to))

(deftest running-another-world
  ;; RUN-WORLD replaces the world with another, with new arguments; the default
  ;; world calls it for a FILE that is a world. It leaves the program as it was if it cannot run
  ;; the world: if there is none, or if it is built for another VM.
  (let* ((vm (%primitive 'os-executable-path))
         (named (native-namestring (exe:save-the-world (%file "named")
                                                       :toplevel '%arguments-toplevel)))
         (small (native-namestring (exe:save-the-world (%file "small")
                                                       :toplevel '%depth-toplevel
                                                       :control-stack-size 4)))
         (repl (native-namestring (exe:save-the-world (%file "repl"))))
         (runner (native-namestring (exe:save-the-world (%file "runner")
                                                        :toplevel '%run-world-toplevel)))
         (temporary (native-namestring
                     (exe:save-the-world (%file "temporary") :toplevel '%run-temporary-world-toplevel)))
         (alien (%file-with-word named (%file "alien.mir")
                                 1 12345)))
    (check (eql (%run vm runner named "--x" "y") 0))
    (check (eql (%run vm repl named "--x" "y") 0))
    (check (> (%depth vm runner small) (* 3 (%depth vm small))))
    ;; Switch into a temporary world, then out of it to a named one.
    (check (eql (%run vm temporary runner named "--x" "y") 0))
    (check (> (%depth vm temporary small) (* 3 (%depth vm small))))
    (check (%rejects-world-p *standard-input*))
    (let ((*standard-output* *trace-output*))
      (check (%rejects-world-p (%file "missing"))))
    (check (%rejects-world-p (%file "missing")))
    (check (%rejects-world-p alien))
    ;; If a hook closes an open world file, do not reopen it by name.
    (with-open-file (file (parse-native-namestring named) :element-type '(unsigned-byte 8))
      (let ((sys:*exit-hooks* (list (lambda () (close file)))))
        (check (%rejects-world-p file))
        (check (not (open-stream-p file)))))
    ;; A world cut short, or whose object segment is damaged, is rejected.
    (let* ((bytes (%file-bytes named))
           (objects-word (let ((w 0))
                           (dotimes (i 8 w)
                             (setq w (logior w (ash (aref bytes (+ 24 i)) (* 8 i))))))))
      (%check-temporary-world-failure bytes)
      (with-open-file (output (%file "short.mir") :direction ':output
                                                  :element-type '(unsigned-byte 8)
                                                  :if-exists ':supersede)
        (write-sequence bytes output :end (floor (length bytes) 2)))
      (check (%rejects-world-p (%file "short.mir")))
      (delete-file (%file "short.mir"))
      (let ((damaged (%file-with-word named (%file "damaged.mir") (floor objects-word 8) 255))
            (hook-ran nil))
        (let ((sys:*exit-hooks* (list (lambda () (setq hook-ran t)))))
          (check (%rejects-world-p damaged)))
        (check (not hook-ran))
        (delete-file damaged)))
    (dolist (file (list named small repl runner temporary))
      (delete-file (parse-native-namestring file)))
    (delete-file alien)))

(deftest running-a-world-after-threads-end
  ;; A thread that has ended, even if no one joined it, lets a world run.
  (require "miser-thread")
  (let ((thread (funcall (find-symbol "MAKE-THREAD" "MISER-THREAD") (lambda () ':done)))
        (alive-p (find-symbol "THREAD-ALIVE-P" "MISER-THREAD"))
        (yield (find-symbol "THREAD-YIELD" "MISER-THREAD")))
    (loop :while (funcall alive-p thread)
          :do (funcall yield))
    (check (null (funcall miser-internal/kernel/system:*other-threads-hook*)))
    (check (null (%primitive 'run-world "build/test.mir" nil #() nil nil)))))
(defun %no-sources-toplevel ()
  "Verify source locations are stripped while docstrings and lambda lists remain."
  (sys:exit :code (cond ((and (null (miser-ext:definition-source 'car))
                              (stringp (documentation 'car 'function))
                              (nth-value 1 (miser-ext:function-lambda-list 'car)))
                         0)
                        (t 1))))

(deftest stripping-needs-exit
  ;; Stripping that leaves the program unable to go on needs EXIT true, and
  ;; signals an error, having done nothing, without it. Stripping only source
  ;; locations, debug info, and MISER-EXE, which are put back, lets the program
  ;; go on.
  (check (handler-case (progn (exe:save-the-world (%file "stripped") :level 2) nil)
           (error () t)))
  (check (null (probe-file (%file "stripped.mir"))))
  (check (fboundp 'compile))
  (let ((world (exe:save-the-world (%file "no-sources") :keep-source-locations nil
                                                        :toplevel '%no-sources-toplevel)))
    (check (equal (miser-ext:definition-source 'car) "src/kernel/lists.lisp"))
    (check (eql (%run-world world) 0))
    (delete-file world))
  (let ((world (exe:save-the-world (%file "light") :level 2 :keep-compiler t
                                                   :keep-debugger t :keep-documentation t
                                                   :toplevel '%other-toplevel)))
    (check (fboundp 'exe:save-the-world))
    (check (eql (%run-world world) 7))
    (delete-file world)))

(deftest programs-leave-out-their-vms-worlds
  ;; A program made from the VM of a program that holds a world is the same as
  ;; one made from the bare VM: only the VM is copied. Give both programs the
  ;; same basename because the Mach-O code signature includes it.
  (let* ((vm (%primitive 'os-executable-path))
         (world (native-namestring (exe:save-the-world (%file "inner") :toplevel '%other-toplevel)))
         (holder (%program-name "holder"))
         (from-vm (%program-name "from-vm/program"))
         (from-holder (%program-name "from-holder/program")))
    (ensure-directories-exist (parse-native-namestring from-vm))
    (ensure-directories-exist (parse-native-namestring from-holder))
    (miser-internal/ext/executables:write-program holder world vm)
    (miser-internal/ext/executables:write-program from-vm world vm)
    (miser-internal/ext/executables:write-program from-holder world holder)
    (check (> (length (%file-bytes holder)) (length (%file-bytes vm))))
    (let ((direct (%file-bytes from-vm))
          (indirect (%file-bytes from-holder)))
      (check (= (length direct) (length indirect)))
      (check (null (mismatch direct indirect))))
    (check (eql (%run from-holder) 7))
    (dolist (file (list world holder from-vm from-holder))
      (delete-file (parse-native-namestring file)))))

(defun %macho-stub (path)
  "Write a minimal 64-bit Mach-O file with __TEXT, __MISER/__miser, and
__LINKEDIT segments to PATH, and return PATH."
  (let ((bytes (make-array 81920 :element-type '(unsigned-byte 8) :initial-element 0)))
    (labels ((put (offset size value)
               (dotimes (i size)
                 (setf (aref bytes (+ offset i)) (ldb (byte 8 (* 8 i)) value))))
             (put-name (offset text)
               (dotimes (i (length text))
                 (setf (aref bytes (+ offset i)) (char-code (char text i))))))
      (put 0 4 #xFEEDFACF)
      (put 16 4 3)
      (put 20 4 296)
      ;; __TEXT at 32 (72 bytes).
      (put 32 4 #x19)
      (put 36 4 72)
      (put-name 40 "__TEXT")
      (put 64 8 16384)
      (put 80 8 16384)
      ;; __MISER at 104 (152 bytes, 1 section __miser).
      (put 104 4 #x19)
      (put 108 4 152)
      (put-name 112 "__MISER")
      (put 136 8 16384)
      (put 144 8 65536)
      (put 152 8 16384)
      (put 168 4 1)
      (put-name 176 "__miser")
      (put-name 192 "__MISER")
      (put 224 4 65536)
      ;; __LINKEDIT at 256 (72 bytes).
      (put 256 4 #x19)
      (put 260 4 72)
      (put-name 264 "__LINKEDIT")
      (put 296 8 81920))
    (with-open-file (stream (parse-native-namestring path)
                            :direction ':output :element-type '(unsigned-byte 8)
                            :if-exists ':supersede)
      (write-sequence bytes stream))
    path))

(defun %u64 (bytes offset)
  (let ((value 0))
    (dotimes (i 8 value)
      (setq value (logior value (ash (aref bytes (+ offset i)) (* 8 i)))))))

(deftest write-program-rebases-for-container
  ;; WRITE-PROGRAM rebases the embedded image to 1 TB for Mach-O and back to
  ;; 64 GB for non-Mach-O containers.
  (let* ((vm (%primitive 'os-executable-path))
         (world (native-namestring (exe:save-the-world (%file "rebase-src") :toplevel '%other-toplevel)))
         (world-length (length (%file-bytes world)))
         (stub (%macho-stub (native-namestring (%file "macho-stub"))))
         (macho (native-namestring (%file "macho-program")))
         (rebased (native-namestring (%file "rebased.mir")))
         (plain-stub (native-namestring (%file "plain-stub")))
         (plain (native-namestring (%file "plain-program")))
         (native (%program-name "rebased-native")))
    (with-open-file (stream (parse-native-namestring plain-stub)
                            :direction ':output :element-type '(unsigned-byte 8)
                            :if-exists ':supersede)
      (write-sequence #(1 2 3 4) stream))
    (miser-internal/ext/executables:write-program macho world stub)
    (let ((macho-bytes (%file-bytes macho)))
      (check (= (%u64 macho-bytes (+ 65536 16))
                miser-internal/ext/executables::+macos-image-base+))
      (with-open-file (stream (parse-native-namestring rebased)
                              :direction ':output :element-type '(unsigned-byte 8)
                              :if-exists ':supersede)
        (write-sequence macho-bytes stream :start 65536 :end (+ 65536 world-length))))
    (miser-internal/ext/executables:write-program plain rebased plain-stub)
    (check (= (%u64 (%file-bytes plain) (+ 65536 16))
              miser-internal/ext/executables::+image-base+))
    (miser-internal/ext/executables:write-program native rebased vm)
    (check (eql (%run native) 7))
    (dolist (file (list world stub macho rebased plain-stub plain native))
      (delete-file (parse-native-namestring file)))))
