;;;; Build build/test.mir: the cold world with the Lisp tests of tests/lisp/.
;;;;
;;;; Run as: sbcl --script tests/lisp/build.lisp
;;;; then:   build/miser-vm --control-stack-size 16 build/test.mir
;;;;
;;;; The small stack keeps the test of stack exhaustion cheap.
;;;;
;;;; The tests are cross-compiled after the target files of the build:
;;;; harness.lisp first, then the other files of this directory in order of
;;;; their names. The world's last action calls the harness's RUN-TESTS.

(defpackage #:miser-internal/tests/lisp/build
  (:use #:cl))

(in-package #:miser-internal/tests/lisp/build)

(defparameter *root*
  (truename (merge-pathnames "../../" (make-pathname :name nil :type nil :version nil
                                                     :defaults *load-truename*))))

(load (merge-pathnames "src/build-order.lisp" *root*))
(load (merge-pathnames "src/bootstrap/host.lisp" *root*))
(funcall (find-symbol "LOAD-CROSS-COMPILER" '#:miser-internal/bootstrap/host) *root*)

(defun %symbol (name package)
  (or (find-symbol name package) (error "No symbol ~A in ~A." name package)))

(defun %test-files ()
  (let ((directory (merge-pathnames "tests/lisp/" *root*)))
    (cons (merge-pathnames "harness.lisp" directory)
          (sort (remove-if (lambda (path) (member (pathname-name path)
                                                  '("harness" "build" "threads-suite" "fibers-suite")
                                                  :test 'string=))
                           (directory (merge-pathnames "*.lisp" directory)))
                'string< :key 'namestring))))

(defun %concatenate-files (output inputs)
  (ensure-directories-exist output)
  (with-open-file (out output :direction ':output :element-type '(unsigned-byte 8)
                              :if-exists ':supersede)
    (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8))))
      (dolist (input inputs output)
        (with-open-file (in input :element-type '(unsigned-byte 8))
          (loop :for count := (read-sequence buffer in)
                :while (plusp count)
                :do (write-sequence buffer out :end count)))))))

(defun %build-module (build name &rest relative-sources)
  (let* ((sources (mapcar (lambda (path) (merge-pathnames path *root*)) relative-sources))
         (output (merge-pathnames (format nil "build/modules/~A.tape" name) *root*)))
    (load (first sources))
    (let ((tapes (funcall (%symbol "CROSS-COMPILE-FILES" build) sources :root *root*)))
      (%concatenate-files output tapes)
      (format t "~&; wrote build/modules/~A.tape~%" name))))

(handler-case
    (let* ((build '#:miser-internal/bootstrap/build)
           (tapes (append (funcall (%symbol "CROSS-COMPILE" build) :root *root*)
                          (funcall (%symbol "CROSS-COMPILE-FILES" build) (%test-files)
                                   :root *root*))))
      (funcall (%symbol "BUILD-WORLD" build)
               :root *root* :output (merge-pathnames "build/test.mir" *root*) :tapes tapes
               :operations (list (list ':call (%symbol "RUN-TESTS" '#:miser-internal/tests/lisp/harness))))
      (format t "~&; wrote build/test.mir~%")
      (%build-module build "miser-gray" "src/ext/miser-gray.lisp" "src/gray/streams.lisp")
      (%build-module build "miser-thread" "src/ext/miser-thread.lisp" "src/threads/threads.lisp")
      (%build-module build "miser-fiber" "src/ext/miser-fiber.lisp" "src/threads/fibers.lisp")
      (%build-module build "miser-concurrency" "src/ext/miser-concurrency.lisp" "src/concurrency/mailbox.lisp")
      (%build-module build "miser-ffi" "src/ext/miser-ffi.lisp" "src/ext/ffi.lisp")
      (%build-module build "miser-socket" "src/ext/miser-socket.lisp"
                     "src/sockets/conditions.lisp" "src/sockets/addresses.lisp"
                     "src/sockets/sockets.lisp")
      (%build-module build "miser-term" "src/ext/miser-term.lisp" "src/term/term.lisp"))
  (error (condition)
    (format *error-output* "~&error: ~A~%" condition)
    (funcall (find-symbol "EXIT" '#:sb-ext) :code 1 :abort t)))
