;;;; Report the files that make up the running Lisp and ECL's C compiler.

(defun miser-bench-mapped-library (name)
  (with-open-file (in "/proc/self/maps")
    (loop for line = (read-line in nil)
          for slash = (and line (position #\/ line))
          while line
          when (and slash (search name line))
            return (subseq line slash))))

(dolist (file (list #+(or miser ecl) "/proc/self/exe"
                    #+sbcl sb-ext:*runtime-pathname*
                    #+sbcl sb-ext:*core-pathname*
                    #+ccl (ccl::kernel-path)
                    #+ccl ccl::*heap-image-name*
                    #+clisp (aref (ext:argv) 0)
                    #+clisp (aref (ext:argv) (1+ (position "-M" (ext:argv) :test #'string=)))
                    #+ecl (miser-bench-mapped-library "libecl")))
  (format t "~&BENCH-FILE ~A~%" (truename file)))

#+ecl (require 'cmp)
#+ecl (format t "~&BENCH-CC ~A~%" c::*cc*)
(finish-output)
