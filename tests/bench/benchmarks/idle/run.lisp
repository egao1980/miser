(progn
  ;; Miser's heap has no generations; :FULL T also traces the mapped world.
  (dotimes (i 2)
    #+miser (miser-ext:gc)
    #+sbcl (sb-ext:gc :full t)
    #+ccl (ccl:gc)
    #+clisp (ext:gc)
    #+ecl (ext:gc t))
  (format t "~&~%BENCH-IDLE ~A~%" (lisp-implementation-version))
  (finish-output)
  (values))
