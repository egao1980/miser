(let ((r (handler-bind ((warning #'muffle-warning)) (load "shapes.tape"))))(declare (ignore r)))
(let* ((env (lambda (n d) (let ((e (miser-sys:getenv n))) (if e (read-from-string e) d)))))
  (with-open-file (o (miser-sys:getenv "SH_OUT") :direction :output :if-exists :supersede)
    (format t "~&~a~%" (funcall (find-symbol "RUN" :call-shapes) :step (funcall env "SH_STEP" 1) :offset (funcall env "SH_OFF" 0) :times (funcall env "SH_TIMES" 40) :output o))))
