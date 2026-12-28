;;;; Generated calls of many shapes. The transcript must be the same with and
;;;; without native code, and with native calls undone at any point.

(defpackage #:call-shapes (:use #:cl))
(in-package #:call-shapes)

(defvar *times* 40)
(defvar *out* *standard-output*)
(defvar *lines* 0)

;;;; What is called

(defclass a () ((s :initarg :s :initform 's-of-a :accessor slot)))
(defclass b (a) ())
(defclass c (a) ())
(defclass d (a) ())
(defclass e (b c) ())
(defclass other () ())
(defstruct thing)
(defvar *a* (make-instance 'a)) (defvar *b* (make-instance 'b)) (defvar *c* (make-instance 'c))
(defvar *d* (make-instance 'd)) (defvar *e* (make-instance 'e)) (defvar *other* (make-instance 'other))
(defvar *one* (make-instance 'a)) (defvar *structure* (make-thing))
(defvar *log* '())
(defvar *first* nil "The first argument in place of a number, if not NIL.")
(defvar *kinds* (list #'car #\c (make-array 3 :element-type 'character :fill-pointer 2 :initial-element #\z)
                      (make-array 3 :element-type 'character :initial-element #\y) 1.5 1.5d0 1/2 'symbol nil '(1)
                      (make-array '(2 2) :initial-element 0) (make-thing) (find-class 'a) (expt 10 30) #'print-object *standard-output*))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *lambda-lists*
    ;; name, required parameters, the rest of the lambda list, the variables in it
    '((none () () ())
      (one (x) () ())
      (two (x y) () ())
      (three (x y z) () ())
      (optional (x) (&optional p (q 'q-default)) (p q))
      (rest (x) (&rest r) (r))
      (key (x) (&key p (q 'q-default) r s u) (p q r s u))
      (open-key (x) (&key p (q 'q-default) &allow-other-keys) (p q))
      (two-key (x y) (&key p (q (list y))) (p q))
      (rest-key (x) (&rest r &key p q &allow-other-keys) (r p q))
      (optional-rest (x) (&optional p &rest r) (p r)))))

(defmacro define-callees ()
  `(progn
     ,@(loop :for (name required further variables) :in *lambda-lists*
             :for generics := (list (intern (format nil "G-~A" name)) (intern (format nil "E-~A" name)))
             :for function := (intern (format nil "F-~A" name))
             :for bare := (loop :for p :in further :collect (if (consp p) (first p) p))
             :for all := (append required variables)
             :collect `(defun ,function (,@required ,@further) (list ',name ,@all))
             :append
             (loop :for generic :in generics :for eqlp :in '(nil t) :collect `(defgeneric ,generic (,@required ,@bare)) :append
             (flet ((method (qualifiers specializers tag &optional next)
                      `(defmethod ,generic ,@qualifiers
                           (,@(loop :for p :in required :for i :from 0
                                    :collect (if (nth i specializers) `(,p ,(nth i specializers)) p))
                            ,@further)
                         ,@(when qualifiers `((push (list ',tag ,@all) *log*)))
                         ,(cond ((equal qualifiers '(:around)) `(list ',tag (call-next-method)))
                                (next `(list ',tag ,@all (next-method-p) (call-next-method)))
                                (t `(list ',tag ,@all (next-method-p)))))))
               (if (null required)
                   (list (method '() '() 'plain))
                   `(,(method '() '(a) 'of-a)
                     ,(method '() '(b) 'of-b t)
                     ,(method '(:before) '(c) 'before-c)
                     ,(method '(:after) '(c) 'after-c)
                     ,(method '(:around) '(d) 'around-d)
                     ,(method '() '(integer) 'of-integer)
                     ,(method '() '(thing) 'of-thing)
                     ,@(when eqlp (list (method '() '((eql *one*)) 'of-one t)))
                     ,@(when (and (rest required) (not (eq name 'three)))
                         (list (method '() '(a integer) 'of-a-integer t))))))))))
(define-callees)
(defun f-slot (x) (list 'f-slot x))
(defun (setf f-slot) (v x) (list 'set-f-slot v x))

;;;; How it is called

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *reaches* '(global register symbol sharp local closed apply values))

  (defun call-form (reach name arguments)
    "A call of the function called NAME, or of what is in the vector V."
    (ecase reach
      (global (if (consp name)
                  `(let ((new ,(first arguments))) (funcall #',name new ,@(rest arguments)))
                  `(,name ,@arguments)))
      (register `(funcall (svref v 0) ,@arguments))
      (symbol (if (consp name) `(funcall (fdefinition ',name) ,@arguments) `(funcall ',name ,@arguments)))
      (sharp `(funcall #',name ,@arguments))
      (local `(let ((f (svref v 0))) (setq f (if v f nil)) (funcall f ,@arguments)))
      (closed `(funcall closed ,@arguments))
      (apply `(apply (svref v 0) ,@(butlast arguments) (list ,@(last arguments))))
      (values `(multiple-value-call (svref v 0) (values ,@arguments)))))

  (defun arguments (required further n)
    "N arguments: variables, but the names of keywords are constant."
    (loop :with keys := '(:p :q :r :s :u :p :w)
          :for i :below n
          :collect (if (and (member '&key further) (>= i required) (evenp (- i required)))
                       (pop keys)
                       (nth i '(x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13)))))

  (defun site (reach name arguments tail frame)
    "A function of the list of the other arguments and the vector."
    (let* ((variables (remove-if #'keywordp arguments))
           (call (call-form reach name arguments))
           (locals (loop :for i :below 24 :collect (intern (format nil "L~D" i))))
           (order (ecase frame
                    ;; The arguments are in place already, and the vector follows.
                    (small `(,@variables v))
                    (moved `(v ,@(reverse variables)))
                    (large `(v ,@variables))))
           (body (cond ((not (eq frame 'large)) (if tail call `(let ((r ,call)) (list r v))))
                       (t `(let* ,(loop :for l :in locals :for i :from 0
                                        :collect `(,l (svref v ,(+ 1 (mod i 3)))))
                             ,(if tail
                                  `(progn (when (eq ,(first locals) 'never) (print (list ,@locals))) ,call)
                                  `(let ((r ,call)) (list r (list ,@locals))))))))
           (inner `(lambda (,@order) (declare (ignorable v)) ,body)))
      `(lambda (values v)
         (declare (ignorable values))
         (let ,(loop :for x :in variables :collect `(,x (pop values)))
           ,(if (eq reach 'closed)
                `(let ((closed 'unset))
                   (setq closed (svref v 0))
                   (funcall ,inner ,@order))
                `(funcall (the function (load-time-value ,inner)) ,@order))))))

  (defun sites (callees)
    "A list of (label object-position function-name count site)."
    (loop :for (name required further position limit) :in callees
          :append
          (loop :for n :from 0 :to limit
                :append
                (loop :for reach :in *reaches*
                      :append
                      (loop :for tail :in '(t nil)
                            :append
                            (loop :for frame :in '(small moved large)
                                  :unless (or (and (= n 0) (member reach '(apply)))
                                              (and (consp name) (eq reach 'global) (= n 0)))
                                    :collect (list (list name n reach (if tail 'tail 'call) frame)
                                                   position name n
                                                   (site reach name (arguments required further n) tail frame)))))))))

(defmacro define-sites (variable &rest callees)
  `(progn
     (defvar ,variable '())
     ,@(loop :for (label position name n site) :in (sites callees)
             :collect `(push (list ',label ,position ',name ,n ,site) ,variable))
     (setq ,variable (nreverse ,variable))))

(defmacro define-all-sites ()
  `(progn
     (define-sites *generic-sites*
       ,@(loop :for (name required further) :in *lambda-lists*
               :collect (list (intern (format nil "G-~A" name)) (length required) further 0
                              (if (or further (null required)) 10 (+ 2 (length required)))))
       (e-one 1 () 0 2) (e-key 1 (&key p (q 'q-default) r s u) 0 7) (e-two 2 () 0 3)
       (slot 1 () 0 3)
       ((setf slot) 2 () 1 3))
     (define-sites *function-sites*
       ,@(loop :for (name required further) :in *lambda-lists*
               :collect (list (intern (format nil "F-~A" name)) (length required) further 0
                              (if (member name '(rest key rest-key)) 13 6))))))
(define-all-sites)

;;;; What happens at a site

(defun show (x)
  "X as text without addresses."
  (typecase x
    (cons (format nil "(~{~A~^ ~}~@[ . ~A~])" (loop :for l := x :then (cdr l) :while (consp l) :collect (show (car l)))
                  (let ((end (cdr (last x)))) (and end (show end)))))
    ((or symbol number character string) (prin1-to-string x))
    (thing "#S")
    (vector "#V")
    (function "#F")
    (standard-object (format nil "#~A" (class-name (class-of x))))
    (t (format nil "#~A" (type-of x)))))

(defun result (function values v)
  (let ((*log* '()))
    (let ((r (handler-case (multiple-value-list (funcall function values v))
               (error (e) (list 'error (class-name (class-of e))
                                (if (typep e 'type-error)
                                    (list (type-error-datum e) (princ-to-string (type-error-expected-type e)))
                                    (if (typep e 'cell-error) (cell-error-name e) nil)))))))
      (if *log* (list r (reverse *log*)) r))))

(defun note (label step r)
  (incf *lines*)
  (format *out* "~A ~A: ~A~%" label step (show r)))

(defun repeat (label step function objects position count v &optional (times *times*))
  "Call FUNCTION many times, and write each result that differs from the last for the same object."
  (let ((seen (make-list (length objects) :initial-element 'unseen)))
    (dotimes (i times)
      (loop :for object :in objects
            :for cell :on seen
            :for k :from 0
            :do (let* ((values (loop :for j :below 14 :collect (cond ((= j position) object)
                                                                    ((and (= j 0) *first*) *first*)
                                                                    (t (* 10 (+ j 1))))))
                       (r (result function values v)))
                  (unless (equal r (car cell))
                    (unless (eq (car cell) 'unseen) (note label (list step k 'then) (car cell)))
                    (note label (list step k (if (eq (car cell) 'unseen) 'first i)) r)
                    (setf (car cell) r)))))
    count))

(defun mop-required (generic)
  (miser-mop:generic-function-argument-precedence-order generic))

(defun visit (site)
  (destructuring-bind (label position name n function) site
    (declare (ignorable n))
    (let* ((original (fdefinition name))
           (generic (typep original 'generic-function))
           (v (vector original 'l1 'l2 'l3)))
      ;; The variables skip the constant keywords, but come in order.
      (flet ((go-on (step objects &optional (times *times*))
               (repeat label step function objects position n v times))
             (put (f) (setf (svref v 0) f) (when (functionp f) (setf (fdefinition name) f))))
        (go-on 'warm (list *a*))
        (when generic
          (go-on 'classes (list *a* *b* *c* *d* *e*))
          (go-on 'eql (list *one* *a*))
          (go-on 'built-in (list 5 *structure* *a* (expt 10 30)))
          (go-on 'inapplicable (list "text" *a* nil *other*) 6)
          (go-on 'kinds *kinds* 12)
          (when (and (= position 0) (rest (mop-required original)))
            (let ((*first* *a*))
              (repeat label 'second function (list* *a* *b* 3 *kinds*) 1 n v 16)))
          (let ((method (redefinition name)))
            (when method
              (let ((old (first method)) (new (second method)))
                (add-method original new)
                (go-on 'redefined (list *a* *b*))
                (add-method original old)
                (go-on 'again (list *a* *b*))
                (remove-method original old)
                (go-on 'removed (list *a* *b*) 6)
                (add-method original old)
                (go-on 'added (list *a*))
                ;; A method without native code, so that a call finds it and then goes the slow way.
                (eval (third method))
                (go-on 'fresh (list *a* *b*))
                ;; One too short to get any.
                (eval (fourth method))
                (go-on 'tiny (list *a* *b*))
                (add-method original old)))))
        (put (lambda (&rest l) (cons 'plain l)))
        (go-on 'function (list *a*))
        (put original)
        (go-on 'back (list *a*))
        (setf (svref v 0) nil)
        (go-on 'nil (list *a*) 4)
        (setf (svref v 0) 5)
        (go-on 'number (list *a*) 4)
        (put original)
        (go-on 'end (list *b* *a*))))))

(defvar *redefinitions* (make-hash-table :test 'equal))
(defun redefinition (name) (gethash name *redefinitions*))
(defmacro define-redefinitions ()
  "For each generic function: the method for the class A, another one, and definitions of new ones."
  `(progn
     ,@(loop :for (name required further variables) :in *lambda-lists*
             :for bare := (loop :for p :in further :collect (if (consp p) (first p) p))
             :when required
               :append
               (loop :for family :in '("G" "E")
                     :for generic := (intern (format nil "~A-~A" family name))
                     :for spare := (intern (format nil "~A-SPARE-~A" family name))
                     :for lambda-list := `((x a) ,@(rest required) ,@further)
                     :collect `(defgeneric ,spare (,@required ,@bare))
                     :collect
                     `(let ((other (defmethod ,spare ,lambda-list (list 'redefined ,@required ,@variables)))
                            (old (find-method #',generic '()
                                              (list (find-class 'a) ,@(loop :for nil :in (rest required)
                                                                            :collect '(find-class 't))))))
                        (remove-method #',spare other)
                        (setf (gethash ',generic *redefinitions*)
                              (list old other
                                    '(defmethod ,generic ,lambda-list (list 'fresh ,@required ,@variables))
                                    '(defmethod ,generic ,lambda-list ,@(rest required) x))))))))
(define-redefinitions)

;;;; Making instances

(defclass plain () ((p :initarg :p :initform 'p-form :reader p) (q :initarg :q :initform (list 'q-form)) (r :initarg :r) (s :initarg :s :initarg :u :initform nil)))
(defclass with-after (plain) ((seen :initform nil)))
(defmethod initialize-instance :after ((o with-after) &rest l &key p (q 'q-after) w) (push (list 'after l p q w) *log*))
(defclass with-shared (plain) ())
(defmethod shared-initialize :after ((o with-shared) names &key p r) (push (list 'shared names p r) *log*))
(defclass with-before (plain) ())
(defmethod initialize-instance :before ((o with-before) &key p &allow-other-keys) (push (list 'before p (slot-boundp o 'p)) *log*))
(defclass with-around (plain) ())
(defmethod initialize-instance :around ((o with-around) &rest l &key p) (push (list 'around p) *log*) (apply #'call-next-method o :r 'from-around l))
(defclass with-primary (plain) ())
(defmethod initialize-instance ((o with-primary) &key r x) (push (list 'primary r x) *log*) (call-next-method))
(defclass with-defaults (plain) () (:default-initargs :q (progn (push 'default *log*) 'q-default) :u 7))
(defclass with-both (with-after with-defaults with-shared) ())

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *makes* '(plain with-after with-shared with-before with-around with-primary with-defaults with-both unknown-class))
  (defparameter *initargs*
    '(() (:p) (:p x1) (:q x1) (:u x1 :s x2) (:p x1 :q x2) (:p x1 :p x2) (:p x1 :w x2) (:p x1 :q x2 :r x3) (:p x1 :q x2 :r)
      (:p x1 :q x2 :r x3 :s x4) (:p x1 :q x2 :r x3 :s x4 :u x5) (:s x1 :r x2 :q x3 :p x4 :u x5 :p x6) (:p x1 :w x2 :allow-other-keys x7)
      (:p x1 :q x2 :r x3 :s x4 :u x5 :p x6 :q x7 :r x8) (:p x1 :q x2 :r x3 :s x4 :u x5 :p x6 :q x7 :r x8 :s x9) (:x x1) (x1 x2))))
(defmacro define-makes ()
  `(progn (defvar *make-sites* '())
          ,@(loop :for class :in *makes*
                  :append (loop :for initargs :in *initargs* :for i :from 0
                                :append (loop :for variable :in '(nil t)
                                              :append (loop :for tail :in '(t nil)
                                                            :for call := `(make-instance ,(if variable 'class `',class) ,@initargs)
                                                            :collect `(push (list '(make ,class ,i ,(if variable 'variable 'constant) ,(if tail 'tail 'call)) ',class
                                                                                  (lambda (class x1 x2 x3 x4 x5 x6 x7 x8 x9)
                                                                                    (declare (ignorable class x1 x2 x3 x4 x5 x6 x7 x8 x9))
                                                                                    ,(if tail call `(let ((r ,call)) (list r)))))
                                                                            *make-sites*)))))
          (setq *make-sites* (nreverse *make-sites*))))
(define-makes)

(defun contents (x)
  (cond ((typep x 'plain)
         (cons (class-name (class-of x))
               (loop :for s :in '(p q r s) :collect (if (slot-boundp x s) (slot-value x s) 'unbound))))
        ((consp x) (mapcar #'contents x))
        (t x)))

(defun visit-make (site)
  (destructuring-bind (label class function) site
    (flet ((go-on (step)
             (let ((last 'unseen))
               (dotimes (i *times*)
                 (let ((r (result (lambda (values v) (declare (ignore v)) (contents (apply function class values)))
                                  '(1 2 3 4 5 6 nil 8 9) nil)))
                   (unless (equal r last)
                     (unless (eq last 'unseen) (note label (list step 'then) last))
                     (note label (list step (if (eq last 'unseen) 'first i)) r)
                     (setq last r)))))))
      (go-on 'warm)
      (when (find-class class nil)
        (let ((method (load-time-value
                       (let ((m (eval '(defmethod initialize-instance :before ((o plain) &key w) (push (list 'added w) *log*)))))
                         (remove-method #'initialize-instance m)
                         m))))
          (add-method #'initialize-instance method)
          (go-on 'added)
          (remove-method #'initialize-instance method)
          (go-on 'removed))))))

(defun run (&key (step 1) (offset 0) (output *standard-output*) (times *times*))
  "Visit every STEPth site from OFFSET, and write what happened to OUTPUT."
  (let ((*out* output) (*times* times) (*lines* 0) (sites 0))
    (loop :for (list visit) :in (list (list *generic-sites* #'visit) (list *function-sites* #'visit) (list *make-sites* #'visit-make))
          :do (loop :for site :in list :for i :from 0
                    :when (= (mod i step) offset) :do (incf sites) (funcall visit site)))
    (format output "END ~D sites~%" sites)
    (list sites *lines*)))
