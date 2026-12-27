(defpackage #:miser-internal/tests/lisp/loop
  (:use #:cl #:miser-internal/tests/lisp/harness)
  (:documentation "Extended LOOP expansion exercised on the VM."))

(in-package #:miser-internal/tests/lisp/loop)

(deftest loop-drivers
  (check (equal (loop :for i :from 1 :to 5 :by 2 :collect i) '(1 3 5)))
  (check (equal (loop :for i :downfrom 5 :above -1 :by 2 :collect i) '(5 3 1)))
  (check (equal (loop :for x :in '(1 2 3) :for y := (* 2 x) :collect y) '(2 4 6)))
  (check (equal (loop :for tail :on '(1 2 . 3) :collect tail) '((1 2 . 3) (2 . 3))))
  (check (null (loop :for tail :on '(1 2) :finally (return tail))))
  (check (eql (loop :for tail :on '(1 2 . 3) :finally (return tail)) 3))
  (check (equal (loop :for (a nil b) :in '((1 2 3) (4)) :collect (list a b))
                '((1 3) (4 nil))))
  (check (equal (loop :for a := 0 :then b :and b := 1 :then (+ a b)
                     :repeat 7 :collect a)
                '(0 1 1 2 3 5 8)))
  (check (equal (loop :with a :of-type fixnum :and (b . c) = '(2 . 3)
                     :return (list a b c))
                '(0 2 3))))

(deftest loop-accumulators
  (check (equal (loop :for i :from 1 :to 3 :collect (1- (* 2 i))
                     :append (list (* 2 i)))
                '(1 2 3 4 5 6)))
  (check (equal (loop :for x :in '(1 3 4)
                     :count (oddp x) :into n :sum x :into sum
                     :maximize x :into hi :minimize x :into lo
                     :finally (return (list n sum hi lo)))
                '(2 8 4 1)))
  (check (equal (loop :for x :in '((1 2) nil (3 4)) :nconc (copy-list x)) '(1 2 3 4)))
  (check (equal (loop :for i :from 1 :to 4
                     :if (and (evenp i) i) :collect :it :and :collect (* 10 i)
                     :else :collect (- i) :end)
                '(-1 2 20 -3 4 40))))

(deftest loop-typed-initialization
  (check (equal (loop :for item :in '(a)
                     :for name :of-type string := (symbol-name item)
                     :collect name)
                '("A")))
  (check (equal (loop :for left :of-type string := "left" :then right
                     :and right :of-type string := "right" :then left
                     :repeat 2 :collect (list left right))
                '(("left" "right") ("right" "left"))))
  (check (equal (loop :for name :of-type string :in '("A" "B") :collect name)
                '("A" "B")))
  (check (equal (loop :for character :of-type character :across "AB" :collect character)
                '(#\A #\B)))
  (check (handler-case (progn (loop :for x :across (identity '()) :collect x) nil)
           (type-error () t)))
  (check (equal (loop :for (name . number) :of-type (string . fixnum)
                     :in '(("A" . 1)) :collect (list name number))
                '(("A" 1))))
  (check (equal (loop :for number :of-type (integer 1 *) :in '(1 2) :collect number)
                '(1 2)))
  (check (equal (loop :for number :of-type (double-float (0.0d0) *)
                     :in '(1.0d0) :collect number)
                '(1.0d0)))
  (check (eq (loop :repeat 0
                  :for name :of-type string := (error "No first value")
                  :finally (return 'done))
             'done))
  (check (null (loop :with name :of-type string :return name))))

(deftest loop-it
  (let ((it 'variable))
    (check (equal (loop :for x :in '(nil 1) :when x :collect it :and :collect it)
                  '(1 variable)))
    (check (equal (loop :for x :in '(nil 1) :when x :collect it :and :collect it
                                            :else :collect it :and :collect it)
                  '(variable variable 1 variable)))
    (check (equal (loop :for x :in '(nil 1) :unless x :collect it :and :collect it
                                            :else :collect it)
                  '(nil variable variable)))
    (check (equal (loop :for x :in '(1) :when x :when (list x) :collect it :end :and :collect it)
                  '((1) variable)))))

(deftest loop-termination
  (check (loop :for x :in '(2 4 6) :always (evenp x)))
  (check (loop :for x :in '(1 3 5) :never (evenp x)))
  (check (= (loop :for x :in '(1 3 4 6) :thereis (and (evenp x) x)) 4))
  (check (= (loop :named found :for i :from 0 :when (= i 7) :return i) 7))
  (check (equal (loop :for i :from 0 :until (= i 3) :collect i) '(0 1 2)))
  (check (equal (loop :for i :in '(1 2 stop 3)
                     :when (symbolp i) :do (loop-finish) :end
                     :collect i :into result :finally (return (cons 'done result)))
                '(done 1 2)))
  (check (eq (loop :repeat 2 :do (return 'done)
                   :finally (error "An explicit return must skip FINALLY."))
             'done))
  (check (null (loop :repeat 0 :collect (error "A zero repeat must not run.")))))

(deftest loop-termination-defaults
  (flet ((run (form &optional (expected-warnings 1))
           (let* ((warnings 0)
                  (expansion (handler-bind ((style-warning
                                              (lambda (condition)
                                                (incf warnings)
                                                (muffle-warning condition))))
                               (macroexpand-1 form))))
             (check (= warnings expected-warnings))
             (eval expansion))))
    (check (eq t (run '(loop :repeat 1 :thereis nil :always t))))
    (check (eq t (run '(loop :repeat 0 :always nil :thereis t))))
    (check (eq t (run '(loop :repeat 1 :thereis nil :never nil))))
    (check (eq t (run '(loop :repeat 1 :never nil :thereis nil :thereis nil))))
    (check (eq t (run '(loop :repeat 1 :always t :never nil) 0)))
    (check (null (run '(loop :repeat 1 :thereis nil :thereis nil) 0)))))

(deftest loop-interleaved-termination
  (let ((items (list 1 2 3)))
    (check (equal (loop :while items :for marker := (pop items) :collect marker)
                  '(1 2 3))))
  (check (null (loop :while nil :for marker := (error "No first value")
                     :collect marker)))
  (check (eq (loop :until t :for marker := (error "No first value")
                   :finally (return 'done))
             'done))
  (check (equal (loop :repeat 2 :while t
                     :for a := 1 :then b :and b := 2 :then a
                     :collect (list a b))
                '((1 2) (2 1))))
  (check (equal (loop :for x :from 1 :until (> x 2)
                     :for y :from 10 :collect (list x y) :into result
                     :finally (return (list y result)))
                '(11 ((1 10) (2 11)))))
  (check (equal (loop :with trace = nil :while (progn (push ':before trace) t)
                     :for x :in '(1 2) :do (push x trace)
                     :finally (return (nreverse trace)))
                '(:before 1 :before 2 :before)))
  (check (= (loop :with count = 0 :while (progn (incf count) t) :repeat 2
                  :finally (return count))
             3))
  (check (null (loop :thereis nil :repeat 3)))
  (check (null (loop :collect (error "A zero repeat must not run.") :repeat 0)))
  (check (equal (loop :count t :into a :repeat 3 :count t :into b
                      :finally (return (list a b)))
                '(3 3)))
  (check (= (loop :for x :in '(1 2 3 4) :thereis nil :repeat 2
                  :finally (return x))
            3)))

(deftest loop-iterators
  (let ((table (make-hash-table)))
    (setf (gethash 'a table) 1 (gethash 'b table) 2 (gethash 'c table) 3)
    (check (= (loop :for key :being :the :hash-keys :of table :using (:hash-value value)
                   :sum value)
              6))
    (check (= (loop :for value :being :each :hash-value :in table :count value) 3)))
  (check (loop :for symbol :being :the :external-symbols :of ':common-lisp
               :always (eq (nth-value 1 (find-symbol (symbol-name symbol) ':common-lisp))
                           ':external))))

(deftest resident-loop-expansion
  (dolist (clause '((:always t) (:never nil) (:thereis t) (:thereis nil :always t)))
    (dolist (collect-first-p '(nil t))
      (let ((form (append '(loop :repeat 1)
                          (if collect-first-p '(:collect 1) clause)
                          (if collect-first-p clause '(:collect 1)))))
        (check (handler-case (progn (macroexpand-1 form) nil)
                 (miser-ext:simple-program-error () t))))))
  (check (loop :repeat 1 :collect 1 :into result :always t))
  (check (loop :repeat 1 :never nil :collect 1 :into result))
  (check (= (loop :repeat 1 :collect 1 :into result :thereis 1) 1))
  (check (equal (eval '(loop :for i :below 4 :collect (* i i))) '(0 1 4 9)))
  (check (equal (eval '(loop :with items = (list 1 2 3) :while items
                            :for marker := (pop items) :collect marker))
                '(1 2 3)))
  (check (= (funcall (compile nil '(lambda () (loop :for x :in '(1 2 3) :sum x)))) 6)))
