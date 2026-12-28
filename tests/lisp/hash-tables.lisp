(defpackage #:miser-internal/tests/lisp/hash-tables
  (:use #:cl #:miser-internal/tests/lisp/harness)
  (:local-nicknames (#:hash #:miser-internal/kernel/hash-tables))
  (:documentation "Tests of hash tables, weak pointers, and weak vectors."))

(in-package #:miser-internal/tests/lisp/hash-tables)

(deftest gc-settings
  (let ((minimum (miser-ext:gc-minimum)) (factor (miser-ext:gc-factor)))
    (flet ((collections ()
             ;; Each piece of garbage is far below the smallest threshold.
             (let ((pointer (miser-ext:make-weak-pointer (list 1))) (n 0))
               (loop :while (miser-ext:weak-pointer-value pointer)
                     :do (make-array 1000) (incf n))
               n)))
      (unwind-protect
           (progn
             (setf (miser-ext:gc-factor) nil (miser-ext:gc-minimum) 0)
             (check (= (miser-ext:gc-minimum) (* 1024 1024)))
             (check (null (miser-ext:gc-factor)))
             (check (eql 20000000 (setf (miser-ext:gc-minimum) 20000000)))
             (check (eql 20000000 (miser-ext:gc-minimum)))
             (miser-ext:gc)
             ;; 1000 elements are 8 KB, or 4 KB on a 32-bit VM.
             (check (> (collections) 1000))
             (check (eql 3/2 (setf (miser-ext:gc-factor) 3/2)))
             (check (eql 3/2 (miser-ext:gc-factor)))
             (setf (miser-ext:gc-factor) 2.5)
             (check (eql 5/2 (miser-ext:gc-factor)))
             (dolist (wrong '(0 1/5 11 -1 :two "2"))
               (check (eq ':refused (handler-case (setf (miser-ext:gc-factor) wrong)
                                      (type-error () ':refused)))))
             (dolist (wrong '(-1 1.5 nil 100000000000000000000000))
               (check (eq ':refused (handler-case (setf (miser-ext:gc-minimum) wrong)
                                      (type-error () ':refused)))))
             (check (eql 5/2 (miser-ext:gc-factor))))
        (setf (miser-ext:gc-minimum) minimum (miser-ext:gc-factor) factor)))))

(deftest tests-and-growth
  (dolist (test '(eq eql equal equalp))
    (let ((table (make-hash-table :test test)))
      (check (hash-table-p table))
      (check (eq (hash-table-test table) test))
      (dotimes (i 100)
        (setf (gethash i table) (* i i)))
      (check (= (hash-table-count table) 100))
      (check (= (gethash 7 table) 49))
      (check (equal (multiple-value-list (gethash 100 table :none)) '(:none nil)))
      (dotimes (i 50)
        (remhash (* 2 i) table))
      (check (= (hash-table-count table) 50))
      (check (null (gethash 8 table)))
      (check (= (gethash 9 table) 81))
      (clrhash table)
      (check (= (hash-table-count table) 0)))))

(deftest keys
  (let ((equal (make-hash-table :test 'equal))
        (equalp (make-hash-table :test 'equalp))
        (eq (make-hash-table :test 'eq))
        (key (list 1 2)))
    (setf (gethash "abc" equal) 1
          (gethash '(1 (2 "x")) equal) 2
          (gethash "ABC" equalp) 3
          (gethash #\a equalp) 4
          (gethash key eq) 5
          (gethash 'sym eq) 6)
    (check (= (gethash (copy-seq-string "abc") equal) 1))
    (check (= (gethash (list 1 (list 2 "x")) equal) 2))
    (check (= (gethash "abc" equalp) 3))
    (check (= (gethash #\A equalp) 4))
    (setf (gethash (list 1 #(2 3) 4.0) equalp) 7
          (gethash (expt 10 30) equal) 8)
    (check (= (gethash (list 1.0 (make-array 2 :element-type 'fixnum :initial-contents '(2 3)) 4)
                       equalp)
              7))
    (check (= (gethash (expt 10 30) equal) 8))
    (flet ((key ()
             (list* 'sym (expt 10 30) 1.5 #\b "c" 7)))
      (setf (gethash (key) equal) 9)
      (check (= (gethash (key) equal) 9)))
    (check (equalp (make-array '(2 1) :initial-contents '((#\a) (1)))
                   (make-array '(2 1) :initial-contents '((#\A) (1.0)))))
    (check (not (equalp (make-array '(1 2) :initial-contents '((1 2))) #(1 2))))
    (check (equalp (pathname "/a/b") (pathname "/a/b")))
    (check (not (equalp (pathname "/a/B") (pathname "/a/b"))))
    (check (equal (make-array 3 :element-type 'bit :initial-contents '(1 0 1))
                  (make-array 3 :element-type 'bit :initial-contents '(1 0 1) :fill-pointer 3)))    (check (= (gethash key eq) 5))
    (check (null (gethash (list 1 2) eq)))
    (check (= (gethash 'sym eq) 6))
    (incf (gethash 'counter eq 0))
    (incf (gethash 'counter eq 0))
    (check (= (gethash 'counter eq) 2))))

(defun copy-seq-string (string)
  (with-output-to-string (stream) (write-string string stream)))

(defstruct hashed-point x)

(deftest number-and-identity-hashes
  ;; EQUALP finds a number under any key = to it, and spreads fractions.
  (let ((table (make-hash-table :test 'equalp)))
    (setf (gethash (/ 1 2) table) 'half
          (gethash 3 table) 'three
          (gethash (/ 1 3) table) 'third)
    (check (eq (gethash .5 table) 'half))
    (check (eq (gethash -.5d0 table 'none) 'none))
    (check (eq (gethash 3d0 table) 'three))
    (check (eq (gethash (complex 3.0 0.0) table) 'three))
    (check (eq (gethash (/ 1 3) table) 'third)))
  (let ((hashes (loop :for i :from 1 :to 100
                      :collect (hash::%equalp-hash (/ i 101) 4))))
    (check (> (length (remove-duplicates hashes)) 90)))
  ;; SXHASH tells apart objects that EQUAL compares by identity, and keeps
  ;; each one's hash.
  (let* ((points (loop :repeat 100 :collect (make-hashed-point)))
         (hashes (mapcar 'sxhash points)))
    (check (> (length (remove-duplicates hashes)) 90))
    (check (every (lambda (hash) (typep hash '(and fixnum unsigned-byte))) hashes))
    (miser-ext:gc :full t)
    (check (equal (mapcar 'sxhash points) hashes))
    (check (= (sxhash (list (first points) "a")) (sxhash (list (first points) "a"))))))

(deftest iteration
  (let ((table (make-hash-table))
        (sum 0)
        (count 0))
    (dotimes (i 10)
      (setf (gethash i table) i))
    (maphash (lambda (key value) (incf sum (+ key value))) table)
    (check (= sum 90))
    (with-hash-table-iterator (next table)
      (loop
        (multiple-value-bind (more key value) (next)
          (unless more
            (return))
          (check (= key value))
          (incf count))))
    (check (= count 10)))
  (let ((table (make-hash-table :size 0))
        (visited '()))
    (dolist (key '(0 8 16 3))
      (setf (gethash key table) key))
    (maphash (lambda (key value)
               (declare (ignore value))
               (push key visited)
               (remhash key table))
             table)
    (check (= (hash-table-count table) 0))
    (check (equal (sort visited '<) '(0 3 8 16))))
  (let ((table (make-hash-table :size 0))
        (count 0))
    (dolist (key '(0 8 16))
      (setf (gethash key table) key))
    (with-hash-table-iterator (next table)
      (loop
        (multiple-value-bind (more key) (next)
          (unless more
            (return))
          (incf count)
          (remhash key table))))
    (check (= count 3))
    (check (= (hash-table-count table) 0))))

(deftest insertion-order
  ;; Entries are kept in the order they were added, not by their addresses, and
  ;; before a world is saved, the index, which depends on addresses, is dropped.
  (let* ((keys (loop :repeat 100 :collect (list 'key)))
         (added (reverse keys))
         (table (make-hash-table :test 'eq))
         (order '()))
    (dolist (key added)
      (setf (gethash key table) t))
    (remhash (first added) table)
    (setf (gethash (first added) table) t)
    (maphash (lambda (key value)
               (declare (ignore value))
               (push key order))
             table)
    (check (every 'eq (nreverse order) (append (rest added) (list (first added)))))
    (check (hash:call-saving (lambda () (null (hash::%table-index table)))))
    (check (every (lambda (key) (gethash key table)) keys))
    (check (= (hash-table-count table) 100))))

(deftest runs-of-fixnum-keys
  ;; A fixnum's hash is its value, so runs of consecutive keys far apart overlap
  ;; modulo the size of the index; probing must not walk them entry by entry.
  ;; Before probing scrambled the hash, this took minutes.
  (let ((table (make-hash-table))
        (start (get-internal-real-time)))
    (dolist (base '(#x20000 #x30000 #xE0000 #xF0000 #x100000))
      (loop :for key :from base :below (+ base #xFFFE)
            :do (setf (gethash key table) key)))
    (check (= (hash-table-count table) (* 5 #xFFFE)))
    (check (= (gethash #x100005 table) #x100005))
    (check (< (- (get-internal-real-time) start) (* 20 internal-time-units-per-second)))))

(deftest tables-against-lists
  ;; Every kind of key in every kind of table, as the same operations on a list.
  (let* ((point (make-hashed-point))
         (text (make-array 3 :element-type 'character :initial-element #\a :fill-pointer 2))
         (keys (vector nil t 'a :a 'b "a" (copy-seq "a") "b" "" "é" text (copy-seq text) 0 1 -1 1
                       most-positive-fixnum most-negative-fixnum (expt 10 30) (expt 10 30) 1/3 2/6
                       0d0 -0d0 1.5d0 (/ 3d0 2) 1f0 1f0 #c(1 2) (complex 1 2) #\a #\A (code-char 233)
                       '(1 "a") (list 1 "a") (list 'x) point (copy-hashed-point point) #'car
                       (find-class 'class) #*101 (copy-seq #*101) (vector 1) (make-hash-table)))
         (seed 7))
    (flet ((next (n)
             (setq seed (mod (+ (* seed 1103515245) 12345) 2147483648))
             (mod (floor seed 65536) n)))
      (dolist (test '(eq eql equal equalp))
        (dolist (options '(() (:weakness :key) (:synchronized t)))
          (let ((table (apply #'make-hash-table :test test options))
                (pairs '()))
            (dotimes (i 2000)
              (let* ((key (aref keys (next (length keys))))
                     (pair (assoc key pairs :test test)))
                (case (next 4)
                  (0 (check (eq (remhash key table) (and pair t)))
                   (setq pairs (remove pair pairs)))
                  (1 (setf (gethash key table) i)
                   (if pair (setf (cdr pair) i) (push (cons key i) pairs)))
                  (t (check (equal (multiple-value-list (gethash key table 'none))
                                   (if pair (list (cdr pair) t) '(none nil))))))))
            (check (= (hash-table-count table) (length pairs)))))))))

(defun mod-3-equal (a b) (= (mod a 3) (mod b 3)))
(miser-ext:define-hash-table-test mod-3-equal (lambda (x) (mod x 3)))

(deftest custom-tests
  (let ((table (make-hash-table :test 'mod-3-equal)))
    (setf (gethash 1 table) :one)
    (check (eq (gethash 4 table) :one))
    (check (null (gethash 5 table))))
  ;; A defined test may be given by its function, and is named.
  (let ((table (make-hash-table :test #'mod-3-equal)))
    (check (eq (hash-table-test table) 'mod-3-equal))
    (setf (gethash 2 table) :two)
    (check (eq (gethash 5 table) :two)))
  (check (handler-case (progn (make-hash-table :test #'string-lessp) nil) (error () t)))
  (let ((table (make-hash-table :test 'string-equal :hash-function
                                (lambda (string) (sxhash (string-upcase string))))))
    (setf (gethash "Key" table) 1)
    (check (= (gethash "KEY" table) 1))))

;; As when another thread grows the table between two steps of a lookup
(deftest table-changed-during-lookup
  (let* ((armed nil)
         (table nil))
    (setq table (make-hash-table :test #'=
                                 :hash-function (lambda (key)
                                                  (when (shiftf armed nil)
                                                    (dotimes (i 5000)
                                                      (setf (gethash (+ i 10) table) i)))
                                                  key)))
    (setf (gethash 1 table) 1
          armed t)
    (check (typep (nth-value 1 (ignore-errors (gethash 4999 table))) 'simple-error))
    (check (eql (gethash 4999 table) 4989))
    (check (= (hash-table-count table) 5001))))

(deftest weak-objects
  (let ((pointer (miser-ext:make-weak-pointer (list 1))))
    (check (miser-ext:weak-pointer-p pointer))
    (check (equal (miser-ext:weak-pointer-value pointer) '(1)))
    (check (handler-case (progn (miser-ext:weak-pointer-value #(first second)) nil)
             (type-error () t)))
    ;; Weak objects have their own types and classes.
    (check (eq (type-of pointer) 'miser-ext:weak-pointer))
    (check (typep pointer 'miser-ext:weak-pointer))
    (check (eq (class-of pointer) (find-class 'miser-ext:weak-pointer)))
    (check (not (typep pointer 'miser-ext:weak-vector)))
    (check (equal (multiple-value-list (subtypep 'miser-ext:weak-pointer 'standard-object))
                  '(nil t))))
  (let ((vector (miser-ext:make-weak-vector 2)))
    (setf (miser-ext:weak-vector-ref vector 0) 'kept)
    (check (eq (miser-ext:weak-vector-ref vector 0) 'kept))
    (check (handler-case (progn (miser-ext:weak-vector-ref (list 1) 0) nil) (type-error () t)))
    (check (handler-case (progn (miser-ext:weak-vector-ref vector 2) nil) (type-error () t)))
    (check (= (miser-ext:weak-vector-length vector) 2))
    (check (handler-case (progn (miser-ext:weak-vector-length #(1 2)) nil) (type-error () t)))
    (check (eq (type-of vector) 'miser-ext:weak-vector))
    (check (typep vector 'miser-ext:weak-vector))
    (check (not (typep vector 'vector)))
    (check (eq (class-of vector) (find-class 'miser-ext:weak-vector))))
  (let ((table (make-hash-table :test 'eq :weakness ':key))
        (key (list 'kept)))
    (setf (gethash key table) 1)
    (dotimes (i 20)
      (setf (gethash (list i) table) i))
    (miser-internal/kernel/primitives:%gc nil)
    (check (= (gethash key table) 1))
    (check (<= 1 (hash-table-count table) 21))))

(defun register-garbage (box)
  (miser-ext:finalize (list 1 2 3) (lambda () (setf (car box) ':finalized)))
  nil)

(deftest finalizers
  (let ((box (list nil)))
    (register-garbage box)
    (miser-ext:gc)
    (check (eq (car box) ':finalized))))

(defun finalize-to (counts i object)
  "Count in COUNTS how often the finalizer of OBJECT runs, and return OBJECT."
  (miser-ext:finalize object (lambda () (incf (svref counts i)))))

(defun make-garbage (megabytes)
  "Allocate enough for collections that nobody asked for, if the heap is large
enough also some that leave old objects alone."
  (let ((holder (list nil)))
    (dotimes (i (* megabytes 1024))
      (setf (car holder) (make-array 126 :initial-element holder)))))

(defun %forget-young (counts i)
  (finalize-to counts i (list 'young))
  nil)

(defun %publish-when-dead (holder state)
  ;; Only the finalizer knows STATE until it runs.
  (miser-ext:finalize (list 'publisher) (lambda () (setf (svref holder 5) state)))
  nil)

(defun %refer-to-itself (counts i)
  (let ((object (list 'immortal)))
    (miser-ext:finalize object (lambda () (incf (svref counts i)) (print object)))
    (miser-ext:make-weak-pointer object)))

(defun %finalize-twice (counts i)
  (miser-ext:finalize (list 'first)
                      (lambda () (incf (svref counts i)) (%forget-young counts (1+ i))))
  nil)

(deftest finalizers-of-young-and-old-objects
  (let ((ballast (make-array 3000000 :initial-element 0))
        (counts (make-array 10 :initial-element 0))
        (holder (make-array 6 :initial-element nil)))
    (setf (svref holder 0) (finalize-to counts 0 (list 'old 0))
          (svref holder 1) (finalize-to counts 1 (list 'old 1)))
    (miser-ext:gc)
    ;; From now on HOLDER and what it refers to are old. The next object is
    ;; young, and only an old one refers to it.
    (setf (svref holder 2) (finalize-to counts 2 (list 'young 2))
          (svref holder 3) (list (finalize-to counts 3 (list 'young 3))))
    (%forget-young counts 4)
    (make-garbage 24)
    (check (equalp counts #(0 0 0 0 1 0 0 0 0 0)))
    (check (equalp holder #((old 0) (old 1) (young 2) ((young 3)) nil nil)))
    ;; An old object that has died goes with the next collection of all.
    (setf (svref holder 0) nil (svref holder 2) nil (car (svref holder 3)) nil)
    (make-garbage 24)
    (miser-ext:gc)
    (check (equalp counts #(1 0 1 1 1 0 0 0 0 0)))
    (check (equal (svref holder 1) '(old 1)))
    ;; What a finalizer stores in an old object lives on.
    (%publish-when-dead holder (list 'state (list 1 2 3)))
    (make-garbage 24)
    (miser-ext:gc)
    (make-garbage 24)
    (check (equal (svref holder 5) '(state (1 2 3))))
    ;; A function that refers to its object keeps it alive.
    (let ((pointer (%refer-to-itself counts 5)))
      (make-garbage 24)
      (miser-ext:gc)
      (check (equal (miser-ext:weak-pointer-value pointer) '(immortal)))
      (check (eql (svref counts 5) 0))
      (miser-ext:cancel-finalization (miser-ext:weak-pointer-value pointer)))
    ;; A finalizer can register another one.
    (%finalize-twice counts 6)
    (make-garbage 24)
    (miser-ext:gc)
    (miser-ext:gc)
    (check (equalp counts #(1 0 1 1 1 0 1 1 0 0)))
    (check (equal (svref holder 1) '(old 1)))
    (check (eql (length ballast) 3000000))))

(deftest bytes-consed
  ;; The count grows with allocation and does not fall when garbage is collected.
  (let ((before (miser-ext:get-bytes-consed)))
    (check (typep before '(integer 0)))
    (check (plusp (length (make-array 100000))))
    (miser-ext:gc)
    (check (>= (miser-ext:get-bytes-consed) (+ before 800000)))))
