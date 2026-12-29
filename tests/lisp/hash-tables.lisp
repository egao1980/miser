(defpackage #:miser-internal/tests/lisp/hash-tables
  (:use #:cl #:miser-internal/tests/lisp/harness)
  (:local-nicknames (#:hash #:miser-internal/kernel/hash-tables))
  (:documentation "Tests of hash tables, weak pointers, and weak vectors."))

(in-package #:miser-internal/tests/lisp/hash-tables)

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

(defvar *collect-on-compare* nil)

(defun collecting-equal (a b)
  (when *collect-on-compare*
    (miser-internal/kernel/primitives:%primitive 'gc nil))
  (equal a b))

(miser-ext:define-hash-table-test collecting-equal #'sxhash)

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
    (miser-internal/kernel/primitives:%primitive 'gc nil)
    (check (= (gethash key table) 1))
    (check (<= 1 (hash-table-count table) 21)))
  ;; Updating an entry whose old weak value dies during key comparison must not
  ;; leave a tombstoned key that drops the new value on the next rebuild.
  (dolist (weakness '(:value :key-and-value))
    (let ((table (make-hash-table :test 'collecting-equal :weakness weakness))
          (kept (list 'new)))
      (setf (gethash (copy-seq-string "alpha") table) (list 'old))
      (let ((*collect-on-compare* t))
        (setf (gethash (copy-seq-string "alpha") table) kept))
      (check (eq (gethash "alpha" table) kept))
      (check (= (hash-table-count table) 1)))))

(defun register-garbage (box)
  (miser-ext:finalize (list 1 2 3) (lambda () (setf (car box) ':finalized)))
  nil)

(defun register-escaping-garbage (ran)
  (miser-ext:finalize (list 1) (lambda () (incf (car ran))))
  (miser-ext:finalize (list 2) (lambda () (throw 'escape ':escaped)))
  (miser-ext:finalize (list 3) (lambda () (incf (car ran))))
  nil)

(defun register-table-finalizer (table rem-key put-key)
  (miser-ext:finalize (make-array 256)
                      (lambda ()
                        (remhash rem-key table)
                        (setf (gethash put-key table) ':finalized)))
  nil)

(defun collect-heap ()
  (miser-internal/kernel/primitives:%primitive 'gc nil))

(defun finalize-transient (function)
  (miser-ext:finalize (list 'transient) function)
  nil)

(defun put-transient-key (table value)
  (setf (gethash (list 'transient) table) value)
  nil)

(deftest finalizers
  (let ((box (list nil)))
    (register-garbage box)
    (miser-ext:gc)
    (check (eq (car box) ':finalized)))
  ;; A nonlocal exit from one finalizer must not discard other due finalizers.
  (let ((ran (list 0)))
    (register-escaping-garbage ran)
    (check (eq (catch 'escape (miser-ext:gc)) ':escaped))
    (miser-ext:gc)
    (check (= (car ran) 2)))
  ;; Finalizers triggered during a hash-table rebuild/mutation must defer until
  ;; the operation completes rather than re-entering and corrupting the table.
  (dolist (sync '(nil t))
    (let ((table (make-hash-table :test 'eql :synchronized sync))
          (actual 0))
      (dotimes (i 200)
        (setf (gethash (- -1 i) table) i)
        (register-table-finalizer table (- -1 i) (+ 10000 i)))
      (dotimes (i 4000)
        (setf (gethash (* 1.0d300 (+ i 1)) table) i))
      (miser-ext:gc)
      (dotimes (i 200)
        (check (null (nth-value 1 (gethash (- -1 i) table))))
        (check (eq (gethash (+ 10000 i) table) ':finalized)))
      (dotimes (i 4000)
        (check (eql (gethash (* 1.0d300 (+ i 1)) table) i)))
      (maphash (lambda (k v)
                 (declare (ignore k v))
                 (incf actual))
               table)
      (check (= actual 4200))
      (check (= (hash-table-count table) 4200))))
  ;; Registration order is preserved across normal runs, nonlocal exits, and
  ;; new finalizers registered before an escaping finalizer unwinds.
  (let ((order '()))
    (labels ((arm (n abort-p)
               (finalize-transient
                (lambda ()
                  (push n order)
                  (when abort-p
                    (arm 4 nil)
                    (throw 'finalizer-order-abort n))))))
      (arm 0 nil)
      (arm 1 t)
      (arm 2 nil)
      (arm 3 nil)
      (check (eql (catch 'finalizer-order-abort
                    (miser-ext:gc)
                    nil)
                  1))
      (miser-ext:gc)
      (check (equal (nreverse order) '(0 1 2 3 4)))))
  ;; Extracting a newly dead finalizer shares the unchanged live suffix.
  (let ((live (make-array 4000))
        (ran nil))
    (dotimes (i (length live))
      (let ((obj (list i)))
        (setf (aref live i) obj)
        (miser-ext:finalize obj #'values)))
    (finalize-transient (lambda () (setq ran t)))
    (collect-heap)
    (let ((before (miser-ext:get-bytes-consed)))
      (miser-internal/kernel/hash-tables:run-pending-finalizers)
      (check ran)
      (check (< (- (miser-ext:get-bytes-consed) before) 4096)))
    (fill live nil)
    (miser-ext:gc))
  ;; A finalizer triggered inside %REBUILD or GETHASH may rebuild the same
  ;; table again without leaving the caller with a stale pair vector.
  (let ((gc-in-hash nil))
    (flet ((arm-rebuild (table)
             (finalize-transient
              (lambda ()
                (let ((was gc-in-hash))
                  (setq gc-in-hash nil)
                  (dotimes (i 512)
                    (setf (gethash i table) i))
                  (setq gc-in-hash was)))))
           (custom-hash (x)
             (when gc-in-hash
               (setq gc-in-hash nil)
               (collect-heap))
             (sxhash x)))
      (let ((table (make-hash-table :test #'eql :hash-function #'custom-hash :weakness ':key))
            (kept (cons 'kept nil))
            (seen 0))
        (setf (gethash kept table) ':alive)
        (put-transient-key table ':gone)
        (collect-heap)
        (arm-rebuild table)
        (setq gc-in-hash t)
        (maphash (lambda (k v)
                   (declare (ignore k v))
                   (incf seen))
                 table)
        (check (= seen 513))
        (check (eq (gethash kept table) ':alive)))
      (let ((table (make-hash-table :test #'eql :hash-function #'custom-hash)))
        (setf (gethash 'target table) ':found)
        (arm-rebuild table)
        (setq gc-in-hash t)
        (check (eq (gethash 'target table) ':found)))))
  ;; Unwinding out of GETHASH, (SETF GETHASH), REMHASH, or WITH-LOCKED-HASH-TABLE
  ;; immediately after a collection never strands due finalizers, and
  ;; synchronized operations release the table lock before running them.
  (let ((abort-in-hash nil))
    (flet ((aborting-hash (x)
             (when abort-in-hash
               (setq abort-in-hash nil)
               (collect-heap)
               (throw 'hash-unwound ':unwound))
             (sxhash x)))
      (let ((table (make-hash-table :test #'eql :hash-function #'aborting-hash)))
        (setf (gethash 'present table) 1)
        (dolist (op '(:get :put :rem))
          (let ((cell (list nil)))
            (finalize-transient (lambda () (setf (car cell) t)))
            (setq abort-in-hash t)
            (check (eq (catch 'hash-unwound
                         (ecase op
                           (:get (gethash 'present table))
                           (:put (setf (gethash 'other table) 2))
                           (:rem (remhash 'present table))))
                       ':unwound))
            (dotimes (k 8) (identity k))
            (check (car cell)))))))
  ;; A collection as the final operation of WITH-LOCKED-HASH-TABLE (with no
  ;; safepoint before CLEANUP-END) still runs due finalizers on normal and
  ;; nonlocal exit.
  (let ((table (make-hash-table))
        (ran-normal nil)
        (ran-throw nil))
    (finalize-transient (lambda () (setq ran-normal t)))
    (miser-ext:with-locked-hash-table (table)
      (miser-internal/kernel/primitives:%primitive 'gc nil))
    (check ran-normal)
    (finalize-transient (lambda () (setq ran-throw t)))
    (check (eq (catch 'lock-exit
                 (miser-ext:with-locked-hash-table (table)
                   (miser-internal/kernel/primitives:%primitive 'gc nil)
                   (throw 'lock-exit ':out)))
               ':out))
    (check ran-throw))
  ;; Re-entrant finalizers growing a weak table during %REBUILD, inserting the
  ;; same key during initial %TRY-INSERT rebuild, or rebuilding an EQUAL table
  ;; during non-simple %STRING-PROBE never corrupt or drop updates.
  (let ((table (make-hash-table :test 'eq :weakness ':key)))
    (setf (gethash ':kept table) 1)
    (put-transient-key table 2)
    (finalize-transient
     (lambda ()
       (dotimes (i 512)
         (setf (gethash i table) i))))
    (collect-heap)
    (check (eql (gethash ':kept table) 1))
    (check (= (hash-table-count table) 513)))
  (let* ((gc-on-rebuild nil)
         (trig-table (make-hash-table :test #'eql
                                      :hash-function (lambda (x)
                                                       (when gc-on-rebuild
                                                         (setq gc-on-rebuild nil)
                                                         (collect-heap))
                                                       (sxhash x)))))
    (dotimes (i 24)
      (setf (gethash i trig-table) i))
    (finalize-transient (lambda () (setf (gethash 100 trig-table) ':finalizer)))
    (setq gc-on-rebuild t)
    (setf (gethash 100 trig-table) ':outer)
    (check (eq (gethash 100 trig-table) ':outer))
    (check (remhash 100 trig-table))
    (check (null (nth-value 1 (gethash 100 trig-table))))
    (check (= (hash-table-count trig-table) 24)))
  (let ((table (make-hash-table :test 'equal))
        (adj (make-array 3 :element-type 'character :adjustable t :initial-contents "key")))
    (setf (gethash adj table) ':old)
    (finalize-transient
     (lambda ()
       (dotimes (i 60)
         (setf (gethash i table) i))))
    (collect-heap)
    (setf (gethash "key" table) ':new)
    (check (eq (gethash "key" table) ':new))
    (check (= (hash-table-count table) 61)))
  ;; Entry safepoints of %FIND, %TRY-INSERT, and %TRY-REMOVE and cluster shifts
  ;; in %TRY-REMOVE re-check generation when a hash function triggers GC right
  ;; before returning without an intervening safepoint.
  (let* ((gc-before-return nil)
         (table (make-hash-table :test #'eql
                                 :hash-function (lambda (x)
                                                  (let ((h (logand x #xFFFFFFF)))
                                                    (when gc-before-return
                                                      (setq gc-before-return nil)
                                                      (miser-internal/kernel/primitives:%primitive
                                                       'gc nil))
                                                    h)))))
    (setf (gethash 1 table) ':one)
    (finalize-transient
     (lambda ()
       (dotimes (i 512)
         (setf (gethash (+ 1000 i) table) i))))
    (setq gc-before-return t)
    (check (eq (gethash 1 table) ':one))
    (finalize-transient (lambda () (setf (gethash 2 table) ':from-finalizer)))
    (setq gc-before-return t)
    (setf (gethash 2 table) ':from-outer)
    (check (eq (gethash 2 table) ':from-outer))
    (check (remhash 2 table))
    (check (null (nth-value 1 (gethash 2 table))))
    ;; Colliding cluster of 6 entries under constant hash to exercise >4 cluster
    ;; allocation + generation re-check in %TRY-REMOVE.
    (let* ((collide-gc nil)
           (ctab (make-hash-table :test #'eql
                                  :hash-function (lambda (x)
                                                   (declare (ignore x))
                                                   (when collide-gc
                                                     (setq collide-gc nil)
                                                     (miser-internal/kernel/primitives:%primitive
                                                      'gc nil))
                                                   7))))
      (dotimes (i 7)
        (setf (gethash i ctab) i))
      (finalize-transient
       (lambda ()
         (dotimes (i 64)
           (setf (gethash (+ 100 i) ctab) i))))
      (setq collide-gc t)
      (check (remhash 0 ctab))
      (check (null (nth-value 1 (gethash 0 ctab))))
      (dotimes (i 6)
        (check (eql (gethash (+ i 1) ctab) (+ i 1))))
      (check (= (hash-table-count ctab) 70))))
  (let ((sync-table (make-hash-table :test 'eql :synchronized t))
        (lock-free nil))
    (setf (gethash 1 sync-table) ':one)
    (finalize-transient
     (lambda ()
       (let ((lock (miser-internal/kernel/hash-tables::%table-lock sync-table)))
         (when (miser-internal/kernel/locks:try-grab-lock lock -1)
           (miser-internal/kernel/locks:release-lock lock -1)
           (setq lock-free t)))))
    (miser-ext:with-locked-hash-table (sync-table)
      (collect-heap)
      (check (eq (gethash 1 sync-table) ':one))
      (check (not lock-free)))
    (check lock-free)
    (let* ((gc-once t)
           (free-in-get nil)
           (tab (make-hash-table :test #'eql
                                 :hash-function (lambda (x)
                                                  (when gc-once
                                                    (setq gc-once nil)
                                                    (collect-heap))
                                                  (sxhash x))
                                 :synchronized t)))
      (setf (gethash 'a tab) 10)
      (setq gc-once t)
      (finalize-transient
       (lambda ()
         (let ((lock (miser-internal/kernel/hash-tables::%table-lock tab)))
           (when (miser-internal/kernel/locks:try-grab-lock lock -1)
             (miser-internal/kernel/locks:release-lock lock -1)
             (setq free-in-get t)))))
      (check (eql (gethash 'a tab) 10))
      (check free-in-get)))
  (let ((table (make-hash-table :test 'eql))
        (flushed nil))
    (finalize-transient (lambda () (setq flushed t)))
    (block escaped
      (miser-ext:with-locked-hash-table (table)
        (collect-heap)
        (setf (gethash (expt 3 150) table) 2)
        (check (not flushed))
        (return-from escaped nil)))
    (check flushed))
  (let ((lock (miser-internal/kernel/locks:make-lock))
        (table (make-hash-table :test 'eql))
        (ran nil)
        (ran-under-lock nil))
    (finalize-transient
     (lambda ()
       (setq ran t)
       (when (miser-internal/kernel/locks:lock-owner lock)
         (setq ran-under-lock t))))
    (miser-internal/kernel/locks:call-with-system-lock
     lock
     (lambda ()
       (collect-heap)
       (setf (gethash (expt 5 150) table) t)
       (check (not ran))))
    (miser-internal/kernel/hash-tables:run-pending-finalizers)
    (check ran)
    (check (not ran-under-lock))))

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

(deftest finalizers-of-young-and-old-objects
  (let ((ballast (make-array 3000000 :initial-element 0))
        (counts (make-array 5 :initial-element 0))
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
    (check (equalp counts #(0 0 0 0 1)))
    (check (equalp holder #((old 0) (old 1) (young 2) ((young 3)) nil nil)))
    ;; An old object that has died goes with the next collection of all.
    (setf (svref holder 0) nil (svref holder 2) nil (car (svref holder 3)) nil)
    (make-garbage 24)
    (miser-ext:gc)
    (check (equalp counts #(1 0 1 1 1)))
    ;; What a finalizer stores in an old object lives on.
    (%publish-when-dead holder (list 'state (list 1 2 3)))
    (make-garbage 24)
    (miser-ext:gc)
    (make-garbage 24)
    (check (equal (svref holder 5) '(state (1 2 3))))
    (check (equal (svref holder 1) '(old 1)))
    (check (eql (length ballast) 3000000))))

(deftest bytes-consed
  ;; The count grows with allocation and does not fall when garbage is collected.
  (let ((before (miser-ext:get-bytes-consed)))
    (check (typep before '(integer 0)))
    (check (plusp (length (make-array 100000))))
    (miser-ext:gc)
    (check (>= (miser-ext:get-bytes-consed) (+ before 800000)))))
