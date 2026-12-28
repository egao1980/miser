(defpackage #:miser-internal/sequences/remove
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/arrays/storage #:miser-internal/sequences/common)
  (:documentation
   "Removing and substituting elements of sequences (CLHS 17): REMOVE, DELETE,
SUBSTITUTE, and NSUBSTITUTE with their -IF and -IF-NOT forms, REMOVE-DUPLICATES,
and DELETE-DUPLICATES.

Each first marks the elements to remove or replace, a bit per element of the
range, calling the test at most once per element, and then makes the result.
DELETE reuses the conses of a list; for a vector it makes a new one, as REMOVE
does."))

(in-package #:miser-internal/sequences/remove)

;;;; Marking

(defun %mark-bit (marks index)
  (%set-aref1 marks index 1))

(defun %marked-p (marks index)
  (= (%aref1 marks index) 1))

(defun %mark (predicate sequence from-end start end count key)
  "Return a simple bit vector with a bit for each element of SEQUENCE from START to
END, set for the elements whose keys satisfy PREDICATE, at most COUNT of them if
COUNT is not NIL, the last ones if FROM-END; the number of bits set; and END, or
the length of SEQUENCE if END is NIL. PREDICATE is called on the elements in
order, from the last if FROM-END, until COUNT of them satisfy it."
  (let* ((end (sequence-bounds sequence start end))
         (marks (%allocate-vector ':bit-vector (- end start)))
         (marked 0))
    (flet ((test (element index)
             (when (funcall predicate (apply-key key element))
               (%mark-bit marks index)
               (setq marked (1+ marked)))))
      (cond ((and (listp sequence) (not from-end))
             (let ((tail (nthcdr start sequence)))
               (dotimes (index (- end start))
                 (when (and count (= marked count))
                   (return))
                 (test (car tail) index)
                 (setq tail (cdr tail)))))
            (t (multiple-value-bind (data offset)
                   (cond ((listp sequence) (values (list-elements sequence start end) (- start)))
                         (t (array-data sequence)))
                 (dotimes (i (- end start))
                   (when (and count (= marked count))
                     (return))
                   (let ((index (cond (from-end (- end start i 1))
                                      (t i))))
                     (test (%aref1 data (+ offset start index)) index)))))))
    (values marks marked end)))

(defun %duplicate-p (test keys marks index from-end)
  "True if the key at INDEX of the simple vector KEYS matches, under TEST, the key of
a later element, called with the earlier key first; or if FROM-END, the key of an
earlier element that is not marked in MARKS, called with the later key first."
  (cond (from-end
         (dotimes (i index nil)
           (when (and (not (%marked-p marks i))
                      (funcall test (svref keys index) (svref keys i)))
             (return t))))
        (t (do ((i (1+ index) (1+ i)))
               ((>= i (%header-info keys)) nil)
             (when (funcall test (svref keys index) (svref keys i))
               (return t))))))

(defun %hash-test (test test-not)
  "Return the hash table test that is equivalent to TEST and TEST-NOT, or NIL."
  (and (null test-not)
       (member test (list nil 'eq 'eql 'equal 'equalp #'eq #'eql #'equal #'equalp))
       (or test 'eql)))

(defun %mark-duplicates (sequence from-end test test-not start end key)
  "Return a simple bit vector with a bit for each element of SEQUENCE from START to
END, set for those that REMOVE-DUPLICATES removes: those whose keys match the key
of a later element or, if FROM-END, of an earlier one that is kept; the number of
bits set; and END, or the length of SEQUENCE if END is NIL."
  (multiple-value-bind (data offset end) (random-access sequence start end)
    (let* ((count (- end start))
           (marks (%allocate-vector ':bit-vector count))
           (marked 0)
           (keys (%allocate-vector ':simple-vector count))
           (hash-test (and (> count 16) (%hash-test test test-not)))
           (table (and hash-test (make-hash-table :test hash-test)))
           (test (two-argument-test test test-not)))
      (dotimes (index count)
        (setf (svref keys index) (apply-key key (%aref1 data (+ offset start index)))))
      (dotimes (i count)
        (let ((index (cond ((or from-end (null table)) i)
                           (t (- count i 1)))))
          (when (cond (table (shiftf (gethash (svref keys index) table) t))
                      (t (%duplicate-p test keys marks index from-end)))
            (%mark-bit marks index)
            (setq marked (1+ marked)))))
      (values marks marked end))))

;;;; Removing

(defun %copy-prefix (list count)
  "Return a copy of the first COUNT conses of LIST, sharing the rest of LIST."
  (let* ((head (list nil))
         (last head))
    (dotimes (index count)
      (setf (cdr last) (list (car list))
            last (cdr last)
            list (cdr list)))
    (setf (cdr last) list)
    (cdr head)))

(defun %drop (sequence start end marks marked destructive)
  "Return SEQUENCE without its elements from START to END whose bits are set in
MARKS, of which there are MARKED, reusing the conses of a list if DESTRUCTIVE."
  (cond ((zerop marked) sequence)
        ((listp sequence)
         (let* ((list (cond (destructive sequence)
                            (t (%copy-prefix sequence end))))
                (head (cons nil list))
                (previous (nthcdr start head)))
           (dotimes (index (- end start))
             (cond ((%marked-p marks index) (setf (cdr previous) (cddr previous)))
                   (t (setq previous (cdr previous)))))
           (cdr head)))
        (t (let* ((length (vector-length sequence))
                  (elements (%allocate-vector ':simple-vector (- length marked)))
                  (next start))
             (replace-elements elements 0 sequence 0 start)
             (multiple-value-bind (data offset) (array-data sequence)
               (dotimes (index (- end start))
                 (unless (%marked-p marks index)
                   (setf (svref elements next) (%aref1 data (+ offset start index)))
                   (setq next (1+ next)))))
             (replace-elements elements next sequence end (- length end))
             (vector-from-elements (array-data-code sequence) elements)))))

(defun %remove-from-list (predicate list count key)
  "Do what %REMOVE does with the whole LIST, from its start, in one walk."
  (let ((left count)
        (tail list))
    (flet ((matchp (element)
             (and (or (null left) (plusp left))
                  (funcall predicate (apply-key key element))
                  (progn (when left (decf left)) t))))
      (declare (inline matchp))
      ;; Nothing is copied before there is something to remove.
      (loop
        (when (null tail)
          (return-from %remove-from-list list))
        (when (matchp (car tail))
          (return))
        (setq tail (cdr tail)))
      (let* ((head (list nil))
             (last head))
        (flet ((add (element)
                 (let ((cell (list element)))
                   (setf (cdr last) cell)
                   (setq last cell))))
          (declare (inline add))
          (loop
            (when (eq list tail)
              (return))
            (add (car list))
            (setq list (cdr list)))
          (loop
            (setq tail (cdr tail))
            (when (null tail)
              (return (cdr head)))
            (let ((element (car tail)))
              (unless (matchp element)
                (add element)))))))))

(defun %delete-from-list (predicate list count key)
  "Do what %REMOVE does with the whole LIST if it may be changed."
  (let* ((left count)
         (head (cons nil list))
         (last head)
         (tail list))
    (loop
      (when (null tail)
        (return (cdr head)))
      (cond ((and (or (null left) (plusp left))
                  (funcall predicate (apply-key key (car tail))))
             (when left (decf left))
             (setf (cdr last) (cdr tail)))
            (t (setq last tail)))
      (setq tail (cdr tail)))))

(defun %remove (predicate sequence from-end start end count key destructive)
  (let ((count (check-count count)))
    (cond ((and (listp sequence) (not from-end) (eql start 0) (null end))
           (cond (destructive (%delete-from-list predicate sequence count key))
                 (t (%remove-from-list predicate sequence count key))))
          (t (multiple-value-bind (marks marked end)
                 (%mark predicate sequence from-end start end count key)
               (%drop sequence start end marks marked destructive))))))

(defun remove (item sequence &key from-end test test-not (start 0) end count key)
  "Return a sequence like SEQUENCE without the elements from START to END whose keys
satisfy the test against ITEM: at most COUNT of them, the last ones if FROM-END."
  (%remove (item-predicate item test test-not) sequence from-end start end count key nil))

(defun remove-if (predicate sequence &key from-end (start 0) end count key)
  "Return a sequence like SEQUENCE without the elements from START to END whose keys
satisfy PREDICATE: at most COUNT of them, the last ones if FROM-END."
  (%remove predicate sequence from-end start end count key nil))

(defun remove-if-not (predicate sequence &key from-end (start 0) end count key)
  "Return a sequence like SEQUENCE without the elements from START to END whose keys
do not satisfy PREDICATE: at most COUNT of them, the last ones if FROM-END."
  (%remove (not-predicate predicate) sequence from-end start end count key nil))

(defun delete (item sequence &key from-end test test-not (start 0) end count key)
  "Like REMOVE, but SEQUENCE may be destroyed."
  (%remove (item-predicate item test test-not) sequence from-end start end count key t))

(defun delete-if (predicate sequence &key from-end (start 0) end count key)
  "Like REMOVE-IF, but SEQUENCE may be destroyed."
  (%remove predicate sequence from-end start end count key t))

(defun delete-if-not (predicate sequence &key from-end (start 0) end count key)
  "Like REMOVE-IF-NOT, but SEQUENCE may be destroyed."
  (%remove (not-predicate predicate) sequence from-end start end count key t))

(defun remove-duplicates (sequence &key from-end test test-not (start 0) end key)
  "Return a sequence like SEQUENCE without each element from START to END whose key
matches the key of a later element there or, if FROM-END, of an earlier one that
is kept."
  (when (and (listp sequence) (null (cdr sequence))
             (eql start 0) (null end) (null key) (not (and test test-not)))
    (return-from remove-duplicates sequence))
  (multiple-value-bind (marks marked end)
      (%mark-duplicates sequence from-end test test-not start end key)
    (%drop sequence start end marks marked nil)))

(defun delete-duplicates (sequence &key from-end test test-not (start 0) end key)
  "Like REMOVE-DUPLICATES, but SEQUENCE may be destroyed."
  (multiple-value-bind (marks marked end)
      (%mark-duplicates sequence from-end test test-not start end key)
    (%drop sequence start end marks marked t)))

;;;; Substituting

(defun %replace-marked (new marks)
  "Return a function that stores NEW in the elements of a simple vector whose bits
are set in MARKS, as CALL-WITH-ELEMENTS calls it."
  (lambda (elements low high)
    (dotimes (index (- high low))
      (when (%marked-p marks index)
        (setf (svref elements (+ low index)) new)))))

(defun %substitute (new predicate sequence from-end start end count key destructive)
  (multiple-value-bind (marks marked end)
      (%mark predicate sequence from-end start end (check-count count) key)
    (cond ((zerop marked) sequence)
          ((listp sequence)
           (let* ((list (cond (destructive sequence)
                              (t (%copy-prefix sequence end))))
                  (tail (nthcdr start list)))
             (dotimes (index (- end start) list)
               (when (%marked-p marks index)
                 (setf (car tail) new))
               (setq tail (cdr tail)))))
          (t (let ((vector (cond (destructive sequence)
                                 (t (copy-seq sequence)))))
               (call-with-elements (%replace-marked new marks) vector start end)
               vector)))))

(defun substitute (newitem olditem sequence &key from-end test test-not (start 0) end count
                                                 key)
  "Return a sequence like SEQUENCE with NEWITEM in place of the elements from START
to END whose keys satisfy the test against OLDITEM: at most COUNT of them, the
last ones if FROM-END."
  (%substitute newitem (item-predicate olditem test test-not) sequence from-end start end
               count key nil))

(defun substitute-if (newitem predicate sequence &key from-end (start 0) end count key)
  "Return a sequence like SEQUENCE with NEWITEM in place of the elements from START
to END whose keys satisfy PREDICATE: at most COUNT of them, the last ones if
FROM-END."
  (%substitute newitem predicate sequence from-end start end count key nil))

(defun substitute-if-not (newitem predicate sequence &key from-end (start 0) end count key)
  "Return a sequence like SEQUENCE with NEWITEM in place of the elements from START
to END whose keys do not satisfy PREDICATE: at most COUNT of them, the last ones
if FROM-END."
  (%substitute newitem (not-predicate predicate) sequence from-end start end count key nil))

(defun nsubstitute (newitem olditem sequence &key from-end test test-not (start 0) end count
                                                  key)
  "Like SUBSTITUTE, but SEQUENCE is changed and returned."
  (%substitute newitem (item-predicate olditem test test-not) sequence from-end start end
               count key t))

(defun nsubstitute-if (newitem predicate sequence &key from-end (start 0) end count key)
  "Like SUBSTITUTE-IF, but SEQUENCE is changed and returned."
  (%substitute newitem predicate sequence from-end start end count key t))

(defun nsubstitute-if-not (newitem predicate sequence &key from-end (start 0) end count key)
  "Like SUBSTITUTE-IF-NOT, but SEQUENCE is changed and returned."
  (%substitute newitem (not-predicate predicate) sequence from-end start end count key t))
