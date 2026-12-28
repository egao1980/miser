(defpackage #:miser-internal/sequences/find
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/arrays/storage #:miser-internal/sequences/common)
  (:documentation
   "Searching sequences (CLHS 17): FIND, POSITION, and COUNT with their -IF and
-IF-NOT forms, SEARCH, and MISMATCH."))

(in-package #:miser-internal/sequences/find)

(defun %find (predicate sequence from-end start end key)
  "Return the first element of SEQUENCE from START to END, or the last if FROM-END,
whose key satisfies PREDICATE, and its index; or NIL and NIL."
  (cond ((and (listp sequence) (null from-end) (eql start 0) (null end) (null key))
         (do ((tail sequence (cdr tail))
              (index 0 (1+ index)))
             ((atom tail)
              (when tail
                (check-list-end tail index nil))
              (values nil nil))
           (let ((element (car tail)))
             (when (funcall predicate element)
               (return (values element index))))))
        ((listp sequence)
         (let ((found nil)
               (found-index nil))
           (do ((tail (list-start sequence start end) (cdr tail))
                (index start (1+ index)))
               ((or (atom tail) (and end (>= index end)))
                (check-list-end tail index end)
                (values found found-index))
             (let ((element (car tail)))
               (when (funcall predicate (apply-key key element))
                 (cond (from-end (setq found element
                                       found-index index))
                       (t (return (values element index)))))))))
        ((vectorp sequence)
         (let ((end (vector-bounds sequence start end))
               (step 1))
           (when from-end
             (rotatef start end)
             (setq start (1- start)
                   end (1- end)
                   step -1))
           (multiple-value-bind (data offset) (array-data sequence)
             (do ((index start (+ index step)))
                 ((= index end) (values nil nil))
               (let ((element (%aref1 data (+ offset index))))
                 (when (funcall predicate (apply-key key element))
                   (return (values element index))))))))
        (t (sequence-error sequence))))

(defun %find-list-eq (item list key)
  (cond (key
         (do ((tail list (cdr tail)))
             ((atom tail) (when tail (check-list-end tail 0 nil)) nil)
           (let ((element (car tail)))
             (when (eq item (funcall key element))
               (return element)))))
        (t
         (do ((tail list (cdr tail)))
             ((atom tail) (when tail (check-list-end tail 0 nil)) nil)
           (let ((element (car tail)))
             (when (eq item element)
               (return element)))))))

(defun %find-list-eql (item list key)
  (cond (key
         (do ((tail list (cdr tail)))
             ((atom tail) (when tail (check-list-end tail 0 nil)) nil)
           (let ((element (car tail)))
             (when (eql item (funcall key element))
               (return element)))))
        (t
         (do ((tail list (cdr tail)))
             ((atom tail) (when tail (check-list-end tail 0 nil)) nil)
           (let ((element (car tail)))
             (when (eql item element)
               (return element)))))))

(defun %find-list-test (item list key test)
  (cond (key
         (do ((tail list (cdr tail)))
             ((atom tail) (when tail (check-list-end tail 0 nil)) nil)
           (let ((element (car tail)))
             (when (funcall test item (funcall key element))
               (return element)))))
        (t
         (do ((tail list (cdr tail)))
             ((atom tail) (when tail (check-list-end tail 0 nil)) nil)
           (let ((element (car tail)))
             (when (funcall test item element)
               (return element)))))))

(defun %position-list-item (item list test key)
  (cond ((or (eq test 'eq) (eq test #'eq))
         (do ((tail list (cdr tail)) (index 0 (1+ index)))
             ((atom tail) (when tail (check-list-end tail index nil)) nil)
           (when (eq item (if key (funcall key (car tail)) (car tail)))
             (return index))))
        ((or (null test) (eq test 'eql) (eq test #'eql))
         (do ((tail list (cdr tail)) (index 0 (1+ index)))
             ((atom tail) (when tail (check-list-end tail index nil)) nil)
           (when (eql item (if key (funcall key (car tail)) (car tail)))
             (return index))))
        (t
         (do ((tail list (cdr tail)) (index 0 (1+ index)))
             ((atom tail) (when tail (check-list-end tail index nil)) nil)
           (when (funcall test item (if key (funcall key (car tail)) (car tail)))
             (return index))))))

(defun %find-item (item sequence from-end test test-not start end key)
  "Return the element and index as in %FIND. For a character in a simple string,
EQL and CHAR= agree, so the scan needs no predicate closure or indirect calls."
  (cond ((and (characterp item) (simple-string-p sequence)
              (eql start 0) (null end) (null key) (null test-not)
              (or (null test) (eq test 'char=) (eq test #'char=)
                  (eq test 'eql) (eq test #'eql)))
         ;; Characters are immediate. Keep the step constant on each path.
         (let ((length (%header-info sequence)))
           (if from-end
               (do ((i (1- length) (1- i)))
                   ((minusp i) (values nil nil))
                 (when (eq item (schar sequence i))
                   (return (values item i))))
               (dotimes (i length (values nil nil))
                 (when (eq item (schar sequence i))
                   (return (values item i)))))))
        (t (%find (item-predicate item test test-not) sequence from-end start end key))))

(defun find (item sequence &key from-end test test-not (start 0) end key)
  "Return the first element of SEQUENCE from START to END, or the last if FROM-END,
whose key satisfies the test against ITEM, or NIL."
  (cond ((and (listp sequence) (null from-end) (eql start 0) (null end) (null test-not))
         (cond ((null sequence) nil)
               ((or (eq test 'eq) (eq test #'eq)
                    ;; For a symbol or a fixnum, EQUAL is the same.
                    (and (or (symbolp item) (%typep item ':fixnum))
                         (or (eq test #'equal) (eq test 'equal))))
                (%find-list-eq item sequence key))
               ((or (null test) (eq test 'eql) (eq test #'eql)) (%find-list-eql item sequence key))
               (t (%find-list-test item sequence key test))))
        (t (values (%find-item item sequence from-end test test-not start end key)))))

(defun find-if (predicate sequence &key from-end (start 0) end key)
  "Return the first element of SEQUENCE from START to END, or the last if FROM-END,
whose key satisfies PREDICATE, or NIL."
  (values (%find predicate sequence from-end start end key)))

(defun find-if-not (predicate sequence &key from-end (start 0) end key)
  "Return the first element of SEQUENCE from START to END, or the last if FROM-END,
whose key does not satisfy PREDICATE, or NIL."
  (values (%find (not-predicate predicate) sequence from-end start end key)))

(defun position (item sequence &key from-end test test-not (start 0) end key)
  "Return the index of the first element of SEQUENCE from START to END, or the last
if FROM-END, whose key satisfies the test against ITEM, or NIL."
  (cond ((and (listp sequence) (null from-end) (eql start 0) (null end) (null test-not))
         (and sequence (%position-list-item item sequence test key)))
        (t (nth-value 1 (%find-item item sequence from-end test test-not start end key)))))

(defun position-if (predicate sequence &key from-end (start 0) end key)
  "Return the index of the first element of SEQUENCE from START to END, or the last
if FROM-END, whose key satisfies PREDICATE, or NIL."
  (nth-value 1 (%find predicate sequence from-end start end key)))

(defun position-if-not (predicate sequence &key from-end (start 0) end key)
  "Return the index of the first element of SEQUENCE from START to END, or the last
if FROM-END, whose key does not satisfy PREDICATE, or NIL."
  (nth-value 1 (%find (not-predicate predicate) sequence from-end start end key)))

(defun %count (predicate sequence from-end start end key)
  "Return the number of elements of SEQUENCE from START to END whose keys satisfy
PREDICATE, which is called on them from the end if FROM-END."
  (let ((count 0))
    (cond ((and (listp sequence) (not from-end))
           (do ((tail (list-start sequence start end) (cdr tail))
                (index start (1+ index)))
               ((or (atom tail) (and end (>= index end)))
                (check-list-end tail index end))
             (when (funcall predicate (apply-key key (car tail)))
               (setq count (1+ count)))))
          (t (multiple-value-bind (data offset end) (random-access sequence start end)
               (dotimes (i (- end start))
                 (let ((index (cond (from-end (- end i 1))
                                    (t (+ start i)))))
                   (when (funcall predicate (apply-key key (%aref1 data (+ offset index))))
                     (setq count (1+ count))))))))
    count))

(defun count (item sequence &key from-end test test-not (start 0) end key)
  "Return the number of elements of SEQUENCE from START to END whose keys satisfy the
test against ITEM."
  (%count (item-predicate item test test-not) sequence from-end start end key))

(defun count-if (predicate sequence &key from-end (start 0) end key)
  "Return the number of elements of SEQUENCE from START to END whose keys satisfy
PREDICATE."
  (%count predicate sequence from-end start end key))

(defun count-if-not (predicate sequence &key from-end (start 0) end key)
  "Return the number of elements of SEQUENCE from START to END whose keys do not
satisfy PREDICATE."
  (%count (not-predicate predicate) sequence from-end start end key))

(defun %string-test (sequence-1 sequence-2 test test-not key)
  "Return :SAME or :FOLDED if SEQUENCE-1 and SEQUENCE-2 are simple strings whose
characters match under these arguments if they are the same, or the same
ignoring case; or NIL."
  (cond ((or key test-not (not (simple-string-p sequence-1)) (not (simple-string-p sequence-2))) nil)
        ((or (null test) (eq test 'eql) (eq test #'eql) (eq test 'char=) (eq test #'char=)
             (eq test 'equal) (eq test #'equal) (eq test 'eq) (eq test #'eq))
         ':same)
        ((or (eq test 'char-equal) (eq test #'char-equal) (eq test 'equalp) (eq test #'equalp))
         ':folded)))

(defun %mismatch-strings (string-1 string-2 folded start1 end1 start2 end2)
  "MISMATCH of simple strings."
  (let ((order (%primitive 'compare-strings string-1 start1 end1 string-2 start2 end2 folded)))
    (cond ((= order 0) nil)
          (t (+ start1 (abs order) -1)))))

(defun %search-string (string-1 string-2 folded from-end start1 end1 start2 end2)
  "SEARCH of simple strings."
  (let ((index (%primitive 'search-string string-1 start1 end1 string-2 start2 end2
                           folded from-end)))
    (and index (+ start2 index))))

(defun mismatch (sequence-1 sequence-2 &key from-end test test-not key (start1 0) end1
                                            (start2 0) end2)
  "Return the index in SEQUENCE-1 of the first element, from START1 to END1, that
does not match the corresponding element of SEQUENCE-2, from START2 to END2, or
the index where the shorter range ends; or NIL if they match entirely. If
FROM-END, compare from the ends, and return one more than the index of the last
element that does not match."
  (let ((kind (and (not from-end) (%string-test sequence-1 sequence-2 test test-not key))))
    (when kind
      (return-from mismatch
        (%mismatch-strings sequence-1 sequence-2 (eq kind ':folded) start1 end1 start2 end2))))
  (let ((test (two-argument-test test test-not)))
    (multiple-value-bind (data-1 offset-1 end1) (random-access sequence-1 start1 end1)
      (multiple-value-bind (data-2 offset-2 end2) (random-access sequence-2 start2 end2)
        (flet ((match-p (index-1 index-2)
                 (funcall test (apply-key key (%aref1 data-1 (+ offset-1 index-1)))
                          (apply-key key (%aref1 data-2 (+ offset-2 index-2))))))
          (cond (from-end
                 (do ((index-1 (1- end1) (1- index-1))
                      (index-2 (1- end2) (1- index-2)))
                     ((or (< index-1 start1) (< index-2 start2)
                          (not (match-p index-1 index-2)))
                      (cond ((and (< index-1 start1) (< index-2 start2)) nil)
                            (t (1+ index-1))))))
                (t
                 (do ((index-1 start1 (1+ index-1))
                      (index-2 start2 (1+ index-2)))
                     ((or (>= index-1 end1) (>= index-2 end2)
                          (not (match-p index-1 index-2)))
                      (cond ((and (>= index-1 end1) (>= index-2 end2)) nil)
                            (t index-1)))))))))))

(defun search (sequence-1 sequence-2 &key from-end test test-not key (start1 0) end1
                                          (start2 0) end2)
  "Return the index in SEQUENCE-2 of the first subsequence, from START2 to END2, that
matches the elements of SEQUENCE-1 from START1 to END1, or of the last if
FROM-END, or NIL if there is none."
  (let ((kind (%string-test sequence-1 sequence-2 test test-not key)))
    (when kind
      (return-from search
        (%search-string sequence-1 sequence-2 (eq kind ':folded) from-end start1 end1 start2 end2))))
  (let ((test (two-argument-test test test-not)))
    (multiple-value-bind (data-1 offset-1 end1) (random-access sequence-1 start1 end1)
      (multiple-value-bind (data-2 offset-2 end2) (random-access sequence-2 start2 end2)
        (let ((length (- end1 start1))
              (last (- end2 (- end1 start1))))
          (flet ((match-at-p (position)
                   (dotimes (i length t)
                     (unless (funcall test
                                      (apply-key key (%aref1 data-1 (+ offset-1 start1 i)))
                                      (apply-key key (%aref1 data-2 (+ offset-2 position i))))
                       (return nil)))))
            (cond (from-end
                   (do ((position last (1- position)))
                       ((< position start2) nil)
                     (when (match-at-p position)
                       (return position))))
                  (t
                   (do ((position start2 (1+ position)))
                       ((> position last) nil)
                     (when (match-at-p position)
                       (return position)))))))))))
