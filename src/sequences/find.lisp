(defpackage #:miser-internal/sequences/find
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/arrays/storage #:miser-internal/sequences/common)
  (:import-from #:miser-internal/kernel/lists #:simplest-test)
  (:import-from #:miser-internal/kernel/strings #:search-strings)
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
           (do-list-range (tail sequence start end index (values found found-index))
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

(macrolet ((search-list (item list key test &optional position-p)
             (flet ((scan (keyed)
                      `(do ((tail ,list (cdr tail))
                            ,@(when position-p '((index 0 (1+ index)))))
                           ((atom tail)
                            (when tail (check-list-end tail ,(if position-p 'index 0) nil))
                            nil)
                         (let ((element (car tail)))
                           (when ,(case test
                                    ((:eq) `(eq ,item ,keyed))
                                    ((:eql) `(eql ,item ,keyed))
                                    (otherwise `(funcall ,test ,item ,keyed)))
                             (return ,(if position-p 'index 'element)))))))
               `(cond (,key ,(scan `(funcall ,key element)))
                      (t ,(scan 'element))))))
  (defun %find-list-eq (item list key)
    (search-list item list key :eq))

  (defun %find-list-eql (item list key)
    (search-list item list key :eql))

  (defun %find-list-test (item list key test)
    (search-list item list key test))

  (defun %position-list-item (item list test key)
    (let ((test (simplest-test item test)))
      (cond ((eq test 'eq) (search-list item list key :eq t))
            ((eq test 'eql) (search-list item list key :eql t))
            (t (search-list item list key test t))))))

(defun %string-position (character string from-end)
  "Return the index of the first CHARACTER in the simple STRING, or of the last if
FROM-END, or NIL. Characters are immediate, and in a string of ASCII a byte is a
character: the VM scans a long one faster than a loop here can. Keep the step
constant on each path."
  (let ((length (%header-info string))
        (code (char-code character)))
    (cond ((and (= length (%byte-length string)) (< code 128))
           (cond (from-end
                  (do ((i (1- length) (1- i)))
                      ((minusp i) nil)
                    (when (eq code (%byte-ref string i))
                      (return i))))
                 ((< length 16)
                  (dotimes (i length nil)
                    (when (eq code (%byte-ref string i))
                      (return i))))
                 (t (let ((i (%primitive 'scan-bytes string 0 length code code)))
                      (and (< i length) i)))))
          (from-end
           (do ((i (1- length) (1- i)))
               ((minusp i) nil)
             (when (eq character (schar string i))
               (return i))))
          (t (dotimes (i length nil)
               (when (eq character (schar string i))
                 (return i)))))))

(eval-when (:compile-toplevel :execute)
  (defmacro %character-search-p ()
    "For a character in a whole simple string, EQL and CHAR= agree, and the scan
needs no predicate closure or indirect calls."
    '(and (characterp item) (simple-string-p sequence)
          (eql start 0) (null end) (null key) (null test-not)
          (or (null test) (eq test #'char=) (eq test #'eql)
              (eq test 'char=) (eq test 'eql)))))

(defun find (item sequence &key from-end test test-not (start 0) end key)
  "Return the first element of SEQUENCE from START to END, or the last if FROM-END,
whose key satisfies the test against ITEM, or NIL."
  (cond ((and (listp sequence) (null from-end) (eql start 0) (null end) (null test-not))
         (let ((test (cond (test (simplest-test item test)) (t 'eql))))
           (cond ((null sequence) nil)
                 ((eq test 'eq) (%find-list-eq item sequence key))
                 ((eq test 'eql) (%find-list-eql item sequence key))
                 (t (%find-list-test item sequence key test)))))
        ((%character-search-p)
         (and (%string-position item sequence from-end) item))
        (t (with-item-predicate (predicate item test test-not)
             (values (%find predicate sequence from-end start end key))))))

(defun position (item sequence &key from-end test test-not (start 0) end key)
  "Return the index of the first element of SEQUENCE from START to END, or the last
if FROM-END, whose key satisfies the test against ITEM, or NIL."
  (cond ((and (listp sequence) (null from-end) (eql start 0) (null end) (null test-not))
         (and sequence (%position-list-item item sequence test key)))
        ((%character-search-p) (%string-position item sequence from-end))
        (t (with-item-predicate (predicate item test test-not)
             (nth-value 1 (%find predicate sequence from-end start end key))))))

(defun find-if (predicate sequence &key from-end (start 0) end key)
  "Return the first element of SEQUENCE from START to END, or the last if FROM-END,
whose key satisfies PREDICATE, or NIL."
  (values (%find predicate sequence from-end start end key)))

(defun find-if-not (predicate sequence &key from-end (start 0) end key)
  "Return the first element of SEQUENCE from START to END, or the last if FROM-END,
whose key does not satisfy PREDICATE, or NIL."
  (with-not-predicate (pred predicate)
    (values (%find pred sequence from-end start end key))))

(defun position-if (predicate sequence &key from-end (start 0) end key)
  "Return the index of the first element of SEQUENCE from START to END, or the last
if FROM-END, whose key satisfies PREDICATE, or NIL."
  (nth-value 1 (%find predicate sequence from-end start end key)))

(defun position-if-not (predicate sequence &key from-end (start 0) end key)
  "Return the index of the first element of SEQUENCE from START to END, or the last
if FROM-END, whose key does not satisfy PREDICATE, or NIL."
  (with-not-predicate (pred predicate)
    (nth-value 1 (%find pred sequence from-end start end key))))

(defun %count (predicate sequence from-end start end key)
  "Return the number of elements of SEQUENCE from START to END whose keys satisfy
PREDICATE, which is called on them from the end if FROM-END."
  (let ((count 0))
    (do-sequence-range (element sequence from-end start end)
      (when (funcall predicate (apply-key key element))
        (setq count (1+ count))))
    count))

(defun count (item sequence &key from-end test test-not (start 0) end key)
  "Return the number of elements of SEQUENCE from START to END whose keys satisfy the
test against ITEM."
  (with-item-predicate (predicate item test test-not)
    (%count predicate sequence from-end start end key)))

(defun count-if (predicate sequence &key from-end (start 0) end key)
  "Return the number of elements of SEQUENCE from START to END whose keys satisfy
PREDICATE."
  (%count predicate sequence from-end start end key))

(defun count-if-not (predicate sequence &key from-end (start 0) end key)
  "Return the number of elements of SEQUENCE from START to END whose keys do not
satisfy PREDICATE."
  (with-not-predicate (pred predicate)
    (%count pred sequence from-end start end key)))

(defun mismatch (sequence-1 sequence-2 &key from-end test test-not key (start1 0) end1
                                            (start2 0) end2)
  "Return the index in SEQUENCE-1 of the first element, from START1 to END1, that
does not match the corresponding element of SEQUENCE-2, from START2 to END2, or
the index where the shorter range ends; or NIL if they match entirely. If
FROM-END, compare from the ends, and return one more than the index of the last
element that does not match."
  (with-two-argument-test (test test test-not)
    (with-random-access (data-1 offset-1 end1) (sequence-1 start1 end1)
      (with-random-access (data-2 offset-2 end2) (sequence-2 start2 end2)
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
  (with-two-argument-test (test-fn test test-not)
    (with-random-access (data-1 offset-1 end1) (sequence-1 start1 end1)
      (with-random-access (data-2 offset-2 end2) (sequence-2 start2 end2)
        (let ((length (- end1 start1))
              (last (- end2 (- end1 start1)))
              (same-p (and (null test-not) (null key)
                           (or (null test) (eq test 'eql) (eq test #'eql)
                               (eq test 'char=) (eq test #'char=)))))
          (flet ((match-at-p (position)
                   (dotimes (i length t)
                     (unless (funcall test-fn
                                      (apply-key key (%aref1 data-1 (+ offset-1 start1 i)))
                                      (apply-key key (%aref1 data-2 (+ offset-2 position i))))
                       (return nil)))))
            (cond ((and same-p (simple-string-p data-1) (simple-string-p data-2))
                   (let ((index (search-strings data-1 (+ offset-1 start1) (+ offset-1 end1)
                                                data-2 (+ offset-2 start2) (+ offset-2 end2)
                                                from-end)))
                     (and index (- index offset-2))))
                  (from-end
                   (do ((position last (1- position)))
                       ((< position start2) nil)
                     (when (match-at-p position)
                       (return position))))
                  (t
                   (do ((position start2 (1+ position)))
                       ((> position last) nil)
                     (when (match-at-p position)
                       (return position)))))))))))
