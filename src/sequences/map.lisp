(defpackage #:miser-internal/sequences/map
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/arrays/storage #:miser-internal/sequences/common)
  (:documentation
   "Mapping over sequences (CLHS 17 and 5.3): MAP, MAP-INTO, EVERY, SOME, NOTEVERY,
NOTANY, and REDUCE."))

(in-package #:miser-internal/sequences/map)

(defun %vector-limit (sequences)
  "Return the least length of the vectors among SEQUENCES, or NIL if there are none."
  (let ((limit nil))
    (dolist (sequence sequences limit)
      (cond ((listp sequence))
            ((vectorp sequence)
             (let ((length (vector-length sequence)))
               (when (or (null limit) (< length limit))
                 (setq limit length))))
            (t (sequence-error sequence))))))

(defun %cursor (sequence)
  "Return a cursor over SEQUENCE: (:list tail), or (data offset) for a vector."
  (cond ((listp sequence) (list ':list sequence))
        (t (multiple-value-list (array-data sequence)))))

(defun %exhausted-p (cursor)
  "True if CURSOR is a list's and the list has no more elements."
  (let ((tail (second cursor)))
    (cond ((not (eq (first cursor) ':list)) nil)
          ((consp tail) nil)
          (t (check-list-end tail 0 nil)
             t))))

(defun %next (cursor index)
  "Return the element of CURSOR at INDEX, advancing CURSOR if it is a list's."
  (cond ((eq (first cursor) ':list)
         (let ((tail (second cursor)))
           (setf (second cursor) (cdr tail))
           (car tail)))
        (t (%aref1 (first cursor) (+ (second cursor) index)))))

(defun %stop-p (cursors index limit)
  "True if mapping over CURSORS stops at INDEX: at LIMIT, unless it is NIL, or
when a list has no more elements. Every list is checked for a dotted end."
  (let ((stop (and limit (>= index limit))))
    (dolist (cursor cursors stop)
      (when (%exhausted-p cursor)
        (setq stop t)))))

(defun %map (function sequences limit receiver)
  "Call RECEIVER with each index and the value of FUNCTION on the elements of
SEQUENCES at that index, in order, until LIMIT, if it is not NIL, or until a
sequence has no more elements."
  (let ((limit (let ((vector-limit (%vector-limit sequences)))
                 (cond ((and limit vector-limit) (min limit vector-limit))
                       (t (or limit vector-limit))))))
    (cond ((null sequences)
           (dotimes (index limit)
             (funcall receiver index (funcall function))))
          ((and (null (rest sequences)) (listp (first sequences)))
           (do ((tail (first sequences) (cdr tail))
                (index 0 (1+ index)))
               ((or (atom tail) (and limit (>= index limit)))
                (check-list-end tail index nil))
             (funcall receiver index (funcall function (car tail)))))
          ((null (rest sequences))
           (multiple-value-bind (data offset) (array-data (first sequences))
             (dotimes (index limit)
               (funcall receiver index (funcall function (%aref1 data (+ offset index)))))))
          ((null (cddr sequences))
           (let ((s1 (first sequences))
                 (s2 (second sequences)))
             (cond ((and (vectorp s1) (vectorp s2))
                    (multiple-value-bind (d1 o1) (array-data s1)
                      (multiple-value-bind (d2 o2) (array-data s2)
                        (dotimes (index limit)
                          (funcall receiver index
                                   (funcall function (%aref1 d1 (+ o1 index))
                                            (%aref1 d2 (+ o2 index))))))))
                   ((and (listp s1) (listp s2))
                    (do ((t1 s1 (cdr t1))
                         (t2 s2 (cdr t2))
                         (index 0 (1+ index)))
                        ((or (atom t1) (atom t2) (and limit (>= index limit)))
                         (when (atom t1) (check-list-end t1 index nil))
                         (when (atom t2) (check-list-end t2 index nil)))
                      (funcall receiver index (funcall function (car t1) (car t2)))))
                   ((listp s1)
                    (multiple-value-bind (d2 o2) (array-data s2)
                      (do ((t1 s1 (cdr t1))
                           (index 0 (1+ index)))
                          ((or (atom t1) (>= index limit))
                           (when (atom t1) (check-list-end t1 index nil)))
                        (funcall receiver index
                                 (funcall function (car t1) (%aref1 d2 (+ o2 index)))))))
                   (t
                    (multiple-value-bind (d1 o1) (array-data s1)
                      (do ((t2 s2 (cdr t2))
                           (index 0 (1+ index)))
                          ((or (atom t2) (>= index limit))
                           (when (atom t2) (check-list-end t2 index nil)))
                        (funcall receiver index
                                 (funcall function (%aref1 d1 (+ o1 index)) (car t2)))))))))
          (t (let ((cursors (mapcar '%cursor sequences)))
               (do ((index 0 (1+ index)))
                   ((%stop-p cursors index limit))
                 (funcall receiver index
                          (apply function (mapcar (lambda (cursor) (%next cursor index))
                                                  cursors)))))))))

(defun map (result-type function first-sequence &rest more-sequences)
  "Return a sequence of type RESULT-TYPE, or NIL if it is NIL, of the values of
FUNCTION on the elements of the sequences at each index, up to the shortest."
  (declare (%trusted-dynamic-extent more-sequences))
  (let ((sequences (cons first-sequence more-sequences)))
    (declare (%trusted-dynamic-extent sequences))
    (cond ((null result-type)
           (flet ((discard (index value) (declare (ignore index value))))
             (declare (%trusted-dynamic-extent #'discard))
             (%map function sequences nil #'discard))
           nil)
          (t (let* ((count (reduce 'min sequences :key 'length))
                    (elements (%allocate-vector ':simple-vector count)))
               (flet ((store (index value) (setf (svref elements index) value)))
                 (declare (%trusted-dynamic-extent #'store))
                 (%map function sequences count #'store))
               (sequence-from-elements result-type elements count))))))

(defun map-into (result-sequence function &rest sequences)
  "Store in RESULT-SEQUENCE the values of FUNCTION on the elements of SEQUENCES at
each index, up to the shortest of them and RESULT-SEQUENCE, and return it. A
vector's fill pointer, which is ignored, then becomes the number stored."
  (declare (%trusted-dynamic-extent sequences))
  (cond ((vectorp result-sequence)
         (multiple-value-bind (data offset) (array-data result-sequence)
           (let ((count 0))
             (flet ((store (index value)
                      (%set-aref1 data (+ offset index) value)
                      (setq count (1+ index))))
               (declare (%trusted-dynamic-extent #'store))
               (%map function sequences (array-dimension result-sequence 0) #'store))
             (when (array-has-fill-pointer-p result-sequence)
               (setf (fill-pointer result-sequence) count)))))
        (t (let ((tail result-sequence))
             (flet ((store (index value)
                      (declare (ignore index))
                      (setf (car tail) value)
                      (setq tail (cdr tail))))
               (declare (%trusted-dynamic-extent #'store))
               (%map function sequences (length result-sequence) #'store)))))
  result-sequence)

(defun %some (predicate first more every)
  "Test corresponding elements of FIRST and the sequences in MORE. Return the
first true value, or, if EVERY, NIL at the first false value; else return EVERY."
  (cond ((and (null more) (listp first))
         (do ((tail first (cdr tail)))
             ((atom tail)
              (when tail
                (check-list-end tail 0 nil))
              every)
           (let ((value (funcall predicate (car tail))))
             (cond (every (unless value (return nil)))
                   (value (return value))))))
        (t (block nil
             (let ((sequences (cons first more)))
               (declare (%trusted-dynamic-extent sequences))
               (flet ((check (index value)
                        (declare (ignore index))
                        (cond (every (unless value (return nil)))
                              (value (return value)))))
                 (declare (%trusted-dynamic-extent #'check))
                 (%map predicate sequences nil #'check)))
             every))))

(defun some (predicate first-sequence &rest more-sequences)
  "Return the first true value of PREDICATE on the elements of the sequences at an
index, or NIL."
  (declare (%trusted-dynamic-extent more-sequences))
  (%some predicate first-sequence more-sequences nil))

(defun every (predicate first-sequence &rest more-sequences)
  "True if PREDICATE is true of the elements of the sequences at every index."
  (declare (%trusted-dynamic-extent more-sequences))
  (%some predicate first-sequence more-sequences t))

(defun notany (predicate first-sequence &rest more-sequences)
  "True if PREDICATE is false of the elements of the sequences at every index."
  (declare (%trusted-dynamic-extent more-sequences))
  (not (%some predicate first-sequence more-sequences nil)))

(defun notevery (predicate first-sequence &rest more-sequences)
  "True if PREDICATE is false of the elements of the sequences at some index."
  (declare (%trusted-dynamic-extent more-sequences))
  (not (%some predicate first-sequence more-sequences t)))

(defun %reduce-list (function value tail)
  "Combine VALUE with the elements of the list TAIL from the left."
  (loop
    (when (null tail)
      (return value))
    (setq value (funcall function value (car tail))
          tail (cdr tail))))

(defun reduce (function sequence &key key from-end (start 0) end
                                      (initial-value nil initial-value-p))
  "Combine the keys of the elements of SEQUENCE from START to END with FUNCTION, from
the left, or from the right if FROM-END, starting with INITIAL-VALUE if given."
  (when (and (consp sequence) (null key) (not from-end) (eql start 0) (null end))
    (return-from reduce
      (cond (initial-value-p (%reduce-list function initial-value sequence))
            (t (%reduce-list function (car sequence) (cdr sequence))))))
  (let ((value initial-value)
        (empty (not initial-value-p)))
    (flet ((combine (element)
             (let ((element (apply-key key element)))
               (cond (empty (setq value element
                                  empty nil))
                     (from-end (setq value (funcall function element value)))
                     (t (setq value (funcall function value element)))))))
      (do-sequence-range (element sequence from-end start end)
        (combine element)))
    (cond (empty (funcall function))
          (t value))))
