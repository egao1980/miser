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
          (t (let ((cursors (mapcar '%cursor sequences)))
               (do ((index 0 (1+ index)))
                   ((%stop-p cursors index limit))
                 (funcall receiver index
                          (apply function (mapcar (lambda (cursor) (%next cursor index))
                                                  cursors)))))))))

(defun map (result-type function first-sequence &rest more-sequences)
  "Return a sequence of type RESULT-TYPE, or NIL if it is NIL, of the values of
FUNCTION on the elements of the sequences at each index, up to the shortest."
  (let ((sequences (cons first-sequence more-sequences)))
    (cond ((null result-type)
           (%map function sequences nil (lambda (index value) (declare (ignore index value))))
           nil)
          (t (let* ((count (reduce 'min sequences :key 'length))
                    (elements (%allocate-vector ':simple-vector count)))
               (%map function sequences count
                     (lambda (index value) (setf (svref elements index) value)))
               (sequence-from-elements result-type elements count))))))

(defun map-into (result-sequence function &rest sequences)
  "Store in RESULT-SEQUENCE the values of FUNCTION on the elements of SEQUENCES at
each index, up to the shortest of them and RESULT-SEQUENCE, and return it. A
vector's fill pointer, which is ignored, then becomes the number stored."
  (cond ((vectorp result-sequence)
         (multiple-value-bind (data offset) (array-data result-sequence)
           (let ((count 0))
             (%map function sequences (array-dimension result-sequence 0)
                   (lambda (index value)
                     (%set-aref1 data (+ offset index) value)
                     (setq count (1+ index))))
             (when (array-has-fill-pointer-p result-sequence)
               (setf (fill-pointer result-sequence) count)))))
        (t (let ((tail result-sequence))
             (%map function sequences (length result-sequence)
                   (lambda (index value)
                     (declare (ignore index))
                     (setf (car tail) value)
                     (setq tail (cdr tail)))))))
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
             (%map predicate (cons first more) nil
                   (lambda (index value)
                     (declare (ignore index))
                     (cond (every (unless value (return nil)))
                           (value (return value)))))
             every))))

(defun some (predicate first-sequence &rest more-sequences)
  "Return the first true value of PREDICATE on the elements of the sequences at an
index, or NIL."
  (%some predicate first-sequence more-sequences nil))

(defun every (predicate first-sequence &rest more-sequences)
  "True if PREDICATE is true of the elements of the sequences at every index."
  (%some predicate first-sequence more-sequences t))

(defun notany (predicate first-sequence &rest more-sequences)
  "True if PREDICATE is false of the elements of the sequences at every index."
  (not (%some predicate first-sequence more-sequences nil)))

(defun notevery (predicate first-sequence &rest more-sequences)
  "True if PREDICATE is false of the elements of the sequences at some index."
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
      (cond ((and (listp sequence) (not from-end))
             (do ((tail (list-start sequence start end) (cdr tail))
                  (index start (1+ index)))
                 ((or (atom tail) (and end (>= index end)))
                  (check-list-end tail index end))
               (combine (car tail))))
            (t (multiple-value-bind (data offset end) (random-access sequence start end)
                 (dotimes (i (- end start))
                   (combine (%aref1 data (+ offset (cond (from-end (- end i 1))
                                                         (t (+ start i)))))))))))
    (cond (empty (funcall function))
          (t value))))
