(defpackage #:miser-internal/sequences/sort
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/arrays/storage #:miser-internal/sequences/common)
  (:documentation
   "Sorting and merging sequences (CLHS 17): SORT, STABLE-SORT, and MERGE.

Both sorts are stable merge sorts: a list is sorted by relinking its conses,
and a vector by merging runs of a simple vector of its elements with a
buffer half its size, after sorting short runs by insertion."))

(in-package #:miser-internal/sequences/sort)

(defun %merge-lists (list-1 list-2 predicate key)
  "Merge the sorted lists LIST-1 and LIST-2 by relinking their conses, keeping the
elements of LIST-1 first among those that PREDICATE does not order."
  (let* ((head (list nil))
         (last head))
    (loop
      (cond ((null list-1) (setf (cdr last) list-2) (return (cdr head)))
            ((null list-2) (setf (cdr last) list-1) (return (cdr head)))
            ((funcall predicate (apply-key key (car list-2)) (apply-key key (car list-1)))
             (setf (cdr last) list-2
                   last list-2
                   list-2 (cdr list-2)))
            (t (setf (cdr last) list-1
                     last list-1
                     list-1 (cdr list-1)))))))

(defun %sort-list (list predicate key)
  "Sort LIST stably by relinking its conses."
  (let ((rest list))
    (labels ((sort-prefix (count)
               ;; Sort the first COUNT conses of REST, and advance REST past them.
               (cond ((zerop count) nil)
                     ((= count 1)
                      (let ((cell rest))
                        (setq rest (cdr rest))
                        (setf (cdr cell) nil)
                        cell))
                     (t (let* ((half (floor count 2))
                               (left (sort-prefix half)))
                          (%merge-lists left (sort-prefix (- count half)) predicate key))))))
      (declare (%trusted-dynamic-extent #'sort-prefix))
      (sort-prefix (length list)))))

(defconstant +run+ 8
  "The length of the runs that the sort of a vector sorts by insertion.")

(defun %insertion-sort (vector low high predicate key)
  "Sort the elements of the simple vector VECTOR from LOW to HIGH stably."
  (do ((i (1+ low) (1+ i)))
      ((>= i high))
    (let* ((element (svref vector i))
           (element-key (apply-key key element))
           (j i))
      (loop
        (when (or (= j low)
                  (not (funcall predicate element-key (apply-key key (svref vector (1- j))))))
          (return))
        (setf (svref vector j) (svref vector (1- j)))
        (setq j (1- j)))
      (setf (svref vector j) element))))

(defun %merge-runs (vector low middle high buffer predicate key)
  "Merge the sorted runs of the simple vector VECTOR from LOW to MIDDLE and from
MIDDLE to HIGH, using BUFFER, a simple vector, to hold the first."
  (%primitive 'replace-vector buffer 0 vector low middle)
  (let ((i 0)
        (count (- middle low))
        (j middle)
        (k low))
    (loop
      (cond ((= i count) (return))
            ((and (< j high)
                  (funcall predicate (apply-key key (svref vector j))
                           (apply-key key (svref buffer i))))
             (setf (svref vector k) (svref vector j))
             (setq j (1+ j)))
            (t (setf (svref vector k) (svref buffer i))
               (setq i (1+ i))))
      (setq k (1+ k)))))

(defun %sort-elements (vector low high predicate key)
  "Sort the elements of the simple vector VECTOR from LOW to HIGH stably."
  (let ((buffer (%allocate-vector ':simple-vector (ceiling (- high low) 2))))
    (declare (%trusted-dynamic-extent buffer))
    (labels ((sort-range (low high)
               (cond ((<= (- high low) +run+) (%insertion-sort vector low high predicate key))
                     (t (let ((middle (floor (+ low high) 2)))
                          (sort-range low middle)
                          (sort-range middle high)
                          (%merge-runs vector low middle high buffer predicate key))))))
      (sort-range low high))))

(defun stable-sort (sequence predicate &key key)
  "Sort SEQUENCE by PREDICATE on the keys of its elements, keeping elements that
PREDICATE does not order in their order, and return it. A list's conses are
reused; a vector is sorted in place."
  (cond ((listp sequence) (%sort-list sequence predicate key))
        ((vectorp sequence)
         (flet ((sort-vector (elements low high)
                  (%sort-elements elements low high predicate key)))
           (declare (%trusted-dynamic-extent #'sort-vector))
           (call-with-elements #'sort-vector sequence 0 (vector-length sequence)))
         sequence)
        (t (sequence-error sequence))))

(defun sort (sequence predicate &key key)
  "Sort SEQUENCE by PREDICATE on the keys of its elements, and return it. A list's
conses are reused; a vector is sorted in place. The sort is stable."
  (stable-sort sequence predicate :key key))

(defun merge (result-type sequence-1 sequence-2 predicate &key key)
  "Return a sequence of type RESULT-TYPE of the elements of the sorted sequences
SEQUENCE-1 and SEQUENCE-2, sorted by PREDICATE on their keys, with the elements of
SEQUENCE-1 first among those that PREDICATE does not order. Lists may be
destroyed."
  (when (and (listp sequence-1) (listp sequence-2))
    (multiple-value-bind (kind code required) (sequence-type result-type)
      (declare (ignore code))
      (when (eq kind ':list)
        (let ((result (%merge-lists sequence-1 sequence-2 predicate key)))
          (check-type-length result-type (length result) required)
          (return-from merge (check-result result result-type))))))
  (macrolet ((with-elements ((var seq) &body body)
               (let ((s (gensym "SEQ"))
                     (n (gensym "LEN")))
                 `(let* ((,s ,seq)
                         (,n (cond ((simple-vector-p ,s) nil)
                                   ((listp ,s) (length ,s))
                                   ((vectorp ,s) (vector-length ,s))
                                   (t (sequence-error ,s)))))
                    (let ((,var (cond ((null ,n) ,s)
                                      (t (%allocate-vector ':simple-vector ,n)))))
                      (declare (%trusted-dynamic-extent ,var))
                      (when ,n
                        (cond ((listp ,s) (fill-list-elements ,var ,s 0 ,n))
                              (t (replace-elements ,var 0 ,s 0 ,n))))
                      ,@body)))))
    (with-elements (elements-1 sequence-1)
      (with-elements (elements-2 sequence-2)
        (let* ((count-1 (%header-info elements-1))
               (count-2 (%header-info elements-2))
               (elements (%allocate-vector ':simple-vector (+ count-1 count-2)))
               (i 0)
               (j 0))
          (dotimes (k (+ count-1 count-2))
            (setf (svref elements k)
                  (cond ((or (= i count-1)
                             (and (< j count-2)
                                  (funcall predicate (apply-key key (svref elements-2 j))
                                           (apply-key key (svref elements-1 i)))))
                         (prog1 (svref elements-2 j) (setq j (1+ j))))
                        (t (prog1 (svref elements-1 i) (setq i (1+ i)))))))
          (sequence-from-elements result-type elements (+ count-1 count-2)))))))
