(defpackage #:miser-internal/sequences/basic
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/arrays/storage #:miser-internal/sequences/common)
  (:documentation
   "The basic sequence functions (CLHS 17): LENGTH, ELT, SUBSEQ, COPY-SEQ, FILL,
REPLACE, REVERSE, NREVERSE, MAKE-SEQUENCE, and CONCATENATE."))

(in-package #:miser-internal/sequences/basic)

(defun length (sequence)
  "Return the number of elements of SEQUENCE, which for a vector with a fill pointer
is the fill pointer."
  (cond ((listp sequence)
         (let ((length 0))
           (do ((tail sequence (cdr tail)))
               ((null tail) length)
             ;; CDR checks that TAIL is a list.
             (setq length (1+ length)))))
        ((vectorp sequence) (vector-length sequence))
        (t (sequence-error sequence))))

(defun %elements (sequence start end)
  "Return a new simple vector of the elements of SEQUENCE from START to END."
  (cond ((listp sequence) (list-elements sequence start end))
        (t (vector-elements sequence start end))))

(defun %index (sequence index)
  "Return the cons of the list SEQUENCE at INDEX, after checking that INDEX is the
index of an element of SEQUENCE, an active one if SEQUENCE is a vector."
  (flet ((index-error (index count)
           (error 'type-error :datum index :expected-type `(integer 0 (,count)))))
    (cond ((listp sequence)
           (let ((tail (list-start sequence index nil)))
             (when (atom tail)
               (index-error index index))
             tail))
          ((vectorp sequence)
           (let ((length (vector-length sequence)))
             (unless (and (integerp index) (< -1 index length))
               (index-error index length))))
          (t (sequence-error sequence)))))

(defun elt (sequence index)
  "Return the element of SEQUENCE at INDEX."
  (let ((cell (%index sequence index)))
    (cond ((listp sequence) (car cell))
          (t (%aref1 sequence index)))))

(defun (setf elt) (new-element sequence index)
  "Store NEW-ELEMENT in SEQUENCE at INDEX."
  (let ((cell (%index sequence index)))
    (cond ((listp sequence) (setf (car cell) new-element))
          (t (%set-aref1 sequence index new-element)))))

(defun subseq (sequence start &optional end)
  "Return a new sequence of the elements of SEQUENCE from START to END."
  (cond ((listp sequence)
         (let ((result '()))
           (do ((tail (list-start sequence start end) (cdr tail))
                (index start (1+ index)))
               ((or (atom tail) (and end (>= index end)))
                (check-list-end tail index end)
                (nreverse result))
             (push (car tail) result))))
        ((vectorp sequence)
         (let* ((end (vector-bounds sequence start end))
                (count (- end start)))
           (cond ((simple-string-p sequence) (%primitive 'substring sequence start end))
                 ((header-p sequence)
                  (replace-elements (make-vector (array-data-code sequence) count)
                                    0 sequence start count))
                 (t (%primitive 'replace-vector (allocate-data (%type-code sequence) count)
                                0 sequence start end)))))
        (t (sequence-error sequence))))

(defun (setf subseq) (new-subsequence sequence start &optional end)
  "Replace the elements of SEQUENCE from START to END with those of NEW-SUBSEQUENCE,
as REPLACE does, and return NEW-SUBSEQUENCE."
  (replace sequence new-subsequence :start1 start :end1 end)
  new-subsequence)

(defun copy-seq (sequence)
  "Return a new sequence with the elements of SEQUENCE."
  (cond ((simple-string-p sequence) (%primitive 'substring sequence 0 nil))
        (t (subseq sequence 0))))

(defun fill (sequence item &key (start 0) end)
  "Store ITEM in the elements of SEQUENCE from START to END, and return SEQUENCE."
  (cond ((listp sequence)
         (do ((tail (list-start sequence start end) (cdr tail))
              (index start (1+ index)))
             ((or (atom tail) (and end (>= index end)))
              (check-list-end tail index end))
           (setf (car tail) item)))
        ((vectorp sequence)
         (let ((end (vector-bounds sequence start end)))
           (multiple-value-bind (data offset) (array-data sequence)
             (when (< start end)
               (%primitive 'fill-vector data item (+ offset start) (+ offset end))))))
        (t (sequence-error sequence)))
  sequence)

(defun replace (sequence-1 sequence-2 &key (start1 0) end1 (start2 0) end2)
  "Copy elements of SEQUENCE-2 from START2 to END2 into SEQUENCE-1 from START1 to
END1, as many as fit, and return SEQUENCE-1."
  (when (and (data-vector-p sequence-1) (data-vector-p sequence-2)
             (%typep start1 ':fixnum) (%typep start2 ':fixnum)
             (or (null end1) (%typep end1 ':fixnum))
             (or (null end2) (%typep end2 ':fixnum)))
    (let* ((length1 (%header-info sequence-1))
           (length2 (%header-info sequence-2))
           (limit1 (or end1 length1))
           (limit2 (or end2 length2)))
      ;; What isn't in order goes on to the checks that signal errors.
      (when (and (<= 0 start1 limit1 length1) (<= 0 start2 limit2 length2))
        (let ((count (min (- limit1 start1) (- limit2 start2))))
          (when (plusp count)
            (%primitive 'replace-vector sequence-1 start1 sequence-2 start2 (+ start2 count)))
          (return-from replace sequence-1)))))
  (let* ((end1 (sequence-bounds sequence-1 start1 end1))
         (end2 (sequence-bounds sequence-2 start2 end2))
         (count (min (- end1 start1) (- end2 start2))))
    (cond ((and (vectorp sequence-1) (vectorp sequence-2))
           (replace-elements sequence-1 start1 sequence-2 start2 count))
          ((vectorp sequence-1)
           (replace-elements sequence-1 start1 (list-elements sequence-2 start2 (+ start2 count))
                             0 count))
          (t (let ((elements (%elements sequence-2 start2 (+ start2 count)))
                   (tail (nthcdr start1 sequence-1)))
               (dotimes (index count)
                 (setf (car tail) (svref elements index))
                 (setq tail (cdr tail))))))
    sequence-1))

(defun %reverse-elements (vector start end)
  "Reverse the elements of the simple vector VECTOR from START to END."
  (do ((low start (1+ low))
       (high (1- end) (1- high)))
      ((>= low high) vector)
    (rotatef (svref vector low) (svref vector high))))

(defun reverse (sequence)
  "Return a new sequence of the elements of SEQUENCE in reverse order."
  (cond ((listp sequence) (revappend sequence nil))
        ((simple-string-p sequence)
         (%primitive 'mapped-string sequence 3 0 nil))
        ((vectorp sequence)
         (let ((length (vector-length sequence)))
           (vector-from-elements (array-data-code sequence)
                                 (%reverse-elements (vector-elements sequence 0 length) 0 length))))
        (t (sequence-error sequence))))

(defun nreverse (sequence)
  "Return a sequence of the elements of SEQUENCE in reverse order, destroying
SEQUENCE: a list's conses are reused, and a vector is reversed in place."
  (cond ((listp sequence) (nreconc sequence nil))
        ((vectorp sequence)
         (call-with-elements '%reverse-elements sequence 0 (vector-length sequence))
         sequence)
        (t (sequence-error sequence))))

(defun make-sequence (result-type size &key (initial-element nil initial-element-p))
  "Return a new sequence of type RESULT-TYPE with SIZE elements, each
INITIAL-ELEMENT if it is given."
  (unless (and (integerp size) (>= size 0))
    (error 'type-error :datum size :expected-type '(integer 0)))
  (multiple-value-bind (kind code required) (sequence-type result-type)
    (check-type-length result-type size required)
    (let ((result (cond ((eq kind ':list) (make-list size :initial-element initial-element))
                        (t (make-vector code size)))))
      (when (and initial-element-p (eq kind ':vector))
        (cond ((plusp size) (fill result initial-element))
              (t (check-element code initial-element))))
      (check-result result result-type))))

(defun concatenate (result-type &rest sequences)
  "Return a new sequence of type RESULT-TYPE with the elements of SEQUENCES in order."
  (when (or (eq result-type 'string) (eq result-type 'simple-string))
    (let ((result (%primitive 'concatenated-string sequences)))
      (when result
        (return-from concatenate result))))
  (let ((count 0))
    (dolist (sequence sequences)
      (setq count (+ count (length sequence))))
    (let ((elements (%allocate-vector ':simple-vector count))
          (index 0))
      (dolist (sequence sequences)
        (cond ((listp sequence)
               (dolist (element sequence)
                 (setf (svref elements index) element)
                 (setq index (1+ index))))
              (t (let ((length (vector-length sequence)))
                   (replace-elements elements index sequence 0 length)
                   (setq index (+ index length))))))
      (sequence-from-elements result-type elements count))))
