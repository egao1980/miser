(defpackage #:miser-internal/sequences/basic
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/kernel/widetags
        #:miser-internal/arrays/storage #:miser-internal/sequences/common)
  (:import-from #:miser-internal/kernel/strings #:make-builder #:builder-add-string #:builder-string)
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
  (cond ((and (simple-string-p sequence) (null end)
              (typep start 'fixnum) (<= 0 start (%header-info sequence)))
         (let* ((end (%header-info sequence))
                (copy (%allocate-vector ':string (- end start))))
           (%primitive 'replace-vector copy 0 sequence start end)))
        ((listp sequence)
         (let ((result '()))
           (do-list-range (tail sequence start end)
             (push (car tail) result))
           (nreverse result)))
        ((vectorp sequence)
         (let* ((end (vector-bounds sequence start end))
                (count (- end start)))
           (cond ((or (header-p sequence) (value-vector-p sequence))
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
  (subseq sequence 0))

(defun fill (sequence item &key (start 0) end)
  "Store ITEM in the elements of SEQUENCE from START to END, and return SEQUENCE."
  (cond ((listp sequence)
         (do-list-range (tail sequence start end)
           (setf (car tail) item)))
        ((vectorp sequence)
         (let ((end (vector-bounds sequence start end)))
           (multiple-value-bind (data offset) (array-data sequence)
             (when (< start end)
               (fill-data data item (+ offset start) (+ offset end))))))
        (t (sequence-error sequence)))
  sequence)

(defun replace (sequence-1 sequence-2 &key (start1 0) end1 (start2 0) end2)
  "Copy elements of SEQUENCE-2 from START2 to END2 into SEQUENCE-1 from START1 to
END1, as many as fit, and return SEQUENCE-1."
  (let* ((end1 (sequence-bounds sequence-1 start1 end1))
         (end2 (sequence-bounds sequence-2 start2 end2))
         (count (min (- end1 start1) (- end2 start2))))
    (cond ((and (vectorp sequence-1) (vectorp sequence-2))
           (replace-elements sequence-1 start1 sequence-2 start2 count))
          ((vectorp sequence-1)
           (let ((elements (%allocate-vector ':simple-vector count)))
             (declare (%trusted-dynamic-extent elements))
             (fill-list-elements elements sequence-2 start2 count)
             (replace-elements sequence-1 start1 elements 0 count)))
          (t (let ((elements (%allocate-vector ':simple-vector count))
                   (tail (nthcdr start1 sequence-1)))
               (declare (%trusted-dynamic-extent elements))
               (cond ((listp sequence-2) (fill-list-elements elements sequence-2 start2 count))
                     (t (replace-elements elements 0 sequence-2 start2 count)))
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
        ((vectorp sequence)
         (let ((length (vector-length sequence))
               (code (array-data-code sequence)))
           (cond ((eql code +widetag-simple-vector+)
                  (%reverse-elements (vector-elements sequence 0 length) 0 length))
                 (t (let ((elements (%allocate-vector ':simple-vector length)))
                      (declare (%trusted-dynamic-extent elements))
                      (replace-elements elements 0 sequence 0 length)
                      (%reverse-elements elements 0 length)
                      (vector-from-elements code elements))))))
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

(defun %concatenate-strings (sequences)
  "Concatenate simple strings, or return NIL if a sequence is not a simple
string."
  (let ((length 0)
        (bytes 0))
    (dolist (string sequences)
      (unless (simple-string-p string)
        (return-from %concatenate-strings nil))
      (incf length (%header-info string))
      (incf bytes (%byte-length string)))
    (cond ((= bytes length)
           ;; They are all ASCII. The result is right even if another thread
           ;; stores other characters in them now.
           (let ((result (%allocate-vector ':string length))
                 (index 0))
             (dolist (string sequences result)
               (let ((count (%header-info string)))
                 (%primitive 'replace-vector result index string 0 count)
                 (incf index count)))))
          (t (let ((builder (make-builder bytes)))
               (dolist (string sequences (builder-string builder))
                 (builder-add-string builder string)))))))

(defun concatenate (result-type &rest sequences)
  "Return a new sequence of type RESULT-TYPE with the elements of SEQUENCES in order."
  (declare (%trusted-dynamic-extent sequences))
  (when (or (eq result-type 'string) (eq result-type 'simple-string))
    (let ((result (%concatenate-strings sequences)))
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
