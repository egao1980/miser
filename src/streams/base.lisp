(defpackage #:miser-internal/streams/base
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-ext #:simple-stream-error)
  (:export
   #:%stream-structure-p
   #:%stream-open-p
   #:%stream-column
   #:*gray-stream-p*
   #:signal-stream-error
   #:output-designator
   #:input-designator
   #:checked-end
   #:character-count
   #:utf-8-count)
  (:documentation
   "What all streams share (chapter 21 of the standard). A stream is a structure
that includes STREAM, which records whether it is open and the column that
output to it has reached; the other files of this directory define the kinds
of streams, and streams.lisp the standard functions on them.

A Gray stream (gray/streams.lisp) is instead an instance of a class that a
program defines with CLOS. The standard functions call the generic functions
of Gray streams, whose names MISER-GRAY holds, only for Gray streams."))

(in-package #:miser-internal/streams/base)

(defstruct (stream (:constructor nil) (:copier nil) (:predicate %stream-structure-p)
                   (:conc-name %stream-) (:print-object %print-stream))
  (open-p t) (column 0))

(defvar *gray-stream-p* nil
  "The predicate of Gray streams once they are defined, or NIL.")

(defun streamp (object)
  "True if OBJECT is a stream."
  (or (%stream-structure-p object)
      (and *gray-stream-p* (funcall *gray-stream-p* object) t)))

(defun %print-stream (stream output)
  (when *print-readably*
    (error 'print-not-readable :object stream))
  (format output "#<~S ~X>" (type-of stream) (%primitive 'address stream)))

(define-condition simple-stream-error (simple-condition stream-error) ()
  (:documentation "A STREAM-ERROR described by a format control and arguments."))

(defun signal-stream-error (stream control &rest arguments)
  "Signal a SIMPLE-STREAM-ERROR about STREAM, described by CONTROL and ARGUMENTS."
  (error 'simple-stream-error :stream stream :format-control control
                              :format-arguments arguments))

(defmacro output-designator (designator)
  "Expand to the stream that the output stream designator DESIGNATOR designates."
  (let ((value (gensym "DESIGNATOR")))
    `(let ((,value ,designator))
       (cond ((null ,value) *standard-output*)
             ((eq ,value t) *terminal-io*)
             (t ,value)))))

(defmacro input-designator (designator)
  "Expand to the stream that the input stream designator DESIGNATOR designates."
  (let ((value (gensym "DESIGNATOR")))
    `(let ((,value ,designator))
       (cond ((null ,value) *standard-input*)
             ((eq ,value t) *terminal-io*)
             (t ,value)))))

(defun checked-end (length start end)
  "Return END, or LENGTH if END is NIL, after checking that START and END are
bounding indices of a sequence of LENGTH elements."
  (let ((end (or end length)))
    (unless (and (integerp end) (<= 0 end length))
      (error 'type-error :datum end :expected-type `(integer 0 ,length)))
    (unless (and (integerp start) (<= 0 start end))
      (error 'type-error :datum start :expected-type `(integer 0 ,end)))
    end))

(defun utf-8-count (bytes start end)
  "Count UTF-8 characters in the byte range [START, END) of a string or u8-vector."
  (%primitive 'count-characters bytes start end))

(defun character-count (string start end)
  "Return the number of characters whose UTF-8 encodings are bytes START to END
of STRING."
  (cond ((= (%byte-length string) (%header-info string)) (- end start))
        (t (utf-8-count string start end))))
