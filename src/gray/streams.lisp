(defpackage #:miser-internal/gray/streams
  (:use #:cl #:miser-internal/streams/base #:miser-gray)
  (:import-from #:miser-internal/streams/streams
                #:install-gray-ops #:%close #:%open-stream-p #:%input-stream-p #:%output-stream-p
                #:%interactive-stream-p #:%stream-element-type)
  (:import-from #:miser-internal/clos/dispatch #:install-method)
  (:import-from #:miser-internal/kernel/strings #:make-builder #:builder-add-char #:builder-string)
  (:import-from #:miser-internal/pprint/columns #:*stream-line-length-function*)
  (:local-nicknames (#:mop #:miser-mop))
  (:documentation
   "Gray streams: classes of streams that programs define with CLOS, as David N.
Gray proposed to X3J13 in STREAM-DEFINITION-BY-USER. MISER-GRAY exports
the stream classes and generic functions.

A Gray stream is an instance of FUNDAMENTAL-STREAM, whose superclasses are
STANDARD-OBJECT and STREAM. The standard stream functions handle the
structures of the other kinds of streams themselves, and call the generic
functions here, such as STREAM-READ-CHAR, only for an instance of a class.
CLOSE, OPEN-STREAM-P, INPUT-STREAM-P, OUTPUT-STREAM-P, INTERACTIVE-STREAM-P,
and STREAM-ELEMENT-TYPE become generic functions, whose methods on T handle
stream structures."))

(in-package #:miser-internal/gray/streams)

;;;; Classes

(miser-ext:without-package-locks
  (defmethod mop:validate-superclass ((class standard-class) (superclass built-in-class))
    (or (eq superclass (find-class 'stream)) (call-next-method))))

(defclass fundamental-stream (standard-object stream)
  ((open-p :initform t))
  (:documentation "The class of Gray streams."))

(defclass fundamental-input-stream (fundamental-stream) ()
  (:documentation "The class of Gray streams that can be read from."))

(defclass fundamental-output-stream (fundamental-stream) ()
  (:documentation "The class of Gray streams that can be written to."))

(defclass fundamental-character-stream (fundamental-stream) ()
  (:documentation "The class of Gray streams of characters."))

(defclass fundamental-binary-stream (fundamental-stream) ()
  (:documentation "The class of Gray streams of integers."))

(defclass fundamental-character-input-stream
    (fundamental-input-stream fundamental-character-stream) ()
  (:documentation "The class of Gray streams that characters can be read from."))

(defclass fundamental-character-output-stream
    (fundamental-output-stream fundamental-character-stream) ()
  (:documentation "The class of Gray streams that characters can be written to."))

(defclass fundamental-binary-input-stream (fundamental-input-stream fundamental-binary-stream) ()
  (:documentation "The class of Gray streams that integers can be read from."))

(defclass fundamental-binary-output-stream (fundamental-output-stream fundamental-binary-stream) ()
  (:documentation "The class of Gray streams that integers can be written to."))

(setf *gray-stream-p* (lambda (object) (typep object 'fundamental-stream)))

;;;; The standard functions that become generic
;;;
;;; Use DEFGENERIC without inline :METHOD options plus INSTALL-METHOD so that
;;; compiling this file in a world where CLOSE etc. are still ordinary functions
;;; does not trip DEFMETHOD's compile-time generic-function check.

(miser-ext:without-package-locks
  (fmakunbound 'close)
  (defgeneric close (stream &key abort)
    (:documentation "Close STREAM, and return T. If ABORT is true, discard its buffered
output and undo what opening it did to its file."))
  (install-method 'close '() (list (find-class 't)) '(stream &key abort)
                  (lambda (stream next self context &key abort)
                    (declare (ignore next self context))
                    (%close stream abort))
                  ':contextual-function ':direct)
  (install-method 'close '() (list (find-class 'fundamental-stream)) '(stream &key abort)
                  (lambda (stream next self context &key abort)
                    (declare (ignore next self context abort))
                    (setf (slot-value stream 'open-p) nil)
                    t)
                  ':contextual-function ':direct)

  (fmakunbound 'open-stream-p)
  (defgeneric open-stream-p (stream)
    (:documentation "True if STREAM is open."))
  (install-method 'open-stream-p '() (list (find-class 't)) '(stream)
                  (lambda (stream next self context)
                    (declare (ignore next self context))
                    (%open-stream-p stream))
                  ':contextual-function ':direct)
  (install-method 'open-stream-p '() (list (find-class 'fundamental-stream)) '(stream)
                  (lambda (stream next self context)
                    (declare (ignore next self context))
                    (slot-value stream 'open-p))
                  ':contextual-function ':direct)

  (fmakunbound 'input-stream-p)
  (defgeneric input-stream-p (stream)
    (:documentation "True if STREAM can be read from."))
  (install-method 'input-stream-p '() (list (find-class 't)) '(stream)
                  (lambda (stream next self context)
                    (declare (ignore next self context))
                    (%input-stream-p stream))
                  ':contextual-function ':direct)
  (install-method 'input-stream-p '() (list (find-class 'fundamental-stream)) '(stream)
                  (lambda (stream next self context)
                    (declare (ignore stream next self context))
                    nil)
                  ':contextual-function ':direct)
  (install-method 'input-stream-p '() (list (find-class 'fundamental-input-stream)) '(stream)
                  (lambda (stream next self context)
                    (declare (ignore stream next self context))
                    t)
                  ':contextual-function ':direct)

  (fmakunbound 'output-stream-p)
  (defgeneric output-stream-p (stream)
    (:documentation "True if STREAM can be written to."))
  (install-method 'output-stream-p '() (list (find-class 't)) '(stream)
                  (lambda (stream next self context)
                    (declare (ignore next self context))
                    (%output-stream-p stream))
                  ':contextual-function ':direct)
  (install-method 'output-stream-p '() (list (find-class 'fundamental-stream)) '(stream)
                  (lambda (stream next self context)
                    (declare (ignore stream next self context))
                    nil)
                  ':contextual-function ':direct)
  (install-method 'output-stream-p '() (list (find-class 'fundamental-output-stream)) '(stream)
                  (lambda (stream next self context)
                    (declare (ignore stream next self context))
                    t)
                  ':contextual-function ':direct)

  (fmakunbound 'interactive-stream-p)
  (defgeneric interactive-stream-p (stream)
    (:documentation "True if STREAM reads from a terminal."))
  (install-method 'interactive-stream-p '() (list (find-class 't)) '(stream)
                  (lambda (stream next self context)
                    (declare (ignore next self context))
                    (%interactive-stream-p stream))
                  ':contextual-function ':direct)
  (install-method 'interactive-stream-p '() (list (find-class 'fundamental-stream)) '(stream)
                  (lambda (stream next self context)
                    (declare (ignore stream next self context))
                    nil)
                  ':contextual-function ':direct)

  (fmakunbound 'stream-element-type)
  (defgeneric stream-element-type (stream)
    (:documentation "Return the element type of STREAM."))
  (install-method 'stream-element-type '() (list (find-class 't)) '(stream)
                  (lambda (stream next self context)
                    (declare (ignore next self context))
                    (%stream-element-type stream))
                  ':contextual-function ':direct)
  (install-method 'stream-element-type '() (list (find-class 'fundamental-stream)) '(stream)
                  (lambda (stream next self context)
                    (declare (ignore next self context))
                    (error "~S does not define its element type." stream))
                  ':contextual-function ':direct)
  (install-method 'stream-element-type '() (list (find-class 'fundamental-character-stream)) '(stream)
                  (lambda (stream next self context)
                    (declare (ignore stream next self context))
                    'character)
                  ':contextual-function ':direct))

;;;; Input

(defgeneric stream-read-char (stream)
  (:documentation "Return the next character of the Gray STREAM, or :EOF at its end."))

(defgeneric stream-unread-char (stream character)
  (:documentation "Put CHARACTER, the last character read from STREAM, back, and return
NIL."))

(defgeneric stream-read-char-no-hang (stream)
  (:documentation "Return the next character of STREAM, NIL if none is available without
waiting, or :EOF at its end.")
  (:method ((stream fundamental-character-input-stream))
    (stream-read-char stream)))

(defgeneric stream-peek-char (stream)
  (:documentation "Return the next character of STREAM, or :EOF at its end, and leave it
to be read.")
  (:method ((stream fundamental-character-input-stream))
    (let ((character (stream-read-char stream)))
      (unless (eq character ':eof)
        (stream-unread-char stream character))
      character)))

(defgeneric stream-listen (stream)
  (:documentation "True if a character of STREAM is available without waiting.")
  (:method ((stream fundamental-character-input-stream))
    (let ((character (stream-read-char-no-hang stream)))
      (cond ((characterp character)
             (stream-unread-char stream character)
             t)
            (t nil)))))

(defgeneric stream-read-line (stream)
  (:documentation "Read a line of STREAM, and return it without its newline, and true if
the stream ended before a newline.")
  (:method ((stream fundamental-character-input-stream))
    (let ((builder (make-builder)))
      (loop
        (let ((character (stream-read-char stream)))
          (cond ((eq character ':eof) (return (values (builder-string builder) t)))
                ((char= character #\Newline) (return (values (builder-string builder) nil)))
                (t (builder-add-char builder character))))))))

(defgeneric stream-clear-input (stream)
  (:documentation "Discard the buffered input of STREAM, and return NIL.")
  (:method ((stream fundamental-input-stream))
    (declare (ignore stream))
    nil))

(defgeneric stream-read-byte (stream)
  (:documentation "Return the next integer of the Gray STREAM, or :EOF at its end."))

;;;; Output

(defgeneric stream-write-char (stream character)
  (:documentation "Write CHARACTER to the Gray STREAM, and return it."))

(defgeneric stream-line-column (stream)
  (:documentation "Return the column of STREAM, or NIL if it is not known.")
  (:method ((stream fundamental-character-output-stream))
    (declare (ignore stream))
    nil))

(defgeneric stream-start-line-p (stream)
  (:documentation "True if STREAM is at the start of a line.")
  (:method ((stream fundamental-character-output-stream))
    (eql (stream-line-column stream) 0)))

(defgeneric stream-write-string (stream string &optional start end)
  (:documentation "Write the characters of STRING from START to END to STREAM, and return
STRING.")
  (:method ((stream fundamental-character-output-stream) string &optional (start 0) end)
    (let ((end (or end (length string))))
      (do ((i start (+ i 1)))
          ((>= i end) string)
        (stream-write-char stream (char string i))))))

(defgeneric stream-terpri (stream)
  (:documentation "Write a newline to STREAM, and return NIL.")
  (:method ((stream fundamental-character-output-stream))
    (stream-write-char stream #\Newline)
    nil))

(defgeneric stream-fresh-line (stream)
  (:documentation "Write a newline to STREAM unless it is at the start of a line, and
return true if it wrote one.")
  (:method ((stream fundamental-character-output-stream))
    (cond ((stream-start-line-p stream) nil)
          (t (stream-terpri stream)
             t))))

(defgeneric stream-advance-to-column (stream column)
  (:documentation "Write spaces to STREAM until it reaches COLUMN, and return true; or
return NIL if the column of STREAM is not known.")
  (:method ((stream fundamental-character-output-stream) column)
    (let ((current (stream-line-column stream)))
      (cond ((null current) nil)
            (t (dotimes (i (- column current))
                 (stream-write-char stream #\Space))
               t)))))

(defgeneric stream-finish-output (stream)
  (:documentation "Write the buffered output of STREAM and wait until it is written, and
return NIL.")
  (:method ((stream fundamental-output-stream))
    (declare (ignore stream))
    nil))

(defgeneric stream-force-output (stream)
  (:documentation "Start writing the buffered output of STREAM, and return NIL.")
  (:method ((stream fundamental-output-stream))
    (declare (ignore stream))
    nil))

(defgeneric stream-clear-output (stream)
  (:documentation "Discard the buffered output of STREAM, and return NIL.")
  (:method ((stream fundamental-output-stream))
    (declare (ignore stream))
    nil))

(defgeneric stream-write-byte (stream integer)
  (:documentation "Write INTEGER to the Gray STREAM, and return it."))

;;;; Sequences and the rest

(defun %read-elements (stream sequence start end reader)
  "Store the elements that READER returns from STREAM in SEQUENCE from START to
END, until it returns :EOF, and return the index after the last one stored."
  (let ((end (or end (length sequence)))
        (tail (and (listp sequence) (nthcdr start sequence))))
    (do ((i start (+ i 1)))
        ((>= i end) end)
      (let ((element (funcall reader stream)))
        (when (eq element ':eof)
          (return i))
        (cond (tail (setf (car tail) element)
                    (setq tail (cdr tail)))
              (t (setf (aref sequence i) element)))))))

(defun %write-elements (stream sequence start end writer)
  "Write the elements of SEQUENCE from START to END to STREAM with WRITER, and
return SEQUENCE."
  (let ((end (or end (length sequence)))
        (tail (and (listp sequence) (nthcdr start sequence))))
    (do ((i start (+ i 1)))
        ((>= i end) sequence)
      (funcall writer stream (cond (tail (pop tail))
                                   (t (aref sequence i)))))))

(defgeneric stream-read-sequence (stream sequence &optional start end)
  (:documentation "Read elements of STREAM into SEQUENCE from START to END, and return the
index after the last one stored.")
  (:method ((stream fundamental-character-input-stream) sequence &optional (start 0) end)
    (%read-elements stream sequence start end 'stream-read-char))
  (:method ((stream fundamental-binary-input-stream) sequence &optional (start 0) end)
    (%read-elements stream sequence start end 'stream-read-byte)))

(defgeneric stream-write-sequence (stream sequence &optional start end)
  (:documentation "Write the elements of SEQUENCE from START to END to STREAM, and return
SEQUENCE.")
  (:method ((stream fundamental-character-output-stream) sequence &optional (start 0) end)
    (cond ((stringp sequence)
           (stream-write-string stream sequence start end)
           sequence)
          (t (%write-elements stream sequence start end 'stream-write-char))))
  (:method ((stream fundamental-binary-output-stream) sequence &optional (start 0) end)
    (%write-elements stream sequence start end 'stream-write-byte)))

(defgeneric stream-line-length (stream)
  (:documentation "Return the number of characters that fit on a line of STREAM, or NIL
if it is not known.")
  (:method ((stream fundamental-stream))
    (declare (ignore stream))
    nil))

(defgeneric stream-file-position (stream &optional position)
  (:documentation "Return the position of STREAM, or NIL if it has none. With POSITION,
move there, and return true if that could be done.")
  (:method ((stream fundamental-stream) &optional position)
    (declare (ignore stream position))
    nil))

(setf *stream-line-length-function*
      (lambda (stream)
        (and (typep stream 'fundamental-stream) (stream-line-length stream))))

(install-gray-ops
 (vector 'stream-line-column 'stream-write-char 'stream-write-string
         'stream-finish-output 'stream-force-output 'stream-terpri
         'stream-fresh-line 'stream-clear-output 'stream-write-byte
         'stream-read-char 'stream-unread-char 'stream-peek-char
         'stream-read-byte 'stream-read-char-no-hang 'stream-read-line
         'stream-listen 'stream-clear-input 'stream-file-position
         'stream-read-sequence 'stream-write-sequence))

(miser-ext:lock-package "MISER-GRAY")
(provide "miser-gray")
(provide "MISER-GRAY")
