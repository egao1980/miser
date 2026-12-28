(defpackage #:miser-internal/streams/streams
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/streams/base #:miser-internal/streams/fd
        #:miser-internal/streams/string #:miser-internal/streams/composite)
  (:import-from #:miser-internal/kernel/early-macros #:parse-body)
  (:import-from #:miser-internal/kernel/strings
                #:make-builder #:builder-add-char #:builder-add-string #:builder-add-bytes #:builder-length
                #:builder-string #:decode-char #:char-offset #:ensure-simple-string)
  (:import-from #:miser-internal/kernel/widetags #:+widetag-array-header+ #:+widetag-standard-instance+
                #:+widetag-funcallable-instance+)
  (:import-from #:miser-internal/reader/reader #:whitespace-char-p)
  (:export
   #:stream-column
   #:flush-standard-streams
   #:reset-standard-streams
   #:make-fd-stream
   #:file-stream-fd
   #:file-stream-pathname
   #:fd-input-buffered-p
   #:install-gray-ops
   #:%close
   #:%open-stream-p
   #:%input-stream-p
   #:%output-stream-p
   #:%interactive-stream-p
   #:%stream-element-type)
  (:documentation
   "The standard stream functions (chapter 21 of the standard). Each dispatches
on the kind of stream, passes the operations of streams made of other streams
on to those streams, and delegates CLOS instances to the Gray stream hooks
installed when MISER-GRAY is loaded."))

(in-package #:miser-internal/streams/streams)

(defvar *gray-ops* nil
  "When MISER-GRAY is loaded, a simple vector of its twenty stream operation
function designators; NIL otherwise.")

(defun install-gray-ops (vector)
  "Register VECTOR, a 20-element simple vector of Gray stream generic functions,
for dispatching standard stream operations on CLOS instances."
  (setq *gray-ops* vector))

(defun %gray (stream)
  "Return STREAM, which must be a Gray stream, after checking that MISER-GRAY
is loaded and STREAM is a CLOS instance; signal a TYPE-ERROR otherwise."
  (let ((code (%type-code stream)))
    (unless (and *gray-ops*
                 (or (= code +widetag-standard-instance+)
                     (= code +widetag-funcallable-instance+))
                 (funcall *gray-stream-p* stream))
      (error 'type-error :datum stream :expected-type 'stream)))
  stream)

(defmacro %call-gray (index stream &rest arguments)
  "Call the operation INDEX of Gray streams on STREAM, after checking STREAM."
  (let ((gray (gensym "STREAM")))
    `(let ((,gray (%gray ,stream)))
       (funcall (svref *gray-ops* ,index) ,gray ,@arguments))))

;;;; Streams made of streams

(defun %resolve (stream)
  "Return the stream that output to STREAM goes to, through synonym, two-way, and
echo streams."
  (cond ((synonym-stream-p stream) (%resolve (symbol-value (synonym-stream-symbol stream))))
        ((two-way-stream-p stream) (%resolve (two-way-stream-output-stream stream)))
        ((echo-stream-p stream) (%resolve (echo-stream-output-stream stream)))
        (t stream)))

(defun %resolve-input (stream)
  "Return the stream that input from STREAM comes from, through synonym and
two-way streams."
  (cond ((synonym-stream-p stream)
         (%resolve-input (symbol-value (synonym-stream-symbol stream))))
        ((two-way-stream-p stream) (%resolve-input (two-way-stream-input-stream stream)))
        (t stream)))

(defun %resolve-file (stream)
  "Return the stream that STREAM is a synonym for, if it is a synonym stream."
  (cond ((synonym-stream-p stream) (%resolve-file (symbol-value (synonym-stream-symbol stream))))
        (t stream)))

(defun stream-column (stream)
  "Return the column of the output STREAM, or NIL if it is not known."
  (cond ((or (string-output-stream-p stream) (fill-pointer-output-stream-p stream))
         (string-column stream))
        ((synonym-stream-p stream) (stream-column (symbol-value (synonym-stream-symbol stream))))
        ((two-way-stream-p stream) (stream-column (two-way-stream-output-stream stream)))
        ((echo-stream-p stream) (stream-column (echo-stream-output-stream stream)))
        ((broadcast-stream-p stream)
         (let ((streams (broadcast-stream-streams stream)))
           ;; Nothing is written to a broadcast stream without components, so
           ;; it is always at the start of a line.
           (cond (streams (stream-column (car (last streams))))
                 (t 0))))
        ((%stream-structure-p stream) (%stream-column stream))
        (t (%call-gray 0 stream))))

(defun file-stream-pathname (stream)
  "Return the pathname of the file stream that STREAM is or is a synonym for, or
NIL if it has none."
  (let ((stream (%resolve-file stream)))
    (and (file-stream-p stream) (fd-pathname stream))))

;;;; Output

;;; The output functions test for the kinds of streams written to most first,
;;; and pass an operation on a stream made of streams on to its components.

(defun %write-char (character stream)
  "Write CHARACTER to the output STREAM, and return it."
  (cond ((string-output-stream-p stream) (builder-add-char (string-output-builder stream) character))
        ((file-stream-p stream)
         (fd-write-char stream character)
         (fd-after-output stream))
        ((fill-pointer-output-stream-p stream) (fill-pointer-write-char stream character))
        ((synonym-stream-p stream)
         (%write-char character (symbol-value (synonym-stream-symbol stream))))
        ((two-way-stream-p stream)
         (%write-char character (two-way-stream-output-stream stream)))
        ((echo-stream-p stream)
         (%write-char character (echo-stream-output-stream stream)))
        ((broadcast-stream-p stream)
         (dolist (target (broadcast-stream-streams stream))
           (%write-char character target)))
        ((%typep stream ':structure) (error 'type-error :datum stream :expected-type 'stream))
        (t (%call-gray 1 stream character)))
  character)

(defun %write-string (string start end stream)
  "Write the characters of the simple STRING whose UTF-8 encodings are bytes
START to END to the output STREAM."
  (cond ((string-output-stream-p stream)
         (builder-add-bytes (string-output-builder stream) string start end))
        ((file-stream-p stream)
         (fd-write-string stream string start end)
         (fd-after-output stream))
        ((fill-pointer-output-stream-p stream)
         (do ((offset start))
             ((>= offset end))
           (multiple-value-bind (character next) (decode-char string offset)
             (fill-pointer-write-char stream character)
             (setq offset next))))
        ((synonym-stream-p stream)
         (%write-string string start end (symbol-value (synonym-stream-symbol stream))))
        ((two-way-stream-p stream)
         (%write-string string start end (two-way-stream-output-stream stream)))
        ((echo-stream-p stream)
         (%write-string string start end (echo-stream-output-stream stream)))
        ((broadcast-stream-p stream)
         (dolist (target (broadcast-stream-streams stream))
           (%write-string string start end target)))
        ((%typep stream ':structure) (error 'type-error :datum stream :expected-type 'stream))
        (t (let ((index (character-count string 0 start)))
             (%call-gray 2 stream string index
                         (+ index (character-count string start end)))))))

(defun %finish (stream finish)
  "Write the buffered output of STREAM; for a Gray stream, with
STREAM-FINISH-OUTPUT if FINISH, or else STREAM-FORCE-OUTPUT."
  (let ((stream (%resolve stream)))
    (cond ((file-stream-p stream) (fd-finish-output stream))
          ((broadcast-stream-p stream)
           (dolist (target (broadcast-stream-streams stream))
             (%finish target finish)))
          ((%stream-structure-p stream) nil)
          (finish (%call-gray 3 stream))
          (t (%call-gray 4 stream)))
    nil))

(defun write-char (character &optional stream)
  "Write CHARACTER to STREAM, and return it."
  (%write-char character (output-designator stream)))

(defun write-string (string &optional stream &key (start 0) end)
  "Write the characters of STRING from START to END to STREAM, and return STRING."
  (let ((simple (cond ((simple-string-p string) string)
                      (t (ensure-simple-string string))))
        (stream (output-designator stream)))
    (cond ((string-output-stream-p stream)
           (let ((builder (string-output-builder stream)))
             (unless (and (eql start 0) (null end))
               (checked-end (%header-info simple) start end))
             (builder-add-string builder simple start end)))
          ((and (eql start 0) (null end))
           (%write-string simple 0 (%byte-length simple) stream))
          (t (let ((end (checked-end (%header-info simple) start end)))
               (%write-string simple (char-offset simple start) (char-offset simple end)
                              stream))))
    string))

(defun write-line (string &optional stream &key (start 0) end)
  "Write the characters of STRING from START to END and a newline to STREAM, and
return STRING."
  (write-string string stream :start start :end end)
  (terpri stream)
  string)

(defun terpri (&optional stream)
  "Write a newline to STREAM, and return NIL."
  (let ((stream (output-designator stream)))
    (cond ((%typep stream ':structure) (%write-char #\Newline stream))
          (t (%call-gray 5 stream))))
  nil)

(defun fresh-line (&optional stream)
  "Write a newline to STREAM unless it is at the start of a line, and return
true if it wrote one."
  (let ((stream (output-designator stream)))
    (cond ((not (%stream-structure-p stream)) (%call-gray 6 stream))
          ((cond ((string-output-stream-p stream) (string-line-start-p stream))
                 (t (eql (stream-column stream) 0)))
           nil)
          (t (%write-char #\Newline stream)
             t))))

(defun finish-output (&optional stream)
  "Write any buffered output of STREAM, and return NIL."
  (%finish (output-designator stream) t))

(defun force-output (&optional stream)
  "Write any buffered output of STREAM, and return NIL."
  (%finish (output-designator stream) nil))

(defun clear-output (&optional stream)
  "Discard any buffered output of STREAM, and return NIL."
  (let ((stream (%resolve (output-designator stream))))
    (cond ((file-stream-p stream) (fd-clear-output stream))
          ((not (%stream-structure-p stream)) (%call-gray 7 stream)))
    nil))

(defun %not-binary (stream)
  (error 'simple-type-error :datum stream :expected-type 'stream
                            :format-control "~S does not transfer integers."
                            :format-arguments (list stream)))

(defun %write-byte (integer stream)
  (cond ((file-stream-p stream)
         (unless (fd-binary-p stream)
           (%not-binary stream))
         (fd-write-byte stream integer)
         (fd-after-output stream))
        ((synonym-stream-p stream) (%write-byte integer (symbol-value (synonym-stream-symbol stream))))
        ((two-way-stream-p stream) (%write-byte integer (two-way-stream-output-stream stream)))
        ((echo-stream-p stream) (%write-byte integer (echo-stream-output-stream stream)))
        ((broadcast-stream-p stream)
         (dolist (target (broadcast-stream-streams stream))
           (%write-byte integer target)))
        ((%typep stream ':structure) (%not-binary stream))
        (t (%call-gray 8 stream integer))))

(defun write-byte (integer stream)
  "Write INTEGER to the binary STREAM, and return INTEGER."
  (%write-byte integer stream)
  integer)

;;;; Input

(defun %end-of-file (stream eof-error-p eof-value)
  (cond (eof-error-p (error 'end-of-file :stream stream))
        (t eof-value)))

(defun %from-components (stream function)
  "Return the first true value of FUNCTION on the components of the concatenated
STREAM, dropping each component on which it is NIL, or NIL if none is left."
  (loop
    (let ((streams (concatenated-stream-streams stream)))
      (when (null streams)
        (return nil))
      (let ((value (funcall function (car streams))))
        (when value
          (return value))
        (setf (concatenated-stream-streams stream) (cdr streams))))))

(defun %read-char (stream)
  "Return the next character of the input STREAM, or NIL at end of file."
  (cond ((file-stream-p stream) (fd-read-char stream))
        ((string-input-stream-p stream) (string-read-char stream))
        ((synonym-stream-p stream) (%read-char (symbol-value (synonym-stream-symbol stream))))
        ((two-way-stream-p stream) (%read-char (two-way-stream-input-stream stream)))
        ((echo-stream-p stream)
         (let ((character (%read-char (echo-stream-input-stream stream))))
           (cond ((echo-stream-unread stream) (setf (echo-stream-unread stream) nil))
                 (character (%write-char character (echo-stream-output-stream stream))))
           character))
        ((concatenated-stream-p stream) (%from-components stream '%read-char))
        ((%typep stream ':structure) (error 'type-error :datum stream :expected-type 'stream))
        (t (let ((character (%call-gray 9 stream)))
             (cond ((eq character ':eof) nil)
                   (t character))))))

(defun %unread-char (character stream)
  (cond ((file-stream-p stream) (fd-unread-char stream character))
        ((string-input-stream-p stream) (string-unread-char stream character))
        ((synonym-stream-p stream)
         (%unread-char character (symbol-value (synonym-stream-symbol stream))))
        ((two-way-stream-p stream)
         (%unread-char character (two-way-stream-input-stream stream)))
        ((echo-stream-p stream)
         (setf (echo-stream-unread stream) t)
         (%unread-char character (echo-stream-input-stream stream)))
        ((concatenated-stream-p stream)
         (%unread-char character (car (concatenated-stream-streams stream))))
        ((%typep stream ':structure) (error 'type-error :datum stream :expected-type 'stream))
        (t (%call-gray 10 stream character))))

(defun %peek-char (stream)
  "Return the next character of the input STREAM, or NIL at end of file, and
leave it to be read, without an echo stream echoing it."
  (cond ((synonym-stream-p stream) (%peek-char (symbol-value (synonym-stream-symbol stream))))
        ((two-way-stream-p stream) (%peek-char (two-way-stream-input-stream stream)))
        ((echo-stream-p stream) (%peek-char (echo-stream-input-stream stream)))
        ((concatenated-stream-p stream) (%from-components stream '%peek-char))
        ((%typep stream ':structure)
         (let ((character (%read-char stream)))
           (when character
             (%unread-char character stream))
           character))
        (t (let ((character (%call-gray 11 stream)))
             (cond ((eq character ':eof) nil)
                   (t character))))))

(defun %read-byte (stream)
  "Return the next integer of the binary input STREAM, or NIL at end of file."
  (cond ((file-stream-p stream)
         (unless (fd-binary-p stream)
           (%not-binary stream))
         (fd-read-byte stream))
        ((synonym-stream-p stream) (%read-byte (symbol-value (synonym-stream-symbol stream))))
        ((two-way-stream-p stream) (%read-byte (two-way-stream-input-stream stream)))
        ((echo-stream-p stream)
         (let ((byte (%read-byte (echo-stream-input-stream stream))))
           (when byte
             (%write-byte byte (echo-stream-output-stream stream)))
           byte))
        ((concatenated-stream-p stream) (%from-components stream '%read-byte))
        ((%typep stream ':structure) (%not-binary stream))
        (t (let ((byte (%call-gray 12 stream)))
             (cond ((eq byte ':eof) nil)
                   (t byte))))))

(defun read-char (&optional stream (eof-error-p t) eof-value recursive-p)
  "Read and return the next character of STREAM."
  (declare (ignore recursive-p))
  (let ((stream (input-designator stream)))
    (or (read-string-input-char stream (%read-char stream))
        (%end-of-file stream eof-error-p eof-value))))

(defun %read-char-no-hang (stream)
  "Return the next character of STREAM without blocking, :EOF at end of file,
or NIL if no complete character is available yet."
  (cond ((file-stream-p stream) (fd-read-char-no-hang stream))
        ((string-input-stream-p stream) (or (string-read-char stream) ':eof))
        ((synonym-stream-p stream)
         (%read-char-no-hang (symbol-value (synonym-stream-symbol stream))))
        ((two-way-stream-p stream)
         (%read-char-no-hang (two-way-stream-input-stream stream)))
        ((echo-stream-p stream)
         (let ((ch (%read-char-no-hang (echo-stream-input-stream stream))))
           (cond ((characterp ch)
                  (cond ((echo-stream-unread stream) (setf (echo-stream-unread stream) nil))
                        (t (%write-char ch (echo-stream-output-stream stream))))
                  ch)
                 (t ch))))
        ((concatenated-stream-p stream)
         (loop
           (let ((streams (concatenated-stream-streams stream)))
             (when (null streams)
               (return ':eof))
             (let ((ch (%read-char-no-hang (car streams))))
               (unless (eq ch ':eof)
                 (return ch))
               (setf (concatenated-stream-streams stream) (cdr streams))))))
        ((%typep stream ':structure) (error 'type-error :datum stream :expected-type 'stream))
        (t (%call-gray 13 stream))))

(defun read-char-no-hang (&optional stream (eof-error-p t) eof-value recursive-p)
  "Like READ-CHAR, but return NIL instead of waiting for input from a terminal,
pipe, or socket."
  (declare (ignore recursive-p))
  (let* ((stream (input-designator stream))
         (ch (%read-char-no-hang stream)))
    (cond ((eq ch ':eof) (%end-of-file stream eof-error-p eof-value))
          (t ch))))

(defun unread-char (character &optional stream)
  "Put CHARACTER, the last character read from STREAM, back, and return NIL."
  (let ((stream (input-designator stream)))
    (cond ((string-input-p stream) (string-unread-char stream character))
          (t (%unread-char character stream))))
  nil)

(defun peek-char (&optional peek-type stream (eof-error-p t) eof-value recursive-p)
  "Return the next character of STREAM without reading it. If PEEK-TYPE is T,
skip whitespace according to the current readtable. If it is a character,
skip up to that character."
  (declare (ignore recursive-p))
  (let ((stream (input-designator stream)))
    (loop
      (let ((character (cond ((string-input-p stream) (string-peek-char stream))
                             (t (%peek-char stream)))))
        (cond ((null character) (return (%end-of-file stream eof-error-p eof-value)))
              ((or (null peek-type)
                   (and (eq peek-type t) (not (whitespace-char-p character)))
                   (and (characterp peek-type) (char= character peek-type)))
               (return character))
              (t (read-string-input-char stream (%read-char stream))))))))

(defun %read-line (stream eof-error-p eof-value)
  "Read a line of the stream structure STREAM, as READ-LINE does."
  (let ((file (file-stream-p stream)))
    (when file
      (let ((line (fd-buffered-line stream)))
        (when line
          (return-from %read-line (values line nil)))))
    (let ((builder (make-builder)))
      (loop
        (when file
          (fd-read-run stream builder))
        (let ((character (read-string-input-char stream (%read-char stream))))
          (cond ((null character)
                 (return (cond ((> (builder-length builder) 0) (values (builder-string builder) t))
                               (t (values (%end-of-file stream eof-error-p eof-value) t)))))
                ((char= character #\Newline) (return (values (builder-string builder) nil)))
                (t (builder-add-char builder character))))))))

(defun read-line (&optional stream (eof-error-p t) eof-value recursive-p)
  "Read a line of STREAM and return it without its newline, and true if the line
ended at end of file rather than with a newline."
  (declare (ignore recursive-p))
  (let ((stream (input-designator stream)))
    (cond ((%typep stream ':structure) (%read-line stream eof-error-p eof-value))
          (t (multiple-value-bind (line missing-newline-p) (%call-gray 14 stream)
               (cond ((and missing-newline-p (= (length line) 0))
                      (values (%end-of-file stream eof-error-p eof-value) t))
                     (t (values line missing-newline-p))))))))

(defun read-byte (stream &optional (eof-error-p t) eof-value)
  "Read and return the next integer of the binary STREAM."
  (or (%read-byte stream)
      (%end-of-file stream eof-error-p eof-value)))

(defun %listen (stream)
  "Return T if a character is available on STREAM without waiting, :EOF if
STREAM is known to be at end of file, or NIL if it is waiting or unknown."
  (cond ((string-input-stream-p stream)
         (cond ((string-listen stream) t)
               (t ':eof)))
        ((file-stream-p stream) (fd-listen-status stream))
        ((synonym-stream-p stream) (%listen (symbol-value (synonym-stream-symbol stream))))
        ((two-way-stream-p stream) (%listen (two-way-stream-input-stream stream)))
        ((echo-stream-p stream) (%listen (echo-stream-input-stream stream)))
        ((concatenated-stream-p stream)
         ;; A component at its end gives way to the next one.
         (dolist (component (concatenated-stream-streams stream) ':eof)
           (let ((status (%listen component)))
             (unless (eq status ':eof)
               (return status)))))
        ((%stream-structure-p stream) nil)
        (t (and (%call-gray 15 stream) t))))

(defun listen (&optional stream)
  "True if a character is available on STREAM without waiting."
  (eq (%listen (input-designator stream)) t))

(defun clear-input (&optional stream)
  "Discard the buffered input of STREAM, and return NIL."
  (let ((stream (%resolve-input (input-designator stream))))
    (cond ((file-stream-p stream) (fd-clear-input stream))
          ((not (%stream-structure-p stream)) (%call-gray 16 stream)))
    nil))

;;;; Streams in general

;;; CLOSE, OPEN-STREAM-P, INPUT-STREAM-P, OUTPUT-STREAM-P, INTERACTIVE-STREAM-P,
;;; and STREAM-ELEMENT-TYPE call the functions named with a % here, which answer
;;; for stream structures, and which become the methods on T of the generic
;;; functions that replace them when Gray streams are defined. A stream structure
;;; made of a Gray stream asks the Gray stream, through the standard function.

(defun %ask-component (function stream component)
  "Return the value of the standard FUNCTION on COMPONENT, a stream that is not a
structure, which the stream structure STREAM passes the question on to; signal
that STREAM is not a stream if it is COMPONENT itself."
  (when (eq component stream)
    (error 'type-error :datum stream :expected-type 'stream))
  (funcall function component))

(defun %stream-structure (stream)
  "Return STREAM after checking that it is a stream structure."
  (unless (%stream-structure-p stream)
    (error 'type-error :datum stream :expected-type 'stream))
  stream)

(defun %close (stream abort)
  "Close the stream structure STREAM, as CLOSE does."
  (when (or (%stream-open-p stream)
            (and (file-stream-p stream) (fd-open-p stream)))
    (unwind-protect
         (when (file-stream-p stream)
           (fd-close stream abort))
      (setf (%stream-open-p stream) nil)))
  t)

(defun close (stream &key abort)
  "Close STREAM, and return T. If ABORT is true, discard its buffered output and
undo what opening it did to its file."
  (%close stream abort))

(defun %open-stream-p (stream)
  "True if the stream structure STREAM is open."
  (cond ((file-stream-p stream) (and (%stream-open-p stream) (fd-open-p stream)))
        (t (%stream-open-p stream))))

(defun open-stream-p (stream)
  "True if STREAM is open."
  (%open-stream-p stream))

(defun %input-stream-p (stream)
  "True if the stream structure STREAM can be read from."
  (let ((source (%resolve-input (%stream-structure stream))))
    (cond ((%stream-structure-p source)
           (or (and (file-stream-p source) (fd-input-p source))
               (string-input-stream-p source)
               (echo-stream-p source)
               (concatenated-stream-p source)))
          (t (%ask-component 'input-stream-p stream source)))))

(defun input-stream-p (stream)
  "True if STREAM can be read from."
  (%input-stream-p stream))

(defun %output-stream-p (stream)
  "True if the stream structure STREAM can be written to."
  (let ((target (%resolve (%stream-structure stream))))
    (cond ((%stream-structure-p target)
           (or (and (file-stream-p target) (fd-output-p target))
               (string-output-stream-p target)
               (fill-pointer-output-stream-p target)
               (broadcast-stream-p target)))
          (t (%ask-component 'output-stream-p stream target)))))

(defun output-stream-p (stream)
  "True if STREAM can be written to."
  (%output-stream-p stream))

(defun %interactive-stream-p (stream)
  "True if the stream structure STREAM reads from a terminal."
  (let ((source (%resolve-input (%stream-structure stream))))
    (cond ((%stream-structure-p source) (and (file-stream-p source) (fd-interactive-p source)))
          (t (%ask-component 'interactive-stream-p stream source)))))

(defun interactive-stream-p (stream)
  "True if STREAM reads from a terminal."
  (%interactive-stream-p stream))

(defun %last-component (stream function default)
  "Return the value of FUNCTION on the last component of the broadcast STREAM, or
DEFAULT if it has none."
  (let ((streams (broadcast-stream-streams stream)))
    (cond (streams (funcall function (car (last streams))))
          (t default))))

(defun %stream-element-type (stream)
  "Return the element type of the stream structure STREAM."
  (let ((target (%resolve (%stream-structure stream))))
    (cond ((file-stream-p target) (fd-element-type target))
          ((broadcast-stream-p target) (%last-component target 'stream-element-type t))
          ((concatenated-stream-p target)
           (let ((streams (concatenated-stream-streams target)))
             (and streams (stream-element-type (first streams)))))
          ((%stream-structure-p target) 'character)
          (t (%ask-component 'stream-element-type stream target)))))

(defun stream-element-type (stream)
  "Return the element type of STREAM."
  (%stream-element-type stream))

(defun stream-external-format (stream)
  "Return the external format of STREAM, a file stream, or :DEFAULT."
  (let ((stream (%resolve-file stream)))
    (cond ((file-stream-p stream) (fd-external-format stream))
          ((broadcast-stream-p stream) (%last-component stream 'stream-external-format ':default))
          (t ':default))))

(defmacro with-open-stream ((variable stream) &body body)
  "Evaluate BODY with VARIABLE bound to STREAM, which is closed afterward."
  (multiple-value-bind (declarations forms) (parse-body body)
    `(let ((,variable ,stream))
       ,@declarations
       (unwind-protect (progn ,@forms)
         (close ,variable)))))

(defun file-length (stream)
  "Return the length of the file of STREAM in elements, or NIL if it has none.
For a broadcast stream, return that of its last component, or 0."
  (let ((stream (%resolve-file stream)))
    (cond ((file-stream-p stream) (fd-file-length stream))
          ((broadcast-stream-p stream) (%last-component stream 'file-length 0))
          (t (error 'type-error :datum stream :expected-type 'file-stream)))))

(defun file-position (stream &optional (position nil position-p))
  "Return the position of STREAM, in elements of a file stream or characters of
a string stream, or NIL if it has none. With POSITION, a nonnegative integer,
:START, or :END, move there, and return true if that could be done. For a
broadcast stream, use its last component, or return 0."
  (let ((stream (%resolve-file stream)))
    (cond ((file-stream-p stream) (fd-file-position stream position-p position))
          ((or (string-input-stream-p stream) (string-output-stream-p stream)
               (fill-pointer-output-stream-p stream))
           (string-position stream position-p position))
          ((broadcast-stream-p stream)
           (%last-component stream
                            (lambda (last)
                              (cond (position-p (file-position last position))
                                    (t (file-position last))))
                            0))
          ((%stream-structure-p stream) nil)
          (position-p (%call-gray 17 stream position))
          (t (%call-gray 17 stream)))))

(defun file-string-length (stream object)
  "Return the number of bytes that writing OBJECT, a character or string, to the
file STREAM takes, or NIL if it cannot be encoded. For a broadcast stream,
use its last component, or return 1."
  (let ((stream (%resolve-file stream)))
    (cond ((file-stream-p stream)
           (fd-string-length stream (cond ((characterp object) (string object))
                                          (t (ensure-simple-string object)))))
          ((broadcast-stream-p stream)
           (%last-component stream (lambda (last) (file-string-length last object)) 1))
          (t (error 'type-error :datum stream :expected-type 'file-stream)))))

(defun %binary-transfer-p (stream sequence input)
  "True if READ-SEQUENCE of SEQUENCE on STREAM, if INPUT is true, or else
WRITE-SEQUENCE, transfers integers rather than characters."
  (flet ((side (input-stream output-stream)
           (%binary-transfer-p (cond (input input-stream) (t output-stream)) sequence input)))
    (cond ((synonym-stream-p stream)
           (%binary-transfer-p (symbol-value (synonym-stream-symbol stream)) sequence input))
          ((two-way-stream-p stream)
           (side (two-way-stream-input-stream stream) (two-way-stream-output-stream stream)))
          ((echo-stream-p stream)
           (side (echo-stream-input-stream stream) (echo-stream-output-stream stream)))
          ((broadcast-stream-p stream)
           (%last-component stream (lambda (last) (%binary-transfer-p last sequence input)) nil))
          ((concatenated-stream-p stream)
           (let ((streams (concatenated-stream-streams stream)))
             (and streams (%binary-transfer-p (first streams) sequence input))))
          (t (and (file-stream-p stream) (fd-transfers-integers-p stream sequence))))))

(defun %byte-data (sequence)
  "Return the u8-vector that holds the elements of SEQUENCE and the index in it of
SEQUENCE's first element, or NIL if SEQUENCE is not a vector of bytes."
  (let ((offset 0))
    (loop
      (cond ((%typep sequence ':u8-vector) (return (values sequence offset)))
            ((not (= (%type-code sequence) +widetag-array-header+)) (return nil)))
      (let ((displacement (%object-ref sequence ':array-header ':displacement)))
        (when (integerp displacement)
          (setq offset (+ offset displacement))))
      (setq sequence (%object-ref sequence ':array-header ':data)))))

(defun read-sequence (sequence stream &key (start 0) end)
  "Read elements of STREAM into SEQUENCE from START to END, and return the index
after the last element stored."
  (let ((end (checked-end (length sequence) start end))
        (file (%resolve-input stream)))
    (cond ((not (%stream-structure-p file))
           (%call-gray 18 file sequence start end))
          ((and (file-stream-p file)
                (multiple-value-bind (data offset) (%byte-data sequence)
                  (let ((index (and data (fd-read-bytes file data (+ start offset)
                                                        (+ end offset)))))
                    (and index (- index offset))))))
          (t (let* ((binary (%binary-transfer-p stream sequence t))
                    (copy (and (not binary) (file-stream-p file) (simple-string-p sequence)))
                    ;; Bounds are checked above, but reading can change a fill pointer.
                    (check-fill (and (vectorp sequence) (array-has-fill-pointer-p sequence)))
                    (tail (and (listp sequence) (nthcdr start sequence))))
               (do ((i start (+ i 1)))
                   ((>= i end) end)
                 (when copy
                   (setq i (fd-read-characters file sequence i end))
                   (when (>= i end)
                     (return end)))
                 (let ((element (cond (binary (read-byte stream nil nil))
                                      (t (read-char stream nil nil)))))
                   (unless element
                     (return i))
                   (cond (tail (setf (car tail) element
                                     tail (cdr tail)))
                         (check-fill (setf (elt sequence i) element))
                         (t (setf (aref sequence i) element))))))))))

(defun write-sequence (sequence stream &key (start 0) end)
  "Write the elements of SEQUENCE from START to END to STREAM, and return
SEQUENCE."
  (let ((end (checked-end (length sequence) start end))
        (file (%resolve stream)))
    (cond ((not (%stream-structure-p file))
           (%call-gray 19 file sequence start end))
          ((and (file-stream-p file)
                (multiple-value-bind (data offset) (%byte-data sequence)
                  (and data (fd-write-bytes file data (+ start offset) (+ end offset))))))
          ((stringp sequence) (write-string sequence stream :start start :end end))
          (t (let ((binary (%binary-transfer-p stream sequence nil))
                   (tail (and (listp sequence) (nthcdr start sequence))))
               (do ((i start (+ i 1)))
                   ((>= i end))
                 (let ((element (cond (tail (pop tail)) (t (elt sequence i)))))
                   (cond (binary (write-byte element stream))
                         (t (write-char element stream)))))))))
  sequence)

(defun %query (control arguments answers)
  "Ask the question of CONTROL and ARGUMENTS on *QUERY-IO* until the answer is
the car of an entry of ANSWERS, and return the entry's cdr."
  (loop
    (fresh-line *query-io*)
    (when control
      (apply 'format *query-io* control arguments))
    (write-string (car (car answers)) *query-io*)
    (force-output *query-io*)
    (let* ((line (read-line *query-io* nil ""))
           (entry (assoc (string-trim " " line) (cdr answers) :test 'string-equal)))
      (when entry
        (return (cdr entry))))))

(defun y-or-n-p (&optional control &rest arguments)
  "Ask a question on *QUERY-IO* and return true if the answer is y, NIL if n."
  (%query control arguments '((" (y or n) ") ("y" . t) ("n" . nil))))

(defun yes-or-no-p (&optional control &rest arguments)
  "Ask a question on *QUERY-IO* and return true if the answer is yes, NIL if no."
  (%query control arguments '((" (yes or no) ") ("yes" . t) ("no" . nil))))

;;;; The standard stream variables

(defvar *standard-output* *stdout*
  "The default output stream.")

(defvar *error-output* *stderr*
  "The stream for warnings and errors.")

(defvar *standard-input* *stdin*
  "The default input stream.")

(defvar *terminal-io* (make-two-way-stream *standard-input* *standard-output*)
  "The stream of the user's terminal.")

(defvar *query-io* (make-synonym-stream '*terminal-io*)
  "The stream for questions to the user.")

(defvar *debug-io* (make-synonym-stream '*terminal-io*)
  "The stream of the debugger.")

(defvar *trace-output* (make-synonym-stream '*standard-output*)
  "The stream of TRACE.")
