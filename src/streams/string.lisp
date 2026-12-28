(defpackage #:miser-internal/streams/string
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/streams/base)
  (:import-from #:miser-internal/kernel/defstruct #:find-layout)
  (:import-from #:miser-internal/kernel/early-macros #:parse-body)
  (:import-from #:miser-internal/kernel/strings
                #:make-builder #:builder-string #:builder-clear #:builder-bytes #:builder-length
                #:decode-char #:char-offset #:ensure-simple-string)
  (:export
   #:string-input-stream-p
   #:string-output-stream-p
   #:fill-pointer-output-stream-p
   #:string-input-p
   #:read-string-input-char
   #:string-read-char
   #:string-unread-char
   #:string-peek-char
   #:string-listen
   #:string-position
   #:string-output-builder
   #:%output-builder
   #:fill-pointer-write-char
   #:string-column
   #:take-string-stream
   #:expose-string-stream
   #:finish-string-stream
   #:%make-fill-pointer-output-stream
   #:string-line-start-p)
  (:documentation
   "String streams: input streams that read a string, output streams that
accumulate the UTF-8 encoding of what is written to them, and the output
streams of WITH-OUTPUT-TO-STRING that add to a string with a fill pointer.

READ-CHAR recognizes a string input stream by its layout and reads an ASCII
character from it in line (READ-STRING-INPUT-CHAR). The stream keeps only the
offset of the next character, and counts the characters read when it is asked
for them, from where it counted them last.

Writing to an output string stream does not track its column, which is
found when it is asked for from what the stream holds: the characters after
its last newline. The column found is kept with the length of the output
then, so that the next search stops there."))

(in-package #:miser-internal/streams/string)

(defstruct (string-stream (:include stream) (:constructor nil) (:copier nil) (:predicate nil)))

;;; COLUMN, the slot of STREAM, is the column after the first MARK bytes of
;;; the output.
(defstruct (string-output-stream (:include string-stream)
                                 (:constructor %make-string-output-stream ())
                                 (:copier nil) (:conc-name %output-))
  (builder (make-builder))
  (mark 0)
  ;; True if only its taker has the stream, which TAKE-STRING-STREAM returned.
  (private nil))

;;; STRING is a simple string, and OFFSET and END are byte offsets into it: of
;;; the next character to read and of the end. BASE is the byte offset where
;;; the stream starts, and START the index of the character there. COUNT is
;;; the number of characters from BASE to the byte offset MARK. UNREAD is the
;;; offset that UNREAD-CHAR moved back to last, so that it can refuse to move
;;; back twice without a character being read in between.
(defstruct (string-input-stream (:include string-stream)
                                (:constructor %make-string-input-stream
                                    (string offset end base start mark))
                                (:copier nil) (:conc-name %input-))
  string offset end base start mark (count 0) (unread nil))

;;; COLUMN, the slot of STREAM, is the column after the first MARK characters
;;; of STRING.
(defstruct (fill-pointer-output-stream (:include string-stream)
                                       (:constructor %make-fill-pointer-output-stream (string))
                                       (:copier nil) (:conc-name %fill-pointer-))
  string (mark 0))

;;; The words of a string input stream that READ-STRING-INPUT-CHAR reads and
;;; writes: a header and the layout come first, then the OPEN-P and COLUMN
;;; slots of STREAM, and then STRING, OFFSET, and END.
(defconstant +open-word+ 2)
(defconstant +string-word+ 4)
(defconstant +offset-word+ 5)
(defconstant +end-word+ 6)

(defmacro string-input-p (stream)
  "Expand to true if the value of the variable STREAM is a string input stream."
  `(and (%typep ,stream ':structure)
        (eq (%object-ref ,stream ':structure-instance ':layout)
            (load-time-value (find-layout 'string-input-stream t) t))))

(defmacro read-string-input-char (stream otherwise)
  "Expand to the next character of the value of the variable STREAM, or NIL at
its end, if it is an open string input stream, reading an ASCII character in
line; or else to OTHERWISE."
  (let ((offset (gensym "OFFSET"))
        (byte (gensym "BYTE")))
    `(cond ((and (string-input-p ,stream) (%object-ref-x ,stream +open-word+))
            (let ((,offset (%object-ref-x ,stream +offset-word+)))
              (cond ((>= ,offset (%object-ref-x ,stream +end-word+)) nil)
                    (t (let ((,byte (%byte-ref (%object-ref-x ,stream +string-word+) ,offset)))
                         (cond ((< ,byte #x80)
                                (%object-set-x ,stream +offset-word+ (+ ,offset 1))
                                (code-char ,byte))
                               (t (string-read-char ,stream))))))))
           (t ,otherwise))))

(defun %check-open (stream)
  "Signal an error if the string STREAM has been closed."
  (unless (%stream-open-p stream)
    (signal-stream-error stream "~S is closed." stream)))

(defun string-read-char (stream)
  "Return the next character of the string input STREAM, or NIL at its end."
  (%check-open stream)
  (let ((offset (%input-offset stream)))
    (cond ((>= offset (%input-end stream)) nil)
          (t (multiple-value-bind (character next) (decode-char (%input-string stream) offset)
               (setf (%input-offset stream) next)
               character)))))

(defun string-unread-char (stream character)
  "Put CHARACTER, the character read last from the string input STREAM, back: move
back over its UTF-8 encoding. Signal an error if it was not read last."
  (%check-open stream)
  (let* ((string (%input-string stream))
         (end (%input-offset stream))
         (start end))
    (when (and (> start (%input-base stream)) (not (eql start (%input-unread stream))))
      (loop
        (setq start (- start 1))
        (unless (= (logand (%byte-ref string start) #xC0) #x80)
          (return))))
    (unless (and (< start end) (eql (decode-char string start) character))
      (signal-stream-error stream "~S is not the character read last from ~S." character stream))
    (setf (%input-offset stream) start
          (%input-unread stream) start)))

(defun string-peek-char (stream)
  "Return the next character of the string input STREAM without reading it, or
NIL at its end."
  (%check-open stream)
  (let ((offset (%input-offset stream)))
    (and (< offset (%input-end stream))
         (values (decode-char (%input-string stream) offset)))))

(defun string-listen (stream)
  "True if the string input STREAM has characters left."
  (< (%input-offset stream) (%input-end stream)))

(defun %characters-read (stream)
  "Return the number of characters read from the string input STREAM, counting
from where they were counted last."
  (let ((string (%input-string stream))
        (offset (%input-offset stream))
        (mark (%input-mark stream))
        (count (%input-count stream)))
    (setf (%input-count stream) (cond ((>= offset mark) (+ count (character-count string mark offset)))
                                      (t (- count (character-count string offset mark))))
          (%input-mark stream) offset)
    (%input-count stream)))

(defun string-position (stream position-p position)
  "Return the number of characters read from the string input STREAM, or written
to the string output STREAM; or with POSITION-P, move the input STREAM to
POSITION, an index, :START, or :END, and return true if that could be done."
  (cond ((not position-p)
         (cond ((string-input-stream-p stream) (%characters-read stream))
               ((string-output-stream-p stream)
                (let ((builder (%output-builder stream)))
                  (utf-8-count (builder-bytes builder) 0 (builder-length builder))))
               (t (fill-pointer (%fill-pointer-string stream)))))
        ((not (string-input-stream-p stream)) nil)
        (t (let* ((string (%input-string stream))
                  (length (character-count string (%input-base stream) (%input-end stream)))
                  (index (case position
                           ((:start) 0)
                           ((:end) length)
                           (otherwise position))))
             (unless (and (integerp index) (<= 0 index length))
               (error 'type-error :datum position
                                  :expected-type `(or (integer 0 ,length) (member :start :end))))
             (setf (%input-offset stream) (char-offset string (+ (%input-start stream) index))
                   (%input-unread stream) nil)
             t))))

(declaim (inline string-output-builder))

(defun string-output-builder (stream)
  "Return the builder of the string output STREAM, which must be open."
  (unless (%stream-open-p stream)
    (%check-open stream))
  (%output-builder stream))

(defun fill-pointer-write-char (stream character)
  "Write CHARACTER to the output STREAM of WITH-OUTPUT-TO-STRING."
  (%check-open stream)
  (vector-push-extend character (%fill-pointer-string stream)))

(defun string-column (stream)
  "Return the column of the string output STREAM, or of the output STREAM of
WITH-OUTPUT-TO-STRING: the number of characters after the last newline in what
it holds. Only what was written since the column was last found is searched."
  (cond ((string-output-stream-p stream)
         (let* ((builder (%output-builder stream))
                (bytes (builder-bytes builder))
                (end (builder-length builder))
                (mark (%output-mark stream)))
           (when (< mark end)
             (let ((newline (%primitive 'search-string (load-time-value (string #\Newline)) 0 1
                                        bytes mark end nil t)))
               (setf (%stream-column stream)
                     (cond (newline (utf-8-count bytes (+ mark newline 1) end))
                           (t (+ (%stream-column stream) (utf-8-count bytes mark end))))
                     (%output-mark stream) end)))
           (%stream-column stream)))
        (t (let* ((string (%fill-pointer-string stream))
                  (end (fill-pointer string))
                  (mark (%fill-pointer-mark stream)))
             (when (> mark end)
               (setf mark 0
                     (%stream-column stream) 0))
             (let ((newline (position #\Newline string :start mark :end end :from-end t)))
               (setf (%stream-column stream) (cond (newline (- end newline 1))
                                                   (t (+ (%stream-column stream) (- end mark))))
                     (%fill-pointer-mark stream) end))
             (%stream-column stream)))))

(defun string-line-start-p (stream)
  "True if the column of the string output STREAM is 0."
  (let* ((builder (%output-builder stream))
         (end (builder-length builder)))
    (cond ((< (%output-mark stream) end)
           (= (%byte-ref (builder-bytes builder) (- end 1)) (char-code #\Newline)))
          (t (eql (%stream-column stream) 0)))))

(defun make-string-output-stream (&key element-type)
  "Return a stream that accumulates the characters written to it."
  (declare (ignore element-type))
  (%make-string-output-stream))

(defun get-output-stream-string (stream)
  "Return the characters written to the string output STREAM since the last
call, and clear them."
  (let ((builder (%output-builder stream)))
    (prog1 (builder-string builder)
      ;; Use the builder again, but don't keep much memory for that.
      (if (<= (%header-info (builder-bytes builder)) 1024)
          (builder-clear builder)
          (setf (%output-builder stream) (make-builder)))
      (setf (%output-mark stream) 0
            (%stream-column stream) 0))))

(defvar *spare-string-stream* nil
  "An empty string output stream that nothing uses, or NIL.")

(defun take-string-stream ()
  "Return an empty string output stream for a function that writes to it, calls
EXPOSE-STRING-STREAM before other code can see it, and then calls
FINISH-STRING-STREAM. A stream that is not finished, because of a nonlocal exit,
is garbage."
  (let* ((spare *spare-string-stream*)
         (stream (cond ((and spare
                             (eq (%primitive 'cas-symbol-value '*spare-string-stream* spare nil)
                                 spare))
                        spare)
                       (t (%make-string-output-stream)))))
    (setf (%output-private stream) t)
    stream))

(defun expose-string-stream (stream)
  "Note that code which can keep STREAM, any stream, is about to see it."
  (when (string-output-stream-p stream)
    (setf (%output-private stream) nil)))

(defun finish-string-stream (stream)
  "Return the characters written to STREAM, which TAKE-STRING-STREAM returned, and
keep it for the next use, or close it if other code has seen it."
  (let ((string (get-output-stream-string stream)))
    (cond ((%output-private stream)
           (%primitive 'memory-barrier)
           (setq *spare-string-stream* stream))
          (t (setf (%stream-open-p stream) nil)))
    string))

(defun make-string-input-stream (string &optional (start 0) end)
  "Return a stream that reads the characters of STRING from START to END."
  (let* ((string (ensure-simple-string string))
         (length (%header-info string))
         (end (checked-end length start end))
         (base (char-offset string start)))
    (%make-string-input-stream string base
                               (cond ((= end length) (%byte-length string))
                                     (t (char-offset string end)))
                               base start base)))

(defmacro with-output-to-string ((variable &optional string &key (element-type nil element-type-p))
                                 &body body)
  "Evaluate BODY with VARIABLE bound to a string output stream, which is closed
afterward. Return the string written to it; or, if STRING is given, add the
output to STRING, which has a fill pointer, and return the values of BODY."
  (multiple-value-bind (declarations forms) (parse-body body)
    `(let ((,variable ,(cond ((and string element-type-p)
                              `(%make-fill-pointer-output-stream (prog1 ,string ,element-type)))
                             (string `(%make-fill-pointer-output-stream ,string))
                             (element-type-p `(make-string-output-stream :element-type ,element-type))
                             (t '(make-string-output-stream)))))
       ,@declarations
       (unwind-protect ,(cond (string `(progn ,@forms))
                              (t `(progn ,@forms (get-output-stream-string ,variable))))
         (close ,variable)))))

(defmacro with-input-from-string ((variable string &key index (start 0) end) &body body)
  "Evaluate BODY with VARIABLE bound to a stream that reads STRING from START to
END, which is closed afterward; if INDEX is given, store in it the index where
reading stopped when BODY returns."
  (multiple-value-bind (declarations forms) (parse-body body)
    (let ((protected `(unwind-protect (progn ,@forms)
                        (close ,variable))))
      `(let ((,variable (make-string-input-stream ,string ,start ,end)))
         ,@declarations
         ,(cond (index `(multiple-value-prog1 ,protected
                          (setf ,index (%string-input-index ,variable))))
                (t protected))))))

(defun %string-input-index (stream)
  (+ (%input-start stream) (%characters-read stream)))
