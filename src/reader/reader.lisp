(defpackage #:miser-internal/reader/reader
  (:use #:cl)
  (:import-from #:miser-internal/kernel/defstruct #:structure-constructor)
  (:import-from #:miser-internal/kernel/character-names #:name-code)
  (:import-from #:miser-ext #:simple-reader-error #:map-readtable)
  (:export #:*source-positions* #:*source-stream* #:*form-position* #:whitespace-char-p)
  (:documentation
   "The Lisp reader (CLHS chapter 2).

The cross-compiler runs it in the host to read target code, with the
target's readtable and features, and Miser runs it as its own reader. It
defines READ, READ-PRESERVING-WHITESPACE, READ-FROM-STRING,
READ-DELIMITED-LIST, *READTABLE*, the readtable type, and the functions that
query and change readtables.

Backquote is expanded as it is read, into calls of LIST, LIST*, APPEND,
APPLY, and VECTOR."))

(in-package #:miser-internal/reader/reader)

(defun %report-reader-error (condition stream)
  "Report CONDITION, a SIMPLE-READER-ERROR, to STREAM: its message, then the
stream it was read from and the file position there, if it has one."
  (let* ((input (stream-error-stream condition))
         (position (ignore-errors (file-position input))))
    (apply 'format stream (simple-condition-format-control condition)
           (simple-condition-format-arguments condition))
    (format stream "~%  Stream: ~S" input)
    (when position (format stream ", file position ~D" position))))

(define-condition simple-reader-error (reader-error simple-condition)
  ()
  (:report %report-reader-error)
  (:documentation "A reader error described by a format control and its arguments."))

(defun %error (stream control &rest arguments)
  (error 'simple-reader-error :stream stream :format-control control
                              :format-arguments arguments))

;;;; Readtables

(defun %make-ascii-table (value)
  "Return a vector of VALUE for each ASCII character. It never changes, since
several readtables and threads can use it."
  (make-array 128 :initial-element value))

(defmacro %change-table ((accessor object &rest arguments) index code value)
  "Make VALUE the element for CODE of the table in the given place of OBJECT, its
word INDEX, by putting a changed copy there. If another thread puts one there in
the meantime, change that one."
  (let ((table (gensym "TABLE")) (copy (gensym "COPY")))
    `(loop
       (let ((,table (,accessor ,object ,@arguments)))
         (when (eq (svref ,table ,code) ,value)
           (return))
         (let ((,copy (copy-seq ,table)))
           (setf (svref ,copy ,code) ,value)
           #+miser-xc-host (progn ,index (setf (,accessor ,object ,@arguments) ,copy))
           #-miser-xc-host (when (eq (miser-internal/kernel/primitives:%primitive
                                      'compare-and-swap ,object ,index ,table ,copy)
                                     ,table)
                             (return)))))))

(defstruct (readtable (:constructor %make-readtable) (:copier nil) (:predicate readtablep))
  "Character syntax types, reader macro functions, and dispatch tables. A copy of
a readtable shares the vectors, which never change: %CHANGE-TABLE makes new ones,
since programs copy readtables often and rarely change them."
  ;; The syntax types of the ASCII characters, by code. Keep this slot first,
  ;; and the next one second, for %SET-SYNTAX.
  (syntax (%make-ascii-table ':constituent) :type simple-vector)
  ;; The reader macro functions of the ASCII characters, by code, or NIL.
  (macros (%make-ascii-table nil) :type simple-vector)
  ;; The syntax types and reader macro functions of other characters that
  ;; have them, as a hash table from a character to (syntax . function), or
  ;; NIL if there are none.
  (others nil)
  ;; The dispatching macro characters and their dispatch tables, as an alist.
  (dispatch '())
  ;; The case sensitivity mode, which READTABLE-CASE reads.
  (mode ':upcase))

(defvar *standard-readtable* nil
  "The standard readtable, which is never modified.")

(defvar *readtable* nil
  "The current readtable.")

(defun %other-entry (char readtable)
  "Return the (syntax . function) entry of the non-ASCII CHAR in READTABLE, or NIL."
  (let ((others (readtable-others readtable)))
    (and others (values (gethash char others)))))

(defun %syntax (char &optional (readtable *readtable*))
  "Return the syntax type of CHAR in READTABLE."
  (let ((code (char-code char)))
    (cond ((< code 128) (svref (readtable-syntax readtable) code))
          (t (let ((entry (%other-entry char readtable)))
               (cond (entry (car entry))
                     (t ':constituent)))))))

(defun whitespace-char-p (char)
  "True if CHAR has whitespace syntax in the current readtable."
  (eq (%syntax char) ':whitespace))

(declaim (inline %char-syntax))
(defun %char-syntax (char syntax)
  "Return the syntax type of CHAR in the current readtable, whose vector of the
syntax types of the ASCII characters is SYNTAX."
  (let ((code (char-code char)))
    (cond ((< code 128) (svref syntax code))
          (t (%syntax char)))))

;;; The readtables hold the reader macro functions of the standard syntax as
;;; their indices in *STANDARD-MACROS*, which only the reader refers to, so that
;;; a stripped program that never reads keeps none of them.

(defvar *standard-macros*
  #(%read-list %read-right-parenthesis %read-quote %read-comment %read-string %read-backquote
    %read-comma %read-dispatch %read-character %read-function %read-vector %read-uninterned
    %read-eval %read-radix %read-complex %read-feature %read-block-comment %read-label
    %read-reference %read-bit-vector %read-array %read-pathname %read-structure %read-binary
    %read-octal %read-hexadecimal)
  "The reader macro functions of the standard syntax, by the index that stands for
them in readtables.")

(defun %standard-macro (function)
  "Return FUNCTION, a reader macro function, or the standard one whose index it is."
  (cond ((typep function 'fixnum) (svref *standard-macros* function))
        (t function)))

(defun %macro-function (char readtable)
  "Return the reader macro function of CHAR in READTABLE, or NIL."
  (let ((code (char-code char)))
    (%standard-macro (cond ((< code 128) (svref (readtable-macros readtable) code))
                           (t (cdr (%other-entry char readtable)))))))

(defun %set-syntax (char type function readtable)
  "Make TYPE the syntax type of CHAR in READTABLE, and FUNCTION, or NIL, its
reader macro function."
  (let ((code (char-code char)))
    (cond ((< code 128)
           ;; The first two slots, after the header and the layout.
           (%change-table (readtable-syntax readtable) 2 code type)
           (%change-table (readtable-macros readtable) 3 code function))
          (t (unless (readtable-others readtable)
               (setf (readtable-others readtable) (make-hash-table)))
             (setf (gethash char (readtable-others readtable)) (cons type function))))))

(defun %copy-table (table)
  (let ((copy (make-hash-table)))
    (maphash (lambda (key value) (setf (gethash key copy) value)) table)
    copy))

;;; A dispatch table is a vector of a vector of the functions of the ASCII
;;; sub-characters, by code, and a hash table of the functions of the others
;;; or NIL. Sub-characters are upcased.

(defun %make-dispatch-table ()
  (vector (%make-ascii-table nil) nil))

(defun %copy-dispatch-table (table)
  (vector (svref table 0) (and (svref table 1) (%copy-table (svref table 1)))))

(defun %dispatch-function (table sub-char)
  (let ((code (char-code (char-upcase sub-char)))
        (others (svref table 1)))
    (%standard-macro (cond ((< code 128) (svref (svref table 0) code))
                           (others (values (gethash (char-upcase sub-char) others)))
                           (t nil)))))

(defun %set-dispatch-function (table sub-char function)
  (let ((code (char-code (char-upcase sub-char))))
    (cond ((< code 128) (%change-table (svref table 0) 1 code function))
          (t (unless (svref table 1)
               (setf (svref table 1) (make-hash-table)))
             (setf (gethash (char-upcase sub-char) (svref table 1)) function)))))

(defun %copy-dispatch-entry (entry)
  (cons (car entry) (%copy-dispatch-table (cdr entry))))

(defun copy-readtable (&optional (from *readtable*) to)
  "Copy the readtable FROM, or the standard readtable if FROM is NIL, into TO or
a new readtable, and return the copy."
  (let* ((from (or from *standard-readtable*))
         (syntax (readtable-syntax from))
         (macros (readtable-macros from))
         (others (and (readtable-others from) (%copy-table (readtable-others from))))
         (dispatch (mapcar '%copy-dispatch-entry (readtable-dispatch from)))
         (mode (readtable-mode from)))
    (cond (to
           (setf (readtable-syntax to) syntax
                 (readtable-macros to) macros
                 (readtable-others to) others
                 (readtable-dispatch to) dispatch
                 (readtable-mode to) mode)
           to)
          (t (%make-readtable :syntax syntax :macros macros :others others
                              :dispatch dispatch :mode mode)))))

(defun readtable-case (readtable)
  "Return the case sensitivity mode of READTABLE: :UPCASE, :DOWNCASE, :PRESERVE,
or :INVERT."
  (readtable-mode readtable))

(defun (setf readtable-case) (mode readtable)
  "Set the case sensitivity mode of READTABLE to MODE: :UPCASE, :DOWNCASE,
:PRESERVE, or :INVERT."
  (unless (member mode '(:upcase :downcase :preserve :invert))
    (error 'type-error :datum mode :expected-type '(member :upcase :downcase :preserve :invert)))
  (setf (readtable-mode readtable) mode))

(defun %remove-dispatch (char readtable)
  (setf (readtable-dispatch readtable)
        (remove char (readtable-dispatch readtable) :key 'car)))

(defun set-macro-character (char function &optional non-terminating-p (readtable *readtable*))
  "Make CHAR a macro character of READTABLE that calls FUNCTION."
  (%remove-dispatch char readtable)
  (%set-syntax char
               (cond (non-terminating-p ':non-terminating)
                     (t ':terminating))
               function readtable)
  t)

(defun get-macro-character (char &optional (readtable *readtable*))
  "Return the reader macro function of CHAR in READTABLE, and whether CHAR is
non-terminating."
  (let* ((readtable (or readtable *standard-readtable*))
         (function (%macro-function char readtable)))
    (values function
            (and function (eq (%syntax char readtable) ':non-terminating)))))

(defun make-dispatch-macro-character (char &optional non-terminating-p (readtable *readtable*))
  "Make CHAR a dispatching macro character of READTABLE."
  (set-macro-character char '%read-dispatch non-terminating-p readtable)
  (push (cons char (%make-dispatch-table)) (readtable-dispatch readtable))
  t)

(defun %dispatch-table (char readtable)
  (or (cdr (assoc char (readtable-dispatch readtable)))
      (error "~S is not a dispatching macro character." char)))

(defun set-dispatch-macro-character (char sub-char function &optional (readtable *readtable*))
  "Make FUNCTION the function of SUB-CHAR after the dispatching character CHAR."
  (when (digit-char-p sub-char)
    (error "The digit ~S cannot be a dispatching sub-character." sub-char))
  (%set-dispatch-function (%dispatch-table char readtable) sub-char function)
  t)

(defun get-dispatch-macro-character (char sub-char &optional (readtable *readtable*))
  "Return the function of SUB-CHAR after the dispatching character CHAR."
  (and (not (digit-char-p sub-char))
       (%dispatch-function (%dispatch-table char (or readtable *standard-readtable*)) sub-char)))

(defun set-syntax-from-char (to-char from-char &optional (to-readtable *readtable*)
                                                         (from-readtable *standard-readtable*))
  "Give TO-CHAR in TO-READTABLE the syntax of FROM-CHAR in FROM-READTABLE."
  (let* ((from-readtable (or from-readtable *standard-readtable*))
         (dispatch (cdr (assoc from-char (readtable-dispatch from-readtable)))))
    (%remove-dispatch to-char to-readtable)
    (%set-syntax to-char (%syntax from-char from-readtable)
                 (%macro-function from-char from-readtable) to-readtable)
    (when dispatch
      (push (cons to-char (%copy-dispatch-table dispatch)) (readtable-dispatch to-readtable)))
    t))

(defun %dispatch-alist (table)
  "Return an alist of (SUB-CHAR . FUNCTION) entries for dispatch TABLE."
  (let ((entries '())
        (ascii (svref table 0))
        (others (svref table 1)))
    (dotimes (code 128)
      (let ((fn (%standard-macro (svref ascii code))))
        (when fn
          (push (cons (code-char code) fn) entries))))
    (when others
      (maphash (lambda (char fn)
                 (let ((resolved (%standard-macro fn)))
                   (when resolved
                     (push (cons char resolved) entries))))
               others))
    (nreverse entries)))

(defun map-readtable (function readtable)
  "Call FUNCTION on every macro character in READTABLE, passing five arguments:
CHAR, MACRO-FUNCTION, NON-TERMINATING-P, DISPATCH-P, and DISPATCH-ALIST.
DISPATCH-ALIST is an alist of (SUB-CHAR . FUNCTION) pairs when DISPATCH-P is
true, or NIL otherwise. Return NIL."
  (unless (readtablep readtable)
    (error 'type-error :datum readtable :expected-type 'readtable))
  (let* ((syntax (readtable-syntax readtable))
         (macros (readtable-macros readtable))
         (others (readtable-others readtable))
         (dispatch (readtable-dispatch readtable)))
    (flet ((visit (char raw-fn syn)
             (let ((fn (%standard-macro raw-fn)))
               (when fn
                 (let ((disp (assoc char dispatch)))
                   (funcall function char fn (eq syn ':non-terminating)
                            (and disp t) (and disp (%dispatch-alist (cdr disp)))))))))
      (dotimes (code 128)
        (let ((raw-fn (svref macros code)))
          (when raw-fn
            (visit (code-char code) raw-fn (svref syntax code)))))
      (when others
        (maphash (lambda (char entry)
                   (when (cdr entry)
                     (visit char (cdr entry) (car entry))))
                 others)))
    nil))

;;;; Reading objects

(defvar *dot* (list 'dot)
  "What %READ returns for a consing dot.")

(defvar *end* (list 'end)
  "What %READ returns when it reads the character that ends a list.")

(defvar *eof* (list 'eof)
  "The end-of-file value that %READ-TOP passes to %READ.")

(defvar *labels* '()
  "The #n= labels of the object being read, as (n placeholder . object).")

(defvar *source-positions* nil
  "While compiling or loading a file, the file position of each list in the current top-level form.")

(defvar *source-stream* nil)

(defvar *form-position* nil
  "While reading from *SOURCE-STREAM*, the starting position of the top-level form.")

(defvar *tracking-top-form* nil)
(defvar *track-next-form* nil)
(defvar *macro-char-position* nil)

(defun %char-start-position (stream char)
  "Return the position of CHAR, which was just read from STREAM."
  #+miser-xc-host
  (declare (ignore char))
  #+miser-xc-host
  (let ((position (file-position stream)))
    (and position (1- position)))
  #-miser-xc-host
  (cond ((miser-internal/streams/fd:file-stream-p stream)
         (miser-internal/streams/fd:fd-char-start-position stream))
        (t (unread-char char stream)
           (prog1 (file-position stream)
             (read-char stream t nil t)))))

(defun %read (stream eof-error-p eof-value recursive-p &optional end-char)
  "Read an object from STREAM. Return *DOT* for a consing dot, and *END* if the
first significant character is END-CHAR."
  (let* ((syntax (readtable-syntax *readtable*))
         (source-p (and (eq stream *source-stream*) (not *read-suppress*)))
         (track (and source-p (or (not recursive-p) *track-next-form*)))
         (*track-next-form* nil))
    (loop
      (let ((char (read-char stream nil nil t)))
        (when (null char)
          (when (or eof-error-p recursive-p)
            (error 'end-of-file :stream stream))
          (return eof-value))
        (when (eql char end-char)
          (return *end*))
        (case (%char-syntax char syntax)
          ((:whitespace))
          ((:terminating :non-terminating)
           (let* ((handler (%macro-function char *readtable*))
                  (position (and source-p
                                 (not (eq handler #'%read-comment))
                                 (%char-start-position stream char))))
             (when track
               (setq *form-position* position))
             (let* ((*tracking-top-form* track)
                    (*macro-char-position* position)
                    (values (multiple-value-list (funcall handler stream char))))
               (when values
                 (return (first values)))
               (when track
                 (setq *form-position* nil))
               ;; The reader macro may have changed the readtable.
               (setq syntax (readtable-syntax *readtable*)))))
          (otherwise
           (when track
             (setq *form-position* (%char-start-position stream char)))
           (return (%read-token stream char))))))))

(defun %read-recursive (stream)
  "Read an object from STREAM inside another object."
  (let ((object (%read stream t nil t)))
    (when (eq object *dot*)
      (%error stream "A dot is allowed only in a list."))
    object))

(defun %input-stream (designator)
  (cond ((eq designator t) *terminal-io*)
        ((null designator) *standard-input*)
        (t designator)))

(defvar *preserve-whitespace* nil
  "True while the outermost call of the reader is READ-PRESERVING-WHITESPACE, so
that the whitespace ending a token is left unread.")

(defvar *token-buffer* nil
  "A buffer that %COLLECT-TOKEN may collect a token into, which each call of the
reader that is not recursive binds, so that the tokens of an object share it.
It is NIL while a token is collected into it, and outside the reader.")

(defun %read-top (stream eof-error-p eof-value recursive-p preserve-whitespace-p)
  "Read an object from STREAM. A call that is not RECURSIVE-P leaves the
whitespace that ends a token unread if PRESERVE-WHITESPACE-P, and a recursive
one as the outermost call does. When *READ-SUPPRESS* is true, the object read
is NIL."
  (let* ((stream (%input-stream stream))
         (object (cond (recursive-p (%read-recursive stream))
                       (t (let ((*labels* '())
                                (*preserve-whitespace* preserve-whitespace-p)
                                (*token-buffer* #+miser-xc-host (make-string 32)
                                                #-miser-xc-host
                                                (miser-internal/kernel/strings:make-builder 64)))
                            (%read stream eof-error-p *eof* nil))))))
    (cond ((eq object *eof*) eof-value)
          (*read-suppress* nil)
          ((eq object *dot*) (%error stream "A dot is allowed only in a list."))
          (t object))))

(defun read (&optional (stream *standard-input*) (eof-error-p t) eof-value recursive-p)
  "Read an object from STREAM."
  (%read-top stream eof-error-p eof-value recursive-p nil))

(defun read-preserving-whitespace (&optional (stream *standard-input*) (eof-error-p t)
                                     eof-value recursive-p)
  "Read an object from STREAM, leaving the whitespace that ends it unread."
  (%read-top stream eof-error-p eof-value recursive-p t))

(defun read-from-string (string &optional (eof-error-p t) eof-value
                         &key (start 0) end preserve-whitespace)
  "Read an object from STRING between START and END. Return it and the index of
the first character not read."
  (let ((index 0)
        (object nil))
    (with-input-from-string (stream string :start start :end end :index index)
      (setf object (%read-top stream eof-error-p eof-value nil preserve-whitespace)))
    (values object index)))

(defun %read-delimited (stream end-char dot-allowed-p)
  "Read objects up to END-CHAR, and return them as a list, which may be dotted
if DOT-ALLOWED-P."
  (let ((objects '()))
    (loop
      (let ((object (%read stream t nil t end-char)))
        (cond ((eq object *end*) (return (nreverse objects)))
              ((eq object *dot*)
               (unless (and dot-allowed-p objects)
                 (%error stream "Misplaced dot."))
               (let ((tail (%read stream t nil t end-char)))
                 (when (or (eq tail *end*) (eq tail *dot*)
                           (not (eq (%read stream t nil t end-char) *end*)))
                   (%error stream "Exactly one object must follow a dot."))
                 (return (nreconc objects tail))))
              (t (push object objects)))))))

(defun read-delimited-list (char &optional (stream *standard-input*) recursive-p)
  "Read objects from STREAM up to CHAR, and return them as a list, or NIL when
*READ-SUPPRESS* is true. A call that is not RECURSIVE-P has its own #n=
labels."
  (let* ((stream (%input-stream stream))
         (list (cond (recursive-p (%read-delimited stream char nil))
                     (t (let ((*labels* '())
                              (*preserve-whitespace* nil)
                              (*token-buffer* #+miser-xc-host (make-string 32)
                                              #-miser-xc-host
                                              (miser-internal/kernel/strings:make-builder 64)))
                          (%read-delimited stream char nil))))))
    (cond (*read-suppress* nil)
          (t list))))

;;;; Tokens

#+miser-xc-host
(defun %grow-string (string)
  "Return a string twice as long as STRING that starts with its characters."
  (replace (make-string (* 2 (length string))) string))

(defun %note-escape (escaped index escape)
  "Return ESCAPED, a bit vector of the escaped characters of a token, or NIL to
make one, with bit INDEX set to ESCAPE, and long enough to hold it."
  (let ((escaped (or escaped (make-array (max 16 (* 2 index)) :element-type 'bit
                                                               :initial-element 0))))
    (when (>= index (length escaped))
      (setq escaped (replace (make-array (* 2 (length escaped)) :element-type 'bit
                                                                 :initial-element 0)
                             escaped)))
    (setf (bit escaped index) escape)
    escaped))

(defun %invert-case (token escaped)
  "Apply the readtable case :INVERT to TOKEN, whose escaped characters ESCAPED
says, a bit vector or NIL: invert the case of its unescaped letters if they
all have the same case."
  (let ((upper nil)
        (lower nil))
    (dotimes (i (length token))
      (let ((char (schar token i)))
        (when (and (or (null escaped) (zerop (bit escaped i))) (both-case-p char))
          (cond ((upper-case-p char) (setq upper t))
                (t (setq lower t))))))
    (unless (and upper lower)
      (dotimes (i (length token))
        (when (or (null escaped) (zerop (bit escaped i)))
          (setf (schar token i) (cond (lower (char-upcase (schar token i)))
                                      (t (char-downcase (schar token i))))))))
    token))

(declaim (inline %invalid-constituent-p #+miser-xc-host %upcase))
(defun %invalid-constituent-p (char)
  "True if CHAR has the invalid constituent trait (section 2.1.4.2 of the
standard): Backspace, Tab, Newline, Linefeed, Page, Return, Space, or Rubout."
  (let ((code (char-code char)))
    (and (or (<= code 32) (= code 127))
         (member code '(8 9 10 12 13 32 127)))))

#+miser-xc-host
(defun %upcase (char)
  "Return CHAR-UPCASE of CHAR, without a call if CHAR is an ASCII character."
  (let ((code (char-code char)))
    (cond ((<= 97 code 122) (code-char (- code 32)))
          ((< code 128) char)
          (t (char-upcase char)))))

#-miser-xc-host
(defun %short-integer (buffer fill base)
  "Return the integer that the first FILL bytes of BUFFER denote in BASE if they
are at most 17 of the digits 0 to 9 after an optional sign, or NIL."
  (let* ((first (miser-internal/kernel/primitives:%byte-ref buffer 0))
         (index (cond ((or (= first 43) (= first 45)) 1)
                      (t 0)))
         (value 0))
    (when (and (< index fill) (<= fill 18))
      (loop
        (let ((weight (- (miser-internal/kernel/primitives:%byte-ref buffer index) 48)))
          (unless (and (<= 0 weight) (< weight 10) (< weight base))
            (return nil))
          (setq value (+ (* value base) weight)
                index (+ index 1))
          (when (= index fill)
            (return (cond ((= first 45) (- value))
                          (t value)))))))))

(defun %collect-token (stream char escape-first-p &optional kind)
  "Collect a token that starts with CHAR, which is escaped if ESCAPE-FIRST-P.
Return the token, with the readtable case applied to its unescaped
characters, a bit vector of its escaped characters or NIL if none is, and
whether any character was escaped. A terminating macro character that ends
the token is left unread, and so is a whitespace character if
*PRESERVE-WHITESPACE*. KIND is :SYMBOL or :ANY for a token to be read as an
object, which :SYMBOL says is no number: the token may then be that symbol or
short integer already."
  (let* ((syntax (readtable-syntax *readtable*))
         (mode (readtable-mode *readtable*))
         (reused *token-buffer*)
         #+miser-xc-host (buffer (or reused (make-string 16)))
         #+miser-xc-host (size (length buffer))
         #-miser-xc-host (builder (or reused (miser-internal/kernel/strings:make-builder 32)))
         #-miser-xc-host (buffer (car builder))
         #-miser-xc-host (size (miser-internal/kernel/primitives:%header-info buffer))
         #-miser-xc-host (fill 0)
         (length 0)
         (escaped nil)
         (any-escape-p escape-first-p)
         (multiple-p nil)
         (first-escaped-p escape-first-p)
         (colon 0)
         (colons 0))
    (declare (ignorable colon colons))
    ;; The buffer is not to be used again until this token is collected.
    (setq *token-buffer* nil)
    (loop
      ;; ESCAPE says how to add CHAR to the token: 1 escaped, 0 unescaped, or
      ;; NIL not at all.
      (let ((escape nil))
        (cond (first-escaped-p
               (setq escape 1
                     first-escaped-p nil))
              ((null char)
               ;; The file ends in the middle of an object, which is an error
               ;; whatever EOF-ERROR-P says.
               (when multiple-p
                 (error 'end-of-file :stream stream))
               (return))
              (t (let ((type (%char-syntax char syntax)))
                   (cond ((eq type ':single-escape)
                          (setq char (or (read-char stream nil nil t)
                                         (error 'end-of-file :stream stream))
                                escape 1
                                any-escape-p t))
                         ((eq type ':multiple-escape)
                          (setq multiple-p (not multiple-p)
                                any-escape-p t))
                         (multiple-p (setq escape 1))
                         ((eq type ':terminating)
                          (unread-char char stream)
                          (return))
                         ((eq type ':whitespace)
                          (when *preserve-whitespace*
                            (unread-char char stream))
                          (return))
                         ((and (%invalid-constituent-p char) (not *read-suppress*))
                          (%error stream "The character ~S cannot be a constituent of a token."
                                  char))
                         (t (setq escape 0))))))
        (when escape
          #+miser-xc-host
          (progn
            (when (= length size)
              (setq buffer (%grow-string buffer)
                    size (* 2 size)))
            (setf (schar buffer length) (cond ((= escape 1) char)
                                              ((eq mode ':upcase) (%upcase char))
                                              ((eq mode ':downcase) (char-downcase char))
                                              (t char))))
          #-miser-xc-host
          (let ((code (char-code char)))
            (when (= code 58)
              ;; COLONS is 3 if the markers of a token are not one or two in a row.
              (setq colons (cond ((= colons 0) (setq colon fill) 1)
                                 ((and (= colons 1) (= fill (+ colon 1))) 2)
                                 (t 3))))
            (cond ((and (< code #x80) (< fill size))
                   (miser-internal/kernel/primitives:%byte-set
                    buffer fill
                    (cond ((= escape 1) code)
                          ((and (eq mode ':upcase) (<= 97 code 122)) (- code 32))
                          ((and (eq mode ':downcase) (<= 65 code 90)) (+ code 32))
                          (t code)))
                   (setq fill (+ fill 1)))
                  (t (rplacd builder fill)
                     (miser-internal/kernel/strings:builder-add-char
                      builder
                      (cond ((= escape 1) char)
                            ((eq mode ':upcase) (char-upcase char))
                            ((eq mode ':downcase) (char-downcase char))
                            (t char)))
                     (setq buffer (car builder)
                           fill (cdr builder)
                           size (miser-internal/kernel/primitives:%header-info buffer)))))
          (when (or escaped (= escape 1))
            (setq escaped (%note-escape escaped length escape)))
          (setq length (+ length 1))))
      (setq char (read-char stream nil nil t)))
    (multiple-value-bind (symbol found)
        #+miser-xc-host (values kind nil)
      #-miser-xc-host
      (let* ((plain-p (and kind (not any-escape-p) (not *read-suppress*)))
             (integer (and plain-p (eq kind ':any) (= colons 0)
                           (%short-integer buffer fill *read-base*))))
        (cond (integer (values integer t))
              ;; No number ends with a sign.
              ((and plain-p (<= colons 2) (not (eq mode ':invert))
                    (or (eq kind ':symbol)
                        (member (miser-internal/kernel/primitives:%byte-ref buffer (- fill 1))
                                '(43 45))))
               (miser-internal/kernel/packages:find-token-symbol buffer fill colon colons))
              (t (values nil nil))))
      (let ((token (cond (found symbol)
                         (*read-suppress* nil)
                         (t (let ((raw #+miser-xc-host (subseq buffer 0 length)
                                       #-miser-xc-host
                                       (miser-internal/kernel/primitives:%primitive
                                        'string-from-bytes buffer 0 fill)))
                              (cond ((eq mode ':invert) (%invert-case raw escaped))
                                    (t raw)))))))
        (when reused
          (setq *token-buffer* #+miser-xc-host buffer #-miser-xc-host builder))
        (values token escaped any-escape-p)))))

(defun %symbol-start-p (char)
  "True if a token that starts with CHAR, unless it is escaped, can be neither a
number nor a token of dots."
  (let ((code (char-code char)))
    (and (<= *read-base* 10)
         (not (<= 48 code 57))
         (not (member code '(43 45 46)))
         (< code 128))))

(defun %read-token (stream char)
  (multiple-value-bind (token escaped any-escape-p)
      (%collect-token stream char nil (cond ((%symbol-start-p char) ':symbol)
                                            (t ':any)))
    (cond ((or (symbolp token) (numberp token)) token)       ; as it is, or NIL for *READ-SUPPRESS*
          ((and (not any-escape-p) (%parse-number stream token *read-base*)))
          ((and (not any-escape-p)
                (char= (char token 0) #\.)
                (every (lambda (char) (char= char #\.)) token))
           (when (> (length token) 1)
             (%error stream "A token of dots: ~A" token))
           *dot*)
          (t (%token-symbol stream token escaped)))))

(defun %package-markers (token escaped)
  "Return the positions of the package markers in TOKEN, a simple string that
%COLLECT-TOKEN returned, the colons that are not escaped according to
ESCAPED, a bit vector or NIL."
  (let ((markers '()))
    (dotimes (i (length token) (nreverse markers))
      (when (and (char= (schar token i) #\:) (or (null escaped) (zerop (bit escaped i))))
        (push i markers)))))

(defun %find-package-or-lose (stream name)
  (or (find-package name)
      (%error stream "There is no package named ~A." name)))

(defun %external-symbol (stream name package)
  (multiple-value-bind (symbol status) (find-symbol name package)
    (cond ((eq status ':external) symbol)
          ((eq package (find-package '#:keyword)) (intern name package))
          (t (%error stream "The symbol ~A is not external in ~A." name
                     (package-name package))))))

(defun %token-symbol (stream token escaped)
  "Return the symbol that TOKEN, with the escaped characters ESCAPED, names."
  (let ((markers (%package-markers token escaped)))
    (cond ((null markers) (values (intern token *package*)))
          ((and (= (length markers) 1) (zerop (first markers)))
           (values (intern (subseq token 1) (find-package '#:keyword))))
          ((= (length markers) 1)
           (%external-symbol stream (subseq token (1+ (first markers)))
                             (%find-package-or-lose stream (subseq token 0 (first markers)))))
          ((and (= (length markers) 2) (= (second markers) (1+ (first markers))))
           (values (intern (subseq token (1+ (second markers)))
                           (cond ((zerop (first markers)) (find-package '#:keyword))
                                 (t (%find-package-or-lose
                                     stream (subseq token 0 (first markers))))))))
          (t (%error stream "Too many package markers in ~A." token)))))

;;;; Numbers

(declaim (inline %digit))
(defun %digit (char base)
  "Return the weight of CHAR as a digit in BASE, or NIL, as DIGIT-CHAR-P does,
without a call for an ASCII character."
  (let ((code (char-code char)))
    (cond ((>= code 128) (digit-char-p char base))
          (t (let ((weight (cond ((<= 48 code 57) (- code 48))
                                 ((<= 65 code 90) (- code 55))
                                 ((<= 97 code 122) (- code 87))
                                 (t base))))
               (and (< weight base) weight))))))

(defun %digits-end (token start base)
  "Return the index of the first character of TOKEN, a simple string, at or after
START that is not a digit in BASE."
  #-miser-xc-host
  (miser-internal/kernel/strings:digits-end token start (length token) base)
  #+miser-xc-host
  (let ((length (length token)))
    (do ((index start (+ index 1)))
        ((or (>= index length) (not (%digit (schar token index) base))) index))))

(defun %digits-value (token start end base)
  "Return the integer that the digits in BASE of TOKEN, a simple string, from
START to END denote."
  #-miser-xc-host
  (miser-internal/kernel/strings:digits-value token start end base)
  #+miser-xc-host
  (let ((value 0))
    (do ((index start (+ index 1)))
        ((>= index end) value)
      (setq value (+ (* value base) (%digit (schar token index) base))))))

(defun %parse-rational (stream token base)
  "Return the integer or ratio that TOKEN, a simple string, denotes in BASE, or
NIL. A ratio with a zero denominator is a reader error on STREAM."
  (let* ((length (length token))
         (negative (and (> length 0) (char= (schar token 0) #\-)))
         (start (cond ((and (> length 0) (or negative (char= (schar token 0) #\+))) 1)
                      (t 0)))
         (end (%digits-end token start base))
         (value (cond ((= start length) nil)
                      ((and (> length (1+ start))
                            (char= (schar token (1- length)) #\.)
                            (= (%digits-end token start 10) (1- length)))
                       (%digits-value token start (1- length) 10))
                      ((= end start) nil)
                      ((= end length) (%digits-value token start end base))
                      ((and (char= (schar token end) #\/)
                            (< (1+ end) length)
                            (= (%digits-end token (1+ end) base) length))
                       (let ((denominator (%digits-value token (1+ end) length base)))
                         (when (zerop denominator)
                           (%error stream "The ratio ~A has a zero denominator." token))
                         (/ (%digits-value token start end base) denominator)))
                      (t nil))))
    (cond ((and value negative) (- value))
          (t value))))

(defun %float-prototype (marker)
  "Return a float of the format that the exponent MARKER, or its absence, names."
  (case marker
    ((nil #\E) (case *read-default-float-format*
                 ((short-float single-float) 1f0)
                 (otherwise 1d0)))
    ((#\S #\F) 1f0)
    (otherwise 1d0)))

(defvar *powers-of-ten*
  (coerce (loop for i below 16 collect (expt 10 i)) 'simple-vector)
  "The powers of ten below 10^16, which never change.")

(defun %parse-float (token)
  "Return the float that TOKEN, a simple string, denotes in decimal, or NIL."
  (let ((length (length token))
        (index 0)
        (negative nil)
        (mantissa 0)
        (digits 0)
        (fraction-digits 0)
        (marker nil)
        (exponent 0))
    (flet ((digits ()
             ;; Skip digits, and return their value and their number.
             (let* ((start index)
                    (end (cond ((< start length) (%digits-end token start 10))
                               (t start))))
               (setf index end)
               (values (if (= start end) 0 (%digits-value token start end 10)) (- end start))))
           (sign ()
             (cond ((and (< index length) (find (char token index) "+-"))
                    (prog1 (char= (char token index) #\-)
                      (incf index)))
                   (t nil))))
      (setf negative (sign))
      (multiple-value-setq (mantissa digits) (digits))
      (when (and (< index length) (char= (char token index) #\.))
        (incf index)
        (multiple-value-bind (fraction count) (digits)
          (setf fraction-digits count
                mantissa (+ (cond ((zerop mantissa) 0)
                                  ((< count 16) (* mantissa (svref *powers-of-ten* count)))
                                  (t (* mantissa (expt 10 count))))
                            fraction))))
      (when (and (< index length) (find (char-upcase (char token index)) "ESFDL"))
        (setf marker (char-upcase (char token index)))
        (incf index)
        (let ((exponent-negative (sign)))
          (multiple-value-bind (value count) (digits)
            (when (zerop count)
              (return-from %parse-float nil))
            (setf exponent (if exponent-negative (- value) value)))))
      (when (or (< index length)
                (zerop (+ digits fraction-digits))
                (and (null marker) (zerop fraction-digits)))
        (return-from %parse-float nil))
      (let ((float (%decimal-float mantissa (- exponent fraction-digits) marker token)))
        (cond (negative (- float))
              (t float))))))

(defun %decimal-float (mantissa scale marker token)
  "Return the float of the format that the exponent MARKER names nearest to
MANTISSA times ten to the SCALE, which TOKEN denotes. A value too large for
any format signals FLOATING-POINT-OVERFLOW, and one too small is zero, both
found from its magnitude without computing a huge power of ten."
  (let ((prototype (%float-prototype marker)))
    (cond ((zerop mantissa) (float 0 prototype))
          #-miser-xc-host
          ((miser-internal/kernel/primitives:%primitive 'decimal-float mantissa scale
                                                        (typep prototype 'single-float)))
          (t (let ((magnitude (+ scale (floor (* (integer-length mantissa) 30103) 100000))))
               ;; MAGNITUDE is within one of the decimal exponent of the value.
               (cond ((> magnitude 400)
                      (error 'floating-point-overflow :operation 'read :operands (list token)))
                     ((< magnitude -400) (float 0 prototype))
                     (t (let ((value (* mantissa (expt 10 scale))))
                          #+miser-xc-host (%rational-float value prototype token)
                          #-miser-xc-host (float value prototype)))))))))

#+miser-xc-host
(defun %rational-float (rational prototype token)
  "Return the float of the format of PROTOTYPE nearest to the positive RATIONAL,
which TOKEN denotes, with ties to even, or signal FLOATING-POINT-OVERFLOW if
it is too large. The cross-compiler computes it exactly, since the FLOAT of
some hosts is not exact for subnormals, and code it compiles must not depend
on the host."
  (multiple-value-bind (precision least-exponent greatest-exponent)
      (cond ((typep prototype 'double-float) (values 53 -1074 971))
            (t (values 24 -149 104)))
    ;; The value is SIGNIFICAND times two to the EXPONENT, with SIGNIFICAND
    ;; below two to the PRECISION.
    (let ((exponent (- (integer-length (numerator rational)) (integer-length (denominator rational))
                       precision)))
      (when (>= (/ rational (expt 2 exponent)) (expt 2 precision))
        (incf exponent))
      (setq exponent (max exponent least-exponent))
      (let ((significand (round (/ rational (expt 2 exponent)))))
        (when (= significand (expt 2 precision))
          (setq significand (expt 2 (1- precision))
                exponent (1+ exponent)))
        (when (> exponent greatest-exponent)
          (error 'floating-point-overflow :operation 'read :operands (list token)))
        (scale-float (float significand prototype) exponent)))))

(defun %parse-number (stream token base)
  "Return the number that TOKEN, read from STREAM, denotes, or NIL. A number
starts with a sign, a decimal point, or a digit."
  (let ((first (char token 0)))
    (and (or (digit-char-p first (cond ((> base 10) base) (t 10)))
             (case first
               ((#\+ #\- #\.) t)
               (otherwise nil)))
         (or (%parse-rational stream token base)
             (%parse-float token)))))

;;;; Standard reader macros

(defun %read-list (stream char)
  (declare (ignore char))
  (let* ((position (and (eq stream *source-stream*)
                        (not *read-suppress*)
                        *macro-char-position*))
         (form (%read-delimited stream #\) t)))
    (when (and position *source-positions* (consp form))
      (setf (gethash form *source-positions*) position))
    form))

(defun %read-right-parenthesis (stream char)
  (declare (ignore char))
  (%error stream "Unmatched close parenthesis."))

(defun %read-quote (stream char)
  (declare (ignore char))
  (list 'quote (%read-recursive stream)))

(defun %read-comment (stream char)
  (declare (ignore char))
  (do ((next (read-char stream nil nil t) (read-char stream nil nil t)))
      ((or (null next) (char= next #\Newline))))
  (values))

(defun %read-string (stream char)
  #+miser-xc-host
  (let ((syntax (readtable-syntax *readtable*))
        (buffer (make-string 32))
        (size 32)
        (length 0))
    (loop
      (let ((next (read-char stream t nil t)))
        (cond ((char= next char) (return (subseq buffer 0 length)))
              ((eq (%char-syntax next syntax) ':single-escape)
               (setq next (read-char stream t nil t))))
        (when (= length size)
          (setq buffer (%grow-string buffer)
                size (* 2 size)))
        (setf (schar buffer length) next)
        (setq length (+ length 1)))))
  #-miser-xc-host
  (let ((syntax (readtable-syntax *readtable*))
        (builder (and (not *read-suppress*)
                      (miser-internal/kernel/strings:make-builder 32))))
    (loop
      (let ((next (read-char stream t nil t)))
        (cond ((char= next char)
               (return (and builder (miser-internal/kernel/strings:builder-string builder))))
              ((eq (%char-syntax next syntax) ':single-escape)
               (setq next (read-char stream t nil t))))
        (when builder
          (miser-internal/kernel/strings:builder-add-char builder next))))))

;;;; Backquote

(defvar *backquote-depth* 0
  "The number of backquotes around the object being read, less its commas.")

(defun %comma-p (object)
  "True if OBJECT is a comma, as the comma reader macro returns it."
  (and (consp object)
       (member (first object) '(%comma %comma-at %comma-dot))
       (consp (rest object))
       (null (cddr object))))

(defun %splice-p (object)
  (and (%comma-p object) (not (eq (first object) '%comma))))

(defun %contains-comma-p (object)
  (cond ((%comma-p object) t)
        ((consp object) (or (%contains-comma-p (car object)) (%contains-comma-p (cdr object))))
        ((simple-vector-p object) (some '%contains-comma-p object))
        (t nil)))

(defun %quote (object)
  (cond ((or (numberp object) (characterp object) (stringp object) (keywordp object)
             (eq object t) (eq object nil))
         object)
        (t (list 'quote object))))

(defun %backquote (template)
  "Return a form that builds TEMPLATE, the object read after a backquote."
  (cond ((%splice-p template) (error ",@ or ,. right after a backquote: ~S" template))
        ((%comma-p template) (second template))
        ((not (%contains-comma-p template)) (%quote template))
        ((consp template) (%backquote-list template))
        ((simple-vector-p template)
         (list 'apply '(function vector) (%backquote-list (map 'list 'identity template))))
        (t (%quote template))))

(defun %backquote-list (list)
  "Return a form that builds LIST, a list template that contains commas."
  (let ((arguments '())
        (items '()))
    (flet ((flush ()
             (when items
               (push (cons 'list (reverse items)) arguments)
               (setf items '()))))
      (loop
        (cond ((null list) (flush) (return))
              ((%splice-p list) (error "~S after a dot." list))
              ((or (atom list) (%comma-p list))
               (cond (items
                      (push (list* 'list* (reverse (cons (%backquote list) items))) arguments)
                      (setf items '()))
                     (t (push (%backquote list) arguments)))
               (return))
              ((%splice-p (first list))
               (flush)
               (push (second (first list)) arguments))
              (t (push (%backquote (first list)) items)))
        (setf list (rest list))))
    (setf arguments (nreverse arguments))
    (cond ((null arguments) nil)
          ((null (rest arguments)) (first arguments))
          (t (cons 'append arguments)))))

(defun %read-backquote (stream char)
  (declare (ignore char))
  (let ((template (let ((*backquote-depth* (1+ *backquote-depth*)))
                    (%read-recursive stream))))
    (cond (*read-suppress* nil)
          (t (%backquote template)))))

(defun %read-comma (stream char)
  (declare (ignore char))
  (when (and (<= *backquote-depth* 0) (not *read-suppress*))
    (%error stream "A comma outside a backquote."))
  (let ((kind (case (peek-char nil stream t nil t)
                ((#\@) (read-char stream) '%comma-at)
                ((#\.) (read-char stream) '%comma-dot)
                (otherwise '%comma))))
    (list kind (let ((*backquote-depth* (1- *backquote-depth*)))
                 (%read-recursive stream)))))

;;;; Dispatching macros

(defun %read-dispatch (stream char)
  (let ((argument nil)
        (sub-char (read-char stream t nil t)))
    (do ()
        ((not (digit-char-p sub-char)))
      (setf argument (+ (* (or argument 0) 10) (digit-char-p sub-char))
            sub-char (read-char stream t nil t)))
    (let ((function (%dispatch-function (%dispatch-table char *readtable*) sub-char)))
      (unless function
        (%error stream "No dispatch function for ~A~A." char sub-char))
      (funcall function stream sub-char argument))))

(defun %read-character (stream char argument)
  (declare (ignore char argument))
  (let ((token (%collect-token stream (read-char stream t nil t) t)))
    (cond (*read-suppress* nil)
          ((= (length token) 1) (char token 0))
          (t (let ((code (name-code token)))
               (unless code
                 (%error stream "Unknown character name: ~A." token))
               (code-char code))))))

(defun %read-function (stream char argument)
  (declare (ignore char argument))
  (list 'function (%read-recursive stream)))

(defun %read-vector (stream char size)
  (declare (ignore char))
  (let ((items (%read-delimited stream #\) nil)))
    (cond (*read-suppress* nil)
          ((null size) (make-array (length items) :initial-contents items))
          ((> (length items) size) (%error stream "Too many elements in #~A(." size))
          ((and (null items) (plusp size)) (%error stream "No elements in #~A(." size))
          (t (let ((vector (make-array size :initial-element (car (last items)))))
               (replace vector items)
               vector)))))

(defun %read-uninterned (stream char argument)
  (declare (ignore char argument))
  (multiple-value-bind (token escaped) (%collect-token stream (read-char stream t nil t) nil)
    (cond (*read-suppress* nil)
          ((%package-markers token escaped) (%error stream "A package marker in #:~A." token))
          (t (make-symbol token)))))

(defun %read-eval (stream char argument)
  (declare (ignore char argument))
  (let ((form (%read-recursive stream)))
    (cond (*read-suppress* nil)
          ((not *read-eval*) (%error stream "#. is disabled by *read-eval*."))
          (t (eval form)))))

(defun %read-radix (stream char base)
  (declare (ignore char))
  (unless (or *read-suppress* (and base (<= 2 base 36)))
    (%error stream "Bad radix in #R: ~A." base))
  (let ((token (%collect-token stream (read-char stream t nil t) nil)))
    (cond (*read-suppress* nil)
          (t (or (%parse-rational stream token base)
                 (%error stream "~A is not a rational in base ~D." token base))))))

(defun %read-binary (stream char argument)
  (declare (ignore argument))
  (%read-radix stream char 2))

(defun %read-octal (stream char argument)
  (declare (ignore argument))
  (%read-radix stream char 8))

(defun %read-hexadecimal (stream char argument)
  (declare (ignore argument))
  (%read-radix stream char 16))

(defun %read-complex (stream char argument)
  (declare (ignore char argument))
  (let ((parts (%read-recursive stream)))
    (cond (*read-suppress* nil)
          (t (complex (first parts) (second parts))))))

(defun %read-bit-vector (stream char length)
  (declare (ignore char))
  (let* ((next (peek-char nil stream nil nil t))
         (bits (cond ((or (null next) (member (%syntax next) '(:whitespace :terminating))) "")
                     (t (multiple-value-bind (token escaped any-escape-p)
                            (%collect-token stream (read-char stream t nil t) nil)
                          (declare (ignore escaped))
                          (when (and any-escape-p (not *read-suppress*))
                            (%error stream "An escape character in #*~A." token))
                          token)))))
    (cond (*read-suppress* nil)
          ((notevery (lambda (char) (or (char= char #\0) (char= char #\1))) bits)
           (%error stream "#*~A is not a bit vector." bits))
          ((and length (> (length bits) length))
           (%error stream "More than ~D bits in #~D*~A." length length bits))
          ((and length (plusp length) (zerop (length bits)))
           (%error stream "No bits in #~D*." length))
          (t (let ((vector (make-array (or length (length bits))
                                       :element-type 'bit
                                       :initial-element (cond ((zerop (length bits)) 0)
                                                              (t (digit-char-p (char bits (1- (length bits)))))))))
               (dotimes (index (length bits) vector)
                 (setf (sbit vector index) (digit-char-p (char bits index)))))))))

(defun %array-dimensions (stream rank contents)
  "Return the dimensions of the array of RANK whose contents are CONTENTS, nested
sequences."
  (let ((dimensions '()))
    (dotimes (axis rank (nreverse dimensions))
      (unless (or (listp contents) (vectorp contents))
        (%error stream "~S is not a sequence of the contents of #~DA." contents rank))
      (push (length contents) dimensions)
      (setf contents (cond ((zerop (length contents)) '())
                           (t (elt contents 0)))))))

(defun %read-array (stream char rank)
  (declare (ignore char))
  (let ((contents (%read-recursive stream)))
    (cond (*read-suppress* nil)
          ((null rank) (%error stream "#A needs a rank, as in #2A."))
          (t (make-array (%array-dimensions stream rank contents) :initial-contents contents)))))

(defun %read-pathname (stream char argument)
  (declare (ignore char argument))
  (let ((namestring (%read-recursive stream)))
    (cond (*read-suppress* nil)
          ((stringp namestring) (values (parse-namestring namestring)))
          (t (%error stream "#P needs a string, not ~S." namestring)))))

(defun %structure-arguments (stream slots)
  "Return the constructor arguments for SLOTS, the slot names and values of a #S
form: the names, which are string designators, as keywords, each followed
by its value."
  (let ((arguments '()))
    (do ((tail slots (cddr tail)))
        ((null tail) (nreverse arguments))
      (unless (and (consp tail)
                   (typep (first tail) '(or symbol string character))
                   (consp (rest tail)))
        (%error stream "Bad slot names and values in #S: ~S." slots))
      (push (intern (string (first tail)) '#:keyword) arguments)
      (push (second tail) arguments))))

(defun %read-structure (stream char argument)
  (declare (ignore char argument))
  (let ((contents (%read-recursive stream)))
    (cond (*read-suppress* nil)
          (t (unless (and (consp contents) (symbolp (first contents)))
               (%error stream "#S needs a structure name and slots, not ~S." contents))
             (let ((constructor (structure-constructor (first contents))))
               (unless constructor
                 (%error stream "~S is not a structure type with a keyword constructor."
                         (first contents)))
               (apply constructor (%structure-arguments stream (rest contents))))))))

(defun %feature-true-p (stream expression)
  (cond ((symbolp expression) (and (member expression *features*) t))
        ((not (consp expression)) (%error stream "Bad feature expression: ~S." expression))
        (t (case (first expression)
             ((:and) (every (lambda (x) (%feature-true-p stream x)) (rest expression)))
             ((:or) (some (lambda (x) (%feature-true-p stream x)) (rest expression)))
             ((:not) (not (%feature-true-p stream (second expression))))
             (otherwise (%error stream "Bad feature expression: ~S." expression))))))

(defun %read-feature (stream char argument)
  "Read #+ or #-: a feature expression, in the KEYWORD package, then the form
after it, which is skipped as whitespace if the expression fails for #+ or
succeeds for #-. In text that is being skipped, the expression is read as
NIL, without being interpreted, and fails (CLHS 2.4.8.17): there #+ skips its
form as well, leaving no object, and #- reads its form as one object."
  (declare (ignore argument))
  (let ((success (let ((expression (let ((*package* (find-package '#:keyword)))
                                     (%read-recursive stream))))
                   (and (not *read-suppress*) (%feature-true-p stream expression)))))
    (cond ((eq success (char= char #\+))
           (let ((*track-next-form* *tracking-top-form*))
             (when *tracking-top-form*
               (setq *form-position* nil))
             (%read-recursive stream)))
          (t (let ((*read-suppress* t))
               (%read-recursive stream))
             (values)))))

(defun %read-block-comment (stream char argument)
  (declare (ignore char argument))
  (let ((depth 1)
        (previous nil))
    (loop
      (let ((next (read-char stream t nil t)))
        (cond ((and (eql previous #\|) (char= next #\#))
               (setf next nil)
               (decf depth)
               (when (zerop depth)
                 (return)))
              ((and (eql previous #\#) (char= next #\|))
               (setf next nil)
               (incf depth)))
        (setf previous next))))
  (values))

(defun %patch-labels (object placeholder value seen)
  "Replace PLACEHOLDER by VALUE in the conses, arrays, and structures of
OBJECT."
  (cond ((gethash object seen) nil)
        ((consp object)
         (setf (gethash object seen) t)
         (cond ((eq (car object) placeholder) (setf (car object) value))
               (t (%patch-labels (car object) placeholder value seen)))
         (cond ((eq (cdr object) placeholder) (setf (cdr object) value))
               (t (%patch-labels (cdr object) placeholder value seen))))
        ((and (arrayp object) (eq (array-element-type object) 't))
         (setf (gethash object seen) t)
         (dotimes (i (array-total-size object))
           (cond ((eq (row-major-aref object i) placeholder) (setf (row-major-aref object i) value))
                 (t (%patch-labels (row-major-aref object i) placeholder value seen)))))
        #+miser
        ((miser-internal/kernel/primitives:%typep object ':structure)
         (setf (gethash object seen) t)
         ;; The slots of a structure instance are its words from the third.
         (dotimes (i (miser-internal/kernel/defstruct:layout-length
                      (miser-internal/kernel/defstruct:layout-of object)))
           (let ((slot (miser-internal/kernel/primitives:%object-ref-x object (+ i 2))))
             (cond ((eq slot placeholder)
                    (miser-internal/kernel/primitives:%object-set-x object (+ i 2) value))
                   (t (%patch-labels slot placeholder value seen))))))))

(defun %read-label (stream char label)
  "Read #n=, which *READ-SUPPRESS* makes whitespace."
  (declare (ignore char))
  (cond (*read-suppress* (values))
        ((null label) (%error stream "#= needs a label number."))
        ((assoc label *labels*) (%error stream "Label #~D= is defined twice." label))
        (t (let ((entry (list label (list 'placeholder))))
             (push entry *labels*)
             (let ((object (%read-recursive stream)))
               (when (eq object (second entry))
                 (%error stream "#~D= refers only to itself." label))
               (%patch-labels object (second entry) object (make-hash-table :test 'eq))
               (setf (cddr entry) (list object))
               object)))))

(defun %read-reference (stream char label)
  (declare (ignore char))
  (let ((entry (assoc label *labels*)))
    (cond (*read-suppress* nil)
          ((null entry) (%error stream "Undefined label #~A#." label))
          ((cddr entry) (third entry))
          (t (second entry)))))

(defun %make-standard-readtable ()
  (let ((readtable (%make-readtable)))
    (flet ((index (function)
             (position function *standard-macros*)))
      (dolist (char '(#\Tab #\Newline #\Linefeed #\Page #\Return #\Space))
        (%set-syntax char ':whitespace nil readtable))
      (%set-syntax #\\ ':single-escape nil readtable)
      (%set-syntax #\| ':multiple-escape nil readtable)
      (dolist (entry '((#\( %read-list) (#\) %read-right-parenthesis) (#\' %read-quote)
                       (#\; %read-comment) (#\" %read-string) (#\` %read-backquote)
                       (#\, %read-comma)))
        (set-macro-character (first entry) (index (second entry)) nil readtable))
      (make-dispatch-macro-character #\# t readtable)
      (%set-syntax #\# ':non-terminating (index '%read-dispatch) readtable)
      (dolist (entry '((#\\ %read-character) (#\' %read-function) (#\( %read-vector)
                       (#\: %read-uninterned) (#\. %read-eval) (#\R %read-radix)
                       (#\C %read-complex) (#\+ %read-feature) (#\- %read-feature)
                       (#\| %read-block-comment) (#\= %read-label) (#\# %read-reference)
                       (#\* %read-bit-vector) (#\A %read-array) (#\P %read-pathname)
                       (#\S %read-structure) (#\B %read-binary) (#\O %read-octal)
                       (#\X %read-hexadecimal)))
        (set-dispatch-macro-character #\# (first entry) (index (second entry)) readtable)))
    readtable))

(setf *standard-readtable* (%make-standard-readtable))

(unless *readtable*
  (setf *readtable* (copy-readtable *standard-readtable*)))
