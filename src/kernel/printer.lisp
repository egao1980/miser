(defpackage #:miser-internal/kernel/printer
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/kernel/widetags)
  (:import-from #:miser-internal/conditions/frames #:%function-name)
  (:import-from #:miser-internal/kernel/defstruct
                #:layout-of #:layout-name #:layout-slots #:layout-print-function
                #:layout-print-object #:slot-description-name #:slot-description-index)
  (:import-from #:miser-internal/kernel/strings #:decode-char #:ensure-simple-string #:non-simple-string-p)
  (:import-from #:miser-ext #:package-local-nicknames)
  (:import-from #:miser-internal/format/digits #:float-text #:unsigned-digits)
  (:export
   #:output-object
   #:output-ugly-object
   #:output-structure-default
   #:*structure-printer-function*
   #:*pretty-printer-function*
   #:*standard-pprint-dispatch*
   #:call-with-circle-detection
   #:circle-check
   #:circle-tail-p
   #:plain-text
   #:readable-text)
  (:documentation
   "The Lisp printer (section 22.1 of the standard): the printer control
variables, WRITE and the functions built on it, PRINT-UNREADABLE-OBJECT, and
WITH-STANDARD-IO-SYNTAX. The pretty printer in pprint/ prints objects when
*PRINT-PRETTY* is true, through *PRETTY-PRINTER-FUNCTION*."))

(in-package #:miser-internal/kernel/printer)

(declaim (special *readtable*))

(defvar *print-escape* t "True to print objects so that READ can read them back.")
(defvar *print-readably* nil "True to signal an error for objects that cannot be read back.")
(defvar *print-base* 10 "The radix in which rationals are printed.")
(defvar *print-radix* nil "True to print a radix specifier with rationals.")
(defvar *print-case* ':upcase "The case in which uppercase characters of symbol names are printed.")
(defvar *print-level* nil "The depth of nested objects that is printed, or NIL.")
(defvar *print-length* nil "The number of elements of an object that is printed, or NIL.")
(defvar *print-circle* nil "True to print shared and circular structure with #n= and #n#.")
(defvar *print-pretty* nil "True to use the pretty printer.")
(defvar *print-array* t "True to print the elements of arrays.")
(defvar *print-gensym* t "True to print #: before uninterned symbols.")
(defvar *print-lines* nil "The number of lines the pretty printer prints, or NIL.")
(defvar *print-miser-width* nil "The width below which the pretty printer saves space, or NIL.")
(defvar *print-right-margin* nil "The right margin of the pretty printer, or NIL.")
(defvar *print-pprint-dispatch* nil "The pretty printer's dispatch table.")

(defvar *standard-pprint-dispatch* nil
  "The standard dispatch table of the pretty printer, which pprint/ sets, and
WITH-STANDARD-IO-SYNTAX binds *PRINT-PPRINT-DISPATCH* to.")

(defvar *depth* 0
  "The depth of the object being printed within the outermost one.")

(defvar *circle-table* nil
  "While an object is printed with *PRINT-CIRCLE*, an EQ hash table of the
objects in it that may be shared. Printing takes two passes. The scan pass
prints to a stream that discards its output, and maps an object to T when
it first prints it and to :SHARED when it meets it again. The print pass
maps a shared object to its label when it prints #n= for it.")

(defvar *circle-scan* nil
  "True during the scan pass of printing with *PRINT-CIRCLE*.")

(defvar *circle-labels* 0
  "The number of #n= labels that the print pass has printed.")

(defvar *pretty-printer-function* nil
  "A function of an object and a stream that pretty-prints the object, which
OUTPUT-OBJECT calls when *PRINT-PRETTY* is true, or NIL. It prints objects
that it does not handle itself with *PRINT-PRETTY* false.")

(defun %stream (designator)
  (cond ((null designator) *standard-output*)
        ((eq designator t) *terminal-io*)
        (t designator)))

;;;; Objects

(defun output-object (object stream)
  "Print OBJECT on STREAM according to the printer variables."
  (cond ((and *print-readably*
              (or (not *print-escape*) (not *print-array*) (not *print-gensym*)
                  *print-length* *print-level* *print-lines*))
         ;; Printing readably escapes everything and truncates nothing.
         (let ((*print-escape* t)
               (*print-array* t)
               (*print-gensym* t)
               (*print-length* nil)
               (*print-level* nil)
               (*print-lines* nil))
           (output-object object stream)))
        ((or (not *print-circle*) (%unlabeled-p object))
         (%output-checked-object object stream))
        ((null *circle-table*)
         (call-with-circle-detection (lambda (stream) (output-object object stream)) stream))
        ((%circle-check object stream)
         (%output-checked-object object stream)))
  object)

(defun %output-checked-object (object stream)
  "Print OBJECT, which needs no check for *PRINT-CIRCLE* or has had it."
  (cond ((and *print-pretty* *pretty-printer-function*)
         (funcall *pretty-printer-function* object stream))
        (t (output-ugly-object object stream))))

(defun output-ugly-object (object stream)
  "Print OBJECT on STREAM without the pretty printer, and without checking it
for *PRINT-CIRCLE*, as OUTPUT-OBJECT does once it has checked it. The
objects in OBJECT are printed as *PRINT-PRETTY* says."
  (cond ((consp object) (%output-list object stream))
        ((symbolp object) (%output-symbol object stream))
        ((integerp object) (%output-integer object stream))
        ((rationalp object) (%output-ratio object stream))
        ((floatp object) (%output-float object stream))
        ((complexp object) (%output-complex object stream))
        ((characterp object) (%output-character object stream))
        ((simple-string-p object) (%output-string object stream))
        ((non-simple-string-p object) (%output-string (ensure-simple-string object) stream))
        ((bit-vector-p object) (%output-bit-vector object stream))
        ((arrayp object) (%output-array object stream))
        ((%typep object ':structure) (%output-structure object stream))
        ((or (= (%type-code object) +widetag-standard-instance+)
             (= (%type-code object) +widetag-funcallable-instance+))
         (print-object object stream))
        ((= (%type-code object) +widetag-foreign-pointer+)
         (%output-foreign-pointer object stream))
        ((functionp object) (%output-function object stream))
        (t (%output-unreadable object stream (symbol-name (type-of object))))))

;;;; Shared structure

(defun call-with-circle-detection (function stream)
  "Call FUNCTION with STREAM to print an object. If *PRINT-CIRCLE* is true and
no object is being printed with it, call FUNCTION twice: first with a
stream that discards its output, to find the shared objects, and then with
STREAM, to print them with labels."
  (cond ((or (not *print-circle*) *circle-table*) (funcall function stream))
        (t (let ((*circle-table* (make-hash-table :test 'eq)))
             (let ((*circle-scan* t))
               (funcall function (make-broadcast-stream)))
             (let ((*circle-labels* 0))
               (funcall function stream))))))

(defun circle-check (object stream)
  "Return true if the contents of OBJECT, a list that a pretty printer is about
to print on STREAM in a logical block that OUTPUT-OBJECT did not check, are
to be printed. When *PRINT-CIRCLE* is true, print #n# instead of them if
OBJECT is labeled already, and #n= before them if it is shared."
  (cond ((or (not *print-circle*) (null *circle-table*) (%unlabeled-p object)) t)
        (t (%circle-check object stream))))

(defun circle-tail-p (list)
  "True if LIST, a cons that is a tail of a list that a pretty printer is
printing, is to be printed after a dot, because *PRINT-CIRCLE* is true and
LIST is shared. Call it for each tail of the list after the first element,
before printing the car of the tail."
  (and *print-circle* *circle-table* (%shared-tail-p list)))

(defun %unlabeled-p (object)
  "True if *PRINT-CIRCLE* never labels OBJECT, because reading it back gives an
object that is the same wherever it occurs: a number, a character, or a
symbol that is printed without #:."
  (or (numberp object)
      (characterp object)
      (and (symbolp object)
           (or (symbol-package object) (not *print-escape*) (not *print-gensym*)))))

(defun %circle-check (object stream)
  "Record that OBJECT is being printed with *PRINT-CIRCLE*, and return true if
its contents are to be printed. The scan pass prints them the first time it
meets OBJECT. The print pass prints #n# instead of OBJECT once it has a
label, and else prints #n= first if OBJECT is shared."
  (let ((entry (gethash object *circle-table*)))
    (cond (*circle-scan*
           (setf (gethash object *circle-table*) (cond (entry ':shared) (t t)))
           (null entry))
          ((integerp entry)
           (%output-label entry #\# stream)
           nil)
          ((eq entry ':shared)
           (let ((label (+ *circle-labels* 1)))
             (setq *circle-labels* label)
             (setf (gethash object *circle-table*) label)
             (%output-label label #\= stream)
             t))
          (t t))))

(defun %shared-tail-p (list)
  "True if LIST, a cons that is a tail of a list being printed with
*PRINT-CIRCLE*, is to be printed after a dot, because it is shared."
  (let ((entry (gethash list *circle-table*)))
    (cond (*circle-scan*
           (unless entry
             (setf (gethash list *circle-table*) t))
           entry)
          (t (and entry (not (eq entry t)))))))

(defun %output-label (label mark stream)
  (write-char #\# stream)
  (%output-digits label 10 stream)
  (write-char mark stream))

(defun %output-unreadable (object stream description)
  (when *print-readably*
    (error 'print-not-readable :object object))
  (write-string "#<" stream)
  (write-string description stream)
  (write-char #\Space stream)
  (%output-hex (%primitive 'address object) stream)
  (write-char #\> stream))

(defun %output-foreign-pointer (pointer stream)
  (when *print-readably*
    (error 'print-not-readable :object pointer))
  (let ((address (%primitive 'foreign-pointer-address pointer)))
    (write-string "#<FOREIGN-POINTER " stream)
    (cond ((= address 0) (write-string "NULL" stream))
          (t (write-string "#x" stream)
             (%output-hex address stream)))
    (write-char #\> stream)))

(defun %output-hex (integer stream)
  (let ((*print-base* 16)
        (*print-radix* nil))
    (%output-integer integer stream)))

(defun %output-integer (integer stream)
  (when *print-radix*
    (case *print-base*
      ((2) (write-string "#b" stream))
      ((8) (write-string "#o" stream))
      ((16) (write-string "#x" stream))
      ((10) nil)
      (otherwise (write-char #\# stream)
                 (%output-digits *print-base* 10 stream)
                 (write-char #\r stream))))
  (%output-digits integer *print-base* stream)
  (when (and *print-radix* (= *print-base* 10))
    (write-char #\. stream)))

(defun %output-ratio (ratio stream)
  (when *print-radix*
    (case *print-base*
      ((2) (write-string "#b" stream))
      ((8) (write-string "#o" stream))
      ((16) (write-string "#x" stream))
      (otherwise (write-char #\# stream)
                 (%output-digits *print-base* 10 stream)
                 (write-char #\r stream))))
  (%output-digits (numerator ratio) *print-base* stream)
  (write-char #\/ stream)
  (%output-digits (denominator ratio) *print-base* stream))

(defun %output-complex (complex stream)
  (write-string "#C(" stream)
  (output-object (realpart complex) stream)
  (write-char #\Space stream)
  (output-object (imagpart complex) stream)
  (write-char #\) stream))

(defun %output-float (float stream)
  "Print FLOAT with the fewest digits that read back as it: without an exponent
if its magnitude is at least 10^-3 and less than 10^7, else in scientific
notation; with the exponent marker of its format unless that format is
*READ-DEFAULT-FLOAT-FORMAT*."
  (let ((class (%primitive 'float-classify float))
        (marker (cond ((typep float *read-default-float-format*) nil)
                      ((%typep float ':single-float) #\f)
                      (t #\d))))
    (cond ((>= (logand class 7) 3)
           (%output-unreadable float stream
                               (format nil "~A ~A" (type-of float)
                                       (cond ((= (logand class 7) 4) "NAN")
                                             ((logbitp 3 class) "-INFINITY")
                                             (t "+INFINITY")))))
          ((logbitp 3 class)
           (write-char #\- stream)
           (%output-float (- float) stream))
          ((zerop float)
           (write-string "0.0" stream)
           (when marker
             (write-char marker stream)
             (write-char #\0 stream)))
          (t (multiple-value-bind (digits k) (float-text float)
               (let ((length (length digits)))
                 (flet ((fraction (start)
                          ;; The digits from START on, or a zero.
                          (cond ((< start length) (write-string digits stream :start start))
                                (t (write-char #\0 stream)))))
                   (cond ((<= -2 k 7)
                          (cond ((<= k 0)
                                 (write-string "0." stream)
                                 (dotimes (i (- k))
                                   (write-char #\0 stream))
                                 (write-string digits stream))
                                (t (write-string digits stream :end (min k length))
                                   (dotimes (i (- k length))
                                     (write-char #\0 stream))
                                   (write-char #\. stream)
                                   (fraction k)))
                          (when marker
                            (write-char marker stream)
                            (write-char #\0 stream)))
                         (t (write-char (schar digits 0) stream)
                            (write-char #\. stream)
                            (fraction 1)
                            (write-char (or marker #\e) stream)
                            (%output-digits (- k 1) 10 stream))))))))))

(defun %output-digits (integer base stream)
  (write-string (or (%primitive 'integer-digits integer base)
                    (progn
                      (when (< integer 0)
                        (write-char #\- stream))
                      (unsigned-digits (abs integer) base)))
                stream))

(defun %output-character (character stream)
  "Print CHARACTER, with #\\ and its name if it is not graphic when
*PRINT-ESCAPE* is true (section 22.1.3.2 of the standard)."
  (cond (*print-escape*
         (write-string "#\\" stream)
         (let ((name (and (not (graphic-char-p character)) (char-name character))))
           (cond (name (write-string name stream))
                 (t (write-char character stream)))))
        (t (write-char character stream))))

(defun %output-string (string stream)
  (cond ((not *print-escape*) (write-string string stream))
        ((%primitive 'reads-as-written string t)
         (write-char #\" stream)
         (write-string string stream)
         (write-char #\" stream))
        (t (write-char #\" stream)
           (dotimes (i (%header-info string))
             (let ((character (schar string i)))
               (when (or (char= character #\") (char= character #\\))
                 (write-char #\\ stream))
               (write-char character stream)))
           (write-char #\" stream))))

;;;; Symbols

(defun %potential-number-p (name)
  "True if NAME is a potential number (section 2.3.1.1 of the standard), which
the reader may read as a number: digits, signs, ratio markers, decimal points,
extension characters, and letters that are not next to letters, with a digit,
starting with a digit, sign, decimal point, or extension character, and not
ending with a sign. Letters are digits in *PRINT-BASE* unless there is a
decimal point."
  (let* ((length (%header-info name))
         (point (dotimes (i length nil)
                  (when (char= (schar name i) #\.)
                    (return t))))
         (base (cond (point 10) (t (max 10 *print-base*))))
         (digit nil))
    (flet ((letter-at-p (index)
             (and (< -1 index length) (alpha-char-p (schar name index)))))
      (and (> length 0)
           (or (digit-char-p (schar name 0) base) (member (schar name 0) '(#\+ #\- #\. #\^ #\_)))
           (not (member (schar name (- length 1)) '(#\+ #\-)))
           (dotimes (i length digit)
             (let ((character (schar name i)))
               (cond ((digit-char-p character base) (setq digit t))
                     ((member character '(#\+ #\- #\/ #\. #\^ #\_)))
                     ((and (alpha-char-p character)
                           (not (letter-at-p (- i 1)))
                           (not (letter-at-p (+ i 1)))))
                     (t (return nil)))))))))

(defun %readtable-case ()
  "Return the case of the readtable that symbols are printed for: the standard
readtable when printing readably, and else the current readtable."
  (cond ((or *print-readably* (not (boundp '*readtable*)) (null *readtable*)) ':upcase)
        (t (readtable-case *readtable*))))

(defun %escape-name-p (name case)
  "True if NAME, a symbol or package name, must be escaped for the standard
syntax with readtable case CASE to read it back: if it is empty, can be
read as a number or as dots, starts with #, or has a character that is not
a constituent or a letter whose case the reader changes."
  (let ((length (%header-info name)))
    (or (= length 0)
        (%potential-number-p name)
        (char= (schar name 0) #\#)
        (dotimes (i length t)
          (unless (char= (schar name i) #\.)
            (return nil)))
        (dotimes (i length nil)
          (let ((character (schar name i)))
            (when (or (member character '(#\Space #\( #\) #\' #\" #\; #\` #\, #\| #\\ #\:))
                      (not (graphic-char-p character))
                      (case case
                        ((:upcase) (lower-case-p character))
                        ((:downcase) (upper-case-p character))
                        (otherwise nil)))
              (return t)))))))

(defun %plain-name-p (name)
  "True if NAME, a symbol or package name, is printed as it is, though perhaps not
only then."
  (and (eq *print-case* ':upcase)
       (eq (%readtable-case) ':upcase)
       (or (not *print-escape*)
           ;; In a greater base, letters can be digits.
           (and (<= *print-base* 10)
                (%primitive 'reads-as-written name nil)))))

(defun %output-name (name stream)
  "Print NAME, a symbol or package name, so that the reader reads it back if
*PRINT-ESCAPE* is true, with letters in the case that *PRINT-CASE* and the
readtable case call for (section 22.1.3.3.2 of the standard)."
  (if (%plain-name-p name) (write-string name stream)
      (let ((case (%readtable-case)))
        (cond ((and *print-escape* (%escape-name-p name case))
               (write-char #\| stream)
               (dotimes (i (%header-info name))
                 (let ((character (schar name i)))
                   (when (or (char= character #\|) (char= character #\\))
                     (write-char #\\ stream))
                   (write-char character stream)))
               (write-char #\| stream))
              ((eq case ':preserve) (write-string name stream))
              ((eq case ':invert) (%output-inverted name stream))
              (t (let ((upcase (eq case ':upcase))
                       (word-start t))
                   (dotimes (i (%header-info name))
                     (let ((character (schar name i)))
                       (write-char (%cased-character character upcase word-start) stream)
                       (setq word-start (not (alphanumericp character)))))))))))

(defun %cased-character (character upcase word-start)
  "Return CHARACTER of a symbol name as it is printed for a readtable whose
case is :UPCASE if UPCASE is true, and :DOWNCASE if not. Letters of the
case that the reader converts to are printed in the case *PRINT-CASE*
calls for, and the others in their own case. :CAPITALIZE calls for
uppercase at WORD-START, the start of a run of letters and digits, and for
lowercase elsewhere."
  (let ((print-case (cond ((not (eq *print-case* ':capitalize)) *print-case*)
                          (word-start ':upcase)
                          (t ':downcase))))
    (cond ((and upcase (eq print-case ':downcase)) (char-downcase character))
          ((and (not upcase) (eq print-case ':upcase)) (char-upcase character))
          (t character))))

(defun %output-inverted (name stream)
  "Print NAME for a readtable whose case is :INVERT: with the case of its
letters inverted if they all have the same case, and else as it is."
  (let ((length (%header-info name))
        (upper nil)
        (lower nil))
    (dotimes (i length)
      (let ((character (schar name i)))
        (cond ((upper-case-p character) (setq upper t))
              ((lower-case-p character) (setq lower t)))))
    (cond ((and upper lower) (write-string name stream))
          (t (dotimes (i length)
               (let ((character (schar name i)))
                 (write-char (cond (upper (char-downcase character))
                                   (t (char-upcase character)))
                             stream)))))))

(defun %output-symbol (symbol stream)
  (let* ((name (symbol-name symbol))
         (package (symbol-package symbol))
         (package-name (and package (package-name package))))
    (when *print-escape*
      (cond ((null package-name)
             (when *print-gensym*
               (write-string "#:" stream)))
            ((eq package (load-time-value (find-package "KEYWORD") t))
             (write-char #\: stream))
            ((multiple-value-bind (found status) (find-symbol name *package*)
               (and status (eq found symbol)))
             nil)
            (t (%output-name (%package-prefix package package-name) stream)
               (write-string (cond ((eq (nth-value 1 (find-symbol name package)) ':external) ":")
                                   (t "::"))
                             stream))))
    (%output-name name stream)))

(defun %package-prefix (package default-name)
  "Return a name by which the reader finds PACKAGE from *PACKAGE*: its name or a
nickname, unless a local nickname of *PACKAGE* hides it, or else a local
nickname of *PACKAGE* for it."
  (or (find-if (lambda (name) (and name (eq (find-package name) package)))
               (cons default-name (package-nicknames package)))
      (car (rassoc package (package-local-nicknames *package*)))
      default-name))

;;;; Compound objects

(defun %output-list (list stream)
  (cond ((and *print-level* (>= *depth* *print-level*)) (write-char #\# stream))
        (t (let ((*depth* (+ *depth* 1))
                 (count 0))
             (write-char #\( stream)
             (loop
               (when (and *print-length* (>= count *print-length*))
                 (write-string "..." stream)
                 (return))
               (output-object (car list) stream)
               (setq list (cdr list)
                     count (+ count 1))
               (cond ((null list) (return))
                     ((or (atom list) (circle-tail-p list))
                      (write-string " . " stream)
                      (output-object list stream)
                      (return))
                     (t (write-char #\Space stream))))
             (write-char #\) stream)))))

(defun %output-bit-vector (vector stream)
  (cond ((not *print-array*) (%print-unreadable vector stream t t nil))
        (t (write-string "#*" stream)
           (dotimes (i (length vector))
             (write-char (cond ((= (aref vector i) 0) #\0) (t #\1)) stream)))))

(defun %output-array (array stream)
  "Print ARRAY as #(...) if it is a vector, or else as #nA followed by its
elements in nested lists. Neither syntax reads back an array that holds only
some type of elements, or the dimensions after one that is zero."
  (let ((rank (array-rank array)))
    (cond ((not *print-array*) (%print-unreadable array stream t t nil))
          ((and *print-readably*
                (or (not (eq (array-element-type array) t))
                    (%hidden-dimensions-p (array-dimensions array))))
           (error 'print-not-readable :object array))
          ((and *print-level* (>= *depth* *print-level*) (> rank 0)) (write-char #\# stream))
          ((= rank 1)
           (write-char #\# stream)
           (%output-elements array (list (length array)) 0 stream))
          (t (write-char #\# stream)
             (%output-digits rank 10 stream)
             (write-char #\A stream)
             (cond ((= rank 0) (output-object (aref array) stream))
                   (t (%output-elements array (array-dimensions array) 0 stream)))))))

(defun %hidden-dimensions-p (dimensions)
  "True if a dimension in DIMENSIONS is zero and a later one is not, so that
the #nA syntax cannot show the later one."
  (let ((zero nil))
    (dolist (dimension dimensions nil)
      (cond ((= dimension 0) (setq zero t))
            (zero (return t))))))

(defun %output-elements (array dimensions start stream)
  "Print the elements of ARRAY from row-major index START as a list, nested
according to DIMENSIONS."
  (let ((*depth* (+ *depth* 1))
        (stride (apply '* (cdr dimensions))))
    (write-char #\( stream)
    (dotimes (i (car dimensions))
      (when (> i 0)
        (write-char #\Space stream))
      (when (and *print-length* (>= i *print-length*))
        (write-string "..." stream)
        (return))
      (let ((index (+ start (* i stride))))
        (cond ((null (cdr dimensions)) (output-object (row-major-aref array index) stream))
              ((and *print-level* (>= *depth* *print-level*)) (write-char #\# stream))
              (t (%output-elements array (cdr dimensions) index stream)))))
    (write-char #\) stream)))

(defvar *structure-printer-function* nil
  "A function designator of a structure and a stream that prints a structure
whose DEFSTRUCT names no printer, or NIL to print it with
OUTPUT-STRUCTURE-DEFAULT. CLOS sets it to a function that calls PRINT-OBJECT,
so that methods on structure classes apply.")

(defun %output-structure (structure stream)
  (let ((layout (layout-of structure)))
    (cond ((and *structure-printer-function*
                (not (layout-print-object layout))
                (not (layout-print-function layout)))
           (funcall *structure-printer-function* structure stream))
          (t (output-structure-default structure stream)))))

(defun output-structure-default (structure stream)
  "Print STRUCTURE on STREAM with the :PRINT-OBJECT or :PRINT-FUNCTION of its
DEFSTRUCT, or else as #S(NAME :SLOT VALUE ...)."
  (let* ((layout (layout-of structure))
         (print-object (layout-print-object layout))
         (print-function (layout-print-function layout)))
    (cond (print-object (funcall print-object structure stream))
          (print-function (funcall print-function structure stream *depth*))
          ((and *print-level* (>= *depth* *print-level*)) (write-char #\# stream))
          (t (let ((*depth* (+ *depth* 1))
                   (count 0))
               (write-string "#S(" stream)
               (output-object (layout-name layout) stream)
               (dolist (slot (layout-slots layout))
                 (when (and *print-length* (>= count *print-length*))
                   (write-string " ..." stream)
                   (return))
                 (write-string " :" stream)
                 (%output-name (symbol-name (slot-description-name slot)) stream)
                 (write-char #\Space stream)
                 (output-object (%object-ref-x structure (+ (slot-description-index slot) 2))
                                stream)
                 (setq count (+ count 1)))
               (write-char #\) stream))))))

(defun %output-function (function stream)
  (let ((name (%function-name function)))
    (when *print-readably*
      (error 'print-not-readable :object function))
    (write-string "#<FUNCTION " stream)
    (cond (name (let ((*print-escape* t)) (output-object name stream)))
          (t (write-string "(LAMBDA)" stream)))
    (write-char #\> stream)))

(defmacro print-unreadable-object ((object stream &key type identity) &body body)
  "Print OBJECT on STREAM as #<...>: its type and a space if TYPE, the output of
BODY, and a space and its identity if IDENTITY."
  `(%print-unreadable ,object ,stream ,type ,identity
                      ,(cond (body `(lambda () ,@body)) (t nil))))

(defun %print-unreadable (object stream type identity function)
  "Print OBJECT on STREAM as PRINT-UNREADABLE-OBJECT does, with FUNCTION, or
NIL, printing the body. There is one space between the type and the identity
when there is no body."
  (let ((stream (%stream stream)))
    (when *print-readably*
      (error 'print-not-readable :object object))
    (write-string "#<" stream)
    (when type
      (let ((*print-escape* t))
        (output-object (type-of object) stream))
      (write-char #\Space stream))
    (when function
      (funcall function))
    (when identity
      (when (or function (not type))
        (write-char #\Space stream))
      (%output-hex (%primitive 'address object) stream))
    (write-char #\> stream)
    nil))

;;;; Entry points

(defun write (object &key (stream *standard-output*) (escape *print-escape*)
                       (radix *print-radix*) (base *print-base*) (circle *print-circle*)
                       (pretty *print-pretty*) (level *print-level*) (length *print-length*)
                       (case *print-case*) (gensym *print-gensym*) (array *print-array*)
                       (readably *print-readably*) (right-margin *print-right-margin*)
                       (miser-width *print-miser-width*) (lines *print-lines*)
                       (pprint-dispatch *print-pprint-dispatch*))
  "Print OBJECT on STREAM with the printer variables bound to the arguments, and
return OBJECT."
  (let ((*print-escape* escape) (*print-radix* radix) (*print-base* base)
        (*print-circle* circle) (*print-pretty* pretty) (*print-level* level)
        (*print-length* length) (*print-case* case) (*print-gensym* gensym)
        (*print-array* array) (*print-readably* readably)
        (*print-right-margin* right-margin) (*print-miser-width* miser-width)
        (*print-lines* lines) (*print-pprint-dispatch* pprint-dispatch))
    (output-object object (%stream stream))))

(defun prin1 (object &optional stream)
  "Print OBJECT readably on STREAM, and return it."
  (let ((*print-escape* t))
    (output-object object (%stream stream))))

(defun princ (object &optional stream)
  "Print OBJECT for people to read on STREAM, and return it."
  (let ((*print-escape* nil)
        (*print-readably* nil))
    (output-object object (%stream stream))))

(defun print (object &optional stream)
  "Print a newline and OBJECT readably, then a space, on STREAM, and return OBJECT."
  (let ((stream (%stream stream)))
    (terpri stream)
    (prin1 object stream)
    (write-char #\Space stream)
    object))

#-miser-no-pretty-printer
(defun pprint (object &optional stream)
  "Print a newline and OBJECT readably with the pretty printer on STREAM, and
return no values."
  (let ((stream (%stream stream))
        (*print-escape* t)
        (*print-pretty* t))
    (terpri stream)
    (output-object object stream)
    (values)))

(defun plain-text (object)
  "Return the string that PRINC prints for OBJECT, for a string OBJECT itself and
for a symbol its name, if that takes no more than looking at OBJECT and the
printer variables; or return NIL."
  (cond ((or *print-pretty* *print-circle*) nil)
        ((stringp object) object)
        ((symbolp object)
         (and (eq *print-case* ':upcase)
              (boundp '*readtable*)
              *readtable*
              (eq (readtable-case *readtable*) ':upcase)
              (symbol-name object)))
        ((%typep object ':fixnum)
         (and (eql *print-base* 10)
              (not *print-radix*)
              (%primitive 'integer-digits object 10)))))

(defun readable-text (object)
  "Return the string that PRIN1 prints for OBJECT, for a symbol perhaps its name, if
that takes no more than looking at OBJECT and the printer variables; or return NIL."
  (cond ((or *print-pretty* *print-circle*) nil)
        ((simple-string-p object)
         (and (%primitive 'reads-as-written object t)
              (concatenate 'string "\"" object "\"")))
        ((symbolp object)
         (let ((name (symbol-name object))
               (package (symbol-package object)))
           (and package
                (let ((*print-escape* t))
                  (%plain-name-p name))
                (cond ((eq package (load-time-value (find-package "KEYWORD") t))
                       (concatenate 'string ":" name))
                      ((multiple-value-bind (found status) (find-symbol name *package*)
                         (and status (eq found object)))
                       name)))))
        ((%typep object ':fixnum) (plain-text object))))

(defun write-to-string (object &rest arguments)
  "Return a string of OBJECT printed as WRITE with ARGUMENTS prints it."
  (let ((stream (make-string-output-stream)))
    (apply 'write object :stream stream arguments)
    (get-output-stream-string stream)))

(defun prin1-to-string (object)
  "Return a string of OBJECT printed by PRIN1."
  (let ((text (readable-text object)))
    (cond ((null text)
           (let ((stream (make-string-output-stream)))
             (prin1 object stream)
             (get-output-stream-string stream)))
          ((symbolp object) (copy-seq text))
          (t text))))

(defun princ-to-string (object)
  "Return a string of OBJECT printed by PRINC."
  (let ((text (plain-text object)))
    (cond ((null text)
           (let ((stream (make-string-output-stream)))
             (princ object stream)
             (get-output-stream-string stream)))
          ((%typep object ':fixnum) text)
          (t (copy-seq text)))))

(defmacro with-standard-io-syntax (&body body)
  "Evaluate BODY with the printer and reader variables bound to their standard
values."
  `(let ((*package* (find-package "COMMON-LISP-USER"))
         (*print-array* t) (*print-base* 10) (*print-case* ':upcase) (*print-circle* nil)
         (*print-escape* t) (*print-gensym* t) (*print-length* nil) (*print-level* nil)
         (*print-lines* nil) (*print-miser-width* nil)
         (*print-pprint-dispatch* *standard-pprint-dispatch*)
         (*print-pretty* nil) (*print-radix* nil) (*print-readably* t)
         (*print-right-margin* nil) (*read-base* 10) (*read-default-float-format* 'single-float)
         (*read-eval* t) (*read-suppress* nil) (*readtable* (copy-readtable nil)))
     ,@body))
