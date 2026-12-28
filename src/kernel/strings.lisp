(defpackage #:miser-internal/kernel/strings
  (:use #:cl #:miser-internal/kernel/primitives)
  (:export
   #:make-builder
   #:builder-add-char
   #:builder-add-string
   #:builder-add-bytes
   #:builder-string
   #:builder-clear
   #:builder-length
   #:builder-bytes
   #:builder-add-integer
   #:string-from-list
   #:char-offset
   #:decode-char
   #:ensure-simple-string
   #:non-simple-string-p
   #:simple-string=
   #:digits-end
   #:digits-value)
  (:documentation
   "Strings (chapter 16 of the standard) other than the sequence and array
functions. A string holds UTF-8; these functions work on its bytes where they
can, since UTF-8 preserves the order of code points.

A builder accumulates the UTF-8 encoding of characters in a byte vector, and
BUILDER-STRING makes a string of them; strings are built this way rather than
character by character."))

(in-package #:miser-internal/kernel/strings)

;;;; UTF-8

(defun char-offset (string index)
  "Return the byte offset of character INDEX of the simple STRING."
  (cond ((= (%byte-length string) (%header-info string)) index)
        (t (%primitive 'char-offset string index))))

(defun %sequence-length (byte)
  "Return the length of the UTF-8 sequence that starts with BYTE."
  (cond ((< byte #x80) 1)
        ((< byte #xE0) 2)
        ((< byte #xF0) 3)
        (t 4)))

(defun decode-char (string offset)
  "Return the character whose encoding starts at byte OFFSET of STRING, and the
offset after it."
  (let ((byte (%byte-ref string offset)))
    (cond ((< byte #x80) (values (code-char byte) (+ offset 1)))
          (t (let* ((length (%sequence-length byte))
                    (code (logand byte (ash #x7F (- length)))))
               (dotimes (i (- length 1))
                 (setq code (logior (ash code 6) (logand (%byte-ref string (+ offset i 1)) #x3F))))
               (values (code-char code) (+ offset length)))))))

;;;; Builders

(defun make-builder (&optional (capacity 16))
  "Return a new, empty builder."
  (cons (%allocate-vector ':u8-vector capacity) 0))

(defun builder-length (builder)
  "Return the number of bytes in BUILDER."
  (cdr builder))

(defun builder-bytes (builder)
  "Return the u8-vector whose first BUILDER-LENGTH bytes are those of BUILDER."
  (car builder))

(defun %builder-room (builder count)
  "Make room for COUNT more bytes in BUILDER, and return its byte vector."
  (let ((bytes (car builder))
        (fill (cdr builder)))
    (cond ((<= (+ fill count) (%header-info bytes)) bytes)
          (t (let ((new (%allocate-vector ':u8-vector (max (* 2 (%header-info bytes))
                                                           (+ fill count)))))
               (%primitive 'replace-vector new 0 bytes 0 fill)
               (rplaca builder new)
               new)))))

(defun %builder-byte (builder byte)
  (let ((fill (cdr builder)))
    (%byte-set (%builder-room builder 1) fill byte)
    (rplacd builder (+ fill 1))))

(defun builder-add-bytes (builder object start end)
  "Add bytes START to END of OBJECT, a string or u8-vector, to BUILDER; they must
be a whole number of UTF-8 encodings."
  (let* ((bytes (car builder))
         (fill (cdr builder))
         (new-fill (+ fill (- end start))))
    (%primitive 'replace-bytes
                (cond ((<= new-fill (%header-info bytes)) bytes)
                      (t (%builder-room builder (- end start))))
                fill object start end)
    (rplacd builder new-fill)
    builder))

(defun builder-add-char (builder character)
  "Add the encoding of CHARACTER to BUILDER, and return CHARACTER."
  (let ((code (char-code character))
        (bytes (car builder))
        (fill (cdr builder)))
    (cond ((and (< code #x80) (< fill (%header-info bytes)))
           (%byte-set bytes fill code)
           (rplacd builder (+ fill 1)))
          ((< code #x80) (%builder-byte builder code))
          ((< code #x800)
           (%builder-byte builder (logior #xC0 (ash code -6)))
           (%builder-byte builder (logior #x80 (logand code #x3F))))
          ((< code #x10000)
           (%builder-byte builder (logior #xE0 (ash code -12)))
           (%builder-byte builder (logior #x80 (logand (ash code -6) #x3F)))
           (%builder-byte builder (logior #x80 (logand code #x3F))))
          (t (%builder-byte builder (logior #xF0 (ash code -18)))
             (%builder-byte builder (logior #x80 (logand (ash code -12) #x3F)))
             (%builder-byte builder (logior #x80 (logand (ash code -6) #x3F)))
             (%builder-byte builder (logior #x80 (logand code #x3F)))))
    character))

(defun builder-add-string (builder string &optional (start 0) end)
  "Add characters START to END of the simple STRING to BUILDER."
  (loop
    (let ((fill (%primitive 'add-characters (car builder) (cdr builder) string start end)))
      (when (>= fill 0)
        (rplacd builder fill)
        (return string))
      (%builder-room builder (- fill)))))

(defun builder-string (builder)
  "Return a new string of the characters in BUILDER."
  (%primitive 'string-from-bytes (car builder) 0 (cdr builder)))

(defun builder-clear (builder)
  "Make BUILDER, whose contents nothing else uses, empty again."
  (rplacd builder 0))

(defun string-from-list (characters)
  "Return a new string of the list CHARACTERS."
  (let ((builder (make-builder)))
    (dolist (character characters (builder-string builder))
      (builder-add-char builder character))))

(defun builder-add-integer (builder integer &optional (base 10))
  "Add the digits of the fixnum INTEGER in BASE, with a minus sign if it is
negative, to BUILDER."
  (let ((digits '()))
    (when (< integer 0)
      (builder-add-char builder #\-))
    (loop
      (push (digit-char (abs (rem integer base)) base) digits)
      (setq integer (%quotient integer base))
      (when (= integer 0)
        (return)))
    (dolist (digit digits integer)
      (builder-add-char builder digit))))

;;;; Designators

(defun non-simple-string-p (object)
  "True if OBJECT is a string with an array header (section 15.1 of the
standard): a vector whose ultimate data is a simple string."
  (and (= (%type-code object) miser-internal/kernel/widetags:+widetag-array-header+)
       (= (%header-info object) 1)
       (let ((data object))
         (loop
           (cond ((simple-string-p data) (return t))
                 ((/= (%type-code data) miser-internal/kernel/widetags:+widetag-array-header+)
                  (return nil)))
           (setq data (%object-ref data ':array-header ':data))))))

(defun %slice (string start end)
  (%primitive 'substring string start end))

(defun %flatten (array)
  "Return a simple string of the active characters of the non-simple string
ARRAY."
  (let ((start 0)
        (length (or (%object-ref array ':array-header ':fill-pointer)
                    (%object-ref-x array 4)))
        (data array))
    (loop
      (when (simple-string-p data)
        (return))
      (let ((displacement (%object-ref data ':array-header ':displacement)))
        (when (integerp displacement)
          (setq start (+ start displacement))))
      (setq data (%object-ref data ':array-header ':data)))
    (%slice data start (+ start length))))

(defun string (designator)
  "Return the string that DESIGNATOR, a string, symbol, or character, designates."
  (cond ((simple-string-p designator) designator)
        ((symbolp designator) (symbol-name designator))
        ((characterp designator) (string-from-list (list designator)))
        ((non-simple-string-p designator) designator)
        (t (error 'type-error :datum designator :expected-type '(or string symbol character)))))

(defun ensure-simple-string (designator)
  "Return a simple string of the characters of the string DESIGNATOR designates."
  (let ((string (string designator)))
    (cond ((simple-string-p string) string)
          (t (%flatten string)))))

(defun make-string (size &key (initial-element #\Space) (element-type 'character))
  "Return a new string of SIZE characters, each INITIAL-ELEMENT. ELEMENT-TYPE
must be a subtype of CHARACTER."
  (unless (and (%typep size ':fixnum) (>= size 0))
    (error 'type-error :datum size :expected-type `(integer 0 (,array-dimension-limit))))
  (unless (characterp initial-element)
    (error 'type-error :datum initial-element :expected-type 'character))
  (unless (or (eq element-type 'character) (eq element-type 'base-char)
              (subtypep element-type 'character))
    (error "A string's element type must be a subtype of CHARACTER, not ~S." element-type))
  (%primitive 'filled-string size initial-element))

;;;; Comparison

(declaim (inline %compare))

(defun %compare (string-1 string-2 start-1 end-1 start-2 end-2 fold)
  "Compare the substrings, ignoring case if FOLD. Return a negative number, 0, or
a positive number, and the index in STRING-1 of the first difference, or of the
end of the shorter."
  (let* ((string-1 (if (simple-string-p string-1) string-1 (ensure-simple-string string-1)))
         (string-2 (if (simple-string-p string-2) string-2 (ensure-simple-string string-2)))
         (order (%primitive 'compare-strings string-1 start-1 end-1 string-2 start-2 end-2 fold)))
    (values order (cond ((= order 0) (or end-1 (%header-info string-1)))
                        ((< order 0) (- start-1 order 1))
                        (t (+ start-1 order -1))))))

(declaim (inline simple-string=))
(defun simple-string= (string-1 string-2)
  "True if the simple strings STRING-1 and STRING-2 have the same characters."
  (%primitive 'same-string-p string-1 string-2))

(defun %same-part-p (string-1 string-2 start-1 end-1 start-2 end-2)
  (eql 0 (%primitive 'compare-strings (ensure-simple-string string-1) start-1 end-1
                     (ensure-simple-string string-2) start-2 end-2 nil)))

(defun string= (string-1 string-2 &key (start1 0) end1 (start2 0) end2)
  "True if the substrings are the same."
  (cond ((and (simple-string-p string-1) (simple-string-p string-2)
              (eql start1 0) (null end1) (eql start2 0) (null end2))
         (simple-string= string-1 string-2))
        (t (%same-part-p string-1 string-2 start1 end1 start2 end2))))

(defun string-equal (string-1 string-2 &key (start1 0) end1 (start2 0) end2)
  "True if the substrings are the same, ignoring case."
  (cond ((and (simple-string-p string-1) (simple-string-p string-2)
              (eql start1 0) (null end1) (eql start2 0) (null end2))
         (and (= (%header-info string-1) (%header-info string-2))
              (eql 0 (%primitive 'compare-strings string-1 0 nil string-2 0 nil t))))
        (t (= 0 (%compare string-1 string-2 start1 end1 start2 end2 t)))))

(macrolet ((define-comparison (name predicate fold documentation)
             `(defun ,name (string-1 string-2 &key (start1 0) end1 (start2 0) end2)
                ,documentation
                (multiple-value-bind (order index)
                    (%compare string-1 string-2 start1 end1 start2 end2 ,fold)
                  (and (,predicate order 0) index)))))
  (define-comparison string/= /= nil
    "Return the index of the first difference of the substrings, or NIL.")
  (define-comparison string< < nil
    "Return the index of the first difference if the first substring is less.")
  (define-comparison string> > nil
    "Return the index of the first difference if the first substring is greater.")
  (define-comparison string<= <= nil
    "Return the index of the first difference if the first substring is not greater.")
  (define-comparison string>= >= nil
    "Return the index of the first difference if the first substring is not less.")
  (define-comparison string-not-equal /= t "Like STRING/=, ignoring case.")
  (define-comparison string-lessp < t "Like STRING<, ignoring case.")
  (define-comparison string-greaterp > t "Like STRING>, ignoring case.")
  (define-comparison string-not-greaterp <= t "Like STRING<=, ignoring case.")
  (define-comparison string-not-lessp >= t "Like STRING>=, ignoring case."))

;;;; Case and trimming

(defun %check-bounds (string start end)
  "Return END, or the length of STRING if END is NIL, once START and END are
checked to bound a part of STRING."
  (let* ((length (length string))
         (end (or end length)))
    (unless (and (integerp end) (<= 0 end length))
      (error 'type-error :datum end :expected-type `(integer 0 ,length)))
    (unless (and (integerp start) (<= 0 start end))
      (error 'type-error :datum start :expected-type `(integer 0 ,end)))
    end))

(defun %map-string (function designator start end)
  "Return a new string of the characters of DESIGNATOR, with those from START to
END replaced by the results of FUNCTION on them."
  (let* ((string (ensure-simple-string designator))
         (length (%header-info string))
         (end (%check-bounds string start end))
         (builder (make-builder (+ (%byte-length string) 1)))
         (offset 0))
    (dotimes (i length (builder-string builder))
      (multiple-value-bind (character next) (decode-char string offset)
        (builder-add-char builder (cond ((and (<= start i) (< i end)) (funcall function character))
                                        (t character)))
        (setq offset next)))))

(defun %change-case (map designator start end)
  "Return a copy of the string DESIGNATOR designates with the characters from START
to END changed as MAP says to the primitive MAPPED-STRING."
  (let ((string (ensure-simple-string designator)))
    (%primitive 'mapped-string string map start (%check-bounds string start end))))

(defun string-upcase (string &key (start 0) end)
  "Return a copy of STRING with the characters from START to END in uppercase."
  (%change-case 1 string start end))

(defun string-downcase (string &key (start 0) end)
  "Return a copy of STRING with the characters from START to END in lowercase."
  (%change-case 2 string start end))

(defun string-capitalize (string &key (start 0) end)
  "Return a copy of STRING with each word from START to END capitalized."
  (let ((in-word nil))
    (%map-string (lambda (character)
                   (prog1 (cond (in-word (char-downcase character))
                                (t (char-upcase character)))
                     (setq in-word (alphanumericp character))))
                 string start end)))

(defun %replace-characters (string new start end)
  "Store characters START to END of NEW in the string STRING, and return STRING."
  (unless (stringp string)
    (error 'type-error :datum string :expected-type 'string))
  (let ((offset (char-offset new start)))
    (do ((i start (+ i 1)))
        ((>= i end) string)
      (multiple-value-bind (character next) (decode-char new offset)
        (setf (char string i) character)
        (setq offset next)))))

(defun nstring-upcase (string &key (start 0) end)
  "Like STRING-UPCASE, destructively."
  (let ((new (string-upcase string :start start :end end)))
    (%replace-characters string new start (or end (length string)))))

(defun nstring-downcase (string &key (start 0) end)
  "Like STRING-DOWNCASE, destructively."
  (let ((new (string-downcase string :start start :end end)))
    (%replace-characters string new start (or end (length string)))))

(defun nstring-capitalize (string &key (start 0) end)
  "Like STRING-CAPITALIZE, destructively."
  (let ((new (string-capitalize string :start start :end end)))
    (%replace-characters string new start (or end (length string)))))

(defun %bag-member-p (character bag)
  "True if CHARACTER is an element of BAG, a sequence of characters."
  (cond ((listp bag) (member character bag))
        ((simple-string-p bag)
         (dotimes (i (%header-info bag) nil)
           (when (char= (schar bag i) character)
             (return t))))
        (t (find character bag))))

(defun %trim (bag designator left right)
  (let* ((string (ensure-simple-string designator))
         (start 0)
         (end (%header-info string)))
    (when left
      (loop
        (unless (and (< start end) (%bag-member-p (schar string start) bag))
          (return))
        (setq start (+ start 1))))
    (when right
      (loop
        (unless (and (< start end) (%bag-member-p (schar string (- end 1)) bag))
          (return))
        (setq end (- end 1))))
    (%slice string start end)))

(defun string-trim (character-bag string)
  "Return a copy of STRING without the characters of CHARACTER-BAG at either end."
  (%trim character-bag string t t))

(defun string-left-trim (character-bag string)
  "Return a copy of STRING without the characters of CHARACTER-BAG at its start."
  (%trim character-bag string t nil))

(defun string-right-trim (character-bag string)
  "Return a copy of STRING without the characters of CHARACTER-BAG at its end."
  (%trim character-bag string nil t))

;;;; Parsing

(defun digits-end (string start end radix)
  "Return the index of the first character of the simple STRING from START on that
is not a digit in RADIX, or END."
  (or (%primitive 'digits-end string start end radix)
      (do ((index start (+ index 1)))
          ((or (>= index end) (not (digit-char-p (schar string index) radix))) index))))

(defun %long-digits-value (string start end radix)
  "The same for a long run of digits, which is split in halves."
  (let ((powers '()))
    (labels ((power (count)
               (cdr (or (assoc count powers)
                        (car (push (cons count
                                         (cond ((<= count 1024) (expt radix count))
                                               (t (let ((root (power (ash count -1)))) (* root root)))))
                                   powers)))))
             (value (start end)
               (cond ((<= (- end start) 1024)
                      (or (%primitive 'digits-integer string start end radix)
                          ;; The string has other characters elsewhere.
                          (let ((value 0))
                            (do ((index start (+ index 1)))
                                ((>= index end) value)
                              (setq value (+ (* value radix)
                                             (digit-char-p (schar string index) radix)))))))
                     (t (let ((count 1024))
                          (loop
                            (when (>= (* 2 count) (- end start))
                              (return))
                            (setq count (* 2 count)))
                          (+ (* (value start (- end count)) (power count))
                             (value (- end count) end)))))))
      (value start end))))

(defun digits-value (string start end radix)
  "Return the integer that the characters of the simple STRING from START to END,
all digits in RADIX, denote."
  (or (and (<= (- end start) 1024)
           (%primitive 'digits-integer string start end radix))
      (%long-digits-value string start end radix)))

(defun parse-integer (string &key (start 0) end (radix 10) junk-allowed)
  "Parse an integer in RADIX from STRING between START and END, skipping
whitespace around it. Return the integer, or NIL if JUNK-ALLOWED and there is
none, and the index where parsing stopped."
  (let* ((string (ensure-simple-string string))
         (end (or end (%header-info string)))
         (index start)
         (negative nil)
         (value nil))
    (flet ((whitespace-p (character)
             (member character '(#\Space #\Tab #\Newline #\Return #\Page))))
      (loop
        (unless (and (< index end) (whitespace-p (schar string index)))
          (return))
        (setq index (+ index 1)))
      (when (< index end)
        (case (schar string index)
          ((#\-) (setq negative t index (+ index 1)))
          ((#\+) (setq index (+ index 1)))
          (otherwise nil)))
      (cond ((<= (- end index) 8)
             ;; So few digits take less time than two calls.
             (loop
               (let ((weight (and (< index end)
                                  (let* ((character (schar string index))
                                         (weight (- (char-code character) 48)))
                                    (cond ((and (<= 0 weight 9) (< weight radix)) weight)
                                          (t (digit-char-p character radix)))))))
                 (unless weight
                   (return))
                 (setq value (+ (* (or value 0) radix) weight)
                       index (+ index 1)))))
            (t (let ((stop (digits-end string index end radix)))
                 (when (< index stop)
                   (setq value (digits-value string index stop radix) index stop)))))
      (unless junk-allowed
        (loop
          (unless (and (< index end) (whitespace-p (schar string index)))
            (return))
          (setq index (+ index 1))))
      (cond ((and value (or junk-allowed (= index end)))
             (values (cond (negative (- value)) (t value)) index))
            (junk-allowed (values nil index))
            (t (error 'parse-error))))))
