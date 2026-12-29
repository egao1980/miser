(defpackage #:miser-internal/kernel/strings
  (:use #:cl #:miser-internal/kernel/primitives)
  (:export
   #:make-builder
   #:builder-add-char
   #:builder-add-string
   #:builder-add-bytes
   #:builder-string
   #:builder-length
   #:builder-bytes
   #:builder-add-integer
   #:string-from-list
   #:string-octets
   #:ensure-simple-string
   #:non-simple-string-p
   #:simple-string=
   #:search-strings)
  (:documentation
   "Strings (chapter 16 of the standard) other than the sequence and array
functions. A string holds UTF-8. Another thread can store a character with a
longer or shorter encoding in it at any time, which moves the bytes after it, so
these functions refer to characters by their indices, which never change, and
leave the bytes to the VM's primitives.

A builder accumulates the UTF-8 encoding of characters in a byte vector, and
BUILDER-STRING makes a string of them; strings are built this way rather than
character by character."))

(in-package #:miser-internal/kernel/strings)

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
  (let ((code (char-code character)))
    (cond ((< code #x80) (%builder-byte builder code))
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
  "Add characters START to END of the simple STRING to BUILDER, and return STRING."
  (let ((end (or end (%header-info string)))
        (bytes (car builder))
        (fill (cdr builder)))
    (when (> (+ fill (- end start)) (%header-info bytes))
      (setq bytes (%builder-room builder (- end start))))
    (loop
      (let ((new-fill (%primitive 'encode-string bytes fill string start end)))
        (when (>= new-fill 0)
          (rplacd builder new-fill)
          (return string))
        (setq bytes (%builder-room builder (- new-fill)))))))

(defun string-octets (string start end)
  "Return a new u8-vector of the UTF-8 encoding of characters START to END of the
simple STRING."
  (let* ((octets (%allocate-vector ':u8-vector (- end start)))
         (fill (%primitive 'encode-string octets 0 string start end)))
    ;; Another thread can change the size of the encoding before each try.
    (loop until (>= fill 0)
          do (setq octets (%allocate-vector ':u8-vector (- fill))
                   fill (%primitive 'encode-string octets 0 string start end)))
    (cond ((= fill (%header-info octets)) octets)
          (t (let ((result (%allocate-vector ':u8-vector fill)))
               (%primitive 'replace-vector result 0 octets 0 fill)
               result)))))

(defun builder-string (builder)
  "Return a new string of the characters in BUILDER."
  (%primitive 'string-from-bytes (car builder) 0 (cdr builder)))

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
  "Return a new string of characters START to END of the simple STRING."
  (%primitive 'replace-vector (%allocate-vector ':string (- end start)) 0 string start end))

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
  (unless (or (eq element-type 'character) (subtypep element-type 'character))
    (error "A string's element type must be a subtype of CHARACTER, not ~S." element-type))
  (cond ((< (char-code initial-element) 128)
         (%primitive 'fill-vector (%allocate-vector ':string size) initial-element 0 size))
        (t (let ((builder (make-builder)))
             (dotimes (i size (builder-string builder))
               (builder-add-char builder initial-element))))))

;;;; Comparison

(defun %compare (string-1 string-2 start-1 end-1 start-2 end-2 fold)
  "Compare the substrings, ignoring case if FOLD. Return -1, 0, or 1, and the
index in STRING-1 of the first difference, or of the end of the shorter."
  (let* ((string-1 (ensure-simple-string string-1))
         (string-2 (ensure-simple-string string-2))
         (end-1 (or end-1 (%header-info string-1)))
         (r (%primitive 'compare-strings string-1 start-1 end-1 string-2 start-2 end-2 fold)))
    (cond ((= r 0) (values 0 end-1))
          ((< r 0) (values -1 (- start-1 r 1)))
          (t (values 1 (+ start-1 r -1))))))

(declaim (inline simple-string=))
(defun simple-string= (string-1 string-2)
  "True if the simple strings STRING-1 and STRING-2 have the same characters."
  (and (= (%byte-length string-1) (%byte-length string-2))
       (= (%primitive 'compare-strings string-1 0 nil string-2 0 nil nil) 0)))

(defun %equal-bytes-p (string-1 string-2 start-1 end-1 start-2 end-2)
  (cond ((and (simple-string-p string-1) (simple-string-p string-2)
              (eql start-1 0) (null end-1) (eql start-2 0) (null end-2))
         (simple-string= string-1 string-2))
        (t (let ((string-1 (ensure-simple-string string-1))
                 (string-2 (ensure-simple-string string-2)))
             (= (%primitive 'compare-strings string-1 start-1 end-1 string-2 start-2 end-2 nil) 0)))))

(defun string= (string-1 string-2 &key (start1 0) end1 (start2 0) end2)
  "True if the substrings are the same."
  (%equal-bytes-p string-1 string-2 start1 end1 start2 end2))

(defun string-equal (string-1 string-2 &key (start1 0) end1 (start2 0) end2)
  "True if the substrings are the same, ignoring case."
  (cond ((and (simple-string-p string-1) (simple-string-p string-2)
              (eql start1 0) (null end1) (eql start2 0) (null end2))
         (and (= (%header-info string-1) (%header-info string-2))
              (= (%primitive 'compare-strings string-1 0 nil string-2 0 nil t) 0)))
        (t (= 0 (%compare string-1 string-2 start1 end1 start2 end2 t)))))

(defun search-strings (string-1 start-1 end-1 string-2 start-2 end-2 from-end)
  "Return the index in the simple STRING-2 of the first characters from START-2 to
END-2 that are characters START-1 to END-1 of the simple STRING-1, or of the last
if FROM-END, or NIL if there are none."
  (let ((index (%primitive 'search-string string-1 start-1 end-1 string-2 start-2 end-2 from-end)))
    (and index (+ start-2 index))))

(macrolet ((define-comparison (name predicate fold documentation)
             `(defun ,name (string-1 string-2 &key (start1 0) end1 (start2 0) end2)
                ,documentation
                ,(cond
                   ((not fold)
                    `(cond ((and (simple-string-p string-1) (simple-string-p string-2)
                                 (eql start1 0) (null end1) (eql start2 0) (null end2))
                            (let ((r (%primitive 'compare-strings string-1 0 nil string-2 0 nil nil)))
                              (and (,predicate r 0)
                                   (cond ((= r 0) (%header-info string-1))
                                         (t (- (abs r) 1))))))
                           (t (multiple-value-bind (order index)
                                  (%compare string-1 string-2 start1 end1 start2 end2 nil)
                                (and (,predicate order 0) index)))))
                   (t
                    `(multiple-value-bind (order index)
                         (%compare string-1 string-2 start1 end1 start2 end2 t)
                       (and (,predicate order 0) index)))))))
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

(defun %map-string (function change designator start end)
  "Return a new string of the characters of DESIGNATOR, with those from START to END
changed as the primitive CHANGE-CASE does for CHANGE if all characters are ASCII,
and else replaced by the results of FUNCTION on them, which must be the same."
  ;; Another thread can change the string meanwhile, so read a copy.
  (let* ((string (%primitive 'string-from-bytes (ensure-simple-string designator) 0 nil))
         (length (%header-info string))
         (end (%check-bounds string start end)))
    (or (%primitive 'change-case string start end change)
        (let ((builder (make-builder (+ (%byte-length string) 1))))
          (dotimes (i length (builder-string builder))
            (let ((character (schar string i)))
              (builder-add-char builder (cond ((and (<= start i) (< i end))
                                               (funcall function character))
                                              (t character)))))))))

(defun %nchange-case (change string start end)
  "Change the characters of STRING from START to END as the primitive CHANGE-CASE does
and return it, or return NIL if STRING is not simple or not all are ASCII."
  (and (simple-string-p string)
       (%primitive 'change-case string start (%check-bounds string start end) change)))

(defun string-upcase (string &key (start 0) end)
  "Return a copy of STRING with the characters from START to END in uppercase."
  (%map-string 'char-upcase 0 string start end))

(defun string-downcase (string &key (start 0) end)
  "Return a copy of STRING with the characters from START to END in lowercase."
  (%map-string 'char-downcase 1 string start end))

(defun string-capitalize (string &key (start 0) end)
  "Return a copy of STRING with each word from START to END capitalized."
  (let ((in-word nil))
    (%map-string (lambda (character)
                   (prog1 (cond (in-word (char-downcase character))
                                (t (char-upcase character)))
                     (setq in-word (alphanumericp character))))
                 2 string start end)))

(defun %replace-characters (string new start end)
  "Store characters START to END of NEW in the string STRING, and return STRING."
  (unless (stringp string)
    (error 'type-error :datum string :expected-type 'string))
  (do ((i start (+ i 1)))
      ((>= i end) string)
    (setf (char string i) (schar new i))))

(defun nstring-upcase (string &key (start 0) end)
  "Like STRING-UPCASE, destructively."
  (or (%nchange-case 0 string start end)
      (let ((new (string-upcase string :start start :end end)))
        (%replace-characters string new start (or end (length string))))))

(defun nstring-downcase (string &key (start 0) end)
  "Like STRING-DOWNCASE, destructively."
  (or (%nchange-case 1 string start end)
      (let ((new (string-downcase string :start start :end end)))
        (%replace-characters string new start (or end (length string))))))

(defun nstring-capitalize (string &key (start 0) end)
  "Like STRING-CAPITALIZE, destructively."
  (or (%nchange-case 2 string start end)
      (let ((new (string-capitalize string :start start :end end)))
        (%replace-characters string new start (or end (length string))))))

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

(defun parse-integer (string &key (start 0) end (radix 10) junk-allowed)
  "Parse an integer in RADIX from STRING between START and END, skipping
whitespace around it. Return the integer, or NIL if JUNK-ALLOWED and there is
none, and the index where parsing stopped."
  (let* ((string (ensure-simple-string string))
         (end (or end (%header-info string)))
         (index start)
         (sign 1)
         (value 0)
         (digits nil))
    (flet ((whitespace-p (character)
             (member character '(#\Space #\Tab #\Newline #\Return #\Page))))
      (loop
        (unless (and (< index end) (whitespace-p (schar string index)))
          (return))
        (setq index (+ index 1)))
      (when (< index end)
        (case (schar string index)
          ((#\-) (setq sign -1 index (+ index 1)))
          ((#\+) (setq index (+ index 1)))
          (otherwise nil)))
      (loop
        (let ((weight (and (< index end) (digit-char-p (schar string index) radix))))
          (unless weight
            (return))
          (setq value (+ (* value radix) weight)
                digits t
                index (+ index 1))))
      (unless junk-allowed
        (loop
          (unless (and (< index end) (whitespace-p (schar string index)))
            (return))
          (setq index (+ index 1))))
      (cond ((and digits (or junk-allowed (= index end))) (values (* sign value) index))
            (junk-allowed (values nil index))
            (t (error 'parse-error))))))
