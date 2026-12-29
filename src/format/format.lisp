(defpackage #:miser-internal/format/format
  (:use #:cl)
  #+miser-xc-host (:shadow #:format #:formatter)
  (:local-nicknames (#:digits #:miser-internal/format/digits)
                    (#:columns #:miser-internal/pprint/columns)
                    #-miser-no-pretty-printer
                    (#:pp #:miser-internal/pprint/pprint))
  #+miser-xc-host (:export #:format #:formatter)
  (:documentation
   "FORMAT and FORMATTER, with the directives of CLHS section 22.3.

Dynamic controls are interpreted from temporary parsed lists. FORMATTER
and compiler macros parse literal controls once, compiling common directives
to calls and retaining read-only nodes for the rest. There is no global cache.
Directive nodes are (character parameters colon-p atsign-p). Extended
FORMAT adds a fifth field for a user directive's name or a group's
(segments separators closing-directive), and dynamically scoped argument
cursors for recursive controls. Both versions use the same field writers
and the decimal conversion in MISER-INTERNAL/FORMAT/DIGITS."))

(in-package #:miser-internal/format/format)

(defvar *stream*)
(defvar *column*)
(defvar *arguments*)
(defvar *control*)
(defvar *position*)

#-miser-no-extended-format
(progn
  (defvar *original*)
  (defvar *argument-index*)
  (defvar *escape*)
  (defvar *iteration-exit* nil)
  (defvar *sublist-iteration-p* nil)
  (defvar *outer-arguments* nil)
  (defvar *logical-state* nil)
  (defvar *logical-base-index* 0))

;;;; Parsing

(defun %character ()
  (cond ((< *position* (length *control*)) (char *control* *position*))
        (t nil)))

(defun %advance ()
  (or (prog1 (%character) (incf *position*))
      (error "Unterminated FORMAT directive in ~S." *control*)))

(defun %space-p (character)
  (and character (find character '(#\Space #\Tab #\Newline #\Return #\Page))))

(defun %parameter ()
  (let ((character (%character)))
    (cond
      ((and character (or (digit-char-p character) (find character "+-")))
       (let ((start *position*))
         (incf *position*)
         (loop :while (and (%character) (digit-char-p (%character)))
               :do (incf *position*))
         (values (parse-integer *control* :start start :end *position*) t)))
      ((eql character #\')
       (incf *position*)
       (values (%advance) t))
      ((and character (char-equal character #\V))
       (incf *position*)
       (values ':argument t))
      ((eql character #\#)
       (incf *position*)
       (values ':remaining t))
      (t (values nil nil)))))

(defun %directive ()
  (let ((parameters '())
        (colon-p nil)
        (atsign-p nil))
    (loop
      (multiple-value-bind (parameter present-p) (%parameter)
        (cond (present-p (push parameter parameters))
              ((eql (%character) #\,) (push nil parameters))
              (t (return))))
      (unless (eql (%character) #\,) (return))
      (incf *position*))
    (loop
      (case (%character)
        ((#\:)
         (when colon-p (error "Repeated colon in a FORMAT directive."))
         (setq colon-p t)
         (incf *position*))
        ((#\@)
         (when atsign-p (error "Repeated at-sign in a FORMAT directive."))
         (setq atsign-p t)
         (incf *position*))
        (otherwise (return))))
    (let ((character (char-upcase (%advance))))
      (when (and (char= character #\Newline) (not colon-p))
        (loop :while (%space-p (%character)) :do (incf *position*)))
      (list character (nreverse parameters) colon-p atsign-p
            #-miser-no-extended-format
            (when (char= character #\/)
              (let ((start *position*))
                (loop :until (eql (%character) #\/) :do (%advance))
                (prog1 (subseq *control* start *position*) (incf *position*))))))))

#-miser-no-extended-format
(defun %closing-character (character)
  (case character
    ((#\() #\))
    ((#\[) #\])
    ((#\{) #\})
    ((#\<) #\>)
    (otherwise nil)))

(defun %parse-sequence (&optional closing)
  (let ((nodes '()))
    (loop
      (unless (%character)
        (when closing (error "Missing ~C in FORMAT control ~S." closing *control*))
        (return (values (nreverse nodes) nil)))
      (cond
        ((eql (%character) #\~)
         (incf *position*)
         #+miser-no-extended-format
         (push (%check-directive (%directive)) nodes)
         #-miser-no-extended-format
         (let* ((node (%directive))
                (character (first node))
                (end (%closing-character character)))
           (cond
             ((and closing (or (char= character closing) (char= character #\;)))
              (return (values (nreverse nodes) node)))
             ((find character ")]}>;")
              (error "Unmatched FORMAT directive ~C in ~S." character *control*))
             (end
              (let ((segments '()) (separators '()) (last nil))
                (loop
                  (multiple-value-bind (segment delimiter) (%parse-sequence end)
                    (push segment segments)
                    (cond ((char= (first delimiter) #\;)
                           (push delimiter separators))
                          (t (setq last delimiter) (return)))))
                (rplaca (nthcdr 4 node)
                        (list (nreverse segments) (nreverse separators) last)))
              (push node nodes))
             (t (push node nodes)))))
        (t
         (let ((start *position*))
           (loop :while (and (%character) (not (eql (%character) #\~)))
                 :do (incf *position*))
           (push (subseq *control* start *position*) nodes)))))))

(defun %parse (control)
  (let* ((*control* control) (*position* 0)
         (nodes (%parse-sequence)))
    #-miser-no-extended-format
    (when (= (logand (%validate-sequence nodes nil) 3) 3)
      (error "A line-prefix justification cannot be mixed with pretty directives."))
    nodes))

(defun %parameter-types (character)
  (case character
    ((#\A #\S) '(integer (integer 1 *) integer character))
    ((#\D #\B #\O #\X) '(integer character character (integer 1 *)))
    ((#\F) '((integer 0 *) (integer 0 *) integer character character))
    ((#\% #\& #\| #\~) '((integer 0 *)))
    ((#\T) '((integer 0 *) (integer 0 *)))
    ((#\C #\Newline) nil)
    (otherwise
     #+miser-no-extended-format (error "Unsupported FORMAT directive: ~C." character)
     #-miser-no-extended-format (%extended-parameter-types character))))

#-miser-no-extended-format
(defun %extended-parameter-types (character)
  (case character
    ((#\R) '((integer 2 36) integer character character (integer 1 *)))
    ((#\E #\G) '((integer 0 *) (integer 0 *) (integer 0 *) integer
                character character character))
    ((#\$) '((integer 0 *) (integer 0 *) (integer 0 *) character))
    ((#\* #\{) '((integer 0 *)))
    ((#\;) '((integer 0 *) (integer 0 *)))
    ((#\<) '((integer 0 *) (integer 1 *) (integer 0 *) character))
    ((#\[) '(integer))
    ((#\^) '(t t t))
    ((#\I) '(real))
    ((#\P #\? #\( #\) #\] #\} #\> #\W #\_) nil)
    ((#\/) ':user)
    (otherwise (error "Unknown FORMAT directive: ~C." character))))

(defun %check-directive (node)
  (let* ((character (first node))
         (types (%parameter-types character)))
    (unless (or (eq types ':user) (<= (length (second node)) (length types)))
      (error "Too many parameters for FORMAT directive ~C." character))
    #+miser-no-extended-format
    (when (and (char= character #\T) (third node))
      (error "Section tabs require extended FORMAT.")))
  node)

#-miser-no-extended-format
(defun %validate-sequence (nodes within-justification-p)
  (let ((features 0))
    (dolist (node nodes features)
      (unless (stringp node)
        (%check-directive node)
        (let* ((character (first node))
               (group-p (%closing-character character))
               (data (and group-p (fifth node)))
               (logical-p (and (char= character #\<) (third (third data))))
               (pretty-p (or (find character "W_I") logical-p
                             (and (char= character #\T) (third node))))
               (justify-p (and (char= character #\<) (not logical-p))))
          (when pretty-p
            #+miser-no-pretty-printer
            (error "FORMAT directive ~C needs the pretty printer." character)
            (when within-justification-p
              (error "Pretty directives cannot be nested inside FORMAT justification."))
            (setq features (logior features 1)))
          (when (and justify-p (second data) (third (first (second data))))
            (setq features (logior features 2)))
          (when group-p
            (dolist (segment (first data))
              (setq features
                    (logior features
                            (%validate-sequence segment
                                                (or justify-p within-justification-p)))))))))))

;;;; Output and arguments

(defun %emit (string)
  (write-string string *stream*)
  (setq *column* (columns:column-after-string *column* string)))

(defun %repeat-character (character count)
  (dotimes (i (max 0 count))
    (%emit (string character))))

(declaim (inline %stream-column))
(defun %stream-column (stream)
  #+miser-no-pretty-printer (miser-internal/streams/streams:stream-column stream)
  #-miser-no-pretty-printer (pp:stream-column stream))

#-miser-no-extended-format
(defun %call-with-output (function)
  #+miser-no-pretty-printer
  (cond ((%stream-column *stream*)
         (unwind-protect (funcall function *stream*)
           (setq *column* (or (%stream-column *stream*) *column*))))
        (t
         ;; A Gray stream need not report a column. Nested FORMAT calls
         ;; must see the outer column before the callback writes anything.
         (let ((buffer (make-string-output-stream)))
           (setf (miser-internal/streams/base:%stream-column buffer) *column*)
           (unwind-protect (funcall function buffer)
             (%emit (get-output-stream-string buffer))))))
  #-miser-no-pretty-printer
  (pp:call-with-output-column
   *stream* *column*
   (lambda (stream)
     (unwind-protect (funcall function stream)
       (let ((column (pp:stream-column stream)))
         (when column (setq *column* column)))))))

(defun %argument ()
  #-(or miser-no-extended-format miser-no-pretty-printer)
  (when *logical-state*
    (pp:block-check *logical-state*))
  (when (endp *arguments*)
    (error "Not enough arguments for FORMAT."))
  (prog1 (car *arguments*)
    (setq *arguments* (cdr *arguments*))
    #-miser-no-extended-format
    (incf *argument-index*)
    #-(or miser-no-extended-format miser-no-pretty-printer)
    (when *logical-state*
      (pp:block-consumed *logical-state* *arguments*))))

#-miser-no-extended-format
(defun %move (index)
  (unless (and (integerp index) (not (minusp index)))
    (error "FORMAT argument position is out of range: ~S." index))
  (cond
    ((>= index *argument-index*)
     (dotimes (i (- index *argument-index*)) (%argument)))
    (t
     (let ((tail *original*))
       (dotimes (i index)
         (unless (consp tail) (error "FORMAT argument position is out of range: ~S." index))
         (setq tail (cdr tail)))
       (setq *arguments* tail *argument-index* index)
       #-miser-no-pretty-printer
       (when *logical-state*
         (pp:block-consumed *logical-state* tail (+ *logical-base-index* index)))))))

(defun %parameters (node)
  (let ((parameters
          (mapcar (lambda (parameter)
                    (case parameter
                      ((:argument) (%argument))
                      ((:remaining) (length *arguments*))
                      (otherwise parameter)))
                  (second node)))
        (types (%parameter-types (first node))))
    (unless (eq types ':user)
      (loop :for value :in parameters
            :for type :in types
            :do (unless (or (null value) (typep value type))
                  (error 'type-error :datum value :expected-type type))))
    parameters))

(defun %p (parameters index default)
  (let ((value (nth index parameters)))
    (if (null value) default value)))

#-miser-no-extended-format
(defun %call-with-arguments (arguments function &optional logical-state (logical-base-index 0))
  (let ((*arguments* arguments)
        (*original* arguments)
        (*argument-index* 0)
        (*escape* (list nil))
        (*logical-state* logical-state)
        (*logical-base-index* logical-base-index))
    (catch *escape* (funcall function))
    (values *arguments* *argument-index*)))

(defun %consume-remaining (remaining)
  (let ((available (list-length *arguments*))
        (unused (list-length remaining)))
    (unless (and available unused (<= unused available))
      (error "A FORMAT function returned an invalid unused-arguments list."))
    #+miser-no-extended-format (setq *arguments* remaining)
    #-miser-no-extended-format
    (%move (+ *argument-index* (- available unused)))))

#-miser-no-extended-format
(defun %adopt-remaining (remaining consumed)
  (setq *arguments* remaining)
  (incf *argument-index* consumed)
  #-miser-no-pretty-printer
  (when *logical-state*
    (pp:block-consumed *logical-state* remaining (+ *logical-base-index* *argument-index*))))

#-miser-no-extended-format
(defun %capture (nodes)
  (with-output-to-string (stream)
    (let ((*stream* stream)
          (*column* 0))
      (%execute nodes))))

(defun %field-padding (length mincol colinc minpad)
  (setq minpad (max 0 minpad))
  (+ minpad (* colinc (max 0 (ceiling (- mincol length minpad) colinc)))))

(defun %field (text parameters atsign-p)
  (unless parameters
    (return-from %field (%emit text)))
  (let ((padding (%field-padding (length text) (%p parameters 0 0)
                                 (%p parameters 1 1) (%p parameters 2 0)))
        (padchar (%p parameters 3 #\Space)))
    (when atsign-p (%repeat-character padchar padding))
    (%emit text)
    (unless atsign-p (%repeat-character padchar padding))))

(defun %object-text (object escape-p colon-p)
  ;; ~A prints as PRINC does, binding *PRINT-READABLY* to false; ~S prints as
  ;; PRIN1 does, under the caller's *PRINT-READABLY*.
  (let ((*print-escape* escape-p)
        (*print-readably* (and escape-p *print-readably*)))
    (cond ((and colon-p (null object)) "()")
          (t (with-output-to-string (stream)
               #+miser-no-pretty-printer (write object :stream stream)
               #-miser-no-pretty-printer (pp:write-object object stream))))))

;;;; Integers and English numbers

(defun %integer-text (object base colon-p atsign-p comma interval)
  (let ((*print-base* base) (*print-radix* nil)
        (*print-escape* nil) (*print-readably* nil))
    (cond
      ((not (integerp object)) (%object-text object nil nil))
      ((not (or (minusp object) atsign-p colon-p))
       (digits:unsigned-digits object base))
      (t
       (let* ((digits (digits:unsigned-digits (abs object) base))
              (length (length digits)))
         (with-output-to-string (stream)
           (when (or (minusp object) atsign-p)
             (write-char (if (minusp object) #\- #\+) stream))
           (dotimes (index length)
             (write-char (char digits index) stream)
             (when (and colon-p (< index (1- length))
                        (zerop (mod (- length index 1) interval)))
               (write-char comma stream)))))))))

(defun %integer (object base parameters colon-p atsign-p)
  (let ((text (%integer-text object base colon-p atsign-p
                             (%p parameters 2 #\,) (%p parameters 3 3))))
    (when parameters
      (%repeat-character (%p parameters 1 #\Space) (- (%p parameters 0 0) (length text))))
    (%emit text)))

#-miser-no-extended-format
(defun %small-english (number)
  (let ((ones '#("zero" "one" "two" "three" "four" "five" "six" "seven"
                 "eight" "nine" "ten" "eleven" "twelve" "thirteen" "fourteen"
                 "fifteen" "sixteen" "seventeen" "eighteen" "nineteen"))
        (tens '#("" "" "twenty" "thirty" "forty" "fifty" "sixty"
                 "seventy" "eighty" "ninety")))
    (cond
      ((< number 20) (aref ones number))
      ((< number 100)
       (multiple-value-bind (ten one) (floor number 10)
         (cond ((zerop one) (aref tens ten))
               (t (concatenate 'string (aref tens ten) "-" (aref ones one))))))
      (t
       (multiple-value-bind (hundred rest) (floor number 100)
         (concatenate 'string (aref ones hundred) " hundred"
                      (if (zerop rest) ""
                          (concatenate 'string " " (%small-english rest)))))))))

#-miser-no-extended-format
(defun %scale-name (index)
  (let ((names '#("" "thousand" "million" "billion" "trillion" "quadrillion"
                  "quintillion" "sextillion" "septillion" "octillion"
                  "nonillion" "decillion" "undecillion" "duodecillion"
                  "tredecillion" "quattuordecillion" "quindecillion"
                  "sexdecillion" "septendecillion" "octodecillion"
                  "novemdecillion" "vigintillion")))
    (cond ((< index (length names)) (aref names index))
          (t (concatenate 'string (%scale-name (- index (1- (length names))))
                          " " (aref names (1- (length names))))))))

#-miser-no-extended-format
(defun %english (number ordinal-p)
  (unless (integerp number)
    (error 'type-error :datum number :expected-type 'integer))
  (let ((negative-p (minusp number))
        (number (abs number))
        (pieces '())
        (index 0))
    (cond
      ((zerop number) (push "zero" pieces))
      (t
       (loop :until (zerop number)
             :do (multiple-value-bind (quotient part) (floor number 1000)
                   (unless (zerop part)
                     (push (concatenate 'string (%small-english part)
                                        (if (zerop index) ""
                                            (concatenate 'string " " (%scale-name index))))
                           pieces))
                   (setq number quotient)
                   (incf index)))))
    (let ((text (with-output-to-string (stream)
                  (when negative-p (write-string "minus " stream))
                  (loop :for tail :on pieces
                        :do (write-string (car tail) stream)
                            (when (cdr tail) (write-char #\Space stream))))))
      (cond
        ((not ordinal-p) text)
        (t
         (let* ((start (1+ (or (position-if (lambda (c) (find c " -")) text
                                            :from-end t)
                              -1)))
                (word (subseq text start))
                (irregular (cdr (assoc word '(("zero" . "zeroth") ("one" . "first")
                                              ("two" . "second") ("three" . "third")
                                              ("five" . "fifth") ("eight" . "eighth")
                                              ("nine" . "ninth") ("twelve" . "twelfth"))
                                       :test 'string=)))
                (ordinal (cond (irregular irregular)
                               ((char= (char word (1- (length word))) #\y)
                                (concatenate 'string (subseq word 0 (1- (length word)))
                                             "ieth"))
                               (t (concatenate 'string word "th")))))
           (concatenate 'string (subseq text 0 start) ordinal)))))))

#-miser-no-extended-format
(defun %roman (number old-p)
  (unless (and (integerp number) (<= 1 number (if old-p 4999 3999)))
    (error "A Roman numeral is outside its supported positive range: ~S." number))
  (let ((entries (if old-p
                     '((1000 . "M") (500 . "D") (100 . "C") (50 . "L")
                       (10 . "X") (5 . "V") (1 . "I"))
                     '((1000 . "M") (900 . "CM") (500 . "D") (400 . "CD")
                       (100 . "C") (90 . "XC") (50 . "L") (40 . "XL")
                       (10 . "X") (9 . "IX") (5 . "V") (4 . "IV") (1 . "I")))))
    (with-output-to-string (stream)
      (dolist (entry entries)
        (loop :while (>= number (car entry))
              :do (write-string (cdr entry) stream)
                  (decf number (car entry)))))))

;;;; Floating-point output

(defun %decimal (digits point places &optional (minimum-integer 1))
  (let ((length (length digits)))
    (with-output-to-string (stream)
      (dotimes (i (max 0 (- minimum-integer (max point 0))))
        (write-char #\0 stream))
      (dotimes (i (max point 0))
        (write-char (if (< i length) (char digits i) #\0) stream))
      (write-char #\. stream)
      (dotimes (i places)
        (let ((index (+ point i)))
          (write-char (if (<= 0 index (1- length)) (char digits index) #\0) stream))))))

(defun %sign (number atsign-p)
  (cond ((digits:negative-p number) "-")
        (atsign-p "+")
        (t "")))

(defun %real (number)
  (cond ((floatp number) number)
        (t (float number 1.0f0))))

(defun %float-field (text width overflow padchar &optional forced-overflow-p)
  (cond
    ((and width overflow (or forced-overflow-p (> (length text) width)))
     (%repeat-character overflow width))
    (t
     (when width (%repeat-character padchar (max 0 (- width (length text)))))
     (%emit text))))

#-miser-no-extended-format
(defun %omit-leading-zero (text width)
  (let ((start (if (find (char text 0) "+-") 1 0)))
    (cond ((and width (> (length text) width)
                (< (1+ start) (length text))
                (char= (char text start) #\0) (char= (char text (1+ start)) #\.))
           (concatenate 'string (subseq text 0 start) (subseq text (1+ start))))
          (t text))))

(defun %fixed-text (number width places scale atsign-p)
  (let ((sign (%sign number atsign-p))
        (free-p (null places)))
    (flet ((text (digits point places)
             (let ((body (%decimal digits point places)))
               (when free-p
                 (setq body (string-right-trim "0" body))
                 (when (char= (char body (1- (length body))) #\.)
                   (setq body (concatenate 'string body "0"))))
               (when (and width (> (+ (length sign) (length body)) width)
                          (> (length body) 2)
                          (char= (char body 0) #\0)
                          (char= (char body 1) #\.))
                 (setq body (subseq body 1)))
               (concatenate 'string sign body))))
      (when places
        (return-from %fixed-text
          (multiple-value-bind (rounded point) (digits:fixed-digits number (+ places scale))
            (text rounded (+ point scale) places))))
      (multiple-value-bind (short point) (digits:shortest-digits (%real (abs number)))
        (let* ((point (+ point scale))
               (places (max 1 (- (length short) point)))
               (free (text short point places)))
          (when (or (null width) (<= (length free) width))
            (return-from %fixed-text free))
          (setq places (min places (max 0 (- width (length sign) (max 1 point) 1))))
          (loop
            (multiple-value-bind (rounded point) (digits:fixed-digits number (+ places scale))
              (let ((result (text rounded (+ point scale) places)))
                (when (or (zerop places) (<= (length result) width)) (return result))))
            (decf places)))))))

(defun %fixed (number parameters atsign-p)
  (cond
    ((not (realp number)) (%integer number 10 (list (first parameters)) nil atsign-p))
    (t
     (let* ((width (first parameters))
            (places (second parameters))
            (scale (%p parameters 2 0))
            (text (%fixed-text number width places scale atsign-p)))
       (%float-field text width (fourth parameters) (%p parameters 4 #\Space))))))

#-miser-no-extended-format
(defun %exponent-marker (number)
  (cond ((typep number *read-default-float-format*) #\e)
        ((typep number 'single-float) #\f)
        (t #\d)))

#-miser-no-extended-format
(defun %exponential-text (number places exponent-digits scale marker atsign-p)
  (let ((value (%real (abs number))))
    (multiple-value-bind (short point) (digits:shortest-digits value)
      (let* ((free-p (null places))
             (exponent (- point scale))
             (minimum (if (plusp scale) (1- scale) (1+ (- scale))))
             (bad-scale-p (and places (< places minimum)))
             (places (max minimum
                          (or places (if (plusp scale)
                                         (max scale (1- (length short)))
                                         (- (length short) scale)))))
             (fractional (if (plusp scale) (- places scale -1) places))
             (rounding-places (- fractional exponent)))
        (multiple-value-bind (rounded rounded-point)
            (cond (free-p (values short point))
                  (t (digits:fixed-digits number rounding-places)))
          (let ((mantissa-point (- rounded-point exponent)))
            (when (and (not (zerop value)) (> mantissa-point scale))
              (incf exponent)
              (setq rounding-places (1- rounding-places))
              (multiple-value-bind (new-digits new-point)
                  (digits:fixed-digits number rounding-places)
                (setq rounded new-digits mantissa-point (- new-point exponent))))
            (let* ((body (%decimal rounded mantissa-point fractional))
                   (exponent-text (digits:unsigned-digits (abs exponent) 10)))
              (values
               (concatenate 'string (%sign number atsign-p) body (string marker)
                            (if (minusp exponent) "-" "+")
                            (make-string (max 0 (- (or exponent-digits 0)
                                                   (length exponent-text)))
                                         :initial-element #\0)
                            exponent-text)
               (or bad-scale-p
                   (and exponent-digits (> (length exponent-text) exponent-digits)))))))))))

#-miser-no-extended-format
(defun %exponential (number parameters atsign-p)
  (cond
    ((not (realp number)) (%integer number 10 (list (first parameters)) nil atsign-p))
    (t
     (let* ((width (first parameters))
            (places (second parameters))
            (exponent-digits (third parameters))
            (scale (%p parameters 3 1))
            (marker (%p parameters 6 (%exponent-marker (%real number)))))
       (multiple-value-bind (text overflow-p)
           (%exponential-text number places exponent-digits scale marker atsign-p)
         (setq text (%omit-leading-zero text width))
         (when (and width (null places) (> (length text) width))
           (let ((reduction (- (length text) width)))
             (multiple-value-bind (short point) (digits:shortest-digits (%real (abs number)))
               (declare (ignore point))
               (multiple-value-bind (new-text new-overflow-p)
                   (%exponential-text number
                                      (max 0 (- (max 1 (1- (length short))) reduction))
                                      exponent-digits scale marker atsign-p)
                 (setq text (%omit-leading-zero new-text width) overflow-p new-overflow-p)))))
         (%float-field text width (fifth parameters) (%p parameters 5 #\Space) overflow-p))))))

#-miser-no-extended-format
(defun %general (number parameters atsign-p)
  (cond
    ((not (realp number)) (%integer number 10 (list (first parameters)) nil atsign-p))
    (t
     (multiple-value-bind (short point) (digits:shortest-digits (%real (abs number)))
       (let* ((places (%p parameters 1 (max (length short) (min point 7))))
              (fractional (- places point))
              (exponent-width (if (third parameters) (+ 2 (third parameters)) 4)))
         (cond
           ((<= 0 fractional places)
            (%fixed number (list (and (first parameters) (- (first parameters) exponent-width))
                                 fractional 0 (fifth parameters) (%p parameters 5 #\Space))
                    atsign-p)
            (%repeat-character #\Space exponent-width))
           (t (%exponential number parameters atsign-p))))))))

#-miser-no-extended-format
(defun %monetary (number parameters colon-p atsign-p)
  (cond
    ((not (realp number)) (%integer number 10 (list (third parameters)) nil atsign-p))
    (t
     (let ((places (%p parameters 0 2))
           (minimum (%p parameters 1 1))
           (width (%p parameters 2 0))
           (padchar (%p parameters 3 #\Space)))
       (multiple-value-bind (rounded point) (digits:fixed-digits number places)
         (let* ((body (%decimal rounded point places minimum))
                (sign (%sign number atsign-p))
                (padding (max 0 (- width (length body) (length sign)))))
           (when colon-p (%emit sign))
           (%repeat-character padchar padding)
           (unless colon-p (%emit sign))
           (%emit body)))))))

;;;; Recursive control

(defun %interpret (control)
  (cond ((stringp control) (%execute (%parse control)))
        ((functionp control)
         (%consume-remaining
          #+miser-no-extended-format (apply control *stream* *arguments*)
          #-miser-no-extended-format
          (%call-with-output (lambda (stream) (apply control stream *arguments*)))))
        (t (error 'type-error :datum control :expected-type '(or string function)))))

#-miser-no-extended-format
(defun %conditional (node parameters)
  (let* ((data (fifth node))
         (segments (first data))
         (separators (second data))
         (colon-p (third node))
         (atsign-p (fourth node)))
    (when (and colon-p atsign-p)
      (error "A FORMAT conditional cannot have both modifiers."))
    (cond
      (atsign-p
       (when (%argument)
         (%move (1- *argument-index*))
         (%execute (first segments))))
      (colon-p (%execute (nth (if (%argument) 1 0) segments)))
      (t
       (let* ((index (or (first parameters) (%argument)))
              (default-p (and separators (third (car (last separators)))))
              (limit (if default-p (1- (length segments)) (length segments))))
         (cond ((and (integerp index) (<= 0 index) (< index limit))
                (%execute (nth index segments)))
               (default-p (%execute (car (last segments))))))))))

#-miser-no-extended-format
(defun %iteration (node parameters)
  (let* ((body (first (first (fifth node))))
         (control (and (null body) (%argument)))
         (atsign-p (fourth node))
         (colon-p (third node))
         (arguments (cond (atsign-p *arguments*) (t (%argument))))
         (maximum (first parameters))
         (force-p (third (third (fifth node))))
         (*sublist-iteration-p* colon-p))
    (multiple-value-bind (remaining consumed)
        (%call-with-arguments
         arguments
         (lambda ()
           (let ((*iteration-exit* *escape*)
                 (count 0))
             (loop
               (when (or (and maximum (>= count maximum))
                         (and (null *arguments*) (not (and force-p (zerop count)))))
                 (return))
               (cond
                 (colon-p
                  (let* ((sublist (and *arguments* (%argument)))
                         (*outer-arguments* *arguments*))
                    (%call-with-arguments
                     sublist (lambda () (cond (control (%interpret control))
                                              (t (%execute body)))))))
                 (control (%interpret control))
                 (t (%execute body)))
               (incf count))))
         (and atsign-p *logical-state*)
         (if atsign-p (+ *logical-base-index* *argument-index*) 0))
      (when atsign-p (%adopt-remaining remaining consumed)))))

#-miser-no-extended-format
(defun %escape (parameters colon-p atsign-p)
  (when atsign-p (error "An at-sign is not valid on FORMAT escape-upward."))
  (when (and colon-p (not *sublist-iteration-p*))
    (error "A colon escape-upward requires a sublist iteration."))
  (let ((exit-p
          (cond
            ((third parameters) (<= (first parameters) (second parameters) (third parameters)))
            ((second parameters) (eql (first parameters) (second parameters)))
            ((first parameters) (eql (first parameters) 0))
            (t (null (if colon-p *outer-arguments* *arguments*))))))
    (when exit-p (throw (if colon-p *iteration-exit* *escape*) nil))))

#-miser-no-extended-format
(defun %case-conversion (node)
  (let* ((stream (make-string-output-stream))
         (destination *stream*))
    (unwind-protect
         (let ((*stream* stream) (*column* *column*))
           (%execute (first (first (fifth node)))))
      (let* ((text (get-output-stream-string stream))
             (text (cond ((and (third node) (fourth node)) (string-upcase text))
                         ((third node) (string-capitalize text))
                         (t (string-downcase text))))
             (*stream* destination))
        (when (and (fourth node) (not (third node)))
          (let ((first (position-if 'alphanumericp text)))
            (when first
              (setf (char text first) (char-upcase (char text first))))))
        (%emit text)))))

;;;; Layout and logical blocks

#-miser-no-extended-format
(defun %justification (node parameters)
  (let* ((data (fifth node))
         (segments (first data))
         (separators (second data))
         (prefix-p (and separators (third (first separators))))
         (prefix "")
         (prefix-parameters nil)
         (pieces '())
         (*escape* (list nil)))
    (catch *escape*
      (loop :for segment :in segments
            :for index :from 0
            :do (let ((text (%capture segment)))
                  (cond ((and prefix-p (zerop index))
                         (setq prefix text prefix-parameters (%parameters (first separators))))
                        (t (push text pieces))))))
    (setq pieces (nreverse pieces))
    (let* ((left-p (or (third node) (and (= (length pieces) 1) (not (fourth node)))))
           (right-p (fourth node))
           (gaps (+ (max 0 (1- (length pieces))) (if (third node) 1 0) (if right-p 1 0)))
           (total (reduce '+ pieces :key 'length :initial-value 0))
           (mincol (%p parameters 0 0))
           (colinc (%p parameters 1 1))
           (required (+ total (* gaps (%p parameters 2 0))))
           (gaps (max 1 gaps))
           (width (+ mincol (* colinc (max 0 (ceiling (- required mincol) colinc)))))
           (padding (- width total))
           (padchar (%p parameters 3 #\Space))
           (column (or (%stream-column *stream*) *column*)))
      (when (and prefix-p (> (+ column width (%p prefix-parameters 0 0))
                                  (%p prefix-parameters 1
                                      (or (columns:stream-line-length *stream*) 72))))
        (%emit prefix))
      (let ((gap 0))
        (flet ((pad ()
                 (incf gap)
                 (%repeat-character padchar (+ (floor padding gaps)
                                                (if (> gap (- gaps (mod padding gaps))) 1 0)))))
          (when left-p (pad))
          (loop :for tail :on pieces
                :do (%emit (car tail))
                    (when (cdr tail) (pad)))
          (when right-p (pad)))))))

#-(or miser-no-extended-format miser-no-pretty-printer)
(defun %literal-segment (nodes)
  (unless (every 'stringp nodes)
    (error "A FORMAT logical block's prefix and suffix must be literal text."))
  (apply 'concatenate 'string nodes))

#-(or miser-no-extended-format miser-no-pretty-printer)
(defun %fill-literals (nodes)
  (let ((result '()) (after-newline-p nil))
    (dolist (node nodes)
      (cond
        ((stringp node)
         (let ((start 0) (length (length node)))
           (dotimes (i length)
             (when (and (char= (char node i) #\Space)
                        (or (= i (1- length)) (char/= (char node (1+ i)) #\Space)))
               (push (subseq node start (1+ i)) result)
               (unless (and after-newline-p (zerop start)
                            (char= (char node 0) #\Space))
                 (push (list #\_ nil t nil nil) result))
               (setq start (1+ i))))
           (when (< start length) (push (subseq node start) result))
           (unless (zerop length) (setq after-newline-p nil))))
        (t
         ;; A nested logical block owns its own fill policy.
         (when (find (first node) "([{")
           (let ((copy (copy-list node))
                 (data (fifth node)))
             (setf (fifth copy) (cons (mapcar '%fill-literals (first data)) (rest data)))
             (setq node copy)))
         (push node result)
         (setq after-newline-p (char= (first node) #\Newline)))))
    (nreverse result)))

#-(or miser-no-extended-format miser-no-pretty-printer)
(defun %logical-block (node)
  (let* ((data (fifth node))
         (segments (first data))
         (count (length segments))
         (colon-p (third node))
         (atsign-p (fourth node))
         (prefix (cond ((> count 1) (%literal-segment (first segments)))
                       (colon-p "(")
                       (t "")))
         (suffix (cond ((> count 2) (%literal-segment (third segments)))
                       (colon-p ")")
                       (t "")))
         (body (if (> count 1) (second segments) (first segments)))
         (per-line-p (and (second data) (fourth (first (second data)))))
         (object (cond (atsign-p *arguments*) (t (%argument)))))
    (when (> count 3) (error "Too many segments in a FORMAT logical block."))
    (when (fourth (third data)) (setq body (%fill-literals body)))
    (pp:call-with-logical-block
     *stream* object
     (lambda (stream state)
       (let ((*stream* stream))
         (%call-with-arguments object (lambda () (%execute body)) state)))
     :prefix prefix :suffix suffix :per-line-prefix-p per-line-p)
    (when atsign-p
      (loop :while *arguments* :do (%argument)))))

(defun %tab (parameters colon-p atsign-p)
  (let ((column (%p parameters 0 1))
        (increment (%p parameters 1 1))
        (kind (cond (colon-p (if atsign-p ':section-relative ':section))
                    (atsign-p ':line-relative)
                    (t ':line))))
    #-miser-no-pretty-printer
    (when (or colon-p (pp:pretty-stream-p *stream*))
      (return-from %tab (pp:pprint-tab kind column increment *stream*)))
    (%repeat-character #\Space (columns:tab-width kind column increment *column* 0))))

#-miser-no-extended-format
(defun %user-function (name)
  (let* ((name (string-upcase name))
         (colon (position #\: name))
         (package (if colon (find-package (subseq name 0 colon))
                      (find-package "COMMON-LISP-USER")))
         (start (cond ((null colon) 0)
                      ((and (< (1+ colon) (length name))
                            (char= (char name (1+ colon)) #\:)) (+ colon 2))
                      (t (1+ colon))))
         (symbol (and package (find-symbol (subseq name start) package))))
    (unless (and symbol (fboundp symbol))
      (error "Undefined FORMAT function ~S." name))
    symbol))

#-(or miser-no-extended-format miser-no-pretty-printer)
(defun %write-object (object colon-p atsign-p)
  (let ((*print-pretty* (or colon-p *print-pretty*))
        (*print-level* (if atsign-p nil *print-level*))
        (*print-length* (if atsign-p nil *print-length*)))
    (%call-with-output (lambda (stream) (pp:write-object object stream)))))

;;;; Directive dispatch

(defun %execute-directive (node)
  (let* ((character (first node))
         (parameters (%parameters node))
         (colon-p (third node))
         (atsign-p (fourth node)))
    (case character
      ((#\A #\S)
       (%field (%object-text (%argument) (char= character #\S) colon-p) parameters atsign-p))
      ((#\D #\B #\O #\X)
       (%integer (%argument) (case character ((#\B) 2) ((#\O) 8) ((#\X) 16)
                                  (otherwise 10))
                 parameters colon-p atsign-p))
      ((#\C)
       (let ((character (%argument)))
         (cond ((and atsign-p (not colon-p))
                (%emit (let ((*print-escape* t) (*print-readably* nil))
                         (write-to-string character))))
               (colon-p
                (%emit (if (and (graphic-char-p character) (not (char= character #\Space)))
                           (string character)
                           (or (char-name character) (string character)))))
               (t (%emit (string character))))))
      ((#\F) (%fixed (%argument) parameters atsign-p))
      ((#\%) (%repeat-character #\Newline (%p parameters 0 1)))
      ((#\&)
       (let ((count (%p parameters 0 1)))
         (when (plusp count)
           (fresh-line *stream*)
           (setq *column* 0)
           (%repeat-character #\Newline (1- count)))))
      ((#\|) (%repeat-character #\Page (%p parameters 0 1)))
      ((#\~) (%repeat-character #\~ (%p parameters 0 1)))
      ((#\Newline) (when atsign-p (%emit (string #\Newline))))
      ((#\T) (%tab parameters colon-p atsign-p))
      (otherwise
       #+miser-no-extended-format (error "Unsupported FORMAT directive: ~C." character)
       #-miser-no-extended-format (%execute-extended-directive node parameters)))))

#-miser-no-extended-format
(defun %execute-extended-directive (node parameters)
  (let ((character (first node))
        (colon-p (third node))
        (atsign-p (fourth node)))
    (case character
      ((#\R)
       (let ((number (%argument)))
         (cond ((first parameters)
                (%integer number (first parameters) (cdr parameters) colon-p atsign-p))
               (atsign-p (%emit (%roman number colon-p)))
               (t (%emit (%english number colon-p))))))
      ((#\P)
       (when colon-p (%move (1- *argument-index*)))
       (let ((one-p (eql (%argument) 1)))
         (%emit (cond (atsign-p (if one-p "y" "ies"))
                      (one-p "")
                      (t "s")))))
      ((#\E) (%exponential (%argument) parameters atsign-p))
      ((#\G) (%general (%argument) parameters atsign-p))
      ((#\$) (%monetary (%argument) parameters colon-p atsign-p))
      ((#\*)
       (%move (cond (atsign-p (%p parameters 0 0))
                    (colon-p (- *argument-index* (%p parameters 0 1)))
                    (t (+ *argument-index* (%p parameters 0 1))))))
      ((#\?)
       (let* ((control (%argument))
              (arguments (cond (atsign-p *arguments*) (t (%argument)))))
         (multiple-value-bind (remaining consumed)
             (%call-with-arguments arguments (lambda () (%interpret control))
                                   (and atsign-p *logical-state*)
                                   (if atsign-p (+ *logical-base-index* *argument-index*) 0))
           (when atsign-p (%adopt-remaining remaining consumed)))))
      ((#\() (%case-conversion node))
      ((#\[) (%conditional node parameters))
      ((#\{) (%iteration node parameters))
      ((#\<)
       (cond #-miser-no-pretty-printer
             ((third (third (fifth node))) (%logical-block node))
             (t (%justification node parameters))))
      ((#\^) (%escape parameters colon-p atsign-p))
      ((#\/)
       (let ((function (%user-function (fifth node)))
             (argument (%argument)))
         (%call-with-output
          (lambda (stream) (apply function stream argument colon-p atsign-p parameters)))))
      #-miser-no-pretty-printer
      ((#\W) (%write-object (%argument) colon-p atsign-p))
      #-miser-no-pretty-printer
      ((#\_)
       (pp:pprint-newline (cond ((and colon-p atsign-p) ':mandatory)
                                (colon-p ':fill)
                                (atsign-p ':miser)
                                (t ':linear))
                          *stream*))
      #-miser-no-pretty-printer
      ((#\I) (pp:pprint-indent (if colon-p ':current ':block) (%p parameters 0 0) *stream*))
      (otherwise (error "Unknown FORMAT directive: ~C." character)))))

(defun %execute (nodes)
  (dolist (node nodes)
    (cond ((stringp node) (%emit node))
          (t (%execute-directive node)))))

(defun %call-with-format (stream arguments function)
  (let ((*stream* stream)
        (*column* (or (%stream-column stream) 0)))
    #+miser-no-extended-format
    (let ((*arguments* arguments))
      (funcall function)
      *arguments*)
    #-miser-no-extended-format
    (let ((*iteration-exit* nil)
          (*sublist-iteration-p* nil)
          (*outer-arguments* nil))
      (%call-with-arguments arguments function))))

(defun %format (stream control arguments &optional formatter-p)
  (cond (formatter-p (apply control stream arguments))
        (t (flet ((run () (%interpret control)))
             (declare (miser-internal/kernel/primitives:%trusted-dynamic-extent #'run))
             (%call-with-format stream arguments #'run)))))

(defun %format-destination (destination control arguments &optional formatter-p)
  (cond
    ((null destination)
     (with-output-to-string (stream)
       (%format stream control arguments formatter-p)))
    ((stringp destination)
     (unless (array-has-fill-pointer-p destination)
       (error "A FORMAT string destination must have a fill pointer."))
     ;; The stream starts at the column where the string's contents end.
     (with-output-to-string (stream destination)
       (%format stream control arguments formatter-p))
     nil)
    (t
     (%format (if (eq destination t) *standard-output* destination)
              control arguments formatter-p)
     nil)))

(defun #+miser-xc-host format #-miser-xc-host cl:format (destination control &rest arguments)
  "Format CONTROL with ARGUMENTS, writing to DESTINATION as in CL:FORMAT.
NIL returns a new string, T writes to *STANDARD-OUTPUT*, a string with a
fill pointer is extended, and a stream is written directly."
  (%format-destination destination control arguments))

(defun %compiled-node (node)
  (cond
    ((stringp node) `(%emit ,node))
    ((find (first node) "ASDBOX")
     (let ((parameters (gensym "PARAMETERS"))
           (character (first node))
           (colon-p (third node))
           (atsign-p (fourth node)))
       `(let ((,parameters ,(and (second node) `(%parameters ',node))))
          ,(cond
             ((find character "AS")
              `(%field (%object-text (%argument) ,(char= character #\S) ,colon-p)
                       ,parameters ,atsign-p))
             (t `(%integer (%argument)
                           ,(case character ((#\B) 2) ((#\O) 8) ((#\X) 16)
                                  (otherwise 10))
                           ,parameters ,colon-p ,atsign-p))))))
    (t `(%execute-directive ',node))))

(defun %formatter (control &optional dx-arguments-p)
  (unless (stringp control) (error "FORMATTER requires a literal control string."))
  (let ((forms (mapcar '%compiled-node (%parse control))))
    (cond (dx-arguments-p
           `(lambda (stream &rest arguments)
              (declare (miser-internal/kernel/primitives:%trusted-dynamic-extent arguments))
              (%call-with-format stream arguments (lambda () ,@forms))
              nil))
          (t
           `(lambda (stream &rest arguments)
              (values (%call-with-format stream arguments (lambda () ,@forms))))))))

(defun %format-expansion (form arguments)
  (cond
    ((and (consp arguments) (consp (cdr arguments)) (stringp (second arguments)))
     (handler-case
         (let* ((dest (first arguments))
                (control (second arguments))
                (args (cddr arguments))
                (dx-p (and args
                           (not (position #\? control))
                           (not (position #\< control))
                           (not (position #\{ control))))
                (formatter (%formatter control dx-p)))
           (cond (dx-p
                  (let ((dest-var (gensym "DEST"))
                        (temps (mapcar (lambda (a) (declare (ignore a)) (gensym "ARG")) args))
                        (list-var (gensym "ARGS")))
                    `(let ((,dest-var ,dest)
                           ,@(mapcar #'list temps args))
                       (let ((,list-var (list ,@temps)))
                         (declare (miser-internal/kernel/primitives:%trusted-dynamic-extent ,list-var))
                         (%format-destination ,dest-var ,formatter ,list-var t)))))
                 (t `(%format-destination ,dest ,formatter (list ,@args) t))))
       (simple-error ()
         ;; Leave malformed controls to signal when FORMAT is executed.
         form)))
    (t form)))

#+miser-xc-host
(defmacro formatter (control)
  "Compile literal CONTROL into a function returning its unused arguments."
  (%formatter control))

(defmacro cl:formatter (control)
  "Return a formatting function for the constant control string CONTROL."
  (%formatter control))

(define-compiler-macro cl:format (&whole form &rest arguments)
  (%format-expansion form arguments))
