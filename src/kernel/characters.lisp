(defpackage #:miser-internal/kernel/characters
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/kernel/strings #:string-from-list)
  (:import-from #:miser-internal/kernel/character-names #:code-name #:name-code)
  (:documentation
   "Characters (chapter 13 of the standard). A character is an immediate whose
code is a Unicode code point, surrogates included; CHAR-CODE-LIMIT is #x110000.

Case and alphabetic properties are those of Latin-1 for now: the characters
below 256 have their Unicode case mappings, and the others are neither
alphabetic nor cased until Miser has Unicode tables."))

(in-package #:miser-internal/kernel/characters)

(defconstant char-code-limit #x110000
  "One more than the largest character code.")

(defun char-code (character) "Return the code of CHARACTER." (char-code character))
(defun code-char (code) "Return the character whose code is CODE." (code-char code))
(defun char-int (character) "Return the code of CHARACTER." (char-code character))
(defun characterp (object) "True if OBJECT is a character." (characterp object))

(defun character (designator)
  "Return the character that DESIGNATOR, a character, a string of one character,
or a symbol whose name is one, designates."
  (cond ((characterp designator) designator)
        ((and (stringp designator) (= (length designator) 1)) (char designator 0))
        ((and (symbolp designator) (= (%header-info (symbol-name designator)) 1))
         (schar (symbol-name designator) 0))
        (t (error 'type-error :datum designator :expected-type 'character))))

;;;; Case

(defun %upper-code-p (code)
  (or (<= 65 code 90)
      (and (<= #xC0 code #xDE) (/= code #xD7))))

(defun %lower-code-p (code)
  (or (<= 97 code 122)
      (and (<= #xE0 code #xFF) (/= code #xF7))
      (= code #xB5)))

(defun upper-case-p (character)
  "True if CHARACTER is an uppercase character."
  (%upper-code-p (char-code character)))

(defun lower-case-p (character)
  "True if CHARACTER is a lowercase character with an uppercase counterpart."
  (let ((code (char-code character)))
    (and (%lower-code-p code) (/= code #xB5) (/= code #xFF))))

(defun both-case-p (character)
  "True if CHARACTER has a counterpart of the other case."
  (or (upper-case-p character) (lower-case-p character)))

(defun char-upcase (character)
  "Return the uppercase counterpart of CHARACTER, or CHARACTER."
  (let ((code (char-code character)))
    (cond ((<= 97 code 122) (code-char (- code 32)))
          ((and (<= #xE0 code #xFE) (/= code #xF7)) (code-char (- code 32)))
          (t character))))

(defun char-downcase (character)
  "Return the lowercase counterpart of CHARACTER, or CHARACTER."
  (let ((code (char-code character)))
    (cond ((<= 65 code 90) (code-char (+ code 32)))
          ((and (<= #xC0 code #xDE) (/= code #xD7)) (code-char (+ code 32)))
          (t character))))

(defun alpha-char-p (character)
  "True if CHARACTER is alphabetic."
  (let ((code (char-code character)))
    (or (%upper-code-p code) (%lower-code-p code) (= code #xAA) (= code #xBA))))

(defun digit-char-p (character &optional (radix 10))
  "Return the weight of CHARACTER as a digit in RADIX, or NIL."
  (let* ((code (char-code character))
         (weight (cond ((<= 48 code 57) (- code 48))
                       ((<= 65 code 90) (- code 55))
                       ((<= 97 code 122) (- code 87))
                       (t 99))))
    (and (< weight radix) weight)))

(defun alphanumericp (character)
  "True if CHARACTER is alphabetic or a decimal digit."
  (or (alpha-char-p character) (and (digit-char-p character) t)))

(defun digit-char (weight &optional (radix 10))
  "Return the character that is the digit WEIGHT in RADIX, or NIL."
  (cond ((not (< -1 weight radix)) nil)
        ((< weight 10) (code-char (+ weight 48)))
        (t (code-char (+ weight 55)))))

(defun graphic-char-p (character)
  "True if CHARACTER is a graphic character: not a control character."
  (let ((code (char-code character)))
    (or (<= 32 code 126) (> code 159))))

(defun standard-char-p (character)
  "True if CHARACTER is one of the 96 standard characters."
  (let ((code (char-code character)))
    (or (<= 32 code 126) (= code 10))))

;;;; Comparison

(defun %codes-satisfy-p (predicate characters key)
  "True if every adjacent pair of CHARACTERS, mapped by KEY, satisfies PREDICATE."
  (let ((previous (funcall key (car characters))))
    (dolist (character (cdr characters) t)
      (let ((code (funcall key character)))
        (unless (funcall predicate previous code)
          (return nil))
        (setq previous code)))))

(defun %code (character)
  (char-code character))

(defun %folded-code (character)
  (char-code (char-upcase character)))

(defun %all-different-p (characters key)
  (do ((tail characters (cdr tail)))
      ((null tail) t)
    (let ((code (funcall key (car tail))))
      (dolist (other (cdr tail))
        (when (= code (funcall key other))
          (return-from %all-different-p nil))))))

(defun %less (a b) (< a b))
(defun %greater (a b) (> a b))
(defun %less-equal (a b) (<= a b))
(defun %greater-equal (a b) (>= a b))
(defun %equal (a b) (= a b))

(macrolet ((define-comparison (name predicate key documentation)
             `(defun ,name (character &rest characters)
                ,documentation
                (declare (%trusted-dynamic-extent characters))
                (let ((all (cons character characters)))
                  (declare (%trusted-dynamic-extent all))
                  (%codes-satisfy-p ',predicate all ',key)))))
  (define-comparison char= %equal %code "True if the characters are all the same.")
  (define-comparison char< %less %code "True if the codes of the characters increase.")
  (define-comparison char> %greater %code "True if the codes of the characters decrease.")
  (define-comparison char<= %less-equal %code
    "True if the codes of the characters do not decrease.")
  (define-comparison char>= %greater-equal %code
    "True if the codes of the characters do not increase.")
  (define-comparison char-equal %equal %folded-code
    "True if the characters are the same, ignoring case.")
  (define-comparison char-lessp %less %folded-code "Like CHAR<, ignoring case.")
  (define-comparison char-greaterp %greater %folded-code "Like CHAR>, ignoring case.")
  (define-comparison char-not-greaterp %less-equal %folded-code "Like CHAR<=, ignoring case.")
  (define-comparison char-not-lessp %greater-equal %folded-code "Like CHAR>=, ignoring case."))

(defun char/= (character &rest characters)
  "True if the characters are all different."
  (declare (%trusted-dynamic-extent characters))
  (let ((all (cons character characters)))
    (declare (%trusted-dynamic-extent all))
    (%all-different-p all '%code)))

(defun char-not-equal (character &rest characters)
  "True if the characters are all different, ignoring case."
  (declare (%trusted-dynamic-extent characters))
  (let ((all (cons character characters)))
    (declare (%trusted-dynamic-extent all))
    (%all-different-p all '%folded-code)))

;;;; Names

(defun char-name (character)
  "Return the name of CHARACTER, or NIL. A control character without a name
has U+ and its code in hexadecimal as its name."
  (let* ((code (char-code character))
         (name (code-name code)))
    (cond (name name)
          ((or (< code 32) (<= 127 code 159))
           (let ((digits '()))
             (loop
               (push (digit-char (rem code 16) 16) digits)
               (setq code (%quotient code 16))
               (when (= code 0)
                 (return)))
             (when (null (cdr digits))
               (push #\0 digits))
             (string-from-list (list* #\U #\+ digits))))
          (t nil))))

(defun name-char (name)
  "Return the character named NAME, a string designator, or NIL."
  (let ((code (name-code (string name))))
    (and code (code-char code))))
