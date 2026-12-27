(defpackage #:miser-internal/kernel/character-names
  (:use #:cl)
  (:export #:code-name #:name-code)
  (:documentation
   "The names of characters, which CHAR-NAME, NAME-CHAR, and the reader's #\\
share. The cross-compiler reads #\\ with them in the host, so they are
written in portable Common Lisp.

A named character has the first of its names in *NAMES*, and any of them
names it, ignoring case. Uxxxx and U+xxxx, where xxxx is a code in
hexadecimal, name any character."))

(in-package #:miser-internal/kernel/character-names)

;; CLHS 13.1.7 requires Newline and Space. Backspace, Tab, Linefeed, Page,
;; Return, and Rubout are semi-standard. All other names, including the
;; hexadecimal forms Uxxxx and U+xxxx, are Miser extensions.
(defparameter *names*
  '((0 "Nul" "Null") (7 "Bell" "Bel") (8 "Backspace" "Bs") (9 "Tab")
    (10 "Newline" "Linefeed" "Lf") (11 "Vt") (12 "Page" "Ff") (13 "Return" "Cr")
    (27 "Escape" "Esc") (32 "Space" "Sp") (127 "Rubout" "Delete" "Del")
    (160 "No-break_space"))
  "The codes of the named characters, each with its names.")

(defun code-name (code)
  "Return the name of the character whose code is CODE, or NIL."
  (second (assoc code *names*)))

(defun name-code (name)
  "Return the code of the character that the string NAME names, or NIL."
  (let ((entry (find-if (lambda (entry) (member name (rest entry) :test 'string-equal))
                        *names*))
        (start (and (> (length name) 1)
                    (char-equal (char name 0) #\U)
                    (cond ((char= (char name 1) #\+) 2)
                          (t 1)))))
    (cond (entry (first entry))
          ((and start (< start (length name)))
           (let ((code 0))
             (do ((index start (1+ index)))
                 ((= index (length name)) (and (< code char-code-limit) code))
               (let* ((char (char name index))
                      (digit (and (< (char-code char) 128) (digit-char-p char 16))))
                 (unless digit
                   (return nil))
                 (setq code (+ (* code 16) digit))))))
          (t nil))))
