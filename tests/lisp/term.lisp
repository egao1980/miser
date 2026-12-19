(defpackage #:miser-internal/tests/lisp/term
  (:use #:cl #:miser-internal/tests/lisp/harness)
  (:local-nicknames (#:ext #:miser-ext))
  (:documentation
   "Tests of MISER-TERM as a loadable module via REQUIRE: pre-require absence,
idempotent REQUIRE, package locking, symbol ownership and docstrings, display
widths, and non-interactive terminal queries."))

(in-package #:miser-internal/tests/lisp/term)

(defun %eval-term-forms (source)
  (require ':miser-term)
  (let* ((pkg (or (find-package "MISER-INTERNAL/TESTS/LISP/TERM-RUNTIME")
                  (let ((p (make-package "MISER-INTERNAL/TESTS/LISP/TERM-RUNTIME"
                                         :use '("COMMON-LISP" "MISER-INTERNAL/TESTS/LISP/HARNESS"))))
                    (ext:add-package-local-nickname "TERM" (find-package "MISER-TERM") p)
                    p)))
         (*package* pkg))
    (with-input-from-string (stream source)
      (loop
        (let ((form (read stream nil stream)))
          (when (eq form stream)
            (return))
          (eval form))))))

(deftest term-module-loading
  (check (null (find-package "MISER-TERM")))
  (check (require "miser-term"))
  (let ((package (find-package "MISER-TERM"))
        (tape (probe-file "build/modules/miser-term.tape"))
        (strays '())
        (missing-docs '()))
    (check (packagep package))
    (check (null (require "miser-term")))
    (check (null (require "MISER-TERM")))
    (check (null (require ':miser-term)))
    (check (ext:package-locked-p package))
    (when tape
      (check (load tape))
      (check (ext:package-locked-p package)))
    (check (stringp (documentation package t)))
    (do-external-symbols (symbol package)
      (unless (eq (symbol-package symbol) package)
        (push symbol strays))
      (when (and (fboundp symbol) (not (stringp (documentation symbol 'function))))
        (push symbol missing-docs)))
    (check (null strays))
    (check (null missing-docs))))

(deftest term-display-widths-and-queries
  (%eval-term-forms "
    ;; ASCII and control characters
    (check (eql (term:char-display-width #\\a) 1))
    (check (eql (term:char-display-width #\\Space) 1))
    (check (eql (term:char-display-width (code-char 0)) 0))
    (check (eql (term:char-display-width (code-char 27)) 0))
    (check (eql (term:char-display-width (code-char #x7F)) 0))
    (check (eql (term:char-display-width (code-char #x80)) 0))
    (check (eql (term:char-display-width (code-char #x9F)) 0))
    (check (eql (term:char-display-width (code-char #x034F)) 0))
    (check (eql (term:char-display-width (code-char #x200B)) 0))
    (check (eql (term:char-display-width (code-char #xFE0F)) 0))
    (check (not (term:combining-char-p #\\a)))
    (check (not (term:combining-char-p (code-char #x034F))))
    (check (not (term:combining-char-p (code-char #x05C8))))
    (check (not (term:combining-char-p (code-char #x1ACF))))
    ;; Combining diacritical mark (U+0301 COMBINING ACUTE ACCENT)
    (check (term:combining-char-p (code-char #x0301)))
    (check (eql (term:char-display-width (code-char #x0301)) 0))
    ;; East Asian Wide (CJK U+4E2D) and Fullwidth (U+FF21) and Emoji (U+1F600)
    (check (eql (term:char-display-width (code-char #x4E2D)) 2))
    (check (eql (term:char-display-width (code-char #xFF21)) 2))
    (check (eql (term:char-display-width (code-char #x1F600)) 2))
    ;; Greek lambda / math symbols (narrow = 1)
    (check (eql (term:char-display-width (code-char #x03BB)) 1))
    (check (eql (term:char-display-width (code-char #x2192)) 1))
    ;; String display width with combining + wide + bounds
    (let ((s (concatenate 'string \"a\" (string (code-char #x0301)) (string (code-char #x4E2D)) \"b\")))
      (check (eql (term:string-display-width s) 4))
      (check (eql (term:string-display-width s :start 2 :end 3) 2)))
    ;; Idempotent disable-raw-mode when not active
    (check (term:disable-raw-mode))
    ;; terminal-p on non-file string stream
    (with-input-from-string (in \"x\")
      (check (not (term:terminal-p in))))
    ;; terminal-size returns either (integer, integer) or (nil, nil)
    (multiple-value-bind (rows cols) (term:terminal-size)
      (check (or (and (null rows) (null cols))
                 (and (integerp rows) (> rows 0) (integerp cols) (> cols 0)))))
    ;; Zero-length slice returns (values 0 :data) immediately, never :eof.
    (let ((buf (make-array 4 :element-type '(unsigned-byte 8))))
      (check (equal (multiple-value-list (term:read-bytes buf :end 0 :timeout 0)) '(0 :data)))
      (check (equal (multiple-value-list (term:read-bytes buf :start 2 :end 2 :timeout 0)) '(0 :data))))
    ;; read-bytes argument validation
    (check (handler-case (progn (term:read-bytes \"not-u8\") nil)
             (type-error () t)))
    (check (handler-case (progn (term:read-bytes (make-array 4 :element-type '(unsigned-byte 8))
                                                 :timeout -1)
                                nil)
             (type-error () t)))
  "))
