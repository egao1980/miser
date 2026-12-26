;;;; Save a stripped program, and check it in the saved world.
;;;;
;;;; Run as: build/miser tests/stripping.lisp LEVEL FILE [FORMAT]
;;;; then:   build/miser-vm FILE x --y, or FILE x --y if FORMAT is executable
;;;;
;;;; The first command compiles a small plug-in to build/stripping-plugin.tape
;;;; and saves checks to FILE stripped at LEVEL (1, 2, or 3), in FORMAT: world,
;;;; by default, with SAVE-THE-WORLD, or executable, with SAVE-EXECUTABLE; at
;;;; level 3 it drops the package STRIPPING-DROPPED. The stripped program
;;;; checks what a stripped program must still do, what stripping removes
;;;; (including cold-section scrubbing at level 1 and tree-shaking at level 3),
;;;; and that its arguments are x and --y, prints each failed check, and exits
;;;; with status 0 if there was none.

(defpackage #:miser-internal/tests/stripping
  (:use #:cl)
  (:documentation "A program to save stripped of the compiler, and its checks."))

(defpackage #:stripping-shaken
  (:use #:cl)
  (:documentation
   "A class and a method that the stripped program uses, and a class, a method,
a condition type, and an entry of the pretty printer's dispatch table that
nothing refers to but what level 3 makes weak."))

(defpackage #:stripping-dropped
  (:use #:cl)
  (:documentation "A library that the program saved at level 3 drops."))

(in-package #:miser-internal/tests/stripping)

(defclass stripping-shaken::used () ())
(defclass stripping-shaken::unused () ())
(defun %used-p (object) (typep object 'stripping-shaken::used))

;; A negative TYPEP result must not keep an otherwise unused class alive.
(%used-p (make-instance 'stripping-shaken::unused))

(defgeneric stripping-shaken::kind (object))
(defmethod stripping-shaken::kind ((object stripping-shaken::used)) ':used)
(defmethod stripping-shaken::kind ((object stripping-shaken::unused)) ':unused)
(defmethod stripping-shaken::kind ((object (eql ':group)))
  (stripping-shaken::kind ':chained))
(defmethod stripping-shaken::kind ((object (eql ':chained))) ':chained)
(defmethod stripping-shaken::kind ((object (eql 1/2))) ':half)
(defmethod stripping-shaken::kind ((object (eql #\q))) ':char-q)
(defmethod stripping-shaken::kind ((object (eql ':stripping-unused-eql))) ':unused-eql)
(defmethod stripping-shaken::kind ((object (eql (make-symbol "UNREACHABLE")))) ':unreachable)

(defgeneric stripping-shaken::pair-kind (object tag))
(defmethod stripping-shaken::pair-kind ((object stripping-shaken::used) (tag (eql ':group)))
  ':used-group)
(defmethod stripping-shaken::pair-kind ((object stripping-shaken::unused) (tag (eql ':group)))
  ':unused-group)
(defmethod stripping-shaken::pair-kind ((object stripping-shaken::used)
                                        (tag (eql ':stripping-unused-eql)))
  ':used-unused)
(define-condition stripping-shaken::unused-condition (error) ())
(defclass stripping-shaken::unprinted () ())
(set-pprint-dispatch 'stripping-shaken::unprinted
                     (lambda (stream object)
                       (declare (ignore object))
                       (write-string "unprinted" stream)))
(defun stripping-dropped::helper () 42)
(miser-ext:defglobal stripping-dropped::**dropped-global** 1)

(defvar *retained-special* 1
  "A special variable never dynamically bound before stripping.")
(defvar *documented-var* 1 "STRIPPING-VAR-DOC-SENTINEL")
(defun %documented-fn (a b)
  "STRIPPING-FN-DOC-SENTINEL"
  (+ a b))
(defun %zero-arg-fn ()
  "STRIPPING-ZERO-DOC-SENTINEL"
  7)
(defun %override-doc-fn (x) x)
(setf (documentation #'%override-doc-fn 'function) "STRIPPING-OVERRIDE-DOC-SENTINEL")
(defclass documented-class ()
  ((slot :documentation "STRIPPING-SLOT-DOC-SENTINEL"))
  (:documentation "STRIPPING-CLASS-DOC-SENTINEL"))
(define-condition documented-condition (error)
  ((cslot :documentation "STRIPPING-CSLOT-DOC-SENTINEL"))
  (:documentation "STRIPPING-COND-DOC-SENTINEL"))
(defgeneric documented-gf (x)
  (:documentation "STRIPPING-GF-DOC-SENTINEL"))
(defmethod documented-gf ((x integer))
  "STRIPPING-METHOD-DOC-SENTINEL"
  (+ x 1))
(declaim (inline %inline-documented-fn))
(defun %inline-documented-fn (x)
  "STRIPPING-INLINE-DOC-SENTINEL"
  (flet ((local (y)
           "STRIPPING-NESTED-INLINE-DOC-SENTINEL"
           (+ y 1)))
    (local x)))
(defgeneric inline-method-gf (x)
  (:method ((x integer))
    "STRIPPING-OLD-INLINE-METHOD-DOC-SENTINEL"
    x))
(defmethod inline-method-gf ((x integer))
  (+ x 2))
(defparameter *detached-documented-method*
  (let ((method (defmethod documented-gf ((x string))
                  "STRIPPING-DETACHED-METHOD-DOC-SENTINEL"
                  x)))
    (remove-method #'documented-gf method)
    method))
(defclass redefined-doc-slot (miser-mop:standard-direct-slot-definition) ())
(defparameter *redefined-doc-instance*
  (make-instance 'redefined-doc-slot :name 'x :documentation "STRIPPING-REDEFINED-SLOT-DOC"))
(defclass redefined-doc-slot () ())
(defparameter *copied-documented-symbol*
  (copy-symbol 'miser-ext:*module-directories* t))
(defparameter *plist-documented-symbol*
  (let ((sym (make-symbol "PLIST-DOC")))
    (setf (symbol-plist sym) (copy-list (symbol-plist 'miser-ext:*module-directories*)))
    sym))
(defvar *uninterned-source-var* 2)
(defparameter *held-uninterned-source-var* '*uninterned-source-var*)
(unintern '*uninterned-source-var*)
(defun %define-after-strip ()
  (defclass dynamic-after-strip () ())
  (defgeneric dynamic-gf-after-strip (x)))
(define-symbol-macro retained-symbol-macro nil)
(miser-ext:defglobal **retained-global** 42
  "A global variable retained across stripping.")

(define-method-combination wrapped ()
  ((primary ()))
  `(let ((value (call-method ,(first primary) ,(rest primary))))
     value))

(defgeneric wrapped (object)
  (:method-combination wrapped)
  (:documentation "A generic function whose method combination needs the compiler."))

(defmethod wrapped ((object integer))
  (* 2 object))

(defvar *level* nil
  "The level the program was stripped at.")

(defvar *saved-file* nil
  "The path to the saved world file for raw byte checks at level 1.")

(defvar *save-error* nil
  "The error that saving signaled, since stripping removes the compiler that
WRAPPED needs, before it went on.")

(defvar *failures* 0
  "The number of checks that failed.")

(defparameter *plugin*
  '((defpackage #:stripping-plugin (:use #:cl))
    (in-package #:stripping-plugin)
    (defvar *greeting* "Hello" "How to greet.")
    (eval-when (:compile-toplevel :load-toplevel :execute)
      (defstruct point (x 0) (y 0)))
    (defun greet (name) (format nil "~A, ~A!" *greeting* name))
    (defun area (width height)
      (let ((point (make-point :x width :y height)))
        (* (point-x point) (point-y point)))))
  "The forms of a plug-in that the stripped program loads as a tape.")

(defmacro check (form)
  "Count and print a failure unless FORM is true."
  `(unless ,form
     (format t "FAIL ~S~%" ',form)
     (setq *failures* (+ *failures* 1))))

(defun %load-plugin ()
  "Load the plug-in and return what it computes, or the error that loading it
signals."
  (handler-case (progn
                  (load "build/stripping-plugin.tape")
                  (list (funcall (find-symbol "GREET" "STRIPPING-PLUGIN") "world")
                        (funcall (find-symbol "AREA" "STRIPPING-PLUGIN") 6 7)
                        (funcall (find-symbol "LITERAL-X" "STRIPPING-PLUGIN"))))
    (error (condition) condition)))

(defun %instrumented-throw (x)
  (declare (optimize (debug 3)))
  (throw nil (values x (1+ x))))

(defun %instrumented-call (x)
  (declare (optimize (debug 2)))
  (catch nil (step (%instrumented-throw x))))

(defun %remaining-compiler-functions ()
  (let ((functions '()))
    (dolist (package (list-all-packages) functions)
      (let ((name (package-name package)))
        (when (and (eql 0 (search "MISER-INTERNAL/COMPILER/" name))
                   (not (string= name "MISER-INTERNAL/COMPILER/LOAD")))
          (do-symbols (symbol package)
            (when (and (eq (symbol-package symbol) package) (fboundp symbol))
              (push symbol functions))))))))

(defun run-checks ()
  "Run the checks of the stripped program, and exit."
  (check (not (fboundp (gensym))))
  (check (fboundp 'car))
  (check (special-operator-p 'if))
  (check (equal (format nil "~A ~S ~D" "a" ':b 12) "a :B 12"))
  (check (handler-case (car (read-from-string "1")) (type-error () t)))
  (check (handler-case (progn (eval 1) nil) (error () t)))
  (check (handler-case (progn (miser-ext:compile-and-load-string "") nil)
           (simple-error () t)))
  (check (handler-case (progn (miser-ext:macroexpand-all '(list 1)) nil)
           (simple-error () t)))
  (check (not (fboundp 'miser-debug:compute-backtrace)))
  (check (not (fboundp 'miser-debug:set-breakpoint)))
  (check (equal '(7 8) (multiple-value-list (%instrumented-call 7))))
  ;; The code survives both levels, but level 3 deletes RUN-CHECKS's package.
  (check (member '%instrumented-call (miser-ext:function-callees 'run-checks)))
  (check (equal (miser-ext:who-calls '%instrumented-call) (and (= *level* 2) '(run-checks))))
  (check (plusp (length (with-output-to-string (stream)
                          (miser-ext:backtrace :count 1 :stream stream)))))
  (check (search "frame" (with-output-to-string (*standard-output*) (disassemble 'car))))
  (check (equal (miser-sys:program-arguments) '("x" "--y")))
  ;; The program runs with an EXIT restart, which the debugger offers.
  (check (find-restart 'miser-sys:exit))
  (when (= *level* 2)
    (check (equal (%remaining-compiler-functions)
                  '(miser-internal/compiler/compile-file:call-with-compilation-unit))))
  ;; Both expansions still run without the compiler.
  (check (eq (miser-ext:with-compilation-policy ('((debug . 2)))
               (with-compilation-unit () ':unit))
             ':unit))
  ;; The program, saved with its own toplevel function, starts with the system
  ;; packages locked, but not CL-USER or the packages it makes.
  (check (miser-ext:package-locked-p "COMMON-LISP"))
  (check (miser-ext:package-locked-p "MISER-EXT"))
  (check (not (miser-ext:package-locked-p "COMMON-LISP-USER")))
  ;; A public symbol's home is its public package, which outlives the
  ;; implementation package that defines it, which level 3 deletes.
  (check (eq (symbol-package 'miser-ext:package-locked-p) (find-package "MISER-EXT")))
  (check (string= (let ((*package* (find-package "KEYWORD")))
                    (prin1-to-string 'miser-sys:exit))
                  "MISER-SYS:EXIT"))
  ;; Saving worlds and executables is gone.
  (check (handler-case (progn (miser-exe:save-the-world "build/stripped-never") nil)
           (error () t)))
  (check (let ((package (find-package "MISER-INTERNAL/EXT/EXECUTABLES")))
           (or (null package) (not (fboundp (find-symbol "%PE-PROGRAM" package))))))
  ;; Saving said that WRAPPED needs the compiler, which it does.
  (check (typep *save-error* 'miser-exe:world-save-error))
  (check (handler-case (progn (wrapped 21) nil) (error () t)))
  ;; At level 3, a generic function keeps only the methods whose specializers
  ;; something else refers to, such as an EQL specializer's object (or numbers
  ;; and characters, which EQL matches by value), and condition types and the
  ;; pretty printer's entries for classes go with their names.
  (dotimes (i 3)
    (let ((object (make-instance 'stripping-shaken::used)))
      (check (%used-p object))
      (check (eq (stripping-shaken::kind object) ':used))
      (check (eq (stripping-shaken::pair-kind object (first (list ':group))) ':used-group))))
  (check (eq (stripping-shaken::kind (first (list ':group))) ':chained))
  (check (eq (stripping-shaken::kind (/ 1 2)) ':half))
  (check (eq (stripping-shaken::kind (code-char 113)) ':char-q))
  (check (= (length (miser-mop:generic-function-methods #'stripping-shaken::kind))
            (cond ((= *level* 3) 5)
                  (t 8))))
  (check (= (length (miser-mop:generic-function-methods #'stripping-shaken::pair-kind))
            (cond ((= *level* 3) 1)
                  (t 3))))
  (check (eq (null (find-symbol "STRIPPING-UNUSED-EQL" "KEYWORD")) (= *level* 3)))
  (dolist (name '("UNUSED" "UNUSED-CONDITION" "UNPRINTED"))
    (check (eq (null (find-symbol name "STRIPPING-SHAKEN")) (= *level* 3))))
  ;; Level 3 drops the package STRIPPING-DROPPED, and its symbols' definitions.
  (check (eq (null (find-package "STRIPPING-DROPPED")) (= *level* 3)))
  (check (eq (not (fboundp 'stripping-dropped::helper)) (= *level* 3)))
  ;; Retained special, symbol-macro, and global declarations still enforce
  ;; DEFGLOBAL conflicts and protections after stripping.
  (check (handler-case
             (progn (miser-internal/kernel/primitives:%proclaim-global '*retained-special*) nil)
           (error () t)))
  (check (eql (progv '(*retained-special*) '(2) *retained-special*) 2))
  (check (handler-case
             (progn (miser-internal/kernel/primitives:%proclaim-global 'retained-symbol-macro) nil)
           (error () t)))
  (check (eql **retained-global** 42))
  (setf (symbol-plist '**retained-global**) nil)
  (dolist (thunk (list (lambda () (proclaim '(special **retained-global**)))
                       (lambda () (makunbound '**retained-global**))
                       (lambda () (progv '(**retained-global**) '(1) **retained-global**))))
    (check (handler-case (progn (funcall thunk) nil)
             (error () t))))
  ;; Stripping removes interned and uninterned definition sources, docstrings,
  ;; and debug info, and keeps deferred definitions from recreating sources.
  (check (member ':miser-no-documentation *features*))
  (check (member ':miser-no-source-locations *features*))
  (check (member ':miser-no-debug-info *features*))
  (check (null (documentation #'wrapped 'function)))
  (check (null (documentation (find-class 'documented-class) t)))
  (check (equal (multiple-value-list (miser-ext:function-lambda-list '%documented-fn)) '(nil nil)))
  (check (null (miser-ext:definition-source '*retained-special* ':variable)))
  (check (null (miser-ext:definition-source *held-uninterned-source-var* ':variable)))
  (%define-after-strip)
  (check (null (miser-ext:definition-source 'dynamic-after-strip ':class)))
  (check (null (miser-ext:definition-source 'dynamic-gf-after-strip ':generic-function)))
  (let ((plugin (%load-plugin))
        (package (find-package "STRIPPING-PLUGIN")))
    (check (or (null package) (not (miser-ext:package-locked-p package))))
    (cond ((= *level* 2) (check (equal plugin '("Hello, world!" 42 17))))
          (t (check (and (typep plugin 'package-error)
                         (eql 0 (search "MISER-INTERNAL/"
                                        (string (package-error-package plugin)))))))))
  (format t "~D failed checks at level ~D.~%" *failures* *level*)
  (miser-sys:exit :code (cond ((= *failures* 0) 0) (t 1))))

(defun %file-contains-ascii-p (path needle)
  "True if the file at PATH contains the ASCII bytes of NEEDLE."
  (let ((target (make-array (length needle) :element-type '(unsigned-byte 8))))
    (dotimes (i (length needle))
      (setf (aref target i) (char-code (char needle i))))
    (with-open-file (stream path :element-type '(unsigned-byte 8))
      (let* ((size (file-length stream))
             (bytes (make-array size :element-type '(unsigned-byte 8))))
        (read-sequence bytes stream)
        (not (null (search target bytes)))))))

(defun run-checks-level-1 ()
  "Run the checks of a level-1 stripped program, including raw binary leak checks."
  (check (equal (miser-sys:program-arguments) '("x" "--y")))
  (check (member ':miser-no-documentation *features*))
  (check (member ':miser-no-source-locations *features*))
  (check (not (member ':miser-no-debug-info *features*)))
  (check (not (member ':miser-no-compiler *features*)))
  (check (not (member ':miser-no-debugger *features*)))
  (check (not (member ':miser-no-exe *features*)))
  ;; All docstrings are cleared.
  (check (null (documentation 'car 'function)))
  (check (null (documentation #'%documented-fn 'function)))
  (check (null (documentation #'%override-doc-fn 'function)))
  (check (null (documentation '*documented-var* 'variable)))
  (check (null (documentation (find-package "MISER-INTERNAL/TESTS/STRIPPING") t)))
  (check (null (documentation (find-class 'documented-class) t)))
  (check (null (documentation (find-class 'standard-object) t)))
  (check (null (documentation #'documented-gf 'function)))
  (check (null (documentation #'wrapped 'function)))
  (check (null (documentation *detached-documented-method* t)))
  (check (null (documentation *copied-documented-symbol* 'variable)))
  (check (null (documentation *plist-documented-symbol* 'variable)))
  ;; All source locations are cleared and deferred/new definitions stay stripped.
  (check (null (miser-ext:definition-source 'car)))
  (check (null (miser-ext:definition-source '%documented-fn)))
  (check (null (miser-ext:definition-source '*documented-var* ':variable)))
  (check (null (miser-ext:definition-source *held-uninterned-source-var* ':variable)))
  (check (null (miser-ext:definition-source (find-package "MISER-INTERNAL/TESTS/STRIPPING") ':package)))
  (check (null (miser-ext:definition-source 'documented-class ':class)))
  (check (null (miser-ext:definition-source 'documented-gf ':generic-function)))
  (%define-after-strip)
  (check (null (miser-ext:definition-source 'dynamic-after-strip ':class)))
  (check (null (miser-ext:definition-source 'dynamic-gf-after-strip ':generic-function)))
  (miser-ext:compile-and-load-string "(in-package #:miser-internal/tests/stripping)
(defun %after-strip-string () 42)" :source-name "buffer")
  (check (= 42 (%after-strip-string)))
  (check (null (second (miser-internal/compiler/load:function-debug-info #'%after-strip-string))))
  (let ((after-file "build/stripping-after-l1.lisp"))
    (unwind-protect
         (progn
           (with-open-file (out after-file :direction ':output :if-exists ':supersede)
             (write-line "(in-package #:miser-internal/tests/stripping)" out)
             (write-line "(defun %defined-after-l1 (x) x)" out))
           (load after-file)
           (let ((info (miser-internal/compiler/load:function-debug-info #'%defined-after-l1)))
             (check (null (second info)))
             (check (null (third info)))))
      (when (probe-file after-file)
        (delete-file after-file))))
  (check (null miser-ext:*source-tracking-translations*))
  (check (null miser-ext:*source-lookup-translations*))
  ;; Function lambda lists and the compiler survive level 1.
  (check (equal (multiple-value-list (miser-ext:function-lambda-list 'car)) '((list) t)))
  (check (equal (multiple-value-list (miser-ext:function-lambda-list '%documented-fn)) '((a b) t)))
  (check (equal (multiple-value-list (miser-ext:function-lambda-list '%zero-arg-fn)) '(nil t)))
  (check (equal (miser-ext:macroexpand-all '(list (and 42))) '(list 42)))
  (check (= (eval '(+ 20 22)) 42))
  ;; No docstring, source-path, or translation-table bytes remain in the saved world file.
  (dolist (parts '(("tests/" "stripping.lisp")
                   ("src/kernel/" "lists.lisp")
                   ("STRIPPING-" "TRACKING-TRANSLATION-SENTINEL")
                   ("STRIPPING-" "LOOKUP-TRANSLATION-SENTINEL")
                   ("STRIPPING-" "FN-DOC-SENTINEL")
                   ("STRIPPING-" "INLINE-DOC-SENTINEL")
                   ("STRIPPING-" "NESTED-INLINE-DOC-SENTINEL")
                   ("STRIPPING-" "OLD-INLINE-METHOD-DOC-SENTINEL")
                   ("STRIPPING-" "DETACHED-METHOD-DOC-SENTINEL")
                   ("STRIPPING-" "REDEFINED-SLOT-DOC")
                   ("STRIPPING-" "ZERO-DOC-SENTINEL")
                   ("STRIPPING-" "OVERRIDE-DOC-SENTINEL")
                   ("STRIPPING-" "VAR-DOC-SENTINEL")
                   ("STRIPPING-" "CLASS-DOC-SENTINEL")
                   ("STRIPPING-" "SLOT-DOC-SENTINEL")
                   ("STRIPPING-" "COND-DOC-SENTINEL")
                   ("STRIPPING-" "CSLOT-DOC-SENTINEL")
                   ("STRIPPING-" "GF-DOC-SENTINEL")
                   ("STRIPPING-" "METHOD-DOC-SENTINEL")))
    (check (not (%file-contains-ascii-p *saved-file* (concatenate 'string (car parts) (cadr parts))))))
  (format t "~D failed checks at level ~D.~%" *failures* *level*)
  (miser-sys:exit :code (cond ((= *failures* 0) 0) (t 1))))

(defun %write-plugin (file)
  "Write the forms of *PLUGIN* to FILE, and return FILE."
  (let ((*package* (find-package '#:miser-internal/tests/stripping)))
    (with-open-file (stream file :direction ':output :if-exists ':supersede)
      (dolist (form *plugin*)
        (prin1 form stream)
        (terpri stream))
      (write-line "(defun literal-x () (point-x #S(point :x 17)))" stream)))
  file)

(destructuring-bind (level file &optional (format "world")) (miser-sys:program-arguments)
  (setq *level* (parse-integer level)
        *saved-file* file)
  (when (= *level* 1)
    ;; Seed translation tables with sentinel host paths to verify both
    ;; non-destructive and level-1 stripping clear them from saved worlds.
    (let ((track-entry (cons (concatenate 'string "/STRIPPING-" "TRACKING-TRANSLATION-SENTINEL/")
                             #P"app/"))
          (lookup-entry (cons #P"src/"
                              (concatenate 'string "/STRIPPING-" "LOOKUP-TRANSLATION-SENTINEL/"))))
      (setq miser-ext:*source-tracking-translations* (list track-entry)
            miser-ext:*source-lookup-translations* (list lookup-entry))
      ;; Verify non-destructive :KEEP-SOURCE-LOCATIONS NIL scrubs source paths
      ;; and global translation tables even when dynamically bound, while
      ;; preserving docstrings (including copied uninterned symbols) and
      ;; leaving the running world untouched.
      (let ((nosrc "build/stripped-0-nosrc.mir"))
        (unwind-protect
             (progn
               (let ((miser-ext:*source-tracking-translations* nil)
                     (miser-ext:*source-lookup-translations* nil)
                     (miser-internal/kernel/hash-tables::*symbol-definition-sources* nil))
                 (miser-exe:save-the-world nosrc :level 0 :keep-source-locations nil))
               (assert (not (%file-contains-ascii-p nosrc (concatenate 'string "tests/" "stripping.lisp"))))
               (assert (not (%file-contains-ascii-p nosrc (concatenate 'string "src/kernel/" "lists.lisp"))))
               (assert (not (%file-contains-ascii-p nosrc (concatenate 'string "STRIPPING-" "TRACKING-TRANSLATION-SENTINEL"))))
               (assert (not (%file-contains-ascii-p nosrc (concatenate 'string "STRIPPING-" "LOOKUP-TRANSLATION-SENTINEL"))))
               (assert (%file-contains-ascii-p nosrc (concatenate 'string "STRIPPING-" "FN-DOC-SENTINEL")))
               (assert (string= (documentation #'%documented-fn 'function)
                                (concatenate 'string "STRIPPING-" "FN-DOC-SENTINEL")))
               (assert (stringp (documentation *copied-documented-symbol* 'variable)))
               (assert (stringp (documentation *plist-documented-symbol* 'variable)))
               (assert (search (concatenate 'string "tests/" "stripping.lisp")
                               (miser-ext:definition-source '%documented-fn)))
               (assert (equal miser-ext:*source-tracking-translations* (list track-entry)))
               (assert (equal miser-ext:*source-lookup-translations* (list lookup-entry))))
          (when (probe-file nosrc)
            (delete-file nosrc))))
      ;; Even under dynamic bindings of the translation specials or source registries,
      ;; level 1 clears global values.
      (let ((miser-ext:*source-tracking-translations* nil)
            (miser-ext:*source-lookup-translations* nil)
            (miser-internal/kernel/hash-tables::*symbol-definition-sources* nil))
        (miser-exe:save-the-world file :toplevel 'run-checks-level-1 :level 1 :exit t))))
  (let ((*compile-verbose* nil))
    (compile-file (%write-plugin "build/stripping-plugin.lisp")))
  (miser-debug:set-breakpoint '%instrumented-throw)
  (let ((options (and (= *level* 3) '(:drop-packages ("STRIPPING-DROPPED")))))
    (handler-bind ((miser-exe:world-save-error
                     (lambda (condition)
                       (setq *save-error* condition)
                       (continue condition))))
      (cond ((string= format "executable")
             (apply 'miser-exe:save-executable file :toplevel 'run-checks :level *level* options))
            (t (apply 'miser-exe:save-the-world file :toplevel 'run-checks :level *level* :exit t
                      options))))))
