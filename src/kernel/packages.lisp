(defpackage #:miser-internal/kernel/packages
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/kernel/setf)
  (:import-from #:miser-internal/kernel/early-macros #:parse-body #:*package-lock-hook*)
  (:import-from #:miser-internal/kernel/environment
                #:*definition-sources-enabled* #:unwrap-source-file)
  (:import-from #:miser-internal/kernel/symbols
                #:name-hash #:package-documentation #:set-package-documentation
                #:package-source #:set-package-source)
  (:import-from #:miser-internal/kernel/lists #:list-remove-if)
  (:import-from #:miser-internal/kernel/locks #:make-lock #:call-with-system-lock)
  (:import-from #:miser-internal/kernel/defstruct #:find-layout)
  (:import-from #:miser-internal/kernel/strings
                #:make-builder #:builder-add-string #:builder-add-integer #:builder-string
                #:ensure-simple-string
                #:simple-string=)
  (:import-from #:miser-ext
                #:simple-program-error #:make-weak-vector #:weak-vector-ref
                #:package-local-nicknames #:add-package-local-nickname
                #:remove-package-local-nickname #:package-locally-nicknamed-by-list
                #:lock-package #:unlock-package #:package-locked-p #:without-package-locks
                #:with-unlocked-packages #:package-locked-error #:simple-package-error
                #:package-locked-error-operation #:package-locked-error-name)
  (:export
   #:map-symbols
   #:lock-system-packages
   #:call-with-packed-package-tables
   #:weaken-package-tables
   #:weak-package-holders
   #:restore-package-tables
   #:find-token-symbol)
  (:documentation
   "Packages (chapter 11 of the standard), with package-local nicknames.

A package is a structure whose slots are those that genesis fills in
(src/bootstrap/genesis.lisp), in the same order; the packages that genesis
makes get the layout of PACKAGE when this file is loaded. The two symbol tables
of each package use linear probing. In a saved world, Miser's implementation
packages have packed tables that expand on the first change. The list of all
packages is element 0 of the VM root LISP-ROOTS."))

(in-package #:miser-internal/kernel/packages)

(defstruct (package (:constructor %make-package-object ())
                    (:predicate packagep) (:copier nil) (:conc-name %package-)
                    (:print-object %print-package))
  name nicknames use-list used-by-list local-nicknames shadowing-symbols
  internal-symbols external-symbols documentation source
  ;; The table of LOCAL-NICKNAMES, or NIL if there are none.
  nickname-table)

(defun %print-package (package stream)
  (when *print-readably*
    (error 'print-not-readable :object package))
  (format stream "#<PACKAGE ~S>" (%package-name package)))

(defvar *transition-begin* 0
  "Counter incremented before a package update that spans two places.")

(defvar *transition-end* 0
  "Counter incremented after a package update that spans two places.")

(defvar *package-lock* (make-lock)
  "The lock held while changing packages or their symbol tables.")

(defvar *retry-tag* (list 'retry)
  "Sentinel returned by a package step when a condition must be signaled
outside *PACKAGE-LOCK* before retrying.")

(declaim (inline %transition-begin %transition-end %publish))

(defun %transition-begin ()
  (let ((begin (%object-ref '*transition-begin* ':symbol ':value)))
    (if (%unboundp begin) 0 begin)))

(defun %transition-end ()
  (let ((end (%object-ref '*transition-end* ':symbol ':value)))
    (if (%unboundp end) 0 end)))

(defun %begin-transition ()
  (let ((begin (%object-ref '*transition-begin* ':symbol ':value)))
    (unless (%unboundp begin)
      (%object-set '*transition-begin* ':symbol ':value
                   (logand (+ begin 1) most-positive-fixnum))
      (%primitive 'memory-barrier))))

(defun %end-transition ()
  (let ((begin (%object-ref '*transition-begin* ':symbol ':value)))
    (unless (%unboundp begin)
      (%primitive 'memory-barrier)
      (%object-set '*transition-end* ':symbol ':value begin))))

(defmacro with-package-transition (&body body)
  `(unwind-protect
        (progn (%begin-transition) ,@body)
     (%end-transition)))

(defun %call-with-package-lock (function)
  (let ((lock (%object-ref '*package-lock* ':symbol ':value)))
    (cond ((%unboundp lock) (funcall function))
          (t (call-with-system-lock lock function)))))

(defmacro with-package-lock (&body body)
  `(%call-with-package-lock (lambda () ,@body)))

(defun %run-package-step (step)
  "Loop calling STEP under *PACKAGE-LOCK*. STEP returns (VALUES *RETRY-TAG* THUNK)
to invoke THUNK outside *PACKAGE-LOCK* and retry, or its single result."
  (loop
    (multiple-value-bind (result retry) (%call-with-package-lock step)
      (unless (eq result *retry-tag*)
        (return result))
      (funcall retry))))

(defmacro with-package-operation (&body body)
  `(%run-package-step (lambda () ,@body)))

(defun %publish (object)
  "Order prior writes to OBJECT before storing it where another thread may read
it without *PACKAGE-LOCK*."
  (%primitive 'memory-barrier)
  object)

(defun package-documentation (package)
  "Return the documentation of PACKAGE: a string, the offset of a string record in
the image's cold section, where genesis puts the docstrings of Miser's own
packages, or NIL."
  (%package-documentation package))

(defun set-package-documentation (package documentation)
  "Set the documentation of PACKAGE to DOCUMENTATION, a string or NIL, and return
DOCUMENTATION."
  (with-package-lock
    (setf (%package-documentation package) (%publish documentation)))
  documentation)

(defun package-source (package)
  "Return the source location (file . position) of PACKAGE, or NIL."
  (%package-source package))

(defun set-package-source (package source)
  "Set the source location of PACKAGE to SOURCE, (file . position) or NIL, and
return SOURCE."
  (with-package-lock
    (setf (%package-source package) (%publish source)))
  source)

(defun %all-packages ()
  (svref (vm-root lisp-roots) 0))

(defun %set-all-packages (packages)
  (%set-svref (vm-root lisp-roots) 0 (%publish packages)))

(defvar *package-names* nil
  "The table of the names and nicknames of all packages. It is replaced as a
whole if a name goes, and a name that is added is stored after its package,
so FIND-PACKAGE reads it without *PACKAGE-LOCK*.")

(defvar *package-generation* 0
  "A count that changes after a name stops naming a package, so that
%REMEMBERED-PACKAGE looks it up again.")

(dolist (package (%all-packages))
  (%object-set package ':structure-instance ':layout (find-layout 'package t)))

(defvar *package* (find-package "COMMON-LISP-USER")
  "The current package.")

;;;; Symbol tables

;;; A mutable table is an odd-length vector: the number of slots that are not
;;; empty, then the slots, open-addressed with linear probing from the hash of
;;; the symbol's name, which its header holds. An empty slot holds 0. A removed
;;; symbol leaves its slot in use, holding 1, so that no symbol moves under a
;;; thread that reads the table without *PACKAGE-LOCK*; a symbol added later may
;;; take the slot, and the table is rebuilt without such slots when it grows.
;;;
;;; A packed table is an even-length vector of symbols, with 0 for an empty
;;; slot (both NIL and T can be present). It uses the hash in the symbol's
;;; header, and needs neither a count nor tombstones.

(defconstant +empty-slot+ 0)
(defconstant +removed-slot+ 1)

(declaim (inline %packed-table-p %table-capacity %symbol-hash %packed-slot))

(defun %packed-table-p (table)
  (zerop (logand (%header-info table) 1)))

(defun %make-table (capacity)
  (let* ((length (+ 1 capacity))
         (table (%allocate-vector ':simple-vector length)))
    (dotimes (i length table)
      (%set-svref table i +empty-slot+))))

(defun %table-capacity (table)
  (- (%header-info table) 1))

(defun %symbol-hash (symbol)
  "Return the hash of the name of SYMBOL, which its header holds."
  (logand (%header-info symbol) #xFFFFFFFF))

(defun %packed-slot (table name hash)
  "Return the slot of NAME in the packed TABLE, or the first empty slot."
  (let ((size (%header-info table)))
    (do ((i (rem hash size) (rem (1+ i) size)))
        (nil)
      (let ((symbol (svref table i)))
        (cond ((eql symbol +empty-slot+) (return i))
              ((and (eql hash (%symbol-hash symbol)) (string= name (symbol-name symbol)))
               (return i)))))))

(defun %table-find (table name hash)
  "Return the symbol named NAME in TABLE, and true if it is there."
  (let ((symbol (%primitive 'find-in-table table name hash)))
    (if (eql symbol +empty-slot+) (values nil nil) (values symbol t))))

(defun %table-put (table symbol)
  "Put SYMBOL, which TABLE does not hold, in the first empty or removed slot of
TABLE from its hash, and return TABLE, which must have room."
  (let* ((hash (%symbol-hash symbol))
         (mask (- (%table-capacity table) 1))
         (index (logand hash mask)))
    (loop
      (let ((entry (svref table (+ 1 index))))
        (when (or (eql entry +empty-slot+) (eql entry +removed-slot+))
          (%set-svref table (+ 1 index) symbol)
          (when (eql entry +empty-slot+)
            (%set-svref table 0 (+ (svref table 0) 1)))
          (return table)))
      (setq index (logand (+ index 1) mask)))))

(defun %map-table (function table)
  (cond ((%packed-table-p table)
         (dotimes (i (%header-info table))
           (let ((symbol (svref table i)))
             (unless (eql symbol +empty-slot+)
               (funcall function symbol)))))
        (t
         (dotimes (i (%table-capacity table))
           (let ((symbol (svref table (+ 1 i))))
             (unless (or (eql symbol +empty-slot+) (eql symbol +removed-slot+))
               (funcall function symbol)))))))

(defun %copy-table (table)
  "Return a mutable copy of TABLE with room for one more symbol."
  (let ((symbols '()))
    (%map-table (lambda (symbol) (push symbol symbols)) table)
    (%table-of symbols)))

(defun %table-add (table symbol)
  "Return TABLE, or a copy of it rebuilt with room, with SYMBOL added and
published for concurrent readers."
  (cond ((or (%packed-table-p table)
             (> (* 2 (+ (svref table 0) 1)) (%table-capacity table)))
         (%publish (%table-put (%copy-table table) symbol)))
        (t
         (%publish symbol)
         (%table-put table symbol))))

(defun %table-remove (table symbol)
  "Return TABLE without SYMBOL, copying a packed table only if SYMBOL is there."
  (let ((copied nil))
    (when (%packed-table-p table)
      (let ((slot (%packed-slot table (symbol-name symbol) (%symbol-hash symbol))))
        (unless (eq symbol (svref table slot))
          (return-from %table-remove table)))
      (setq table (%copy-table table)
            copied t))
    (let* ((mask (- (%table-capacity table) 1))
           (index (logand (%symbol-hash symbol) mask)))
      (loop
        (let ((entry (svref table (+ 1 index))))
          (cond ((eql entry +empty-slot+)
                 (return (if copied (%publish table) table)))
                ((eq entry symbol)
                 (%set-svref table (+ 1 index) +removed-slot+)
                 (return (if copied (%publish table) table)))))
        (setq index (logand (+ index 1) mask))))))

;;;; Packing

(defun %implementation-name-p (name)
  (and (>= (%header-info name) 15) (string= name "MISER-INTERNAL/" :end1 15)))

(defun %pack-table (table)
  "Pack TABLE half full, with no need to round up to a power of two."
  (when (%packed-table-p table)
    (return-from %pack-table table))
  (let ((count 0))
    ;; The mutable table's count includes deleted entries.
    (%map-table (lambda (symbol) (declare (ignore symbol)) (incf count)) table)
    (let ((packed (make-array (max 2 (* 2 count)) :initial-element +empty-slot+)))
      (%map-table (lambda (symbol)
                    (let ((slot (%packed-slot packed (symbol-name symbol) (%symbol-hash symbol))))
                      (%set-svref packed slot symbol)))
                  table)
      (%publish packed))))

(defun call-with-packed-package-tables (function)
  "Call the image writer FUNCTION with the implementation packages' tables
packed and an unheld package lock. The release world is saved before the system
packages are locked."
  (let ((saved '())
        (lock (%object-ref '*package-lock* ':symbol ':value))
        (begin (%object-ref '*transition-begin* ':symbol ':value))
        (end (%object-ref '*transition-end* ':symbol ':value)))
    (unwind-protect
         (progn
           (%object-set '*package-lock* ':symbol ':value (make-lock))
           (%object-set '*transition-begin* ':symbol ':value 0)
           (%object-set '*transition-end* ':symbol ':value 0)
           (dolist (package (%all-packages))
             (when (%implementation-name-p (%package-name package))
               (let ((internal (%package-internal-symbols package))
                     (external (%package-external-symbols package)))
                 (unless (and (%packed-table-p internal) (%packed-table-p external))
                   (push (list package internal external) saved)
                   (setf (%package-internal-symbols package) (%pack-table internal)
                         (%package-external-symbols package) (%pack-table external))))))
           (funcall function))
      (%object-set '*package-lock* ':symbol ':value lock)
      (%object-set '*transition-begin* ':symbol ':value begin)
      (%object-set '*transition-end* ':symbol ':value end)
      (dolist (entry saved)
        (destructuring-bind (package internal external) entry
          (setf (%package-internal-symbols package) internal
                (%package-external-symbols package) external))))))

;;;; Locks

(define-condition package-locked-error (package-error)
  ((operation :initarg :operation :reader package-locked-error-operation)
   (name :initarg :name :initform nil :reader package-locked-error-name))
  (:report (lambda (condition stream)
             (princ (package-locked-error-operation condition) stream)
             (let ((name (package-locked-error-name condition)))
               (when name (format stream " ~S" name)))
             (format stream " violates the lock on the package ~A."
                     (package-name (package-error-package condition)))))
  (:documentation "Signaled, continuably, when an operation would violate the lock on a
package: defining a function, a macro, a compiler macro, a symbol macro, a
constant, a setf expander, or a type named by one of its symbols, or
proclaiming one special; or changing the package itself, as by interning,
importing, exporting, or uninterning symbols, using other packages, renaming
or deleting it, or changing its local nicknames."))

(%set-documentation 'package-locked-error-operation 'function
                    (%cold-string "Return a description of what violated the lock, for OBJECT, a
PACKAGE-LOCKED-ERROR: a string such as \"Interning\" or \"Defining the function\",
meant to be read, not compared."))
(%set-documentation 'package-locked-error-name 'function
                    (%cold-string "Return the symbol or name that the operation concerned, for OBJECT, a
PACKAGE-LOCKED-ERROR, or NIL."))

(define-condition simple-package-error (simple-condition package-error) ()
  (:documentation "A PACKAGE-ERROR described by a format control and arguments."))

(defun %designator (designator)
  (cond ((packagep designator) designator)
        (t (string designator))))

(defun %find-package-or-error (designator)
  (let* ((name (string designator))
         (found (find-package name)))
    (cond ((and found (%package-name found)) found)
          (t (error 'simple-package-error
                    :package designator
                    :format-control "There is no package named ~S."
                    :format-arguments (list name))))))

(declaim (inline %package))

(defun %package (designator)
  "Return the package that DESIGNATOR designates, or signal an error."
  (cond ((packagep designator) designator)
        (t (%find-package-or-error designator))))

(defvar *locked-packages* (make-hash-table :test 'eq)
  "The locked packages, as the keys of a table, accessed under *PACKAGE-LOCK*.")

(defvar *ignore-package-locks* nil
  "True while package locks are ignored.")

(defun %locked-violation-p (package)
  (and (not *ignore-package-locks*) (gethash package *locked-packages*)))

(defun %signal-package-locked (package operation &optional name)
  (cerror "Ignore the package lock." 'package-locked-error
          :package package :operation operation :name name))

(defun %check-package (package operation &optional name)
  "Signal a continuable PACKAGE-LOCKED-ERROR if OPERATION on PACKAGE, described
by its name and NAME, violates the package's lock."
  (when (and (not *ignore-package-locks*)
             (with-package-lock (gethash package *locked-packages*)))
    (%signal-package-locked package operation name)))

(defun %check-symbol (operation name)
  "Check the lock on the home package of the symbol of the function name NAME."
  (let* ((symbol (cond ((consp name) (car (cdr name))) (t name)))
         (package (and (symbolp symbol) (symbol-package symbol))))
    (when package
      (%check-package package operation symbol))))

(setq *package-lock-hook* '%check-symbol)

;;;; Finding packages

(defun %make-name-table (size)
  "Return an empty table with room for SIZE names that FIND-NAMED can search."
  (let ((length 8))
    (loop
      (when (> length (* 4 size))
        (return))
      (setq length (* 2 length)))
    (let ((table (%allocate-vector ':simple-vector length)))
      (dotimes (i length table)
        (%set-svref table i nil)))))

(defun %name-table-put (table name value)
  "Give NAME, a simple string, VALUE in TABLE unless it has one there. TABLE must
have an empty pair left."
  (unless (%primitive 'find-named table name 0 nil)
    (let* ((length (%header-info table))
           (index (logand (* 2 (name-hash name)) (- length 1))))
      (loop
        (when (null (svref table index))
          (return))
        (setq index (logand (+ index 2) (- length 1))))
      (%set-svref table (+ index 1) value)
      (%publish nil)
      (%set-svref table index name)))
  table)

(defun %index-packages ()
  "Under *PACKAGE-LOCK*, replace *PACKAGE-NAMES* after a name went."
  (let ((size 0))
    (dolist (package (%all-packages))
      (setq size (+ size 1 (list-length (%package-nicknames package)))))
    (let ((table (%make-name-table (* 2 size))))
      (dolist (package (%all-packages))
        (when (%package-name package)
          (%name-table-put table (%package-name package) package)
          (dolist (nickname (%package-nicknames package))
            (%name-table-put table nickname package))))
      (setq *package-names* (%publish table))
      (%publish nil)
      (setq *package-generation* (logand (+ *package-generation* 1) most-positive-fixnum)))))

(defun %index-names (package names)
  "Under *PACKAGE-LOCK*, add NAMES, new names of PACKAGE, to *PACKAGE-NAMES*. A
table that gets more than half full is replaced."
  (when (and (boundp '*package-names*) *package-names*)
    (dolist (name names)
      (let* ((table *package-names*)
             (length (%header-info table))
             (count 0))
        (do ((i 0 (+ i 2)))
            ((>= i length))
          (when (svref table i)
            (setq count (+ count 1))))
        (cond ((> (* 4 (+ count 1)) length) (%index-packages))
              (t (%name-table-put table name package)))))))

(defun %walk-packages (name)
  "Find the package named NAME while cold initialization has no table yet."
  (dolist (package (%all-packages) nil)
    (when (and (%package-name package)
               (or (string= (%package-name package) name)
                   (member name (%package-nicknames package) :test 'string=)))
      (return package))))

(declaim (inline %names))

(defun %names ()
  "Return *PACKAGE-NAMES*, or NIL early in cold initialization."
  (let ((names (%object-ref '*package-names* ':symbol ':value)))
    (if (%unboundp names) nil names)))

(defun %named-package (name)
  "Return the package whose name or nickname is the string NAME, ignoring local
nicknames."
  (let ((name (if (simple-string-p name) name (ensure-simple-string name)))
        (names (%names)))
    (cond (names (%primitive 'find-named names name 0 nil))
          (t (%walk-packages name)))))

(declaim (inline %nicknames-here))

(defun %nicknames-here ()
  "Return the table of the local nicknames of *PACKAGE*, or NIL."
  (let ((package *package*))
    (and (packagep package)
         (%package-nickname-table package))))

(defun %set-local-nicknames (package nicknames)
  "Under *PACKAGE-LOCK*, give PACKAGE the local NICKNAMES, a list of (nickname .
package)."
  (let ((table (and nicknames (%make-name-table (list-length nicknames)))))
    (dolist (entry nicknames)
      (%name-table-put table (car entry) (cdr entry)))
    (setf (%package-local-nicknames package) (%publish nicknames)
          (%package-nickname-table package) table)))

;; Genesis makes no tables of names.
(dolist (package (%all-packages))
  (%set-local-nicknames package (%package-local-nicknames package)))

(defun find-package (name)
  "Return the package that NAME, a package or a string designator, names,
consulting the local nicknames of *PACKAGE* first, or NIL."
  (cond ((packagep name) name)
        (t (let* ((name (if (simple-string-p name) name (ensure-simple-string (string name))))
                  (names (%names))
                  (nicknames (and names (%nicknames-here))))
             (cond ((null names) (%walk-packages name))
                   ((and nicknames (%primitive 'find-named nicknames name 0 nil)))
                   (t (%primitive 'find-named names name 0 nil)))))))

(%index-packages)

(defun %remembered-package (cell name)
  "Return (FIND-PACKAGE NAME) for the constant NAME. The CAR of CELL remembers it
for *PACKAGE-GENERATION* and the table of the local nicknames in use, which
is replaced as a whole."
  (let ((entry (car cell))
        (nicknames (%nicknames-here))
        (generation *package-generation*))
    (cond ((and entry
                (eq (car entry) generation)
                (eq (car (cdr entry)) nicknames))
           (cdr (cdr entry)))
          (t (let ((package (find-package name)))
               (when package
                 (rplaca cell (%publish (cons generation (cons nicknames package)))))
               package)))))

(defun %remembered-designator (cell name)
  "Return the package that the constant NAME names, or NAME if there is none."
  (or (%remembered-package cell name) name))

(defun %resolve-live-package (designator &optional (error-designator designator))
  "Under *PACKAGE-LOCK*, return the live package for DESIGNATOR, a package or a
string, or NIL and an error-signaling thunk."
  (let ((package (find-package designator)))
    (cond ((null package)
           (values nil
                   (lambda ()
                     (error 'simple-package-error
                            :package error-designator
                            :format-control "There is no package named ~S."
                            :format-arguments (list designator)))))
          ((null (%package-name package))
           (values nil
                   (lambda ()
                     (cond ((packagep error-designator)
                            (error 'simple-package-error
                                   :package package
                                   :format-control "~S is a deleted package."
                                   :format-arguments (list package)))
                           (t (error 'simple-package-error
                                     :package error-designator
                                     :format-control "There is no package named ~S."
                                     :format-arguments (list designator)))))))
          (t (values package nil)))))

(defun %call-with-live-package (package step)
  "Run STEP under *PACKAGE-LOCK* with the live package for PACKAGE and a box
recording whether its package lock was already approved."
  (let ((designator (%designator package))
        (target nil)
        (checked (list nil)))
    (%run-package-step
     (lambda ()
       (multiple-value-bind (pkg problem)
           (%resolve-live-package (or target designator) package)
         (cond (problem (values *retry-tag* problem))
               (t (setq target pkg)
                  (funcall step pkg checked))))))))

(defun %check-lock-step (pkg checked operation &optional name)
  (when (and (not (car checked)) (%locked-violation-p pkg))
    (setf (car checked) t)
    (lambda () (%signal-package-locked pkg operation name))))

(defun package-locked-p (package)
  "True if PACKAGE is locked."
  (let ((pkg (%package package)))
    (with-package-lock
      (and (gethash pkg *locked-packages*) t))))

(defun lock-package (package)
  "Lock PACKAGE, and return T."
  (%call-with-live-package package
    (lambda (pkg checked)
      (declare (ignore checked))
      (setf (gethash pkg *locked-packages*) t)
      t)))

(defun unlock-package (package)
  "Unlock PACKAGE, and return T."
  (%call-with-live-package package
    (lambda (pkg checked)
      (declare (ignore checked))
      (remhash pkg *locked-packages*)
      t)))

(defmacro without-package-locks (&body body)
  "Evaluate BODY with package locks ignored."
  `(let ((*ignore-package-locks* t))
     ,@body))

(defmacro with-unlocked-packages ((&rest packages) &body body)
  "Evaluate BODY with the packages named by PACKAGES unlocked, and afterwards
lock again those that were locked."
  (let ((locked (gensym "LOCKED")))
    `(let ((,locked '()))
       (unwind-protect
            (progn
              (dolist (package ',packages)
                (when (package-locked-p package)
                  (unlock-package package)
                  (push package ,locked)))
              ,@body)
         (dolist (package ,locked)
           (lock-package package))))))

(defvar *system-packages-locked-p* nil
  "True once LOCK-SYSTEM-PACKAGES has run.")

(defun lock-system-packages ()
  "Lock COMMON-LISP, Miser's own packages, whose names start with MISER-INTERNAL/, and
the public packages of its base extensions, MISER-EXT, MISER-DEBUG, MISER-SYS,
MISER-MOP, MISER-EXE, and MISER-JIT, the first time this is called, and return T.
Packages made afterwards, such as a program's, stay unlocked."
  (with-package-lock
    (unless *system-packages-locked-p*
      (setq *system-packages-locked-p* t)
      (dolist (package (%all-packages))
        (let ((name (%package-name package)))
          (when (and name
                     (or (string= name "COMMON-LISP")
                         (%implementation-name-p name)
                         (member name '("MISER-EXT" "MISER-DEBUG" "MISER-SYS" "MISER-MOP"
                                        "MISER-EXE" "MISER-JIT")
                                 :test 'string=)))
            (setf (gethash package *locked-packages*) t))))))
  t)

(defun list-all-packages ()
  "Return a list of all packages."
  (copy-list (%all-packages)))

(defun package-name (package)
  "Return the name of PACKAGE, or NIL if PACKAGE is a deleted package."
  (%package-name (%package package)))

(defun package-nicknames (package)
  "Return the nicknames of PACKAGE."
  (copy-list (%package-nicknames (%package package))))

(defun package-use-list (package)
  "Return the packages that PACKAGE uses."
  (copy-list (%package-use-list (%package package))))

(defun package-used-by-list (package)
  "Return the packages that use PACKAGE."
  (copy-list (%package-used-by-list (%package package))))

(defun package-shadowing-symbols (package)
  "Return the shadowing symbols of PACKAGE."
  (copy-list (%package-shadowing-symbols (%package package))))

(defun package-local-nicknames (package)
  "Return the local nicknames of PACKAGE, as a list of (nickname . package)."
  (copy-alist (%package-local-nicknames (%package package))))

(defun add-package-local-nickname (nickname actual-package &optional (package *package*))
  "Make NICKNAME a local nickname of ACTUAL-PACKAGE in PACKAGE, and return PACKAGE."
  (let ((nickname (%copy-string (string nickname)))
        (actual-designator (%designator actual-package))
        (actual-target nil))
    (%call-with-live-package package
      (lambda (pkg checked)
        (multiple-value-bind (actual actual-problem)
            (%resolve-live-package (or actual-target actual-designator) actual-package)
          (cond (actual-problem (values *retry-tag* actual-problem))
                (t (setq actual-target actual)
                   (let ((existing (assoc nickname (%package-local-nicknames pkg) :test 'string=)))
                     (cond ((and existing (not (eq (cdr existing) actual)))
                            (let ((prior (cdr existing)))
                              (values *retry-tag*
                                      (lambda ()
                                        (error 'simple-package-error
                                               :package pkg
                                               :format-control "~S is already a local nickname of ~S in ~S."
                                               :format-arguments (list nickname prior pkg))))))
                           (existing pkg)
                           (t (let ((lock (%check-lock-step
                                           pkg checked "Adding the local nickname" nickname)))
                                (cond (lock (values *retry-tag* lock))
                                      (t (%set-local-nicknames pkg (cons (cons nickname actual) (%package-local-nicknames pkg)))
                                         pkg)))))))))))))

(defun remove-package-local-nickname (nickname &optional (package *package*))
  "Remove the local nickname NICKNAME from PACKAGE, and return true if it was there."
  (let ((nickname (string nickname)))
    (%call-with-live-package package
      (lambda (pkg checked)
        (let ((entry (assoc nickname (%package-local-nicknames pkg) :test 'string=)))
          (cond ((null entry) nil)
                (t (let ((lock (%check-lock-step
                                pkg checked "Removing the local nickname" (car entry))))
                     (cond (lock (values *retry-tag* lock))
                           (t (%set-local-nicknames pkg (list-remove-if (lambda (other) (eq other entry))
                                                                        (%package-local-nicknames pkg)))
                              t))))))))))

(defun package-locally-nicknamed-by-list (package)
  "Return the packages that have a local nickname for PACKAGE."
  (let ((package (%package package))
        (result '()))
    (dolist (other (%all-packages) (nreconc result nil))
      (when (rassoc package (%package-local-nicknames other))
        (push other result)))))

;;;; Finding symbols

(declaim (inline %keyword-package))

(defun %keyword-package ()
  (load-time-value (find-package "KEYWORD") t))

(defun %simple-name (string)
  "Return STRING, which must be a string, as a simple string."
  (unless (stringp string)
    (error 'type-error :datum string :expected-type 'string))
  (ensure-simple-string string))

(defun %find-symbol-locked (name package)
  "Return the symbol named by the simple string NAME accessible in PACKAGE and
its status, for a caller that holds *PACKAGE-LOCK*."
  (let* ((symbol (%primitive 'find-symbol package name 0 nil))
         (status (%primitive 'symbol-status)))
    (cond ((eql status 1) (values symbol ':external))
          ((eql status 2) (values symbol ':internal))
          ((eql status 3) (values symbol ':inherited))
          (t (values nil nil)))))

(defun %find-symbol-synchronized (name package)
  (with-package-lock
    (%find-symbol-locked name package)))

(defun %find-symbol (name package &optional (start 0) end)
  "Do what %FIND-SYMBOL-LOCKED does without the lock, for bytes START to END of
NAME. Only an update of two packages, or of two tables, can hide a symbol that
is in one of them."
  (let* ((count (%transition-end))
         (symbol (%primitive 'find-symbol package name start end))
         (status (%primitive 'symbol-status)))
    (cond ((eql status 1) (values symbol ':external))
          ((eql status 2) (values symbol ':internal))
          ((not (eql count (%transition-begin)))
           (%find-symbol-synchronized (%primitive 'string-from-bytes name start
                                                  (or end (%byte-length name)))
                                      package))
          ((eql status 3) (values symbol ':inherited))
          (t (values nil nil)))))

(defun find-symbol (string &optional (package *package*))
  "Return the symbol named STRING accessible in PACKAGE and its status, one of
:INTERNAL, :EXTERNAL, and :INHERITED, or NIL and NIL."
  (let ((string (if (simple-string-p string) string (%simple-name string))))
    (%find-symbol string (%package package))))

(defun find-token-symbol (buffer fill colon colons)
  "Return the symbol that the token in the first FILL bytes of the string BUFFER
names, and true, or NIL and NIL if it must be made or is an error. The token
has COLONS package markers, at most 2, from byte COLON."
  (let ((package (cond ((eql colons 0) *package*)
                       ((eql colon 0) (%keyword-package))
                       (t (let ((nicknames (%nicknames-here)))
                            (or (and nicknames
                                     (%primitive 'find-named nicknames buffer 0 colon))
                                (%primitive 'find-named *package-names* buffer 0 colon))))))
        (start (if (eql colons 0) 0 (+ colon colons))))
    (cond ((and package (< start fill))
           (multiple-value-bind (symbol status) (%find-symbol buffer package start fill)
             (cond ((and status (or (not (eql colons 1)) (eq status ':external)))
                    (values symbol t))
                   (t (values nil nil)))))
          (t (values nil nil)))))

(defun %add-internal (package symbol)
  (setf (%package-internal-symbols package)
        (%table-add (%package-internal-symbols package) symbol)))

(defun %add-external (package symbol)
  (setf (%package-external-symbols package)
        (%table-add (%package-external-symbols package) symbol)))

(defun %make-present (string package)
  "Under *PACKAGE-LOCK*, make and return a symbol named STRING in PACKAGE, which
does not have one."
  (let ((symbol (make-symbol (%copy-string string))))
    (%object-set symbol ':symbol ':package package)
    (cond ((eq package (%keyword-package))
           (%object-set symbol ':symbol ':value symbol)
           (%add-external package symbol))
          (t (%add-internal package symbol)))
    symbol))

(defun %intern-checked (string package)
  "Return (symbol . status), or signal an error if PACKAGE is deleted or locked."
  (%call-with-live-package package
                           (lambda (pkg checked)
                             (multiple-value-bind (symbol status) (%find-symbol-locked string pkg)
                               (cond (status (cons symbol status))
                                     (t (let ((lock (%check-lock-step pkg checked "Interning" string)))
                                          (cond (lock (values *retry-tag* lock))
                                                (t (cons (%make-present string pkg) nil))))))))))

(defun %intern-miss (string package)
  "Return the symbol named STRING of PACKAGE and its status, or NIL if it is new."
  (let* ((status nil)
         (symbol (and (packagep package)
                      (with-package-lock
                        (cond ((null (%package-name package)) nil)
                              (t (multiple-value-bind (symbol found)
                                     (%find-symbol-locked string package)
                                   (cond (found (setq status found)
                                                symbol)
                                         ((%locked-violation-p package) nil)
                                         (t (%make-present string package))))))))))
    ;; This is wrong only for NIL in a table, which takes the long way.
    (cond (symbol (values symbol status))
          (t (let ((pair (%intern-checked string package)))
               (values (car pair) (cdr pair)))))))

(defun intern (string &optional (package *package*))
  "Return the symbol named STRING in PACKAGE, making it if there is none, and
its status, or NIL if it was made."
  (let ((string (if (simple-string-p string) string (%simple-name string)))
        (package (%package package)))
    (multiple-value-bind (symbol status) (%find-symbol string package)
      (cond (status (values symbol status))
            (t (%intern-miss string package))))))

(defun %copy-string (string)
  "Return a new simple string of the characters of STRING."
  (let ((simple (ensure-simple-string string)))
    (cond ((eq simple string) (%primitive 'string-from-bytes string 0 (%byte-length string)))
          (t simple))))

(defun %symbols (designator)
  (cond ((listp designator) designator)
        (t (list designator))))

(defun %present-p-locked (symbol package)
  (multiple-value-bind (found status)
      (%find-symbol-locked (symbol-name symbol) package)
    (and (eq found symbol) (member status '(:internal :external)))))

;;;; Name conflicts

(defun %name-conflict (package symbol other)
  "Signal a correctable error for the name conflict in PACKAGE between SYMBOL,
which an operation would make accessible, and OTHER, which is accessible."
  (cerror "Keep the symbol that is accessible now."
          'simple-package-error
          :package package
          :format-control "~S conflicts with ~S, which is accessible in ~A."
          :format-arguments (list symbol other (package-name package))))

(defun %shadow-symbol (symbol package)
  (unless (member symbol (%package-shadowing-symbols package))
    (setf (%package-shadowing-symbols package)
          (%publish (cons symbol (%package-shadowing-symbols package))))))

(defun %resolve-conflict-step (package symbol resolved-box locked-box skip-lock-p)
  "Under *PACKAGE-LOCK*, check whether inheriting SYMBOL into PACKAGE conflicts
with an accessible symbol there. Return NIL when there is no conflict or once a
previously approved conflict is shadowed, or a thunk to run outside the lock."
  (let ((sname (symbol-name symbol)))
    (multiple-value-bind (other status)
        (%find-symbol-locked sname package)
      (when (and status
                   (not (eq other symbol))
                   (not (member other (%package-shadowing-symbols package))))
        (let ((approved (find-if (lambda (entry)
                                     (and (eq (car entry) package)
                                          (string= (cdr entry) sname)))
                                   (car resolved-box))))
          (cond ((not approved)
                   (lambda ()
                     (%name-conflict package symbol other)
                     (push (cons package sname) (car resolved-box))))
                  ((and (not skip-lock-p)
                        (not (member package (car locked-box)))
                        (%locked-violation-p package))
                   (push package (car locked-box))
                   (lambda ()
                     (%signal-package-locked package "Shadowing-importing" other)))
                  (t (with-package-transition
                       (unless (%present-p-locked other package)
                         (%add-internal package other))
                       (%shadow-symbol other package))
                     nil)))))))

(defun export (symbols &optional (package *package*))
  "Make SYMBOLS external in PACKAGE, importing those that are inherited."
  (let ((target nil))
    (dolist (symbol (%symbols symbols) t)
      (check-type symbol symbol)
      (let ((done nil)
            (resolved-box (list '()))
            (locked-box (list '())))
        (%call-with-live-package (or target package)
          (lambda (pkg checked)
            (setq target pkg)
            (cond (done nil)
                    (t (multiple-value-bind (found status)
                           (%find-symbol-locked (symbol-name symbol) pkg)
                         (cond ((not (eq found symbol))
                                (values *retry-tag*
                                        (lambda ()
                                          (cerror "Import the symbol, and export it."
                                                  'simple-package-error
                                                  :package pkg
                                                  :format-control "~S is not accessible in ~A."
                                                  :format-arguments (list symbol (package-name pkg)))
                                          (import (list symbol) pkg)
                                          (unless (eq (find-symbol (symbol-name symbol) pkg) symbol)
                                            (setq done t)))))
                               ((eq status ':external) nil)
                               (t (let ((lock (%check-lock-step pkg checked "Exporting" symbol)))
                                    (cond (lock (values *retry-tag* lock))
                                          (t (let ((conflict
                                                     (dolist (user (%package-used-by-list pkg) nil)
                                                       (let ((thunk (%resolve-conflict-step
                                                                     user symbol resolved-box
                                                                     locked-box nil)))
                                                         (when thunk (return thunk))))))
                                               (cond (conflict (values *retry-tag* conflict))
                                                     (t (with-package-transition
                                                          (%add-external pkg symbol)
                                                          (when (eq status ':internal)
                                                            (setf (%package-internal-symbols pkg)
                                                                  (%table-remove
                                                                   (%package-internal-symbols pkg)
                                                                   symbol))))
                                                        nil)))))))))))))))))

(defun unexport (symbols &optional (package *package*))
  "Make the external SYMBOLS of PACKAGE internal."
  (let ((target nil))
    (dolist (symbol (%symbols symbols) t)
      (check-type symbol symbol)
      (%call-with-live-package (or target package)
        (lambda (pkg checked)
          (setq target pkg)
          (multiple-value-bind (found status)
              (%find-symbol-locked (symbol-name symbol) pkg)
            (cond ((not (and status (eq found symbol)))
                     (values *retry-tag*
                             (lambda ()
                               (error 'simple-package-error
                                      :package pkg
                                      :format-control "~S is not accessible in ~A."
                                      :format-arguments (list symbol (package-name pkg))))))
                    ((not (eq status ':external)) nil)
                    (t (let ((lock (%check-lock-step pkg checked "Unexporting" symbol)))
                         (cond (lock (values *retry-tag* lock))
                               (t (with-package-transition
                                    (%add-internal pkg symbol)
                                    (setf (%package-external-symbols pkg)
                                          (%table-remove (%package-external-symbols pkg) symbol)))
                                  nil)))))))))))

(defun import (symbols &optional (package *package*))
  "Make SYMBOLS present in PACKAGE."
  (let ((target nil))
    (dolist (symbol (%symbols symbols) t)
      (check-type symbol symbol)
      (let ((kept-existing nil))
        (%call-with-live-package (or target package)
          (lambda (pkg checked)
            (setq target pkg)
            (cond (kept-existing nil)
                    (t (multiple-value-bind (found status)
                           (%find-symbol-locked (symbol-name symbol) pkg)
                         (cond ((and (eq found symbol) (member status '(:internal :external))) nil)
                               ((and status (not (eq found symbol)))
                                (values *retry-tag*
                                        (lambda ()
                                          (%name-conflict pkg symbol found)
                                          (setq kept-existing t))))
                               (t (let ((lock (%check-lock-step pkg checked "Importing" symbol)))
                                    (cond (lock (values *retry-tag* lock))
                                          (t (unless (symbol-package symbol)
                                               (%object-set symbol ':symbol ':package pkg))
                                             (%add-internal pkg symbol)
                                             nil))))))))))))))

(defun %unintern-present (symbol package)
  (setf (%package-internal-symbols package)
        (%table-remove (%package-internal-symbols package) symbol)
        (%package-external-symbols package)
        (%table-remove (%package-external-symbols package) symbol)))

(defun shadowing-import (symbols &optional (package *package*))
  "Import SYMBOLS into PACKAGE, replacing any symbols of the same names, and make
them shadowing symbols."
  (let ((target nil))
    (dolist (symbol (%symbols symbols) t)
      (check-type symbol symbol)
      (%call-with-live-package (or target package)
        (lambda (pkg checked)
          (setq target pkg)
          (multiple-value-bind (found status)
              (%find-symbol-locked (symbol-name symbol) pkg)
            (cond ((and (eq found symbol)
                          (member status '(:internal :external))
                          (member symbol (%package-shadowing-symbols pkg)))
                     nil)
                    (t (let ((lock (%check-lock-step pkg checked "Shadowing-importing" symbol)))
                         (cond (lock (values *retry-tag* lock))
                               (t (with-package-transition
                                    (when (and (member status '(:internal :external))
                                               (not (eq found symbol)))
                                      (%unintern-present found pkg)
                                      (setf (%package-shadowing-symbols pkg)
                                            (%publish (list-remove-if (lambda (other) (eq other found))
                                                                      (%package-shadowing-symbols pkg))))
                                      (when (eq (symbol-package found) pkg)
                                        (%object-set found ':symbol ':package nil)))
                                    (unless (%present-p-locked symbol pkg)
                                      (%add-internal pkg symbol))
                                    (%shadow-symbol symbol pkg))
                                  nil)))))))))))

(defun shadow (names &optional (package *package*))
  "Make symbols named NAMES present in PACKAGE as shadowing symbols."
  (let ((names (mapcar (lambda (name) (ensure-simple-string (string name))) (%symbols names)))
        (target nil))
    (dolist (name names t)
      (%call-with-live-package (or target package)
        (lambda (pkg checked)
          (setq target pkg)
          (multiple-value-bind (found status)
              (%find-symbol-locked name pkg)
            (cond ((and (member status '(:internal :external))
                          (member found (%package-shadowing-symbols pkg)))
                     nil)
                    (t (let ((lock (%check-lock-step pkg checked "Shadowing" name)))
                         (cond (lock (values *retry-tag* lock))
                               (t (let ((symbol (cond ((member status '(:internal :external)) found)
                                                      (t (let ((symbol (make-symbol (%copy-string name))))
                                                           (%object-set symbol ':symbol ':package pkg)
                                                           (%add-internal pkg symbol)
                                                           symbol)))))
                                    (%shadow-symbol symbol pkg))
                                  nil)))))))))))

(defun unintern (symbol &optional (package *package*))
  "Remove SYMBOL from PACKAGE, and return true if it was present."
  (check-type symbol symbol)
  (let ((keep-exposed nil))
    (%call-with-live-package package
      (lambda (pkg checked)
        (cond ((not (%present-p-locked symbol pkg)) nil)
              (t (let ((lock (%check-lock-step pkg checked "Uninterning" symbol)))
                     (cond (lock (values *retry-tag* lock))
                           (t (let ((exposed '()))
                                (when (member symbol (%package-shadowing-symbols pkg))
                                  (dolist (used (%package-use-list pkg))
                                    (multiple-value-bind (other found)
                                        (%table-find (%package-external-symbols used)
                                                     (symbol-name symbol) (%symbol-hash symbol))
                                      (when found
                                        (pushnew other exposed)))))
                                (cond ((and (cdr exposed) (not keep-exposed))
                                       (let ((first-exp (car exposed))
                                             (second-exp (car (cdr exposed))))
                                         (values *retry-tag*
                                                 (lambda ()
                                                   (%name-conflict pkg first-exp second-exp)
                                                   (setq keep-exposed t)))))
                                      (t (with-package-transition
                                           (%unintern-present symbol pkg)
                                           (setf (%package-shadowing-symbols pkg)
                                                 (%publish (list-remove-if
                                                            (lambda (other) (eq other symbol))
                                                            (%package-shadowing-symbols pkg))))
                                           (when (eq (symbol-package symbol) pkg)
                                             (%object-set symbol ':symbol ':package nil))
                                           (when (cdr exposed)
                                             (let ((chosen (car (last exposed))))
                                               (unless (%present-p-locked chosen pkg)
                                                 (%add-internal pkg chosen))
                                               (%shadow-symbol chosen pkg))))
                                         t))))))))))))

(defun use-package (packages &optional (package *package*))
  "Make PACKAGE use PACKAGES."
  (let ((used-list (%symbols packages))
        (target nil))
    (dolist (used-item used-list t)
      (let ((used-designator (%designator used-item))
            (used-target nil)
            (resolved-box (list '()))
            (locked-box (list '())))
        (%call-with-live-package (or target package)
          (lambda (pkg checked)
            (setq target pkg)
            (multiple-value-bind (used used-problem)
                  (%resolve-live-package (or used-target used-designator) used-item)
              (cond (used-problem (values *retry-tag* used-problem))
                      (t (setq used-target used)
                         (cond ((or (eq used pkg) (member used (%package-use-list pkg))) nil)
                               (t (let ((lock (%check-lock-step pkg checked "Using" used)))
                                    (cond (lock (values *retry-tag* lock))
                                          (t (let ((conflict nil))
                                               (%map-table
                                                (lambda (symbol)
                                                  (unless conflict
                                                    (setq conflict
                                                          (%resolve-conflict-step
                                                           pkg symbol resolved-box locked-box
                                                           (car checked)))))
                                                (%package-external-symbols used))
                                               (cond (conflict (values *retry-tag* conflict))
                                                     (t (with-package-transition
                                                          (setf (%package-use-list pkg)
                                                                (%publish
                                                                 (append (%package-use-list pkg)
                                                                         (list used)))
                                                                (%package-used-by-list used)
                                                                (%publish
                                                                 (cons pkg
                                                                       (%package-used-by-list used)))))
                                                        nil)))))))))))))))))

(defun unuse-package (packages &optional (package *package*))
  "Make PACKAGE no longer use PACKAGES."
  (let ((used-list (%symbols packages))
        (target nil))
    (dolist (used-item used-list t)
      (let ((used-designator (%designator used-item))
            (used-target nil))
        (%call-with-live-package (or target package)
          (lambda (pkg checked)
            (setq target pkg)
            (multiple-value-bind (used used-problem)
                  (%resolve-live-package (or used-target used-designator) used-item)
              (cond (used-problem (values *retry-tag* used-problem))
                      (t (setq used-target used)
                         (let ((lock (%check-lock-step pkg checked "Unusing" used)))
                           (cond (lock (values *retry-tag* lock))
                                 (t (with-package-transition
                                      (setf (%package-use-list pkg)
                                            (%publish
                                             (list-remove-if (lambda (other) (eq other used))
                                                             (%package-use-list pkg)))
                                            (%package-used-by-list used)
                                            (%publish
                                             (list-remove-if (lambda (other) (eq other pkg))
                                                             (%package-used-by-list used)))))
                                    nil))))))))))))


(defun %check-nicknames (nickname-strings package skipped-box)
  "Under *PACKAGE-LOCK*, return unique nickname strings for PACKAGE, or NIL and
a CERROR thunk for the first nickname that names another package."
  (let ((result '()))
    (dolist (nickname nickname-strings (values (nreconc result nil) nil))
      (unless (member nickname (car skipped-box) :test 'string=)
        (let ((other (%named-package nickname)))
          (cond ((and other (not (eq other package)))
                   (return (values nil
                                   (lambda ()
                                     (cerror "Leave out the nickname."
                                             'simple-package-error
                                             :package other
                                             :format-control "The nickname ~S already names ~S."
                                             :format-arguments (list nickname other))
                                     (push nickname (car skipped-box))))))
                  ((not (member nickname result :test 'string=))
                   (push nickname result))))))))

(defun %resolve-use-list (use-items)
  "Under *PACKAGE-LOCK*, resolve USE-ITEMS to unique live packages in order, or
return NIL and an error thunk."
  (let ((result '()))
    (dolist (item use-items (values (nreconc result nil) nil))
      (multiple-value-bind (used problem)
          (%resolve-live-package (%designator item) item)
        (when problem
          (return (values nil problem)))
        (unless (member used result)
          (push used result))))))

(defun %check-initial-use-conflicts (package-name used-packages shadowed-box)
  "Under *PACKAGE-LOCK*, check USED-PACKAGES in order for conflicting external
symbols. Return shadowing symbols to install, or NIL and a CERROR thunk."
  (when (null (cdr used-packages))
    (return-from %check-initial-use-conflicts (values '() nil)))
  (let ((seen (make-hash-table :test 'equal))
        (shadows '()))
    (dolist (used used-packages (values (nreconc shadows nil) nil))
      (let ((conflict nil))
        (%map-table
         (lambda (symbol)
           (unless conflict
             (let ((sname (symbol-name symbol)))
                 (multiple-value-bind (prior present-p) (gethash sname seen)
                   (cond ((not present-p)
                          (setf (gethash sname seen) symbol))
                         ((eq prior symbol) nil)
                         ((member sname (car shadowed-box) :test 'string=)
                          (pushnew prior shadows))
                         (t (setq conflict
                                  (lambda ()
                                    (cerror "Keep the symbol that is accessible now."
                                            'simple-package-error
                                            :package package-name
                                            :format-control "~S conflicts with ~S, which is accessible in ~A."
                                            :format-arguments (list symbol prior package-name))
                                    (push sname (car shadowed-box))))))))))
         (%package-external-symbols used))
        (when conflict
          (return (values nil conflict)))))))

(defun make-package (name &key nicknames (use '()))
  "Make and return a new package named NAME with NICKNAMES, using USE. If NAME
already names a package, a correctable error is signaled; continuing returns
that package."
  (let ((name (string name))
        (nickname-strings (mapcar 'string nicknames))
        (use-items (%symbols use))
        (return-existing nil)
        (skipped-box (list '()))
        (shadowed-box (list '())))
    (dolist (item use-items)
      (%designator item))
    (with-package-operation
      (let ((existing (%named-package name)))
        (cond (existing
                 (cond (return-existing existing)
                       (t (values *retry-tag*
                                  (lambda ()
                                    (cerror "Return the existing package."
                                            'simple-package-error
                                            :package name
                                            :format-control "A package named ~S already exists."
                                            :format-arguments (list name))
                                    (setq return-existing t))))))
              (t (multiple-value-bind (clean-nicknames problem)
                       (%check-nicknames nickname-strings nil skipped-box)
                     (cond (problem (values *retry-tag* problem))
                           (t (multiple-value-bind (used-packages use-problem)
                                  (%resolve-use-list use-items)
                                (cond (use-problem (values *retry-tag* use-problem))
                                      (t (multiple-value-bind (shadows conflict)
                                             (%check-initial-use-conflicts
                                              name used-packages shadowed-box)
                                           (cond (conflict (values *retry-tag* conflict))
                                                 (t (let ((package (%make-package-object)))
                                                      (setf (%package-name package) (%copy-string name)
                                                            (%package-nicknames package)
                                                            (mapcar '%copy-string clean-nicknames)
                                                            (%package-use-list package) used-packages
                                                            (%package-shadowing-symbols package) shadows
                                                            (%package-internal-symbols package)
                                                            (cond (shadows (%table-of shadows))
                                                                  (t (%make-table 8)))
                                                            (%package-external-symbols package)
                                                            (%make-table 8))
                                                      (with-package-transition
                                                        (dolist (used used-packages)
                                                          (setf (%package-used-by-list used)
                                                                (%publish
                                                                 (cons package
                                                                       (%package-used-by-list used)))))
                                                        (progn
                                                          (%set-all-packages (append (%all-packages) (list package)))
                                                          (%index-names package (cons (%package-name package) (%package-nicknames package)))))
                                                      package))))))))))))))))

(defun rename-package (package new-name &optional new-nicknames)
  "Give PACKAGE the name NEW-NAME and the nicknames NEW-NICKNAMES."
  (let ((new-name (string new-name))
        (nickname-strings (mapcar 'string new-nicknames))
        (skipped-box (list '())))
    (%call-with-live-package package
      (lambda (pkg checked)
        (let ((lock (%check-lock-step pkg checked "Renaming")))
          (cond (lock (values *retry-tag* lock))
                  (t (let ((other (%named-package new-name)))
                       (cond ((and other (not (eq other pkg)))
                              (values *retry-tag*
                                      (lambda ()
                                        (error 'simple-package-error
                                               :package other
                                               :format-control "A package named ~S already exists."
                                               :format-arguments (list new-name)))))
                             (t (multiple-value-bind (clean-nicknames nick-problem)
                                    (%check-nicknames nickname-strings pkg skipped-box)
                                  (cond (nick-problem (values *retry-tag* nick-problem))
                                        (t (let ((copied (%copy-string new-name))
                                                 (copied-nicks (mapcar '%copy-string clean-nicknames)))
                                             (with-package-transition
                                               (%publish copied-nicks)
                                               (setf (%package-name pkg) copied
                                                     (%package-nicknames pkg) copied-nicks)
                                               (%index-packages)))
                                           pkg)))))))))))))

(defun delete-package (package)
  "Delete PACKAGE, and return true if it existed. Its symbols whose home it was
then have no home package, and it no longer holds any symbols. A correctable
error is signaled if PACKAGE names no package, or if other packages use it;
continuing returns NIL, or makes them stop using it."
  (let ((designator (%designator package))
        (target nil)
        (missing-continued nil)
        (checked (list nil))
        (unuse-users nil)
        (unlocked-users '()))
    (with-package-operation
      (let ((found (cond (target target)
                           (t (find-package designator)))))
        (cond ((null found)
                 (cond (missing-continued nil)
                       (t (values *retry-tag*
                                  (lambda ()
                                    (cerror "Return NIL."
                                            'simple-package-error
                                            :package package
                                            :format-control "There is no package named ~S."
                                            :format-arguments (list designator))
                                    (setq missing-continued t))))))
              ((null (%package-name found)) nil)
              (t (setq target found)
                   (let ((lock (%check-lock-step found checked "Deleting")))
                     (cond (lock (values *retry-tag* lock))
                           ((and (%package-used-by-list found) (not unuse-users))
                            (let ((found-name (%package-name found))
                                  (user-names (mapcar '%package-name (%package-used-by-list found))))
                              (values *retry-tag*
                                      (lambda ()
                                        (cerror "Make them stop using it."
                                                'simple-package-error
                                                :package found
                                                :format-control "~A is used by ~S."
                                                :format-arguments (list found-name user-names))
                                        (setq unuse-users t)))))
                           (t (let ((locked-user
                                      (dolist (user (%package-used-by-list found) nil)
                                        (when (and (not (member user unlocked-users))
                                                   (%locked-violation-p user))
                                          (push user unlocked-users)
                                          (return user)))))
                                (cond (locked-user
                                       (values *retry-tag*
                                               (lambda ()
                                                 (%signal-package-locked locked-user "Unusing" found))))
                                      (t (%delete-package found)
                                         t))))))))))))

(defun %delete-package (package)
  "Under *PACKAGE-LOCK*, delete PACKAGE, detaching all use and local-nickname
relationships and clearing its symbols' home package before clearing its name."
  (let ((old-internal (%package-internal-symbols package))
        (old-external (%package-external-symbols package))
        (empty-internal (%make-table 2))
        (empty-external (%make-table 2)))
    (with-package-transition
      (dolist (user (%package-used-by-list package))
        (setf (%package-use-list user)
              (%publish (list-remove-if (lambda (other) (eq other package))
                                          (%package-use-list user)))))
      (dolist (used (%package-use-list package))
        (setf (%package-used-by-list used)
              (%publish (list-remove-if (lambda (other) (eq other package))
                                          (%package-used-by-list used)))))
      (dolist (other (%all-packages))
        (when (rassoc package (%package-local-nicknames other))
          (%set-local-nicknames other (list-remove-if (lambda (entry) (eq (cdr entry) package))
                                                      (%package-local-nicknames other)))))
      (%set-all-packages (list-remove-if (lambda (other) (eq other package)) (%all-packages)))
      (remhash package *locked-packages*)
      (%index-packages)
      (%set-local-nicknames package '())
      (%publish nil)
      (setf (%package-use-list package) '()
            (%package-used-by-list package) '()
            (%package-local-nicknames package) '()
            (%package-internal-symbols package) empty-internal
            (%package-external-symbols package) empty-external
            (%package-shadowing-symbols package) '()
            (%package-source package) nil)
      (flet ((disown (symbol)
                 (when (eq (symbol-package symbol) package)
                   (%object-set symbol ':symbol ':package nil))))
        (%map-table #'disown old-internal)
        (%map-table #'disown old-external))
      (%publish nil)
      (setf (%package-name package) nil
            (%package-nicknames package) '()))))

(defun %package-symbols (package internal external inherited)
  (let ((symbols '()))
    (when internal
      (%map-table (lambda (symbol) (push symbol symbols))
                    (%package-internal-symbols package)))
    (when external
      (%map-table (lambda (symbol) (push symbol symbols))
                    (%package-external-symbols package)))
    (when inherited
      (dolist (used (%package-use-list package))
        (%map-table (lambda (symbol)
                        (multiple-value-bind (found status)
                            (%find-symbol-locked (symbol-name symbol) package)
                        (when (and (eq found symbol) (eq status ':inherited))
                            (push symbol symbols))))
                    (%package-external-symbols used))))
    (nreconc symbols nil)))

(defun map-symbols (function package &key (internal t) (external t) inherited)
  "Call FUNCTION on the symbols of PACKAGE: its internal, external, and inherited
symbols, as requested."
  (let* ((package (%package package))
         (symbols (with-package-lock
                      (%package-symbols package internal external inherited))))
    (dolist (symbol symbols nil)
      (funcall function symbol))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %do-symbols (variable packages arguments result body)
    "Return a form that calls MAP-SYMBOLS on each of PACKAGES with ARGUMENTS and
a function of VARIABLE whose body is the tagbody BODY, and returns RESULT."
    (multiple-value-bind (declarations forms) (parse-body body)
      (let ((function (gensym "FUNCTION")))
        `(block nil
           (let ((,function (lambda (,variable)
                              (declare (ignorable ,variable))
                              ,@declarations
                              (tagbody ,@forms))))
             (dolist (package ,packages)
               (map-symbols ,function package ,@arguments)))
           (let ((,variable nil))
             (declare (ignorable ,variable))
             (locally ,@declarations ,result)))))))

(defmacro do-symbols ((variable &optional (package '*package*) result) &body body)
  "Evaluate BODY with VARIABLE bound to each symbol accessible in PACKAGE."
  (%do-symbols variable `(list ,package) '(:inherited t) result body))

(defmacro do-external-symbols ((variable &optional (package '*package*) result) &body body)
  "Evaluate BODY with VARIABLE bound to each external symbol of PACKAGE."
  (%do-symbols variable `(list ,package) '(:internal nil) result body))

(defmacro do-all-symbols ((variable &optional result) &body body)
  "Evaluate BODY with VARIABLE bound to each symbol present in any package."
  (%do-symbols variable '(list-all-packages) '() result body))

(defmacro with-package-iterator ((name package-list-form &rest symbol-types) &body body)
  "Evaluate BODY with NAME defined as a local macro, each call of which returns
the next symbol accessible in the packages of PACKAGE-LIST-FORM, a package
designator or a list of them, with one of SYMBOL-TYPES: :INTERNAL, :EXTERNAL,
or :INHERITED. The four values are true, the symbol, its accessibility, and
the package; after the last symbol, a call returns NIL."
  (when (or (null symbol-types)
            (notevery (lambda (type) (member type '(:internal :external :inherited))) symbol-types))
    (error 'simple-program-error
           :format-control "WITH-PACKAGE-ITERATOR needs symbol types among :INTERNAL, :EXTERNAL, and :INHERITED, not ~S."
           :format-arguments (list symbol-types)))
  (let ((entries (gensym "ENTRIES")))
    `(let ((,entries (%iterator-entries ,package-list-form ',symbol-types)))
       (macrolet ((,name () (list '%iterator-values (list 'pop ',entries))))
         ,@body))))

(defun %iterator-entries (packages types)
  "Return a list of (symbol accessibility package) for the symbols of PACKAGES
of the accessibilities TYPES."
  (let ((entries '()))
    (dolist (package (cond ((listp packages) packages) (t (list packages))))
      (let ((package (%package package)))
        (dolist (type types)
          (map-symbols (lambda (symbol) (push (list symbol type package) entries))
                       package
                       :internal (eq type ':internal)
                       :external (eq type ':external)
                       :inherited (eq type ':inherited)))))
    (nreverse entries)))

(defun %iterator-values (entry)
  (cond (entry (values t (car entry) (car (cdr entry)) (car (cdr (cdr entry)))))
        (t nil)))

;;;; Shaking

(defun %weak-holder (package keep-symbol-p)
  "Empty the tables of PACKAGE, and return what holds its symbols meanwhile: a
list of the kept symbols and their statuses, a weak vector of the others and a
list of their statuses, and a weak vector of its shadowing symbols."
  (let ((kept '())
        (others '())
        (statuses '()))
    (dolist (status '(:internal :external))
      (%map-table (lambda (symbol)
                    (cond ((or (null symbol) (eq symbol t) (funcall keep-symbol-p symbol))
                           (push (cons symbol status) kept))
                          (t (push symbol others)
                             (push status statuses))))
                  (cond ((eq status ':internal) (%package-internal-symbols package))
                        (t (%package-external-symbols package)))))
    (let ((weak (make-weak-vector (list-length others)))
          (shadowing (make-weak-vector (list-length (%package-shadowing-symbols package))))
          (index 0))
      (dolist (symbol others)
        (setf (weak-vector-ref weak index) symbol)
        (setq index (+ index 1)))
      (setq index 0)
      (dolist (symbol (%package-shadowing-symbols package))
        (setf (weak-vector-ref shadowing index) symbol)
        (setq index (+ index 1)))
      (let ((internal (%make-table 2))
            (external (%make-table 2)))
        (%publish nil)
        (setf (%package-internal-symbols package) internal
              (%package-external-symbols package) external
              (%package-shadowing-symbols package) '()))
      (list package kept weak statuses shadowing))))

(defun %table-of (symbols)
  "Return a table of SYMBOLS, a list, sized as if they had been added one by
one, so that it is not copied as it fills."
  (let ((count (list-length symbols))
        (capacity 2))
    (loop
      (when (>= capacity (* 2 (+ count 1)))
        (return))
      (setq capacity (* 2 capacity)))
    (let ((table (%make-table capacity)))
      (dolist (symbol symbols table)
        (%table-put table symbol)))))

(defun %restore-package (holder)
  "Fill the tables of the package of HOLDER with its kept symbols and those of
its weak vector that survived, and return the number that did not."
  (let ((package (car holder))
        (internal '())
        (external '())
        (shadowing-list '())
        (lost 0))
    (flet ((add (symbol status)
             (cond ((eq status ':internal) (push symbol internal))
                   (t (push symbol external)))))
      (dolist (entry (car (cdr holder)))
        (add (car entry) (cdr entry)))
      (let ((weak (car (cdr (cdr holder))))
            (index 0))
        (dolist (status (car (cdr (cdr (cdr holder)))))
          (let ((symbol (weak-vector-ref weak index)))
            (cond (symbol (add symbol status))
                  (t (setq lost (+ lost 1)))))
          (setq index (+ index 1))))
      (let ((shadowing (car (cdr (cdr (cdr (cdr holder)))))))
        (dotimes (i (%header-info shadowing))
          (let ((symbol (weak-vector-ref shadowing i)))
            (when symbol
              (push symbol shadowing-list))))))
    (let ((internal-table (%table-of internal))
          (external-table (%table-of external)))
      (%publish nil)
      (setf (%package-shadowing-symbols package) shadowing-list
            (%package-internal-symbols package) internal-table
            (%package-external-symbols package) external-table))
    lost))

(defvar *weak-package-tables* '()
  "The holders of the symbols of the packages whose tables are weak, which
RESTORE-PACKAGE-TABLES puts back.")

(defun weaken-package-tables (keep-symbol-p keep-package-p)
  "Make the packages that KEEP-PACKAGE-P does not accept hold their symbols
weakly, except NIL, T, and those that KEEP-SYMBOL-P accepts, until
RESTORE-PACKAGE-TABLES, so that a full collection meanwhile removes the
symbols that nothing else refers to. Return the number of symbols held weakly."
  (let ((count 0))
    (setq *weak-package-tables*
          (mapcan (lambda (package)
                    (cond ((funcall keep-package-p package) '())
                          (t (let ((holder (%weak-holder package keep-symbol-p)))
                               (setq count (+ count (%header-info (car (cdr (cdr holder))))))
                               (list holder)))))
                  (%all-packages)))
    count))

(defun weak-package-holders ()
  "Return what holds the symbols of the packages whose tables are weak, until
RESTORE-PACKAGE-TABLES."
  *weak-package-tables*)

(defun %own-symbols-p (package)
  "True if a symbol in the tables of PACKAGE has PACKAGE as its home."
  (dolist (table (list (%package-internal-symbols package) (%package-external-symbols package))
                 nil)
    (%map-table (lambda (symbol)
                  (when (eq (symbol-package symbol) package)
                    (return-from %own-symbols-p t)))
                table)))

(defun restore-package-tables ()
  "Rebuild the package tables that WEAKEN-PACKAGE-TABLES made weak from the
symbols that remain, delete those packages left with no symbols of their own,
other than COMMON-LISP, COMMON-LISP-USER, and KEYWORD, and return the number of
symbols that did not remain."
  (let ((holders *weak-package-tables*)
        (lost 0))
    (setq *weak-package-tables* '())
    (dolist (holder holders)
      (setq lost (+ lost (%restore-package holder))))
    (without-package-locks
      (with-package-lock
        (dolist (holder holders)
          (let ((package (car holder)))
            (when (and (not (%own-symbols-p package))
                       (not (member (%package-name package)
                                    '("COMMON-LISP" "COMMON-LISP-USER" "KEYWORD")
                                    :test 'string=)))
              (%delete-package package))))))
    lost))

(defun find-all-symbols (name)
  "Return the symbols named NAME present in any package."
  (let* ((name (%simple-name (string name)))
         (hash (name-hash name)))
    (flet ((find-all ()
             (let ((result '()))
               (dolist (package (%all-packages) result)
                 (let ((symbol (%primitive 'find-in-table (%package-external-symbols package)
                                           name hash)))
                   (when (eql symbol +empty-slot+)
                     (setq symbol (%primitive 'find-in-table (%package-internal-symbols package)
                                              name hash)))
                   (unless (or (eql symbol +empty-slot+) (member symbol result))
                     (push symbol result)))))))
      (let ((end (%transition-end)))
        (%primitive 'memory-barrier)
        (let ((result (find-all)))
          (%primitive 'memory-barrier)
          (cond ((eql end (%transition-begin)) result)
                (t (with-package-lock (find-all)))))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %constant-designator (form)
    "Return FORM if it is a string, a keyword, or a quoted symbol, or else NIL."
    (cond ((stringp form) form)
          ((keywordp form) form)
          ((and (consp form) (eq (car form) 'quote) (consp (cdr form)) (null (cdr (cdr form)))
                (car (cdr form)) (symbolp (car (cdr form))))
           form)
          (t nil))))

;; A package that is named by a constant is looked up once.
(define-compiler-macro find-package (&whole form name)
  (let ((name (%constant-designator name)))
    (cond (name `(%remembered-package (load-time-value (list nil)) ,name))
          (t form))))

(define-compiler-macro find-symbol (&whole form string &optional package)
  (let ((name (%constant-designator package)))
    (cond (name `(find-symbol ,string (%remembered-designator (load-time-value (list nil)) ,name)))
          (t form))))

(define-compiler-macro intern (&whole form string &optional package)
  (let ((name (%constant-designator package)))
    (cond (name `(intern ,string (%remembered-designator (load-time-value (list nil)) ,name)))
          (t form))))

(defvar *gentemp-counter* 0
  "The number that GENTEMP tries next.")

(defun gentemp (&optional (prefix "T") (package *package*))
  "Intern and return a new symbol in PACKAGE whose name is PREFIX followed by a
number."
  (check-type prefix string)
  (%call-with-live-package package
    (lambda (pkg checked)
      (loop
        (let ((builder (make-builder)))
          (builder-add-string builder prefix)
          (builder-add-integer builder (setq *gentemp-counter* (+ *gentemp-counter* 1)))
          (let* ((name (ensure-simple-string (builder-string builder))))
            (unless (%find-symbol-locked name pkg)
              (let ((lock (%check-lock-step pkg checked "Interning" name)))
                (cond (lock (return (values *retry-tag* lock)))
                      (t (let ((symbol (make-symbol name)))
                           (%object-set symbol ':symbol ':package pkg)
                           (cond ((eq pkg (%keyword-package))
                                  (%object-set symbol ':symbol ':value symbol)
                                  (%add-external pkg symbol))
                                 (t (%add-internal pkg symbol)))
                           (return symbol))))))))))))

;;;; Definitions

(defun %in-package (name)
  (setq *package*
        (%call-with-live-package name
          (lambda (pkg checked)
            (declare (ignore checked))
            pkg))))

(defun %option-names (key value)
  "Return the symbol names that the normalized DEFPACKAGE option KEY with VALUE
gives."
  (cond ((member key '(:import-from :shadowing-import-from)) (cdr value))
        (t value)))

(defun %check-disjoint (options keys)
  "Signal a PROGRAM-ERROR if two of the normalized DEFPACKAGE OPTIONS with
different KEYS give the same symbol name."
  (let ((seen (make-hash-table :test 'equal)))
    (do ((tail options (cdr (cdr tail))))
        ((null tail))
      (let ((key (car tail)))
        (when (member key keys)
          (dolist (name (%option-names key (car (cdr tail))))
            (let ((other (gethash name seen)))
              (when (and other (not (eq other key)))
                (error 'simple-program-error
                       :format-control "DEFPACKAGE gives the name ~S in both ~S and ~S."
                       :format-arguments (list name other key)))
              (setf (gethash name seen) key))))))))

(defun %check-defpackage (options)
  "Signal a PROGRAM-ERROR if the normalized DEFPACKAGE OPTIONS give :SIZE or
:DOCUMENTATION twice, or a symbol name in two of :SHADOW, :INTERN, :IMPORT-FROM,
and :SHADOWING-IMPORT-FROM, or in both :EXPORT and :INTERN."
  (let ((seen '()))
    (do ((tail options (cdr (cdr tail))))
        ((null tail))
      (when (member (car tail) '(:size :documentation))
        (when (member (car tail) seen)
          (error 'simple-program-error
                 :format-control "DEFPACKAGE has more than one ~S option."
                 :format-arguments (list (car tail))))
        (push (car tail) seen))))
  (%check-disjoint options '(:shadow :intern :import-from :shadowing-import-from))
  (%check-disjoint options '(:export :intern)))

(defun %ensure-package (name)
  (let ((name (string name)))
    (or (let ((found (find-package name)))
          (and found (%package-name found) found))
        (with-package-lock
          (or (let ((found (find-package name)))
                (and found (%package-name found) found))
              (let ((package (%make-package-object)))
                (setf (%package-name package) (%copy-string name)
                      (%package-internal-symbols package) (%make-table 8)
                      (%package-external-symbols package) (%make-table 8))
                (progn
                  (%set-all-packages (append (%all-packages) (list package)))
                  (%index-names package (list (%package-name package))))
                package))))))

(defun %same-strings-p (a b)
  (and (= (length a) (length b))
       (every 'string= a b)))

(defun %set-package-nicknames (package nicknames)
  (let ((nickname-strings (mapcar 'string nicknames))
        (skipped-box (list '())))
    (%call-with-live-package package
      (lambda (pkg checked)
        (multiple-value-bind (clean conflict)
            (%check-nicknames nickname-strings pkg skipped-box)
          (cond (conflict (values *retry-tag* conflict))
                ((%same-strings-p clean (%package-nicknames pkg)) pkg)
                (t (let ((lock (%check-lock-step pkg checked "Renaming")))
                     (cond (lock (values *retry-tag* lock))
                           (t (let ((added (mapcar '%copy-string clean))
                                    (old (%package-nicknames pkg)))
                                (with-package-transition
                                  (setf (%package-nicknames pkg) (%publish added))
                                  (cond (old (%index-packages))
                                        (t (%index-names pkg added)))))
                              pkg))))))))))

(defun %defpackage (name options &optional source-file source-position)
  "Define or update the package NAME from OPTIONS, a property list of normalized
DEFPACKAGE options, and return it."
  (%check-defpackage options)
  (let ((package (%ensure-package name))
        (nicknames '())
        (nicknames-p nil))
    (do ((tail options (cdr (cdr tail))))
        ((null tail))
      (when (eq (car tail) ':nicknames)
        (setq nicknames (append nicknames (car (cdr tail)))
              nicknames-p t)))
    (when nicknames-p
      (%set-package-nicknames package nicknames))
    ;; The standard's order: shadowing, then use, then importing and
    ;; interning, then exporting.
    (dolist (keys '((:shadow :shadowing-import-from) (:use) (:import-from :intern)
                    (:export) (:local-nicknames) (:documentation)))
      (do ((tail options (cdr (cdr tail))))
          ((null tail))
        (let ((value (car (cdr tail))))
          (when (member (car tail) keys)
            (case (car tail)
              ((:shadow) (shadow value package))
              ((:shadowing-import-from)
               (shadowing-import (mapcar (lambda (name) (%find-accessible (car value) name))
                                         (cdr value))
                                 package))
              ((:use) (use-package value package))
              ((:import-from)
               (import (mapcar (lambda (name) (%find-accessible (car value) name)) (cdr value))
                       package))
              ((:intern) (dolist (name value) (intern name package)))
              ((:export) (export (mapcar (lambda (name) (intern name package)) value) package))
              ((:local-nicknames)
               (dolist (entry value)
                 (add-package-local-nickname (car entry) (car (cdr entry)) package)))
              ((:documentation) (setf (documentation package t) value))
              (otherwise nil))))))
    (when (or (not (boundp '*definition-sources-enabled*)) *definition-sources-enabled*)
      (let ((file (unwrap-source-file source-file)))
        (set-package-source package (and file (cons file source-position)))))
    package))

(defun %find-accessible (package-name name)
  "Return the symbol named NAME accessible in the package PACKAGE-NAME. If there
is none, a correctable error is signaled; continuing interns one there."
  (let ((package (%package package-name)))
    (multiple-value-bind (symbol status) (find-symbol name package)
      (cond (status symbol)
            (t (cerror "Intern it."
                       'simple-package-error
                       :package package
                       :format-control "There is no symbol ~A in ~A."
                       :format-arguments (list name (package-name package)))
               (values (intern name package)))))))
