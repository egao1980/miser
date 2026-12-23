(defpackage #:miser-internal/kernel/packages
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/kernel/setf)
  (:import-from #:miser-internal/kernel/early-macros #:parse-body #:*package-lock-hook*)
  (:import-from #:miser-internal/kernel/environment
                #:*definition-sources-enabled* #:unwrap-source-file)
  (:import-from #:miser-internal/kernel/symbols
                #:name-hash #:package-documentation #:set-package-documentation
                #:package-source #:set-package-source)
  (:import-from #:miser-internal/kernel/lists #:list-remove-if)
  (:import-from #:miser-internal/kernel/defstruct #:find-layout)
  (:import-from #:miser-internal/kernel/strings
                #:make-builder #:builder-add-string #:builder-add-integer #:builder-string
                #:ensure-simple-string)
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
   #:restore-package-tables)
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
  internal-symbols external-symbols documentation source)

(defun %print-package (package stream)
  (when *print-readably*
    (error 'print-not-readable :object package))
  (format stream "#<PACKAGE ~S>" (%package-name package)))

(defun package-documentation (package)
  "Return the documentation of PACKAGE: a string, the offset of a string record in
the image's cold section, where genesis puts the docstrings of Miser's own
packages, or NIL."
  (%package-documentation package))

(defun set-package-documentation (package documentation)
  "Set the documentation of PACKAGE to DOCUMENTATION, a string or NIL, and return
DOCUMENTATION."
  (setf (%package-documentation package) documentation))

(defun package-source (package)
  "Return the source location (file . position) of PACKAGE, or NIL."
  (%package-source package))

(defun set-package-source (package source)
  "Set the source location of PACKAGE to SOURCE, (file . position) or NIL, and
return SOURCE."
  (setf (%package-source package) source))

(defun %all-packages ()
  (svref (vm-root lisp-roots) 0))

(defun %set-all-packages (packages)
  (%set-svref (vm-root lisp-roots) 0 packages))

(dolist (package (%all-packages))
  (%object-set package ':structure-instance ':layout (find-layout 'package t)))

(defvar *package* (find-package "COMMON-LISP-USER")
  "The current package.")

;;;; Symbol tables

;;; A mutable table is an odd-length vector: the number of slots in use, then the
;;; hash and the symbol of each slot, open-addressed with linear probing from
;;; the hash of the symbol's name, which its header holds. An empty slot's hash
;;; is NIL. A removed symbol leaves its slot in use, with the hash T, so that no
;;; symbol moves under a thread that reads the table; a symbol added later may
;;; take the slot, and the table is rebuilt without such slots when it grows.
;;;
;;; A packed table is an even-length vector of symbols, with 0 for an empty
;;; slot (both NIL and T can be present). It uses the hash in the symbol's
;;; header, and needs neither a count nor tombstones.

(declaim (inline %packed-table-p %table-capacity %symbol-hash %packed-slot))

(defun %packed-table-p (table)
  (zerop (logand (%header-info table) 1)))

(defun %make-table (capacity)
  (let ((table (%allocate-vector ':simple-vector (+ 1 (* 2 capacity)))))
    (%set-svref table 0 0)
    table))

(defun %table-capacity (table)
  (ash (- (%header-info table) 1) -1))

(defun %symbol-hash (symbol)
  "Return the hash of the name of SYMBOL, which its header holds."
  (logand (%header-info symbol) #xFFFFFFFF))

(defun %packed-slot (table name hash)
  "Return the slot of NAME in the packed TABLE, or the first empty slot."
  (let ((size (%header-info table)))
    (do ((i (rem hash size) (rem (1+ i) size)))
        (nil)
      (let ((symbol (svref table i)))
        (cond ((eql symbol 0) (return i))
              ((and (eql hash (%symbol-hash symbol)) (string= name (symbol-name symbol)))
               (return i)))))))

(defun %table-find (table name hash)
  "Return the symbol named NAME in TABLE, and true if it is there."
  (when (%packed-table-p table)
    (let ((symbol (svref table (%packed-slot table name hash))))
      (return-from %table-find (if (eql symbol 0) (values nil nil) (values symbol t)))))
  (let* ((mask (- (%table-capacity table) 1))
         (index (logand hash mask)))
    (loop
      (let ((entry-hash (svref table (+ 1 (* 2 index)))))
        (cond ((null entry-hash) (return (values nil nil)))
              ((and (eql entry-hash hash)
                    (string= (symbol-name (svref table (+ 2 (* 2 index)))) name))
               (return (values (svref table (+ 2 (* 2 index))) t))))
        (setq index (logand (+ index 1) mask))))))

(defun %table-insert (table symbol)
  "Put SYMBOL, which TABLE does not hold, in the first empty or removed slot of
TABLE from its hash, and return TABLE, which must have room."
  (let* ((hash (%symbol-hash symbol))
         (mask (- (%table-capacity table) 1))
         (index (logand hash mask)))
    (loop
      (let ((entry-hash (svref table (+ 1 (* 2 index)))))
        (when (or (null entry-hash) (eq entry-hash t))
          (%set-svref table (+ 2 (* 2 index)) symbol)
          (%set-svref table (+ 1 (* 2 index)) hash)
          (when (null entry-hash)
            (%set-svref table 0 (+ (svref table 0) 1)))
          (return table)))
      (setq index (logand (+ index 1) mask)))))

(defun %map-table (function table)
  (cond ((%packed-table-p table)
         (dotimes (i (%header-info table))
           (let ((symbol (svref table i)))
             (unless (eql symbol 0)
               (funcall function symbol)))))
        (t
         (dotimes (i (%table-capacity table))
           (let ((hash (svref table (+ 1 (* 2 i)))))
             (when (and hash (not (eq hash t)))
               (funcall function (svref table (+ 2 (* 2 i))))))))))

(defun %copy-table (table)
  "Return a mutable copy of TABLE with room for one more symbol."
  (let ((symbols '()))
    (%map-table (lambda (symbol) (push symbol symbols)) table)
    (%table-of symbols)))

(defun %table-add (table symbol)
  "Return TABLE, or a copy of it rebuilt with room, with SYMBOL added."
  (when (or (%packed-table-p table)
            (> (* 2 (+ (svref table 0) 1)) (%table-capacity table)))
    (setq table (%copy-table table)))
  (%table-insert table symbol))

(defun %table-remove (table symbol)
  "Return TABLE without SYMBOL, copying a packed table only if SYMBOL is there."
  (when (%packed-table-p table)
    (let ((slot (%packed-slot table (symbol-name symbol) (%symbol-hash symbol))))
      (unless (eq symbol (svref table slot))
        (return-from %table-remove table)))
    (setq table (%copy-table table)))
  (let* ((mask (- (%table-capacity table) 1))
         (index (logand (%symbol-hash symbol) mask)))
    (loop
      (let ((entry-hash (svref table (+ 1 (* 2 index)))))
        (cond ((null entry-hash) (return table))
              ((and (not (eq entry-hash t)) (eq (svref table (+ 2 (* 2 index))) symbol))
               (%set-svref table (+ 1 (* 2 index)) t)
               (%set-svref table (+ 2 (* 2 index)) nil)
               (return table))))
      (setq index (logand (+ index 1) mask)))))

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
    (let ((packed (make-array (max 2 (* 2 count)) :initial-element 0)))
      (%map-table (lambda (symbol)
                    (let ((slot (%packed-slot packed (symbol-name symbol) (%symbol-hash symbol))))
                      (%set-svref packed slot symbol)))
                  table)
      packed)))

(defun call-with-packed-package-tables (function)
  "Call the image writer FUNCTION with the implementation packages' tables
packed. The release world is saved before the system packages are locked."
  (let ((saved '()))
    (unwind-protect
         (progn
           (dolist (package (%all-packages))
             (when (%implementation-name-p (%package-name package))
               (let ((internal (%package-internal-symbols package))
                     (external (%package-external-symbols package)))
                 (unless (and (%packed-table-p internal) (%packed-table-p external))
                   (push (list package internal external) saved)
                   (setf (%package-internal-symbols package) (%pack-table internal)
                         (%package-external-symbols package) (%pack-table external))))))
           (funcall function))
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

(defvar *locked-packages* (make-hash-table :test 'eq)
  "The locked packages, as the keys of a table.")

(defvar *ignore-package-locks* nil
  "True while package locks are ignored.")

(defun package-locked-p (package)
  "True if PACKAGE is locked."
  (and (gethash (%package package) *locked-packages*) t))

(defun lock-package (package)
  "Lock PACKAGE, and return T."
  (setf (gethash (%package package) *locked-packages*) t)
  t)

(defun unlock-package (package)
  "Unlock PACKAGE, and return T."
  (remhash (%package package) *locked-packages*)
  t)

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
  (unless *system-packages-locked-p*
    (setq *system-packages-locked-p* t)
    (dolist (package (%all-packages))
      (let ((name (%package-name package)))
        (when (or (string= name "COMMON-LISP")
                  (%implementation-name-p name)
                  (member name '("MISER-EXT" "MISER-DEBUG" "MISER-SYS" "MISER-MOP" "MISER-EXE" "MISER-JIT")
                          :test 'string=))
          (lock-package package)))))
  t)

(defun %check-package (package operation &optional name)
  "Signal a continuable PACKAGE-LOCKED-ERROR if OPERATION on PACKAGE, described
by its name and NAME, violates the package's lock."
  (when (and (not *ignore-package-locks*) (gethash package *locked-packages*))
    (cerror "Ignore the package lock." 'package-locked-error
            :package package :operation operation :name name)))

(defun %check-symbol (operation name)
  "Check the lock on the home package of the symbol of the function name NAME."
  (let* ((symbol (cond ((consp name) (car (cdr name))) (t name)))
         (package (and (symbolp symbol) (symbol-package symbol))))
    (when package
      (%check-package package operation symbol))))

(setq *package-lock-hook* '%check-symbol)

;;;; Finding packages

(defun %name (designator)
  (cond ((packagep designator) (%package-name designator))
        (t (string designator))))

(defun %named-p (package name)
  (or (string= (%package-name package) name)
      (member name (%package-nicknames package) :test 'string=)))

(defvar *package-cache* (make-array 256 :initial-element nil)
  "Packages found by name, as (name . package) entries at the index that the
hash of the name gives, so that most lookups do not search every package. An
entry is used only while its package still has the name, so renaming and
deleting packages need not update it.")

(defun %named-package (name)
  "Return the package whose name or nickname is NAME, ignoring local nicknames.
Cold initialization finds packages before the cache exists."
  (let* ((name (ensure-simple-string name))
         (cache (and (boundp '*package-cache*) *package-cache*))
         (index (logand (name-hash name) 255))
         (entry (and cache (svref cache index))))
    (cond ((and entry
                (string= (car entry) name)
                (%package-name (cdr entry))
                (%named-p (cdr entry) name))
           (cdr entry))
          (t (dolist (package (%all-packages) nil)
               (when (%named-p package name)
                 (when cache
                   (setf (svref cache index) (cons name package)))
                 (return package)))))))

(defun find-package (name)
  "Return the package that NAME, a package or a string designator, names,
consulting the local nicknames of *PACKAGE* first, or NIL."
  (cond ((packagep name) name)
        (t (let ((name (string name)))
             (or (and (boundp '*package*)
                      (packagep *package*)
                      (cdr (assoc name (%package-local-nicknames *package*) :test 'string=)))
                 (%named-package name))))))

(defun %package (designator)
  "Return the package that DESIGNATOR designates, or signal an error."
  (or (find-package designator)
      (error 'simple-package-error :package designator
                                   :format-control "There is no package named ~S."
                                   :format-arguments (list (%name designator)))))

(define-condition simple-package-error (simple-condition package-error) ()
  (:documentation "A PACKAGE-ERROR described by a format control and arguments."))

(defun list-all-packages ()
  "Return a list of all packages."
  (copy-list (%all-packages)))

(defun package-name (package)
  "Return the name of PACKAGE."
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
  (let* ((nickname (string nickname))
         (actual (%package actual-package))
         (package (%package package))
         (existing (assoc nickname (%package-local-nicknames package) :test 'string=)))
    (cond ((and existing (not (eq (cdr existing) actual)))
           (error 'simple-package-error :package package
                                        :format-control "~S is already a local nickname of ~S in ~S."
                                        :format-arguments (list nickname (cdr existing) package)))
          (existing package)
          (t (%check-package package "Adding the local nickname" nickname)
             (push (cons nickname actual) (%package-local-nicknames package))
             package))))

(defun remove-package-local-nickname (nickname &optional (package *package*))
  "Remove the local nickname NICKNAME from PACKAGE, and return true if it was there."
  (let* ((package (%package package))
         (entry (assoc (string nickname) (%package-local-nicknames package) :test 'string=)))
    (when entry
      (%check-package package "Removing the local nickname" (car entry))
      (setf (%package-local-nicknames package)
            (list-remove-if (lambda (other) (eq other entry)) (%package-local-nicknames package)))
      t)))

(defun package-locally-nicknamed-by-list (package)
  "Return the packages that have a local nickname for PACKAGE."
  (let ((package (%package package))
        (result '()))
    (dolist (other (%all-packages) (nreconc result nil))
      (when (rassoc package (%package-local-nicknames other))
        (push other result)))))

;;;; Finding symbols

(defun %keyword-package ()
  (load-time-value (find-package "KEYWORD") t))

(defun %simple-name (string)
  "Return STRING, which must be a string, as a simple string."
  (unless (stringp string)
    (error 'type-error :datum string :expected-type 'string))
  (ensure-simple-string string))

(defun find-symbol (string &optional (package *package*))
  "Return the symbol named STRING accessible in PACKAGE and its status, one of
:INTERNAL, :EXTERNAL, and :INHERITED, or NIL and NIL."
  (let* ((string (%simple-name string))
         (package (%package package))
         (hash (name-hash string)))
    (multiple-value-bind (symbol found) (%table-find (%package-external-symbols package) string hash)
      (when found
        (return-from find-symbol (values symbol ':external))))
    (multiple-value-bind (symbol found) (%table-find (%package-internal-symbols package) string hash)
      (when found
        (return-from find-symbol (values symbol ':internal))))
    (dolist (used (%package-use-list package) (values nil nil))
      (multiple-value-bind (symbol found) (%table-find (%package-external-symbols used) string hash)
        (when found
          (return (values symbol ':inherited)))))))

(defun %add-internal (package symbol)
  (setf (%package-internal-symbols package)
        (%table-add (%package-internal-symbols package) symbol)))

(defun %add-external (package symbol)
  (setf (%package-external-symbols package)
        (%table-add (%package-external-symbols package) symbol)))

(defun intern (string &optional (package *package*))
  "Return the symbol named STRING in PACKAGE, making it if there is none, and
its status, or NIL if it was made."
  (let ((string (%simple-name string))
        (package (%package package)))
    (multiple-value-bind (symbol status) (find-symbol string package)
      (cond (status (values symbol status))
            (t (%check-package package "Interning" string)
               (let ((symbol (make-symbol (%copy-string string))))
                 (%object-set symbol ':symbol ':package package)
                 (cond ((eq package (%keyword-package))
                        (%object-set symbol ':symbol ':value symbol)
                        (%add-external package symbol))
                       (t (%add-internal package symbol)))
                 (values symbol nil)))))))

(defun %copy-string (string)
  "Return a new simple string of the characters of STRING."
  (let ((simple (ensure-simple-string string)))
    (cond ((eq simple string) (%primitive 'string-from-bytes string 0 (%byte-length string)))
          (t simple))))

(defun %symbols (designator)
  (cond ((listp designator) designator)
        (t (list designator))))

(defun %present-p (symbol package)
  (multiple-value-bind (found status) (find-symbol (symbol-name symbol) package)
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

(defun %check-conflict (package symbol)
  "Check that making SYMBOL accessible in PACKAGE by inheritance conflicts with
no other symbol of its name there; continuing from the error makes the other
symbol a shadowing symbol of PACKAGE."
  (multiple-value-bind (other status) (find-symbol (symbol-name symbol) package)
    (when (and status
               (not (eq other symbol))
               (not (member other (%package-shadowing-symbols package))))
      (%name-conflict package symbol other)
      (cond ((eq status ':inherited) (shadowing-import other package))
            (t (pushnew other (%package-shadowing-symbols package)))))))

(defun export (symbols &optional (package *package*))
  "Make SYMBOLS external in PACKAGE, importing those that are inherited."
  (let ((package (%package package)))
    (dolist (symbol (%symbols symbols) t)
      (multiple-value-bind (found status) (find-symbol (symbol-name symbol) package)
        (cond ((not (eq found symbol))
               (cerror "Import the symbol, and export it."
                       'simple-package-error
                       :package package
                       :format-control "~S is not accessible in ~A."
                       :format-arguments (list symbol (package-name package)))
               (import symbol package)
               (when (eq (find-symbol (symbol-name symbol) package) symbol)
                 (export symbol package)))
              ((eq status ':external) nil)
              (t (%check-package package "Exporting" symbol)
                 (dolist (user (%package-used-by-list package))
                   (%check-conflict user symbol))
                 (when (eq status ':internal)
                   (setf (%package-internal-symbols package)
                         (%table-remove (%package-internal-symbols package) symbol)))
                 (%add-external package symbol)))))))

(defun unexport (symbols &optional (package *package*))
  "Make the external SYMBOLS of PACKAGE internal."
  (let ((package (%package package)))
    (dolist (symbol (%symbols symbols) t)
      (multiple-value-bind (found status) (find-symbol (symbol-name symbol) package)
        (cond ((not (and status (eq found symbol)))
               (error 'simple-package-error
                      :package package
                      :format-control "~S is not accessible in ~A."
                      :format-arguments (list symbol (package-name package))))
              ((eq status ':external)
               (%check-package package "Unexporting" symbol)
               (setf (%package-external-symbols package)
                     (%table-remove (%package-external-symbols package) symbol))
               (%add-internal package symbol)))))))

(defun import (symbols &optional (package *package*))
  "Make SYMBOLS present in PACKAGE."
  (let ((package (%package package)))
    (dolist (symbol (%symbols symbols) t)
      (multiple-value-bind (found status) (find-symbol (symbol-name symbol) package)
        (cond ((and (eq found symbol) (member status '(:internal :external))) nil)
              ((and status (not (eq found symbol))) (%name-conflict package symbol found))
              (t (%check-package package "Importing" symbol)
                 (%add-internal package symbol)
                 (unless (symbol-package symbol)
                   (%object-set symbol ':symbol ':package package))))))))

(defun %unintern-present (symbol package)
  (setf (%package-internal-symbols package)
        (%table-remove (%package-internal-symbols package) symbol)
        (%package-external-symbols package)
        (%table-remove (%package-external-symbols package) symbol)))

(defun shadowing-import (symbols &optional (package *package*))
  "Import SYMBOLS into PACKAGE, replacing any symbols of the same names, and make
them shadowing symbols."
  (let ((package (%package package)))
    (dolist (symbol (%symbols symbols) t)
      (%check-package package "Shadowing-importing" symbol)
      (multiple-value-bind (found status) (find-symbol (symbol-name symbol) package)
        (when (and (member status '(:internal :external)) (not (eq found symbol)))
          (%unintern-present found package)
          (setf (%package-shadowing-symbols package)
                (list-remove-if (lambda (other) (eq other found))
                                (%package-shadowing-symbols package)))
          (when (eq (symbol-package found) package)
            (%object-set found ':symbol ':package nil))))
      (unless (%present-p symbol package)
        (%add-internal package symbol))
      (pushnew symbol (%package-shadowing-symbols package)))))

(defun shadow (names &optional (package *package*))
  "Make symbols named NAMES present in PACKAGE as shadowing symbols."
  (let ((package (%package package)))
    (dolist (name (%symbols names) t)
      (%check-package package "Shadowing" name)
      (let ((name (string name)))
        (multiple-value-bind (found status) (find-symbol name package)
          (let ((symbol (cond ((member status '(:internal :external)) found)
                              (t (let ((symbol (make-symbol (%copy-string name))))
                                   (%object-set symbol ':symbol ':package package)
                                   (%add-internal package symbol)
                                   symbol)))))
            (pushnew symbol (%package-shadowing-symbols package))))))))

(defun unintern (symbol &optional (package *package*))
  "Remove SYMBOL from PACKAGE, and return true if it was present."
  (let ((package (%package package)))
    (when (%present-p symbol package)
      (%check-package package "Uninterning" symbol)
      (when (member symbol (%package-shadowing-symbols package))
        (let ((exposed '()))
          (dolist (used (%package-use-list package))
            (multiple-value-bind (other found)
                (%table-find (%package-external-symbols used) (symbol-name symbol)
                             (%symbol-hash symbol))
              (when found
                (pushnew other exposed))))
          (when (cdr exposed)
            (%name-conflict package (car exposed) (car (cdr exposed)))
            (setf (%package-shadowing-symbols package)
                  (list-remove-if (lambda (other) (eq other symbol))
                                  (%package-shadowing-symbols package)))
            (%unintern-present symbol package)
            (shadowing-import (car (last exposed)) package))))
      (%unintern-present symbol package)
      (setf (%package-shadowing-symbols package)
            (list-remove-if (lambda (other) (eq other symbol)) (%package-shadowing-symbols package)))
      (when (eq (symbol-package symbol) package)
        (%object-set symbol ':symbol ':package nil))
      t)))

(defun use-package (packages &optional (package *package*))
  "Make PACKAGE use PACKAGES."
  (let ((package (%package package)))
    (dolist (used (%symbols packages) t)
      (let ((used (%package used)))
        (unless (member used (%package-use-list package))
          (%check-package package "Using" used)
          (%map-table (lambda (symbol) (%check-conflict package symbol))
                      (%package-external-symbols used))
          (setf (%package-use-list package) (append (%package-use-list package) (list used)))
          (push package (%package-used-by-list used)))))))

(defun unuse-package (packages &optional (package *package*))
  "Make PACKAGE no longer use PACKAGES."
  (let ((package (%package package)))
    (dolist (used (%symbols packages) t)
      (let ((used (%package used)))
        (%check-package package "Unusing" used)
        (setf (%package-use-list package)
              (list-remove-if (lambda (other) (eq other used)) (%package-use-list package))
              (%package-used-by-list used)
              (list-remove-if (lambda (other) (eq other package)) (%package-used-by-list used)))))))


(defun %free-nicknames (nicknames package)
  "Return the strings of NICKNAMES, after a correctable error for each that names a
package other than PACKAGE; continuing leaves that nickname out."
  (let ((result '()))
    (dolist (nickname nicknames (nreconc result nil))
      (let* ((nickname (string nickname))
             (other (%named-package nickname)))
        (cond ((and other (not (eq other package)))
               (cerror "Leave out the nickname."
                       'simple-package-error
                       :package other
                       :format-control "The nickname ~S already names ~S."
                       :format-arguments (list nickname other)))
              ((not (member nickname result :test 'string=))
               (push (%copy-string nickname) result)))))))

(defun make-package (name &key nicknames (use '()))
  "Make and return a new package named NAME with NICKNAMES, using USE. If NAME
already names a package, a correctable error is signaled; continuing returns
that package."
  (let* ((name (string name))
         (existing (%named-package name)))
    (cond (existing
           (cerror "Return the existing package."
                   'simple-package-error
                   :package name
                   :format-control "A package named ~S already exists."
                   :format-arguments (list name))
           existing)
          (t (let ((package (%make-package-object)))
               (setf (%package-name package) (%copy-string name)
                     (%package-nicknames package) (%free-nicknames nicknames nil)
                     (%package-internal-symbols package) (%make-table 8)
                     (%package-external-symbols package) (%make-table 8))
               (%set-all-packages (append (%all-packages) (list package)))
               (use-package use package)
               package)))))

(defun rename-package (package new-name &optional new-nicknames)
  "Give PACKAGE the name NEW-NAME and the nicknames NEW-NICKNAMES."
  (let ((package (%package package)))
    (%check-package package "Renaming")
    (let ((other (%named-package (string new-name))))
      (when (and other (not (eq other package)))
        (error 'simple-package-error :package other
                                     :format-control "A package named ~S already exists."
                                     :format-arguments (list (string new-name)))))
    (setf (%package-name package) (%copy-string (string new-name))
          (%package-nicknames package) (%free-nicknames new-nicknames package))
    package))

(defun delete-package (package)
  "Delete PACKAGE, and return true if it existed. Its symbols whose home it was
then have no home package, and it no longer holds any symbols. A correctable
error is signaled if PACKAGE names no package, or if other packages use it;
continuing returns NIL, or makes them stop using it."
  (let ((found (find-package package)))
    (cond ((null found)
           (cerror "Return NIL."
                   'simple-package-error
                   :package package
                   :format-control "There is no package named ~S."
                   :format-arguments (list (string package)))
           nil)
          ((null (%package-name found)) nil)
          (t (%check-package found "Deleting")
             (when (%package-used-by-list found)
               (cerror "Make them stop using it."
                       'simple-package-error
                       :package found
                       :format-control "~A is used by ~S."
                       :format-arguments (list (package-name found)
                                               (mapcar 'package-name
                                                       (%package-used-by-list found)))))
             (%delete-package found)
             t))))

(defun %delete-package (package)
  "Delete PACKAGE, which first stops being used by any package."
  (dolist (user (%package-used-by-list package))
    (unuse-package package user))
  (dolist (used (%package-use-list package))
    (unuse-package used package))
  (dolist (other (%all-packages))
    (setf (%package-local-nicknames other)
          (list-remove-if (lambda (entry) (eq (cdr entry) package))
                          (%package-local-nicknames other))))
  (map-symbols (lambda (symbol)
                 (when (eq (symbol-package symbol) package)
                   (%object-set symbol ':symbol ':package nil)))
               package)
  (%set-all-packages (list-remove-if (lambda (other) (eq other package)) (%all-packages)))
  (remhash package *locked-packages*)
  (when (boundp '*package-cache*)
    (dotimes (i (length *package-cache*))
      (when (eq (cdr (svref *package-cache* i)) package)
        (setf (svref *package-cache* i) nil))))
  (setf (%package-name package) nil
        (%package-internal-symbols package) (%make-table 1)
        (%package-external-symbols package) (%make-table 1)
        (%package-shadowing-symbols package) '()
        (%package-source package) nil))

(defun map-symbols (function package &key (internal t) (external t) inherited)
  "Call FUNCTION on the symbols of PACKAGE: its internal, external, and inherited
symbols, as requested."
  (let ((package (%package package)))
    (when internal
      (%map-table function (%package-internal-symbols package)))
    (when external
      (%map-table function (%package-external-symbols package)))
    (when inherited
      (dolist (used (%package-use-list package))
        (%map-table (lambda (symbol)
                      (multiple-value-bind (found status) (find-symbol (symbol-name symbol) package)
                        (when (and (eq found symbol) (eq status ':inherited))
                          (funcall function symbol))))
                    (%package-external-symbols used))))
    nil))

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
      (setf (%package-internal-symbols package) (%make-table 1)
            (%package-external-symbols package) (%make-table 1)
            (%package-shadowing-symbols package) '())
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
        (%table-insert table symbol)))))

(defun %restore-package (holder)
  "Fill the tables of the package of HOLDER with its kept symbols and those of
its weak vector that survived, and return the number that did not."
  (let ((package (car holder))
        (internal '())
        (external '())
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
              (push symbol (%package-shadowing-symbols package)))))))
    (setf (%package-internal-symbols package) (%table-of internal)
          (%package-external-symbols package) (%table-of external))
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
      (dolist (holder holders)
        (let ((package (car holder)))
          (when (and (not (%own-symbols-p package))
                     (not (member (%package-name package)
                                  '("COMMON-LISP" "COMMON-LISP-USER" "KEYWORD")
                                  :test 'string=)))
            (%delete-package package)))))
    lost))

(defun find-all-symbols (name)
  "Return the symbols named NAME present in any package."
  (let ((name (string name))
        (result '()))
    (dolist (package (%all-packages) result)
      (multiple-value-bind (symbol status) (find-symbol name package)
        (when (member status '(:internal :external))
          (pushnew symbol result))))))

(defvar *gentemp-counter* 0
  "The number that GENTEMP tries next.")

(defun gentemp (&optional (prefix "T") (package *package*))
  "Intern and return a new symbol in PACKAGE whose name is PREFIX followed by a
number."
  (loop
    (let ((builder (make-builder)))
      (builder-add-string builder prefix)
      (builder-add-integer builder (setq *gentemp-counter* (+ *gentemp-counter* 1)))
      (let ((name (builder-string builder)))
        (unless (find-symbol name package)
          (return (values (intern name package))))))))

;;;; Definitions

(defun %in-package (name)
  (setq *package* (%package name)))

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

(defun %defpackage (name options &optional source-file source-position)
  "Define or update the package NAME from OPTIONS, a property list of normalized
DEFPACKAGE options, and return it."
  (%check-defpackage options)
  (let ((package (or (find-package name)
                     (make-package name)))
        (nicknames '())
        (nicknames-p nil))
    (do ((tail options (cdr (cdr tail))))
        ((null tail))
      (when (eq (car tail) ':nicknames)
        (setq nicknames (append nicknames (car (cdr tail)))
              nicknames-p t)))
    (when nicknames-p
      (setf (%package-nicknames package) (%free-nicknames nicknames package)))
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
        (setf (%package-source package) (and file (cons file source-position)))))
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
