(defpackage #:miser-internal/ext/stripping
  (:use #:cl)
  (:import-from #:miser-internal/kernel/primitives
                #:%primitive #:%global-constant #:%global-global-p
                #:%object-ref #:%object-set #:%unbound-marker
                #:%debug-activation #:%debug-site #:%debug-event)
  (:import-from #:miser-internal/kernel/setf #:vm-root #:remove-setf-expander)
  (:import-from #:miser-internal/kernel/defstruct #:find-layout)
  (:import-from #:miser-internal/kernel/packages
                #:weaken-package-tables #:weak-package-holders #:restore-package-tables)
  (:import-from #:miser-internal/kernel/early-macros #:*debug-quality-hook* #:parse-body)
  (:import-from #:miser-internal/kernel/environment
                #:remove-compile-time-properties #:inline-expansion #:setf-inline-expansion
                #:*definition-sources-enabled*)
  (:import-from #:miser-internal/kernel/symbols
                #:function-defined-p #:*documentation-indicators* #:remove-documentation
                #:clear-object-documentation #:*function-documentation-hook*
                #:*cold-string-decoder* #:package-documentation #:set-package-documentation
                #:package-source #:set-package-source)
  (:import-from #:miser-internal/compiler/load #:decode-cold-string)
  (:import-from #:miser-internal/kernel/repl #:program-entry #:write-world-image)
  (:import-from #:miser-internal/kernel/hash-tables
                #:run-pending-finalizers #:call-deferring-finalizers #:make-ephemeron
                #:clear-definition-sources #:take-definition-sources #:restore-definition-sources
                #:call-with-materialized-source-files
                #:map-documented-symbols #:clear-documented-symbols)
  #-miser-no-pretty-printer
  (:import-from #:miser-internal/pprint/pprint #:dispatch-table-p #:dispatch-table-entries)
  (:import-from #:miser-internal/types/ctype #:forget-type-caches)
  (:import-from #:miser-internal/conditions/types
                #:clear-condition-documentation #:call-with-materialized-condition-documentation
                #+miser-no-clos #:condition-type-p #+miser-no-clos #:*condition-class-names*)
  #-miser-no-clos
  (:import-from #:miser-internal/clos/dispatch
                #:weaken-class-links #:restore-class-links #:weaken-methods #:restore-methods
                #:generics-needing-compiler
                #:clear-metaobject-documentation #:call-with-materialized-metaobject-documentation)
  (:import-from #:miser-ext #:without-package-locks #:package-locked-p #:gc
                #:make-weak-vector #:weak-vector-ref
                #:*source-tracking-translations* #:*source-lookup-translations*)
  (:import-from #:miser-exe #:define-executable-feature #:world-save-error)
  (:export
   #:plan-stripping
   #:plan-keeps-p
   #:stripping-destroys-p
   #:check-plan
   #:strip)
  (:documentation
   "Stripping: removing from the running world what a saved program does not
need, at a level from 0 to 4, before SAVE-THE-WORLD or SAVE-EXECUTABLE saves
it. PLAN-STRIPPING checks a level and the options and decides what to remove;
STRIP removes it and returns the function that writes the image.

A feature that stripping can remove, such as the compiler, is defined with
DEFINE-EXECUTABLE-FEATURE. Removing it calls its hook, which replaces its
entry points with stubs that signal an error, and then removes the definitions
of the symbols of its packages other than those it keeps, so that the world
saver drops its code. Saving needs MISER-EXE, the feature :EXE, so that
feature is removed late: only while the image is written. At level 3, Miser's
implementation packages are deleted, and so are the packages that
:DROP-PACKAGES names, whose symbols lose their definitions first; then the
other package tables, the FIND-CLASS namespace, the list of condition types,
and the lists of classes' direct methods and subclasses are weak, and each
generic function holds each of its methods, and the pretty printer's dispatch
table each entry for a class, only while the method's specializers or the
class's name live, while a collection clears what only objects that the saved
program's roots do not reach refer to, such as the frames of the program
saving it; then the packages left with no symbols of their own are deleted
too.

Not yet done: level 4's removal of names, and the reference chains of
:REPORT."))

(in-package #:miser-internal/ext/stripping)

;;;; Features

(defvar *executable-features* '()
  "The features that stripping can remove, as (name level packages keep hook late)
lists, in the order they were defined.")

(defun define-executable-feature (name &key (level 2) packages keep hook late)
  "Define the feature NAME, a keyword, which stripping removes at LEVEL and
above, unless the option named :KEEP- followed by NAME, such as
:KEEP-COMPILER for :COMPILER, says otherwise. Removing it calls HOOK, a
function of no arguments, if there is one, and then removes the definitions
of the symbols whose home is a package named in PACKAGES, except those named
in KEEP, a list of entries (package-name symbol-name...). If LATE is true,
which a feature that saving itself uses needs, the definitions are removed
only while the image is written, and the external functions become stubs that
signal an error. Return NAME."
  (setq *executable-features* (append (remove name *executable-features* :key 'car)
                                      (list (list name level packages keep hook late))))
  name)

(defun %stub (name option)
  "Return a function that signals that NAME was removed, and needs OPTION."
  (lambda (&rest arguments)
    (declare (ignore arguments))
    (error "~S was removed when this program was saved; save it with ~S true."
           name option)))

(defun %replace-with-stubs (names option)
  (dolist (name names)
    (when (fboundp name)
      (setf (fdefinition name) (%stub name option)))))

(defun %kept-symbols (keep)
  "Return the symbols named by KEEP, a list of (package-name symbol-name...)."
  (let ((symbols '()))
    (dolist (entry keep symbols)
      (let ((package (find-package (car entry))))
        (when package
          (dolist (name (cdr entry))
            (multiple-value-bind (symbol status) (find-symbol name package)
              (when status
                (push symbol symbols)))))))))

(defun %constant-p (symbol)
  (or (keywordp symbol) (nth-value 1 (%global-constant symbol))))

(defun %remove-definitions (symbol)
  "Make SYMBOL undefined as a function, a variable, and a class, with an empty
property list, which also drops its setf function."
  (let ((constant (%constant-p symbol)))
    (fmakunbound symbol)
    #-miser-no-clos (setf (find-class symbol) nil)
    (setf (symbol-plist symbol) '())
    (%primitive 'set-symbol-global symbol nil)
    (unless constant
      (makunbound symbol))))

(defun %feature-symbols (feature)
  "Return the symbols whose definitions removing FEATURE removes."
  (destructuring-bind (name level packages keep &rest rest) feature
    (declare (ignore name level rest))
    (let ((kept (%kept-symbols keep))
          (symbols '()))
      (dolist (package-name packages symbols)
        (let ((package (find-package package-name)))
          (when package
            (do-symbols (symbol package)
              (when (and (eq (symbol-package symbol) package) (not (member symbol kept)))
                (pushnew symbol symbols)))))))))

(defun %remove-feature (feature)
  "Remove FEATURE, an entry of *EXECUTABLE-FEATURES*, from the running world."
  (let ((hook (fifth feature)))
    (when hook
      (funcall hook))
    (mapc '%remove-definitions (%feature-symbols feature))))

(defun %call-without (symbols stubs thunk)
  "Call THUNK with SYMBOLS undefined, as %REMOVE-DEFINITIONS leaves them, except
that each symbol in the property list STUBS names its function there, and then
define them again as they were. Until then, this calls no function that
SYMBOLS name, and changes only their slots, so that THUNK can write an image
without them."
  (let ((saved (mapcar (lambda (symbol)
                         (vector symbol (%object-ref symbol ':symbol ':function)
                                 (%object-ref symbol ':symbol ':value)
                                 (%object-ref symbol ':symbol ':plist)
                                 (%constant-p symbol)
                                 (getf stubs symbol (vm-root undefined-function))
                                 (%global-global-p symbol)))
                       symbols)))
    (unwind-protect
         (progn
           (dolist (entry saved)
             (let ((symbol (svref entry 0)))
               (%object-set symbol ':symbol ':function (svref entry 5))
               (unless (svref entry 4)
                 (%object-set symbol ':symbol ':value (%unbound-marker)))
               (%object-set symbol ':symbol ':plist '())
               (%primitive 'set-symbol-global symbol nil)))
           (funcall thunk))
      (dolist (entry saved)
        (let ((symbol (svref entry 0)))
          (%object-set symbol ':symbol ':function (svref entry 1))
          (%object-set symbol ':symbol ':value (svref entry 2))
          (%object-set symbol ':symbol ':plist (svref entry 3))
          (when (svref entry 6)
            (%primitive 'set-symbol-global symbol t)))))))

(defun %stubs (symbols option)
  "Return a property list of each of SYMBOLS that names an external function
and a stub for it that names OPTION."
  (let ((stubs '()))
    (dolist (symbol symbols stubs)
      (let ((package (symbol-package symbol)))
        (when (and package
                   (function-defined-p symbol)
                   (eq (nth-value 1 (find-symbol (symbol-name symbol) package)) ':external))
          (setq stubs (list* symbol (%stub symbol option) stubs)))))))

(defun %tree-has-string-and-local-fn-p (tree)
  "True if TREE contains both a string literal and a nested binding form that
could hold a docstring (LAMBDA, NAMED-LAMBDA, FLET, LABELS, or MACROLET).
Cycle-safe for circular literal data."
  (let ((has-string nil)
        (has-fn nil)
        (seen (make-hash-table :test 'eq)))
    (labels ((walk (node)
               (loop
                 (when (or (and has-string has-fn) (null node))
                   (return))
                 (cond ((stringp node)
                        (setq has-string t)
                        (return))
                       ((not (consp node))
                        (return))
                       ((gethash node seen)
                        (return))
                       (t
                        (setf (gethash node seen) t)
                        (when (member (car node) '(lambda named-lambda flet labels macrolet))
                          (setq has-fn t))
                        (walk (car node))
                        (setq node (cdr node)))))))
      (walk tree)
      (and has-string has-fn))))

(defun %strip-inline-documentation (symbol)
  "Remove docstrings from cached inline lambda expansions on SYMBOL. The outer
lambda docstring is removed directly; if the remaining lambda list or body
could still hold a nested docstring (e.g. inside FLET/LABELS/LAMBDA or defaults),
drop the cached inline expansion so stripping never alters semantics or leaks
nested docstrings."
  (dolist (indicator '(inline-expansion setf-inline-expansion) symbol)
    (let ((expression (get symbol indicator)))
      (when (and (consp expression)
                 (eq (car expression) 'lambda)
                 (consp (cdr expression)))
        (multiple-value-bind (declarations forms documentation)
            (parse-body (cdr (cdr expression)) t)
          (let ((rest (cons (car (cdr expression)) (append declarations forms))))
            (cond ((%tree-has-string-and-local-fn-p rest)
                   (remprop symbol indicator))
                  (documentation
                   (setf (get symbol indicator) (cons 'lambda rest))))))))))

;;; The hooks that find docstrings in debug info and the cold section go too,
;;; so DOCUMENTATION does not call into the compiler's packages.
(define-executable-feature ':documentation
  :level 1
  :hook (lambda ()
          (%set-global-value '*function-documentation-hook* nil)
          (%set-global-value '*cold-string-decoder* nil)
          (setq *function-documentation-hook* nil
                *cold-string-decoder* nil)
          (clear-object-documentation)
          (clear-condition-documentation)
          #-miser-no-clos
          (clear-metaobject-documentation)
          (dolist (package (list-all-packages))
            (set-package-documentation package nil))
          (flet ((clear-symbol (symbol)
                   (remove-documentation symbol)
                   (%strip-inline-documentation symbol)))
            (do-all-symbols (symbol)
              (clear-symbol symbol))
            (map-documented-symbols #'clear-symbol))
          (clear-documented-symbols)))

;;; Recorded definition source locations (weak tables, package source slots,
;;; deferred source-file handles, and template source fields). Removed at
;;; level 1 along with docstrings, or independently with :KEEP-SOURCE-LOCATIONS NIL.
(define-executable-feature ':source-locations
  :level 1)

;;; Removing the compiler keeps LOAD of tapes, whose package,
;;; MISER-INTERNAL/COMPILER/LOAD, uses no other compiler package. Code that
;;; WITH-COMPILATION-UNIT expanded into still calls CALL-WITH-COMPILATION-UNIT,
;;; which, with nothing left to compile, just calls its function. The
;;; interactive functions of restarts that read and evaluate forms go too.
(define-executable-feature ':compiler
  :level 2
  :packages '("MISER-INTERNAL/COMPILER/ANALYZE" "MISER-INTERNAL/COMPILER/ASSEMBLE" "MISER-INTERNAL/COMPILER/CODEGEN"
              "MISER-INTERNAL/COMPILER/COMPILE-FILE" "MISER-INTERNAL/COMPILER/CONTIFY" "MISER-INTERNAL/COMPILER/CONVERT"
              "MISER-INTERNAL/COMPILER/DISASSEMBLE" "MISER-INTERNAL/COMPILER/ENV" "MISER-INTERNAL/COMPILER/EVAL"
              "MISER-INTERNAL/COMPILER/IR" "MISER-INTERNAL/COMPILER/REGALLOC" "MISER-INTERNAL/COMPILER/TAPE"
              "MISER-INTERNAL/COMPILER/TARGET")
  :keep '(("MISER-INTERNAL/COMPILER/COMPILE-FILE" "CALL-WITH-COMPILATION-UNIT"))
  :hook (lambda ()
          (%replace-with-stubs '(eval compile compile-file compile-file-pathname
                                 miser-ext:compile-and-load-string miser-ext:macroexpand-all
                                 macroexpand macroexpand-1 macro-function compiler-macro-function
                                 (setf macro-function) (setf compiler-macro-function)
                                 miser-internal/conditions/signals:%read-values)
                               ':keep-compiler)
          (setf *debug-quality-hook* nil)
          (setf (fdefinition 'miser-internal/compiler/compile-file:call-with-compilation-unit)
                (lambda (function &optional override)
                  (declare (ignore override))
                  (funcall function)))
          (do-all-symbols (symbol)
            (remove-compile-time-properties symbol)
            (remove-setf-expander symbol))))

;;; Keep the unhandled-condition reporter and the live backtrace it prints.
;;; Already compiled STEP forms still call %STEP. Instrumented bytecode
;;; still establishes catches, whose tags must not intercept user throws.
(define-executable-feature ':debugger
  :level 2
  :packages '("MISER-DEBUG" "MISER-INTERNAL/CONDITIONS/DEBUGGER"
              "MISER-INTERNAL/CONDITIONS/FRAMES" "MISER-INTERNAL/KERNEL/STEPPING")
  :keep '(("MISER-INTERNAL/CONDITIONS/DEBUGGER" "*NESTING*" "*FIRST-CONDITION*" "%GIVE-UP" "%WRITE-RAW"
           "%WRITE-RAW-NAME" "%WRITE-RAW-CONDITION" "%RAW-REPORT" "%REPORT-AND-QUIT"
           "%PRINC-SAFELY" "%FRAMES")
          ("MISER-INTERNAL/CONDITIONS/FRAMES" "%FUNCTION-NAME" "STACK-START")
          ("MISER-INTERNAL/KERNEL/STEPPING" "%STEP"))
  :hook (lambda ()
          (let ((tag (list nil)))
            (flet ((inactive-tag (data) (declare (ignore data)) tag))
              (setf (fdefinition '%debug-activation) #'inactive-tag
                    (fdefinition '%debug-site) #'inactive-tag
                    (fdefinition '%debug-event) #'identity)))))

;;; Function lambda lists in debug info, and on Linux the VM's ELF symbol table.
;;; The cold section holds template debug info, docstrings, and source files,
;;; and is rebuilt without the omitted fields or omitted altogether when all
;;; three are removed.
(define-executable-feature ':debug-info
  :level 2)

;;; Saving worlds and executables itself: MISER-EXE and the packages that
;;; implement it, which saving needs until the image is written.
(define-executable-feature ':exe
  :level 2
  :packages '("MISER-EXE" "MISER-INTERNAL/EXT/EXECUTABLES" "MISER-INTERNAL/EXT/STRIPPING" "MISER-INTERNAL/EXT/WORLDS")
  :late t)

;;;; Plans

(defstruct (plan (:constructor %make-plan))
  "What stripping at LEVEL with OPTIONS, a property list of the stripping
options, removes: the features other than those named in KEPT."
  level options kept)

(defun %keep-option (feature)
  "Return the option that keeps FEATURE, such as :KEEP-COMPILER."
  (intern (concatenate 'string "KEEP-" (symbol-name (car feature))) "KEYWORD"))

(defun %kept-p (feature level options)
  "Return true if stripping at LEVEL with OPTIONS keeps FEATURE: if its option is
true, or if it is not given and LEVEL is below the feature's."
  (let ((value (getf options (%keep-option feature) '%default)))
    (cond ((eq value '%default) (< level (car (cdr feature))))
          (t value))))

(defun %check-options (options others)
  "Signal an error unless each key of the property list OPTIONS is a stripping
option or one of OTHERS."
  (do ((tail options (cdr (cdr tail))))
      ((null tail))
    (unless (or (member (car tail) others)
                (member (car tail) '(:keep-packages :keep-symbols :keep-functions
                                     :keep-classes :keep-all-methods :drop-packages :report))
                (member (car tail) (mapcar '%keep-option *executable-features*)))
      (error "~S is not an option of saving." (car tail)))))

(defun plan-stripping (level options others)
  "Return the stripping plan for LEVEL (0 to 4) and the property list OPTIONS.
OTHERS lists the caller's additional keywords. Signal an error for an unknown
option, an invalid level, or an invalid list of names to keep or drop."
  (%check-options options others)
  (unless (and (integerp level) (<= 0 level 4))
    (error 'type-error :datum level :expected-type '(integer 0 4)))
  (dolist (option '(:keep-packages :keep-symbols :keep-functions :keep-classes))
    (let ((names (getf options option)))
      (unless (or (eq names t) (and (listp names) (null (cdr (last names)))))
        (error 'type-error :datum names :expected-type '(or (eql t) list)))))
  (let ((drop (getf options ':drop-packages)))
    (unless (listp drop)
      (error 'type-error :datum drop :expected-type 'list))
    (dolist (name drop)
      (unless (typep name '(or string symbol character))
        (error 'type-error :datum name :expected-type '(or string symbol character))))
    (when (and drop (< level 3))
      (error "~S needs level 3 or 4, not ~D." ':drop-packages level)))
  (%make-plan :level level
              :options options
              :kept (mapcan (lambda (feature)
                              (and (%kept-p feature level options) (list (car feature))))
                            *executable-features*)))

(defun plan-keeps-p (plan feature)
  "True if stripping by PLAN keeps FEATURE, a keyword such as :DEBUG-INFO."
  (and (member feature (plan-kept plan)) t))

(defun %removed (plan)
  "Return the features that PLAN removes."
  (remove-if (lambda (feature) (member (car feature) (plan-kept plan)))
             *executable-features*))

(defun stripping-destroys-p (plan)
  "True if stripping by PLAN changes the running world, so that the program
cannot go on: if it removes a feature that is not removed late and has a hook
or packages, or if its level is 3 or more."
  (or (>= (plan-level plan) 3)
      (some (lambda (feature)
              (and (not (sixth feature)) (or (third feature) (fifth feature))))
            (%removed plan))))

(defun check-plan (plan)
  "Signal WORLD-SAVE-ERROR, with a CONTINUE restart that goes on, if PLAN
removes the compiler, and the world holds generic functions whose method
combinations may need it to compute their effective methods, which they do for
arguments that they have not met yet."
  #+miser-no-clos (declare (ignore plan))
  #-miser-no-clos
  (unless (plan-keeps-p plan ':compiler)
    (let ((names (mapcar 'miser-mop:generic-function-name (generics-needing-compiler))))
      (when names
        (cerror "Save the world without the compiler anyway."
                'world-save-error
                :format-control "The generic function~A ~S may need the compiler ~
                                 to compute effective methods; save with ~S true."
                :format-arguments (list (if (cdr names) "s" "")
                                        (if (cdr names) names (car names)) ':keep-compiler)))))
  nil)

;;;; Stripping

(defun %keep-symbol-p (symbol keep-symbols keep-functions keep-classes)
  "True if stripping keeps SYMBOL, even if nothing refers to it, because it is
in KEEP-SYMBOLS, or names a function, or a setf function, in KEEP-FUNCTIONS, or
a class in KEEP-CLASSES; each is a list of names, or T for all of its kind."
  (flet ((named-p (option kind-p key)
           (cond ((eq option t) (funcall kind-p symbol))
                 (t (member symbol option :key key)))))
    (and (or (named-p keep-symbols (lambda (symbol) (declare (ignore symbol)) t) 'identity)
             (named-p keep-functions
                      (lambda (symbol) (or (fboundp symbol) (fboundp (list 'setf symbol))))
                      (lambda (name)
                        (cond ((and (consp name) (eq (car name) 'setf)) (second name))
                              (t name))))
             (named-p keep-classes (lambda (symbol)
                                     #+miser-no-clos (or (find-layout symbol) (condition-type-p symbol))
                                     #-miser-no-clos (find-class symbol nil))
                      'identity))
         t)))

(defun %package-counts ()
  "Return a list of (name . count) of each package and the number of symbols
whose home it is, with the most symbols first."
  (sort (mapcar (lambda (package)
                  (let ((count 0))
                    (do-symbols (symbol package)
                      (when (eq (symbol-package symbol) package)
                        (setq count (+ count 1))))
                    (cons (package-name package) count)))
                (list-all-packages))
        '> :key 'cdr))

(defun %report (file level kept-features deleted removed dropped referred)
  "Write to FILE what stripping at LEVEL did: the features it kept and removed,
the number of packages it deleted and of symbols it removed, the names of the
packages it dropped, the qualified names of the symbols of those that had
definitions and that the saved program still refers to, and how many symbols
each package keeps."
  (with-open-file (stream file :direction ':output :if-exists ':supersede)
    (format stream "Stripping at level ~D~%" level)
    (flet ((names (label items)
             (write-string label stream)
             (loop :for (item . more) :on items
                   :do (write-string item stream)
                       (when more (write-string ", " stream)))
             (terpri stream)))
      (names "Features kept: " (mapcar 'string-downcase kept-features))
      (names "Features removed: "
             (loop :for (name) :in *executable-features*
                   :unless (member name kept-features) :collect (string-downcase name)))
      (format stream "Packages deleted: ~D~%Symbols removed: ~D~%" deleted removed)
      (names "Packages dropped: " (or dropped '("none")))
      (names "Dropped definitions still referred to: " (or referred '("none"))))
    (format stream "Symbols kept by package:~%")
    (dolist (entry (%package-counts))
      (format stream "  ~A ~D~%" (car entry) (cdr entry)))))

(defun %implementation-package-p (package)
  (let ((name (package-name package)))
    (and (> (length name) 15) (string= name "MISER-INTERNAL/" :end1 15))))

(defun %delete (package)
  "Delete PACKAGE, which the packages that use it stop using first."
  (dolist (user (package-used-by-list package))
    (unuse-package package user))
  (delete-package package))

(defun %weak-vector (objects)
  "Return a weak vector of the elements of the list OBJECTS."
  (let ((vector (make-weak-vector (length objects)))
        (index 0))
    (dolist (object objects vector)
      (setf (weak-vector-ref vector index) object)
      (setq index (+ index 1)))))

;; In the absence of CLOS only the condition registry needs weakening.
#+miser-no-clos
(defun weaken-class-links ()
  (prog1 (%weak-vector *condition-class-names*)
    (setq *condition-class-names* '())))

#+miser-no-clos
(defun restore-class-links (names)
  (setq *condition-class-names*
        (loop :for i :below (miser-ext:weak-vector-length names)
              :for name := (weak-vector-ref names i)
              :when (and name (condition-type-p name)) :collect name)))

(defun %name-matches-p (pattern name)
  "True if NAME, a package's name, is PATTERN, a string designator, or starts
with what precedes the * that ends PATTERN."
  (let* ((pattern (string pattern))
         (end (- (length pattern) 1)))
    (cond ((and (>= end 0) (char= (char pattern end) #\*))
           (and (>= (length name) end) (string= pattern name :end1 end :end2 end)))
          (t (string= pattern name)))))

(defun %droppable-p (package patterns)
  "True if one of PATTERNS matches the name or a nickname of PACKAGE, and it is
neither locked, as Miser's own packages are, nor KEYWORD or COMMON-LISP-USER."
  (and (not (package-locked-p package))
       (not (member (package-name package) '("KEYWORD" "COMMON-LISP-USER") :test 'string=))
       (some (lambda (name)
               (some (lambda (pattern) (%name-matches-p pattern name)) patterns))
             (cons (package-name package) (package-nicknames package)))
       t))

(defun %class-type-p (type)
  "True if TYPE, a type specifier, is the name of a structure or of a class
other than a built-in one, which their instances refer to."
  (and (symbolp type)
       (or (find-layout type)
           #+miser-no-clos (condition-type-p type)
           #-miser-no-clos
           (let ((class (find-class type nil)))
             (and class (not (typep class 'built-in-class)))))
       t))

#-miser-no-pretty-printer
(defun %dispatch-table ()
  "Return the global dispatch table of the pretty printer, or NIL if there is none."
  (let ((table (%object-ref '*print-pprint-dispatch* ':symbol ':value)))
    (and (dispatch-table-p table) table)))

(defun %drop-packages (patterns)
  "Delete the packages that PATTERNS name, as %DROPPABLE-P says, having removed
the definitions of their symbols and the pretty printer's entries for the types
they name, and return their names, and a list of the symbols that had a
function, a variable's value, or a class, as (symbol . qualified-name)."
  (let ((packages (remove-if-not (lambda (package) (%droppable-p package patterns))
                                 (list-all-packages)))
        (dropped (make-hash-table :test 'eq))
        (defined '())
        #-miser-no-pretty-printer (table (%dispatch-table)))
    (dolist (package packages)
      (do-symbols (symbol package)
        (when (eq (symbol-package symbol) package)
          (setf (gethash symbol dropped) package))))
    (maphash (lambda (symbol package)
               (when (or (fboundp symbol)
                         (and (boundp symbol) (not (%constant-p symbol)))
                         (%class-type-p symbol))
                 (push (cons symbol (format nil "~A::~A" (package-name package) (symbol-name symbol)))
                       defined))
               (%remove-definitions symbol))
             dropped)
    #-miser-no-pretty-printer
    (when table
      (setf (dispatch-table-entries table)
            (remove-if (lambda (entry) (and (symbolp (first entry)) (gethash (first entry) dropped)))
                       (dispatch-table-entries table))))
    (let ((names (mapcar 'package-name packages)))
      (mapc '%delete packages)
      (values names defined))))

#-miser-no-pretty-printer
(defun %weaken-dispatch-entries ()
  "Until %RESTORE-DISPATCH-ENTRIES, make the global dispatch table of the pretty
printer hold each of its entries whose type names a class only while something
else refers to the name, as every instance of the class or of a subclass does,
so that a full collection meanwhile removes the entries for classes that
nothing can be an instance of. Return what holds the entries meanwhile, and the
table with all its entries, or NIL and NIL if there is no table."
  (let ((table (%dispatch-table)))
    (cond ((null table) (values nil nil))
          (t (let ((entries (dispatch-table-entries table)))
               (setf (dispatch-table-entries table)
                     (remove-if (lambda (entry) (%class-type-p (first entry))) entries))
               (values (cons (%weak-vector (cons table entries))
                             (mapcan (lambda (entry)
                                       (and (%class-type-p (first entry))
                                            (list (make-ephemeron (first entry) entry))))
                                     entries))
                       (cons table entries)))))))

#-miser-no-pretty-printer
(defun %restore-dispatch-entries (holder table)
  "Give back to the dispatch table of TABLE, which %WEAKEN-DISPATCH-ENTRIES
returned with HOLDER, the entries that the collection kept, in their order, or
all of them if it did not reach the table."
  (when table
    (let ((weak (car holder))
          (entries (cdr table)))
      (setf (dispatch-table-entries (car table))
            (cond ((weak-vector-ref weak 0)
                   (let ((index 0)
                         (kept '()))
                     (dolist (entry entries (nreverse kept))
                       (setq index (+ index 1))
                       (when (weak-vector-ref weak index)
                         (push entry kept)))))
                  (t entries))))))

(defun %shake (options keep-compiler toplevel markers)
  "Delete Miser's implementation packages, other than those that OPTIONS keep,
and COMMON-LISP if KEEP-COMPILER, and the packages that OPTIONS drop, whose
symbols lose their definitions, and empty the cache of upgraded array element
types; then remove the symbols, condition types, classes, generic functions,
and methods that nothing that the image of a program that calls TOPLEVEL holds
refers to, and the methods and the entries of the pretty printer's dispatch
table for classes or EQL specializers that it holds only through them. What
only the running program, such as its stack, refers to does not count, since
it is not saved. Return the number of packages deleted and of symbols removed,
the names of the packages dropped, and the qualified names of their symbols
that had definitions and that the program still refers to."
  (let* ((keep-packages (getf options ':keep-packages))
         (packages (cond ((eq keep-packages t) (list-all-packages))
                         (t (remove nil (mapcar 'find-package
                                                (append keep-packages
                                                        (and keep-compiler
                                                             '("COMMON-LISP"))))))))
         (count (length (list-all-packages)))
         (removed 0))
    (dolist (package (list-all-packages))
      (when (and (%implementation-package-p package) (not (member package packages)))
        (%delete package)))
    (multiple-value-bind (dropped defined) (%drop-packages (getf options ':drop-packages))
      (let ((referred (%weak-vector (mapcar 'car defined))))
        (forget-type-caches)
        (call-deferring-finalizers
         (lambda ()
           (multiple-value-bind (entries table)
               #+miser-no-pretty-printer (values nil nil)
               #-miser-no-pretty-printer (%weaken-dispatch-entries)
             #+miser-no-pretty-printer (declare (ignore table))
             (weaken-package-tables (lambda (symbol)
                                      (%keep-symbol-p symbol (getf options ':keep-symbols)
                                                      (getf options ':keep-functions)
                                                      (getf options ':keep-classes)))
                                    (lambda (package) (member package packages)))
             (let ((links (and (not (getf options ':keep-all-methods)) (weaken-class-links)))
                   (methods nil)
                   #-miser-no-clos (generics nil))
               #-miser-no-clos
               (when links
                 (multiple-value-setq (methods generics) (weaken-methods)))
               ;; The writer will add MARKERS to *FEATURES* after the
               ;; collection. Keep them interned in KEYWORD until then.
               (unless (%primitive 'weaken-from-roots
                                   (list (program-entry toplevel) markers (weak-package-holders)
                                         links methods entries referred))
                 (gc :full t))
               (when links
                 (restore-class-links links))
               (setq removed (restore-package-tables))
               #-miser-no-clos
               (when links
                 (restore-methods methods generics))
               #-miser-no-pretty-printer (%restore-dispatch-entries entries table)))))
        (values (- count (length (list-all-packages))) removed dropped
                (let ((names '())
                      (index 0))
                  (dolist (entry defined (sort names 'string<))
                    (when (weak-vector-ref referred index)
                      (push (cdr entry) names))
                    (setq index (+ index 1)))))))))

(defun %global-value (symbol)
  (%object-ref symbol ':symbol ':value))

(defun %set-global-value (symbol value)
  (%object-set symbol ':symbol ':value value))

(defun %clear-definition-sources ()
  "Remove all recorded definition sources, path translation tables, and disable
further recording."
  (%set-global-value '*definition-sources-enabled* nil)
  (%set-global-value '*source-tracking-translations* '())
  (%set-global-value '*source-lookup-translations* '())
  (setq *definition-sources-enabled* nil
        *source-tracking-translations* '()
        *source-lookup-translations* '())
  (dolist (package (list-all-packages))
    (set-package-source package nil))
  (clear-definition-sources))

(defun %call-without-definition-sources (function)
  "Call FUNCTION with all recorded definition sources and global path
translation tables temporarily removed and recording disabled, restoring them
afterward."
  (let ((enabled (%global-value '*definition-sources-enabled*))
        (tracking-translations (%global-value '*source-tracking-translations*))
        (lookup-translations (%global-value '*source-lookup-translations*))
        (packages '()))
    (dolist (package (list-all-packages))
      (let ((source (package-source package)))
        (when source
          (push (cons package source) packages)
          (set-package-source package nil))))
    (multiple-value-bind (symbols objects handles) (take-definition-sources)
      (%set-global-value '*definition-sources-enabled* nil)
      (%set-global-value '*source-tracking-translations* '())
      (%set-global-value '*source-lookup-translations* '())
      (let ((*definition-sources-enabled* nil))
        (unwind-protect (funcall function)
          (%set-global-value '*definition-sources-enabled* enabled)
          (%set-global-value '*source-tracking-translations* tracking-translations)
          (%set-global-value '*source-lookup-translations* lookup-translations)
          (restore-definition-sources symbols objects handles)
          (dolist (entry packages)
            (set-package-source (car entry) (cdr entry))))))))

(defun %call-with-materialized-documentation (decode thunk restore)
  "Call THUNK with cold-section docstring offsets on symbols (including
uninterned, copied, and package-deleted symbols), packages, conditions, and
CLOS metaobjects decoded by DECODE, restoring them afterward if RESTORE is true."
  (let ((saved-cells '())
        (saved-packages '()))
    (unwind-protect
         (progn
           (flet ((materialize-symbol (symbol)
                    (do ((tail (symbol-plist symbol) (cddr tail)))
                        ((atom tail))
                      (when (and (member (car tail) *documentation-indicators*)
                                 (consp (cdr tail))
                                 (integerp (cadr tail)))
                        (when restore
                          (push (cons (cdr tail) (cadr tail)) saved-cells))
                        (rplaca (cdr tail) (funcall decode (cadr tail)))))))
             (do-all-symbols (symbol)
               (materialize-symbol symbol))
             (map-documented-symbols #'materialize-symbol))
           (dolist (package (list-all-packages))
             (let ((doc (package-documentation package)))
               (when (integerp doc)
                 (when restore
                   (push (cons package doc) saved-packages))
                 (set-package-documentation package (funcall decode doc)))))
           (call-with-materialized-condition-documentation
            decode
            (lambda ()
              #+miser-no-clos (funcall thunk)
              #-miser-no-clos (call-with-materialized-metaobject-documentation decode thunk restore))
            restore))
      (when restore
        (dolist (pair saved-cells)
          (rplaca (car pair) (cdr pair)))
        (dolist (pair saved-packages)
          (set-package-documentation (car pair) (cdr pair)))))))

(defun %call-with-materialized-sources (decode thunk restore)
  "Call THUNK with cold-section source-file offsets on packages, source tables,
and source-file handles decoded by DECODE, restoring them afterward if RESTORE is
true."
  (let ((saved-packages '()))
    (dolist (package (list-all-packages))
      (let ((source (package-source package)))
        (when (and (consp source) (integerp (car source)))
          (when restore
            (push (cons package source) saved-packages))
          (set-package-source package (cons (funcall decode (car source)) (cdr source))))))
    (unwind-protect
         (call-with-materialized-source-files decode thunk restore)
      (when restore
        (dolist (pair saved-packages)
          (set-package-source (car pair) (cdr pair)))))))

(defun strip (plan toplevel)
  "Strip the running world as PLAN says, for a program that calls TOPLEVEL,
write its report if it has one, and return the function that writes the
image: of the native namestring of the file, the toplevel function, and the
megabytes of control stack or NIL, it returns NIL, or why the image could not
be written. The cold section is rebuilt without the fields that PLAN strips, or
left out altogether when PLAN removes debug info, docstrings, and source
locations."
  (let* ((options (plan-options plan))
         (kept (plan-kept plan))
         (keep-doc (member ':documentation kept))
         (keep-src (member ':source-locations kept))
         (keep-dbg (member ':debug-info kept))
         (drop-sources (not keep-src))
         (rebuild-cold (and (or (not keep-doc) (not keep-src) (not keep-dbg))
                            (or keep-doc keep-src keep-dbg)))
         (destructive (stripping-destroys-p plan))
         (markers (remove nil (list (unless keep-doc ':miser-no-documentation)
                                    (unless keep-src ':miser-no-source-locations)
                                    (unless keep-dbg ':miser-no-debug-info)
                                    (unless (member ':compiler kept) ':miser-no-compiler)
                                    (unless (member ':debugger kept) ':miser-no-debugger)
                                    (unless (member ':exe kept) ':miser-no-exe))))
         (late (remove-if-not 'sixth (%removed plan)))
         (late-symbols (mapcan '%feature-symbols late))
         (stubs (and late (%stubs late-symbols (%keep-option (first late)))))
         (deleted 0)
         (removed 0)
         (dropped '())
         (referred '()))
    (run-pending-finalizers)
    (call-deferring-finalizers
     (lambda ()
       (without-package-locks
         (dolist (feature (%removed plan))
           (unless (sixth feature)
             (%remove-feature feature)))
         (when (and drop-sources destructive)
           (%clear-definition-sources))
         (when (>= (plan-level plan) 3)
           (multiple-value-setq (deleted removed dropped referred)
             (%shake options (member ':compiler kept) toplevel markers))))))
    (when (getf options ':report)
      (%report (getf options ':report) (plan-level plan) kept deleted removed dropped referred))
    (lambda (name toplevel control-stack-size)
      (let ((problem nil)
            (cache (and rebuild-cold (or keep-doc keep-src) (make-hash-table :test 'eql))))
        (labels ((decode (offset)
                   (or (gethash offset cache)
                       (setf (gethash offset cache) (decode-cold-string offset))))
                 (write-it ()
                   (%call-without late-symbols stubs
                                  (lambda ()
                                    (setq problem (write-world-image name toplevel markers
                                                                     control-stack-size)))))
                 (with-sources (next)
                   (cond ((and drop-sources (not destructive))
                          (%call-without-definition-sources next))
                         ((and rebuild-cold keep-src)
                          (%call-with-materialized-sources #'decode next (not destructive)))
                         (t (funcall next))))
                 (with-docs (next)
                   (cond ((and rebuild-cold keep-doc)
                          (%call-with-materialized-documentation #'decode next (not destructive)))
                         (t (funcall next)))))
          (run-pending-finalizers)
          (call-deferring-finalizers
           (lambda ()
             (with-docs (lambda () (with-sources #'write-it))))))
        (unless destructive
          (run-pending-finalizers))
        problem))))
