(defpackage #:miser-internal/kernel/symbols
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/kernel/setf)
  (:import-from #:miser-internal/kernel/environment
                #:%name-symbol #:%property #:inline-expansion #:setf-inline-expansion)
  (:import-from #:miser-ext #:symbol-global-value)
  (:import-from #:miser-internal/kernel/early-macros #:check-package-lock)
  (:import-from #:miser-internal/kernel/setf #:%get-setf-expansion)
  (:import-from #:miser-internal/kernel/strings
                #:make-builder #:builder-add-string #:builder-add-integer #:builder-string
                #:ensure-simple-string)
  (:export
   #:name-hash
   #:function-defined-p
   #:encapsulate
   #:encapsulation
   #:unencapsulate
   #:*function-documentation-hook*
   #:*cold-string-decoder*
   #:*documentation-indicators*
   #:*pending-documented-symbols*
   #:*documented-symbol-recorder*
   #:remove-documentation
   #:clear-object-documentation
   #:package-documentation
   #:set-package-documentation
   #:package-source
   #:set-package-source)
  (:documentation
   "Symbols (chapter 10 of the standard), the global function namespace:
FDEFINITION and its relatives, which accept (setf name) function names, and
DOCUMENTATION.

The documentation of a name is kept in its property list, under a property
for each documentation type, as a string or as the offset of a string record
in the image's cold section, which *COLD-STRING-DECODER* decodes. The
docstring of a compiled function is in its debug information, which
*FUNCTION-DOCUMENTATION-HOOK* reads. The compiler sets both. A package keeps
its documentation, which may be the offset of a cold string record too, in a
slot that PACKAGE-DOCUMENTATION and SET-PACKAGE-DOCUMENTATION, which
src/kernel/packages.lisp defines, access."))

(in-package #:miser-internal/kernel/symbols)

(defun symbolp (object) "True if OBJECT is a symbol." (symbolp object))

(defun symbol-name (symbol)
  "Return the name of SYMBOL."
  (check-type symbol symbol)
  (%object-ref symbol ':symbol ':name))

(defun symbol-package (symbol)
  "Return the home package of SYMBOL, or NIL."
  (check-type symbol symbol)
  (%object-ref symbol ':symbol ':package))

(defun symbol-plist (symbol)
  "Return the property list of SYMBOL."
  (check-type symbol symbol)
  (%object-ref symbol ':symbol ':plist))

(defun %plist-has-documentation-p (plist)
  (when (boundp '*documentation-indicators*)
    (do ((tail plist (cddr tail)))
        ((atom tail) nil)
      (when (or (member (car tail) *documentation-indicators*)
                (eq (car tail) 'inline-expansion)
                (eq (car tail) 'setf-inline-expansion))
        (return t)))))

(defun %set-symbol-plist (symbol plist)
  (check-type symbol symbol)
  (%object-set symbol ':symbol ':plist plist)
  (when (%plist-has-documentation-p plist)
    (%note-documented-symbol symbol))
  plist)

(defsetf symbol-plist %set-symbol-plist)

(defun get (symbol indicator &optional default)
  "Return the value of the property INDICATOR of SYMBOL, or DEFAULT."
  (check-type symbol symbol)
  (getf (%object-ref symbol ':symbol ':plist) indicator default))

(defun remprop (symbol indicator)
  "Remove the property INDICATOR of SYMBOL, and return true if it was there."
  (remf (symbol-plist symbol) indicator))

(defun keywordp (object)
  "True if OBJECT is a keyword."
  (and (symbolp object)
       (eq (%object-ref object ':symbol ':package)
           (load-time-value (%object-ref ':keyword ':symbol ':package) t))))

;;;; Values

(defun boundp (symbol)
  "True if SYMBOL has a value."
  (check-type symbol symbol)
  (not (%unboundp (%primitive 'symbol-value symbol))))

(defun symbol-value (symbol)
  "Return the value of SYMBOL in the current dynamic environment. If it has none,
signal an UNBOUND-VARIABLE error through the handler of the trap of the same
name, which offers restarts that supply a value."
  (check-type symbol symbol)
  (let ((value (%primitive 'symbol-value symbol)))
    (cond ((%unboundp value)
           (funcall (svref (vm-root trap-vector) (layout-number :traps unbound-variable)) symbol))
          (t value))))

(defun %check-variable (symbol operation)
  "Signal an error if OPERATION, which changes the value of SYMBOL, would change
a constant, or, continuably, a symbol of a locked package that is neither a
special variable nor a global variable."
  (check-type symbol symbol)
  (when (nth-value 1 (%global-constant symbol))
    (error "~S names a constant, whose value cannot change." symbol))
  (unless (or (%global-special-p symbol) (%global-global-p symbol))
    (check-package-lock operation symbol)))

(defun set (symbol value)
  "Set the value of SYMBOL in the current dynamic environment to VALUE."
  (%check-variable symbol "Setting the value of")
  (%primitive 'set-symbol-value symbol value)
  value)

(defsetf symbol-value set)

(defun symbol-global-value (symbol)
  "Return the global value of SYMBOL, ignoring dynamic bindings in the current
thread. Signal UNBOUND-VARIABLE if SYMBOL has no global value."
  (check-type symbol symbol)
  (let ((value (%object-ref symbol ':symbol ':value)))
    (cond ((%unboundp value)
           (funcall (svref (vm-root trap-vector) (layout-number :traps unbound-variable)) symbol))
          (t value))))

(defun %set-symbol-global-value (symbol value)
  (%check-variable symbol "Setting the global value of")
  (%object-set symbol ':symbol ':value value)
  value)

(defsetf symbol-global-value %set-symbol-global-value)

(defun %check-progv-symbols (symbols)
  "Return the list SYMBOLS, which PROGV binds, once it is checked that they are
symbols that can be bound."
  (dolist (symbol symbols symbols)
    (%check-variable symbol "Binding")
    (when (%global-global-p symbol)
      (error "~S names a global variable, which cannot be bound." symbol))))

(defun get-setf-expansion (place &optional environment)
  "Return the five values of the setf expansion of PLACE in ENVIRONMENT: the
temporary variables, their value forms, the store variables, the storing form,
and the accessing form."
  (%get-setf-expansion place environment))

(defun makunbound (symbol)
  "Make SYMBOL unbound, and return it."
  (check-type symbol symbol)
  (when (nth-value 1 (%global-constant symbol))
    (error "~S names a constant, whose value cannot change." symbol))
  (when (%global-global-p symbol)
    (error "~S names a global variable, which cannot be made unbound." symbol))
  (check-package-lock "Making unbound" symbol)
  (%primitive 'set-symbol-value symbol (%unbound-marker))
  symbol)

;;;; Functions

(defun %undefined-p (function)
  (eq function (vm-root undefined-function)))

(defun %raw-function (name)
  "Return the contents of the function slot or cell of NAME."
  (cond ((symbolp name) (%object-ref name ':symbol ':function))
        (t (let ((cell (get (%name-symbol name) 'setf-function-cell)))
             (cond (cell (%object-ref cell ':function-cell ':function))
                   (t (vm-root undefined-function)))))))

(defun function-defined-p (name)
  "True if NAME, a symbol or (setf symbol), has a global function definition,
not counting macros and special operators."
  (not (%undefined-p (%raw-function name))))

(defun fboundp (name)
  "True if NAME names a global function, a macro, or a special operator."
  (or (function-defined-p name)
      (and (symbolp name)
           (or (and (%global-macro name) t)
               (and (special-operator-p name) t)))))

(defun fdefinition (name)
  "Return the global function NAME, the definition that any encapsulation of it
wraps. For a macro or special operator, return a function that signals an
error when called."
  (let ((function (%raw-function name)))
    (cond ((not (%undefined-p function)) (%encapsulated function))
          ((and (symbolp name) (or (%global-macro name) (special-operator-p name)))
           (lambda (&rest arguments)
             (declare (ignore arguments))
             (error "~S is a macro or special operator, not a function." name)))
          (t (error 'undefined-function :name name)))))

(defun symbol-function (symbol)
  "Return the global function of SYMBOL."
  (check-type symbol symbol)
  (fdefinition symbol))

(defun %set-fdefinition (name function)
  (%name-symbol name)
  (%defun name function)
  function)

(defsetf fdefinition %set-fdefinition)
(defsetf symbol-function %set-fdefinition)

(defun fmakunbound (name)
  "Remove the global function or macro definition of NAME, and return NAME."
  (%name-symbol name)
  (%defun name (vm-root undefined-function))
  (when (symbolp name)
    (remprop name 'miser-internal/kernel/environment::macro))
  name)

;;;; Encapsulation

(defvar *encapsulations* nil
  "A weak table from each function that a name's calls run in place of its
definition, such as TRACE's, to the function it wraps, made when it is first
needed.")

(defun %encapsulated (function)
  "Return the function that FUNCTION wraps, through any number of
encapsulations, or FUNCTION if it is not an encapsulation."
  (loop
    (multiple-value-bind (inner found)
        (cond (*encapsulations* (gethash function *encapsulations*))
              (t (values nil nil)))
      (unless found
        (return function))
      (setq function inner))))

(defun %set-raw-function (name function)
  (cond ((symbolp name) (%object-set name ':symbol ':function function))
        (t (%object-set (%function-cell name) ':function-cell ':function function))))

(defun encapsulate (name encapsulation)
  "Make calls of NAME, a defined function, run ENCAPSULATION, a function that
wraps its definition, which FDEFINITION goes on returning; DEFMETHOD thus still
finds a generic function. Return the definition."
  (let ((definition (fdefinition name)))
    (unless *encapsulations*
      (setq *encapsulations* (make-hash-table :test 'eq :weakness ':key)))
    ;; GETHASH's setf expander is defined after this file.
    (funcall (fdefinition '(setf gethash)) (%raw-function name) encapsulation *encapsulations*)
    (%set-raw-function name encapsulation)
    definition))

(defun encapsulation (name)
  "Return the encapsulation that calls of NAME run, or NIL."
  (let ((function (%raw-function name)))
    (and *encapsulations*
         (nth-value 1 (gethash function *encapsulations*))
         function)))

(defun unencapsulate (name encapsulation)
  "Remove ENCAPSULATION from the calls of NAME, if they still run it; a new
definition of NAME has removed it already."
  (when (eq (%raw-function name) encapsulation)
    (%set-raw-function name (gethash encapsulation *encapsulations*)))
  (remhash encapsulation *encapsulations*)
  name)

;;;; Documentation

(defvar *function-documentation-hook* nil
  "A function of a function that returns its docstring or NIL, or NIL.")

(defvar *cold-string-decoder* nil
  "A function of the offset of a string record in the image's cold section that
returns the string, or NIL.")

(defvar *object-documentation* nil
  "A weak table of the documentation set for functions, made when it is first
needed.")

(defun %documentation-indicator (doc-type)
  "Return the property under which documentation of DOC-TYPE is kept."
  (case doc-type
    ((variable) '%variable-documentation)
    ((function) '%function-documentation)
    ((compiler-macro) '%compiler-macro-documentation)
    ((setf) '%setf-documentation)
    ((type) '%type-documentation)
    ((structure) '%structure-documentation)
    ((method-combination) '%method-combination-documentation)
    ((t) '%documentation)
    (otherwise (error "~S is not a documentation type." doc-type))))

(defun %documentation-place (name doc-type)
  "Return the symbol and the property under which the documentation of NAME, a
symbol or (setf symbol), of DOC-TYPE is kept."
  (cond ((symbolp name) (values name (%documentation-indicator doc-type)))
        ((and (consp name) (eq (car name) 'setf) (member doc-type '(function compiler-macro)))
         (values (car (cdr name)) (cond ((eq doc-type 'function) '%setf-function-documentation)
                                        (t '%setf-compiler-macro-documentation))))
        (t (error "Documentation of ~S as ~S is not supported." name doc-type))))

(defun %decode-documentation (documentation)
  (cond ((integerp documentation)
         (and *cold-string-decoder* (funcall *cold-string-decoder* documentation)))
        (t documentation)))

(defun %cold-string (string)
  "Return STRING. The compiler makes a literal STRING in the cold world the
offset of a record of it in the cold section."
  string)

(defvar *pending-documented-symbols* '()
  "Symbols given documentation during cold init before weak hash tables exist.")

(defvar *documented-symbol-recorder* nil
  "Hook installed by hash-tables.lisp to record documented symbols weakly.")

(defun %note-documented-symbol (symbol)
  (let ((hook (and (boundp '*documented-symbol-recorder*) *documented-symbol-recorder*)))
    (cond (hook (funcall hook symbol))
          (t (setq *pending-documented-symbols*
                   (cons symbol (and (boundp '*pending-documented-symbols*)
                                     *pending-documented-symbols*)))))))

(defun %set-documentation (name doc-type documentation)
  "Set the documentation of NAME of DOC-TYPE to DOCUMENTATION, a string, the
offset of a string in the cold section, or NIL, and return DOCUMENTATION."
  (multiple-value-bind (symbol indicator) (%documentation-place name doc-type)
    (cond (documentation
           (setf (get symbol indicator) documentation)
           (%note-documented-symbol symbol))
          (t (remprop symbol indicator)))
    documentation))

(defvar *documentation-indicators*
  '(%variable-documentation %function-documentation
    %compiler-macro-documentation %setf-documentation %type-documentation
    %structure-documentation %method-combination-documentation
    %documentation %setf-function-documentation
    %setf-compiler-macro-documentation)
  "The symbol property indicators under which documentation is kept.")

(defun remove-documentation (symbol)
  "Remove all documentation kept in SYMBOL's property list, and return SYMBOL."
  (dolist (indicator *documentation-indicators*)
    (loop
      (unless (remprop symbol indicator)
        (return))))
  symbol)

(defun clear-object-documentation ()
  "Clear function documentation overrides recorded in *OBJECT-DOCUMENTATION*."
  (%object-set '*object-documentation* ':symbol ':value nil)
  (setq *object-documentation* nil))

(defun %function-documentation (function)
  (multiple-value-bind (documentation found)
      (and *object-documentation* (gethash function *object-documentation*))
    (cond (found documentation)
          (*function-documentation-hook* (funcall *function-documentation-hook* function))
          (t nil))))

(defun documentation (object doc-type)
  "Return the documentation of OBJECT, a function, a package, or a name, of
DOC-TYPE, or NIL."
  (cond ((functionp object)
         (and (member doc-type '(function t)) (%function-documentation object)))
        ((packagep object)
         (and (eq doc-type t) (%decode-documentation (package-documentation object))))
        ((or (symbolp object) (consp object))
         (multiple-value-bind (symbol indicator) (%documentation-place object doc-type)
           (multiple-value-bind (documentation found) (%property symbol indicator)
             (cond (found (%decode-documentation documentation))
                   ((not (eq doc-type 'function)) nil)
                   ((function-defined-p object) (%function-documentation (fdefinition object)))
                   ((and (symbolp object) (%global-macro object))
                    (%function-documentation (%global-macro object)))
                   (t nil)))))
        (t nil)))

(defun (setf documentation) (documentation object doc-type)
  "Set the documentation of OBJECT, a function, a package, or a name, of DOC-TYPE
to DOCUMENTATION, a string or NIL, and return DOCUMENTATION."
  (cond ((packagep object)
         (when (eq doc-type t)
           (set-package-documentation object documentation)))
        ((functionp object)
         (unless *object-documentation*
           (setq *object-documentation* (make-hash-table :test 'eq :weakness ':key)))
         ;; GETHASH's setf expander is defined after this file.
         (cond (documentation (funcall (fdefinition '(setf gethash))
                                       documentation object *object-documentation*))
               (t (remhash object *object-documentation*))))
        (t (%set-documentation object doc-type documentation)))
  documentation)

;;;; Making symbols

(defun name-hash (name)
  "Return the 32-bit FNV-1a hash of the UTF-8 bytes of the string NAME, which a
symbol's header holds."
  (%primitive 'fnv1a-bytes name 0 (%byte-length name)))

(defun make-symbol (name)
  "Return a new uninterned symbol named NAME, or a simple string of its
characters if it is not simple."
  (check-type name string)
  (let* ((name (ensure-simple-string name))
         (symbol (%allocate ':symbol (name-hash name))))
    (%object-set symbol ':symbol ':name name)
    (%object-set symbol ':symbol ':value (%unbound-marker))
    (%object-set symbol ':symbol ':function (vm-root undefined-function))
    symbol))

(defun copy-symbol (symbol &optional copy-properties)
  "Return a new uninterned symbol with the name of SYMBOL and, if
COPY-PROPERTIES, its value, function, and a copy of its property list."
  (let ((copy (make-symbol (symbol-name symbol))))
    (when copy-properties
      (%object-set copy ':symbol ':value (%primitive 'symbol-value symbol))
      (%object-set copy ':symbol ':function (%object-ref symbol ':symbol ':function))
      (%object-set copy ':symbol ':plist (copy-list (symbol-plist symbol)))
      (when (%plist-has-documentation-p (symbol-plist copy))
        (%note-documented-symbol copy)))
    copy))

(defvar *gensym-counter* 0
  "The number that GENSYM appends to the next symbol's name.")

(defun gensym (&optional (x "G"))
  "Return a new uninterned symbol whose name is the prefix X, a string, followed
by *GENSYM-COUNTER*, which is incremented; or if X is an integer, the prefix G
followed by X."
  (let ((builder (make-builder))
        (number (cond ((integerp x) x)
                      (t *gensym-counter*))))
    (unless (and (integerp number) (>= number 0))
      (error 'type-error :datum number :expected-type 'unsigned-byte))
    (unless (integerp x)
      (setq *gensym-counter* (+ number 1)))
    (builder-add-string builder (cond ((integerp x) "G") (t x)))
    (builder-add-integer builder number)
    (make-symbol (builder-string builder))))
