(defpackage #:miser-internal/kernel/primitives
  (:use)
  (:export
   ;; A special operator beyond the standard ones.
   #:named-lambda
   ;; Primitive operators, which the compiler open-codes.
   #:%write-bytes
   #:%read-bytes
   #:%exit
   #:%gc
   #:%object-ref
   #:%object-set
   #:%header-info
   #:%type-code
   #:%typep
   #:%allocate
   #:%allocate-vector
   #:%unboundp
   #:%quotient
   #:%byte-ref
   #:%byte-set
   #:%byte-length
   #:%set-svref
   #:%object-ref-x
   #:%object-set-x
   #:%unbound-marker
   #:%primitive
   #:%aref1
   #:%set-aref1
   #:%struct-ref
   #:%struct-set
   #:%struct-typep
   ;; The function cell of a function name, and the property of S whose
   ;; value is the function cell of (setf S).
   #:%function-cell
   #:setf-function-cell
   ;; Definitions, which definition macros expand into.
   #:%defun
   #:%defmacro
   #:%define-compiler-macro
   #:%define-symbol-macro
   #:%defconstant
   #:%proclaim-special
   #:%proclaim-global
   #:%init-global
   #:%defpackage
   #:%in-package
   #:%set-documentation
   #:%set-definition-source
   #:%set-object-source
   #:%source-file
   #:%intern-source-file
   #:%cold-string
   ;; The check of the symbols that PROGV binds.
   #:%check-progv-symbols
   ;; The functions that calls of / and COMPLEX with fixed arguments become.
   #:divide2
   #:%complex1
   #:%complex2
   ;; Debug tags emitted by the compiler.
   #:%debug-activation
   #:%debug-site
   #:%debug-event
   #:*debug-activations*
   ;; Queries of the global environment, which the compiler makes.
   #:%global-macro
   #:%global-compiler-macro
   #:%global-symbol-macro
   #:%global-special-p
   #:%global-global-p
   #:%global-constant
   ;; Proclamations that only the compiler uses.
   #:%global-inline
   #:%set-global-inline
   #:%global-inline-expansion
   #:%set-inline-expansion
   #:%global-ftype
   #:%set-global-ftype
   #:%global-policy
   #:%set-global-policy
   ;; The variable of the proclaimed optimize qualities, which COMPILE-FILE
   ;; and LOAD bind.
   #:*policy*
   ;; The source file and position of the form being compiled or loaded.
   #:*source-file*
   #:*source-position*
   #:%remembered-package
   #:%remembered-designator
   #:%make-simple-vector)
  (:documentation
   "Names that the compiler, the kernel, and the bootstrap agree on.

NAMED-LAMBDA is a special operator: (named-lambda name lambda-list . body)
is a function like (lambda lambda-list . body) whose template is named NAME.

The primitive operators compile to single instructions:
(%write-bytes fd object start end), (%read-bytes fd object start end),
(%exit code), and (%gc full) call the C primitives of the same names;
(%object-ref object 'type 'slot) and (%object-set object 'type 'slot value)
access the slot of a headered object named in src/layout.lisp, with TYPE
and SLOT quoted keywords; (%header-info object), (%type-code object), and
(%typep object 'class) are the instructions of the same names, with CLASS a
type class as a keyword; (%allocate 'widetag info) and
(%allocate-vector 'widetag info) make an object of the widetag, a keyword,
whose header's info field is INFO and whose size follows from its layout;
(%unboundp object) is true if OBJECT is the unbound marker; (%quotient a b)
is the quotient of (truncate a b); (%byte-ref object index),
(%byte-set u8-vector index byte), and (%byte-length object) access the
bytes of a u8-vector or, reading, the UTF-8 encoding of a string;
(%set-svref vector index value) stores into a simple vector;
(%object-ref-x object index) and (%object-set-x object index value) access
word INDEX, counting the header as 0, of a headered object, unchecked;
(%aref1 vector index) and (%set-aref1 vector index value) are the AREF1 and
SET-AREF1 instructions, which access an element of any vector;
(%struct-ref instance 'name index), (%struct-set instance 'name index value),
and (%struct-typep object 'name) are the STRUCT-REF, STRUCT-SET, and
STRUCT-TYPEP instructions for the structure NAME, with INDEX a constant
below 256; and
(%primitive 'name argument...) calls the C primitive NAME of src/layout.lisp.

The definition functions record definitions in the global environment, and
the query functions read it. In the cross-compiler they work on the
cross-compiler's environment (src/bootstrap/xc-environment.lisp), and in
Miser on its own (src/kernel/environment.lisp):

  (%defun name function)                    Set the global function of NAME.
  (%defmacro name expander)                 Make NAME a global macro.
  (%define-compiler-macro name expander)    Set NAME's compiler macro.
  (%define-symbol-macro name expansion)     Make NAME a global symbol macro.
  (%defconstant name value)                 Make NAME a constant.
  (%proclaim-special name)                  Proclaim NAME special.
  (%proclaim-global name)                   Proclaim NAME global (DEFGLOBAL).
  (%init-global name thunk)                 Initialize global NAME with (FUNCALL THUNK)
                                            if unbound, once across threads.
  (%defpackage name options)                Define a package; OPTIONS is a
                                            plist of normalized options.
  (%in-package name)                        Make the package NAME current.
  (%set-documentation name type doc)        Set the documentation of NAME of the
                                            documentation TYPE to DOC.
  (%set-definition-source name kind file pos)
                                            Record FILE and POS as the source
                                            location of NAME of KIND, or clear
                                            it if FILE is NIL.
  (%set-object-source object file pos [unknown])
                                            Record FILE and POS as the source
                                            location of OBJECT, or clear it (or
                                            mark it :UNKNOWN) if FILE is NIL.
  (%cold-string string)                     STRING; in the cold world, the
                                            compiler makes a literal STRING the
                                            offset of a record of it in the
                                            cold section.
  (%global-macro name)                      NAME's expander, or NIL.
  (%global-compiler-macro name)             NAME's compiler macro, or NIL.
  (%global-symbol-macro name)               NAME's expansion and true, or NIL
                                            and NIL.
  (%global-special-p name)                  True if NAME is special.
  (%global-global-p name)                   True if NAME is global (DEFGLOBAL).
  (%global-constant name)                   NAME's value and true if NAME is a
                                            constant, else NIL and NIL.
  (%global-inline name)                     INLINE or NOTINLINE if the function
                                            NAME is proclaimed so, else NIL.
  (%set-global-inline name status)          Record that proclamation.
  (%global-inline-expansion name)           The lambda expression that inlines
                                            the function NAME, or NIL.
  (%set-inline-expansion name expression)   Record it.
  (%global-ftype name)                      The type that an FTYPE proclamation
                                            gives the function NAME, or NIL.
  (%set-global-ftype name type)             Record that proclamation.
  (%global-policy)                          The proclaimed optimize qualities,
                                            as (quality . value) entries.
  (%set-global-policy policy)               Replace them.
  (%function-cell name)                     The function cell of the function
                                            name (setf symbol), kept as the
                                            symbol's property SETF-FUNCTION-CELL,
                                            or the symbol itself for a symbol.

Each definition function returns NAME.

The special variable *POLICY* holds the qualities that %GLOBAL-POLICY returns.
COMPILE-FILE and LOAD bind it, so that the optimize proclamations of a file
end with the file."))

(in-package #:miser-internal/kernel/primitives)
