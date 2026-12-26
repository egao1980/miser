(defpackage #:miser-internal/bootstrap/genesis
  (:use #:cl)
  #-miser (:import-from #:miser-internal/compiler/tape #:fnv-1a)
  (:local-nicknames (#:layout #:miser-internal/layout)
                    (#:target #:miser-internal/compiler/target)
                    (#:assemble #:miser-internal/compiler/assemble)
                    (#:insn #:miser-internal/compiler/instructions)
                    (#:tape #:miser-internal/compiler/tape)
                    (#:load #:miser-internal/compiler/load)
                    (#:ir #:miser-internal/compiler/ir)
                    (#:prim #:miser-internal/kernel/primitives))
  (:export
   #:genesis
   #:write-world
   #:fnv-1a
   #:flonum-word
   #:layout-constant
   #:root
   #:root-count
   #:image-header-index
   #:target-fixnum-p)
  (:documentation
   "Genesis: from cross-compiled tapes to a cold world.

GENESIS reads the tapes in order and builds the objects they describe in a
simulated heap that follows src/layout.lisp. It performs the operations it
can do statically: it interns symbols, builds packages from %DEFPACKAGE calls,
ignores %IN-PACKAGE calls, whose effect LOAD would undo at the end of each
file anyway, and installs functions for %DEFUN calls. Every other operation
becomes a thunk that the initial function calls in order. WRITE-WORLD lays
the heap out and writes the world file.

Genesis runs in any build host, SBCL or Miser, that has loaded layout.lisp
and the cross-compiler or the compiler. It looks up layout constants, roots,
and image header fields in layout.lisp by keywords with their names.

Packages are structure instances whose layout slot holds the symbol PACKAGE,
with the slots listed in *PACKAGE-SLOTS*. Each symbol table is a simple vector:
element 0 is the number of symbols, and then come the slots, with 0 for an
empty slot; the number of slots is a power of two at least twice the count, and
a symbol is found from the name hash in its header by probing linearly modulo
that number. Root LISP-ROOTS is a
simple vector whose element 0 is the list of all packages. The trap vector
is NIL for now. The function cell of each (setf name) function is the
property SETF-FUNCTION-CELL of the symbol. The debug info records of
templates make up the cold section, and a template's debug-info slot holds
the offset of its record there."))

(in-package #:miser-internal/bootstrap/genesis)

;;;; The layout

(defun layout-constant (name)
  "Return the value of the layout constant NAME, a keyword."
  (second (target:named-entry name layout:*constants* "layout constant")))

(defun root (name)
  "Return the number of the image root NAME, a keyword."
  (position (target:named-entry name layout:*roots* "root") layout:*roots*))

(defun root-count ()
  "Return the number of image roots."
  (length layout:*roots*))

(defun image-header-index (name)
  "Return the word index of the image header field NAME, a keyword."
  (position (target:named-entry name layout:*image-header* "image header field")
            layout:*image-header*))

(defun target-fixnum-p (object)
  "True if OBJECT is an integer in the target's fixnum range."
  (and (integerp object)
       (<= (layout-constant ':most-negative-fixnum) object
           (layout-constant ':most-positive-fixnum))))

;;;; The simulated heap

(defparameter *preferred-base* #x1000000000
  "The address where cold worlds ask to be mapped.")

(defparameter *package-slots*
  '(name nicknames use-list used-by-list local-nicknames shadowing-symbols internal-symbols
    external-symbols documentation source)
  "The slots of a package, after its layout.")

(defstruct (gobject (:constructor %make-gobject (widetag info words flags)))
  "A headered object of the simulated heap. WORDS are the words after the
header: integers, which are written as they are, other objects, which become
tagged pointers, or :undefined-function."
  widetag info words flags (address nil))

(defstruct (gcons (:constructor %make-gcons ()))
  "A cons of the simulated heap."
  (car 0) (cdr 0) (address nil))

(defstruct (gpackage (:constructor %make-gpackage (name object)))
  "A package being built, and the structure instance that will hold it."
  name object (nicknames '()) (use '()) (local-nicknames '()) (shadows '())
  (shadowing-imports '()) (imports '()) (interns '()) (exports '()) (documentation nil)
  (source nil) (symbols (make-hash-table :test 'equal)))

(defvar *objects* nil "The headered objects, in allocation order.")
(defvar *conses* nil "The conses, in allocation order.")
(defvar *cold* nil "The octets of the cold section.")
(defvar *cold-strings* nil "Cold section offsets of cold strings, by text.")
(defvar *memo* nil "The heap value of each host object already built.")
(defvar *function-cells* nil "The heap function cells, by function name.")
(defvar *packages* nil "The packages, latest first.")
(defvar *nil* nil "The symbol NIL.")
(defvar *t* nil "The symbol T.")
(defvar *thunks* nil "The functions the initial function calls, latest first.")
(defvar *macro-names* nil "The names that the tapes so far define as macros.")

;;;; Words

(defun %fixnum-word (integer)
  (ldb (byte 64 0) (ash integer (layout-constant ':fixnum-tag-bits))))

(defun %immediate (payload subtag)
  (logior (ash payload (layout-constant ':immediate-payload-shift)) subtag))

#+miser
(defun fnv-1a (string)
  (miser-internal/kernel/symbols:name-hash string))

(defun flonum-word (double)
  "Return the flonum word for DOUBLE, or NIL if it must be boxed."
  (let* ((bits (tape:double-float-bits double))
         (magnitude (ldb (byte 63 0) bits)))
    (cond ((zerop magnitude)
           (cond ((logbitp 63 bits) (layout-constant ':flonum-negative-zero))
                 (t (layout-constant ':flonum-positive-zero))))
          ((= magnitude (layout-constant ':flonum-excluded-bits)) nil)
          ((member (ldb (byte 3 60) bits) '(3 4))
           (logior (logand (ldb (byte 64 0) (logior (ash bits 3) (ash bits -61))) (lognot 3))
                   (layout-constant ':flonum-tag)))
          (t nil))))

(defun %octet-words (octets)
  "Return OCTETS packed little-endian into words, padded with zeros."
  (let ((words (make-array (ceiling (length octets) 8) :initial-element 0)))
    (loop :for octet :across octets
          :for index :from 0
          :do (setf (aref words (floor index 8))
                    (logior (aref words (floor index 8)) (ash octet (* 8 (mod index 8))))))
    (coerce words 'list)))

;;;; Allocation

(defun %allocate (widetag info words &optional (flags 0))
  (let ((object (%make-gobject (target:widetag widetag) info (coerce words 'simple-vector) flags)))
    (vector-push-extend object *objects*)
    object))

(defun %allocate-cons ()
  (let ((cons (%make-gcons)))
    (vector-push-extend cons *conses*)
    cons))

(defun %string (string)
  "Return a new heap string for STRING."
  (let ((octets (tape:utf-8-encode string)))
    (cond ((every (lambda (char) (< (char-code char) 128)) string)
           (%allocate ':string (length string)
                      (%octet-words (concatenate '(vector (unsigned-byte 8)) octets #(0)))
                      (ash 1 (layout-constant ':flag-ascii))))
          (t (%allocate ':string (length string)
                        (list* (%fixnum-word (length octets)) *nil*
                               (%octet-words (concatenate '(vector (unsigned-byte 8))
                                                          octets #(0)))))))))

(defun %list (values)
  "Return a heap list of VALUES, which are heap values."
  (let ((list *nil*))
    (dolist (value (reverse values) list)
      (setf list (%cons value list)))))

(defun %cons (car cdr)
  "Return a new heap cons of the heap values CAR and CDR."
  (let ((cons (%allocate-cons)))
    (setf (gcons-car cons) car
          (gcons-cdr cons) cdr)
    cons))

(defun %vector (values)
  (%allocate ':simple-vector (length values) values))

(defun %bignum (integer)
  (let ((digits (ceiling (1+ (integer-length integer)) 64)))
    (%allocate ':bignum digits
               (loop :for i :below digits :collect (ldb (byte 64 (* 64 i)) integer)))))

(defparameter *data-vectors*
  '((bit :bit-vector 1) ((unsigned-byte 8) :u8-vector 8) ((signed-byte 8) :s8-vector 8)
    ((unsigned-byte 16) :u16-vector 16) ((signed-byte 16) :s16-vector 16)
    ((unsigned-byte 32) :u32-vector 32) ((signed-byte 32) :s32-vector 32)
    ((unsigned-byte 64) :u64-vector 64) ((signed-byte 64) :s64-vector 64)
    (single-float :single-float-vector 32) (double-float :double-float-vector 64))
  "The specialized data vectors, smallest first, as (element-type widetag bits).")

(defun %raw-words (elements widetag bits)
  "Return ELEMENTS packed into words as the raw elements, BITS wide, of a data
vector with WIDETAG."
  (let ((packed 0)
        (position 0))
    (dolist (element elements)
      (let ((raw (case widetag
                   ((:single-float-vector) (tape:single-float-bits element))
                   ((:double-float-vector) (tape:double-float-bits element))
                   (otherwise element))))
        (setf packed (logior packed (ash (ldb (byte bits 0) raw) position))
              position (+ position bits))))
    (loop :for start :below position :by 64
          :collect (ldb (byte 64 start) packed))))

(defun %build-array (array)
  "Build the heap array for the host ARRAY, a simple array that is not a string or
a simple vector: a specialized vector, or else an array header and its data
vector."
  (let* ((type (array-element-type array))
         (elements (loop :for index :below (array-total-size array)
                         :collect (row-major-aref array index)))
         (kind (and type (find-if (lambda (kind) (subtypep type (first kind))) *data-vectors*)))
         (data (cond ((null type) *nil*)
                     (kind (%allocate (second kind) (length elements)
                                      (%raw-words elements (second kind) (third kind))))
                     ((subtypep type 'character) (%string (coerce elements 'string)))
                     (t (%allocate ':simple-vector (length elements)
                                   (make-list (length elements))))))
         (object (%intern-host
                  array
                  (cond ((and type (= (array-rank array) 1)) data)
                        (t (%allocate ':array-header (array-rank array)
                                      (list* data *nil* *nil*
                                             (mapcar '%fixnum-word (array-dimensions array)))))))))
    (when (and type (null kind) (not (subtypep type 'character)))
      (let ((index 0))
        (dolist (element elements)
          (setf (svref (gobject-words data) index) (%value element))
          (incf index))))
    object))

(defun %intern-host (object table)
  (setf (gethash object *memo*) table))

(defun %value (object)
  "Return the heap value of the host OBJECT, building it if needed."
  (cond ((null object) *nil*)
        ((eq object t) *t*)
        ((or (gobject-p object) (gcons-p object)) object)
        ((target:unbound-marker-p object) (layout-constant ':unbound-marker))
        ((target-fixnum-p object) (%fixnum-word object))
        ((characterp object)
         (%immediate (char-code object) (layout-constant ':character-subtag)))
        ((typep object 'single-float)
         (%immediate (tape:single-float-bits object) (layout-constant ':single-float-subtag)))
        ((typep object 'double-float)
         (or (flonum-word object)
             (%allocate ':double-float 0 (list (tape:double-float-bits object)))))
        ((symbolp object) (%symbol object))
        (t (or (gethash object *memo*) (%build object)))))

(defun %build (object)
  "Build the heap object for the host OBJECT, which has identity."
  (etypecase object
    (integer (%intern-host object (%bignum object)))
    (ratio (%intern-host object (%allocate ':ratio 0 (list (%value (numerator object))
                                                           (%value (denominator object))))))
    (complex
     (%intern-host object
                   (etypecase (realpart object)
                     (rational (%allocate ':complex-rational 0
                                          (list (%value (realpart object))
                                                (%value (imagpart object)))))
                     (single-float
                      (%allocate ':complex-single-float 0
                                 (list (logior (tape:single-float-bits (realpart object))
                                               (ash (tape:single-float-bits (imagpart object))
                                                    32)))))
                     (double-float
                      (%allocate ':complex-double-float 0
                                 (list (tape:double-float-bits (realpart object))
                                       (tape:double-float-bits (imagpart object))))))))
    (string (%intern-host object (%string object)))
    (cons (%build-list object))
    (simple-vector
     (let ((vector (%intern-host object (%allocate ':simple-vector (length object)
                                                   (make-list (length object))))))
       (dotimes (i (length object) vector)
         (setf (svref (gobject-words vector) i) (%value (svref object i))))))
    (array (%build-array object))
    (hash-table
     (error "The cold world cannot contain a hash table; use LOAD-TIME-VALUE instead."))
    (tape:saved-structure
     (let* ((size (tape:saved-structure-size object))
            (instance (%intern-host object (%allocate ':structure-instance size
                                                      (make-list (1+ size) :initial-element *nil*)))))
       ;; DEFSTRUCT installs the layout at cold init, not in the build host.
       (push (%value (%call-thunk 'load:miser-object
                                  (list ':structure (tape:saved-structure-name object) size instance)))
             *thunks*)
       (dolist (slot (reverse (tape:saved-structure-slots object)) instance)
         (setf (svref (gobject-words instance) (1+ (car slot))) (%value (cdr slot))))))
    (ir:cell
     (let ((cell (%intern-host object (%allocate ':value-cell 0 (list 0)))))
       (setf (svref (gobject-words cell) 0) (%value (ir:cell-value object)))
       cell))
    (ir:function-cell (%function-cell (ir:function-cell-name object)))
    (ir:cold-string
     (%intern-host object (%cold-string-record (ir:cold-string-text object))))
    (assemble:template (%build-template object))))

(defun %function-cell (name)
  "Return the heap function cell of NAME, (setf symbol), making it if needed with
an undefined function and recording it as the symbol's property
SETF-FUNCTION-CELL."
  (or (gethash name *function-cells*)
      (let* ((cell (%allocate ':function-cell 0 (list 0 ':undefined-function)))
             (symbol (%symbol (second name)))
             (words (gobject-words symbol)))
        (setf (gethash name *function-cells*) cell
              (svref (gobject-words cell) 0) (%value name)
              (svref words 4) (%cons (%symbol 'prim:setf-function-cell)
                                     (%cons cell (svref words 4))))
        cell)))

(defun %build-list (list)
  (let* ((head (%intern-host list (%allocate-cons)))
         (cons head))
    (loop
      (setf (gcons-car cons) (%value (car list)))
      (let ((next (cdr list)))
        (cond ((and (consp next) (not (gethash next *memo*)))
               (let ((new (%intern-host next (%allocate-cons))))
                 (setf (gcons-cdr cons) new
                       cons new
                       list next)))
              (t (setf (gcons-cdr cons) (%value next))
                 (return head)))))))

(defun %cold-record (octets)
  "Append OCTETS, a debug info or cold string record, to the cold section and
return its offset there as a fixnum word, or return NIL if OCTETS is NIL."
  (cond ((null octets) *nil*)
        (t (let ((offset (length *cold*)))
             (dotimes (index (length octets))
               (vector-push-extend (aref octets index) *cold*))
             (%fixnum-word offset)))))

(defun %cold-string-record (string)
  "Return the cold section offset of STRING, writing it once per distinct text."
  (cond ((null string) *nil*)
        (t (or (gethash string *cold-strings*)
               (setf (gethash string *cold-strings*)
                     (%cold-record (tape:encode-cold-string string)))))))

(defun %build-template (template)
  (let* ((constants (assemble:template-constants template))
         (bytecode (assemble:template-bytecode template))
         (object (%intern-host
                  template
                  (%allocate ':template (length constants)
                             (append (list 0 (%fixnum-word (assemble:template-frame-size template))
                                           (%fixnum-word (length bytecode))
                                           (%cold-record (assemble:template-debug-info template))
                                           (%fixnum-word 0))
                                     (make-list (length constants))
                                     (%octet-words bytecode))))))
    (setf (svref (gobject-words object) 0) (%value (assemble:template-name template)))
    (dotimes (i (length constants) object)
      (setf (svref (gobject-words object) (+ 5 i)) (%value (svref constants i))))))

;;;; Symbols and packages

(defun %package (name)
  "Return the package named NAME, or with the nickname NAME, creating it if needed."
  (or (find-if (lambda (package)
                 (or (string= (gpackage-name package) name)
                     (member name (gpackage-nicknames package) :test 'string=)))
               *packages*)
      (let ((package (%make-gpackage name (%allocate ':structure-instance (length *package-slots*)
                                                     (make-list (1+ (length *package-slots*))
                                                                :initial-element 0)))))
        (push package *packages*)
        package)))

(defun %new-symbol (name package)
  "Make a symbol named NAME whose home is the gpackage PACKAGE, or NIL."
  (let ((symbol (%allocate ':symbol (fnv-1a name) (list 0 0 0 0 0))))
    (when package
      (setf (gethash name (gpackage-symbols package)) symbol))
    (setf (svref (gobject-words symbol) 0) (%string name)
          (svref (gobject-words symbol) 1) (cond (package (gpackage-object package)) (t *nil*))
          (svref (gobject-words symbol) 2)
          (cond ((and package (string= (gpackage-name package) "KEYWORD")) symbol)
                (t (layout-constant ':unbound-marker)))
          (svref (gobject-words symbol) 3) ':undefined-function
          (svref (gobject-words symbol) 4) *nil*)
    symbol))

(defun %intern (name package-name)
  (let ((package (%package package-name)))
    (or (gethash name (gpackage-symbols package))
        (%new-symbol name package))))

(defun %target-package-name (package)
  "Return the name of the target package that the build host's PACKAGE stands
for: in the cross-compiler, MISER-XC stands for COMMON-LISP and MISER-XC-USER
for COMMON-LISP-USER."
  (let ((name (package-name package)))
    (cond ((string= name "MISER-XC") "COMMON-LISP")
          ((string= name "MISER-XC-USER") "COMMON-LISP-USER")
          (t name))))

(defun %symbol (symbol)
  (or (gethash symbol *memo*)
      (%intern-host symbol
                    (cond ((symbol-package symbol)
                           (%intern (symbol-name symbol)
                                    (%target-package-name (symbol-package symbol))))
                          (t (%new-symbol (symbol-name symbol) nil))))))

(defun %bootstrap ()
  "Make COMMON-LISP, NIL, T, KEYWORD, whose symbols are all external,
COMMON-LISP-USER, and :ALLOW-OTHER-KEYS, which is a root."
  (setf *nil* (%intern "NIL" "COMMON-LISP")
        (svref (gobject-words *nil*) 2) *nil*
        (svref (gobject-words *nil*) 4) *nil*
        *t* (%intern "T" "COMMON-LISP")
        (svref (gobject-words *t*) 2) *t*
        (gethash nil *memo*) *nil*
        (gethash t *memo*) *t*)
  (%defpackage "KEYWORD" '())
  (%defpackage "COMMON-LISP-USER" '(:nicknames ("CL-USER") :use ("COMMON-LISP")))
  (%symbol ':allow-other-keys))

(defun %defpackage (name options &optional source-file source-position)
  "Record the definition of the package NAME, with the normalized OPTIONS."
  (let ((package (%package name))
        (file (cond ((ir:cold-string-p source-file) (ir:cold-string-text source-file))
                    (t source-file))))
    (setf (gpackage-source package) (and file (cons file source-position)))
    (loop :for (key value) :on options :by #'cddr
          :do (case key
                ((:nicknames) (setf (gpackage-nicknames package) value))
                ((:use) (setf (gpackage-use package) value))
                ((:shadow) (setf (gpackage-shadows package) (append (gpackage-shadows package) value)))
                ((:shadowing-import-from)
                 (push value (gpackage-shadowing-imports package)))
                ((:import-from) (push value (gpackage-imports package)))
                ((:intern) (setf (gpackage-interns package) (append (gpackage-interns package) value)))
                ((:export) (setf (gpackage-exports package) (append (gpackage-exports package) value)))
                ((:local-nicknames) (setf (gpackage-local-nicknames package) value))
                ((:documentation) (setf (gpackage-documentation package) value))))))

(defun %accessible (package name)
  "Return the symbol named NAME present in or inherited by PACKAGE, or NIL."
  (or (gethash name (gpackage-symbols package))
      (dolist (used (gpackage-use package) nil)
        (let ((used (%package used)))
          (when (member name (gpackage-exports used) :test 'string=)
            (return (%accessible used name)))))))

(defun %import-from (package entry)
  (let ((source (%package (first entry))))
    (dolist (name (rest entry))
      (setf (gethash name (gpackage-symbols package))
            (or (%accessible source name) (%intern name (gpackage-name source)))))))

(defun %resolve-package (package)
  "Make the symbols that PACKAGE's definition names present in it."
  (dolist (name (append (gpackage-shadows package) (gpackage-interns package)))
    (%intern name (gpackage-name package)))
  (dolist (entry (reverse (gpackage-shadowing-imports package)))
    (%import-from package entry))
  (dolist (entry (reverse (gpackage-imports package)))
    (%import-from package entry))
  (dolist (name (gpackage-exports package))
    (setf (gethash name (gpackage-symbols package))
          (or (%accessible package name) (%intern name (gpackage-name package))))))

(defun %table (entries)
  "Return a heap symbol table of ENTRIES, a list of (name . symbol)."
  (let* ((capacity (max 8 (ash 1 (integer-length (* 2 (length entries))))))
         (empty (%fixnum-word 0))
         (words (make-array (1+ capacity) :initial-element empty)))
    (setf (aref words 0) (%fixnum-word (length entries)))
    (dolist (entry entries)
      (let ((index (logand (fnv-1a (car entry)) (1- capacity))))
        (loop :until (eql (aref words (1+ index)) empty)
              :do (setf index (logand (1+ index) (1- capacity))))
        (setf (aref words (1+ index)) (cdr entry))))
    (%vector (coerce words 'list))))

(defun %fill-package (package)
  (let ((internal '())
        (external '())
        (shadowing (mapcar (lambda (name) (gethash name (gpackage-symbols package)))
                           (append (gpackage-shadows package)
                                   (mapcan (lambda (entry) (copy-list (rest entry)))
                                           (reverse (gpackage-shadowing-imports package)))))))
    (dolist (name (sort (loop :for name :being :the :hash-keys :of (gpackage-symbols package)
                              :collect name)
                        'string<))
      (let ((entry (cons name (gethash name (gpackage-symbols package)))))
        (cond ((or (member name (gpackage-exports package) :test 'string=)
                   (string= (gpackage-name package) "KEYWORD"))
               (push entry external))
              (t (push entry internal)))))
    (let ((words (gobject-words (gpackage-object package))))
      (setf (svref words 0) (%symbol 'package)
            (svref words 1) (%string (gpackage-name package))
            (svref words 2) (%list (mapcar '%string (gpackage-nicknames package)))
            (svref words 3) (%list (mapcar (lambda (name) (gpackage-object (%package name)))
                                           (gpackage-use package)))
            (svref words 4) (%list (mapcar 'gpackage-object
                                           (remove-if-not (lambda (other)
                                                            (member package (gpackage-use other)
                                                                    :key '%package))
                                                          (reverse *packages*))))
            (svref words 5) (%list (mapcar (lambda (entry)
                                             (let ((cons (%allocate-cons)))
                                               (setf (gcons-car cons) (%string (first entry))
                                                     (gcons-cdr cons)
                                                     (gpackage-object (%package (second entry))))
                                               cons))
                                           (gpackage-local-nicknames package)))
            (svref words 6) (%list shadowing)
            (svref words 7) (%table (nreverse internal))
            (svref words 8) (%table (nreverse external))
            (svref words 9) (%cold-string-record (gpackage-documentation package))
            (svref words 10) (let ((source (gpackage-source package)))
                               (cond (source (%cons (%cold-string-record (car source))
                                                    (%value (cdr source))))
                                     (t *nil*)))))))

;;;; Top-level operations

(defun %call-thunk (name arguments)
  "Return a host template that calls the global function NAME with ARGUMENTS."
  (let ((template (assemble:make-template nil))
        (area (insn:make-area (make-list (length arguments)) 3)))
    (setf (insn:area-base area) 3)
    (assemble:assemble template
                       (append '((:entry-exact 0))
                               (loop :for argument :in arguments
                                     :for index :from 1
                                     :append (list (list ':lda-const index)
                                                   (list ':sta (+ 2 index))))
                               (list (list ':tail-call-global 0 area) '(:return-mv)))
                       (+ 3 (length arguments))
                       (coerce (cons name arguments) 'simple-vector))))

(defun %perform (operation)
  "Perform the tape OPERATION statically, or record a thunk for it."
  (case (first operation)
    ((:thunk) (push (%value (second operation)) *thunks*))
    ((:create :init)
     (error "The cold world cannot contain an object that MAKE-LOAD-FORM describes; ~
use LOAD-TIME-VALUE instead."))
    (otherwise
     (let ((name (second operation)))
       (cond ((eq name 'prim:%defpackage)
              (%defpackage (third operation) (fourth operation)
                           (fifth operation) (sixth operation)))
             ((eq name 'prim:%in-package) nil)
             ((and (eq name 'prim:%defun) (symbolp (third operation)))
              ;; Functions are defined now and macros at cold init, so a
              ;; function cannot follow a macro of the same name.
              (when (gethash (third operation) *macro-names*)
                (error "~S is defined as a macro and then as a function." (third operation)))
              (setf (svref (gobject-words (%symbol (third operation))) 3)
                    (%value (fourth operation))))
             ((eq name 'prim:%defun)
              (setf (svref (gobject-words (%function-cell (third operation))) 1)
                    (%value (fourth operation))))
             (t (when (eq name 'prim:%defmacro)
                  (setf (gethash (third operation) *macro-names*) t))
                (push (%value (%call-thunk name (cddr operation))) *thunks*)))))))

(defun %initial-function (thunks)
  "Return a host template that calls each of the heap functions THUNKS in order."
  (let ((template (assemble:make-template ':cold-init))
        (area (insn:make-area '() 3)))
    (setf (insn:area-base area) 6)
    (assemble:assemble template
                       `((:entry-exact 0)
                         (:lda-const 0) (:sta 1)
                         (:lda-fixnum 0) (:sta 0)
                         (:label 1)
                         (:lda 1) (:vector-length) (:less 0) (:jump-if-nil 2)
                         (:lda 0) (:svref 1) (:sta 2)
                         (:call 2 ,area)
                         (:lda 0) (:add-fixnum 1) (:sta 0)
                         (:jump 1)
                         (:label 2)
                         (:lda-nil) (:return))
                       6
                       (vector (%vector thunks)))))

(defun %undefined-function ()
  "Return the host template that stands for an undefined function."
  (assemble:assemble (assemble:make-template 'undefined-function)
                     '((:entry 0) (:lda-nil) (:return))
                     1
                     (vector (vector 0 0 t nil nil))))

(defstruct (image (:constructor %make-image))
  "The image of a cold world in the simulated heap, with its cold section."
  objects conses roots cold)

(defun genesis (tape-paths &optional operations)
  "Load the tapes at TAPE-PATHS, in order, into a new simulated heap, then
perform the tape OPERATIONS, as a last tape would, and return the image."
  (let ((*objects* (make-array 1024 :adjustable t :fill-pointer 0))
        (*conses* (make-array 1024 :adjustable t :fill-pointer 0))
        (*cold* (make-array 4096 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (*cold-strings* (make-hash-table :test 'equal))
        (*memo* (make-hash-table :test 'eql))
        (*function-cells* (make-hash-table :test 'equal))
        (*packages* '())
        (*nil* nil)
        (*t* nil)
        (*thunks* '())
        (*macro-names* (make-hash-table :test 'eq)))
    (%bootstrap)
    (dolist (path tape-paths)
      (load:read-tape path '%perform 'tape:compiler-object))
    (mapc '%perform operations)
    (let* ((undefined (%value (%undefined-function)))
           (initial (%value (%initial-function (reverse *thunks*)))))
      (loop :for index :from 0
            :while (< index (length *packages*))
            :do (%resolve-package (nth (- (length *packages*) index 1) *packages*)))
      (dolist (package (reverse *packages*))
        (%fill-package package))
      (let ((lisp-roots (%vector (list (%list (mapcar 'gpackage-object (reverse *packages*)))))))
        (%make-image :objects *objects* :conses *conses* :cold *cold*
                     :roots (list (cons ':nil *nil*) (cons ':t *t*)
                                  (cons ':initial-function initial)
                                  (cons ':trap-vector *nil*)
                                  (cons ':undefined-function undefined)
                                  (cons ':lisp-roots lisp-roots)
                                  (cons ':allow-other-keys (%symbol ':allow-other-keys))))))))

;;;; Writing the world

(defun %round-up (value alignment)
  (* alignment (ceiling value alignment)))

(defun %function-widetag-p (widetag)
  (member widetag '#.(mapcar 'target:widetag '(:template :closure :funcallable-instance))))

(defun %word (value undefined)
  (etypecase value
    (integer value)
    (gobject (logior (gobject-address value)
                     (cond ((%function-widetag-p (gobject-widetag value))
                            #.(layout-constant ':function-lowtag))
                           (t #.(layout-constant ':object-lowtag)))))
    (gcons (logior (gcons-address value) #.(layout-constant ':cons-lowtag)))
    ((eql :undefined-function) (%word undefined undefined))))

(defun %write-words (stream words)
  (dolist (word words)
    (dotimes (i 8)
      (write-byte (ldb (byte 8 (* 8 i)) word) stream))))

(defun %pad (stream from to)
  (loop :repeat (- to from) :do (write-byte 0 stream)))

(defun write-world (image path &key (base *preferred-base*))
  "Lay out IMAGE at BASE and write it as a world file to PATH."
  (let* ((alignment (layout-constant ':segment-alignment))
         (card-bytes (layout-constant ':card-bytes))
         (undefined (cdr (assoc ':undefined-function (image-roots image))))
         (offset 0)
         (starts '()))
    (loop :for object :across (image-objects image)
          :do (setf (gobject-address object) (+ base offset))
              (push offset starts)
              (incf offset (* 8 (1+ (length (gobject-words object))))))
    (let* ((objects-bytes offset)
           (cards-count (ceiling objects-bytes card-bytes))
           (conses-offset (* cards-count card-bytes))
           (conses-bytes (* 16 (length (image-conses image))))
           (objects-file-offset alignment)
           (cards-file-offset (%round-up (+ objects-file-offset conses-offset conses-bytes) 8))
           (cold-file-offset (+ cards-file-offset (* 4 cards-count)))
           (header (make-array (layout-constant ':image-header-words) :initial-element 0)))
      (loop :for cons :across (image-conses image)
            :for index :from 0
            :do (setf (gcons-address cons) (+ base conses-offset (* 16 index))))
      (flet ((field (name value)
               (setf (aref header (image-header-index name)) value)))
        (field ':magic (layout-constant ':image-magic))
        (field ':abi (layout:abi-fingerprint))
        (field ':preferred-base base)
        (field ':objects-file-offset objects-file-offset)
        (field ':objects-bytes objects-bytes)
        (field ':conses-offset conses-offset)
        (field ':conses-bytes conses-bytes)
        (field ':cards-file-offset cards-file-offset)
        (field ':cards-count cards-count)
        (field ':cold-file-offset cold-file-offset)
        (field ':cold-bytes (length (image-cold image)))
        (field ':root-count (root-count)))
      (loop :for (name . value) :in (image-roots image)
            :do (setf (aref header (+ (image-header-index ':roots) (root name)))
                      (%word value undefined)))
      (with-open-file (stream path :direction ':output :element-type '(unsigned-byte 8)
                                   :if-exists ':supersede)
        (%write-words stream (coerce header 'list))
        (%pad stream (* 8 (length header)) objects-file-offset)
        (loop :for object :across (image-objects image)
              :do (%write-words stream
                                (cons (logior (gobject-widetag object)
                                              (ash (gobject-flags object)
                                                   (layout-constant ':header-flags-shift))
                                              (ash (gobject-info object)
                                                   (layout-constant ':header-info-shift)))
                                      (map 'list (lambda (word) (%word word undefined))
                                           (gobject-words object)))))
        (%pad stream objects-bytes conses-offset)
        (loop :for cons :across (image-conses image)
              :do (%write-words stream (list (%word (gcons-car cons) undefined)
                                             (%word (gcons-cdr cons) undefined))))
        (%pad stream (+ objects-file-offset conses-offset conses-bytes) cards-file-offset)
        (let ((starts (coerce (nreverse starts) 'simple-vector))
              (object 0))
          (dotimes (card cards-count)
            (let ((card-start (* card card-bytes)))
              (loop :while (and (< (1+ object) (length starts))
                                (<= (svref starts (1+ object)) card-start))
                    :do (incf object))
              (let ((back (floor (- card-start (svref starts object)) 8)))
                (dotimes (i 4)
                  (write-byte (ldb (byte 8 (* 8 i)) back) stream))))))
        (write-sequence (image-cold image) stream))
      path)))
