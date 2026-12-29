(defpackage #:miser-internal/compiler/target
  (:use #:cl)
  (:import-from #:miser-ext #:defglobal)
  (:local-nicknames (#:layout #:miser-internal/layout)
                    (#:prim #:miser-internal/kernel/primitives))
  (:export
   #:opcode-size
   #:opcode-encoding
   #:opcode-name
   #:opcode-operands
   #:+short-store-base+
   #:wide-form
   #:*switch-failures*
   #:operand-size
   #:operand-signed-p
   #:jump-operand-p
   #:named-entry
   #:widetag
   #:widetag-name
   #:+array-dimension-limit+
   #:type-class
   #:type-class-name
   #:primitive
   #:slot-index
   #:type-specifier-class
   #:subclass-p
   #:unbound-marker
   #:unbound-marker-p
   #:symbol-hash
   #:octet-count
   #:set-octet)
  (:documentation
   "The target as src/layout.lisp describes it, with names as keywords.

The compiler, the assembler, the disassembler, and genesis name opcodes,
operand kinds, widetags, type classes, primitives, and object slots by
keywords with the names that layout.lisp gives them, such as ':call-global
or ':symbol.

The tables that the compiler needs are copied from layout.lisp, without its
documentation, when this file is read, so layout.lisp is not part of the
cold world. Genesis, which runs in a build host that has loaded layout.lisp,
looks up the rest itself."))

(in-package #:miser-internal/compiler/target)

(defun %keyword (symbol)
  (intern (symbol-name symbol) '#:keyword))

(defun %position (name names what)
  "Return the position in NAMES, keywords or strings, of the name of the symbol
NAME."
  (or (position name names)
      (position (symbol-name name) names :key 'string :test 'string=)
      (error "Unknown ~A: ~S" what name)))

(defun %entry-name (entry)
  (symbol-name (first entry)))

(defun named-entry (name entries what)
  "Return the element of ENTRIES, lists that start with a symbol, whose symbol has
the name of the symbol NAME, or signal an error about the unknown WHAT."
  (or (find (symbol-name name) entries :key '%entry-name :test 'string=)
      (error "Unknown ~A: ~S" what name)))

(defglobal *operand-specs*
  '#.(mapcar (lambda (entry)
               (destructuring-bind (kind bytes signed-p doc) entry
                 (declare (ignore doc))
                 (let ((limit (ash 1 (- (* 8 bytes) (if signed-p 1 0)))))
                   (list (%keyword kind) bytes (if signed-p (- limit) 0) (1- limit)))))
             layout:*operand-kinds*)
  "One (kind bytes least greatest) specification per operand kind.")

(defun %operand-spec (kind)
  (named-entry kind *operand-specs* "operand kind"))

(defun operand-size (kind)
  "Return the size in bytes of an operand of KIND."
  (second (%operand-spec kind)))

(defun operand-signed-p (kind)
  "True if operands of KIND are signed."
  (minusp (third (%operand-spec kind))))

(declaim (inline jump-operand-p))
(defun jump-operand-p (kind)
  "True if an operand of KIND is a displacement from the instruction end."
  (or (eq kind ':jump8) (eq kind ':jump32)))

(defglobal *opcode-table*
  (let ((encodings '())
        (number -1))
    (map 'simple-vector
         (lambda (entry)
           (let* ((kinds (rest entry))
                  (encoding (find kinds encodings :key 'cdddr :test 'equal)))
             (unless encoding
               (let ((specs (mapcar '%operand-spec kinds))
                     (short-jump-p (eq (car (last kinds)) ':jump8)))
                 (setq encoding (list* (1+ (reduce '+ specs :key 'second)) specs short-jump-p kinds))
                 (push encoding encodings)))
             (list* (first entry) (incf number) encoding)))
         '#.(mapcar (lambda (entry) (mapcar '%keyword (cons (first entry) (second entry))))
                    layout:*opcodes*)))
  "The opcodes by number, each (name number size specifications short-jump-p . kinds).
Opcodes with the same operands share the entire tail after the number.")

(defun symbol-hash (symbol)
  "Return a hash of SYMBOL that is cheap to compute, for tables that are made and
searched in the same Lisp: in Miser, the hash of its name that its header
keeps, which SXHASH reaches only after testing the type of SYMBOL several
times, and in a host Lisp, its SXHASH."
  #-miser (sxhash symbol)
  #+miser (logand (prim:%header-info symbol) #xFFFFFFFF))

(defglobal *opcodes*
  (let ((table (make-array 256 :initial-element nil)))
    (dotimes (number (length *opcode-table*) table)
      (let* ((entry (svref *opcode-table* number))
             (index (logand (symbol-hash (first entry)) 255)))
        (loop
          (unless (svref table index)
            (return))
          (setq index (logand (+ index 1) 255)))
        (setf (svref table index) entry))))
  "An open-addressed index of the entries of *OPCODE-TABLE*, by the
SYMBOL-HASH of their names. The assembler and register allocator look
opcodes up for every instruction, and this is faster than a hash table.")

(defun %opcode (name)
  "Return the entry of opcode NAME in *OPCODE-TABLE*, without its name."
  (let ((index (logand (symbol-hash name) 255)))
    (loop
      (let ((entry (svref *opcodes* index)))
        (cond ((null entry) (error "Unknown opcode: ~S" name))
              ((eq (first entry) name) (return (rest entry))))
        (setq index (logand (+ index 1) 255))))))

(defun opcode-size (name)
  "Return the size in bytes of an instruction with the opcode NAME and
whether its last operand is a short branch displacement."
  (let ((entry (%opcode name)))
    (values (second entry) (fourth entry))))

(defun opcode-encoding (name)
  "Return the number of the opcode NAME, the size in bytes of its
instructions, and a list that specifies its operands, each as a list of the
operand kind, its size in bytes, and the least and greatest values it holds."
  (let ((entry (%opcode name)))
    (values (first entry) (second entry) (third entry))))

(defun opcode-name (number)
  "Return the name of the opcode NUMBER, or NIL."
  (and (< number (length *opcode-table*)) (first (svref *opcode-table* number))))

(defconstant +short-store-base+ #.(layout:opcode 'layout::sta-0)
  "The opcode of the first of the sixteen one-byte register stores.")

(defun opcode-operands (name)
  "Return the operand kinds of the opcode NAME."
  (cddddr (%opcode name)))

(defglobal *wide-forms*
  (let ((forms '()))
    (dotimes (number (length *opcode-table*) (nreverse forms))
      (let* ((name (first (svref *opcode-table* number)))
             (wide (find-symbol (concatenate 'string (symbol-name name) "-W") '#:keyword)))
        (when (and wide (find wide *opcode-table* :key 'first))
          (push (cons name wide) forms)))))
  "The opcodes that have a wide form, the opcode of the same name with -W, whose
register, constant, or jump operands are wider, as (opcode . wide-form).")

(defun wide-form (name)
  "Return the wide form of the opcode NAME, or NIL if it has none."
  (cdr (assoc name *wide-forms*)))

(defglobal *widetags* '#.(mapcar '%keyword layout:*widetags*)
  "The widetags. A widetag's number is one more than its position.")

(defun widetag (name)
  "Return the number of the widetag NAME."
  (1+ (%position name *widetags* "widetag")))

(defun widetag-name (number)
  "Return the keyword naming the widetag NUMBER."
  (nth (1- number) *widetags*))

(defconstant +array-dimension-limit+
  #.(expt 2 (layout:constant-value 'layout::header-info-bits))
  "The target's exclusive upper bound on array dimensions.")

(defglobal *type-classes*
  '#.(mapcar (lambda (entry) (%keyword (first entry))) layout:*type-classes*)
  "The type classes. A type class's number is its position.")

(defun type-class (name)
  "Return the number of the type class NAME."
  (%position name *type-classes* "type class"))

(defun type-class-name (number)
  "Return the keyword naming the type class NUMBER."
  (nth number *type-classes*))

(defglobal *primitives*
  '#.(coerce (mapcar (lambda (entry) (symbol-name (first entry))) layout:*primitives*)
             'simple-vector)
  "The names of the C primitives, as strings. A primitive's number is its position.")

(defun primitive (name)
  "Return the number of the C primitive NAME."
  (%position name *primitives* "primitive"))

(defglobal *switch-failures* '#.(mapcar 'first layout:*switch-failures*)
  "Why SWITCH-STACK makes no switch. It then returns -1 minus the position of
the reason.")

(defglobal *object-slots*
  '#.(mapcar (lambda (entry)
               (cons (%keyword (first entry))
                     (mapcar (lambda (slot) (%keyword (first slot)))
                             (rest (assoc ':slots (rest entry))))))
             layout:*objects*)
  "The object types, each as a list of its name and the names of its slots.")

(defun slot-index (object slot)
  "Return the word number, counting the header as 0, of SLOT in the object type
OBJECT."
  (let* ((slots (rest (named-entry object *object-slots* "object")))
         (position (position slot slots)))
    (unless position
      (error "~S has no slot ~S" object slot))
    (1+ position)))

(defglobal *cl-type-classes*
  '(t fixnum cons list null symbol function character single-float double-float integer
    simple-vector simple-string number)
  "The type classes that are also type specifiers of COMMON-LISP.")

(defun type-specifier-class (type)
  "Return the type class, as a keyword, that the type specifier TYPE names, or NIL."
  (cond ((symbolp type)
         (and (symbol-package type)
              (string= (package-name (symbol-package type)) "COMMON-LISP")
              (find (symbol-name type) *cl-type-classes* :key 'symbol-name :test 'string=)
              (%keyword type)))
        ((and (consp type) (eq (first type) 'unsigned-byte)
              (consp (rest type)) (null (cddr type)))
         (case (second type)
           ((8) ':u8)
           ((16) ':u16)
           ((32) ':u32)
           ((64) ':u64)))
        ((equal type '(signed-byte 64)) ':s64)))

(defglobal *subclasses*
  '((:u8 :u16 :u32 :fixnum :s64 :u64 :integer :number)
    (:u16 :u32 :fixnum :s64 :u64 :integer :number)
    (:u32 :fixnum :s64 :u64 :integer :number) (:fixnum :s64 :integer :number)
    (:s64 :integer :number) (:u64 :integer :number) (:integer :number) (:single-float :number)
    (:double-float :number) (:cons :list) (:null :list :symbol))
  "Type classes and the other type classes that include them, besides T.")

(defun subclass-p (class superclass)
  "True if every object of the type class CLASS is of the type class SUPERCLASS."
  (or (eq class superclass)
      (eq superclass ':t)
      (and (member superclass (rest (assoc class *subclasses*))) t)))

#+miser-xc-host
(defstruct (%unbound-marker (:constructor %make-unbound-marker))
  "The host object that stands for the target's unbound marker.")

#+miser-xc-host
(defvar *unbound-marker* (%make-unbound-marker)
  "The only %UNBOUND-MARKER.")

(defun unbound-marker ()
  "Return the unbound marker, the value of a symbol without one. The
cross-compiler uses a host object that stands for it."
  #+miser-xc-host *unbound-marker*
  #-miser-xc-host (prim:%unbound-marker))

(defun unbound-marker-p (object)
  "True if OBJECT is the unbound marker."
  #+miser-xc-host (%unbound-marker-p object)
  #-miser-xc-host (prim:%unboundp object))

(declaim (inline octet-count set-octet))

(defun octet-count (octets)
  "Return the length of OCTETS, a simple vector of octets; in Miser, without a
call."
  #-miser (length octets)
  #+miser (prim:%byte-length octets))

(defun set-octet (octets index octet)
  "Store OCTET at INDEX in OCTETS, a simple vector of octets; in Miser, without a
call."
  #-miser (setf (aref octets index) octet)
  #+miser (prim:%byte-set octets index octet))
