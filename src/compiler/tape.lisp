(defpackage #:miser-internal/compiler/tape
  (:use #:cl)
  (:local-nicknames (#:target #:miser-internal/compiler/target)
                    (#:assemble #:miser-internal/compiler/assemble)
                    (#:ir #:miser-internal/compiler/ir)
                    (#:defstruct #:miser-internal/kernel/defstruct)
                    (#:prim #:miser-internal/kernel/primitives))
  (:import-from #:miser-internal/compiler/load
                #:*tape-magic* #:+tape-version+ #:+tape-abi-fingerprint+ #:*tape-miser-version*
                #:tape-opcode #:+debug-info-version+)
  (:export
   #:write-tape
   #:compiler-object
   #:saved-structure #:saved-structure-name #:saved-structure-size #:saved-structure-slots
   #:*load-form-compiler*
   #:encode-debug-info
   #:encode-cold-string
   #:single-float-bits
   #:double-float-bits
   #+miser-xc-host #:fnv-1a
   #:utf-8-encode)
  (:documentation
   "Writing tape files and debug info records, which MISER-INTERNAL/COMPILER/LOAD reads.

A tape is a program for a stack machine with an object table. Each top-level
operation is either a thunk, a template with no arguments to call, or a call
of a global function with constant arguments. The objects they need are
built just before them: numbers, characters, strings, symbols, which are
resolved by package and name when the operation that builds them runs,
uninterned symbols, conses, simple vectors, other arrays, which are written
as simple arrays of their active elements, pathnames, which are written by
their components, hash tables, templates, value
cells, function cells, cold strings, the unbound marker, and objects that
MAKE-LOAD-FORM describes. A structure saved by its slots is allocated and
filled directly; other load forms run as thunks. A hash table is made empty,
with its test, size, weakness, synchronization, rehash size, and rehash
threshold, and saved, and then its entries are stored, once
the objects they refer to are built. An object referred to more
than once is saved in the table and referred to by number afterwards, so
sharing, circularity, and the identity
of uninterned symbols survive. An object that refers to another still being
built gets a placeholder that a :patch operation fills in later.

Creation and initialization forms run before the operation that first needs
their objects. Unlike :save, :store takes the object off the stack, so a
creation need not be nested in the operation that consumes its result.

Integers and lengths are LEB128 varints; strings are UTF-8. A tape starts with
a header: *TAPE-MAGIC*, the format's version, the fingerprint of the VM and
target language features, and Miser's version. A template
carries its debug info record, which loading keeps.

COMPILER-OBJECT makes what a tape describes as the compiler represents it,
for genesis and tests, which read tapes with it.

Debug info records and cold string records start with their length, so that
they can be read from the image's cold section, where genesis puts them."))

(in-package #:miser-internal/compiler/tape)

;;;; Floats and strings

#+miser-xc-host
(defun %float-bits (float precision exponent-bits)
  "Return the IEEE bits of FLOAT, a finite float of a format with PRECISION
significand bits, in the host Lisp, which has no portable way to get them."
  (let ((bias (1- (ash 1 (1- exponent-bits))))
        (sign-bit (ash 1 (+ precision exponent-bits -1))))
    (cond ((zerop float) (cond ((minusp (float-sign float)) sign-bit)
                               (t 0)))
          (t (multiple-value-bind (significand exponent sign) (integer-decode-float float)
               (let ((shift (- precision (integer-length significand))))
                 (setf significand (ash significand shift)
                       exponent (- exponent shift)))
               (let ((biased (+ exponent precision -1 bias)))
                 (when (>= biased (1- (ash 1 exponent-bits)))
                   (error "Cannot encode ~S." float))
                 (when (<= biased 0)
                   (setf significand (ash significand (1- biased))
                         biased 0))
                 (logior (cond ((minusp sign) sign-bit)
                               (t 0))
                         (ash biased (1- precision))
                         (ldb (byte (1- precision) 0) significand))))))))

(defun single-float-bits (float)
  "Return the 32 IEEE bits of the single-float FLOAT. Miser gives the exact
bits of any float, including infinities and NaNs; the cross-compiler's host
encodes finite floats."
  #+miser-xc-host (%float-bits float 24 8)
  #-miser-xc-host (prim:%primitive 'single-bits float))

(defun double-float-bits (float)
  "Return the 64 IEEE bits of the double-float FLOAT. Miser gives the exact
bits of any float, including infinities and NaNs; the cross-compiler's host
encodes finite floats."
  #+miser-xc-host (%float-bits float 53 11)
  #-miser-xc-host (prim:%primitive 'double-bits float))

#+miser-xc-host
(defun %utf-8-length (code)
  "Return the number of bytes of the UTF-8 encoding of the code point CODE."
  (cond ((< code #x80) 1)
        ((< code #x800) 2)
        ((< code #x10000) 3)
        (t 4)))

(defun utf-8-encode (string)
  "Return the UTF-8 bytes of STRING, with surrogates encoded as other code points."
  #-miser-xc-host
  (miser-internal/kernel/strings:string-octets (%simple-string string) 0 (length string))
  #+miser-xc-host
  (let ((count 0))
    (dotimes (index (length string))
      (incf count (%utf-8-length (char-code (char string index)))))
    (let ((bytes (make-array count :element-type '(unsigned-byte 8)))
          (position 0))
      (flet ((put (byte)
               (setf (aref bytes position) byte)
               (incf position)))
        (dotimes (index (length string) bytes)
          (let ((code (char-code (char string index))))
            (case (%utf-8-length code)
              ((1) (put code))
              ((2) (put (logior #xC0 (ash code -6)))
                   (put (logior #x80 (ldb (byte 6 0) code))))
              ((3) (put (logior #xE0 (ash code -12)))
                   (put (logior #x80 (ldb (byte 6 6) code)))
                   (put (logior #x80 (ldb (byte 6 0) code))))
              (otherwise (put (logior #xF0 (ash code -18)))
                         (put (logior #x80 (ldb (byte 6 12) code)))
                         (put (logior #x80 (ldb (byte 6 6) code)))
                         (put (logior #x80 (ldb (byte 6 0) code)))))))))))

#-miser-xc-host
(defun %simple-string (string)
  (cond ((simple-string-p string) string)
        (t (subseq string 0))))

#+miser-xc-host
(defun fnv-1a (string)
  "The 32-bit hash of a symbol name, shared by genesis and compiled switches."
  (let ((hash 2166136261))
    (loop :for byte :across (utf-8-encode string)
          :do (setf hash (ldb (byte 32 0) (* (logxor hash byte) 16777619))))
    hash))

;;;; Writing

(defvar *output* nil
  "The octets being written: a simple vector of octets, of which the first
*OUTPUT-LENGTH* have been written.")

(defvar *output-length* 0
  "The number of octets written to *OUTPUT*.")

(defvar *marks* nil
  "The MARK of each object with identity that the tape refers to, and of each
object it saves.")

(defstruct (mark (:constructor %make-mark ()) (:copier nil) (:predicate nil))
  "References to an object, its index once saved, whether its parts are being
written, and the node that completes it, if any."
  (count 0)
  (index nil)
  (writing-p nil)
  (node nil))

(defun %mark (object)
  "Return the mark of OBJECT, making it if needed."
  (or (gethash object *marks*)
      (setf (gethash object *marks*) (%make-mark))))

(defun %find-mark (object)
  "Return the mark of OBJECT, or NIL."
  (values (gethash object *marks*)))

(defvar *next-index* 0
  "The index the next saved object gets.")

(defvar *patches* nil
  "Pending patches, as lists of (container position), latest first, by the
object each waits for.")

(defvar *load-form-compiler* nil
  "A function that compiles a form, in the null lexical environment, into a
template with no parameters that evaluates it. Writing an object that
MAKE-LOAD-FORM describes compiles its creation and initialization forms with it.")

(defvar *nodes* '()
  "Load forms in reverse order of first reference.")

(defstruct (node (:constructor %node (object creation initialization))
                 (:copier nil) (:predicate nil))
  "The two operations that build OBJECT and the objects each references.
A node without an OBJECT stands for a shared literal. GROUP is the cycle
to write at first use. Within it TIME is the position of the creation,
then the earliest position for initialization."
  (object nil :read-only t)
  (creation nil :read-only t)
  (initialization nil :read-only t)
  (create-deps '()) (init-deps '())
  group index (time 0))

(defstruct (saved-structure (:constructor %saved-structure (name size slots)) (:copier nil))
  "A named structure and its saved slots, as (index . value) pairs."
  (name nil :read-only t)
  (size nil :read-only t)
  slots)

(defun %reserve (count)
  "Make room in *OUTPUT* for COUNT more octets."
  (let ((size (length *output*)))
    (when (> (+ *output-length* count) size)
      (let ((new (make-array (max (* 2 size) (+ *output-length* count))
                             :element-type '(unsigned-byte 8))))
        (replace new *output* :end2 *output-length*)
        (setq *output* new)))))

(defun %byte (byte)
  (let ((length *output-length*))
    (when (= length (target:octet-count *output*))
      (%reserve 1))
    (target:set-octet *output* length byte)
    (setq *output-length* (+ length 1))))

(defun %call-with-output (function size)
  "Call FUNCTION with *OUTPUT* bound to a buffer of SIZE octets that grows as
needed, and return the octets it writes."
  (let ((*output* (make-array size :element-type '(unsigned-byte 8)))
        (*output-length* 0))
    (funcall function)
    (subseq *output* 0 *output-length*)))

(defun %uint (integer)
  (loop
    (let ((low (logand integer 127)))
      (setf integer (ash integer -7))
      (cond ((zerop integer) (%byte low) (return))
            (t (%byte (logior #x80 low)))))))

(defun %sint (integer)
  "Write INTEGER as a signed varint: seven bits a byte, low bits first, until the
rest is the sign of the last byte's bit 6."
  (loop
    (let ((low (logand integer 127)))
      (setf integer (ash integer -7))
      (cond ((or (and (zerop integer) (< low 64))
                 (and (= integer -1) (>= low 64)))
             (%byte low)
             (return))
            (t (%byte (logior #x80 low)))))))

(eval-when (:compile-toplevel :execute)
  (defmacro %op (name)
    "Emit the code for the quoted operation NAME, looked up at compile time."
    (unless (and (consp name) (eq (first name) 'quote))
      (error "Expected a quoted tape operation: ~S" name))
    `(%byte ,(tape-opcode (second name)))))

(defun %octets (octets)
  (let ((count (length octets)))
    (%uint count)
    (%reserve count)
    (replace *output* octets :start1 *output-length*)
    (setq *output-length* (+ *output-length* count))))

(defun %text (string)
  "Write STRING as a varint byte length and its UTF-8 bytes."
  (%octets (utf-8-encode string)))

(defun %instance-p (object)
  "True if OBJECT is a structure, a standard object, or a condition."
  (or (typep object 'structure-object)
      (typep object 'condition)
      #+miser-xc-host (typep object 'standard-object)
      #-miser-xc-host (= (prim:%type-code object) #.(target:widetag ':standard-instance))))

(defun %load-form-object-p (object)
  "True if writing OBJECT consults MAKE-LOAD-FORM: a structure, standard
object, or condition that the tape format does not otherwise represent."
  (and (not (assemble:template-p object))
       (not (ir:cell-p object))
       (not (ir:function-cell-p object))
       (not (ir:cold-string-p object))
       (not (target:unbound-marker-p object))
       (not (pathnamep object))
       (not (hash-table-p object))
       (%instance-p object)))

#-miser-xc-host
(defun %structure-load-form (object creation initialization)
  "Recognize the two ordinary forms returned by MAKE-LOAD-FORM-SAVING-SLOTS.
Use the values in those forms, not a second snapshot of OBJECT."
  (when (and (consp creation) (eq (car creation) 'miser-internal/kernel/objects:allocate-structure)
             (consp initialization) (eq (car initialization) 'setf))
    (let* ((layout (defstruct:layout-of object))
           (name (and layout (defstruct:layout-name layout))))
      (when (and layout (equal creation `(miser-internal/kernel/objects:allocate-structure ',name)))
        (let ((size (defstruct:layout-length layout)))
          (%saved-structure
           name size
           (loop :with previous := -1
                 :for (place value) :on (cdr initialization) :by #'cddr
                 :for index := (and (consp place) (third place))
                 :unless (and (typep index 'fixnum) (< previous index size)
                              (equal place `(defstruct:structure-ref ',object ,index))
                              (consp value) (eq (car value) 'quote)
                              (consp (cdr value)) (null (cddr value)))
                   :do (return-from %structure-load-form nil)
                 :do (setq previous index)
                 :collect (cons index (second value)))))))))

(defun %load-form (object)
  "Return the creation and initialization to write for OBJECT. Compile only
forms we cannot write directly."
  (multiple-value-bind (creation initialization) (make-load-form object)
    #-miser-xc-host
    (let ((structure (%structure-load-form object creation initialization)))
      (when structure
        (return-from %load-form
          (values structure (and (saved-structure-slots structure) structure)))))
    (unless *load-form-compiler*
      (error "Cannot write ~S to a tape without compiling its load forms." object))
    (values (funcall *load-form-compiler* creation)
            (and initialization (funcall *load-form-compiler* initialization)))))

(defun %identity-p (object)
  "True if OBJECT is one whose identity a tape preserves."
  (cond ((symbolp object) (null (symbol-package object)))
        ((or (numberp object) (characterp object)) nil)
        (t (or (consp object) (arrayp object) (pathnamep object) (hash-table-p object)
               (assemble:template-p object) (ir:cell-p object) (ir:function-cell-p object)
               (%load-form-object-p object)))))

(defun %array-dimensions (array)
  "Return the dimensions of the simple array that a tape makes of ARRAY."
  (cond ((vectorp array) (list (length array)))
        (t (array-dimensions array))))

(defun %array-elements (array)
  "Return the active elements of ARRAY in row-major order."
  (let ((elements '()))
    (dotimes (index (cond ((vectorp array) (length array))
                          (t (array-total-size array)))
                    (nreverse elements))
      (push (row-major-aref array index) elements))))

(defun %pathname-components (pathname)
  "Return the host, device, directory, name, type, and version of PATHNAME, which
make it again, unlike its namestring, whose name can read back as a name and
a type. In the cross-compiler, only a physical pathname is supported, and its
host is Miser's for physical pathnames, :UNSPECIFIC."
  (list #+miser-xc-host (cond ((typep pathname 'logical-pathname)
                               (error "Cannot dump the logical pathname ~S to a tape." pathname))
                              (t ':unspecific))
        #-miser-xc-host (pathname-host pathname)
        (pathname-device pathname) (pathname-directory pathname) (pathname-name pathname)
        (pathname-type pathname) (pathname-version pathname)))

(defun %hash-table-entries (table)
  "Return the keys and values of TABLE, each key followed by its value. Miser
gives them in the order MAPHASH does, which is the order the entries were
made. The cross-compiler gives them in the order of %KEY<, which does not
depend on the host, as the order of its MAPHASH does."
  (let ((entries '()))
    (maphash (lambda (key value)
               (push (cons key value) entries))
             table)
    #+miser-xc-host (setq entries (%sort-entries entries table))
    #-miser-xc-host (setq entries (nreverse entries))
    (let ((result '()))
      (dolist (entry entries (nreverse result))
        (push (car entry) result)
        (push (cdr entry) result)))))

#+miser-xc-host
(defun %key-rank (key)
  "Return the rank of the hash table key KEY among the kinds of keys that %KEY<
orders, or NIL if it does not order KEY."
  (cond ((rationalp key) 0)
        ((floatp key) 1)
        ((characterp key) 2)
        ((stringp key) 3)
        ((symbolp key) 4)
        (t nil)))

#+miser-xc-host
(defun %codes< (a b)
  "True if the string A comes before B in the order of their code points."
  (let ((mismatch (mismatch a b)))
    (and mismatch
         (or (= mismatch (length a))
             (and (< mismatch (length b))
                  (< (char-code (char a mismatch)) (char-code (char b mismatch))))))))

#+miser-xc-host
(defun %symbol-key (symbol)
  "Return the name of the package of SYMBOL that a tape writes, or an empty
string if it has none, and its name."
  (let ((package (symbol-package symbol)))
    (values (cond (package (package-name (%target-package package)))
                  (t ""))
            (symbol-name symbol))))

#+miser-xc-host
(defun %key< (a b)
  "True if the hash table key A comes before B: rationals by value, then
single-floats before double-floats, by value and sign, characters and strings
by their code points, and symbols by package name, uninterned ones first, and
name."
  (let ((rank-a (%key-rank a))
        (rank-b (%key-rank b)))
    (cond ((/= rank-a rank-b) (< rank-a rank-b))
          ((= rank-a 0) (< a b))
          ((= rank-a 1)
           (let ((double-a (typep a 'double-float))
                 (double-b (typep b 'double-float)))
             (cond ((not (eq double-a double-b)) double-b)
                   ((/= a b) (< a b))
                   (t (and (minusp (float-sign a)) (plusp (float-sign b)))))))
          ((= rank-a 2) (< (char-code a) (char-code b)))
          ((= rank-a 3) (%codes< a b))
          (t (multiple-value-bind (package-a name-a) (%symbol-key a)
               (multiple-value-bind (package-b name-b) (%symbol-key b)
                 (cond ((string/= package-a package-b) (%codes< package-a package-b))
                       (t (%codes< name-a name-b)))))))))

#+miser-xc-host
(defun %host-weak-p (table)
  "True if TABLE, a hash table of the host, is weak."
  #+sbcl (sb-ext:hash-table-weakness table)
  #+ccl (ccl:hash-table-weak-p table)
  #+miser (miser-ext:hash-table-weakness table))

#+miser-xc-host
(defun %sort-entries (entries table)
  "Return ENTRIES, the (key . value) entries of TABLE, sorted by %KEY< of their
keys. Signal an error if two keys are not ordered, or if TABLE is weak, which
a tape does not record from the host."
  (when (%host-weak-p table)
    (error "Cannot write the weak hash table ~S to a tape." table))
  (cond ((null (rest entries)) entries)
        (t (dolist (entry entries)
             (unless (%key-rank (car entry))
               (error "Cannot write the hash table ~S, whose key ~S has no order that does not ~
                       depend on the host, to a tape."
                      table (car entry))))
           (let ((sorted (sort entries '%key< :key 'car)))
             (do ((tail sorted (rest tail)))
                 ((null (rest tail)) sorted)
               (unless (%key< (car (first tail)) (car (second tail)))
                 (error "Cannot write the hash table ~S, whose keys ~S and ~S have no order, to ~
                         a tape."
                        table (car (first tail)) (car (second tail)))))))))

(defun %creation-arguments (form)
  (cond ((saved-structure-p form) (list (saved-structure-name form)))
        (form (list form))))

(defun %initialization-arguments (form)
  (cond ((saved-structure-p form) (mapcar 'cdr (saved-structure-slots form)))
        ((assemble:template-p form) (list form))
        (t form)))

(defun %record-forms (object creation initialization)
  "Record OBJECT's load forms before following their possibly circular references."
  (let ((node (%node object creation initialization)))
    (setf (mark-node (%mark object)) node)
    (push node *nodes*)
    (nconc (%creation-arguments creation) (%initialization-arguments initialization))))

(defun %children (object)
  (cond ((stringp object) '())
        ((arrayp object) (%array-elements object))
        ((pathnamep object) (%pathname-components object))
        ((hash-table-p object) (%record-forms object nil (%hash-table-entries object)))
        ((assemble:template-p object)
         (cons (assemble:template-name object) (map 'list 'identity (assemble:template-constants object))))
        ((ir:cell-p object) (list (ir:cell-value object)))
        ((ir:function-cell-p object) (list (ir:function-cell-name object)))
        ((%load-form-object-p object)
         (multiple-value-bind (creation initialization) (%load-form object)
           (%record-forms object creation initialization)))
        (t '())))

(defun %scan (object)
  "Count references and collect load forms, walking list spines in a loop."
  (loop
    (unless (%identity-p object)
      (return))
    (unless (= 1 (incf (mark-count (%mark object))))
      (return))
    (cond ((consp object)
           (%scan (car object))
           (setf object (cdr object)))
          (t (mapc '%scan (%children object))
             (return)))))

(defun %writing-p (object)
  (let ((mark (%find-mark object)))
    (and mark (mark-writing-p mark))))

(defun %saved-p (cons)
  "A shared cons or one that needs patching cannot be part of a :list."
  (let ((mark (%find-mark cons)))
    (or (and mark (> (mark-count mark) 1))
        (%writing-p (car cons))
        (%writing-p (cdr cons)))))

(defun %save (mark)
  (setf (mark-index mark) *next-index*)
  (incf *next-index*))

(defun %finish (object)
  "Save OBJECT, just built, if needed, and patch references to it."
  (let ((mark (%mark object)))
    (setf (mark-writing-p mark) nil)
    (when (or (> (mark-count mark) 1) (symbolp object) (packagep object))
      (%op ':save)
      (%save mark))
    (let ((ready (gethash object *patches*)))
      (when ready
        (remhash object *patches*)
        (dolist (patch ready)
          (%op ':patch)
          (%uint (mark-index (%mark (first patch))))
          (%uint (second patch))
          (%uint (mark-index mark)))))))

(defun %write-child (container position child)
  (cond ((%writing-p child)
         ;; The patch itself refers to CONTAINER. Only the actual write
         ;; order, not the reference count pass, tells us which end to save.
         (incf (mark-count (%mark container)))
         (push (list container position) (gethash child *patches*))
         (%op ':nil))
        (t (%write child))))

(defun %hash-table-attributes (table)
  "Return the size, weakness, synchronization, rehash size, and rehash threshold
that a tape gives a hash table made like TABLE, NIL for each that it leaves
as MAKE-HASH-TABLE makes it. The cross-compiler leaves all but the size, which
is the number of entries, since the host's are its own."
  #+miser-xc-host (list (hash-table-count table) nil nil nil nil)
  #-miser-xc-host (list (hash-table-size table) (miser-ext:hash-table-weakness table)
                        (miser-ext:hash-table-synchronized-p table) (hash-table-rehash-size table)
                        (hash-table-rehash-threshold table)))

(defun %write-hash-table (table)
  "Make an empty hash table with the test and attributes of TABLE."
  (let ((test (hash-table-test table)))
    (unless (member test '(eq eql equal equalp))
      (error "Cannot dump ~S, whose test is ~S, to a tape." table test))
    (%write test)
    (dolist (attribute (%hash-table-attributes table))
      (%write attribute))
    (%op ':hash-table)))

;;;; Ordering load forms
;;;
;;; An edge to another object normally means finish it first. Only a
;;; cycle can prevent that. Find those groups once, using both forms'
;;; references. Inside a group, ordering by the creation references and
;;; then by the initialization references takes two more linear walks.
;;; No graph is built for a tape of ordinary literals.

(defun %dependencies (objects)
  "The nodes that complete the objects in OBJECTS. Look through templates
and literal containers, sharing the result for a shared or circular literal."
  (let ((result '()))
    (labels ((visit (object)
               (loop
                 (let ((mark (%find-mark object)))
                   (unless mark
                     (return))
                   (cond ((mark-node mark)
                          (push (mark-node mark) result)
                          (return))
                         ((or (symbolp object) (stringp object)) (return))
                         ((> (mark-count mark) 1)
                          (let ((node (%node nil nil nil)))
                            (setf (mark-node mark) node)
                            (let* ((parts (if (consp object)
                                              (list (car object) (cdr object))
                                              (%children object)))
                                   (deps (%dependencies parts)))
                              (setf (node-create-deps node) deps
                                    (node-init-deps node) deps))
                            (push node result))
                          (return))
                         ((consp object)
                          (visit (car object))
                          (setf object (cdr object)))
                         (t (mapc #'visit (%children object))
                            (return)))))))
      (mapc #'visit objects))
    (nreverse result)))

(defun %map-components (function nodes phase)
  "Call FUNCTION on the strongly connected components of NODES, dependencies
first, in discovery order within each component. Tarjan's stack holds the
nodes with numeric indices; :DONE marks the ones already off it."
  (let ((stack '())
        (index 0))
    (labels ((reach (node)
               (let ((number (node-index node)))
                 (cond ((eq number ':done) most-positive-fixnum)
                       (number)
                       (t (visit node)))))
             (visit (node)
               (let* ((number (incf index))
                      (low number))
                 (setf (node-index node) number)
                 (push node stack)
                 (unless (eq phase ':init)
                   (dolist (child (node-create-deps node))
                     (setf low (min low (reach child)))))
                 (unless (eq phase ':create)
                   (dolist (child (node-init-deps node))
                     (setf low (min low (reach child)))))
                 (when (= low number)
                   (let ((group '()))
                     (loop :for member := (pop stack)
                           :do (setf (node-index member) ':done)
                               (push member group)
                           :until (eq member node))
                     (funcall function group)))
                 low)))
      ;; In a pass over one group, edges outside it still lead to :DONE.
      (dolist (node nodes)
        (setf (node-index node) nil))
      (mapc #'reach nodes))))

(defun %write-creation (node detached-p)
  (let ((object (node-object node))
        (form (node-creation node)))
    (cond ((saved-structure-p form)
           (%write (saved-structure-name form))
           (%op ':structure)
           (%uint (saved-structure-size form)))
          ((hash-table-p object) (%write-hash-table object))
          (t (%write form)
             (%op ':create)))
    (if detached-p (%op ':store) (%op ':save))
    (%save (%mark object))))

(defun %write-initialization (node)
  (let* ((object (node-object node))
         (index (mark-index (%mark object)))
         (form (node-initialization node)))
    (cond ((saved-structure-p form)
           (let ((slots (saved-structure-slots form)))
             (dolist (slot slots) (%write (cdr slot)))
             (%op ':slots)
             (%uint index)
             (%uint (length slots))
             (dolist (slot slots) (%uint (car slot)))))
          ((hash-table-p object)
           (mapc '%write form)
           (%op ':entries)
           (%uint index)
           (%uint (floor (length form) 2)))
          (t (%write form)
             (%op ':init)))))

(defun %equalp-table-p (node)
  (let ((object (node-object node)))
    (and (hash-table-p object) (eq (hash-table-test object) 'equalp))))

(defun %ready-time (nodes &optional (time 0))
  (dolist (node nodes time)
    (setf time (max time (node-time node)))))

(defun %map-key-data (function keys)
  "Visit the parts of KEYS that EQUALP inspects, descending when FUNCTION
returns true. Walk the data, not the tape operands: a load form can rebuild
a container without ever mentioning the original as a literal."
  (labels ((visit (object)
             (loop
               (unless (or (consp object) (and (arrayp object) (not (stringp object)))
                           (hash-table-p object) (typep object 'structure-object))
                 (return))
               (let* ((mark (%find-mark object))
                      (node (and mark (mark-node mark))))
                 (unless (funcall function object node)
                   (return))
                 (cond ((consp object)
                        (visit (car object))
                        (setf object (cdr object)))
                       (t (parts object node)
                          (return))))))
           (parts (object node)
             (cond ((arrayp object)
                    (let ((size (if (vectorp object) (length object) (array-total-size object))))
                      (dotimes (i size)
                        (visit (row-major-aref object i)))))
                   ((hash-table-p object)
                    ;; A table compares its keys with its own test, but
                    ;; its values with EQUALP regardless of that test.
                    (let ((entries (if node (node-initialization node) (%hash-table-entries object)))
                          (keys-p (eq (hash-table-test object) 'equalp)))
                      (loop :for (key value) :on entries :by #'cddr
                            :do (when keys-p (visit key))
                                (visit value))))
                   ((and node (saved-structure-p (node-creation node)))
                    (dolist (slot (saved-structure-slots (node-creation node)))
                      (visit (cdr slot))))
                   #-miser-xc-host
                   (t (dotimes (i (defstruct:layout-length (defstruct:layout-of object)))
                        (visit (defstruct:structure-ref object i)))))))
    (mapc #'visit keys)))

(defun %key-dependencies (group)
  "Insertion needs identities for all operands, but stable contents only
where EQUALP looks. Share a dependency node at each repeated part of a key
so even overlapping keys take linear space and time."
  (let ((seen (make-hash-table :test 'eq))
        (shared '())
        (tables '()))
    (labels ((note (object node)
               (declare (ignore node))
               (let ((entry (gethash object seen)))
                 (cond ((null entry) (setf (gethash object seen) t))
                       ((eq entry t)
                        (setf (gethash object seen) (%node nil nil nil))
                        (push object shared)
                        nil))))
             (dependencies (keys &optional expand-root-p)
               ;; Expand a shared part only at the root of its own definition.
               ;; A second encounter, even in that definition, names its node.
               (let ((deps '()))
                 (%map-key-data
                  (lambda (object node)
                    (let ((entry (gethash object seen)))
                      (cond ((and (not expand-root-p) (not (eq entry t)))
                             (push entry deps)
                             nil)
                            (t (setf expand-root-p nil)
                               (when (and node (node-object node) (eq (node-group node) group))
                                 (push node deps))
                               t))))
                  keys)
                 deps)))
      (dolist (node group)
        (when (%equalp-table-p node)
          (let ((keys (loop :for (key) :on (node-initialization node) :by #'cddr :collect key)))
            (%map-key-data #'note keys)
            (push (list node keys (%ready-time (node-init-deps node) (node-time node))) tables))))
      (dolist (object shared)
        (setf (node-init-deps (gethash object seen)) (dependencies (list object) t)))
      (dolist (table tables)
        (destructuring-bind (node keys time) table
          (setf (node-time node) time
                (node-init-deps node) (dependencies keys)))))))

(defun %order-creations (group order)
  "Number the creations in GROUP in dependency order. A cycle of ordinary
containers can be patched, but a cycle of creation forms is an error."
  (let ((next 0))
    (flet ((create (members)
             (let ((time 0))
               (dolist (node members)
                 (cond ((node-object node)
                        (when (or (rest members) (member node (node-create-deps node)))
                          (error "Circular dependency among MAKE-LOAD-FORM creation forms."))
                        (setf time next
                              (svref order next) (list node))
                        (incf next))
                       (t (setf time (%ready-time (node-create-deps node) time)))))
               (dolist (node members)
                 (setf (node-time node) time)))))
      (%map-components #'create group ':create))
    next))

(defun %place-initialization (node order)
  (let ((batch (svref order (node-time node))))
    ;; A creation can release several other initializations. Its own,
    ;; if independent, must still be first. Each batch is built in reverse.
    (cond ((and (assemble:template-p (node-initialization node))
                (eq node (first batch))
                (every (lambda (child)
                         (or (eq node child)
                             (not (eq (node-group node) (node-group child)))
                             (< (node-time child) (node-time node))))
                       (node-init-deps node)))
           (nconc batch (list node)))
          (t (push node (cdr batch))))))

(defun %order-initializations (group order)
  "Place each initialization after the last creation it needs. In a cycle,
store literal data before user code reads it, and initialize structural
keys before inserting them."
  (labels ((place (node)
             (when (eq (node-index node) ':pending)
               (setf (node-index node) ':done)
               ;; Even in a cycle, key contents must precede insertion.
               (when (or (null (node-object node)) (%equalp-table-p node))
                 (mapc #'place (node-init-deps node)))
               (when (node-initialization node)
                 (setf (node-time node) (%ready-time (node-init-deps node) (node-time node)))
                 (%place-initialization node order))))
           (schedule (members)
             (let ((stores '()) (tables '()) (forms '())
                   (time (%ready-time members)))
               (dolist (node members)
                 (setf time (%ready-time (node-init-deps node) time)
                       (node-index node) ':pending)
                 (cond ((assemble:template-p (node-initialization node)) (push node forms))
                       ((%equalp-table-p node) (push node tables))
                       (t (push node stores))))
               ;; A reference through a literal must account for every
               ;; store in the cycle, regardless of the discovery order.
               ;; Mutually referring user forms alone can start earlier.
               (when (or stores tables)
                 (dolist (node members)
                   (setf (node-time node) time)))
               (dolist (node stores)
                 (when (node-object node) (place node)))
               (mapc #'place tables)
               (mapc #'place forms)
               (dolist (node members)
                 (setf (node-index node) ':done
                       (node-time node) time)))))
    (%map-components #'schedule group ':init)))

(defun %write-cycle (group)
  "Each entry in ORDER is a creation followed by its initializations."
  (let* ((order (make-array (length group)))
         (count (%order-creations group order)))
    (when (some '%equalp-table-p group)
      (%key-dependencies group))
    (%order-initializations group order)
    ;; Consume the whole plan before writing a single operand. A back
    ;; reference will use the created object, not run its forms again.
    (dolist (node group)
      (setf (node-group node) nil
            (node-time node) 0))
    (dotimes (i count)
      (let ((batch (svref order i)))
        (%write-creation (car batch) t)
        (mapc '%write-initialization (nreverse (cdr batch)))))))

(defun %plan (nodes)
  "Group mutually dependent objects. Each group runs at its first reference
and finishes before any form outside it can see its objects."
  (dolist (node nodes)
    (setf (node-create-deps node) (%dependencies (%creation-arguments (node-creation node)))
          (node-init-deps node) (%dependencies
                                 (%initialization-arguments (node-initialization node)))))
  (%map-components (lambda (group)
                     (dolist (node group)
                       (setf (node-group node) group)))
                   nodes ':both))

;;;; Literal operands

(defun %write-string-object (string)
  (%op ':string)
  (%text string)
  (%finish string))

(defun %write-array (array)
  "Write the operations that make a simple array like ARRAY, which is not a string
or a simple vector."
  (let ((elements (%array-elements array))
        (position 0))
    (setf (mark-writing-p (%mark array)) t)
    (%write (array-element-type array))
    (%write (%array-dimensions array))
    (dolist (element elements)
      (%write-child array position element)
      (incf position))
    (%op ':array)
    (%uint (length elements))
    (%finish array)))

(defun %write-pathname (pathname)
  (dolist (component (%pathname-components pathname))
    (%write component))
  (%op ':pathname)
  (%finish pathname))

(defun %write-package (package)
  (%op ':package)
  (%text (package-name package))
  (%finish package))

(defun %target-package (package)
  "Return the package that stands for the target package of PACKAGE: PACKAGE
itself in Miser. In the cross-compiler, MISER-XC stands for COMMON-LISP and
also for the host's COMMON-LISP, whose symbols it exports, so that a tape
names COMMON-LISP once."
  #+miser-xc-host (find-package (package-name package))
  #-miser-xc-host package)

(defun %write-symbol (symbol)
  (cond ((null (symbol-package symbol))
         (%op ':uninterned)
         (%text (symbol-name symbol)))
        (t (%write (%target-package (symbol-package symbol)))
           (%op ':symbol)
           (%text (symbol-name symbol))))
  (%finish symbol))

(defun %write-list (list)
  "Write the unsaved conses that start LIST as one list operation."
  (let ((elements '())
        (cons list))
    (loop
      (push (car cons) elements)
      (let ((next (cdr cons)))
        (cond ((and (consp next) (not (%saved-p next))) (setf cons next))
              (t (return)))))
    (dolist (element (reverse elements))
      (%write element))
    (cond ((null (cdr cons))
           (%op ':list)
           (%uint (length elements)))
          (t (%write (cdr cons))
             (%op ':list*)
             (%uint (length elements))))))

(defun %write-number (number)
  (cond ((integerp number) (%op ':integer) (%sint number))
        ((rationalp number)
         (%write (numerator number))
         (%write (denominator number))
         (%op ':ratio))
        ((typep number 'single-float) (%op ':single-float) (%uint (single-float-bits number)))
        ((typep number 'double-float) (%op ':double-float) (%uint (double-float-bits number)))
        ((complexp number)
         (%write (realpart number))
         (%write (imagpart number))
         (%op ':complex))
        (t (error "Cannot dump the number ~S to a tape." number))))

(defun %write (object)
  "Write the operations that push OBJECT."
  (cond ((null object) (%op ':nil))
        ((eq object t) (%op ':t))
        ;; Numbers and characters are never saved, so they are never in the table.
        ((numberp object) (%write-number object))
        ((characterp object) (%op ':character) (%uint (char-code object)))
        (t (%write-other object))))

(defun %write-other (object)
  "Write the operations that push OBJECT, which is not NIL, T, a number, or a
character."
  (let* ((mark (%find-mark object))
         (node (and mark (mark-node mark))))
    (when (and node (rest (node-group node)))
      (%write-cycle (node-group node)))
    (cond ((and mark (mark-index mark)) (%op ':ref) (%uint (mark-index mark)))
          ((symbolp object) (%write-symbol object))
          ((stringp object) (%write-string-object object))
          ((target:unbound-marker-p object) (%op ':unbound-marker))
          ((packagep object) (%write-package object))
          ((and (consp object) (not (%saved-p object))) (%write-list object))
          ((consp object)
           (setf (mark-writing-p (%mark object)) t)
           (%write-child object 0 (car object))
           (%write-child object 1 (cdr object))
           (%op ':cons)
           (%finish object))
          ((simple-vector-p object)
           (setf (mark-writing-p (%mark object)) t)
           (dotimes (position (length object))
             (%write-child object position (svref object position)))
           (%op ':vector)
           (%uint (length object))
           (%finish object))
          ((arrayp object) (%write-array object))
          ((pathnamep object) (%write-pathname object))
          ((ir:cell-p object)
           (setf (mark-writing-p (%mark object)) t)
           (%write-child object 0 (ir:cell-value object))
           (%op ':cell)
           (%finish object))
          ((ir:function-cell-p object)
           (%write (ir:function-cell-name object))
           (%op ':function-cell)
           (%finish object))
          ((ir:cold-string-p object)
           (%op ':cold-string)
           (%text (ir:cold-string-text object)))
          ((assemble:template-p object) (%write-template object))
          (node
           (unless (node-group node)
             (error "Circular dependency among MAKE-LOAD-FORM creation forms for ~S."
                    (type-of object)))
           (setf (node-group node) nil)
           (%write-creation node nil)
           (when (node-initialization node)
             (%write-initialization node)))
          (t (error "Cannot dump ~S to a tape." object)))))

(defun %write-template (template)
  (let ((constants (assemble:template-constants template)))
    (setf (mark-writing-p (%mark template)) t)
    (%write-child template 0 (assemble:template-name template))
    (dotimes (index (length constants))
      (%write-child template (1+ index) (svref constants index)))
    (%op ':template)
    (%uint (assemble:template-frame-size template))
    (%uint (length constants))
    (%octets (assemble:template-bytecode template))
    (%octets (or (assemble:template-debug-info template) #()))
    (%finish template)))

(defun write-tape (path operations)
  "Write a tape to PATH that performs OPERATIONS, a list of (:thunk template) and
(:call name argument...), in order."
  (let ((*output* (make-array 4096 :element-type '(unsigned-byte 8)))
        (*output-length* 0)
        (*marks* (make-hash-table :test 'eq))
        (*nodes* '())
        (*next-index* 0)
        (*patches* (make-hash-table :test 'eq)))
    (dolist (operation operations)
      (mapc '%scan (rest operation)))
    (when *nodes*
      (%plan (nreverse *nodes*)))
    (dotimes (index (length *tape-magic*))
      (%byte (char-code (char *tape-magic* index))))
    (%uint +tape-version+)
    (%uint +tape-abi-fingerprint+)
    (%text *tape-miser-version*)
    (dolist (operation operations)
      (dolist (object (rest operation))
        (%write object))
      (case (first operation)
        ((:thunk) (%op ':thunk))
        (otherwise (%op ':call) (%uint (length (cddr operation))))))
    (%op ':end)
    (with-open-file (stream path :direction ':output :element-type '(unsigned-byte 8)
                                 :if-exists ':supersede)
      (write-sequence *output* stream :end *output-length*))
    path))

;;;; Reading

(defun compiler-object (kind &rest parts)
  "Make the object of KIND from PARTS, or patch one, as the compiler represents
it, for MISER-INTERNAL/COMPILER/LOAD:READ-TAPE: a template, a value cell, a function
cell, the unbound marker, a cold string, or a saved structure."
  (case kind
    ((:template)
     (destructuring-bind (name frame-size constants bytecode debug-info) parts
       (let ((template (assemble:make-template name)))
         (setf (assemble:template-frame-size template) frame-size
               (assemble:template-constants template) constants
               (assemble:template-bytecode template) bytecode
               (assemble:template-debug-info template) debug-info)
         template)))
    ((:cell) (ir:make-cell (first parts)))
    ((:function-cell) (ir:function-cell (first parts)))
    ((:unbound-marker) (target:unbound-marker))
    ((:cold-string) (ir:make-cold-string (first parts)))
    ((:structure) (%saved-structure (first parts) (second parts) nil))
    ((:patch)
     (destructuring-bind (container position value) parts
       (cond ((ir:cell-p container) (setf (ir:cell-value container) value))
             ((saved-structure-p container)
              (push (cons position value) (saved-structure-slots container)))
             ((zerop position) (setf (assemble:template-name container) value))
             (t (setf (svref (assemble:template-constants container) (1- position)) value)))))
    (otherwise (error "Unknown kind of tape object: ~S" kind))))

;;;; Debug info

(defun %datum (object)
  "Write OBJECT as a datum of a debug info record."
  (cond ((null object) (%byte 0))
        ((consp object)
         (%byte 1)
         (%datum (car object))
         (%datum (cdr object)))
        ((and (symbolp object) (symbol-package object))
         (%byte 2)
         (%text (package-name (symbol-package object)))
         (%text (symbol-name object)))
        ((symbolp object)
         (%byte 3)
         (%text (symbol-name object)))
        ((integerp object)
         (%byte 4)
         (%sint object))
        ((stringp object)
         (%byte 5)
         (%text object))
        ((characterp object)
         (%byte 6)
         (%uint (char-code object)))
        (t (%byte 7))))

(defun %length-prefixed (octets)
  "Return OCTETS preceded by their number as a varint."
  (%call-with-output (lambda () (%octets octets)) (+ (length octets) 4)))

(defun encode-debug-info (name file position lambda-list documentation)
  "Return the octets of a debug info record of a function: its NAME; the name
of the source FILE and the file POSITION of the top-level form that defines
it, or NIL; its LAMBDA-LIST; and its DOCUMENTATION string, or NIL.

A record is a varint byte length of the rest, a version byte, and those five
data. A datum is 0 for NIL; 1 and two data for a cons; 2 and two strings, the
package name and symbol name, for a symbol; 3 and a string for an uninterned
symbol; 4 and a signed varint for an integer; 5 and a string for a string; 6
and a varint code for a character; or 7 for any other object. A string is a
varint byte length and UTF-8 bytes."
  (%length-prefixed
   (%call-with-output (lambda ()
                        (%byte +debug-info-version+)
                        (dolist (datum (list name file position lambda-list documentation))
                          (%datum datum)))
                      64)))

(defun encode-cold-string (string)
  "Return the octets of a cold string record of STRING: a varint byte length and
UTF-8 bytes."
  (%length-prefixed (utf-8-encode string)))
