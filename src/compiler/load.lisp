(defpackage #:miser-internal/compiler/load
  (:use #:cl)
  (:local-nicknames (#:target #:miser-internal/compiler/target)
                    (#:prim #:miser-internal/kernel/primitives)
                    (#:reader #:miser-internal/reader/reader))
  (:import-from #:miser-ext
                #:concatenate-tapes #:invalid-tape #:abi-fingerprint #:defglobal #:definition-source
                #:compiler-source-location
                #:*source-tracking-translations* #:*source-lookup-translations*
                #:resolve-source-pathname
                #:*module-provider-functions* #:*module-directories*)
  (:export
   #:*tape-magic*
   #:+tape-version+
   #:+tape-abi-fingerprint+
   #:*tape-miser-version*
   #:tape-opcode
   #:+debug-info-version+
   #:read-tape
   #:miser-object
   #:tape-file-p
   #:utf-8-decode
   #:bits-single-float
   #:bits-double-float
   #:decode-debug-info
   #:decode-cold-string
   #:named-function
   #:function-debug-info
   #:map-source-forms
   #:perform-operation
   #:*diagnostic-file*
   #:record-source-file)
  (:documentation
   "Reading tape files and debug info records, and LOAD, PROVIDE, and REQUIRE.

READ-TAPE performs the operations of a tape, which MISER-INTERNAL/COMPILER/TAPE
describes and writes. By default, it builds Miser's own objects and needs
nothing else from the compiler, so that LOAD of tapes works after stripping
has removed the compiler. Genesis, in the cross-compiler or in Miser, has it
build templates, value cells, function cells, and cold strings as the compiler
represents them instead.

LOAD loads a tape, which it recognizes by its first bytes, or a source file
or stream form by form with EVAL. Given a name without a type that names no
file, it loads the newer of the source file, of type lisp, and the tape of
that name. CONCATENATE-TAPES joins tape files into one, which LOAD loads as
it would load each of them in turn. Both signal INVALID-TAPE for a tape whose
header does not name this Miser: its format, its VM and implementation
subset's ABI fingerprint, and its version.

FUNCTION-DEBUG-INFO reads the debug info record of a function, from its
template or from the image's cold section, and DECODE-COLD-STRING reads a
cold string record. They supply DOCUMENTATION and the debugger's
DEFINITION-SOURCE even in a world without the development tools.

REQUIRE of a module without pathnames calls the functions of
*MODULE-PROVIDER-FUNCTIONS* in turn until one loads it. The one there to
begin with loads NAME.tape or NAME.lisp from the directories of
*MODULE-DIRECTORIES*, which starts with the directory modules/ next to the
running executable, if there is one, found when the world starts."))

(in-package #:miser-internal/compiler/load)

(defglobal *tape-magic* "MISERTAP"
  "The bytes at the start of every tape file.")

(defconstant +tape-version+ 3
  "The version of the tape format.")

(defconstant +tape-abi-fingerprint+
  #.(miser-internal/build-order:tape-abi-fingerprint (miser-internal/layout:abi-fingerprint))
  "The ABI fingerprint of the VM and the selected language features.")

(defglobal *tape-miser-version* #.miser-internal/build-order:*version*
  "The version of Miser, which a tape's header carries last.")

(defglobal *tape-operations*
  '(:end :ref :save :nil :t :integer :ratio :single-float :double-float :complex :character
    :string :package :symbol :uninterned :cons :list :list* :vector :template
    :unbound-marker :cell :patch :thunk :call :function-cell :create :init :array :pathname
    :cold-string :structure :slots :hash-table :entries)
  "Tape operations; an operation's code is its position.")

(defun tape-opcode (name)
  (or (position name *tape-operations*)
      (error "Unknown tape operation: ~S" name)))

(eval-when (:compile-toplevel :execute)
  (defmacro %operation-case (code &rest clauses)
    "Use the same codes as the writer, without looking up a name for each byte."
    `(case ,code
       ,@(mapcar (lambda (clause)
                   (cond ((eq (first clause) 'otherwise) clause)
                         (t (cons (mapcar 'tape-opcode (first clause)) (rest clause)))))
                 clauses))))

(defconstant +debug-info-version+ 1
  "The version of debug info records.")

;;;; Decoding

(defmacro %octet (bytes position)
  "Return the octet at POSITION in BYTES, a vector of octets, with an instruction
in Miser."
  #+miser-xc-host `(aref ,bytes ,position)
  #-miser-xc-host `(prim:%byte-ref ,bytes ,position))

(defun %read-uint (bytes position)
  "Return the varint at POSITION in BYTES and the position after it."
  (let ((value 0)
        (shift 0))
    (loop
      (let ((byte (%octet bytes position)))
        (incf position)
        (setf value (logior value (ash (logand byte 127) shift)))
        (incf shift 7)
        (when (< byte 128)
          (return (values value position)))))))

(defun %read-sint (bytes position)
  "Return the signed varint at POSITION in BYTES, whose last byte's bit 6 is its
sign, and the position after it."
  (multiple-value-bind (value next) (%read-uint bytes position)
    (let ((bits (* 7 (- next position))))
      (values (cond ((>= value (ash 1 (1- bits))) (- value (ash 1 bits)))
                    (t value))
              next))))

#+miser-xc-host
(defun utf-8-decode (bytes &optional (start 0) (end (length bytes)))
  "Return the string whose UTF-8 encoding is BYTES from START to END."
  (let ((chars '())
        (index start))
    (flet ((continuation (offset)
             (ldb (byte 6 0) (aref bytes (+ index offset)))))
      (loop
        (unless (< index end)
          (return))
        (let* ((byte (aref bytes index))
               (length (cond ((< byte #x80) 1) ((< byte #xE0) 2) ((< byte #xF0) 3) (t 4)))
               (code (case length
                       ((1) byte)
                       ((2) (logior (ash (ldb (byte 5 0) byte) 6) (continuation 1)))
                       ((3) (logior (ash (ldb (byte 4 0) byte) 12)
                                    (ash (continuation 1) 6) (continuation 2)))
                       (otherwise (logior (ash (ldb (byte 3 0) byte) 18)
                                          (ash (continuation 1) 12)
                                          (ash (continuation 2) 6) (continuation 3))))))
          (push (code-char code) chars)
          (incf index length))))
    (coerce (nreverse chars) 'simple-string)))

#-miser-xc-host
(defun utf-8-decode (bytes &optional (start 0) (end (length bytes)))
  "Return the string whose UTF-8 encoding is BYTES from START to END. Miser's
strings are UTF-8, so the bytes are copied as they are."
  (prim:%primitive 'string-from-bytes bytes start end))

#+miser-xc-host
(defun %bits-float (bits precision exponent-bits prototype)
  "Return the finite float of the format of PROTOTYPE whose IEEE bits are BITS,
in the host Lisp, which has no portable way to make it from them."
  (let* ((bias (1- (ash 1 (1- exponent-bits))))
         (fraction (ldb (byte (1- precision) 0) bits))
         (biased (ldb (byte exponent-bits (1- precision)) bits))
         (sign (cond ((logbitp (+ precision exponent-bits -1) bits) -1)
                     (t 1))))
    (cond ((= biased (1- (ash 1 exponent-bits))) (error "Cannot decode the float bits ~D." bits))
          ((zerop biased)
           (* sign (scale-float (float fraction prototype) (- 1 bias (1- precision)))))
          (t (* sign (scale-float (float (+ fraction (ash 1 (1- precision))) prototype)
                                  (- biased bias (1- precision))))))))

(defun bits-single-float (bits)
  "Return the single-float whose IEEE bits are BITS. Miser makes any float,
including infinities and NaNs; the cross-compiler's host makes finite ones."
  #+miser-xc-host (%bits-float bits 24 8 1f0)
  #-miser-xc-host (prim:%primitive 'bits-single bits))

(defun bits-double-float (bits)
  "Return the double-float whose IEEE bits are BITS. Miser makes any float,
including infinities and NaNs; the cross-compiler's host makes finite ones."
  #+miser-xc-host (%bits-float bits 53 11 1d0)
  #-miser-xc-host (prim:%primitive 'bits-double bits))

;;;; Objects
;;;
;;; READ-TAPE makes the objects that only the compiler makes with a function
;;; of the kind of object and its parts, which it also calls to patch them:
;;;   (:template name frame-size constants bytecode debug-info)
;;;   (:cell value)
;;;   (:function-cell name)
;;;   (:unbound-marker)
;;;   (:cold-string text)
;;;   (:structure name size)
;;;   (:patch template-cell-or-structure position value)
;;; where a template's position 0 is its name and position N its Nth
;;; constant. By default, in Miser, they are Miser's own objects, which EVAL
;;; and COMPILE also make with MISER-OBJECT; genesis uses the compiler's
;;; representation instead (MISER-INTERNAL/COMPILER/TAPE:COMPILER-OBJECT).

#-miser-xc-host
(defun miser-object (kind &optional object index value bytecode debug-info)
  "Make or patch an object for READ-TAPE, taking the operands in registers."
  (case kind
    ((:template)
     (let* ((name object) (frame-size index) (constants value)
            (template (prim:%primitive ':make-template name frame-size constants bytecode)))
       (when debug-info
         (prim:%object-set template ':template ':debug-info debug-info))
       template))
    ((:structure)
     (let* ((name object) (size index) (storage value)
            (layout (miser-internal/kernel/defstruct:find-layout name t))
            (length (miser-internal/kernel/defstruct:layout-length layout)))
       (unless (= size length)
         (error "The saved size of structure ~S does not match its layout." name))
       ;; Genesis supplies prefilled storage. Otherwise %ALLOCATE sets the slots to NIL.
       (let ((instance (or storage (prim:%allocate ':structure-instance length))))
         (prim:%object-set instance ':structure-instance ':layout layout)
         instance)))
    ((:cell)
     (let ((cell (prim:%allocate ':value-cell 0)))
       (prim:%object-set cell ':value-cell ':value object)
       cell))
    ((:function-cell) (prim:%function-cell object))
    ((:unbound-marker) (prim:%unbound-marker))
    ((:cold-string) object)
    ((:patch)
     (cond ((= (prim:%type-code object) #.(target:widetag ':value-cell))
            (prim:%object-set object ':value-cell ':value value))
           ((prim:%typep object ':structure)
            (miser-internal/kernel/defstruct:structure-set object index value))
           ((zerop index) (prim:%object-set object ':template ':name value))
           (t (prim:%object-set-x object (+ index #.(target:slot-index ':template ':flags)) value))))
    (otherwise (error "Unknown kind of tape object: ~S" kind))))

;;;; Reading tapes

(defun %file-octets (path)
  "Return the contents of the file at PATH as a vector of octets."
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      octets)))

(defun tape-file-p (path)
  "True if the file at PATH starts as a tape does."
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (dotimes (index (length *tape-magic*) t)
      (unless (eql (read-byte stream nil) (char-code (char *tape-magic* index)))
        (return nil)))))

(defun %patch (container position value make)
  "Set the part at POSITION of CONTAINER, which was being built when VALUE was:
the car or cdr of a cons, an element of an array, or, with MAKE, a structure
slot, the value of a cell, or the name or a constant of a template."
  (cond ((consp container)
         (cond ((zerop position) (setf (car container) value))
               (t (setf (cdr container) value))))
        ((arrayp container) (setf (row-major-aref container position) value))
        (t (funcall make ':patch container position value))))

(defun %make-pathname (host device directory name type version)
  "Return the pathname with the given components. In the cross-compiler, which
writes only physical pathnames, its host is that of the host Lisp's default
pathname instead of HOST."
  #+miser-xc-host
  (declare (ignore host))
  #+miser-xc-host
  (make-pathname :device device :directory directory :name name :type type :version version)
  #-miser-xc-host
  (miser-internal/pathnames/pathnames:make-pathname-from-components
   host device directory name type version))

(defun %make-hash-table-constant (test size weakness synchronized rehash-size rehash-threshold)
  "Return a new empty hash table with TEST and SIZE, and with WEAKNESS,
SYNCHRONIZED, REHASH-SIZE, and REHASH-THRESHOLD unless they are NIL, in which
case it has MAKE-HASH-TABLE's defaults."
  (let ((options '()))
    (when rehash-threshold
      (setq options (list* ':rehash-threshold rehash-threshold options)))
    (when rehash-size
      (setq options (list* ':rehash-size rehash-size options)))
    (when synchronized
      (setq options (list* ':synchronized synchronized options)))
    (when weakness
      (setq options (list* ':weakness weakness options)))
    (apply 'make-hash-table ':test test ':size size options)))

(define-condition invalid-tape (file-error simple-condition)
  ()
  (:report (lambda (condition stream)
             (apply 'format stream (simple-condition-format-control condition)
                    (simple-condition-format-arguments condition))))
  (:documentation "Signaled by LOAD and CONCATENATE-TAPES for a file that is not a tape that
this Miser wrote: one that does not start as a tape does, or whose header
names another format, VM or implementation subset ABI, or version of Miser."))

(defun %invalid-tape (path control &rest arguments)
  (error 'invalid-tape :pathname path :format-control control :format-arguments arguments))

(defun %tape-header-end (bytes position path)
  "Check that a tape that this Miser wrote starts at POSITION in BYTES, the
contents of the file PATH, and return the position after its header. Signal
INVALID-TAPE if it is not one."
  (let ((magic-end (+ position (length *tape-magic*)))
        (length (length bytes)))
    (unless (and (<= magic-end length)
                 (dotimes (index (length *tape-magic*) t)
                   (unless (= (aref bytes (+ position index))
                              (char-code (char *tape-magic* index)))
                     (return nil))))
      (cond ((zerop position) (%invalid-tape path "~A is not a tape file." path))
            (t (%invalid-tape path "~A has bytes that are not a tape at ~D." path position))))
    (flet ((uint (start)
             (unless (position-if (lambda (byte) (< byte 128)) bytes :start (min start length))
               (%invalid-tape path "~A ends within its tape header." path))
             (%read-uint bytes start)))
      (multiple-value-bind (format next) (uint magic-end)
        (unless (= format +tape-version+)
          (%invalid-tape path "~A has the tape format ~D, but this Miser reads format ~D."
                         path format +tape-version+))
        (multiple-value-bind (abi next) (uint next)
          (multiple-value-bind (count next) (uint next)
            (let ((end (+ next count)))
              (when (> end length)
                (%invalid-tape path "~A ends within its tape header." path))
              (let ((version (utf-8-decode bytes next end)))
                (unless (and (= abi +tape-abi-fingerprint+)
                             (string= version *tape-miser-version*))
                  (%invalid-tape path "~A was written by Miser ~A with the ABI ~16,'0X, ~
                                       but this is Miser ~A with the ABI ~16,'0X; ~
                                       compile it again for this implementation subset."
                                 path version abi *tape-miser-version* +tape-abi-fingerprint+)))
              end)))))))

(defun %grown (vector)
  "Return a simple vector twice as long as VECTOR that starts with its elements."
  (replace (make-array (* 2 (length vector))) vector))

(defun %stack-list (stack start end tail)
  "Return a list of the elements of STACK from START to END, followed by TAIL."
  (do ((index end (1- index))
       (list tail (cons (svref stack (1- index)) list)))
      ((= index start) list)))

(defun read-tape (path &optional perform (make 'miser-object))
  "Read the tape at PATH, building its objects, and perform its operations in
order. If PERFORM is true, call that function on each operation instead:
(:thunk function), (:call name argument...), (:create function), whose value
PERFORM returns as the object that the function creates, and (:init function).
MAKE makes the templates, structures, value cells, function cells, unbound
markers, and cold strings, as described above: by default, Miser's own, which
the cross-compiler cannot make.

The file may hold several tapes one after another, as CONCATENATE-TAPES
writes them. Each starts with *PACKAGE*, *READTABLE*, and the proclaimed
optimize qualities as the first did, so that reading them is reading each
tape's file in turn."
  ;; The objects on a tape tend to live long, and the collector does not move
  ;; them, so garbage made between them leaves holes that are hard to reuse.
  ;; Hence the stack is a vector, whose elements the operations use in place.
  (let* ((bytes (%file-octets path))
         (position 0)
         (stack (make-array 64))
         (limit (length stack))
         (top 0)
         (table (make-array 64))
         (saved 0)
         (package *package*)
         (readtable *readtable*)
         (policy prim:*policy*))
    (labels ((uint ()
               ;; Most operands fit in one or two octets. Read any remaining
               ;; high bits with the general varint reader.
               (let ((low (%octet bytes position)))
                 (incf position)
                 (if (< low 128)
                     low
                     (let* ((high (%octet bytes position))
                            (value (logior (logand low 127) (ash (logand high 127) 7))))
                       (incf position)
                       (if (< high 128)
                           value
                           (multiple-value-bind (rest next) (%read-uint bytes position)
                             (setf position next)
                             (logior value (ash rest 14))))))))
             (octets ()
               (let* ((length (uint))
                      (octets (subseq bytes position (+ position length))))
                 (incf position length)
                 octets))
             (text ()
               (let* ((length (uint))
                      (end (+ position length)))
                 (prog1 (utf-8-decode bytes position end)
                   (setf position end))))
             (underflow ()
               (error 'type-error :datum nil :expected-type 'cons))
             (take (count)
               ;; Pop COUNT objects, which ITEM returns until the next push.
               (when (> count top)
                 (underflow))
               (decf top count))
             (item (index)
               (svref stack (+ top index)))
             (pop-item ()
               (take 1)
               (item 0))
             (run (kind function)
               (cond (perform (funcall perform (list kind function)))
                     (t (funcall function)))))
      ;; Keep POSITION, STACK, and TOP in registers rather than in captured cells.
      (declare (inline uint octets text take item pop-item))
      (loop
        (setf position (%tape-header-end bytes position path))
        (loop
          (let ((code (%octet bytes position)))
            (incf position)
            (block operation
              ;; Push the value of the clause, unless it leaves the block.
              (let ((value
                      (%operation-case code
                        ((:ref) (svref table (uint)))
                        ((:nil) nil)
                        ((:save)
                         (when (= saved (length table))
                           (setf table (%grown table)))
                         (setf (svref table saved) (svref stack (1- top)))
                         (incf saved)
                         (return-from operation))
                        ((:structure) (funcall make ':structure (pop-item) (uint)))
                        ((:slots)
                         (let ((instance (svref table (uint)))
                               (count (uint)))
                           (take count)
                           (cond #-miser-xc-host
                                 ((and (eq make 'miser-object) (prim:%typep instance ':structure))
                                  (dotimes (index count)
                                    (miser-internal/kernel/defstruct:structure-set
                                     instance (uint) (item index))))
                                 (t (dotimes (index count)
                                      (funcall make ':patch instance (uint) (item index))))))
                         (return-from operation))
                        ((:list)
                         (let ((count (uint)))
                           (take count)
                           (%stack-list stack top (+ top count) '())))
                        ((:t) t)
                        ((:integer)
                         (multiple-value-bind (value next) (%read-sint bytes position)
                           (setf position next)
                           value))
                        ((:ratio) (take 2) (/ (item 0) (item 1)))
                        ((:single-float) (bits-single-float (uint)))
                        ((:double-float) (bits-double-float (uint)))
                        ((:complex) (take 2) (complex (item 0) (item 1)))
                        ((:character) (code-char (uint)))
                        ((:string) (text))
                        ((:package)
                         (let ((name (text)))
                           (or (find-package name)
                               (error 'miser-ext:simple-package-error
                                      :package name
                                      :format-control "No package ~A."
                                      :format-arguments (list name)))))
                        ((:symbol) (intern (text) (pop-item)))
                        ((:uninterned) (make-symbol (text)))
                        ((:cons) (take 2) (cons (item 0) (item 1)))
                        ((:list*)
                         (let ((count (uint)))
                           (take (1+ count))
                           (%stack-list stack top (+ top count) (item count))))
                        ((:vector)
                         (let ((count (uint)))
                           (take count)
                           (subseq stack top (+ top count))))
                        ((:template)
                         (let ((frame-size (uint))
                               (count (uint)))
                           ;; The name is below the constants.
                           (take (1+ count))
                           (let* ((constants (subseq stack (1+ top) (+ top 1 count)))
                                  (bytecode (octets))
                                  (debug-info (octets)))
                             (funcall make ':template (item 0) frame-size constants bytecode
                                      (and (plusp (length debug-info)) debug-info)))))
                        ((:unbound-marker) (funcall make ':unbound-marker))
                        ((:cell) (funcall make ':cell (pop-item)))
                        ((:function-cell) (funcall make ':function-cell (pop-item)))
                        ((:patch)
                         (let ((container (svref table (uint)))
                               (slot (uint)))
                           (%patch container slot (svref table (uint)) make))
                         (return-from operation))
                        ((:thunk)
                         (run ':thunk (pop-item))
                         (return-from operation))
                        ((:call)
                         (let ((count (uint)))
                           (take (1+ count))
                           (let ((name (item 0))
                                 (arguments (%stack-list stack (1+ top) (+ top 1 count) '())))
                             (cond (perform (funcall perform (list* ':call name arguments)))
                                   (t (apply name arguments)))))
                         (return-from operation))
                        ((:create) (run ':create (pop-item)))
                        ((:init)
                         (run ':init (pop-item))
                         (return-from operation))
                        ((:array)
                         (let ((count (uint)))
                           (take (+ 2 count))
                           (let ((array (make-array (item 1) :element-type (item 0))))
                             (dotimes (index count array)
                               (setf (row-major-aref array index) (item (+ 2 index)))))))
                        ((:pathname)
                         (take 6)
                         (%make-pathname (item 0) (item 1) (item 2) (item 3) (item 4) (item 5)))
                        ((:cold-string) (funcall make ':cold-string (text)))
                        ((:hash-table)
                         (take 6)
                         (%make-hash-table-constant (item 0) (item 1) (item 2)
                                                    (item 3) (item 4) (item 5)))
                        ((:entries)
                         (let ((hash-table (svref table (uint)))
                               (count (* 2 (uint))))
                           (take count)
                           (do ((index 0 (+ index 2)))
                               ((= index count))
                             (setf (gethash (item index) hash-table) (item (1+ index)))))
                         (return-from operation))
                        ((:end) (return))
                        (otherwise
                         (error "Bad tape operation at ~D in ~A." (1- position) path)))))
                (when (= top limit)
                  (setf stack (%grown stack)
                        limit (length stack)))
                (setf (svref stack top) value)
                (incf top)))))
        (when (= position (length bytes))
          (return))
        (setf saved 0
              top 0
              *package* package
              *readtable* readtable
              prim:*policy* policy)))
    path))

#-miser-xc-host
(defun abi-fingerprint ()
  "Return the ABI fingerprint of this Miser, a 64-bit unsigned integer, which
the tapes it writes carry. Tapes load only in a Miser with the same
fingerprint and version, so a program that keeps compiled files, as ASDF does,
can keep them apart by it."
  +tape-abi-fingerprint+)

#-miser-xc-host
(defun %check-tape (path)
  "Signal INVALID-TAPE unless the file PATH starts with a tape that this Miser
wrote."
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let* ((head (make-array 256 :element-type '(unsigned-byte 8)))
           (count (read-sequence head stream)))
      (%tape-header-end (subseq head 0 count) 0 path))))

#-miser-xc-host
(defun concatenate-tapes (output inputs &key (if-exists ':error))
  "Write the tape files INPUTS, in order, to the file OUTPUT, whose type defaults
to tape, and return its truename. Loading OUTPUT then loads each of INPUTS in
turn. IF-EXISTS is passed to OPEN. Every input must be a tape that this Miser
wrote, or INVALID-TAPE is signaled, and none may be OUTPUT itself."
  (let ((path (merge-pathnames output (make-pathname :type "tape")))
        (buffer (make-array 65536 :element-type '(unsigned-byte 8))))
    (dolist (input inputs)
      (%check-tape input)
      (when (equal (truename input) (probe-file path))
        (error "~A cannot be concatenated into itself." input)))
    (with-open-file (out path :direction ':output :element-type '(unsigned-byte 8)
                              :if-exists if-exists)
      (dolist (input inputs)
        (with-open-file (in input :element-type '(unsigned-byte 8))
          (loop
            (let ((count (read-sequence buffer in)))
              (when (zerop count)
                (return))
              (write-sequence buffer out :end count)))))
      (truename out))))

;;;; Debug info

(defun %debug-symbol (name package-name)
  "Return the symbol NAME of the package PACKAGE-NAME, or an uninterned symbol
named NAME if there is none."
  (let ((package (find-package package-name)))
    (multiple-value-bind (symbol status) (and package (find-symbol name package))
      (cond (status symbol)
            (t (make-symbol name))))))

(defun decode-debug-info (octets &optional (start 0))
  "Return a list of the name, file, position, lambda list, and docstring of the
debug info record at START in OCTETS, and the index after the record. An
object that the record could not represent becomes an uninterned symbol."
  (let ((position start))
    (labels ((uint ()
               (multiple-value-bind (value next) (%read-uint octets position)
                 (setf position next)
                 value))
             (text ()
               (let* ((length (uint))
                      (end (+ position length)))
                 (prog1 (utf-8-decode octets position end)
                   (setf position end))))
             (datum ()
               (let ((tag (aref octets position)))
                 (incf position)
                 (case tag
                   ((0) nil)
                   ((1) (let ((car (datum)))
                          (cons car (datum))))
                   ((2) (let ((package-name (text)))
                          (%debug-symbol (text) package-name)))
                   ((3) (make-symbol (text)))
                   ((4) (multiple-value-bind (value next) (%read-sint octets position)
                          (setf position next)
                          value))
                   ((5) (text))
                   ((6) (code-char (uint)))
                   ((7) (make-symbol "OBJECT"))
                   (otherwise (error "Bad debug info datum ~D at ~D." tag (1- position)))))))
      (let ((end (+ (uint) position)))
        (unless (eql (aref octets position) +debug-info-version+)
          (error "Unknown debug info version at ~D." position))
        (incf position)
        (let ((data (list (datum) (datum) (datum) (datum) (datum))))
          (unless (= position end)
            (error "The debug info record at ~D does not end at ~D." start end))
          (values data position))))))

#-miser-xc-host
(defun %cold-record (offset)
  "Return the octets of the record at OFFSET in the image's cold section, with
the varint length that starts it."
  (multiple-value-bind (length start)
      (%read-uint (prim:%primitive 'cold-bytes offset 10) 0)
    (prim:%primitive 'cold-bytes offset (+ start length))))

#-miser-xc-host
(defun decode-cold-string (offset)
  "Return the string of the cold string record at OFFSET in the image's cold
section."
  (let ((octets (%cold-record offset)))
    (multiple-value-bind (length start) (%read-uint octets 0)
      (utf-8-decode octets start (+ start length)))))

#-miser-xc-host
(defun function-debug-info (function)
  "Return the debug info of FUNCTION, as DECODE-DEBUG-INFO does, or NIL if it has
none or is a funcallable instance."
  (let* ((code (prim:%type-code function))
         (template (cond ((= code #.(target:widetag ':template)) function)
                         ((= code #.(target:widetag ':closure))
                          (prim:%object-ref function ':closure ':template))
                         (t nil)))
         (info (and template (prim:%object-ref template ':template ':debug-info))))
    (cond ((null info) nil)
          ((integerp info) (values (decode-debug-info (%cold-record info))))
          (t (values (decode-debug-info info))))))

#-miser-xc-host
(defun named-function (function)
  "Return FUNCTION if it is a function, or else the global function or the macro
function that the function name FUNCTION names, or NIL if it names neither."
  (cond ((functionp function) function)
        ((miser-internal/kernel/symbols:function-defined-p function) (fdefinition function))
        ((symbolp function) (prim:%global-macro function))
        (t nil)))

#-miser-xc-host
(defun %function-name-p (object)
  "True if OBJECT is a valid function name: a symbol or (SETF symbol)."
  (or (symbolp object)
      (and (consp object) (eq (car object) 'setf) (consp (cdr object))
           (symbolp (car (cdr object))) (null (cdr (cdr object))))))

#-miser-xc-host
(defun %decode-source-file (file)
  (cond ((integerp file) (decode-cold-string file))
        (t file)))

#-miser-xc-host
(defun %unpack-source (entry)
  (cond ((consp entry) (values (%decode-source-file (car entry)) (cdr entry)))
        (t (values nil nil))))

#-miser-xc-host
(defun %template-source (function)
  "Return the source file and position from FUNCTION's debug info, or NIL and NIL."
  (let ((info (function-debug-info function)))
    (cond ((and info (second info)) (values (second info) (third info)))
          (t (values nil nil)))))

#-miser-xc-host
(defun %object-source (object)
  "Return the recorded source file and position for OBJECT, or NIL and NIL."
  (%unpack-source (miser-internal/kernel/hash-tables:object-definition-source object)))

#-miser-xc-host
(defun %object-or-template-source (function)
  "Return source for FUNCTION from recorded object sources, or from its template
debug info when no explicit source (including :UNKNOWN) was recorded."
  (multiple-value-bind (entry found)
      (miser-internal/kernel/hash-tables:object-definition-source function)
    (cond (found (%unpack-source entry))
          (t (%template-source function)))))

#-miser-xc-host
(defun %symbol-source (symbol kind)
  "Return the recorded source file and position for SYMBOL of KIND, or NIL and NIL."
  (cond ((symbolp symbol)
         (%unpack-source (miser-internal/kernel/hash-tables:symbol-definition-source symbol kind)))
        (t (values nil nil))))

#-miser-xc-host
(defun %package-source (package)
  (%unpack-source (miser-internal/kernel/symbols:package-source package)))

#-(or miser-xc-host miser-no-clos)
(defun %class-object-source (class)
  (%object-source class))

#-(or miser-xc-host miser-no-clos)
(defun %method-source (method)
  (multiple-value-bind (entry found)
      (miser-internal/kernel/hash-tables:object-definition-source method)
    (cond (found (%unpack-source entry))
          ((typep method 'miser-mop:standard-accessor-method) (values nil nil))
          (t (let* ((code (miser-internal/clos/metaobjects:m-code method))
                    (function (or (miser-internal/clos/metaobjects:direct-entry method)
                                  (cond ((consp code) (car code))
                                        (t code)))))
               (cond ((functionp function) (%object-or-template-source function))
                     (t (values nil nil))))))))

#-miser-xc-host
(defun %definition-source-by-kind (object kind)
  (case kind
    ((:function)
     (cond ((functionp object)
            (cond #-(or miser-xc-host miser-no-clos)
                  ((typep object 'generic-function) (values nil nil))
                  (t (%object-or-template-source object))))
           ((and (%function-name-p object)
                 (miser-internal/kernel/symbols:function-defined-p object))
            (let ((function (fdefinition object)))
              (cond #-(or miser-xc-host miser-no-clos)
                    ((typep function 'generic-function) (values nil nil))
                    (t (%object-or-template-source function)))))
           (t (values nil nil))))
    ((:macro)
     (let ((function (and (symbolp object) (prim:%global-macro object))))
       (cond (function (%object-or-template-source function))
             (t (values nil nil)))))
    ((:generic-function)
     #-(or miser-xc-host miser-no-clos)
     (cond ((typep object 'generic-function) (%object-source object))
           ((and (%function-name-p object)
                 (miser-internal/kernel/symbols:function-defined-p object)
                 (typep (fdefinition object) 'generic-function))
            (%object-source (fdefinition object)))
           (t (values nil nil)))
     #+(or miser-xc-host miser-no-clos)
     (values nil nil))
    ((:method)
     #-(or miser-xc-host miser-no-clos)
     (cond ((typep object 'method) (%method-source object))
           (t (values nil nil)))
     #+(or miser-xc-host miser-no-clos)
     (values nil nil))
    ((:compiler-macro)
     (let ((function (and (%function-name-p object) (prim:%global-compiler-macro object))))
       (cond (function (%object-or-template-source function))
             (t (values nil nil)))))
    ((:variable)
     (cond ((and (symbolp object)
                 (not (nth-value 1 (prim:%global-constant object)))
                 (not (nth-value 1 (prim:%global-symbol-macro object))))
            (%symbol-source object ':variable))
           (t (values nil nil))))
    ((:constant)
     (cond ((and (symbolp object) (nth-value 1 (prim:%global-constant object)))
            (%symbol-source object ':constant))
           (t (values nil nil))))
    ((:symbol-macro)
     (cond ((and (symbolp object) (nth-value 1 (prim:%global-symbol-macro object)))
            (%symbol-source object ':symbol-macro))
           (t (values nil nil))))
    ((:class)
     #-(or miser-xc-host miser-no-clos)
     (cond ((and (typep object 'class)
                 (not (typep object 'structure-class))
                 (not (typep object 'miser-internal/clos/classes:condition-class)))
            (%object-source object))
           ((symbolp object)
            (let ((class (find-class object nil)))
              (cond ((and class
                          (not (typep class 'structure-class))
                          (not (typep class 'miser-internal/clos/classes:condition-class)))
                     (%object-source class))
                    (t (values nil nil)))))
           (t (values nil nil)))
     #+(or miser-xc-host miser-no-clos)
     (values nil nil))
    ((:structure)
     (cond #-(or miser-xc-host miser-no-clos)
           ((typep object 'structure-class) (%class-object-source object))
           ((symbolp object)
            (cond ((miser-internal/kernel/defstruct:typed-structure-p object)
                   (%symbol-source object ':typed-structure))
                  ((miser-internal/kernel/defstruct:structure-defined-p object)
                   (let ((layout (miser-internal/kernel/defstruct:find-layout object)))
                     (cond (layout (%object-source layout))
                           (t (values nil nil)))))
                  (t (values nil nil))))
           (t (values nil nil))))
    ((:condition)
     (cond #-(or miser-xc-host miser-no-clos)
           ((typep object 'miser-internal/clos/classes:condition-class) (%class-object-source object))
           ((symbolp object)
            (let ((desc (miser-internal/conditions/types:find-condition-class object)))
              (cond (desc (%object-source desc))
                    (t (values nil nil)))))
           (t (values nil nil))))
    ((:type)
     (let ((expander (and (symbolp object)
                          (miser-internal/types/deftype:type-expander object))))
       (cond (expander (%object-or-template-source expander))
             (t (values nil nil)))))
    ((:setf-expander)
     (let ((expander (and (symbolp object) (miser-internal/kernel/setf:setf-expander object))))
       (cond (expander (%object-or-template-source expander))
             (t (values nil nil)))))
    ((:method-combination)
     #-(or miser-xc-host miser-no-clos)
     (cond ((and (symbolp object)
                 (miser-internal/clos/combination:method-combination-defined-p object))
            (%symbol-source object ':method-combination))
           (t (values nil nil)))
     #+(or miser-xc-host miser-no-clos)
     (values nil nil))
    ((:package)
     (let ((package (cond ((packagep object) object)
                          ((or (stringp object) (symbolp object) (characterp object))
                           (find-package object))
                          (t nil))))
       (cond (package (%package-source package))
             (t (values nil nil)))))
    (otherwise
     (error 'type-error
            :datum kind
            :expected-type '(member nil :function :macro :generic-function :method
                             :compiler-macro :variable :constant :symbol-macro
                             :class :structure :condition :type :setf-expander
                             :method-combination :package)))))

#-miser-xc-host
(defparameter *definition-source-kinds*
  '(:function :macro :generic-function :method :compiler-macro
    :variable :constant :symbol-macro :class :structure :condition
    :type :setf-expander :method-combination :package))

(defvar *diagnostic-file* nil
  "The recorded filename for diagnostics, or NIL. Unlike PRIM:*SOURCE-FILE*,
this never holds an editor's literal source identifier.")

(defvar *source-tracking-translations* '()
  "An alist of (FROM . TO) directory pathname designators applied when
COMPILE-FILE and LOAD record source locations.

Each entry maps files under the directory FROM to the corresponding path under
TO, matching structured pathname components (host, device, and directory prefix;
case-insensitively on Windows). The longest matching directory prefix wins,
with list order breaking ties. Both FROM and TO must be non-wild pathname
designators; a trailing directory separator is optional.

Use this in build scripts or CI to replace local checkout directories with
portable relative directories (for example, (cons (truename \".\") #P\"myapp/\")
or (cons (truename \".\") #P\"\")) so saved worlds and tapes do not embed
machine-specific absolute paths. Cleared when :SOURCE-LOCATIONS is stripped.

See also *SOURCE-LOOKUP-TRANSLATIONS*, RESOLVE-SOURCE-PATHNAME, and
*SOURCE-TRACKING-POLICY*.")

(defvar *source-lookup-translations* '()
  "An alist of (FROM . TO) directory pathname designators applied by
RESOLVE-SOURCE-PATHNAME when mapping recorded source locations to local files.

Each entry has the same structure and longest-directory-prefix matching rules
as *SOURCE-TRACKING-TRANSLATIONS*. DEFINITION-SOURCE itself continues to return
the recorded path string verbatim; tools such as Swank pass that path through
RESOLVE-SOURCE-PATHNAME before opening the file.

For example, (push (cons #P\"src/\" #P\"/path/to/miser/src/\")
miser-ext:*source-lookup-translations*) lets editor navigation locate Miser's
own source files from any working directory. Cleared when :SOURCE-LOCATIONS is
stripped.

See also *SOURCE-TRACKING-TRANSLATIONS*, RESOLVE-SOURCE-PATHNAME, and
DEFINITION-SOURCE.")

(defun %case-insensitive-paths-p ()
  #+miser-xc-host
  (and (or (member ':windows cl:*features*) (member ':win32 cl:*features*)) t)
  #-miser-xc-host
  (and (member ':windows *features*) t))

(defun %normalize-pathname-field (value)
  (cond ((eq value ':unspecific) nil)
        (t value)))

(defun %path-component-equal (a b)
  (cond ((and (stringp a) (stringp b))
         (cond ((%case-insensitive-paths-p) (string-equal a b))
               (t (string= a b))))
        (t (equal a b))))

(defun %pathname-host-equal (a b)
  (let ((ha (%normalize-pathname-field a))
        (hb (%normalize-pathname-field b)))
    (cond ((and (stringp ha) (stringp hb)) (string-equal ha hb))
          (t (equal ha hb)))))

(defun %logical-pathname-p (pathname)
  (typep pathname 'logical-pathname))

(defun %logical-word-p (string)
  (and (stringp string)
       (> (length string) 0)
       (every (lambda (ch)
                (or (char<= #\A ch #\Z)
                    (char<= #\a ch #\z)
                    (char<= #\0 ch #\9)
                    (char= ch #\-)))
              string)))

(defun %check-logical-component (value source target)
  (when (and value (not (eq value ':unspecific)))
    (unless (%logical-word-p value)
      (error "Cannot translate ~S to logical pathname ~S: ~S is not a valid logical pathname word."
             source target value)))
  value)

(defun %normalized-directory (pathname)
  "Return PATHNAME's directory as a (:ABSOLUTE ...) or (:RELATIVE ...) list with
redundant \".\" components removed and physical \"..\" components normalized to :UP."
  (let ((dir (pathname-directory pathname))
        (logical (%logical-pathname-p pathname)))
    (cond ((consp dir)
           (let ((parts '()))
             (dolist (part (rest dir) (cons (first dir) (nreverse parts)))
               (cond ((and (not logical) (equal part ".")) nil)
                     ((and (not logical) (equal part "..")) (push ':up parts))
                     (t (push part parts))))))
          (logical (list ':absolute))
          (t (list ':relative)))))

(defun %has-parent-component-p (pathname)
  (let ((dir (%normalized-directory pathname)))
    (and (consp dir)
         (or (member ':up (rest dir))
             (member ':back (rest dir)))
         t)))

(defun %tail-escapes-p (tail)
  "True if unmatched directory TAIL climbs above its starting directory via :UP or :BACK."
  (let ((depth 0))
    (dolist (part tail nil)
      (cond ((member part '(:up :back))
             (setq depth (- depth 1))
             (when (< depth 0)
               (return t)))
            (t (setq depth (+ depth 1)))))))

(defun %as-directory-pathname (designator entry)
  "Parse DESIGNATOR as a non-wild directory pathname, folding any trailing name
and type into the final directory component."
  (unless (or (stringp designator) (pathnamep designator))
    (error 'type-error :datum designator :expected-type '(or string pathname)))
  (let ((path (pathname designator)))
    (when (wild-pathname-p path)
      (error "Source path translation ~S must use non-wild directory pathnames." entry))
    (let ((name (%normalize-pathname-field (pathname-name path)))
          (type (%normalize-pathname-field (pathname-type path)))
          (dir (%normalized-directory path))
          (logical (%logical-pathname-p path)))
      (cond (name
             (let* ((raw (cond (type (concatenate 'string name "." type))
                               (t name)))
                    (segment (cond ((and (not logical) (string= raw "..")) ':up)
                                   (t raw)))
                    (parts (cond ((and (not logical) (equal segment ".")) (rest dir))
                                 (t (append (rest dir) (list segment))))))
               (make-pathname :host (pathname-host path)
                              :device (pathname-device path)
                              :directory (cons (first dir) parts)
                              :name nil :type nil :version nil)))
            (t
             (make-pathname :host (pathname-host path)
                            :device (pathname-device path)
                            :directory dir
                            :name nil :type nil :version nil))))))

(defun %directory-prefix-match-p (from-dir source-dir)
  "True if FROM-DIR is a directory-component prefix of SOURCE-DIR whose
remaining tail does not escape above FROM-DIR via :UP or :BACK."
  (and (eq (first from-dir) (first source-dir))
       (do ((f (rest from-dir) (rest f))
            (s (rest source-dir) (rest s)))
           ((null f) (not (%tail-escapes-p s)))
         (when (or (null s) (not (%path-component-equal (first f) (first s))))
           (return nil)))))

(defun %translate-case (value source-logical-p target-logical-p)
  (cond ((not (stringp value)) value)
        ((and (not source-logical-p) target-logical-p) (string-upcase value))
        ((and source-logical-p (not target-logical-p)) (string-downcase value))
        (t value)))

(defun %find-best-translation (source translations)
  "Find the longest directory-prefix match for SOURCE in TRANSLATIONS without
constructing or validating the target pathname. Return (values best-to tail-len
from-len), or (values NIL NIL NIL) if none matched."
  (unless (listp translations)
    (error 'type-error :datum translations :expected-type 'list))
  (let ((source-host (pathname-host source))
        (source-device (%normalize-pathname-field (pathname-device source)))
        (source-dir (%normalized-directory source))
        (best-from-len -1)
        (best-to nil))
    (do ((tail translations (cdr tail)))
        ((null tail))
      (unless (consp tail)
        (error 'type-error :datum translations :expected-type 'list))
      (let ((entry (car tail)))
        (unless (consp entry)
          (error 'type-error :datum entry :expected-type '(cons (or string pathname) (or string pathname))))
        (let* ((from (%as-directory-pathname (car entry) entry))
               (to (%as-directory-pathname (cdr entry) entry))
               (from-dir (%normalized-directory from)))
          (when (and (%pathname-host-equal (pathname-host from) source-host)
                     (%path-component-equal (%normalize-pathname-field (pathname-device from))
                                            source-device)
                     (%directory-prefix-match-p from-dir source-dir))
            (let ((len (length (rest from-dir))))
              (when (> len best-from-len)
                (setq best-from-len len
                      best-to to)))))))
    (cond (best-to (values best-to (- (length (rest source-dir)) best-from-len) best-from-len))
          (t (values nil nil nil)))))

(defun %apply-translation (source best-to best-from-len)
  "Build and validate the translated pathname for SOURCE given winning match
BEST-TO and prefix length BEST-FROM-LEN."
  (let* ((source-dir (%normalized-directory source))
         (source-logical-p (%logical-pathname-p source))
         (target-logical-p (%logical-pathname-p best-to))
         (to-dir (%normalized-directory best-to))
         (raw-tail (nthcdr best-from-len (rest source-dir)))
         (tail (mapcar (lambda (part)
                         (%translate-case part source-logical-p target-logical-p))
                       raw-tail))
         (name (%translate-case (pathname-name source)
                                source-logical-p target-logical-p))
         (type (%translate-case (pathname-type source)
                                source-logical-p target-logical-p))
         (combined (append to-dir tail))
         (directory (cond ((and (not target-logical-p)
                                (eq (first combined) ':relative)
                                (null (rest combined)))
                           nil)
                          (t combined))))
    (when target-logical-p
      (dolist (part (rest combined))
        (%check-logical-component part source best-to))
      (%check-logical-component name source best-to)
      (%check-logical-component type source best-to))
    (make-pathname :host (pathname-host best-to)
                   :device (pathname-device best-to)
                   :directory directory
                   :name name
                   :type type
                   :version (pathname-version source))))

(defun %translate-source-pathname (source translations)
  "Translate physical or logical pathname SOURCE using TRANSLATIONS, returning
(values translated-pathname matched)."
  (multiple-value-bind (best-to tail-len best-from-len)
      (%find-best-translation source translations)
    (declare (ignore tail-len))
    (cond (best-to (values (%apply-translation source best-to best-from-len) t))
          (t (values source nil)))))

(defun %default-source-name (pathspec default-path)
  (cond (default-path (namestring default-path))
        ((stringp pathspec) pathspec)
        (t (namestring pathspec))))

(defun %relative-candidate (path)
  "Return PATH made relative to *DEFAULT-PATHNAME-DEFAULTS* structurally
(preserving name, type, and version), or NIL when not under those defaults."
  (when (and path (not (%logical-pathname-p path)))
    (let* ((defaults (cond ((%logical-pathname-p *default-pathname-defaults*)
                            (ignore-errors (translate-logical-pathname *default-pathname-defaults*)))
                           (t *default-pathname-defaults*)))
           (dir (%normalized-directory path))
           (def-dir (and defaults (%normalized-directory defaults))))
      (when (and defaults
                 (not (%logical-pathname-p defaults))
                 (%pathname-host-equal (pathname-host path) (pathname-host defaults))
                 (%path-component-equal (%normalize-pathname-field (pathname-device path))
                                        (%normalize-pathname-field (pathname-device defaults)))
                 (eq (first dir) ':absolute)
                 (eq (first def-dir) ':absolute)
                 (%directory-prefix-match-p def-dir dir))
        (let* ((tail (nthcdr (length (rest def-dir)) (rest dir)))
               (rel-dir (and tail (cons ':relative tail))))
          (make-pathname :host (pathname-host path)
                         :device nil
                         :directory rel-dir
                         :name (pathname-name path)
                         :type (pathname-type path)
                         :version (pathname-version path)))))))

(defun record-source-file (pathspec &optional truename default-path)
  "Return the source filename string to record for PATHSPEC (with optional
TRUENAME and DEFAULT-PATH fallback) after applying *SOURCE-TRACKING-TRANSLATIONS*."
  (let ((translations *source-tracking-translations*))
    (cond ((null translations) (%default-source-name pathspec default-path))
          (t (let* ((primary (pathname pathspec))
                    (true-path (and truename (pathname truename)))
                    (default (and default-path (pathname default-path)))
                    (rel-primary (%relative-candidate primary))
                    (rel-true (%relative-candidate true-path))
                    (candidates
                      (cond ((%has-parent-component-p primary)
                             (remove nil (list rel-true primary rel-primary default true-path)))
                            (t (remove nil (list primary rel-primary default rel-true true-path)))))
                    (best-source nil)
                    (best-to nil)
                    (best-tail-len nil)
                    (best-from-len -1))
               (dolist (candidate candidates)
                 (multiple-value-bind (to tail-len from-len)
                     (%find-best-translation candidate translations)
                   (when (and to
                              (or (null best-tail-len)
                                  (< tail-len best-tail-len)
                                  (and (= tail-len best-tail-len)
                                       (> from-len best-from-len))))
                     (setq best-source candidate
                           best-to to
                           best-tail-len tail-len
                           best-from-len from-len))))
               (cond (best-to (namestring (%apply-translation best-source best-to best-from-len)))
                     (t (%default-source-name pathspec default-path))))))))

(defun resolve-source-pathname (file)
  "Resolve FILE, a recorded source path string or pathname, through
*SOURCE-LOOKUP-TRANSLATIONS* and return the resulting pathname, or NIL when
FILE is NIL.

This is a pure pathname translation and does not access the filesystem. Callers
that open the file typically pass the result to MERGE-PATHNAMES.

See also *SOURCE-LOOKUP-TRANSLATIONS*, *SOURCE-TRACKING-TRANSLATIONS*, and
DEFINITION-SOURCE."
  (cond ((null file) nil)
        (t (unless (or (stringp file) (pathnamep file))
             (error 'type-error :datum file :expected-type '(or null string pathname)))
           (let ((path (pathname file)))
             (cond ((null *source-lookup-translations*) path)
                   (t (values (%translate-source-pathname path *source-lookup-translations*))))))))

#-miser-xc-host
(defun definition-source (object &optional kind)
  "Return the recorded source name and position of OBJECT, or NIL and NIL
if they are not known. Positions count bytes in files and characters in
COMPILE-AND-LOAD-STRING, starting at zero.

When KIND is NIL, OBJECT may be a function (including a generic function), a
method, a class, a package, or a function name (a symbol or (SETF symbol),
naming a function, generic function, or macro). When KIND is given, it names
the kind of definition to look up: :FUNCTION, :MACRO, :GENERIC-FUNCTION,
:METHOD, :COMPILER-MACRO, :VARIABLE, :CONSTANT, :SYMBOL-MACRO, :CLASS,
:STRUCTURE, :CONDITION, :TYPE, :SETF-EXPANDER, :METHOD-COMBINATION, or
:PACKAGE. Miser's own files are named from the top of its source tree, as in
src/compiler/load.lisp.

DEFINITION-SOURCE returns paths as recorded (after any write-time
*SOURCE-TRACKING-TRANSLATIONS*). Pass a path to RESOLVE-SOURCE-PATHNAME to
apply *SOURCE-LOOKUP-TRANSLATIONS*. An explicit SOURCE-NAME given to
COMPILE-AND-LOAD-STRING is returned verbatim and need not be a path."
  (when (and kind (not (member kind *definition-source-kinds*)))
    (error 'type-error
           :datum kind
           :expected-type `(member nil ,@*definition-source-kinds*)))
  (unless miser-internal/kernel/environment:*definition-sources-enabled*
    (return-from definition-source (values nil nil)))
  (cond (kind (%definition-source-by-kind object kind))
        ((functionp object)
         (cond #-(or miser-xc-host miser-no-clos)
               ((typep object 'generic-function) (%object-source object))
               (t (%object-or-template-source object))))
        #-(or miser-xc-host miser-no-clos)
        ((typep object 'method) (%method-source object))
        #-(or miser-xc-host miser-no-clos)
        ((typep object 'class) (%class-object-source object))
        ((packagep object) (%package-source object))
        ((%function-name-p object)
         (cond ((miser-internal/kernel/symbols:function-defined-p object)
                (cond #-(or miser-xc-host miser-no-clos)
                      ((typep (fdefinition object) 'generic-function)
                       (%definition-source-by-kind object ':generic-function))
                      (t (%definition-source-by-kind object ':function))))
               ((and (symbolp object) (prim:%global-macro object))
                (%definition-source-by-kind object ':macro))
               (t (values nil nil))))
        (t (values nil nil))))

#-miser-xc-host
(defun compiler-source-location ()
  "Return the source name and starting position of the form being read,
compiled, or loaded, or (VALUES NIL NIL) if none is active. Positions count
bytes in files and characters in COMPILE-AND-LOAD-STRING, starting at zero.

For a deferred undefined-function warning, report the first reference
recorded in the compilation unit, or the nearest enclosing source form
if the reference has no position of its own.

File paths reflect *SOURCE-TRACKING-TRANSLATIONS*. An explicit SOURCE-NAME
given to COMPILE-AND-LOAD-STRING is returned verbatim."
  (values prim:*source-file*
          (or prim:*source-position* (and reader:*source-stream* reader:*form-position*))))

#-miser-xc-host
(defun %function-documentation (function)
  "Return the docstring in the debug info of FUNCTION, or NIL."
  (fifth (function-debug-info function)))

#-miser-xc-host
(setq miser-internal/kernel/symbols:*function-documentation-hook* '%function-documentation
      miser-internal/kernel/symbols:*cold-string-decoder* 'decode-cold-string)

;;;; Reading source

(defun map-source-forms (function stream &optional (track-positions t))
  "Read the top-level forms of STREAM one at a time, calling FUNCTION on
each with its source position and those of its subforms available when
TRACK-POSITIONS and the source tracking policy permit."
  (loop
    (let* ((reader:*source-positions*
             (and track-positions
                  (miser-internal/kernel/early-macros:source-tracking-enabled-p)
                  (make-hash-table :test 'eq)))
           (reader:*form-position* nil)
           (form (let ((reader:*source-stream* (and reader:*source-positions* stream)))
                   (read stream nil stream))))
      (when (eq form stream)
        (return))
      (let ((prim:*source-position*
              (or (and reader:*source-positions* (gethash form reader:*source-positions*))
                  reader:*form-position*)))
        (funcall function form)))))

;;;; LOAD

#-miser-xc-host
(defun perform-operation (operation)
  "Perform the tape OPERATION, and return the value of a :create operation."
  (case (first operation)
    ((:call) (apply (second operation) (cddr operation)))
    (otherwise (funcall (second operation)))))

#-miser-xc-host
(defun %load-source (stream print &optional source-file)
  "Evaluate the forms read from STREAM in turn, printing their values if PRINT."
  (let ((prim:*source-file* source-file)
        (*diagnostic-file* source-file)
        (prim:*source-position* nil)
        (reader:*source-stream* nil))
    (map-source-forms (lambda (form)
                        (let ((value (eval form)))
                          (when print
                            (format t "~&~S~%" value))))
                      stream source-file)))

#-miser-xc-host
(defun %probe-file-not-directory (pathname)
  "Return the truename of the file PATHNAME names if it is not a directory, or
NIL."
  (let ((truename (probe-file pathname)))
    (and truename (pathname-name truename) truename)))

(defun %load-path (filespec)
  "Return the pathname of the file that LOAD loads for FILESPEC: FILESPEC merged
with the defaults, or if that has no type and names no file, the newer of the
source and tape files of that name that exist."
  (let ((path (merge-pathnames filespec)))
    (cond ((or (pathname-type path) (%probe-file-not-directory path)) path)
          (t (let ((source (%probe-file-not-directory (make-pathname :type "lisp" :defaults path)))
                   (tape (%probe-file-not-directory (make-pathname :type "tape" :defaults path))))
               (cond ((and source tape (> (file-write-date source) (file-write-date tape)))
                      source)
                     (t (or tape source path))))))))

#-miser-xc-host
(defun %tape-type-p (path)
  "True if the type of the pathname PATH is tape, in any case."
  (let ((type (pathname-type path)))
    (and (stringp type) (string-equal type "tape"))))

#-miser-xc-host
(defun %report-load (path start)
  "Print how long loading PATH took since START, an internal real time."
  (format t "~&; loaded ~A in ~,3F sec~%"
          (namestring path)
          (/ (- (get-internal-real-time) start) (float internal-time-units-per-second 1d0))))

#-miser-xc-host
(defun load (filespec &key (verbose *load-verbose*) (print *load-print*)
                           (if-does-not-exist t) (external-format ':default))
  "Load FILESPEC: a source stream, whose forms are evaluated in turn, or a file,
either a tape, which is known by its first bytes, or a source file. A file of
type tape must be a tape. Return T, or NIL if the file does not exist and
IF-DOES-NOT-EXIST is NIL. For a stream, *LOAD-PATHNAME* and *LOAD-TRUENAME*
are those of its file, or NIL unless it is a file stream with a pathname,
which a file stream over a descriptor need not have. Source files record
definition source locations according to MISER-EXT:*SOURCE-TRACKING-POLICY* and
MISER-EXT:*SOURCE-TRACKING-TRANSLATIONS*. An optimize proclamation that loading
makes applies to the rest of the file or stream, and ends when LOAD returns.
VERBOSE prints the name of a file, or a stream, before loading it. PRINT prints the value of
each source form, and after loading a file, how long it took."
  (let ((*package* *package*)
        (*readtable* *readtable*)
        (prim:*policy* prim:*policy*))
    (cond ((streamp filespec)
           (let* ((pathname (and (typep filespec 'file-stream)
                                 (miser-internal/streams/streams:file-stream-pathname filespec)))
                  (*load-pathname* (and pathname (merge-pathnames pathname)))
                  (*load-truename* (and pathname (truename filespec))))
             (when verbose
               (format t "~&; loading ~A~%" (cond (*load-pathname* (namestring *load-pathname*))
                                                  (t filespec))))
             (%load-source filespec print
                           (and pathname
                                (record-source-file pathname *load-truename* *load-pathname*)))
             t))
          (t (let ((path (%load-path filespec)))
               (cond ((and (not if-does-not-exist) (not (probe-file path))) nil)
                     (t (let* ((orig (pathname filespec))
                               (orig-logical (%logical-pathname-p orig))
                               (name (or (pathname-name orig)
                                         (%translate-case (pathname-name path) nil orig-logical)))
                               (type (or (pathname-type orig)
                                         (%translate-case (pathname-type path) nil orig-logical)))
                               (version (or (pathname-version orig) (pathname-version path)))
                               (unmerged (cond ((and (equal name (pathname-name orig))
                                                     (equal type (pathname-type orig))
                                                     (equal version (pathname-version orig)))
                                                orig)
                                               (t (make-pathname :host (pathname-host orig)
                                                                 :device (pathname-device orig)
                                                                 :directory (pathname-directory orig)
                                                                 :name name
                                                                 :type type
                                                                 :version version))))
                               (*load-pathname* path)
                               (*load-truename* (truename path))
                               (start (get-internal-real-time)))
                          (when verbose
                            (format t "~&; loading ~A~%" (namestring path)))
                          (cond ((or (tape-file-p path) (%tape-type-p path))
                                 (read-tape path))
                                (t (with-open-file (stream path :external-format external-format)
                                     (%load-source stream print
                                                   (record-source-file unmerged *load-truename* path)))))
                          (when print
                            (%report-load path start))
                          t))))))))

#-miser-xc-host
(defvar *module-directories* '()
  "The directories, as pathname designators, in which REQUIRE's default module
provider looks for a module's file. When a world starts, the directory modules/
next to the running executable, if there is one, is put first.")

#-miser-xc-host
(defvar *module-provider-functions* '(%load-module-from-directories)
  "The functions that REQUIRE calls in turn, with a module's name as a string,
to load a module that it is given no pathnames for, until one returns true.
The one there to begin with loads NAME.tape, or else NAME.lisp, with NAME in
lowercase, from the first of *MODULE-DIRECTORIES* that has either.")

#-miser-xc-host
(defvar *executable-modules* nil
  "The directory modules/ next to the running executable that
*MODULE-DIRECTORIES* starts with, or NIL.")

#-miser-xc-host
(defun %load-module-from-directories (name)
  "Load the module NAME from the first of *MODULE-DIRECTORIES* that has the tape
or the source file of that name in lowercase, the tape first, and return T, or
return NIL if none has either."
  (let ((file (string-downcase name)))
    (dolist (directory *module-directories* nil)
      (dolist (type '("tape" "lisp"))
        (let ((path (probe-file (merge-pathnames (make-pathname :name file :type type)
                                                 directory))))
          (when path
            (load path)
            (return-from %load-module-from-directories t)))))))

#-miser-xc-host
(defun %forget-executable-modules ()
  "Remove the directory modules/ next to the executable from *MODULE-DIRECTORIES*,
so that a saved world does not keep it."
  (setq *module-directories* (remove *executable-modules* *module-directories*)
        *executable-modules* nil))

#-miser-xc-host
(defun %find-executable-modules ()
  "Put the directory modules/ next to the running executable, if there is one,
first in *MODULE-DIRECTORIES*, instead of the one that it held before."
  (%forget-executable-modules)
  (let* ((name (prim:%primitive 'os-executable-path))
         (executable (and (stringp name)
                          (miser-internal/pathnames/pathnames:parse-native-namestring name)))
         (directory (and executable
                         (probe-file (merge-pathnames
                                      (make-pathname :directory '(:relative "modules"))
                                      (make-pathname :name nil :type nil :version nil
                                                     :defaults executable))))))
    (when (and directory (null (pathname-name directory)))
      (setq *executable-modules* directory)
      (push directory *module-directories*))))

#-miser-xc-host
(progn
  (push '%find-executable-modules miser-internal/kernel/system:*system-init-functions*)
  (push '%forget-executable-modules miser-internal/kernel/system:*system-save-functions*)
  (%find-executable-modules))

#-miser-xc-host
(defun provide (module-name)
  "Record that the module MODULE-NAME, a string designator, is loaded."
  (pushnew (string module-name) *modules* :test 'string=)
  t)

#-miser-xc-host
(defun require (module-name &optional pathnames)
  "Unless the module MODULE-NAME, a string designator, has been provided, load
the files PATHNAMES, a pathname designator or a list of them, or without
PATHNAMES, call the functions of *MODULE-PROVIDER-FUNCTIONS* with the module's
name in turn until one returns true, and signal an error if none does."
  (let ((name (string module-name)))
    (cond ((member name *modules* :test 'string=) nil)
          (pathnames
           (dolist (pathname (cond ((listp pathnames) pathnames)
                                   (t (list pathnames)))
                             t)
             (load pathname)))
          ((dolist (provider *module-provider-functions* nil)
             (when (funcall provider name)
               (return t)))
           t)
          (t (error "Don't know how to load the module ~A." name)))))
