(defpackage #:miser-internal/ext/ffi
  (:use #:cl)
  (:local-nicknames (#:prim #:miser-internal/kernel/primitives))
  (:import-from #:miser-internal/kernel/widetags
                #:+widetag-foreign-pointer+ #:+widetag-bit-vector+ #:+widetag-double-float-vector+)
  (:import-from #:miser-internal/kernel/traps #:set-trap-handler)
  (:import-from #:miser-internal/kernel/strings #:ensure-simple-string)
  (:import-from #:miser-internal/kernel/system #:*platform-features* #:*system-init-functions*)
  (:import-from #:miser-sys #:native-namestring)
  (:import-from #:miser-ext #:simple-storage-condition)
  (:import-from #:miser-internal/kernel/locks #:make-lock #:with-lock)
  (:import-from #:miser-ffi
                #:foreign-error
                #:foreign-value-error
                #:foreign-value-error-value
                #:foreign-value-error-type
                #:unsupported-foreign-type
                #:unsupported-foreign-type-datum
                #:foreign-library-error
                #:foreign-library-error-path
                #:foreign-library-error-message
                #:foreign-type-size
                #:foreign-type-alignment
                #:foreign-pointer
                #:foreign-pointer-p
                #:make-foreign-pointer
                #:foreign-pointer-address
                #:null-pointer
                #:null-pointer-p
                #:pointer-eq
                #:inc-pointer
                #:foreign-alloc
                #:foreign-free
                #:foreign-ref
                #:vector-data-pointer
                #:with-vector-data-pointer
                #:foreign-library
                #:foreign-library-p
                #:foreign-library-path
                #:foreign-library-open-p
                #:open-foreign-library
                #:close-foreign-library
                #:foreign-symbol-pointer
                #:make-foreign-signature
                #:foreign-call
                #:foreign-call-into
                #:foreign-call-vector
                #:foreign-call-var
                #:foreign-call-var-vector
                #:foreign-last-error
                #:make-foreign-callback
                #:foreign-callbacks-supported-p)
  (:documentation
   "Implementation of MISER-FFI: foreign conditions and trap handlers, fixed-width
and runtime C type resolution, foreign pointers and memory access, shared
library management, foreign calls, per-thread OS error capture, and C callbacks."))

(in-package #:miser-internal/ext/ffi)

;;;; VM constants and runtime ABI info
;;; These codes match the foreign types in src/layout.lisp and FFI-INFO in src/vm/ffi.c.

(defconstant +type-u8+ 0)
(defconstant +type-s8+ 1)
(defconstant +type-u16+ 2)
(defconstant +type-s16+ 3)
(defconstant +type-u32+ 4)
(defconstant +type-s32+ 5)
(defconstant +type-u64+ 6)
(defconstant +type-s64+ 7)
(defconstant +type-float+ 8)
(defconstant +type-double+ 9)
(defconstant +type-pointer+ 10)
(defconstant +type-void+ 11)

(defconstant +cap-libffi+ 1)
(defconstant +cap-pointer-32+ 4)
(defconstant +cap-align-int64-4+ 8)
(defconstant +cap-align-double-4+ 16)

(defparameter *type-names*
  #(:uint8 :int8 :uint16 :int16 :uint32 :int32 :uint64 :int64 :float :double :pointer :void)
  "The keyword name of each VM foreign type code.")

(defvar *type-sizes* nil "Size in bytes by VM foreign type code.")
(defvar *type-alignments* nil "Alignment in bytes by VM foreign type code.")

(defvar *ffi-caps* 0 "Cached VM FFI capability bitmask from FFI-INFO.")
(defvar *symbol-search-order* nil
  "Where to look for symbols first, or NIL without a dynamic loader.")
(defvar *long-bytes* 8 "Cached sizeof(long) on the running VM.")
(defvar *wchar-bytes* 4 "Cached sizeof(wchar_t) on the running VM.")
(defvar *char-signed-p* t "True if C char is signed on the running VM.")

(defun %refresh-ffi-info ()
  "Query FFI-INFO from the running VM and cache its capability and ABI fields."
  (let* ((info (prim:%primitive 'ffi-info))
         (caps (svref info 0))
         (pointer (if (logtest caps +cap-pointer-32+) 4 8))
         (int64 (if (logtest caps +cap-align-int64-4+) 4 8))
         (double (if (logtest caps +cap-align-double-4+) 4 8)))
    (setq *ffi-caps* caps
          *symbol-search-order* (when (member ':miser-ffi-libraries *platform-features*)
                                  (if (member ':win32 *platform-features*)
                                      ':libraries-first
                                      ':process-first))
          *type-sizes* (vector 1 1 2 2 4 4 8 8 4 8 pointer 0)
          *type-alignments* (vector 1 1 2 2 4 4 int64 int64 4 double pointer 0)
          *long-bytes* (svref info 1)
          *wchar-bytes* (svref info 2)
          *char-signed-p* (not (zerop (svref info 3))))))

;;;; Conditions and trap handlers

(define-condition foreign-error (error)
  ()
  (:documentation "Base condition for foreign function interface errors."))

(define-condition foreign-value-error (foreign-error)
  ((value :initarg :value :reader foreign-value-error-value)
   (type :initarg :type :reader foreign-value-error-type))
  (:report (lambda (condition stream)
             (format stream "~S is not a valid value for foreign type ~S."
                     (foreign-value-error-value condition)
                     (foreign-value-error-type condition))))
  (:documentation
   "Signaled when a Lisp value cannot be stored or passed as a foreign type, or
when foreign memory or a foreign function is accessed through a null pointer."))

(define-condition unsupported-foreign-type (foreign-error)
  ((datum :initarg :datum :reader unsupported-foreign-type-datum))
  (:report (lambda (condition stream)
             (format stream "~S is not a supported foreign type or signature."
                     (unsupported-foreign-type-datum condition))))
  (:documentation
   "Signaled when a foreign type designator or call signature is invalid or not
supported by this VM build."))

(define-condition foreign-library-error (foreign-error)
  ((path :initarg :path :reader foreign-library-error-path)
   (message :initarg :message :reader foreign-library-error-message))
  (:report (lambda (condition stream)
             (format stream "Foreign library error~@[ for ~S~]: ~A"
                     (foreign-library-error-path condition)
                     (foreign-library-error-message condition))))
  (:documentation
   "Signaled when opening, closing, or using a shared library fails."))

(setf (documentation 'foreign-value-error-value 'function)
      "Return the offending value of CONDITION, a FOREIGN-VALUE-ERROR.")
(setf (documentation 'foreign-value-error-type 'function)
      "Return the expected foreign type of CONDITION, a FOREIGN-VALUE-ERROR.")
(setf (documentation 'unsupported-foreign-type-datum 'function)
      "Return the unsupported foreign type or signature of CONDITION, an UNSUPPORTED-FOREIGN-TYPE.")
(setf (documentation 'foreign-library-error-path 'function)
      "Return the library path designator of CONDITION, a FOREIGN-LIBRARY-ERROR.")
(setf (documentation 'foreign-library-error-message 'function)
      "Return the error message of CONDITION, a FOREIGN-LIBRARY-ERROR.")

(deftype foreign-pointer ()
  "A native memory address. Saved worlds zero every foreign pointer's address."
  '(satisfies foreign-pointer-p))
(setf (documentation 'foreign-pointer 'type)
      "A native memory address. Saved worlds zero every foreign pointer's address.")

(defun %foreign-value-error (value type-code)
  (let ((type (if (and (integerp type-code) (<= 0 type-code (1- (length *type-names*))))
                  (svref *type-names* type-code)
                  type-code)))
    (error 'foreign-value-error :value value :type type)))

(defun %unsupported-foreign-type (datum)
  (error 'unsupported-foreign-type :datum datum))

(set-trap-handler 'foreign-value-error '%foreign-value-error)
(set-trap-handler 'unsupported-foreign-type '%unsupported-foreign-type)

;;;; Foreign types

(defun %resolve-type (type allow-void)
  "Resolve TYPE, a fixed-width or standard C type keyword, to a VM foreign type code."
  (let ((code (case type
                ((:uint8 :unsigned-char) +type-u8+)
                ((:int8 :signed-char) +type-s8+)
                ((:char) (if *char-signed-p* +type-s8+ +type-u8+))
                ((:uint16 :unsigned-short) +type-u16+)
                ((:int16 :short) +type-s16+)
                ((:uint32 :unsigned-int) +type-u32+)
                ((:int32 :int) +type-s32+)
                ((:uint64 :unsigned-long-long) +type-u64+)
                ((:int64 :long-long) +type-s64+)
                ((:size-t :uintptr-t) (if (logtest *ffi-caps* +cap-pointer-32+) +type-u32+ +type-u64+))
                ((:ssize-t :intptr-t :ptrdiff-t)
                 (if (logtest *ffi-caps* +cap-pointer-32+) +type-s32+ +type-s64+))
                ((:long) (if (= *long-bytes* 8) +type-s64+ +type-s32+))
                ((:unsigned-long) (if (= *long-bytes* 8) +type-u64+ +type-u32+))
                ((:wchar-t) (if (= *wchar-bytes* 2) +type-u16+ +type-u32+))
                ((:float) +type-float+)
                ((:double) +type-double+)
                ((:pointer) +type-pointer+)
                ((:void) (and allow-void +type-void+))
                (otherwise nil))))
    (unless code
      (error 'unsupported-foreign-type :datum type))
    code))

(defun %align-up (offset alignment)
  (let ((remainder (rem offset alignment)))
    (if (zerop remainder)
        offset
        (+ offset (- alignment remainder)))))

(defun %type-layout (type)
  "Return (values SIZE ALIGNMENT) in bytes for TYPE, which may be a scalar
keyword, (:STRUCT field-type...), or (:ARRAY element-type count)."
  (cond ((symbolp type)
         (let ((code (%resolve-type type nil)))
           (values (svref *type-sizes* code) (svref *type-alignments* code))))
        ((and (consp type) (eq (first type) ':array))
         (unless (and (list-length type) (= (length type) 3)
                      (integerp (third type)) (> (third type) 0))
           (error 'unsupported-foreign-type :datum type))
         (multiple-value-bind (element-size alignment) (%type-layout (second type))
           (values (* element-size (third type)) alignment)))
        ((and (consp type) (eq (first type) ':struct))
         (let ((fields (rest type)))
           (unless (and (list-length fields) (consp fields))
             (error 'unsupported-foreign-type :datum type))
           (let ((offset 0)
                 (max-align 1))
             (dolist (field fields)
               (multiple-value-bind (fsize falign) (%type-layout field)
                 (setq offset (+ (%align-up offset falign) fsize))
                 (when (> falign max-align)
                   (setq max-align falign))))
             (values (%align-up offset max-align) max-align))))
        (t (error 'unsupported-foreign-type :datum type))))

(defun %encode-struct-fields (fields)
  (unless (and (list-length fields) (consp fields))
    (error 'unsupported-foreign-type :datum (cons ':struct fields)))
  (let ((elements '()))
    (dolist (field fields)
      (cond ((and (consp field) (eq (first field) ':array))
             (unless (and (list-length field) (= (length field) 3)
                          (integerp (third field)) (> (third field) 0))
               (error 'unsupported-foreign-type :datum field))
             (let ((encoded (%encode-type (second field) nil)))
               (dotimes (i (third field))
                 (push encoded elements))))
            (t
             (push (%encode-type field nil) elements))))
    (coerce (nreverse elements) 'simple-vector)))

(defun %encode-type (type allow-void)
  "Encode TYPE as either a VM foreign type fixnum or a simple vector of field
descriptors for (:STRUCT ...)."
  (if (and (consp type) (eq (first type) ':struct))
      (%encode-struct-fields (rest type))
      (%resolve-type type allow-void)))

(defun foreign-type-size (type)
  "Return the size in bytes of the foreign TYPE on the running platform."
  (nth-value 0 (%type-layout type)))

(defun foreign-type-alignment (type)
  "Return the alignment in bytes of the foreign TYPE on the running platform."
  (nth-value 1 (%type-layout type)))

;;;; Pointers

(defparameter *null-pointer* (prim:%primitive 'make-foreign-pointer 0)
  "Canonical foreign pointer with address 0.")

(defun foreign-pointer-p (object)
  "Return true if OBJECT is a foreign pointer."
  (= (prim:%type-code object) +widetag-foreign-pointer+))

(defun make-foreign-pointer (address)
  "Return a foreign pointer with the unsigned native-width integer ADDRESS."
  (prim:%primitive 'make-foreign-pointer address))

(defun foreign-pointer-address (pointer)
  "Return the address of the foreign POINTER as an unsigned native-width integer."
  (prim:%primitive 'foreign-pointer-address pointer))

(defun null-pointer ()
  "Return a foreign pointer whose address is 0."
  *null-pointer*)

(defun null-pointer-p (pointer)
  "Return true if POINTER is a foreign pointer whose address is 0."
  (zerop (prim:%primitive 'foreign-pointer-address pointer)))

(defun pointer-eq (a b)
  "Return true if the foreign pointers A and B hold the same address."
  (= (prim:%primitive 'foreign-pointer-address a)
     (prim:%primitive 'foreign-pointer-address b)))

(defun inc-pointer (pointer offset)
  "Return a new foreign pointer offset by integer OFFSET bytes from POINTER."
  (unless (integerp offset)
    (error 'type-error :datum offset :expected-type 'integer))
  (prim:%primitive 'make-foreign-pointer
                   (ldb (byte (* 8 (foreign-type-size ':pointer)) 0)
                        (+ (prim:%primitive 'foreign-pointer-address pointer) offset))))

;;;; Foreign memory and vector data

(defun foreign-alloc (bytes)
  "Allocate BYTES bytes of foreign memory and return a foreign pointer to it.
Signal SIMPLE-STORAGE-CONDITION if allocation fails."
  (unless (and (integerp bytes) (>= bytes 0))
    (error 'type-error :datum bytes :expected-type '(integer 0 *)))
  (when (> bytes most-positive-fixnum)
    (error 'simple-storage-condition
           :format-control "Could not allocate ~D bytes of foreign memory."
           :format-arguments (list bytes)))
  (let ((pointer (prim:%primitive 'foreign-alloc bytes)))
    (unless pointer
      (error 'simple-storage-condition
             :format-control "Could not allocate ~D bytes of foreign memory."
             :format-arguments (list bytes)))
    pointer))

(defun foreign-free (pointer)
  "Free foreign memory previously allocated by FOREIGN-ALLOC, and return NIL."
  (prim:%primitive 'foreign-free pointer))

(defun foreign-ref (pointer type &optional (offset 0))
  "Read a value of foreign TYPE at OFFSET bytes from POINTER."
  (prim:%primitive 'foreign-ref pointer offset (%resolve-type type nil)))

(defun (setf foreign-ref) (value pointer type &optional (offset 0))
  "Write VALUE as foreign TYPE at OFFSET bytes from POINTER, and return VALUE."
  (prim:%primitive 'foreign-set pointer offset (%resolve-type type nil) value))

(defun vector-data-pointer (vector)
  "Return a foreign pointer to the data of VECTOR, a simple one-dimensional
array specialized for bits, integers, or floats. The address stays valid
across garbage collections as long as VECTOR remains reachable. The pointer
does not keep VECTOR alive. Do not pass it to FOREIGN-FREE."
  (unless (<= +widetag-bit-vector+ (prim:%type-code vector) +widetag-double-float-vector+)
    (error 'type-error :datum vector
                       :expected-type '(and (simple-array * (*))
                                            (not (or simple-vector string (vector nil))))))
  (prim:%primitive 'vector-data-pointer vector))

(defun %keep-live (object)
  (declare (ignore object))
  nil)

(defmacro with-vector-data-pointer ((var vector) &body body)
  "Bind VAR to a foreign pointer to VECTOR's data and keep VECTOR alive
while evaluating BODY. Use the pointer only within the dynamic extent of BODY.
In addition to the vectors accepted by VECTOR-DATA-POINTER, VECTOR may be a
simple string. In that case VAR points to its NUL-terminated UTF-8 bytes.
Do not modify the string or its bytes during BODY."
  (let ((holder (gensym "VECTOR")))
    `(let ((,holder ,vector))
       (unwind-protect
            (let ((,var (prim:%primitive 'vector-data-pointer ,holder)))
              ,@body)
         (%keep-live ,holder)))))

;;;; Shared libraries and symbols

(defstruct (foreign-library (:constructor %make-foreign-library (handle path open-p))
                            (:conc-name %foreign-library-)
                            (:predicate nil)
                            (:copier nil)
                            (:print-object %print-foreign-library))
  "A handle to an open shared library."
  handle
  (path nil :read-only t)
  open-p)

(defun foreign-library-p (object)
  "Return true if OBJECT is a FOREIGN-LIBRARY handle."
  (typep object 'foreign-library))

(defun %print-foreign-library (library stream)
  (print-unreadable-object (library stream :type t :identity t)
    (format stream "~:[<process>~;~:*~S~]~:[ (closed)~;~]"
            (%foreign-library-path library)
            (%foreign-library-open-p library))))

(defun foreign-library-path (library)
  "Return the path designator passed to OPEN-FOREIGN-LIBRARY for LIBRARY, or NIL."
  (unless (foreign-library-p library)
    (error 'type-error :datum library :expected-type 'foreign-library))
  (%foreign-library-path library))

(defun foreign-library-open-p (library)
  "Return true if LIBRARY is currently open."
  (unless (foreign-library-p library)
    (error 'type-error :datum library :expected-type 'foreign-library))
  (%foreign-library-open-p library))

(defvar *library-lock* (make-lock))
(defvar *open-libraries* '() "Open FOREIGN-LIBRARY handles, most recent first.")
(defvar *process-library* nil "Cached handle for the current process, or NIL.")

(defun %reset ()
  "Refresh VM FFI capabilities and mark any saved shared library handles whose
foreign pointers were zeroed on world save as closed."
  (%refresh-ffi-info)
  (with-lock (*library-lock*)
    (let ((live '()))
      (dolist (library *open-libraries*)
        (let ((handle (%foreign-library-handle library)))
          (cond ((and handle (not (zerop (prim:%primitive 'foreign-pointer-address handle))))
                 (push library live))
                (t (setf (%foreign-library-handle library) nil
                         (%foreign-library-open-p library) nil)))))
      (setq *open-libraries* (nreverse live)))
    (when (and *process-library*
               (zerop (prim:%primitive 'foreign-pointer-address *process-library*)))
      (setq *process-library* nil))))

(defun %library-namestring (path)
  (cond ((null path) nil)
        ((stringp path) (ensure-simple-string path))
        ((pathnamep path) (native-namestring path))
        (t (error 'type-error :datum path :expected-type '(or null string pathname)))))

(defun open-foreign-library (path)
  "Open the shared library named by PATH (a string, pathname, or NIL for the
current process) and return a FOREIGN-LIBRARY handle."
  (let* ((name (%library-namestring path))
         (result (prim:%primitive 'foreign-library-open name)))
    (when (stringp result)
      (error 'foreign-library-error :path path :message result))
    (let ((library (%make-foreign-library result path t)))
      (with-lock (*library-lock*)
        (push library *open-libraries*))
      library)))

(defun close-foreign-library (library)
  "Close LIBRARY, returning T if it was open and closed or NIL if already closed."
  (unless (foreign-library-p library)
    (error 'type-error :datum library :expected-type 'foreign-library))
  (with-lock (*library-lock*)
    (cond ((not (%foreign-library-open-p library)) nil)
          (t (let ((handle (%foreign-library-handle library)))
               (unless (prim:%primitive 'foreign-library-close handle)
                 (error 'foreign-library-error
                        :path (%foreign-library-path library)
                        :message "could not close shared library"))
               (setf (%foreign-library-handle library) nil
                     (%foreign-library-open-p library) nil
                     *open-libraries* (delete library *open-libraries* :test 'eq))
               t)))))

(defun %process-handle ()
  (with-lock (*library-lock*)
    (or *process-library*
        (let ((result (prim:%primitive 'foreign-library-open nil)))
          (cond ((stringp result) nil)
                (t (setq *process-library* result)))))))

(defun %process-symbol (name)
  (let ((self (%process-handle)))
    (and self (prim:%primitive 'foreign-library-symbol self name))))

(defun %named-library-symbol (name)
  ;; A process handle in *OPEN-LIBRARIES* must not take a DLL's place.
  (with-lock (*library-lock*)
    (dolist (library *open-libraries*)
      (when (%foreign-library-path library)
        (let ((found (prim:%primitive 'foreign-library-symbol
                                      (%foreign-library-handle library) name)))
          (when found
            (return found)))))))

(defun foreign-symbol-pointer (name &key library)
  "Return a foreign pointer to the symbol named by the string NAME, or NIL if
not found. With LIBRARY, search only that FOREIGN-LIBRARY. Otherwise search
named libraries most recently opened first, and the process before them on
POSIX or after them on Windows. The Windows process handle also searches
Kernel32 and the system Universal CRT. Without LIBRARY, the VM supplies
memcpy, memmove, and memset if the search fails or there is no dynamic loader."
  (unless (stringp name)
    (error 'type-error :datum name :expected-type 'string))
  (let ((simple (ensure-simple-string name)))
    (cond (library
           (unless (foreign-library-p library)
             (error 'type-error :datum library :expected-type 'foreign-library))
           (with-lock (*library-lock*)
             (unless (%foreign-library-open-p library)
               (error 'foreign-library-error :path (%foreign-library-path library)
                                             :message "library is closed"))
             (prim:%primitive 'foreign-library-symbol (%foreign-library-handle library) simple)))
          (t
           (or (case *symbol-search-order*
                 (:process-first (or (%process-symbol simple) (%named-library-symbol simple)))
                 (:libraries-first (or (%named-library-symbol simple) (%process-symbol simple))))
               (prim:%primitive 'foreign-library-symbol nil simple))))))

;;;; Signatures, calls, errors, and callbacks

(defun make-foreign-signature (return-type arg-types)
  "Build a signature for FOREIGN-CALL, FOREIGN-CALL-INTO, FOREIGN-CALL-VAR, and
MAKE-FOREIGN-CALLBACK from RETURN-TYPE and the list ARG-TYPES. Returns a
u8-vector when all types are scalars or pointers, or a simple vector when any
type is a (:STRUCT ...) descriptor. ARG-TYPES must have fewer than
CALL-ARGUMENTS-LIMIT elements."
  (unless (listp arg-types)
    (error 'type-error :datum arg-types :expected-type 'list))
  (let ((count (list-length arg-types)))
    (when (or (null count) (>= count call-arguments-limit))
      (error 'unsupported-foreign-type :datum arg-types))
    (let* ((ret (%encode-type return-type t))
           (encoded-args (mapcar (lambda (type) (%encode-type type nil)) arg-types))
           (has-struct (or (simple-vector-p ret) (some #'simple-vector-p encoded-args))))
      (cond (has-struct
             (let ((sig (make-array (1+ count)))
                   (index 1))
               (setf (svref sig 0) ret)
               (dolist (arg encoded-args sig)
                 (setf (svref sig index) arg)
                 (setq index (1+ index)))))
            (t
             (let ((sig (make-array (1+ count) :element-type '(unsigned-byte 8)))
                   (index 1))
               (setf (aref sig 0) ret)
               (dolist (arg encoded-args sig)
                 (setf (aref sig index) arg)
                 (setq index (1+ index)))))))))

(defun %arguments-vector (arguments)
  (let* ((count (length arguments))
         (vector (make-array count))
         (index 0))
    (dolist (arg arguments vector)
      (setf (svref vector index) arg)
      (setq index (1+ index)))))

(defun foreign-call-vector (pointer signature arguments &optional result-buffer)
  "Call the foreign function at POINTER with SIGNATURE and simple-vector
ARGUMENTS. For a struct return type, write the result into RESULT-BUFFER and
return RESULT-BUFFER."
  (cond ((simple-vector-p signature)
         (prim:%primitive 'foreign-call-struct pointer signature nil arguments result-buffer))
        (t
         (when result-buffer
           (error 'foreign-value-error :value result-buffer :type ':pointer))
         (prim:%primitive 'foreign-call pointer signature arguments))))

(defun foreign-call (pointer signature &rest arguments)
  "Call the foreign function at POINTER with SIGNATURE and ARGUMENTS."
  (foreign-call-vector pointer signature (%arguments-vector arguments)))

(define-compiler-macro foreign-call (&whole form &rest arguments)
  (if (>= (length arguments) 2)
      `(foreign-call-vector ,(first arguments) ,(second arguments)
                            (vector ,@(cddr arguments)))
      form))

(defun foreign-call-into (result-buffer pointer signature &rest arguments)
  "Call the foreign function at POINTER with SIGNATURE and ARGUMENTS, writing
its struct return value into RESULT-BUFFER and returning RESULT-BUFFER."
  (foreign-call-vector pointer signature (%arguments-vector arguments) result-buffer))

(define-compiler-macro foreign-call-into (&whole form &rest arguments)
  (if (>= (length arguments) 3)
      `(foreign-call-vector ,(second arguments) ,(third arguments)
                            (vector ,@(cdddr arguments)) ,(first arguments))
      form))

(defun foreign-call-var-vector (pointer signature fixed-count arguments &optional result-buffer)
  "Call the variadic foreign function at POINTER with SIGNATURE, FIXED-COUNT
fixed arguments, and simple-vector ARGUMENTS. For a struct return type, write
the result into RESULT-BUFFER and return RESULT-BUFFER."
  (cond ((simple-vector-p signature)
         (prim:%primitive 'foreign-call-struct pointer signature fixed-count arguments result-buffer))
        (t
         (when result-buffer
           (error 'foreign-value-error :value result-buffer :type ':pointer))
         (prim:%primitive 'foreign-call-var pointer signature fixed-count arguments))))

(defun foreign-call-var (pointer signature fixed-count &rest arguments)
  "Call the variadic foreign function at POINTER with SIGNATURE, FIXED-COUNT
fixed arguments, and ARGUMENTS."
  (foreign-call-var-vector pointer signature fixed-count (%arguments-vector arguments)))

(define-compiler-macro foreign-call-var (&whole form &rest arguments)
  (if (>= (length arguments) 3)
      `(foreign-call-var-vector ,(first arguments) ,(second arguments) ,(third arguments)
                                (vector ,@(cdddr arguments)))
      form))

(defun foreign-last-error ()
  "Return the current thread's OS error code (errno on POSIX, GetLastError on
Windows) captured by the most recent foreign call."
  (prim:%primitive 'foreign-last-error nil))

(defun (setf foreign-last-error) (code)
  "Set the current thread's saved and OS error code to CODE, and return CODE."
  (unless (integerp code)
    (error 'type-error :datum code :expected-type 'integer))
  (unless (<= (- #x80000000) code #xFFFFFFFF)
    (error 'foreign-value-error :value code :type ':int64))
  (prim:%primitive 'foreign-last-error code))

(defun foreign-callbacks-supported-p ()
  "Return true if this VM was built with libffi and supports foreign callbacks."
  (not (zerop (logand *ffi-caps* +cap-libffi+))))

(defun make-foreign-callback (function signature)
  "Return a foreign pointer to a C function with SIGNATURE that calls FUNCTION.
The callback and FUNCTION remain rooted for the lifetime of the process. Signal
UNSUPPORTED-FOREIGN-TYPE if this VM was built without libffi."
  (let ((pointer (prim:%primitive 'foreign-callback function signature)))
    (unless pointer
      (error 'unsupported-foreign-type :datum signature))
    pointer))

(%refresh-ffi-info)
(pushnew '%reset *system-init-functions*)
(miser-ext:lock-package "MISER-FFI")
(provide "miser-ffi")
(provide "MISER-FFI")
