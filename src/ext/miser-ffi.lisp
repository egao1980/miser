(defpackage #:miser-ffi
  (:use)
  (:export
   ;; Conditions
   #:foreign-error
   #:foreign-value-error
   #:foreign-value-error-value
   #:foreign-value-error-type
   #:unsupported-foreign-type
   #:unsupported-foreign-type-datum
   #:foreign-library-error
   #:foreign-library-error-path
   #:foreign-library-error-message
   ;; Foreign types
   #:foreign-type-size
   #:foreign-type-alignment
   ;; Pointers
   #:foreign-pointer
   #:foreign-pointer-p
   #:make-foreign-pointer
   #:foreign-pointer-address
   #:null-pointer
   #:null-pointer-p
   #:pointer-eq
   #:inc-pointer
   ;; Foreign memory and vector data
   #:foreign-alloc
   #:foreign-free
   #:foreign-ref
   #:vector-data-pointer
   #:with-vector-data-pointer
   ;; Shared libraries and symbols
   #:foreign-library
   #:foreign-library-p
   #:foreign-library-path
   #:foreign-library-open-p
   #:open-foreign-library
   #:close-foreign-library
   #:foreign-symbol-pointer
   ;; Foreign calls, errors, and callbacks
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
   "Miser's low-level foreign function interface: foreign pointers, raw memory
and vector data, loading shared libraries and resolving symbols, calling C,
variadic, and struct-by-value functions, capturing per-thread OS error codes,
and creating C callbacks.

Supported foreign type designators (resolved at runtime for the running VM):
  Fixed-width: :UINT8 :INT8 :UINT16 :INT16 :UINT32 :INT32 :UINT64 :INT64
               :FLOAT :DOUBLE :POINTER :VOID (return type only)
  Standard C:  :CHAR :SIGNED-CHAR :UNSIGNED-CHAR :SHORT :UNSIGNED-SHORT
               :INT :UNSIGNED-INT :LONG :UNSIGNED-LONG
               :LONG-LONG :UNSIGNED-LONG-LONG
               :SIZE-T :SSIZE-T :INTPTR-T :UINTPTR-T :PTRDIFF-T :WCHAR-T
  Aggregates:  (:STRUCT field...) and (:ARRAY element count) inside structs.

*FEATURES* includes :MISER-FFI-LIBRARIES when the running VM can load shared
libraries, and :MISER-FFI-FULL when it supports arbitrary signatures, :FLOAT,
variadic calls, structs by value, and callbacks. Saving a world zeroes every
FOREIGN-POINTER and marks saved FOREIGN-LIBRARY handles closed on restart;
reopen libraries from MISER-SYS:*INIT-HOOKS*."))
