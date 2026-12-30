(defpackage #:miser-ext
  (:use)
  (:export
   #:value-sum
   #:defvalue
   #:make-value-array
   #:value-ref
   #:value-field
   #:value-slice
   #:value-axpy!
   #:single-float-positive-infinity
   #:single-float-negative-infinity
   #:double-float-positive-infinity
   #:double-float-negative-infinity
   #:float-infinity-p
   #:float-nan-p
   #:single-float-bits
   #:double-float-bits
   #:make-single-float
   #:make-double-float
   #:get-floating-point-modes
   #:set-floating-point-modes
   #:with-float-traps-masked
   #:with-compilation-policy
   #:type-conflict-warning
   #:type-conflict-warning-declared-type
   #:type-conflict-warning-derived-type
   #:type-conflict-warning-context
   #:type-conflict-warning-variable
   #:type-conflict-warning-function
   #:type-conflict-warning-argument
   #:type-conflict-warning-file
   #:type-conflict-warning-position
   #:compile-and-load-string
   #:macroexpand-all
   #:concatenate-tapes
   #:invalid-tape
   #:abi-fingerprint
   #:*invoke-debugger-hook*
   #:disable-debugger
   #:enable-debugger
   #:backtrace
   #:simple-program-error
   #:simple-control-error
   #:restart-interactive-p
   #:simple-storage-condition
   #:simple-package-error
   #:simple-stream-error
   #:simple-file-error
   #:simple-reader-error
   #:stream-encoding-error
   #:stream-encoding-error-code
   #:stream-decoding-error
   #:stream-decoding-error-octets
   #:lock-package
   #:unlock-package
   #:package-locked-p
   #:without-package-locks
   #:with-unlocked-packages
   #:package-locked-error
   #:package-locked-error-operation
   #:package-locked-error-name
   #:add-package-local-nickname
   #:remove-package-local-nickname
   #:package-local-nicknames
   #:package-locally-nicknamed-by-list
   #:weak-pointer
   #:make-weak-pointer
   #:weak-pointer-p
   #:weak-pointer-value
   #:weak-vector
   #:make-weak-vector
   #:weak-vector-p
   #:weak-vector-ref
   #:weak-vector-length
   #:finalize
   #:cancel-finalization
   #:gc
   #:get-bytes-consed
   #:dynamic-usage
   #:define-hash-table-test
   #:hash-table-weakness
   #:hash-table-synchronized-p
   #:with-locked-hash-table
   #:type-name-p
   #:type-specifier-p
   #:function-lambda-list
   #:function-callees
   #:who-calls
   #:definition-source
   #:compiler-source-location
   #:*source-tracking-policy*
   #:*source-tracking-translations*
   #:*source-lookup-translations*
   #:resolve-source-pathname
   #:map-readtable
   #:string-to-octets
   #:octets-to-string
   #:*module-provider-functions*
   #:*module-directories*
   #:defglobal
   #:symbol-global-value)
  (:documentation
   "Miser's general extensions: global variables (DEFGLOBAL), compilation policy,
type conflict warnings, compiling strings, recursive macro expansion,
concatenating tapes, the debugger hook and switches, backtraces, the SIMPLE- condition types of
Miser's own errors and the errors of external formats, package locks,
package-local nicknames, weak objects, finalization, garbage collection, and
hash table extensions, IEEE float bits and constants, per-thread float traps,
type names and specifiers, function lambda lists, callers and callees,
definition source locations and path translations, and how REQUIRE finds
modules. MISER-EXE saves worlds and executables, and MISER-SYS holds the
hooks of starting and exiting."))
