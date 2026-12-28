(defpackage #:miser-internal/layout
  (:use #:cl)
  (:export
   #:*constants*
   #:*widetags*
   #:*immediate-type-codes*
   #:*objects*
   #:*type-classes*
   #:*operand-kinds*
   #:*opcodes*
   #:*traps*
   #:*primitives*
   #:*roots*
   #:*image-header*
   #:constant-value
   #:widetag
   #:type-code
   #:object-slot-index
   #:type-class
   #:operand-kind-bytes
   #:operand-kind-signed-p
   #:opcode
   #:opcode-operands
   #:trap
   #:primitive
   #:root
   #:image-header-index
   #:abi-fingerprint)
  (:documentation
   "The single source of truth for the boundary between the C VM and Lisp.

This file defines tags, header formats, object layouts, opcodes, traps,
primitives, image roots, and the image file header. tools/gen-headers.lisp
turns it into src/vm/layout.h and src/vm/opcodes.h, and the compiler, genesis, and
debugger read it directly.

Every table is append-only within a release: numbers are positions in the
tables, so adding an entry anywhere but the end renumbers everything after
it and invalidates existing images and tapes."))

(in-package #:miser-internal/layout)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %little-endian-word (string)
    "Return the word whose little-endian bytes are the character codes of STRING."
    (let ((word 0))
      (dotimes (i (length string) word)
        (setf word (logior word (ash (char-code (char string i)) (* 8 i))))))))

;;;; Constants

(defparameter *abi-header*
  (merge-pathnames (make-pathname :directory '(:relative "vm") :name "abi" :type "h"
                                  :version nil)
                   *load-truename*)
  "src/vm/abi.h, which tools/gen-headers.lisp writes with the ABI fingerprint.")

(defun abi-fingerprint ()
  "Return the ABI fingerprint of the VM that worlds carry in their headers:
MISER_ABI_FINGERPRINT of src/vm/abi.h, a hash of the headers generated from
this file."
  (let ((prefix "#define MISER_ABI_FINGERPRINT UINT64_C(0x"))
    (with-open-file (stream *abi-header*)
      (loop :for line := (read-line stream nil nil)
            :while line
            :when (and (> (length line) (length prefix))
                       (string= prefix line :end2 (length prefix)))
              :do (return-from abi-fingerprint
                    (parse-integer line :start (length prefix) :end (position #\) line)
                                        :radix 16))))
    (error "~A holds no ABI fingerprint." *abi-header*)))

(defparameter *constants*
  `(;; Words and tags.
    (word-bytes 8 "Bytes in a Lisp word.")
    (fixnum-tag-bits 2 "Low bits of a word that tag a fixnum.")
    (fixnum-tag-mask 3 "Mask selecting the fixnum and flonum tag bits.")
    (fixnum-tag 0 "Low two bits of a fixnum.")
    (flonum-tag 2 "Low two bits of a flonum, an immediate double-float.")
    (lowtag-bits 3 "Low bits of a word that tag a pointer or immediate.")
    (lowtag-mask 7 "Mask selecting the low three tag bits.")
    (cons-lowtag 1 "Low three bits of a pointer to a cons.")
    (object-lowtag 3 "Low three bits of a pointer to a headered object.")
    (immediate-lowtag 5 "Low three bits of an immediate other than a fixnum or flonum.")
    (function-lowtag 7 "Low three bits of a pointer to a function object.")
    (immediate-subtag-mask #xFF "Mask selecting the low byte of an immediate.")
    (immediate-payload-shift 32 "Shift of a character code or single-float's bits in an immediate.")
    (character-subtag #x05 "Low byte of a character immediate.")
    (single-float-subtag #x0D "Low byte of a single-float immediate.")
    (unbound-marker #x15 "The word marking an unbound variable or a missing argument.")
    (tombstone-marker #x1D "The word marking a dead entry in a weak hash table's vector.")
    (most-positive-fixnum #.(1- (expt 2 61)) "The largest fixnum.")
    (most-negative-fixnum #.(- (expt 2 61)) "The smallest fixnum.")
    (char-code-limit #x110000 "One more than the largest character code.")

    ;; Flonums.
    (flonum-rotation 3 "Left rotation applied to a double's bits to make a flonum.")
    (flonum-positive-zero #x8000000000000002 "The flonum for +0.0d0.")
    (flonum-negative-zero #x8000000000000006 "The flonum for -0.0d0.")
    (flonum-excluded-bits #x3000000000000000
     "Bits, ignoring the sign, of the two doubles that are always boxed so their codes can serve the zeros.")

    ;; Headers.
    (header-widetag-mask #xFF "Mask selecting the widetag of a header.")
    (header-flags-shift 8 "Shift of the 8 flag bits of a header.")
    (header-info-shift 16 "Shift of the 48-bit info field of a header.")
    (header-info-bits 48 "Width of the info field of a header.")
    (flag-large 0 "Header flag: the object is a large object with its own allocation.")
    (flag-ascii 2 "Header flag of a string: every character is below 128.")
    (flag-indirect 3 "Header flag of a string: its first data word points to a string buffer.")
    (flag-global 7 "Header flag of a symbol: the symbol is a global variable (DEFGLOBAL) and cannot be dynamically bound.")
    (weakness-shift 4 "Shift, within the flags, of a weak vector's 3-bit weakness kind.")
    (weakness-element 1 "Weakness kind: each element is weak.")
    (weakness-key 2 "Weakness kind: pairs whose key is weak.")
    (weakness-value 3 "Weakness kind: pairs whose value is weak.")
    (weakness-key-and-value 4 "Weakness kind: pairs that need both key and value live.")
    (weakness-key-or-value 5 "Weakness kind: pairs that need either key or value live.")

    ;; Strings.
    (string-index-stride 32 "Characters between entries of a non-ASCII string's index, which is not built yet.")

    ;; Frames and calls.
    (frame-header-words 3 "Words of frame header below a frame's first register.")
    (frame-caller-function -3 "Register offset of the caller's function in a frame header.")
    (frame-return-pc -2 "Register offset of the return pc, a fixnum byte offset into the caller's code template.")
    (frame-caller-fp -1 "Register offset of the caller's fp, a fixnum word index into the register stack.")
    (multiple-values-limit 4096 "Exclusive upper bound on the number of values.")
    (call-arguments-limit 65536 "Exclusive upper bound on the number of arguments.")
    (lambda-parameters-limit 4096
     "Exclusive upper bound on the number of parameters of a lambda list. A function keeps its
parameters in its frame's registers, which a wide register operand numbers below 65536, with
room left for the others its body needs.")

    ;; Memory.
    (block-bytes 32768 "Size and alignment of a heap block.")
    (line-bytes 128 "Size of a line within a heap block.")
    (large-object-bytes 8192 "Size from which an object gets its own allocation.")
    (card-bytes 512 "Bytes of image covered by one card byte.")
    (segment-alignment 65536 "Alignment of the image mapping in the file and in memory.")
    (image-base #x1000000000 "The preferred base of portable images, 64 GB.")
    (macos-image-base #x10000000000
     "The preferred base of images in Mach-O executables, 1 TB. macOS reserves 64 GB to 448 GB for
the GPU and often uses the addresses just above for itself.")

    ;; Image files.
    (image-magic #.(%little-endian-word "MISERIMG")
     "The first word of an image file: the bytes \"MISERIMG\" read as a little-endian word.")
    (image-header-words 64 "Words reserved for the image header at the start of the file.")

    ;; Programs: a VM's executable with an image in it.
    (program-magic #.(%little-endian-word "MISERPRG")
     "The first word of a program's trailer: the bytes \"MISERPRG\" read as a little-endian word.")
    (program-trailer-words 2
     "Words of a program's trailer: PROGRAM-MAGIC, and the distance in bytes from the start of
the image to the trailer.")

    ;; Opening files.
    (open-input 1 "OS-OPEN flag: open the file for reading.")
    (open-output 2 "OS-OPEN flag: open the file for writing.")
    (open-create 4 "OS-OPEN flag: create the file if it does not exist.")
    (open-truncate 8 "OS-OPEN flag: empty the file if it exists.")
    (open-append 16 "OS-OPEN flag: start at the end of the file, and write every byte there.")
    (open-exclusive 32 "OS-OPEN flag: with OPEN-CREATE, fail if the file exists.")
    (open-nil-if-missing 64 "OS-OPEN flag: return NIL instead of an error if the file does not exist.")
    (open-nil-if-exists 128 "OS-OPEN flag: return NIL instead of an error if OPEN-EXCLUSIVE finds the file.")
    (spawn-null -1 "OS-SPAWN stream: the null device.")
    (spawn-output -2 "OS-SPAWN error stream: wherever the output goes.")
    (socket-reuse-address 1 "OS-SOCKET-OPTION: let a socket bind an address in use (SO_REUSEADDR).")
    (socket-nodelay 2 "OS-SOCKET-OPTION: send small writes at once (TCP_NODELAY).")
    (socket-keepalive 3 "OS-SOCKET-OPTION: probe an idle connection (SO_KEEPALIVE).")
    (socket-broadcast 4 "OS-SOCKET-OPTION: allow datagrams to a broadcast address (SO_BROADCAST).")
    (socket-ipv6-only 5 "OS-SOCKET-OPTION: restrict an IPv6 socket to IPv6 only (IPV6_V6ONLY).")
    (socket-receive-timeout 6 "OS-SOCKET-OPTION: receive timeout in microseconds, or 0 for none (SO_RCVTIMEO).")
    (socket-send-timeout 7 "OS-SOCKET-OPTION: send timeout in microseconds, or 0 for none (SO_SNDTIMEO).")
    (socket-receive-buffer 8 "OS-SOCKET-OPTION: receive buffer size in bytes (SO_RCVBUF).")
    (socket-send-buffer 9 "OS-SOCKET-OPTION: send buffer size in bytes (SO_SNDBUF).")
    (socket-exclusive-address 10 "OS-SOCKET-OPTION: forbid other processes from sharing the bound address (SO_EXCLUSIVEADDRUSE on Windows).")

    ;; Socket and name-resolution error kinds returned by OS-SOCKET-ERROR-KIND.
    (socket-error-other 0 "OS-SOCKET-ERROR-KIND: an unclassified error.")
    (socket-error-interrupted 1 "OS-SOCKET-ERROR-KIND: call interrupted (EINTR / WSAEINTR).")
    (socket-error-bad-file-descriptor 2 "OS-SOCKET-ERROR-KIND: bad descriptor or not a socket (EBADF / WSAENOTSOCK).")
    (socket-error-operation-not-permitted 3 "OS-SOCKET-ERROR-KIND: permission denied (EPERM / EACCES / WSAEACCES).")
    (socket-error-invalid-argument 4 "OS-SOCKET-ERROR-KIND: invalid argument (EINVAL / WSAEINVAL).")
    (socket-error-out-of-memory 5 "OS-SOCKET-ERROR-KIND: out of memory (ENOMEM).")
    (socket-error-no-buffers 6 "OS-SOCKET-ERROR-KIND: no buffer space available (ENOBUFS / WSAENOBUFS).")
    (socket-error-protocol-not-supported 7 "OS-SOCKET-ERROR-KIND: protocol or option not supported.")
    (socket-error-socket-type-not-supported 8 "OS-SOCKET-ERROR-KIND: socket type or address family not supported.")
    (socket-error-operation-not-supported 9 "OS-SOCKET-ERROR-KIND: operation not supported (EOPNOTSUPP / WSAEOPNOTSUPP).")
    (socket-error-address-in-use 10 "OS-SOCKET-ERROR-KIND: address already in use (EADDRINUSE / WSAEADDRINUSE).")
    (socket-error-address-not-available 11 "OS-SOCKET-ERROR-KIND: address not available (EADDRNOTAVAIL / WSAEADDRNOTAVAIL).")
    (socket-error-network-down 12 "OS-SOCKET-ERROR-KIND: network is down (ENETDOWN / WSAENETDOWN).")
    (socket-error-network-unreachable 13 "OS-SOCKET-ERROR-KIND: network unreachable (ENETUNREACH / WSAENETUNREACH).")
    (socket-error-network-reset 14 "OS-SOCKET-ERROR-KIND: connection dropped on network reset (ENETRESET / WSAENETRESET).")
    (socket-error-connection-aborted 15 "OS-SOCKET-ERROR-KIND: connection aborted or broken pipe (ECONNABORTED / EPIPE / WSAECONNABORTED).")
    (socket-error-connection-reset 16 "OS-SOCKET-ERROR-KIND: connection reset by peer (ECONNRESET / WSAECONNRESET).")
    (socket-error-already-shutdown 17 "OS-SOCKET-ERROR-KIND: cannot send after shutdown (ESHUTDOWN / WSAESHUTDOWN).")
    (socket-error-timeout 18 "OS-SOCKET-ERROR-KIND: operation timed out (ETIMEDOUT / WSAETIMEDOUT).")
    (socket-error-would-block 19 "OS-SOCKET-ERROR-KIND: operation would block or timed out (EAGAIN / EWOULDBLOCK / WSAEWOULDBLOCK).")
    (socket-error-connection-refused 20 "OS-SOCKET-ERROR-KIND: connection refused (ECONNREFUSED / WSAECONNREFUSED).")
    (socket-error-host-down 21 "OS-SOCKET-ERROR-KIND: host is down (EHOSTDOWN / WSAEHOSTDOWN).")
    (socket-error-host-unreachable 22 "OS-SOCKET-ERROR-KIND: no route to host (EHOSTUNREACH / WSAEHOSTUNREACH).")
    (socket-error-not-connected 23 "OS-SOCKET-ERROR-KIND: socket is not connected (ENOTCONN / WSAENOTCONN).")
    (socket-error-in-progress 24 "OS-SOCKET-ERROR-KIND: operation already in progress (EINPROGRESS / WSAEINPROGRESS).")
    (socket-error-host-not-found 25 "OS-SOCKET-ERROR-KIND: host not found or no address records (EAI_NONAME / WSAHOST_NOT_FOUND).")
    (socket-error-try-again 26 "OS-SOCKET-ERROR-KIND: temporary DNS failure (EAI_AGAIN / WSATRY_AGAIN).")
    (socket-error-no-recovery 27 "OS-SOCKET-ERROR-KIND: non-recoverable DNS failure (EAI_FAIL / WSANO_RECOVERY).")

    ;; Threads.
    (tls-index-shift 32
     "Shift, within a symbol's info field, of its 16-bit thread-local index, 0 if it has none.")
    (tls-index-limit 65536 "One more than the largest thread-local index.")
    (no-binding-marker #x25
     "The word in a thread's slot for a special variable that the thread has not bound.")

    ;; Images.
    (image-omit-cold 1 "WRITE-IMAGE flag: write an empty cold section.")
    (image-omit-docstrings 2 "WRITE-IMAGE flag: omit docstrings from template debug info and rebuild the cold section.")
    (image-omit-sources 4 "WRITE-IMAGE flag: omit source locations from template debug info and rebuild the cold section.")
    (image-omit-lambda-lists 8 "WRITE-IMAGE flag: omit lambda lists from template debug info and rebuild the cold section.")

    ;; Foreign types. The integer types are in the order of the widetags
    ;; of the vectors that hold them.
    (foreign-type-u8 0 "Foreign type: an unsigned 8-bit integer.")
    (foreign-type-s8 1 "Foreign type: a signed 8-bit integer.")
    (foreign-type-u16 2 "Foreign type: an unsigned 16-bit integer.")
    (foreign-type-s16 3 "Foreign type: a signed 16-bit integer.")
    (foreign-type-u32 4 "Foreign type: an unsigned 32-bit integer.")
    (foreign-type-s32 5 "Foreign type: a signed 32-bit integer.")
    (foreign-type-u64 6 "Foreign type: an unsigned 64-bit integer.")
    (foreign-type-s64 7 "Foreign type: a signed 64-bit integer.")
    (foreign-type-float 8 "Foreign type: a single-float.")
    (foreign-type-double 9 "Foreign type: a double-float.")
    (foreign-type-pointer 10 "Foreign type: an address, a foreign pointer in Lisp.")
    (foreign-type-void 11 "Foreign type: no value, as what a function returns.")
    (ffi-cap-libffi 1 "FFI-INFO capability bit: the VM is linked with libffi.")
    (ffi-cap-dynamic-loading 2 "FFI-INFO capability bit: the VM can load shared libraries.")

    ;; Float traps.
    (float-trap-overflow 1 "FLOAT-TRAPS bit: a float result too large traps FLOATING-POINT-OVERFLOW.")
    (float-trap-invalid 2
     "FLOAT-TRAPS bit: a NaN from operands that are not NaNs traps FLOATING-POINT-INVALID-OPERATION.")
    (float-trap-division-by-zero 4 "FLOAT-TRAPS bit: a float division by zero traps DIVISION-BY-ZERO.")

    ;; Slots of a layout that the structure instructions read, numbered
    ;; as STRUCTURE-REF numbers them.
    (layout-name-slot 0 "The slot of a structure's layout that holds the structure's name.")
    (layout-inherits-slot 2
     "The slot of a structure's layout that holds a simple vector of the layouts of the structures it
includes, and itself.")
    (layout-length-slot 4
     "The slot of a structure's layout that holds the number of slots of the structure's instances.")
    (layout-wrapper-slot 9
     "The slot of a structure's layout that holds its CLOS wrapper, or NIL.")
    (wrapper-successor-slot 3
     "The slot of a CLOS wrapper that holds its replacement wrapper, or NIL.")
    (wrapper-hash-slot 4
     "The slot of a CLOS wrapper that holds its dispatch hash fixnum.")
    (package-use-list-slot 2 "The slot of a package that holds the list of the packages it uses.")
    (package-internal-slot 6 "The slot of a package that holds the table of its internal symbols.")
    (package-external-slot 7 "The slot of a package that holds the table of its external symbols.")
    (hash-table-size-slot 5 "The slot of a hash table that holds the number of entries of its index.")
    (hash-table-index-slot 11 "The slot of a hash table that holds its index.")
    (hash-table-epoch-slot 13
                           "The slot of a hash table that holds the relocation counter its index is good for.")
    (hash-table-address-slot 14
                             "The slot of a hash table that is true if its index depends on addresses.")
    (hash-table-lock-slot 15 "The slot of a hash table that holds its lock, or NIL.")
    (hash-table-probe-slot 16
                           "The slot of a hash table that tells PROBE-TABLE how to compare keys: 1 with EQ, 2 with EQL,
3 with EQUAL, or 0 if only Lisp code can."))
  "Named integer constants, in order, as (name value docstring).")

;;;; Widetags and object layouts

(defparameter *widetags*
  '(symbol
    simple-vector
    string
    string-buffer
    bit-vector
    u8-vector
    s8-vector
    u16-vector
    s16-vector
    u32-vector
    s32-vector
    u64-vector
    s64-vector
    single-float-vector
    double-float-vector
    array-header
    double-float
    bignum
    ratio
    complex-rational
    complex-single-float
    complex-double-float
    template
    closure
    funcallable-instance
    value-cell
    structure-instance
    standard-instance
    weak-pointer
    weak-vector
    foreign-pointer
    exit-point
    function-cell)
  "Widetags of headered objects. A widetag's number is its position plus 1,
so that a zero word is never a header.")

(defparameter *immediate-type-codes*
  '(fixnum flonum cons character single-float unbound-marker tombstone-marker)
  "Type codes returned by the TYPE-CODE instruction for objects without a
header. Their numbers follow the widetags, starting at 200.")

(defparameter *objects*
  '((symbol (:info "name hash (bits 0-31) and thread-local index (bits 32-47)")
     (:slots (name :tagged) (package :tagged) (value :tagged) (function :tagged)
             (plist :tagged)))
    (simple-vector (:info "length") (:tail :tagged))
    (string (:info "length in characters")
     (:special "ASCII: bytes then a zero byte. Non-ASCII: byte length (fixnum), index (tagged), bytes, zero byte. Indirect: a string buffer (tagged), then unused space."))
    (string-buffer (:info "capacity in bytes")
     (:slots (byte-length :tagged) (index :tagged)) (:tail :raw 8))
    (bit-vector (:info "length") (:tail :raw 1))
    (u8-vector (:info "length") (:tail :raw 8))
    (s8-vector (:info "length") (:tail :raw 8))
    (u16-vector (:info "length") (:tail :raw 16))
    (s16-vector (:info "length") (:tail :raw 16))
    (u32-vector (:info "length") (:tail :raw 32))
    (s32-vector (:info "length") (:tail :raw 32))
    (u64-vector (:info "length") (:tail :raw 64))
    (s64-vector (:info "length") (:tail :raw 64))
    (single-float-vector (:info "length") (:tail :raw 32))
    (double-float-vector (:info "length") (:tail :raw 64))
    (array-header (:info "rank")
     (:slots (data :tagged) (fill-pointer :tagged) (displacement :tagged))
     (:tail :tagged))
    (double-float (:slots (bits :raw)))
    (bignum (:info "number of 64-bit digits") (:tail :raw 64))
    (ratio (:slots (numerator :tagged) (denominator :tagged)))
    (complex-rational (:slots (real :tagged) (imag :tagged)))
    (complex-single-float (:slots (parts :raw)))
    (complex-double-float (:slots (real :raw) (imag :raw)))
    ;; FLAGS is normally 0. A vector describes an optional specialization
    ;; of this definition (see arrays/access.lisp and numbers/arithmetic.lisp).
    (template (:info "number of constants")
     (:slots (name :tagged) (frame-size :tagged) (bytecode-length :tagged)
             (debug-info :tagged) (flags :tagged))
     (:tail :tagged)
     (:special "After the constants: bytecode-length bytes of bytecode, padded to a word."))
    (closure (:info "number of closed-over values") (:slots (template :tagged)) (:tail :tagged))
    (funcallable-instance
     (:slots (function :tagged) (wrapper :tagged) (slots :tagged)))
    (value-cell (:slots (value :tagged)))
    (structure-instance (:info "number of slots") (:slots (layout :tagged)) (:tail :tagged))
    (standard-instance (:slots (wrapper :tagged) (slots :tagged)))
    (weak-pointer (:slots (link :untraced) (value :weak)))
    (weak-vector (:info "length")
     (:slots (link :untraced) (dead-count :tagged)) (:tail :weak))
    (foreign-pointer (:slots (address :raw)))
    (exit-point (:slots (entry :tagged) (state :tagged)))
    (function-cell (:slots (name :tagged) (function :tagged))))
  "Object layouts, as (widetag option...). Options:

  (:info doc)              What the header's 48-bit info field holds.
  (:slots (name kind)...)  Fixed words after the header, numbered from 1.
  (:tail kind [bits])      Elements after the fixed words. The count is the
                           info field unless stated otherwise. For :raw,
                           bits is the element width, and the elements are
                           packed and padded to a word.
  (:special doc)           Layout that the table cannot express.

Kinds: :tagged words are traced by the collector, :raw words and
:untraced words are not, and :weak words are traced in the weak phase.")

;;;; Type classes

(defparameter *type-classes*
  '((t "Every object.")
    (fixnum "A fixnum.")
    (cons "A cons.")
    (list "A cons or NIL.")
    (null "NIL.")
    (symbol "A symbol, including NIL.")
    (function "A function object: a template, closure, or funcallable instance.")
    (character "A character.")
    (single-float "A single-float.")
    (double-float "A double-float, immediate or boxed.")
    (integer "A fixnum or bignum.")
    (simple-vector "A simple vector of element type T.")
    (simple-string "A simple string.")
    (structure "A structure instance.")
    (value-cell "A value cell.")
    (exit-point "An exit point token.")
    (u8-vector "A simple vector of (unsigned-byte 8).")
    (array "An array: a simple vector, string, specialized vector, or array header.")
    (vector "A vector: a simple vector, string, specialized vector, or array header of rank 1.")
    (headered "An object with a header: neither a cons nor an immediate.")
    (number "A number: fixnum, bignum, ratio, float, or complex.")
    (u8 "An (unsigned-byte 8).")
    (u16 "An (unsigned-byte 16).")
    (u32 "An (unsigned-byte 32).")
    (u64 "An (unsigned-byte 64), a fixnum or bignum.")
    (s64 "A (signed-byte 64), a fixnum or bignum."))
  "Type classes for the TYPEP-CLASS and CHECK-CLASS instructions, as (name doc).
A class's number is its position.")

;;;; Instructions

(defparameter *operand-kinds*
  '((reg 1 nil "A register: an index into the current frame.")
    (reg16 2 nil "A register, for frames with more than 256 registers.")
    (regs4 1 nil "Two registers in one byte, the first in the low four bits.")
    (const 1 nil "An index into the current template's constants.")
    (const16 2 nil "An index into the constants, beyond 256.")
    (count 1 nil "A small unsigned count or index.")
    (count16 2 nil "An unsigned count beyond 255.")
    (imm8 1 t "A signed 8-bit immediate.")
    (jump8 1 t "A signed 8-bit offset from the end of the instruction.")
    (jump32 4 t "A signed 32-bit offset from the end of the instruction.")
    (class 1 nil "A type class number (see *type-classes*).")
    (widetag 1 nil "A widetag number.")
    (prim 2 nil "A primitive number (see *primitives*)."))
  "Operand kinds, as (name bytes signedp doc). Operands follow the opcode
byte in order, little-endian.")

(defparameter *opcodes*
  '(;; Loads and stores.
    (nop () "Do nothing.")
    (lda (reg) "acc := register.")
    (sta (reg) "register := acc.")
    (move (reg reg) "Second register := first register.")
    (lda-const (const) "acc := constant.")
    (lda-fixnum (imm8) "acc := the fixnum operand.")
    (lda-nil () "acc := NIL.")
    (lda-t () "acc := T.")
    (lda-closed (count) "acc := closed-over value number count of the current closure.")
    (lda-special (const) "acc := value of the symbol constant. Trap UNBOUND-VARIABLE if unbound.")
    (sta-special (const) "Set the value of the symbol constant to acc, in the current binding.")
    (lda-function (const) "acc := global function of the symbol or function cell constant. Trap UNDEFINED-FUNCTION if none.")
    (make-cell () "acc := a new value cell holding acc.")
    (cell-ref () "acc := the value in the value cell acc.")
    (cell-set (reg) "Store acc in the value cell held in register.")
    (lda-w (reg16) "Wide LDA.")
    (sta-w (reg16) "Wide STA.")
    (move-w (reg16 reg16) "Wide MOVE.")
    (lda-const-w (const16) "Wide LDA-CONST.")
    (lda-closed-w (reg16) "Wide LDA-CLOSED; the operand is the value number.")

    ;; Control.
    (jump (jump8) "Jump.")
    (jump-w (jump32) "Jump, with a 32-bit offset.")
    (jump-if-nil (jump8) "Jump if acc is NIL.")
    (jump-if-not-nil (jump8) "Jump if acc is not NIL.")
    (jump-if-eq (reg jump8) "Jump if register is EQ to acc.")
    (jump-if-not-eq (reg jump8) "Jump if register is not EQ to acc.")
    (jump-if-unbound (reg jump8) "Jump if register holds the unbound marker.")

    ;; Calls. The second operand names the first argument register in the
    ;; caller's outgoing area. An ordinary call needs three registers just
    ;; below it for the frame header, above everything live across the call.
    ;; A tail call keeps its header and can pass arguments from register 0.
    (call (reg reg count) "Call the function in the first register.")
    (call-global (const reg count) "Call the global function of the symbol constant.")
    (tail-call (reg reg count) "Tail-call the function in the first register.")
    (tail-call-global (const reg count) "Tail-call the global function of the symbol constant.")
    (apply (reg reg count) "Call, spreading the last argument, a proper list.")
    (tail-apply (reg reg count) "Tail-call, spreading the last argument.")
    (mv-call (reg reg count) "Call with the count arguments followed by the current values.")
    (tail-mv-call (reg reg count) "Tail-call with the count arguments followed by the current values.")
    (call-w (reg16 reg16 count) "Wide CALL.")
    (call-global-w (const16 reg16 count) "Wide CALL-GLOBAL.")
    (tail-call-w (reg16 reg16 count) "Wide TAIL-CALL.")
    (tail-call-global-w (const16 reg16 count) "Wide TAIL-CALL-GLOBAL.")
    (return () "Return acc as the only value; set the value count to 1.")
    (return-mv () "Return the current values.")

    ;; Function entry.
    (entry-exact (count) "Check that exactly count arguments were passed, and set up the frame.")
    ;; REST-P is a generalized boolean. A register number permits APPLY
    ;; to share its tail; T always requires a fresh rest list.
    (entry (const)
     "Parse the arguments with the lambda-list descriptor constant, a simple vector:
#(required optional rest-p key-p allow-other-keys-p defaults...), where defaults
are one per optional parameter, then a keyword and a default per key parameter.
A default is a constant, or the unbound marker if the prologue computes it.
Parameters occupy registers in order: required, optional, rest, keys.")
    (make-closure (const reg count) "acc := a closure of the template constant over count registers.")
    (make-closure-w (const16 reg16 count16) "Wide MAKE-CLOSURE, also for more than 255 registers.")

    ;; Multiple values.
    (values (reg count) "Make the count registers the current values (acc := NIL if none).")
    (mv-bind (reg count) "Store the current values in count registers, padding with NIL.")
    (mv-list () "acc := a list of the current values.")
    (values-list () "Make the elements of the list in acc the current values.")

    ;; Dynamic state. BIND saves and replaces the thread's binding,
    ;; never the global value in the symbol's value slot.
    (bind (const) "Bind the special symbol constant to acc.")
    (unbind (count) "Undo count special bindings.")
    (catch (reg jump32) "Establish a catch tag from register. A throw lands at the target.")
    (uncatch () "Disestablish the innermost catch.")
    (throw (reg) "Throw the current values to the catch tag in register.")
    (protect (reg jump32)
     "Establish an unwind-protect with cleanup code at the target. When unwinding enters
the cleanup, register holds the pending exit; on a normal exit the compiler stores NIL.")
    (unprotect ()
     "Disestablish the innermost unwind-protect, whose cleanup follows, and make the cleanup depth
one more than when it was established.")
    (cleanup-end (reg)
     "End a cleanup: decrease the cleanup depth unless it is 0, and if that makes it 0, take an
interrupt or finalizers that waited for it. Then, if register holds a pending exit, continue it.")
    (exit-point (reg jump32)
     "Establish an exit point for a block or tagbody that a closure can reach. Register
receives its token. A nonlocal exit lands at the target with the exit's values; for
GO, acc is the tag's index.")
    (exit-point-end (reg) "Disestablish the exit point whose token is in register, invalidating it.")
    (exit-to (reg) "Exit to the exit point whose token is in register, with the current values.")

    ;; Inline primitives. Fast paths handle the common types; others trap.
    (car () "acc := (car acc).")
    (cdr () "acc := (cdr acc).")
    (cons (reg) "acc := (cons register acc).")
    (set-car (reg) "(setf (car register) acc).")
    (set-cdr (reg) "(setf (cdr register) acc).")
    (eq (reg) "acc := (eq register acc).")
    (eql (reg) "acc := (eql register acc).")
    (not () "acc := (not acc).")

    ;; ADD, SUB, MUL and the comparisons handle pairs of fixnums, flonums
    ;; or single-floats. Comparisons also handle any two floats, or a float
    ;; and a fixnum from -2^53 through 2^53. Other mixed operands, fixnum
    ;; overflow and nonfinite single-float arithmetic results go to Lisp.
    (add (reg) "acc := register + acc.")
    (sub (reg) "acc := register - acc.")
    (mul (reg) "acc := register * acc.")
    (add-fixnum (imm8) "acc := acc + the immediate.")
    (less (reg) "acc := (< register acc).")
    (greater (reg) "acc := (> register acc).")
    (less-eq (reg) "acc := (<= register acc).")
    (greater-eq (reg) "acc := (>= register acc).")
    (num-eq (reg) "acc := (= register acc).")

    (svref (reg) "acc := (svref register acc).")
    (set-svref (reg reg) "(setf (svref first-register second-register) acc).")
    (schar (reg) "acc := (schar register acc).")
    (vector-length () "acc := the length of the simple vector, string, or specialized vector in acc.")
    (typep-class (class) "acc := T if acc is of the type class, else NIL.")
    (check-class (class) "Trap TYPE-ERROR unless acc is of the type class.")
    (type-code () "acc := the fixnum type code of acc: its widetag, or an immediate type code.")
    (object-ref (reg count) "acc := word number count (from 1) of the headered object in register.")
    (object-set (reg count) "Store acc in word number count of the headered object in register.")
    (object-ref-x (reg) "acc := the word of the headered object in register whose number is the fixnum acc.")
    (object-set-x (reg reg) "Store acc in the word, numbered by the second register, of the object in the first.")
    (header-info () "acc := the info field of the header of the object in acc, as a fixnum; TYPE-ERROR
with class HEADERED if acc has no header.")
    (allocate (widetag) "acc := a new object with the widetag and header info acc, whose layout sizes it: a fixed
number of words, and for a layout with a tail, a tail of acc elements. Its tagged words are NIL.")
    (allocate-vector (widetag) "acc := a new vector-like object with the widetag and length acc, zeroed or NIL.")
    (call-prim (prim reg count) "acc := the result of the primitive applied to count registers.")
    (bind-x (reg) "Bind the special symbol in register to acc.")

    ;; Characters, fixnum arithmetic, and bytes. The arithmetic fast paths
    ;; handle fixnums; other operands trap GENERIC-ARITHMETIC, and a zero
    ;; divisor traps DIVISION-BY-ZERO, with the opcode as the operation.
    (char-code () "acc := the code of the character acc.")
    (code-char () "acc := the character whose code is the fixnum acc.")
    (logand (reg) "acc := (logand register acc).")
    (logior (reg) "acc := (logior register acc).")
    (logxor (reg) "acc := (logxor register acc).")
    (ash (reg) "acc := (ash register acc).")
    (quotient (reg) "acc := the quotient of (truncate register acc).")
    (remainder (reg) "acc := (rem register acc).")
    (byte-ref (reg)
     "acc := byte number acc of the u8-vector in register, of the UTF-8 encoding of the string in
register, or of the bytecode of the template in register.")
    (byte-set (reg reg) "Store the fixnum acc as byte number second register of the u8-vector in the first.")
    (byte-length ()
     "acc := the number of bytes of the u8-vector acc, of the UTF-8 encoding of the string acc, or
of the bytecode of the template acc.")

    ;; Arrays.
    (aref1 (reg)
     "acc := element acc of the vector in register: a simple vector, string, specialized
vector, or array header of rank 1, whose element is found through its data and
displacement. The bound is the dimension, not the fill pointer.")
    (set-aref1 (reg reg)
     "Store acc as element (second register) of the vector in the first register, found as
by AREF1. Trap ELEMENT-TYPE-ERROR if acc is not of the vector's element type.")

    ;; More wide forms, for frames with more than 256 registers: each is
    ;; its narrow form with a wide register for each register.
    (values-w (reg16 count) "Wide VALUES.")
    (mv-bind-w (reg16 count) "Wide MV-BIND.")
    (apply-w (reg16 reg16 count) "Wide APPLY.")
    (tail-apply-w (reg16 reg16 count) "Wide TAIL-APPLY.")
    (mv-call-w (reg16 reg16 count) "Wide MV-CALL.")
    (tail-mv-call-w (reg16 reg16 count) "Wide TAIL-MV-CALL.")
    (call-prim-w (prim reg16 count) "Wide CALL-PRIM.")
    (protect-w (reg16 jump32) "Wide PROTECT.")

    ;; Structures. An instance of a structure also counts as an instance
    ;; of every structure it includes.
    (struct-ref (const count)
     "acc := slot count of acc, an instance of the structure named by the symbol constant whose
layout allows that slot; else trap STRUCTURE-TYPE-ERROR.")
    (struct-set (reg const count)
     "Store acc in slot count of the instance in register, checked as STRUCT-REF checks acc.")
    (struct-typep (const)
     "acc := T if acc is an instance of the structure named by the symbol constant, else NIL.")

    ;; Superinstructions: common sequences of the instructions above.
    (stld (reg reg) "First register := acc, then acc := second register: STA, then LDA.")

    ;; Wide forms of instructions that name a constant, for templates with more
    ;; than 256 constants.
    (lda-special-w (const16) "Wide LDA-SPECIAL.")
    (sta-special-w (const16) "Wide STA-SPECIAL.")
    (lda-function-w (const16) "Wide LDA-FUNCTION.")
    (bind-w (const16) "Wide BIND.")
    (struct-ref-w (const16 count) "Wide STRUCT-REF.")
    (struct-set-w (reg16 const16 count) "Wide STRUCT-SET.")
    (struct-typep-w (const16) "Wide STRUCT-TYPEP.")

    ;; Narrow pairs keep their operands in instruction order: LD-LESS a b
    ;; tests (< b a), and LD-AREF1 i v reads (aref v i). A generic handler
    ;; returns to the instruction after the pair.
    (ld-car (reg) "LDA then CAR.")
    (ld-cdr (reg) "LDA then CDR.")
    (ld-return (reg) "LDA then RETURN.")
    (ld-type (reg class) "LDA then TYPEP-CLASS.")
    (ld-less (reg reg) "LDA then LESS.")
    (ld-less-eq (reg reg) "LDA then LESS-EQ.")
    (ld-addi (reg imm8) "LDA then ADD-FIXNUM.")
    (ld-add (reg reg) "LDA then ADD.")
    (ld-aref1 (reg reg) "LDA of the index then AREF1 of the vector.")
    (store-jump (reg jump8) "STA then JUMP, polling on a back edge.")
    (debug-entry (const)
     "Like ENTRY, but store the original argument list just after the parameter registers.")

    ;; Register transfers in small frames. Keep the sixteen stores consecutive.
    (move4 (regs4) "MOVE between two of the first sixteen registers.")
    (stld4 (regs4) "STLD with two of the first sixteen registers.")
    (sta-0 () "Register 0 := acc.")
    (sta-1 () "Register 1 := acc.")
    (sta-2 () "Register 2 := acc.")
    (sta-3 () "Register 3 := acc.")
    (sta-4 () "Register 4 := acc.")
    (sta-5 () "Register 5 := acc.")
    (sta-6 () "Register 6 := acc.")
    (sta-7 () "Register 7 := acc.")
    (sta-8 () "Register 8 := acc.")
    (sta-9 () "Register 9 := acc.")
    (sta-10 () "Register 10 := acc.")
    (sta-11 () "Register 11 := acc.")
    (sta-12 () "Register 12 := acc.")
    (sta-13 () "Register 13 := acc.")
    (sta-14 () "Register 14 := acc.")
    (sta-15 () "Register 15 := acc.")

    ;; Global variables (DEFGLOBAL): never dynamically bound, so accessed
    ;; directly in the symbol's value slot without checking TLS.
    (lda-global (const) "acc := global value of the symbol constant. Trap UNBOUND-VARIABLE if unbound.")
    (sta-global (const) "Store acc in the global value slot of the symbol constant.")
    (lda-global-w (const16) "Wide LDA-GLOBAL.")
    (sta-global-w (const16) "Wide STA-GLOBAL.")

    (negate () "acc := -acc, reversing the sign of a floating-point zero.")
    (sub-from-zero () "acc := 0 - acc, giving positive zero for either floating-point zero.")

    ;; Wide branches widen only the displacement, not the register.
    (jump-if-nil-w (jump32) "Wide JUMP-IF-NIL.")
    (jump-if-not-nil-w (jump32) "Wide JUMP-IF-NOT-NIL.")
    (jump-if-eq-w (reg jump32) "Wide JUMP-IF-EQ.")
    (jump-if-not-eq-w (reg jump32) "Wide JUMP-IF-NOT-EQ.")
    (jump-if-unbound-w (reg jump32) "Wide JUMP-IF-UNBOUND.")
    (store-jump-w (reg jump32) "Wide STORE-JUMP.")

    ;; A row of equal-width jumps lets the VM index the table directly
    ;; without making SWITCH a variable-length instruction.
    (switch (const16 count16)
     "Select one of the following count jumps, all JUMP or all JUMP-W, by acc.
On a miss continue past them. The constant is the lowest fixnum or character,
or #(structurep slots key...) for symbols or structure names in clause
order. SLOTS holds a power of two one-based key indices (zero if empty),
then one zero-based jump index per key. Elements are bytes up to 255 keys,
then u16. Probe linearly by name hash; take the earliest matching arm.")

    ;; Typed operations have the semantics of their ordinary counterparts,
    ;; including their traps and their tagged inputs and results. The type
    ;; selects a fast path, not a promise about a handler's return value.
    (add-fx (reg) "ADD of fixnums, promoting on overflow.")
    (sub-fx (reg) "SUB of fixnums, promoting on overflow.")
    (mul-fx (reg) "MUL of fixnums, promoting on overflow.")
    (ld-add-fx (reg reg) "LDA then ADD-FX.")

    ;; Keep each precision's six arithmetic instructions consecutive.
    ;; RIGHT puts the register on the right, preserving the operand order
    ;; when the preceding expression has left the left operand in acc.
    (add-f64 (reg) "ADD of double-floats.")
    (sub-f64 (reg) "SUB of double-floats.")
    (mul-f64 (reg) "MUL of double-floats.")
    (add-right-f64 (reg) "Double-float addition: acc := acc + register.")
    (sub-right-f64 (reg) "Double-float subtraction: acc := acc - register.")
    (mul-right-f64 (reg) "Double-float multiplication: acc := acc * register.")
    (ld-add-f64 (reg reg) "LDA then ADD-F64.")
    (aref1-f64 (reg) "AREF1 of a double-float vector.")
    (ld-aref1-f64 (reg reg) "LDA then AREF1-F64.")

    (add-f32 (reg) "ADD of single-floats.")
    (sub-f32 (reg) "SUB of single-floats.")
    (mul-f32 (reg) "MUL of single-floats.")
    (add-right-f32 (reg) "Single-float addition: acc := acc + register.")
    (sub-right-f32 (reg) "Single-float subtraction: acc := acc - register.")
    (mul-right-f32 (reg) "Single-float multiplication: acc := acc * register.")
    (ld-add-f32 (reg reg) "LDA then ADD-F32.")
    (aref1-f32 (reg) "AREF1 of a single-float vector.")
    (ld-aref1-f32 (reg reg) "LDA then AREF1-F32.")

    ;; One instruction per operation; CLASS selects S64 or U64. The
    ;; arithmetic is exact, not arithmetic modulo the size of a word.
    (add-word (reg class) "ADD of machine integers, promoting on overflow.")
    (sub-word (reg class) "SUB of machine integers, promoting on overflow.")
    (mul-word (reg class) "MUL of machine integers, promoting on overflow.")
    (logand-word (reg class) "LOGAND of machine integers.")
    (logior-word (reg class) "LOGIOR of machine integers.")
    (logxor-word (reg class) "LOGXOR of machine integers.")
    (stld-arg (reg reg) "STLD into a temporary used only as the left operand after the next AREF1."))
  "Instructions, as (name operands doc). An opcode's number is its position.")

;;;; Traps

(defparameter *traps*
  '((type-error (datum class) "An operand is not of the expected type class.")
    (wrong-argument-count (function count) "A function received the wrong number of arguments.")
    (undefined-function (name) "A global function is undefined.")
    (unbound-variable (symbol) "A special variable is unbound.")
    (odd-keyword-arguments (function) "An odd number of keyword arguments.")
    (unknown-keyword-argument (function keyword) "A keyword argument not accepted by the function.")
    (invalid-exit (token) "An exit to an exit point that is no longer established.")
    (control-stack-exhausted () "The register stack or control stack is full.")
    (heap-exhausted (bytes) "An allocation failed.")
    (not-a-function (object) "A call of something that is not a function.")
    (index-out-of-bounds (object index limit)
     "INDEX is not an index of OBJECT, whose indices are below LIMIT.")
    (division-by-zero (operation a b) "Division by zero.")
    (floating-point-overflow (operation a b) "A float operation overflowed.")
    (floating-point-invalid-operation (operation a b) "A float operation was invalid.")
    (generic-add (a b) "Slow path for ADD and ADD-FIXNUM.")
    (generic-sub (a b) "Slow path for SUB and SUB-FROM-ZERO.")
    (generic-mul (a b) "Slow path for MUL.")
    (generic-less (a b) "Slow path for LESS.")
    (generic-greater (a b) "Slow path for GREATER.")
    (generic-less-eq (a b) "Slow path for LESS-EQ.")
    (generic-greater-eq (a b) "Slow path for GREATER-EQ.")
    (generic-num-eq (a b) "Slow path for NUM-EQ.")
    (interrupt (ctrl-c)
     "An interrupt is pending at a safepoint. CTRL-C is T if Ctrl-C was among its causes, and NIL
if only INTERRUPT-THREAD was.")
    (finalizers-pending () "Finalizers are queued and should run.")
    (generic-arithmetic (operation a b)
     "An arithmetic instruction other than those above on operands that its fast path does
not handle. OPERATION is the opcode as a fixnum.")
    (element-type-error (datum array) "A value stored in a specialized array is not of its element type.")
    (special-variables-exhausted (symbol)
     "BIND could not give SYMBOL a thread-local index: 65535 special variables have been bound, or
memory ran out. The handler must not return.")
    (foreign-value-error (value type)
     "VALUE cannot be stored or passed as the FOREIGN-TYPE- TYPE: it is not of that type or is out
of its range, or it is a foreign pointer whose address is 0 that memory is accessed through.")
    (unsupported-foreign-type (type)
     "TYPE, the type of a foreign memory access or the signature of a foreign function, cannot be
used: it names no foreign type, has VOID other than as a result, or is a signature that a VM
without libffi cannot call.")
    (too-many-values (list)
     "VALUES-LIST of LIST, which has MULTIPLE-VALUES-LIMIT conses or more: more values than can be
returned.")
    (structure-type-error (datum name)
     "STRUCT-REF or STRUCT-SET of DATUM, which is not an instance of the structure NAME or whose
layout does not allow the slot.")
    (too-many-arguments (function list)
     "APPLY or TAIL-APPLY of FUNCTION to LIST, which is circular or has so many elements that
there would be CALL-ARGUMENTS-LIMIT arguments or more.")
    (bind-global-variable (symbol)
     "BIND attempted to dynamically bind SYMBOL, a global variable (DEFGLOBAL). The handler must not
return.")
    (generic-negate (number) "Slow path for NEGATE.")
    (foreign-thread (function)
                    "C called the callback of FUNCTION on a thread that it made. The call has the callback's
arguments after FUNCTION; C gets its value, or zero if it has none. FUNCTION is NIL when such a
thread ends."))
  "Traps, as (name arguments doc). A trap calls the function at the trap's
number in the trap vector (root TRAP-VECTOR) with the arguments, as an
ordinary Lisp call; its value becomes acc and execution continues after the
trapping instruction. If the trap vector or its entry is NIL, as early in
cold init, the VM prints the trap and exits.")

;;;; Primitives

(defparameter *primitives*
  '((write-bytes (fd object start end)
     "Write bytes START to END of a string or u8-vector to descriptor FD.
Return the number written.")
    (read-bytes (fd object start end)
     "Read up to END - START bytes into a u8-vector from descriptor FD. Return the number
read, 0 at end of file, or NIL if an interrupt came first.")
    (exit (code) "Exit the process with the fixnum status code.")
    (gc (full) "Collect garbage; with FULL true, also the image. Return NIL.")
    (integer-add (a b)
     "Add two integers, returning a normalized integer. Numeric primitive arithmetic
traps identify the operation by -(1 + primitive-number), unlike opcode traps.
Primitives do not change the multiple values.")
    (integer-subtract (a b) "Subtract integer B from integer A.")
    (integer-multiply (a b) "Multiply two integers.")
    (integer-truncate (a b)
     "Return a fresh cons (quotient . remainder) from truncating integer A / B
toward zero. The remainder is zero or has A's sign. Trap DIVISION-BY-ZERO if B is zero.")
    (integer-negate (integer) "Negate an integer.")
    (integer-compare (a b) "Compare two integers, returning the fixnum -1, 0, or 1.")
    (integer-logand (a b) "Return the bitwise AND of two integers.")
    (integer-logior (a b) "Return the bitwise inclusive OR of two integers.")
    (integer-logxor (a b) "Return the bitwise exclusive OR of two integers.")
    (integer-lognot (integer) "Return the bitwise complement of an integer.")
    (integer-ash (integer count)
     "Arithmetically shift INTEGER by integer COUNT, left if positive and right
if negative. Unrepresentably large nonzero left shifts trap HEAP-EXHAUSTED.")
    (integer-length (integer) "Return CL:INTEGER-LENGTH of an integer, as a fixnum.")
    (integer-logcount (integer) "Return CL:LOGCOUNT of an integer, as a fixnum.")
    (integer-to-double (integer)
     "Convert an integer to a canonical double-float, rounded to nearest, ties to
even. Overflow obeys the thread's float trap mask.")
    (integer-to-single (integer)
     "Convert an integer directly to a single-float, rounded to nearest, ties to
even, without double rounding. Overflow obeys the thread's float trap mask.")
    (float-to-integer (float)
     "Truncate a single- or double-float to an integer. Nonfinite inputs always
trap FLOATING-POINT-INVALID-OPERATION, even if float traps are masked.")
    (double-bits (double) "Return a double-float's exact bits as an unsigned 64-bit integer.")
    (bits-double (bits)
     "Return the canonical double-float with unsigned 64-bit integer BITS,
preserving zeros and NaN payloads. Out-of-range bits trap TYPE-ERROR.")
    (single-bits (single) "Return a single-float's exact bits as an unsigned 32-bit fixnum.")
    (bits-single (bits)
     "Return the single-float with unsigned 32-bit integer BITS, preserving zeros
and NaN payloads. Out-of-range bits trap TYPE-ERROR.")
    (float-decode (float)
     "Return #(significand exponent sign) for INTEGER-DECODE-FLOAT of a finite
single- or double-float; all entries are fixnums. Sign is -1 or 1, including
signed zero. Zero has significand and exponent 0; subnormal significands are
not normalized. Nonfinite inputs always trap FLOATING-POINT-INVALID-OPERATION.")
    (float-add (a b)
     "Add two floats. Float arithmetic and libm primitives accept single- and
double-floats, return single if all float arguments are single, otherwise
double, and obey the thread's overflow, invalid, and division-by-zero trap
mask. Quiet NaNs propagate without trapping. Numeric trap operations are
-(1 + primitive-number); unary traps use fixnum 0 as their second operand.")
    (float-subtract (a b) "Subtract float B from float A.")
    (float-multiply (a b) "Multiply two floats.")
    (float-divide (a b) "Divide float A by float B.")
    (float-sqrt (float) "Return the real square root of FLOAT.")
    (float-exp (float) "Return the exponential of FLOAT.")
    (float-log (float) "Return the real natural logarithm of FLOAT.")
    (float-sin (float) "Return the sine of FLOAT, in radians.")
    (float-cos (float) "Return the cosine of FLOAT, in radians.")
    (float-tan (float) "Return the tangent of FLOAT, in radians.")
    (float-asin (float) "Return the real arcsine of FLOAT, in radians.")
    (float-acos (float) "Return the real arccosine of FLOAT, in radians.")
    (float-atan2 (y x) "Return the two-argument arctangent of floats Y and X, in radians.")
    (float-sinh (float) "Return the hyperbolic sine of FLOAT.")
    (float-cosh (float) "Return the hyperbolic cosine of FLOAT.")
    (float-tanh (float) "Return the hyperbolic tangent of FLOAT.")
    (float-asinh (float) "Return the inverse hyperbolic sine of FLOAT.")
    (float-acosh (float) "Return the real inverse hyperbolic cosine of FLOAT.")
    (float-atanh (float) "Return the real inverse hyperbolic tangent of FLOAT.")
    (float-pow (base power) "Return float BASE raised to float POWER in the real domain.")
    (float-floor (float) "Round FLOAT down, returning an integer-valued float.")
    (float-ceiling (float) "Round FLOAT up, returning an integer-valued float.")
    (float-scale (float exponent)
     "Multiply FLOAT by 2 raised to integer EXPONENT, rounding once in FLOAT's
format. Underflow is masked; overflow obeys the thread's float trap mask.")
    (float-to-double (float) "Coerce a single- or double-float to a canonical double-float.")
    (float-to-single (float)
     "Coerce a single- or double-float to single, rounded to nearest, ties to even,
including subnormals. Overflow obeys the thread's float trap mask.")
    (float-classify (float)
     "Return a fixnum category: 0 zero, 1 subnormal, 2 normal, 3 infinity, 4 NaN;
add 8 if the sign bit is set. Classification does not signal float exceptions.")
    (save-image (path function)
     "Write the objects reachable from the roots to an image file named by the string PATH,
with FUNCTION as its initial function, and exit with status 0. Return -1 if the image
cannot be written.")
    (relocation-counter ()
     "Return the relocation counter, a fixnum that changes when objects move.")
    (make-template (name frame-size constants bytecode) "A new template with the constants of the simple vector and the bytes of the u8-vector.")
    (root (index) "Return image root number INDEX.")
    (set-root (index value) "Set image root number INDEX to VALUE and return VALUE.")
    (address (object)
     "Return the word of OBJECT shifted right by 3, a fixnum that identifies a pointer by its
address, which is stable until the image is saved or relocated.")
    (string-from-bytes (object start end)
     "Return a new string whose UTF-8 encoding is bytes START to END of the u8-vector or
string OBJECT, which must be valid WTF-8. END can be NIL for the end of a string.")
    (make-weak-vector (length weakness)
     "Return a new weak vector of LENGTH elements, all NIL, of the weakness kind WEAKNESS,
one of the WEAKNESS- constants.")
    (os-open (path flags)
     "Open the file named by the string PATH as the OPEN- FLAGS say, and return its descriptor.
The OS- primitives return a negative fixnum error code if they fail.")
    (os-close (fd) "Close the descriptor FD and return 0.")
    (os-seek (fd offset whence)
     "Move FD's position to OFFSET from the start (WHENCE 0), the current position (1), or the
end (2), and return the new position.")
    (os-file-size (fd) "Return the size in bytes of the file open as FD.")
    (os-terminal-p (fd) "Return T if FD is a terminal, else NIL.")
    (os-stat (path)
     "Return #(kind size write-date) for the file PATH, where kind is 0 for a file, 1 for a
directory, and 2 otherwise, and the write date is a universal time; NIL if there is none.")
    (os-delete-file (path) "Delete the file PATH and return 0.")
    (os-rename-file (from to) "Rename the file FROM to TO, replacing any file TO, and return 0.")
    (os-make-directory (path) "Make the directory PATH and return 0.")
    (os-delete-directory (path) "Delete the empty directory PATH and return 0.")
    (os-delete-tree (path)
     "Delete the directory PATH and everything in it, and return 0. A symbolic link, or on Windows
a junction or other reparse point, in the tree is deleted, never what it points to; PATH itself
must be a directory, not a link to one.")
    (os-list-directory (path)
     "Return a simple vector of the names in the directory PATH, other than . and ..; NIL if
there is no such directory.")
    (os-current-directory (path)
     "With PATH NIL, return the current directory; else make PATH current and return 0.")
    (os-truename (path) "Return the absolute name of the existing file PATH, with links resolved.")
    (os-universal-time () "Return the current time as a universal time.")
    (os-real-time () "Return the time in microseconds from an arbitrary start, never decreasing.")
    (os-run-time () "Return the processor time used by the process, in microseconds.")
    (os-sleep (microseconds) "Sleep for MICROSECONDS, or until an interrupt, and return 0.")
    (os-getenv (name) "Return the value of the environment variable NAME, or NIL.")
    (os-setenv (name value)
     "Set the environment variable NAME to the string VALUE, or remove it if VALUE is NIL, and
return 0.")
    (os-command-line () "Return the command-line arguments as a simple vector of strings.")
    (os-machine-info ()
     "Return #(os architecture host-name) as strings, such as #(\"linux\" \"x86-64\" \"box\").")
    (os-error-message (code) "Return a string describing the error CODE.")
    (fill-vector (vector item start end)
     "Store ITEM in elements START to END of a simple vector, string, or specialized vector,
and return the vector.")
    (replace-vector (target target-start source source-start source-end)
     "Copy elements SOURCE-START to SOURCE-END of SOURCE to TARGET from TARGET-START, as if
through a temporary vector, and return TARGET. Each is a simple vector, string, or
specialized vector, of any kind.")
    (float-complex (real imag)
     "Make a complex with raw float components. Both arguments must be floats;
the result has single components if both are single, otherwise double.")
    (complex-part (complex index)
     "Return component INDEX (0 real, 1 imaginary) of any complex representation
as a tagged Lisp value, preserving the component's exact float bits.")
    (os-spawn (program environment directory search input output error group)
     "Start a process running PROGRAM, a simple vector of strings whose first names the program,
which is looked for in PATH if SEARCH is true, or a string, a command for the system's shell, in
the directory DIRECTORY, or the current one if it is NIL. ENVIRONMENT is a simple vector of
NAME=VALUE strings, the whole environment of the process, or NIL for the VM's own. Each of
INPUT, OUTPUT, and ERROR is NIL to share the VM's stream, T for a new pipe, a descriptor, or
SPAWN-NULL; ERROR may also be SPAWN-OUTPUT. If GROUP is true, the process leads a new process
group. Return #(pid input output error), with the VM's
descriptor for each pipe and NIL for the rest, or NIL if there is no such program.")
    (os-wait (pid block)
     "Return the exit status of process PID, which OS-SPAWN started, waiting for it to exit if
BLOCK is true: its exit code, or 256 plus the signal that ended it. Return NIL if it has not
exited, or if an interrupt came first.")
    (os-kill (pid signal)
     "Send the signal numbered SIGNAL to process PID and return 0. On Windows, any signal ends the
process, with exit status 256 plus SIGNAL.")
    (os-socket (family datagram)
     "Return the descriptor of a new TCP socket, or with DATAGRAM true a UDP socket, for IPv4 if
FAMILY is 4 or IPv6 if it is 6. A socket's address is a u8-vector of 4 or 16 bytes and a port.")
    (os-bind (fd address port)
     "Give socket FD the ADDRESS and PORT, where port 0 picks a free one, and return 0.")
    (os-listen (fd backlog) "Make socket FD accept connections, BACKLOG of them waiting, and return 0.")
    (os-connect (fd address port) "Connect socket FD to ADDRESS and PORT, and return 0.")
    (os-accept (fd)
     "Return the descriptor of a new socket for the next connection to socket FD, or NIL if an
interrupt came first.")
    (os-socket-address (fd peer)
     "Return #(address port) of socket FD, or with PEER true, of the socket connected to it.")
    (os-send-to (fd object start end address port)
     "Send bytes START to END of a string or u8-vector from socket FD as a datagram to ADDRESS and
PORT, or on a connected socket if ADDRESS and PORT are both NIL, and return the number sent.")
    (os-receive-from (fd object start end)
     "Receive a datagram on socket FD into bytes START to END of a u8-vector. Return #(count
address port) with the sender's address, or NIL if an interrupt came first.")
    (os-lookup (host)
     "Return a simple vector of the addresses of the host named by the string HOST, NIL if there
are none, or a negative error code.")
    (os-poll (fds timeout)
     "Wait until a descriptor in the simple vector FDS can be read without blocking, or for TIMEOUT
microseconds unless it is NIL. Return a simple vector of T for each one that can and NIL for the
others, or NIL if an interrupt came first. On Windows, the descriptors must be sockets.")
    (os-socket-option (fd option value)
     "Set the SOCKET- OPTION of socket FD to VALUE (boolean for flag options, nonnegative fixnum
or NIL for timeout/buffer options), and return 0.")
    (os-shutdown (fd direction)
     "Stop receiving (DIRECTION 0), sending (1), or both (2) on socket FD, and return 0.")
    (os-local-time-zone (universal-time)
     "Return #(seconds-west dst-p) for the local time zone at UNIVERSAL-TIME: how many seconds
local time was behind UTC then, counting daylight saving time, and whether daylight saving time
was in effect.")
    (symbol-value (symbol)
     "Return SYMBOL's value in the current thread: its innermost binding there, or else its global
value. Return the unbound marker if it has none.")
    (set-symbol-value (symbol value)
     "Set SYMBOL's value in the current thread, its innermost binding there or else its global
value, to VALUE, and return VALUE.")
    (cold-bytes (offset count)
     "Return a new u8-vector of the COUNT bytes of the image's cold section from OFFSET, or as
many as there are, or NIL if OFFSET is not before its end.")
    (frames (start count)
     "Return a simple vector of up to COUNT frames of the register stack, outward from frame
START, where frame 0 is the one that calls this primitive and the VM's base frame is not
one: for each, its function and the fixnum byte offset in that function's code of the
instruction after the one it is running.")
    (make-thread (function)
     "Start a thread that calls FUNCTION with no arguments, and return its id, a fixnum, or a
negative error code. JOIN-THREAD releases the thread once it is done.")
    (join-thread (id)
     "Wait for thread ID to finish, release it, and return T; NIL if there is no such thread to
join.")
    (current-thread () "Return the id of the current thread.")
    (thread-yield () "Let other threads run, and return NIL.")
    (interrupt-thread (id)
     "Make thread ID take an INTERRUPT trap at its next safepoint at cleanup depth 0, ending a PARK
that it waits in at that depth, and return T; NIL if there is no such thread.")
    (park (object index expected timeout)
     "Wait while word INDEX of OBJECT, numbered as OBJECT-REF numbers them, is EQ to EXPECTED,
until UNPARK of that word, an interrupt at cleanup depth 0, or TIMEOUT microseconds unless it is
NIL. Return NIL if the time ran out, else T, which can also happen for no reason.")
    (unpark (object index) "Wake the threads that PARK waits in for word INDEX of OBJECT, and return NIL.")
    (compare-and-swap (object index old new)
     "If word INDEX of OBJECT, numbered as OBJECT-REF numbers them, is EQ to OLD, set it to NEW,
atomically. Return the word's previous value, which is OLD if the word was set.")
    (cas-symbol-value (symbol old new)
     "Compare and swap SYMBOL's value in the current thread, its innermost binding there or else
its global value, as COMPARE-AND-SWAP does.")
    (atomic-add (object index delta)
     "Add the fixnum DELTA to the fixnum in word INDEX of OBJECT atomically, wrapping around if
the sum is not a fixnum, and return the sum.")
    (memory-barrier ()
     "Make every memory access before it come before every one after it, for every thread, and
return NIL.")
    (write-image (path function flags control-stack-size)
     "Write an image as SAVE-IMAGE does, with FLAGS a sum of IMAGE- flags, whose main thread gets
a control stack of the fixnum CONTROL-STACK-SIZE megabytes, or the VM's default if it is 0, and
return 0, or a negative error code, instead of exiting.")
    (os-executable-path ()
     "Return the absolute name of the running VM's file, or a negative error code.")
    (os-process-id () "Return the id of the VM's process.")
    (image-arguments ()
     "Return a simple vector of the program's command-line arguments: those after the VM's
options and the world's name, if one is given, or all of them after the VM's name if the image
is an application's in the VM's file.")
    (os-make-executable (path)
     "Let the file named by PATH run as a program, and return 0, or a negative error code.")
    (heap-statistics ()
     "Return a new simple vector of the bytes allocated since the last collection, the bytes
allocated in all, the bytes that the last collection found live, the number of collections,
the microseconds spent collecting in all, and the bytes of memory the heap holds.")
    (replace-bytes (target target-start source source-start source-end)
     "Copy bytes SOURCE-START to SOURCE-END of SOURCE, the UTF-8 encoding of a string or a
u8-vector, to the u8-vector TARGET from TARGET-START, as memmove does, and return TARGET.")
    (foreign-library-open (path)
     "Open the shared library named by the string PATH, or the program itself if PATH is NIL,
and return a foreign pointer to it, or a string that says why it cannot be opened.")
    (foreign-library-symbol (library name)
     "Return a foreign pointer to the symbol of LIBRARY named by the string NAME, or NIL.
If LIBRARY is NIL, search only the VM's built-in symbols.")
    (foreign-library-close (library) "Close LIBRARY, and return T, or NIL if it cannot be closed.")
    (make-foreign-pointer (address) "Return a new foreign pointer to the integer ADDRESS.")
    (foreign-pointer-address (pointer) "Return the address of the foreign POINTER, an integer.")
    (foreign-ref (pointer offset type)
     "Return the value of the FOREIGN-TYPE- TYPE at OFFSET bytes from the foreign POINTER.")
    (foreign-set (pointer offset type value)
     "Store VALUE as the FOREIGN-TYPE- TYPE at OFFSET bytes from the foreign POINTER, and return
VALUE.")
    (foreign-alloc (bytes)
     "Return a foreign pointer to BYTES bytes of new foreign memory, or NIL if there is none.")
    (foreign-free (pointer) "Free the foreign memory that FOREIGN-ALLOC gave, and return NIL.")
    (vector-data-pointer (vector)
     "Return a foreign pointer to the data of a simple specialized vector or the
NUL-terminated UTF-8 bytes of a simple string. The pointer does not keep VECTOR alive.")
    (foreign-call (function signature arguments)
     "Call the foreign FUNCTION with the simple vector of ARGUMENTS, as SIGNATURE, a u8-vector of
the FOREIGN-TYPE- result type and argument types, says, and return its result, NIL for VOID.")
    (foreign-callback (function signature)
     "Return a foreign pointer to a foreign function, with SIGNATURE as FOREIGN-CALL takes it,
that calls FUNCTION, or NIL if the VM has no libffi.")
    (float-traps (mask)
     "Return the current thread's mask of the float traps that are enabled, of the FLOAT-TRAP- bits,
and make MASK the mask, unless MASK is NIL.")
    (cleanup-depth () "Return the current thread's cleanup depth.")
    (set-cleanup-depth (depth)
     "Make the fixnum DEPTH, at least 0, the current thread's cleanup depth, and return DEPTH.")
    (run-world (path fd arguments control-stack-size start)
     "Check the world file open on FD, or if FD is NIL, the file named by the string PATH or
PATH with .mir added. Return NIL if this VM can run it, or a string that says why not, leaving
FD open at its original position. If START is true and the world can run, instead of returning,
take ownership of the file, use PATH for its name on the command line, unload the image, and call
the initial function of the new world, whose program arguments are the strings of the simple
vector ARGUMENTS, with a control stack of the fixnum CONTROL-STACK-SIZE megabytes, or the
world's own if it is NIL. Only the main thread, with no other thread running, can do this.")
    (sha256 (object start end)
     "Return a new u8-vector of the 32 bytes of the SHA-256 digest of bytes START to END of a
u8-vector or of the UTF-8 encoding of a string.")
    (weaken-from-roots (object)
     "Clear the entries of weak vectors for the objects that the image's roots, with OBJECT in
place of root INITIAL-FUNCTION, do not reach, as a full collection would if the threads were not
roots, but leave weak pointers alone; then collect garbage as GC does with FULL true. Return T,
or NIL, having done nothing, if memory ran out. Stripping calls it, so that a saved program keeps
no symbol that only the program that saves it refers to.")
    (os-replace-file (from to)
     "Rename the file FROM to TO, replacing the file TO, and give FROM the permissions of TO,
and its owner where the process can; and return 0.")
    (bit-boole (table result a b count)
     "Store in the first COUNT bits of the bit vector RESULT the bits that the fixnum TABLE makes
of those of the bit vectors A and B: bit 2a+b of TABLE for bits a and b. Return RESULT.")
    (ffi-info ()
     "Return a simple vector of four fixnums describing this VM's FFI: capability bits
(FFI-CAP-LIBFFI, FFI-CAP-DYNAMIC-LOADING), sizeof(long), sizeof(wchar_t), and 1 if C char is
signed or 0 otherwise.")
    (foreign-call-var (function signature fixed-count arguments)
     "Call the variadic foreign FUNCTION with the simple vector of ARGUMENTS, as SIGNATURE, a
u8-vector of the FOREIGN-TYPE- result type and argument types, says, with FIXED-COUNT fixed
arguments and the rest variadic, and return its result, NIL for VOID.")
    (foreign-last-error (value)
     "Return the current thread's OS error code (errno on POSIX, GetLastError on Windows) saved by
the most recent FOREIGN-CALL or FOREIGN-CALL-VAR. If VALUE is not NIL, set both the saved code and
the thread's OS error code to the fixnum VALUE first.")
    (foreign-call-struct (function signature fixed-count arguments result-buffer)
     "Call the foreign FUNCTION using a SIGNATURE simple vector of foreign type descriptors (each a
FOREIGN-TYPE- fixnum or a non-empty simple vector of field descriptors for a C struct), optional
FIXED-COUNT fixnum for variadic calls or NIL, simple vector ARGUMENTS (Lisp values for scalars,
non-null foreign pointers for structs), and RESULT-BUFFER (a non-null foreign pointer if the return
type is a struct, or NIL otherwise). Return the result, NIL for VOID, or RESULT-BUFFER for a struct
return. Requires libffi.")
    (os-connect-timeout (fd address port timeout)
     "Connect socket FD to ADDRESS and PORT, waiting at most TIMEOUT microseconds unless it is NIL,
and return 0, NIL if interrupted, or a negative error code. When ADDRESS is NIL, resume waiting on
an already-initiated connect on FD.")
    (os-get-socket-option (fd option)
     "Return the value of the SOCKET- OPTION of socket FD (0 or 1 for flag options, microseconds
for timeouts, bytes for buffer sizes), or a negative error code.")
    (os-reverse-lookup (address)
     "Return the host name for the 4- or 16-byte u8-vector ADDRESS, or a negative error code.")
    (os-socket-error-kind (code)
     "Return the SOCKET-ERROR- kind of the negative OS error CODE.")
    (os-accept-nonblocking (fd)
     "Accept the next connection on listening socket FD without blocking, returning its descriptor,
NIL if interrupted, or a negative error code (such as EAGAIN/WSAEWOULDBLOCK if none is waiting).")
    (thread-frames (buffer depth)
     "Stop the world and write into the simple vector BUFFER, for each other thread with a Lisp
stack, its id, T if in the system or NIL otherwise, a frame count, the template last saved
at the time of the request (possibly stale), the microseconds from request to poll, and
one template and byte offset pair per frame as in FRAMES, innermost first. A thread that
did not stop at a poll gives NIL and 0 for the request. Negate the count if the positive
fixnum DEPTH cut the stack short. Return the number of words written, or NIL if the buffer
was too small, in which case discard its contents.")
    (park-precise (object index expected timeout)
     "Like PARK, but use a high-resolution timer for finite waits. Return a negative OS error
code if the timer cannot be used. UNPARK wakes both kinds of waiters.")
    (frame-catches ()
     "Return pairs of caller-relative frame index and active catch tag, innermost first,
as a simple vector. Exclude catches beyond a foreign callback boundary.")
    (symbol-global-p (symbol)
     "Return T if SYMBOL has the global flag set, else NIL.")
    (set-symbol-global (symbol flag)
     "Set SYMBOL's global flag if FLAG is true and SYMBOL has no thread-local index, returning T if
set or NIL if SYMBOL already has a thread-local index; or clear the global flag and return NIL if
FLAG is NIL.")
    (os-random-bytes (object start end)
     "Fill bytes START to END of the u8-vector OBJECT with cryptographically strong random bytes
from the operating system, and return 0, or a negative error code.")
    (os-environ ()
     "Return a simple vector of NAME=VALUE strings of the process environment, or a negative error code.")
    (os-unix-time-microseconds ()
     "Return the current Unix time in microseconds since 1970 began, GMT.")
    (os-term-enable-raw ()
     "Save the current terminal mode and enable raw virtual-terminal mode on standard input and output,
installing a SIGWINCH resize watcher on POSIX. Return 0, or a negative error code.")
    (os-term-disable-raw ()
     "Restore the terminal mode saved by OS-TERM-ENABLE-RAW and clean up its resize watcher. Return 0,
or a negative error code.")
    (os-term-size ()
     "Return #(rows cols) for the current terminal size in character cells, or NIL if not a terminal.")
    (os-term-read (object start end timeout)
     "Wait up to TIMEOUT microseconds (NIL to wait indefinitely, 0 to poll) for raw terminal input into
bytes START to END of the u8-vector OBJECT. Return a positive fixnum byte count on data, 0 on EOF,
NIL on timeout, T on terminal resize, a cons on interrupt, or a negative OS error code.")
    (compare-bytes (a a-start a-end b b-start b-end)
                   "Compare bytes A-START to A-END of string or u8-vector A against bytes B-START to B-END of
string or u8-vector B lexicographically as unsigned bytes. Return 0 if equal, -(k + 1) if A < B
at relative byte offset k, or +(k + 1) if A > B at relative byte offset k. Here and in the other
primitives that read bytes, NIL as the end stands for all bytes.")
    (name-hash (object start end)
               "Return the 32-bit hash of bytes START to END of the string or u8-vector OBJECT, as the header of
a symbol with that name holds it.")
    (clos-lookup-1 (cell builtins arg)
     "Look up ARG's current wrapper in the 1-key CLOS dispatch cache held in CELL; return the entry's value, T if ARG needs the Lisp wrapper fallback, or NIL.")
    (clos-lookup-2 (cell builtins arg1 arg2)
     "Look up ARG1 and ARG2's current wrappers in the 2-key CLOS dispatch cache held in CELL; return the entry's value, T if either argument needs the Lisp wrapper fallback, or NIL.")
    (os-install-file (from to)
     "Atomically install the file FROM at TO only if TO does not already exist, removing FROM on success and failing without modifying TO or FROM if TO exists; and return 0.")
    (os-open-temporary-file ()
     "Return a new temporary file descriptor open for reading and writing, or a negative error code.
The system removes the file when its last handle and mapping are gone.")
    ;; Both builds accept the same primitives. Without a JIT these all return NIL.
    (jit-available-p () "Return true if the running VM includes the JIT.")
    (jit-enabled-p () "Return true if this thread may enter native code.")
    (set-jit-enabled (enabled) "Enable or disable native execution in this VM. Return NIL.")
    (set-jit-inhibited (inhibited) "Set the thread's local JIT inhibition and return the old setting.")
    (jit-clear-cache () "Discard the shared native code and all threads' cached entries. Return NIL.")
    (jit-compiled-p (function) "Return true if a body or loop of FUNCTION has native code.")
    (jit-debug-info (function)
     "For NIL return #(blocks bytes compilations evictions thread-entries); for a function,
return #(body-p bytes loops bytecode-bytes rejection). See src/ext/jit.lisp.")
    (integer-gcd (a b)
     "Return the nonnegative greatest common divisor of two integers, zero if both are zero.")
    (os-socket-descriptor (fd)
     "Return the operating system's own descriptor of the socket FD, a non-negative integer: FD
itself on POSIX, the SOCKET on Windows; or a negative error code if FD is not an open socket.")
    (os-detach-socket (fd)
     "Forget the socket FD without closing it, as OS-CLOSE forgets a descriptor that it closes, and
return the operating system's own descriptor of it, as OS-SOCKET-DESCRIPTOR does: the caller
then owns that descriptor. Return a negative error code, having changed nothing, if FD is not an
open socket.")
    (rebase-image (bytes base)
     "Relocate the image in the u8-vector BYTES in place to preferred base BASE, a nonnegative
fixnum multiple of SEGMENT-ALIGNMENT, and return NIL, or a string describing why BYTES cannot be
rebased.")
    (gc-setting (which value)
     "Return the least number of bytes to allocate between collections if WHICH is 0, or that
number as a percentage of the live bytes, 0 if automatic, if WHICH is 1. Unless VALUE is NIL,
set it to the fixnum VALUE first.")
    (substring (string start end)
               "Return a new string of characters START to END, or to the last if END is NIL, of the simple
STRING.")
    (mapped-string (string map start end)
                   "Return a new string of the characters of the simple STRING, with those from START to END, or to
the last if END is NIL, in upper case if MAP is 1, in lower case if MAP is 2, or in reverse
order if MAP is 3.")
    (filled-string (length character)
                   "Return a new simple string of LENGTH characters, each CHARACTER.")
    (same-string-p (a b) "Return T if the simple strings A and B have the same characters, or NIL.")
    (encode-string (target target-start string start end)
                   "Copy the UTF-8 encoding of characters START to END, or to the last if END is NIL, of the simple
STRING to the u8-vector TARGET from TARGET-START, and return the index after it; or if it does not
fit, return minus the number of bytes it takes.")
    (compare-strings (a a-start a-end b b-start b-end folded)
                     "Compare characters A-START to A-END of the simple string A with characters B-START to B-END of
the simple string B, or their uppercase counterparts if FOLDED is true; NIL as the end stands
for the length. Return 0 if they are the same, -(k + 1) if those of A are less and the k-th from
A-START is the first that differs, or k + 1 if they are greater.")
    (folded-hash (string) "Return the hash for EQUALP of the simple STRING.")
    (count-characters (object start end)
                      "Return the number of characters whose encodings are bytes START to END of the string or
u8-vector OBJECT.")
    (search-string (a a-start a-end b b-start b-end folded from-end)
                   "Return the index, from B-START, of the first place in characters B-START to B-END of the simple
string B with characters A-START to A-END of the simple string A, or of the last if FROM-END is
true, or NIL if there is none. Compare uppercase counterparts if FOLDED is true. Either can be a
u8-vector, whose bytes stand for characters.")
    (find-in-table (table name hash)
                   "Return the symbol named by the simple string NAME, whose hash is HASH, in the symbol table
TABLE of a package, or 0.")
    (find-symbol (package name start end)
                 "Return the symbol accessible in PACKAGE whose name is bytes START to END of the string or
u8-vector NAME, or 0. SYMBOL-STATUS returns where it was.")
    (probe-string (vector index mask slot key)
                  "Return the word of VECTOR, the pairs of an EQUAL hash table with the index INDEX, that holds
the simple string KEY, searching from SLOT; or -1 minus the empty slot that ends the search; or
NIL if there is a key that is neither a string nor a symbol before that.")
    (concatenated-string (strings)
                         "Return a new string of the characters of the list of simple strings STRINGS, or NIL if it holds
anything else.")
    (integer-digits (integer base)
                    "Return a new string of the digits of INTEGER in BASE, from 2 to 36, with a minus sign if it is
negative; or NIL if it is longer than 3840 bits and BASE is not a power of two.")
    (reads-as-written (string quoted)
                      "Return true if STRING can be printed between double quotes as it is, if QUOTED is true;
or else if it is an ASCII letter in uppercase and then only such letters, digits, and
punctuation that the standard syntax reads as part of a symbol.")
    (divide-rationals (a b)
                      "Return the rational A / B if A, B and it are rationals with fixnum parts, or else NIL. B can be
zero, and A and B any objects.")
    (symbol-status ()
                   "Return where the last FIND-SYMBOL of this thread found its symbol: 0 nowhere, 1 among the
external symbols, 2 among the internal ones, or 3 in a package that the package uses.")
    (find-named (table name start end)
                "Return what the simple vector TABLE, pairs of a simple string and a value, holds for bytes START
to END of the string or u8-vector NAME, or NIL. The search starts at the hash of the name, modulo
the number of pairs, a power of two, and ends at NIL.")
    (string-from-elements (vector count)
                          "Return a new string of the first COUNT elements of the simple vector VECTOR, or NIL if one is
not a character.")
    (probe-table (table vector key)
                 "Return the word of VECTOR, the pairs of the hash table TABLE, that holds KEY; or a negative
fixnum if TABLE does not have KEY; or NIL if only Lisp code can tell.")
    (digits-end (string start end base)
                "Return the index of the first character of the simple string STRING from START on that is not a
digit in BASE, or END; or NIL if STRING is not ASCII.")
    (digits-integer (string start end base)
                    "Return the integer that the characters of the simple string STRING from START to END, digits in
BASE, denote; or NIL if STRING is not ASCII or there is another character. The time is quadratic.")
    (integer-hash (integer)
                  "Return a hash of INTEGER of 28 bits, which for a fixnum is its low bits.")
    (integer-field (integer size position)
                   "Return the SIZE bits of INTEGER from POSITION on, both nonnegative fixnums, as CL:LDB does.")
    (float-decimal (float)
                   "Return a cons of the string of the fewest decimal digits that read back as the magnitude of FLOAT,
which is finite and not zero, and the position of the decimal point in it.")
    (decimal-float (integer scale single-p)
                   "Return the double-float, or if SINGLE-P is true the single-float, nearest to INTEGER times ten to
the SCALE; or NIL if that is zero or infinite, or if INTEGER is negative or has over 256 bits.")
    (ratio-float (numerator denominator single-p)
                 "Return the double-float, or if SINGLE-P is true the single-float, nearest to the quotient of the
integers NUMERATOR and DENOMINATOR; or NIL if that is zero or infinite, or if one is over 1536 bits.")
    (float-rational (float)
                    "Return the exact rational value of FLOAT, which is finite.")
    (float-fixed (float places)
                 "Return the string of the decimal digits of the magnitude of the finite FLOAT times ten to the
PLACES, a nonnegative fixnum, rounded to an integer, ties to even; or NIL if that takes long integers."))
  "C primitives called by CALL-PRIM, as (name arguments doc). A primitive's
number is its position. Primitives never call Lisp, except that a function
that FOREIGN-CALL calls can call back into it.")

;;;; Images

(defparameter *roots*
  '((nil "The symbol NIL.")
    (t "The symbol T.")
    (initial-function "The function the VM calls at startup with no arguments.")
    (trap-vector "A simple vector of trap handlers, indexed by trap number.")
    (undefined-function "The template stored in the function slot of a symbol without one.")
    (lisp-roots "A simple vector the Lisp side uses for its own roots; opaque to the VM.")
    (allow-other-keys "The keyword :ALLOW-OTHER-KEYS, which ENTRY recognizes among keyword arguments.")
    (relocation-counter "A fixnum from which the relocation counter starts."))
  "Image roots, as (name doc). A root's number is its position.")

(defparameter *image-header*
  '((magic "IMAGE-MAGIC.")
    (abi
     "The ABI fingerprint of the VM the image is for: MISER_ABI_FINGERPRINT of src/vm/abi.h, a
hash of the generated layout.h and opcodes.h.")
    (preferred-base "Address where the object segment is meant to be mapped.")
    (objects-file-offset "File offset of the object segment, a multiple of SEGMENT-ALIGNMENT.")
    (objects-bytes "Size of the object segment.")
    (conses-offset "Offset of the cons segment from the preferred base, a multiple of CARD-BYTES.")
    (conses-bytes "Size of the cons segment, which follows the object segment in the file at the same distance.")
    (cards-file-offset
     "File offset of the object-start table: one little-endian u32 per CARD-BYTES of the object
segment, the number of words from the card's start back to the header of the object that
covers it (0 if an object starts there).")
    (cards-count "Number of entries in the object-start table.")
    (cold-file-offset "File offset of the cold section.")
    (cold-bytes "Size of the cold section.")
    (control-stack-size
     "Megabytes of control stack for the main thread, or 0 for the VM's default.")
    (root-count "Number of roots that follow.")
    (roots "First root word. Roots are tagged words, valid at the preferred base."))
  "Words of the image file header, which occupies IMAGE-HEADER-WORDS words at
the start of the file, all little-endian. A field's index is its position.")

;;;; Lookup

(defun %position-or-error (name list key what)
  (or (position name list :key key)
      (error "Unknown ~A: ~S" what name)))

(defun constant-value (name)
  "Return the value of the layout constant NAME."
  (let ((entry (assoc name *constants*)))
    (unless entry
      (error "Unknown layout constant: ~S" name))
    (second entry)))

(defun widetag (name)
  "Return the number of the widetag NAME."
  (1+ (%position-or-error name *widetags* 'identity "widetag")))

(defun type-code (name)
  "Return the type code of NAME, a widetag or an immediate type."
  (cond
    ((member name *widetags*) (widetag name))
    (t (+ 200 (%position-or-error name *immediate-type-codes* 'identity
                                  "immediate type")))))

(defun object-slot-index (object slot)
  "Return the word number, counting the header as 0, of SLOT in OBJECT."
  (let* ((entry (assoc object *objects*))
         (slots (rest (assoc ':slots (rest entry)))))
    (1+ (%position-or-error slot slots 'first "object slot"))))

(defun type-class (name)
  "Return the number of the type class NAME."
  (%position-or-error name *type-classes* 'first "type class"))

(defun operand-kind-bytes (kind)
  "Return the size in bytes of an operand of KIND."
  (second (assoc kind *operand-kinds*)))

(defun operand-kind-signed-p (kind)
  "Return true if operands of KIND are signed."
  (third (assoc kind *operand-kinds*)))

(defun opcode (name)
  "Return the number of the opcode NAME."
  (%position-or-error name *opcodes* 'first "opcode"))

(defun opcode-operands (name)
  "Return the list of operand kinds of the opcode NAME."
  (second (nth (opcode name) *opcodes*)))

(defun trap (name)
  "Return the number of the trap NAME."
  (%position-or-error name *traps* 'first "trap"))

(defun primitive (name)
  "Return the number of the primitive NAME."
  (%position-or-error name *primitives* 'first "primitive"))

(defun root (name)
  "Return the number of the image root NAME."
  (%position-or-error name *roots* 'first "root"))

(defun image-header-index (name)
  "Return the word index of the image header field NAME."
  (%position-or-error name *image-header* 'first "image header field"))
