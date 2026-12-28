/* Generated from src/layout.lisp by tools/gen-headers.lisp. Do not edit. */

#ifndef MISER_LAYOUT_H
#define MISER_LAYOUT_H

#include <stdint.h>

/* Bytes in a Lisp word. */
#define MISER_WORD_BYTES 8
/* Low bits of a word that tag a fixnum. */
#define MISER_FIXNUM_TAG_BITS 2
/* Mask selecting the fixnum and flonum tag bits. */
#define MISER_FIXNUM_TAG_MASK 3
/* Low two bits of a fixnum. */
#define MISER_FIXNUM_TAG 0
/* Low two bits of a flonum, an immediate double-float. */
#define MISER_FLONUM_TAG 2
/* Low bits of a word that tag a pointer or immediate. */
#define MISER_LOWTAG_BITS 3
/* Mask selecting the low three tag bits. */
#define MISER_LOWTAG_MASK 7
/* Low three bits of a pointer to a cons. */
#define MISER_CONS_LOWTAG 1
/* Low three bits of a pointer to a headered object. */
#define MISER_OBJECT_LOWTAG 3
/* Low three bits of an immediate other than a fixnum or flonum. */
#define MISER_IMMEDIATE_LOWTAG 5
/* Low three bits of a pointer to a function object. */
#define MISER_FUNCTION_LOWTAG 7
/* Mask selecting the low byte of an immediate. */
#define MISER_IMMEDIATE_SUBTAG_MASK 255
/* Shift of a character code or single-float's bits in an immediate. */
#define MISER_IMMEDIATE_PAYLOAD_SHIFT 32
/* Low byte of a character immediate. */
#define MISER_CHARACTER_SUBTAG 5
/* Low byte of a single-float immediate. */
#define MISER_SINGLE_FLOAT_SUBTAG 13
/* The word marking an unbound variable or a missing argument. */
#define MISER_UNBOUND_MARKER 21
/* The word marking a dead entry in a weak hash table's vector. */
#define MISER_TOMBSTONE_MARKER 29
/* The largest fixnum. */
#define MISER_MOST_POSITIVE_FIXNUM UINT64_C(2305843009213693951)
/* The smallest fixnum. */
#define MISER_MOST_NEGATIVE_FIXNUM (-INT64_C(2305843009213693952))
/* One more than the largest character code. */
#define MISER_CHAR_CODE_LIMIT 1114112
/* Left rotation applied to a double's bits to make a flonum. */
#define MISER_FLONUM_ROTATION 3
/* The flonum for +0.0d0. */
#define MISER_FLONUM_POSITIVE_ZERO UINT64_C(9223372036854775810)
/* The flonum for -0.0d0. */
#define MISER_FLONUM_NEGATIVE_ZERO UINT64_C(9223372036854775814)
/* Bits, ignoring the sign, of the two doubles that are always boxed so their codes can serve the zeros. */
#define MISER_FLONUM_EXCLUDED_BITS UINT64_C(3458764513820540928)
/* Mask selecting the widetag of a header. */
#define MISER_HEADER_WIDETAG_MASK 255
/* Shift of the 8 flag bits of a header. */
#define MISER_HEADER_FLAGS_SHIFT 8
/* Shift of the 48-bit info field of a header. */
#define MISER_HEADER_INFO_SHIFT 16
/* Width of the info field of a header. */
#define MISER_HEADER_INFO_BITS 48
/* Header flag: the object is a large object with its own allocation. */
#define MISER_FLAG_LARGE 0
/* Header flag of a string: every character is below 128. */
#define MISER_FLAG_ASCII 2
/* Header flag of a string: its first data word points to a string buffer. */
#define MISER_FLAG_INDIRECT 3
/* Header flag of a symbol: the symbol is a global variable (DEFGLOBAL) and cannot be dynamically bound. */
#define MISER_FLAG_GLOBAL 7
/* Shift, within the flags, of a weak vector's 3-bit weakness kind. */
#define MISER_WEAKNESS_SHIFT 4
/* Weakness kind: each element is weak. */
#define MISER_WEAKNESS_ELEMENT 1
/* Weakness kind: pairs whose key is weak. */
#define MISER_WEAKNESS_KEY 2
/* Weakness kind: pairs whose value is weak. */
#define MISER_WEAKNESS_VALUE 3
/* Weakness kind: pairs that need both key and value live. */
#define MISER_WEAKNESS_KEY_AND_VALUE 4
/* Weakness kind: pairs that need either key or value live. */
#define MISER_WEAKNESS_KEY_OR_VALUE 5
/* Characters between entries of a non-ASCII string's index, which is not built yet. */
#define MISER_STRING_INDEX_STRIDE 32
/* Words of frame header below a frame's first register. */
#define MISER_FRAME_HEADER_WORDS 3
/* Register offset of the caller's function in a frame header. */
#define MISER_FRAME_CALLER_FUNCTION (-3)
/* Register offset of the return pc, a fixnum byte offset into the caller's code template. */
#define MISER_FRAME_RETURN_PC (-2)
/* Register offset of the caller's fp, a fixnum word index into the register stack. */
#define MISER_FRAME_CALLER_FP (-1)
/* Exclusive upper bound on the number of values. */
#define MISER_MULTIPLE_VALUES_LIMIT 4096
/* Exclusive upper bound on the number of arguments. */
#define MISER_CALL_ARGUMENTS_LIMIT 65536
/* Exclusive upper bound on the number of parameters of a lambda list. A function keeps its parameters in its frame's registers, which a wide register operand numbers below 65536, with room left for the others its body needs. */
#define MISER_LAMBDA_PARAMETERS_LIMIT 4096
/* Size and alignment of a heap block. */
#define MISER_BLOCK_BYTES 32768
/* Size of a line within a heap block. */
#define MISER_LINE_BYTES 128
/* Size from which an object gets its own allocation. */
#define MISER_LARGE_OBJECT_BYTES 8192
/* Bytes of image covered by one card byte. */
#define MISER_CARD_BYTES 512
/* Alignment of the image mapping in the file and in memory. */
#define MISER_SEGMENT_ALIGNMENT 65536
/* The preferred base of portable images, 64 GB. */
#define MISER_IMAGE_BASE UINT64_C(68719476736)
/* The preferred base of images in Mach-O executables, 1 TB. macOS reserves 64 GB to 448 GB for the GPU and often uses the addresses just above for itself. */
#define MISER_MACOS_IMAGE_BASE UINT64_C(1099511627776)
/* The first word of an image file: the bytes "MISERIMG" read as a little-endian word. */
#define MISER_IMAGE_MAGIC UINT64_C(5137843367598836045)
/* Words reserved for the image header at the start of the file. */
#define MISER_IMAGE_HEADER_WORDS 64
/* The first word of a program's trailer: the bytes "MISERPRG" read as a little-endian word. */
#define MISER_PROGRAM_MAGIC UINT64_C(5139258439063783757)
/* Words of a program's trailer: PROGRAM-MAGIC, and the distance in bytes from the start of the image to the trailer. */
#define MISER_PROGRAM_TRAILER_WORDS 2
/* OS-OPEN flag: open the file for reading. */
#define MISER_OPEN_INPUT 1
/* OS-OPEN flag: open the file for writing. */
#define MISER_OPEN_OUTPUT 2
/* OS-OPEN flag: create the file if it does not exist. */
#define MISER_OPEN_CREATE 4
/* OS-OPEN flag: empty the file if it exists. */
#define MISER_OPEN_TRUNCATE 8
/* OS-OPEN flag: start at the end of the file, and write every byte there. */
#define MISER_OPEN_APPEND 16
/* OS-OPEN flag: with OPEN-CREATE, fail if the file exists. */
#define MISER_OPEN_EXCLUSIVE 32
/* OS-OPEN flag: return NIL instead of an error if the file does not exist. */
#define MISER_OPEN_NIL_IF_MISSING 64
/* OS-OPEN flag: return NIL instead of an error if OPEN-EXCLUSIVE finds the file. */
#define MISER_OPEN_NIL_IF_EXISTS 128
/* OS-SPAWN stream: the null device. */
#define MISER_SPAWN_NULL (-1)
/* OS-SPAWN error stream: wherever the output goes. */
#define MISER_SPAWN_OUTPUT (-2)
/* OS-SOCKET-OPTION: let a socket bind an address in use (SO_REUSEADDR). */
#define MISER_SOCKET_REUSE_ADDRESS 1
/* OS-SOCKET-OPTION: send small writes at once (TCP_NODELAY). */
#define MISER_SOCKET_NODELAY 2
/* OS-SOCKET-OPTION: probe an idle connection (SO_KEEPALIVE). */
#define MISER_SOCKET_KEEPALIVE 3
/* OS-SOCKET-OPTION: allow datagrams to a broadcast address (SO_BROADCAST). */
#define MISER_SOCKET_BROADCAST 4
/* OS-SOCKET-OPTION: restrict an IPv6 socket to IPv6 only (IPV6_V6ONLY). */
#define MISER_SOCKET_IPV6_ONLY 5
/* OS-SOCKET-OPTION: receive timeout in microseconds, or 0 for none (SO_RCVTIMEO). */
#define MISER_SOCKET_RECEIVE_TIMEOUT 6
/* OS-SOCKET-OPTION: send timeout in microseconds, or 0 for none (SO_SNDTIMEO). */
#define MISER_SOCKET_SEND_TIMEOUT 7
/* OS-SOCKET-OPTION: receive buffer size in bytes (SO_RCVBUF). */
#define MISER_SOCKET_RECEIVE_BUFFER 8
/* OS-SOCKET-OPTION: send buffer size in bytes (SO_SNDBUF). */
#define MISER_SOCKET_SEND_BUFFER 9
/* OS-SOCKET-OPTION: forbid other processes from sharing the bound address (SO_EXCLUSIVEADDRUSE on Windows). */
#define MISER_SOCKET_EXCLUSIVE_ADDRESS 10
/* OS-SOCKET-ERROR-KIND: an unclassified error. */
#define MISER_SOCKET_ERROR_OTHER 0
/* OS-SOCKET-ERROR-KIND: call interrupted (EINTR / WSAEINTR). */
#define MISER_SOCKET_ERROR_INTERRUPTED 1
/* OS-SOCKET-ERROR-KIND: bad descriptor or not a socket (EBADF / WSAENOTSOCK). */
#define MISER_SOCKET_ERROR_BAD_FILE_DESCRIPTOR 2
/* OS-SOCKET-ERROR-KIND: permission denied (EPERM / EACCES / WSAEACCES). */
#define MISER_SOCKET_ERROR_OPERATION_NOT_PERMITTED 3
/* OS-SOCKET-ERROR-KIND: invalid argument (EINVAL / WSAEINVAL). */
#define MISER_SOCKET_ERROR_INVALID_ARGUMENT 4
/* OS-SOCKET-ERROR-KIND: out of memory (ENOMEM). */
#define MISER_SOCKET_ERROR_OUT_OF_MEMORY 5
/* OS-SOCKET-ERROR-KIND: no buffer space available (ENOBUFS / WSAENOBUFS). */
#define MISER_SOCKET_ERROR_NO_BUFFERS 6
/* OS-SOCKET-ERROR-KIND: protocol or option not supported. */
#define MISER_SOCKET_ERROR_PROTOCOL_NOT_SUPPORTED 7
/* OS-SOCKET-ERROR-KIND: socket type or address family not supported. */
#define MISER_SOCKET_ERROR_SOCKET_TYPE_NOT_SUPPORTED 8
/* OS-SOCKET-ERROR-KIND: operation not supported (EOPNOTSUPP / WSAEOPNOTSUPP). */
#define MISER_SOCKET_ERROR_OPERATION_NOT_SUPPORTED 9
/* OS-SOCKET-ERROR-KIND: address already in use (EADDRINUSE / WSAEADDRINUSE). */
#define MISER_SOCKET_ERROR_ADDRESS_IN_USE 10
/* OS-SOCKET-ERROR-KIND: address not available (EADDRNOTAVAIL / WSAEADDRNOTAVAIL). */
#define MISER_SOCKET_ERROR_ADDRESS_NOT_AVAILABLE 11
/* OS-SOCKET-ERROR-KIND: network is down (ENETDOWN / WSAENETDOWN). */
#define MISER_SOCKET_ERROR_NETWORK_DOWN 12
/* OS-SOCKET-ERROR-KIND: network unreachable (ENETUNREACH / WSAENETUNREACH). */
#define MISER_SOCKET_ERROR_NETWORK_UNREACHABLE 13
/* OS-SOCKET-ERROR-KIND: connection dropped on network reset (ENETRESET / WSAENETRESET). */
#define MISER_SOCKET_ERROR_NETWORK_RESET 14
/* OS-SOCKET-ERROR-KIND: connection aborted or broken pipe (ECONNABORTED / EPIPE / WSAECONNABORTED). */
#define MISER_SOCKET_ERROR_CONNECTION_ABORTED 15
/* OS-SOCKET-ERROR-KIND: connection reset by peer (ECONNRESET / WSAECONNRESET). */
#define MISER_SOCKET_ERROR_CONNECTION_RESET 16
/* OS-SOCKET-ERROR-KIND: cannot send after shutdown (ESHUTDOWN / WSAESHUTDOWN). */
#define MISER_SOCKET_ERROR_ALREADY_SHUTDOWN 17
/* OS-SOCKET-ERROR-KIND: operation timed out (ETIMEDOUT / WSAETIMEDOUT). */
#define MISER_SOCKET_ERROR_TIMEOUT 18
/* OS-SOCKET-ERROR-KIND: operation would block or timed out (EAGAIN / EWOULDBLOCK / WSAEWOULDBLOCK). */
#define MISER_SOCKET_ERROR_WOULD_BLOCK 19
/* OS-SOCKET-ERROR-KIND: connection refused (ECONNREFUSED / WSAECONNREFUSED). */
#define MISER_SOCKET_ERROR_CONNECTION_REFUSED 20
/* OS-SOCKET-ERROR-KIND: host is down (EHOSTDOWN / WSAEHOSTDOWN). */
#define MISER_SOCKET_ERROR_HOST_DOWN 21
/* OS-SOCKET-ERROR-KIND: no route to host (EHOSTUNREACH / WSAEHOSTUNREACH). */
#define MISER_SOCKET_ERROR_HOST_UNREACHABLE 22
/* OS-SOCKET-ERROR-KIND: socket is not connected (ENOTCONN / WSAENOTCONN). */
#define MISER_SOCKET_ERROR_NOT_CONNECTED 23
/* OS-SOCKET-ERROR-KIND: operation already in progress (EINPROGRESS / WSAEINPROGRESS). */
#define MISER_SOCKET_ERROR_IN_PROGRESS 24
/* OS-SOCKET-ERROR-KIND: host not found or no address records (EAI_NONAME / WSAHOST_NOT_FOUND). */
#define MISER_SOCKET_ERROR_HOST_NOT_FOUND 25
/* OS-SOCKET-ERROR-KIND: temporary DNS failure (EAI_AGAIN / WSATRY_AGAIN). */
#define MISER_SOCKET_ERROR_TRY_AGAIN 26
/* OS-SOCKET-ERROR-KIND: non-recoverable DNS failure (EAI_FAIL / WSANO_RECOVERY). */
#define MISER_SOCKET_ERROR_NO_RECOVERY 27
/* Shift, within a symbol's info field, of its 16-bit thread-local index, 0 if it has none. */
#define MISER_TLS_INDEX_SHIFT 32
/* One more than the largest thread-local index. */
#define MISER_TLS_INDEX_LIMIT 65536
/* The word in a thread's slot for a special variable that the thread has not bound. */
#define MISER_NO_BINDING_MARKER 37
/* WRITE-IMAGE flag: write an empty cold section. */
#define MISER_IMAGE_OMIT_COLD 1
/* WRITE-IMAGE flag: omit docstrings from template debug info and rebuild the cold section. */
#define MISER_IMAGE_OMIT_DOCSTRINGS 2
/* WRITE-IMAGE flag: omit source locations from template debug info and rebuild the cold section. */
#define MISER_IMAGE_OMIT_SOURCES 4
/* WRITE-IMAGE flag: omit lambda lists from template debug info and rebuild the cold section. */
#define MISER_IMAGE_OMIT_LAMBDA_LISTS 8
/* Foreign type: an unsigned 8-bit integer. */
#define MISER_FOREIGN_TYPE_U8 0
/* Foreign type: a signed 8-bit integer. */
#define MISER_FOREIGN_TYPE_S8 1
/* Foreign type: an unsigned 16-bit integer. */
#define MISER_FOREIGN_TYPE_U16 2
/* Foreign type: a signed 16-bit integer. */
#define MISER_FOREIGN_TYPE_S16 3
/* Foreign type: an unsigned 32-bit integer. */
#define MISER_FOREIGN_TYPE_U32 4
/* Foreign type: a signed 32-bit integer. */
#define MISER_FOREIGN_TYPE_S32 5
/* Foreign type: an unsigned 64-bit integer. */
#define MISER_FOREIGN_TYPE_U64 6
/* Foreign type: a signed 64-bit integer. */
#define MISER_FOREIGN_TYPE_S64 7
/* Foreign type: a single-float. */
#define MISER_FOREIGN_TYPE_FLOAT 8
/* Foreign type: a double-float. */
#define MISER_FOREIGN_TYPE_DOUBLE 9
/* Foreign type: an address, a foreign pointer in Lisp. */
#define MISER_FOREIGN_TYPE_POINTER 10
/* Foreign type: no value, as what a function returns. */
#define MISER_FOREIGN_TYPE_VOID 11
/* FFI-INFO capability bit: the VM is linked with libffi. */
#define MISER_FFI_CAP_LIBFFI 1
/* FFI-INFO capability bit: the VM can load shared libraries. */
#define MISER_FFI_CAP_DYNAMIC_LOADING 2
/* FLOAT-TRAPS bit: a float result too large traps FLOATING-POINT-OVERFLOW. */
#define MISER_FLOAT_TRAP_OVERFLOW 1
/* FLOAT-TRAPS bit: a NaN from operands that are not NaNs traps FLOATING-POINT-INVALID-OPERATION. */
#define MISER_FLOAT_TRAP_INVALID 2
/* FLOAT-TRAPS bit: a float division by zero traps DIVISION-BY-ZERO. */
#define MISER_FLOAT_TRAP_DIVISION_BY_ZERO 4
/* The slot of a structure's layout that holds the structure's name. */
#define MISER_LAYOUT_NAME_SLOT 0
/* The slot of a structure's layout that holds a simple vector of the layouts of the structures it includes, and itself. */
#define MISER_LAYOUT_INHERITS_SLOT 2
/* The slot of a structure's layout that holds the number of slots of the structure's instances. */
#define MISER_LAYOUT_LENGTH_SLOT 4
/* The slot of a structure's layout that holds its CLOS wrapper, or NIL. */
#define MISER_LAYOUT_WRAPPER_SLOT 9
/* The slot of a CLOS wrapper that holds its replacement wrapper, or NIL. */
#define MISER_WRAPPER_SUCCESSOR_SLOT 3
/* The slot of a CLOS wrapper that holds its dispatch hash fixnum. */
#define MISER_WRAPPER_HASH_SLOT 4
/* The slot of a package that holds the list of the packages it uses. */
#define MISER_PACKAGE_USE_LIST_SLOT 2
/* The slot of a package that holds the table of its internal symbols. */
#define MISER_PACKAGE_INTERNAL_SLOT 6
/* The slot of a package that holds the table of its external symbols. */
#define MISER_PACKAGE_EXTERNAL_SLOT 7
/* The slot of a hash table that holds the number of entries of its index. */
#define MISER_HASH_TABLE_SIZE_SLOT 5
/* The slot of a hash table that holds its index. */
#define MISER_HASH_TABLE_INDEX_SLOT 11
/* The slot of a hash table that holds the relocation counter its index is good for. */
#define MISER_HASH_TABLE_EPOCH_SLOT 13
/* The slot of a hash table that is true if its index depends on addresses. */
#define MISER_HASH_TABLE_ADDRESS_SLOT 14
/* The slot of a hash table that holds its lock, or NIL. */
#define MISER_HASH_TABLE_LOCK_SLOT 15
/* The slot of a hash table that tells PROBE-TABLE how to compare keys: 1 with EQ, 2 with EQL, 3 with EQUAL, or 0 if only Lisp code can. */
#define MISER_HASH_TABLE_PROBE_SLOT 16

/* Widetags. */
#define MISER_WIDETAG_SYMBOL 1
#define MISER_WIDETAG_SIMPLE_VECTOR 2
#define MISER_WIDETAG_STRING 3
#define MISER_WIDETAG_STRING_BUFFER 4
#define MISER_WIDETAG_BIT_VECTOR 5
#define MISER_WIDETAG_U8_VECTOR 6
#define MISER_WIDETAG_S8_VECTOR 7
#define MISER_WIDETAG_U16_VECTOR 8
#define MISER_WIDETAG_S16_VECTOR 9
#define MISER_WIDETAG_U32_VECTOR 10
#define MISER_WIDETAG_S32_VECTOR 11
#define MISER_WIDETAG_U64_VECTOR 12
#define MISER_WIDETAG_S64_VECTOR 13
#define MISER_WIDETAG_SINGLE_FLOAT_VECTOR 14
#define MISER_WIDETAG_DOUBLE_FLOAT_VECTOR 15
#define MISER_WIDETAG_ARRAY_HEADER 16
#define MISER_WIDETAG_DOUBLE_FLOAT 17
#define MISER_WIDETAG_BIGNUM 18
#define MISER_WIDETAG_RATIO 19
#define MISER_WIDETAG_COMPLEX_RATIONAL 20
#define MISER_WIDETAG_COMPLEX_SINGLE_FLOAT 21
#define MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT 22
#define MISER_WIDETAG_TEMPLATE 23
#define MISER_WIDETAG_CLOSURE 24
#define MISER_WIDETAG_FUNCALLABLE_INSTANCE 25
#define MISER_WIDETAG_VALUE_CELL 26
#define MISER_WIDETAG_STRUCTURE_INSTANCE 27
#define MISER_WIDETAG_STANDARD_INSTANCE 28
#define MISER_WIDETAG_WEAK_POINTER 29
#define MISER_WIDETAG_WEAK_VECTOR 30
#define MISER_WIDETAG_FOREIGN_POINTER 31
#define MISER_WIDETAG_EXIT_POINT 32
#define MISER_WIDETAG_FUNCTION_CELL 33
#define MISER_WIDETAG_COUNT 33
#define MISER_WIDETAG_LIST(X) \
    X(SYMBOL, "symbol") \
    X(SIMPLE_VECTOR, "simple-vector") \
    X(STRING, "string") \
    X(STRING_BUFFER, "string-buffer") \
    X(BIT_VECTOR, "bit-vector") \
    X(U8_VECTOR, "u8-vector") \
    X(S8_VECTOR, "s8-vector") \
    X(U16_VECTOR, "u16-vector") \
    X(S16_VECTOR, "s16-vector") \
    X(U32_VECTOR, "u32-vector") \
    X(S32_VECTOR, "s32-vector") \
    X(U64_VECTOR, "u64-vector") \
    X(S64_VECTOR, "s64-vector") \
    X(SINGLE_FLOAT_VECTOR, "single-float-vector") \
    X(DOUBLE_FLOAT_VECTOR, "double-float-vector") \
    X(ARRAY_HEADER, "array-header") \
    X(DOUBLE_FLOAT, "double-float") \
    X(BIGNUM, "bignum") \
    X(RATIO, "ratio") \
    X(COMPLEX_RATIONAL, "complex-rational") \
    X(COMPLEX_SINGLE_FLOAT, "complex-single-float") \
    X(COMPLEX_DOUBLE_FLOAT, "complex-double-float") \
    X(TEMPLATE, "template") \
    X(CLOSURE, "closure") \
    X(FUNCALLABLE_INSTANCE, "funcallable-instance") \
    X(VALUE_CELL, "value-cell") \
    X(STRUCTURE_INSTANCE, "structure-instance") \
    X(STANDARD_INSTANCE, "standard-instance") \
    X(WEAK_POINTER, "weak-pointer") \
    X(WEAK_VECTOR, "weak-vector") \
    X(FOREIGN_POINTER, "foreign-pointer") \
    X(EXIT_POINT, "exit-point") \
    X(FUNCTION_CELL, "function-cell")

/* Type codes of objects without a header. */
#define MISER_TYPE_CODE_FIXNUM 200
#define MISER_TYPE_CODE_FLONUM 201
#define MISER_TYPE_CODE_CONS 202
#define MISER_TYPE_CODE_CHARACTER 203
#define MISER_TYPE_CODE_SINGLE_FLOAT 204
#define MISER_TYPE_CODE_UNBOUND_MARKER 205
#define MISER_TYPE_CODE_TOMBSTONE_MARKER 206

/* Kinds of object words. */
#define MISER_SLOT_TAGGED 1
#define MISER_SLOT_RAW 2
#define MISER_SLOT_UNTRACED 3
#define MISER_SLOT_WEAK 4

/* symbol: info is the name hash (bits 0-31) and thread-local index (bits 32-47). */
/* tagged word */
#define MISER_SYMBOL_NAME 1
/* tagged word */
#define MISER_SYMBOL_PACKAGE 2
/* tagged word */
#define MISER_SYMBOL_VALUE 3
/* tagged word */
#define MISER_SYMBOL_FUNCTION 4
/* tagged word */
#define MISER_SYMBOL_PLIST 5
#define MISER_SYMBOL_FIXED_WORDS 6

/* simple-vector: info is the length. */
#define MISER_SIMPLE_VECTOR_FIXED_WORDS 1
#define MISER_SIMPLE_VECTOR_TAIL_KIND MISER_SLOT_TAGGED

/* string: info is the length in characters. */
/* ASCII: bytes then a zero byte. Non-ASCII: byte length (fixnum), index (tagged), bytes, zero byte. Indirect: a string buffer (tagged), then unused space. */
#define MISER_STRING_FIXED_WORDS 1

/* string-buffer: info is the capacity in bytes. */
/* tagged word */
#define MISER_STRING_BUFFER_BYTE_LENGTH 1
/* tagged word */
#define MISER_STRING_BUFFER_INDEX 2
#define MISER_STRING_BUFFER_FIXED_WORDS 3
#define MISER_STRING_BUFFER_TAIL_KIND MISER_SLOT_RAW
#define MISER_STRING_BUFFER_ELEMENT_BITS 8

/* bit-vector: info is the length. */
#define MISER_BIT_VECTOR_FIXED_WORDS 1
#define MISER_BIT_VECTOR_TAIL_KIND MISER_SLOT_RAW
#define MISER_BIT_VECTOR_ELEMENT_BITS 1

/* u8-vector: info is the length. */
#define MISER_U8_VECTOR_FIXED_WORDS 1
#define MISER_U8_VECTOR_TAIL_KIND MISER_SLOT_RAW
#define MISER_U8_VECTOR_ELEMENT_BITS 8

/* s8-vector: info is the length. */
#define MISER_S8_VECTOR_FIXED_WORDS 1
#define MISER_S8_VECTOR_TAIL_KIND MISER_SLOT_RAW
#define MISER_S8_VECTOR_ELEMENT_BITS 8

/* u16-vector: info is the length. */
#define MISER_U16_VECTOR_FIXED_WORDS 1
#define MISER_U16_VECTOR_TAIL_KIND MISER_SLOT_RAW
#define MISER_U16_VECTOR_ELEMENT_BITS 16

/* s16-vector: info is the length. */
#define MISER_S16_VECTOR_FIXED_WORDS 1
#define MISER_S16_VECTOR_TAIL_KIND MISER_SLOT_RAW
#define MISER_S16_VECTOR_ELEMENT_BITS 16

/* u32-vector: info is the length. */
#define MISER_U32_VECTOR_FIXED_WORDS 1
#define MISER_U32_VECTOR_TAIL_KIND MISER_SLOT_RAW
#define MISER_U32_VECTOR_ELEMENT_BITS 32

/* s32-vector: info is the length. */
#define MISER_S32_VECTOR_FIXED_WORDS 1
#define MISER_S32_VECTOR_TAIL_KIND MISER_SLOT_RAW
#define MISER_S32_VECTOR_ELEMENT_BITS 32

/* u64-vector: info is the length. */
#define MISER_U64_VECTOR_FIXED_WORDS 1
#define MISER_U64_VECTOR_TAIL_KIND MISER_SLOT_RAW
#define MISER_U64_VECTOR_ELEMENT_BITS 64

/* s64-vector: info is the length. */
#define MISER_S64_VECTOR_FIXED_WORDS 1
#define MISER_S64_VECTOR_TAIL_KIND MISER_SLOT_RAW
#define MISER_S64_VECTOR_ELEMENT_BITS 64

/* single-float-vector: info is the length. */
#define MISER_SINGLE_FLOAT_VECTOR_FIXED_WORDS 1
#define MISER_SINGLE_FLOAT_VECTOR_TAIL_KIND MISER_SLOT_RAW
#define MISER_SINGLE_FLOAT_VECTOR_ELEMENT_BITS 32

/* double-float-vector: info is the length. */
#define MISER_DOUBLE_FLOAT_VECTOR_FIXED_WORDS 1
#define MISER_DOUBLE_FLOAT_VECTOR_TAIL_KIND MISER_SLOT_RAW
#define MISER_DOUBLE_FLOAT_VECTOR_ELEMENT_BITS 64

/* array-header: info is the rank. */
/* tagged word */
#define MISER_ARRAY_HEADER_DATA 1
/* tagged word */
#define MISER_ARRAY_HEADER_FILL_POINTER 2
/* tagged word */
#define MISER_ARRAY_HEADER_DISPLACEMENT 3
#define MISER_ARRAY_HEADER_FIXED_WORDS 4
#define MISER_ARRAY_HEADER_TAIL_KIND MISER_SLOT_TAGGED

/* double-float. */
/* raw word */
#define MISER_DOUBLE_FLOAT_BITS 1
#define MISER_DOUBLE_FLOAT_FIXED_WORDS 2

/* bignum: info is the number of 64-bit digits. */
#define MISER_BIGNUM_FIXED_WORDS 1
#define MISER_BIGNUM_TAIL_KIND MISER_SLOT_RAW
#define MISER_BIGNUM_ELEMENT_BITS 64

/* ratio. */
/* tagged word */
#define MISER_RATIO_NUMERATOR 1
/* tagged word */
#define MISER_RATIO_DENOMINATOR 2
#define MISER_RATIO_FIXED_WORDS 3

/* complex-rational. */
/* tagged word */
#define MISER_COMPLEX_RATIONAL_REAL 1
/* tagged word */
#define MISER_COMPLEX_RATIONAL_IMAG 2
#define MISER_COMPLEX_RATIONAL_FIXED_WORDS 3

/* complex-single-float. */
/* raw word */
#define MISER_COMPLEX_SINGLE_FLOAT_PARTS 1
#define MISER_COMPLEX_SINGLE_FLOAT_FIXED_WORDS 2

/* complex-double-float. */
/* raw word */
#define MISER_COMPLEX_DOUBLE_FLOAT_REAL 1
/* raw word */
#define MISER_COMPLEX_DOUBLE_FLOAT_IMAG 2
#define MISER_COMPLEX_DOUBLE_FLOAT_FIXED_WORDS 3

/* template: info is the number of constants. */
/* After the constants: bytecode-length bytes of bytecode, padded to a word. */
/* tagged word */
#define MISER_TEMPLATE_NAME 1
/* tagged word */
#define MISER_TEMPLATE_FRAME_SIZE 2
/* tagged word */
#define MISER_TEMPLATE_BYTECODE_LENGTH 3
/* tagged word */
#define MISER_TEMPLATE_DEBUG_INFO 4
/* tagged word */
#define MISER_TEMPLATE_FLAGS 5
#define MISER_TEMPLATE_FIXED_WORDS 6
#define MISER_TEMPLATE_TAIL_KIND MISER_SLOT_TAGGED

/* closure: info is the number of closed-over values. */
/* tagged word */
#define MISER_CLOSURE_TEMPLATE 1
#define MISER_CLOSURE_FIXED_WORDS 2
#define MISER_CLOSURE_TAIL_KIND MISER_SLOT_TAGGED

/* funcallable-instance. */
/* tagged word */
#define MISER_FUNCALLABLE_INSTANCE_FUNCTION 1
/* tagged word */
#define MISER_FUNCALLABLE_INSTANCE_WRAPPER 2
/* tagged word */
#define MISER_FUNCALLABLE_INSTANCE_SLOTS 3
#define MISER_FUNCALLABLE_INSTANCE_FIXED_WORDS 4

/* value-cell. */
/* tagged word */
#define MISER_VALUE_CELL_VALUE 1
#define MISER_VALUE_CELL_FIXED_WORDS 2

/* structure-instance: info is the number of slots. */
/* tagged word */
#define MISER_STRUCTURE_INSTANCE_LAYOUT 1
#define MISER_STRUCTURE_INSTANCE_FIXED_WORDS 2
#define MISER_STRUCTURE_INSTANCE_TAIL_KIND MISER_SLOT_TAGGED

/* standard-instance. */
/* tagged word */
#define MISER_STANDARD_INSTANCE_WRAPPER 1
/* tagged word */
#define MISER_STANDARD_INSTANCE_SLOTS 2
#define MISER_STANDARD_INSTANCE_FIXED_WORDS 3

/* weak-pointer. */
/* untraced word */
#define MISER_WEAK_POINTER_LINK 1
/* weak word */
#define MISER_WEAK_POINTER_VALUE 2
#define MISER_WEAK_POINTER_FIXED_WORDS 3

/* weak-vector: info is the length. */
/* untraced word */
#define MISER_WEAK_VECTOR_LINK 1
/* tagged word */
#define MISER_WEAK_VECTOR_DEAD_COUNT 2
#define MISER_WEAK_VECTOR_FIXED_WORDS 3
#define MISER_WEAK_VECTOR_TAIL_KIND MISER_SLOT_WEAK

/* foreign-pointer. */
/* raw word */
#define MISER_FOREIGN_POINTER_ADDRESS 1
#define MISER_FOREIGN_POINTER_FIXED_WORDS 2

/* exit-point. */
/* tagged word */
#define MISER_EXIT_POINT_ENTRY 1
/* tagged word */
#define MISER_EXIT_POINT_STATE 2
#define MISER_EXIT_POINT_FIXED_WORDS 3

/* function-cell. */
/* tagged word */
#define MISER_FUNCTION_CELL_NAME 1
/* tagged word */
#define MISER_FUNCTION_CELL_FUNCTION 2
#define MISER_FUNCTION_CELL_FIXED_WORDS 3

/* X(NAME, fixed words, tagged word mask, weak word mask, tail kind, tail bits): bit I of a mask is word I; tail kind 0 means no tail. */
#define MISER_OBJECT_LIST(X) \
    X(SYMBOL, 6, 0x3E, 0x0, 0, 0) \
    X(SIMPLE_VECTOR, 1, 0x0, 0x0, 1, 64) \
    X(STRING, 1, 0x0, 0x0, 0, 0) \
    X(STRING_BUFFER, 3, 0x6, 0x0, 2, 8) \
    X(BIT_VECTOR, 1, 0x0, 0x0, 2, 1) \
    X(U8_VECTOR, 1, 0x0, 0x0, 2, 8) \
    X(S8_VECTOR, 1, 0x0, 0x0, 2, 8) \
    X(U16_VECTOR, 1, 0x0, 0x0, 2, 16) \
    X(S16_VECTOR, 1, 0x0, 0x0, 2, 16) \
    X(U32_VECTOR, 1, 0x0, 0x0, 2, 32) \
    X(S32_VECTOR, 1, 0x0, 0x0, 2, 32) \
    X(U64_VECTOR, 1, 0x0, 0x0, 2, 64) \
    X(S64_VECTOR, 1, 0x0, 0x0, 2, 64) \
    X(SINGLE_FLOAT_VECTOR, 1, 0x0, 0x0, 2, 32) \
    X(DOUBLE_FLOAT_VECTOR, 1, 0x0, 0x0, 2, 64) \
    X(ARRAY_HEADER, 4, 0xE, 0x0, 1, 64) \
    X(DOUBLE_FLOAT, 2, 0x0, 0x0, 0, 0) \
    X(BIGNUM, 1, 0x0, 0x0, 2, 64) \
    X(RATIO, 3, 0x6, 0x0, 0, 0) \
    X(COMPLEX_RATIONAL, 3, 0x6, 0x0, 0, 0) \
    X(COMPLEX_SINGLE_FLOAT, 2, 0x0, 0x0, 0, 0) \
    X(COMPLEX_DOUBLE_FLOAT, 3, 0x0, 0x0, 0, 0) \
    X(TEMPLATE, 6, 0x3E, 0x0, 1, 64) \
    X(CLOSURE, 2, 0x2, 0x0, 1, 64) \
    X(FUNCALLABLE_INSTANCE, 4, 0xE, 0x0, 0, 0) \
    X(VALUE_CELL, 2, 0x2, 0x0, 0, 0) \
    X(STRUCTURE_INSTANCE, 2, 0x2, 0x0, 1, 64) \
    X(STANDARD_INSTANCE, 3, 0x6, 0x0, 0, 0) \
    X(WEAK_POINTER, 3, 0x0, 0x4, 0, 0) \
    X(WEAK_VECTOR, 3, 0x4, 0x0, 4, 64) \
    X(FOREIGN_POINTER, 2, 0x0, 0x0, 0, 0) \
    X(EXIT_POINT, 3, 0x6, 0x0, 0, 0) \
    X(FUNCTION_CELL, 3, 0x6, 0x0, 0, 0)

/* Type classes. */
/* Every object. */
#define MISER_CLASS_T 0
/* A fixnum. */
#define MISER_CLASS_FIXNUM 1
/* A cons. */
#define MISER_CLASS_CONS 2
/* A cons or NIL. */
#define MISER_CLASS_LIST 3
/* NIL. */
#define MISER_CLASS_NULL 4
/* A symbol, including NIL. */
#define MISER_CLASS_SYMBOL 5
/* A function object: a template, closure, or funcallable instance. */
#define MISER_CLASS_FUNCTION 6
/* A character. */
#define MISER_CLASS_CHARACTER 7
/* A single-float. */
#define MISER_CLASS_SINGLE_FLOAT 8
/* A double-float, immediate or boxed. */
#define MISER_CLASS_DOUBLE_FLOAT 9
/* A fixnum or bignum. */
#define MISER_CLASS_INTEGER 10
/* A simple vector of element type T. */
#define MISER_CLASS_SIMPLE_VECTOR 11
/* A simple string. */
#define MISER_CLASS_SIMPLE_STRING 12
/* A structure instance. */
#define MISER_CLASS_STRUCTURE 13
/* A value cell. */
#define MISER_CLASS_VALUE_CELL 14
/* An exit point token. */
#define MISER_CLASS_EXIT_POINT 15
/* A simple vector of (unsigned-byte 8). */
#define MISER_CLASS_U8_VECTOR 16
/* An array: a simple vector, string, specialized vector, or array header. */
#define MISER_CLASS_ARRAY 17
/* A vector: a simple vector, string, specialized vector, or array header of rank 1. */
#define MISER_CLASS_VECTOR 18
/* An object with a header: neither a cons nor an immediate. */
#define MISER_CLASS_HEADERED 19
/* A number: fixnum, bignum, ratio, float, or complex. */
#define MISER_CLASS_NUMBER 20
/* An (unsigned-byte 8). */
#define MISER_CLASS_U8 21
/* An (unsigned-byte 16). */
#define MISER_CLASS_U16 22
/* An (unsigned-byte 32). */
#define MISER_CLASS_U32 23
/* An (unsigned-byte 64), a fixnum or bignum. */
#define MISER_CLASS_U64 24
/* A (signed-byte 64), a fixnum or bignum. */
#define MISER_CLASS_S64 25
#define MISER_CLASS_COUNT 26

/* Traps. */
/* An operand is not of the expected type class. */
#define MISER_TRAP_TYPE_ERROR 0
/* A function received the wrong number of arguments. */
#define MISER_TRAP_WRONG_ARGUMENT_COUNT 1
/* A global function is undefined. */
#define MISER_TRAP_UNDEFINED_FUNCTION 2
/* A special variable is unbound. */
#define MISER_TRAP_UNBOUND_VARIABLE 3
/* An odd number of keyword arguments. */
#define MISER_TRAP_ODD_KEYWORD_ARGUMENTS 4
/* A keyword argument not accepted by the function. */
#define MISER_TRAP_UNKNOWN_KEYWORD_ARGUMENT 5
/* An exit to an exit point that is no longer established. */
#define MISER_TRAP_INVALID_EXIT 6
/* The register stack or control stack is full. */
#define MISER_TRAP_CONTROL_STACK_EXHAUSTED 7
/* An allocation failed. */
#define MISER_TRAP_HEAP_EXHAUSTED 8
/* A call of something that is not a function. */
#define MISER_TRAP_NOT_A_FUNCTION 9
/* INDEX is not an index of OBJECT, whose indices are below LIMIT. */
#define MISER_TRAP_INDEX_OUT_OF_BOUNDS 10
/* Division by zero. */
#define MISER_TRAP_DIVISION_BY_ZERO 11
/* A float operation overflowed. */
#define MISER_TRAP_FLOATING_POINT_OVERFLOW 12
/* A float operation was invalid. */
#define MISER_TRAP_FLOATING_POINT_INVALID_OPERATION 13
/* Slow path for ADD and ADD-FIXNUM. */
#define MISER_TRAP_GENERIC_ADD 14
/* Slow path for SUB and SUB-FROM-ZERO. */
#define MISER_TRAP_GENERIC_SUB 15
/* Slow path for MUL. */
#define MISER_TRAP_GENERIC_MUL 16
/* Slow path for LESS. */
#define MISER_TRAP_GENERIC_LESS 17
/* Slow path for GREATER. */
#define MISER_TRAP_GENERIC_GREATER 18
/* Slow path for LESS-EQ. */
#define MISER_TRAP_GENERIC_LESS_EQ 19
/* Slow path for GREATER-EQ. */
#define MISER_TRAP_GENERIC_GREATER_EQ 20
/* Slow path for NUM-EQ. */
#define MISER_TRAP_GENERIC_NUM_EQ 21
/* An interrupt is pending at a safepoint. CTRL-C is T if Ctrl-C was among its causes, and NIL if only INTERRUPT-THREAD was. */
#define MISER_TRAP_INTERRUPT 22
/* Finalizers are queued and should run. */
#define MISER_TRAP_FINALIZERS_PENDING 23
/* An arithmetic instruction other than those above on operands that its fast path does not handle. OPERATION is the opcode as a fixnum. */
#define MISER_TRAP_GENERIC_ARITHMETIC 24
/* A value stored in a specialized array is not of its element type. */
#define MISER_TRAP_ELEMENT_TYPE_ERROR 25
/* BIND could not give SYMBOL a thread-local index: 65535 special variables have been bound, or memory ran out. The handler must not return. */
#define MISER_TRAP_SPECIAL_VARIABLES_EXHAUSTED 26
/* VALUE cannot be stored or passed as the FOREIGN-TYPE- TYPE: it is not of that type or is out of its range, or it is a foreign pointer whose address is 0 that memory is accessed through. */
#define MISER_TRAP_FOREIGN_VALUE_ERROR 27
/* TYPE, the type of a foreign memory access or the signature of a foreign function, cannot be used: it names no foreign type, has VOID other than as a result, or is a signature that a VM without libffi cannot call. */
#define MISER_TRAP_UNSUPPORTED_FOREIGN_TYPE 28
/* VALUES-LIST of LIST, which has MULTIPLE-VALUES-LIMIT conses or more: more values than can be returned. */
#define MISER_TRAP_TOO_MANY_VALUES 29
/* STRUCT-REF or STRUCT-SET of DATUM, which is not an instance of the structure NAME or whose layout does not allow the slot. */
#define MISER_TRAP_STRUCTURE_TYPE_ERROR 30
/* APPLY or TAIL-APPLY of FUNCTION to LIST, which is circular or has so many elements that there would be CALL-ARGUMENTS-LIMIT arguments or more. */
#define MISER_TRAP_TOO_MANY_ARGUMENTS 31
/* BIND attempted to dynamically bind SYMBOL, a global variable (DEFGLOBAL). The handler must not return. */
#define MISER_TRAP_BIND_GLOBAL_VARIABLE 32
/* Slow path for NEGATE. */
#define MISER_TRAP_GENERIC_NEGATE 33
/* C called the callback of FUNCTION on a thread that it made. The call has the callback's arguments after FUNCTION; C gets its value, or zero if it has none. FUNCTION is NIL when such a thread ends. */
#define MISER_TRAP_FOREIGN_THREAD 34
#define MISER_TRAP_COUNT 35
#define MISER_TRAP_TYPE_ERROR_ARGS 2
#define MISER_TRAP_WRONG_ARGUMENT_COUNT_ARGS 2
#define MISER_TRAP_UNDEFINED_FUNCTION_ARGS 1
#define MISER_TRAP_UNBOUND_VARIABLE_ARGS 1
#define MISER_TRAP_ODD_KEYWORD_ARGUMENTS_ARGS 1
#define MISER_TRAP_UNKNOWN_KEYWORD_ARGUMENT_ARGS 2
#define MISER_TRAP_INVALID_EXIT_ARGS 1
#define MISER_TRAP_CONTROL_STACK_EXHAUSTED_ARGS 0
#define MISER_TRAP_HEAP_EXHAUSTED_ARGS 1
#define MISER_TRAP_NOT_A_FUNCTION_ARGS 1
#define MISER_TRAP_INDEX_OUT_OF_BOUNDS_ARGS 3
#define MISER_TRAP_DIVISION_BY_ZERO_ARGS 3
#define MISER_TRAP_FLOATING_POINT_OVERFLOW_ARGS 3
#define MISER_TRAP_FLOATING_POINT_INVALID_OPERATION_ARGS 3
#define MISER_TRAP_GENERIC_ADD_ARGS 2
#define MISER_TRAP_GENERIC_SUB_ARGS 2
#define MISER_TRAP_GENERIC_MUL_ARGS 2
#define MISER_TRAP_GENERIC_LESS_ARGS 2
#define MISER_TRAP_GENERIC_GREATER_ARGS 2
#define MISER_TRAP_GENERIC_LESS_EQ_ARGS 2
#define MISER_TRAP_GENERIC_GREATER_EQ_ARGS 2
#define MISER_TRAP_GENERIC_NUM_EQ_ARGS 2
#define MISER_TRAP_INTERRUPT_ARGS 1
#define MISER_TRAP_FINALIZERS_PENDING_ARGS 0
#define MISER_TRAP_GENERIC_ARITHMETIC_ARGS 3
#define MISER_TRAP_ELEMENT_TYPE_ERROR_ARGS 2
#define MISER_TRAP_SPECIAL_VARIABLES_EXHAUSTED_ARGS 1
#define MISER_TRAP_FOREIGN_VALUE_ERROR_ARGS 2
#define MISER_TRAP_UNSUPPORTED_FOREIGN_TYPE_ARGS 1
#define MISER_TRAP_TOO_MANY_VALUES_ARGS 1
#define MISER_TRAP_STRUCTURE_TYPE_ERROR_ARGS 2
#define MISER_TRAP_TOO_MANY_ARGUMENTS_ARGS 2
#define MISER_TRAP_BIND_GLOBAL_VARIABLE_ARGS 1
#define MISER_TRAP_GENERIC_NEGATE_ARGS 1
#define MISER_TRAP_FOREIGN_THREAD_ARGS 1

/* X(NAME, "name", number of arguments) */
#define MISER_TRAP_LIST(X) \
    X(TYPE_ERROR, "type-error", 2) \
    X(WRONG_ARGUMENT_COUNT, "wrong-argument-count", 2) \
    X(UNDEFINED_FUNCTION, "undefined-function", 1) \
    X(UNBOUND_VARIABLE, "unbound-variable", 1) \
    X(ODD_KEYWORD_ARGUMENTS, "odd-keyword-arguments", 1) \
    X(UNKNOWN_KEYWORD_ARGUMENT, "unknown-keyword-argument", 2) \
    X(INVALID_EXIT, "invalid-exit", 1) \
    X(CONTROL_STACK_EXHAUSTED, "control-stack-exhausted", 0) \
    X(HEAP_EXHAUSTED, "heap-exhausted", 1) \
    X(NOT_A_FUNCTION, "not-a-function", 1) \
    X(INDEX_OUT_OF_BOUNDS, "index-out-of-bounds", 3) \
    X(DIVISION_BY_ZERO, "division-by-zero", 3) \
    X(FLOATING_POINT_OVERFLOW, "floating-point-overflow", 3) \
    X(FLOATING_POINT_INVALID_OPERATION, "floating-point-invalid-operation", 3) \
    X(GENERIC_ADD, "generic-add", 2) \
    X(GENERIC_SUB, "generic-sub", 2) \
    X(GENERIC_MUL, "generic-mul", 2) \
    X(GENERIC_LESS, "generic-less", 2) \
    X(GENERIC_GREATER, "generic-greater", 2) \
    X(GENERIC_LESS_EQ, "generic-less-eq", 2) \
    X(GENERIC_GREATER_EQ, "generic-greater-eq", 2) \
    X(GENERIC_NUM_EQ, "generic-num-eq", 2) \
    X(INTERRUPT, "interrupt", 1) \
    X(FINALIZERS_PENDING, "finalizers-pending", 0) \
    X(GENERIC_ARITHMETIC, "generic-arithmetic", 3) \
    X(ELEMENT_TYPE_ERROR, "element-type-error", 2) \
    X(SPECIAL_VARIABLES_EXHAUSTED, "special-variables-exhausted", 1) \
    X(FOREIGN_VALUE_ERROR, "foreign-value-error", 2) \
    X(UNSUPPORTED_FOREIGN_TYPE, "unsupported-foreign-type", 1) \
    X(TOO_MANY_VALUES, "too-many-values", 1) \
    X(STRUCTURE_TYPE_ERROR, "structure-type-error", 2) \
    X(TOO_MANY_ARGUMENTS, "too-many-arguments", 2) \
    X(BIND_GLOBAL_VARIABLE, "bind-global-variable", 1) \
    X(GENERIC_NEGATE, "generic-negate", 1) \
    X(FOREIGN_THREAD, "foreign-thread", 1)

/* Primitives. */
/* Write bytes START to END of a string or u8-vector to descriptor FD. Return the number written. */
#define MISER_PRIM_WRITE_BYTES 0
/* Read up to END - START bytes into a u8-vector from descriptor FD. Return the number read, 0 at end of file, or NIL if an interrupt came first. */
#define MISER_PRIM_READ_BYTES 1
/* Exit the process with the fixnum status code. */
#define MISER_PRIM_EXIT 2
/* Collect garbage; with FULL true, also the image. Return NIL. */
#define MISER_PRIM_GC 3
/* Add two integers, returning a normalized integer. Numeric primitive arithmetic traps identify the operation by -(1 + primitive-number), unlike opcode traps. Primitives do not change the multiple values. */
#define MISER_PRIM_INTEGER_ADD 4
/* Subtract integer B from integer A. */
#define MISER_PRIM_INTEGER_SUBTRACT 5
/* Multiply two integers. */
#define MISER_PRIM_INTEGER_MULTIPLY 6
/* Return a fresh cons (quotient . remainder) from truncating integer A / B toward zero. The remainder is zero or has A's sign. Trap DIVISION-BY-ZERO if B is zero. */
#define MISER_PRIM_INTEGER_TRUNCATE 7
/* Negate an integer. */
#define MISER_PRIM_INTEGER_NEGATE 8
/* Compare two integers, returning the fixnum -1, 0, or 1. */
#define MISER_PRIM_INTEGER_COMPARE 9
/* Return the bitwise AND of two integers. */
#define MISER_PRIM_INTEGER_LOGAND 10
/* Return the bitwise inclusive OR of two integers. */
#define MISER_PRIM_INTEGER_LOGIOR 11
/* Return the bitwise exclusive OR of two integers. */
#define MISER_PRIM_INTEGER_LOGXOR 12
/* Return the bitwise complement of an integer. */
#define MISER_PRIM_INTEGER_LOGNOT 13
/* Arithmetically shift INTEGER by integer COUNT, left if positive and right if negative. Unrepresentably large nonzero left shifts trap HEAP-EXHAUSTED. */
#define MISER_PRIM_INTEGER_ASH 14
/* Return CL:INTEGER-LENGTH of an integer, as a fixnum. */
#define MISER_PRIM_INTEGER_LENGTH 15
/* Return CL:LOGCOUNT of an integer, as a fixnum. */
#define MISER_PRIM_INTEGER_LOGCOUNT 16
/* Convert an integer to a canonical double-float, rounded to nearest, ties to even. Overflow obeys the thread's float trap mask. */
#define MISER_PRIM_INTEGER_TO_DOUBLE 17
/* Convert an integer directly to a single-float, rounded to nearest, ties to even, without double rounding. Overflow obeys the thread's float trap mask. */
#define MISER_PRIM_INTEGER_TO_SINGLE 18
/* Truncate a single- or double-float to an integer. Nonfinite inputs always trap FLOATING-POINT-INVALID-OPERATION, even if float traps are masked. */
#define MISER_PRIM_FLOAT_TO_INTEGER 19
/* Return a double-float's exact bits as an unsigned 64-bit integer. */
#define MISER_PRIM_DOUBLE_BITS 20
/* Return the canonical double-float with unsigned 64-bit integer BITS, preserving zeros and NaN payloads. Out-of-range bits trap TYPE-ERROR. */
#define MISER_PRIM_BITS_DOUBLE 21
/* Return a single-float's exact bits as an unsigned 32-bit fixnum. */
#define MISER_PRIM_SINGLE_BITS 22
/* Return the single-float with unsigned 32-bit integer BITS, preserving zeros and NaN payloads. Out-of-range bits trap TYPE-ERROR. */
#define MISER_PRIM_BITS_SINGLE 23
/* Return #(significand exponent sign) for INTEGER-DECODE-FLOAT of a finite single- or double-float; all entries are fixnums. Sign is -1 or 1, including signed zero. Zero has significand and exponent 0; subnormal significands are not normalized. Nonfinite inputs always trap FLOATING-POINT-INVALID-OPERATION. */
#define MISER_PRIM_FLOAT_DECODE 24
/* Add two floats. Float arithmetic and libm primitives accept single- and double-floats, return single if all float arguments are single, otherwise double, and obey the thread's overflow, invalid, and division-by-zero trap mask. Quiet NaNs propagate without trapping. Numeric trap operations are -(1 + primitive-number); unary traps use fixnum 0 as their second operand. */
#define MISER_PRIM_FLOAT_ADD 25
/* Subtract float B from float A. */
#define MISER_PRIM_FLOAT_SUBTRACT 26
/* Multiply two floats. */
#define MISER_PRIM_FLOAT_MULTIPLY 27
/* Divide float A by float B. */
#define MISER_PRIM_FLOAT_DIVIDE 28
/* Return the real square root of FLOAT. */
#define MISER_PRIM_FLOAT_SQRT 29
/* Return the exponential of FLOAT. */
#define MISER_PRIM_FLOAT_EXP 30
/* Return the real natural logarithm of FLOAT. */
#define MISER_PRIM_FLOAT_LOG 31
/* Return the sine of FLOAT, in radians. */
#define MISER_PRIM_FLOAT_SIN 32
/* Return the cosine of FLOAT, in radians. */
#define MISER_PRIM_FLOAT_COS 33
/* Return the tangent of FLOAT, in radians. */
#define MISER_PRIM_FLOAT_TAN 34
/* Return the real arcsine of FLOAT, in radians. */
#define MISER_PRIM_FLOAT_ASIN 35
/* Return the real arccosine of FLOAT, in radians. */
#define MISER_PRIM_FLOAT_ACOS 36
/* Return the two-argument arctangent of floats Y and X, in radians. */
#define MISER_PRIM_FLOAT_ATAN2 37
/* Return the hyperbolic sine of FLOAT. */
#define MISER_PRIM_FLOAT_SINH 38
/* Return the hyperbolic cosine of FLOAT. */
#define MISER_PRIM_FLOAT_COSH 39
/* Return the hyperbolic tangent of FLOAT. */
#define MISER_PRIM_FLOAT_TANH 40
/* Return the inverse hyperbolic sine of FLOAT. */
#define MISER_PRIM_FLOAT_ASINH 41
/* Return the real inverse hyperbolic cosine of FLOAT. */
#define MISER_PRIM_FLOAT_ACOSH 42
/* Return the real inverse hyperbolic tangent of FLOAT. */
#define MISER_PRIM_FLOAT_ATANH 43
/* Return float BASE raised to float POWER in the real domain. */
#define MISER_PRIM_FLOAT_POW 44
/* Round FLOAT down, returning an integer-valued float. */
#define MISER_PRIM_FLOAT_FLOOR 45
/* Round FLOAT up, returning an integer-valued float. */
#define MISER_PRIM_FLOAT_CEILING 46
/* Multiply FLOAT by 2 raised to integer EXPONENT, rounding once in FLOAT's format. Underflow is masked; overflow obeys the thread's float trap mask. */
#define MISER_PRIM_FLOAT_SCALE 47
/* Coerce a single- or double-float to a canonical double-float. */
#define MISER_PRIM_FLOAT_TO_DOUBLE 48
/* Coerce a single- or double-float to single, rounded to nearest, ties to even, including subnormals. Overflow obeys the thread's float trap mask. */
#define MISER_PRIM_FLOAT_TO_SINGLE 49
/* Return a fixnum category: 0 zero, 1 subnormal, 2 normal, 3 infinity, 4 NaN; add 8 if the sign bit is set. Classification does not signal float exceptions. */
#define MISER_PRIM_FLOAT_CLASSIFY 50
/* Write the objects reachable from the roots to an image file named by the string PATH, with FUNCTION as its initial function, and exit with status 0. Return -1 if the image cannot be written. */
#define MISER_PRIM_SAVE_IMAGE 51
/* Return the relocation counter, a fixnum that changes when objects move. */
#define MISER_PRIM_RELOCATION_COUNTER 52
/* A new template with the constants of the simple vector and the bytes of the u8-vector. */
#define MISER_PRIM_MAKE_TEMPLATE 53
/* Return image root number INDEX. */
#define MISER_PRIM_ROOT 54
/* Set image root number INDEX to VALUE and return VALUE. */
#define MISER_PRIM_SET_ROOT 55
/* Return the word of OBJECT shifted right by 3, a fixnum that identifies a pointer by its address, which is stable until the image is saved or relocated. */
#define MISER_PRIM_ADDRESS 56
/* Return a new string whose UTF-8 encoding is bytes START to END of the u8-vector or string OBJECT, which must be valid WTF-8. END can be NIL for the end of a string. */
#define MISER_PRIM_STRING_FROM_BYTES 57
/* Return a new weak vector of LENGTH elements, all NIL, of the weakness kind WEAKNESS, one of the WEAKNESS- constants. */
#define MISER_PRIM_MAKE_WEAK_VECTOR 58
/* Open the file named by the string PATH as the OPEN- FLAGS say, and return its descriptor. The OS- primitives return a negative fixnum error code if they fail. */
#define MISER_PRIM_OS_OPEN 59
/* Close the descriptor FD and return 0. */
#define MISER_PRIM_OS_CLOSE 60
/* Move FD's position to OFFSET from the start (WHENCE 0), the current position (1), or the end (2), and return the new position. */
#define MISER_PRIM_OS_SEEK 61
/* Return the size in bytes of the file open as FD. */
#define MISER_PRIM_OS_FILE_SIZE 62
/* Return T if FD is a terminal, else NIL. */
#define MISER_PRIM_OS_TERMINAL_P 63
/* Return #(kind size write-date) for the file PATH, where kind is 0 for a file, 1 for a directory, and 2 otherwise, and the write date is a universal time; NIL if there is none. */
#define MISER_PRIM_OS_STAT 64
/* Delete the file PATH and return 0. */
#define MISER_PRIM_OS_DELETE_FILE 65
/* Rename the file FROM to TO, replacing any file TO, and return 0. */
#define MISER_PRIM_OS_RENAME_FILE 66
/* Make the directory PATH and return 0. */
#define MISER_PRIM_OS_MAKE_DIRECTORY 67
/* Delete the empty directory PATH and return 0. */
#define MISER_PRIM_OS_DELETE_DIRECTORY 68
/* Delete the directory PATH and everything in it, and return 0. A symbolic link, or on Windows a junction or other reparse point, in the tree is deleted, never what it points to; PATH itself must be a directory, not a link to one. */
#define MISER_PRIM_OS_DELETE_TREE 69
/* Return a simple vector of the names in the directory PATH, other than . and ..; NIL if there is no such directory. */
#define MISER_PRIM_OS_LIST_DIRECTORY 70
/* With PATH NIL, return the current directory; else make PATH current and return 0. */
#define MISER_PRIM_OS_CURRENT_DIRECTORY 71
/* Return the absolute name of the existing file PATH, with links resolved. */
#define MISER_PRIM_OS_TRUENAME 72
/* Return the current time as a universal time. */
#define MISER_PRIM_OS_UNIVERSAL_TIME 73
/* Return the time in microseconds from an arbitrary start, never decreasing. */
#define MISER_PRIM_OS_REAL_TIME 74
/* Return the processor time used by the process, in microseconds. */
#define MISER_PRIM_OS_RUN_TIME 75
/* Sleep for MICROSECONDS, or until an interrupt, and return 0. */
#define MISER_PRIM_OS_SLEEP 76
/* Return the value of the environment variable NAME, or NIL. */
#define MISER_PRIM_OS_GETENV 77
/* Set the environment variable NAME to the string VALUE, or remove it if VALUE is NIL, and return 0. */
#define MISER_PRIM_OS_SETENV 78
/* Return the command-line arguments as a simple vector of strings. */
#define MISER_PRIM_OS_COMMAND_LINE 79
/* Return #(os architecture host-name) as strings, such as #("linux" "x86-64" "box"). */
#define MISER_PRIM_OS_MACHINE_INFO 80
/* Return a string describing the error CODE. */
#define MISER_PRIM_OS_ERROR_MESSAGE 81
/* Store ITEM in elements START to END of a simple vector, string, or specialized vector, and return the vector. */
#define MISER_PRIM_FILL_VECTOR 82
/* Copy elements SOURCE-START to SOURCE-END of SOURCE to TARGET from TARGET-START, as if through a temporary vector, and return TARGET. Each is a simple vector, string, or specialized vector, of any kind. */
#define MISER_PRIM_REPLACE_VECTOR 83
/* Make a complex with raw float components. Both arguments must be floats; the result has single components if both are single, otherwise double. */
#define MISER_PRIM_FLOAT_COMPLEX 84
/* Return component INDEX (0 real, 1 imaginary) of any complex representation as a tagged Lisp value, preserving the component's exact float bits. */
#define MISER_PRIM_COMPLEX_PART 85
/* Start a process running PROGRAM, a simple vector of strings whose first names the program, which is looked for in PATH if SEARCH is true, or a string, a command for the system's shell, in the directory DIRECTORY, or the current one if it is NIL. ENVIRONMENT is a simple vector of NAME=VALUE strings, the whole environment of the process, or NIL for the VM's own. Each of INPUT, OUTPUT, and ERROR is NIL to share the VM's stream, T for a new pipe, a descriptor, or SPAWN-NULL; ERROR may also be SPAWN-OUTPUT. If GROUP is true, the process leads a new process group. Return #(pid input output error), with the VM's descriptor for each pipe and NIL for the rest, or NIL if there is no such program. */
#define MISER_PRIM_OS_SPAWN 86
/* Return the exit status of process PID, which OS-SPAWN started, waiting for it to exit if BLOCK is true: its exit code, or 256 plus the signal that ended it. Return NIL if it has not exited, or if an interrupt came first. */
#define MISER_PRIM_OS_WAIT 87
/* Send the signal numbered SIGNAL to process PID and return 0. On Windows, any signal ends the process, with exit status 256 plus SIGNAL. */
#define MISER_PRIM_OS_KILL 88
/* Return the descriptor of a new TCP socket, or with DATAGRAM true a UDP socket, for IPv4 if FAMILY is 4 or IPv6 if it is 6. A socket's address is a u8-vector of 4 or 16 bytes and a port. */
#define MISER_PRIM_OS_SOCKET 89
/* Give socket FD the ADDRESS and PORT, where port 0 picks a free one, and return 0. */
#define MISER_PRIM_OS_BIND 90
/* Make socket FD accept connections, BACKLOG of them waiting, and return 0. */
#define MISER_PRIM_OS_LISTEN 91
/* Connect socket FD to ADDRESS and PORT, and return 0. */
#define MISER_PRIM_OS_CONNECT 92
/* Return the descriptor of a new socket for the next connection to socket FD, or NIL if an interrupt came first. */
#define MISER_PRIM_OS_ACCEPT 93
/* Return #(address port) of socket FD, or with PEER true, of the socket connected to it. */
#define MISER_PRIM_OS_SOCKET_ADDRESS 94
/* Send bytes START to END of a string or u8-vector from socket FD as a datagram to ADDRESS and PORT, or on a connected socket if ADDRESS and PORT are both NIL, and return the number sent. */
#define MISER_PRIM_OS_SEND_TO 95
/* Receive a datagram on socket FD into bytes START to END of a u8-vector. Return #(count address port) with the sender's address, or NIL if an interrupt came first. */
#define MISER_PRIM_OS_RECEIVE_FROM 96
/* Return a simple vector of the addresses of the host named by the string HOST, NIL if there are none, or a negative error code. */
#define MISER_PRIM_OS_LOOKUP 97
/* Wait until a descriptor in the simple vector FDS can be read without blocking, or for TIMEOUT microseconds unless it is NIL. Return a simple vector of T for each one that can and NIL for the others, or NIL if an interrupt came first. On Windows, the descriptors must be sockets. */
#define MISER_PRIM_OS_POLL 98
/* Set the SOCKET- OPTION of socket FD to VALUE (boolean for flag options, nonnegative fixnum or NIL for timeout/buffer options), and return 0. */
#define MISER_PRIM_OS_SOCKET_OPTION 99
/* Stop receiving (DIRECTION 0), sending (1), or both (2) on socket FD, and return 0. */
#define MISER_PRIM_OS_SHUTDOWN 100
/* Return #(seconds-west dst-p) for the local time zone at UNIVERSAL-TIME: how many seconds local time was behind UTC then, counting daylight saving time, and whether daylight saving time was in effect. */
#define MISER_PRIM_OS_LOCAL_TIME_ZONE 101
/* Return SYMBOL's value in the current thread: its innermost binding there, or else its global value. Return the unbound marker if it has none. */
#define MISER_PRIM_SYMBOL_VALUE 102
/* Set SYMBOL's value in the current thread, its innermost binding there or else its global value, to VALUE, and return VALUE. */
#define MISER_PRIM_SET_SYMBOL_VALUE 103
/* Return a new u8-vector of the COUNT bytes of the image's cold section from OFFSET, or as many as there are, or NIL if OFFSET is not before its end. */
#define MISER_PRIM_COLD_BYTES 104
/* Return a simple vector of up to COUNT frames of the register stack, outward from frame START, where frame 0 is the one that calls this primitive and the VM's base frame is not one: for each, its function and the fixnum byte offset in that function's code of the instruction after the one it is running. */
#define MISER_PRIM_FRAMES 105
/* Start a thread that calls FUNCTION with no arguments, and return its id, a fixnum, or a negative error code. JOIN-THREAD releases the thread once it is done. */
#define MISER_PRIM_MAKE_THREAD 106
/* Wait for thread ID to finish, release it, and return T; NIL if there is no such thread to join. */
#define MISER_PRIM_JOIN_THREAD 107
/* Return the id of the current thread. */
#define MISER_PRIM_CURRENT_THREAD 108
/* Let other threads run, and return NIL. */
#define MISER_PRIM_THREAD_YIELD 109
/* Make thread ID take an INTERRUPT trap at its next safepoint at cleanup depth 0, ending a PARK that it waits in at that depth, and return T; NIL if there is no such thread. */
#define MISER_PRIM_INTERRUPT_THREAD 110
/* Wait while word INDEX of OBJECT, numbered as OBJECT-REF numbers them, is EQ to EXPECTED, until UNPARK of that word, an interrupt at cleanup depth 0, or TIMEOUT microseconds unless it is NIL. Return NIL if the time ran out, else T, which can also happen for no reason. */
#define MISER_PRIM_PARK 111
/* Wake the threads that PARK waits in for word INDEX of OBJECT, and return NIL. */
#define MISER_PRIM_UNPARK 112
/* If word INDEX of OBJECT, numbered as OBJECT-REF numbers them, is EQ to OLD, set it to NEW, atomically. Return the word's previous value, which is OLD if the word was set. */
#define MISER_PRIM_COMPARE_AND_SWAP 113
/* Compare and swap SYMBOL's value in the current thread, its innermost binding there or else its global value, as COMPARE-AND-SWAP does. */
#define MISER_PRIM_CAS_SYMBOL_VALUE 114
/* Add the fixnum DELTA to the fixnum in word INDEX of OBJECT atomically, wrapping around if the sum is not a fixnum, and return the sum. */
#define MISER_PRIM_ATOMIC_ADD 115
/* Make every memory access before it come before every one after it, for every thread, and return NIL. */
#define MISER_PRIM_MEMORY_BARRIER 116
/* Write an image as SAVE-IMAGE does, with FLAGS a sum of IMAGE- flags, whose main thread gets a control stack of the fixnum CONTROL-STACK-SIZE megabytes, or the VM's default if it is 0, and return 0, or a negative error code, instead of exiting. */
#define MISER_PRIM_WRITE_IMAGE 117
/* Return the absolute name of the running VM's file, or a negative error code. */
#define MISER_PRIM_OS_EXECUTABLE_PATH 118
/* Return the id of the VM's process. */
#define MISER_PRIM_OS_PROCESS_ID 119
/* Return a simple vector of the program's command-line arguments: those after the VM's options and the world's name, if one is given, or all of them after the VM's name if the image is an application's in the VM's file. */
#define MISER_PRIM_IMAGE_ARGUMENTS 120
/* Let the file named by PATH run as a program, and return 0, or a negative error code. */
#define MISER_PRIM_OS_MAKE_EXECUTABLE 121
/* Return a new simple vector of the bytes allocated since the last collection, the bytes allocated in all, the bytes that the last collection found live, the number of collections, the microseconds spent collecting in all, and the bytes of memory the heap holds. */
#define MISER_PRIM_HEAP_STATISTICS 122
/* Copy bytes SOURCE-START to SOURCE-END of SOURCE, the UTF-8 encoding of a string or a u8-vector, to the u8-vector TARGET from TARGET-START, as memmove does, and return TARGET. */
#define MISER_PRIM_REPLACE_BYTES 123
/* Open the shared library named by the string PATH, or the program itself if PATH is NIL, and return a foreign pointer to it, or a string that says why it cannot be opened. */
#define MISER_PRIM_FOREIGN_LIBRARY_OPEN 124
/* Return a foreign pointer to the symbol of LIBRARY named by the string NAME, or NIL. If LIBRARY is NIL, search only the VM's built-in symbols. */
#define MISER_PRIM_FOREIGN_LIBRARY_SYMBOL 125
/* Close LIBRARY, and return T, or NIL if it cannot be closed. */
#define MISER_PRIM_FOREIGN_LIBRARY_CLOSE 126
/* Return a new foreign pointer to the integer ADDRESS. */
#define MISER_PRIM_MAKE_FOREIGN_POINTER 127
/* Return the address of the foreign POINTER, an integer. */
#define MISER_PRIM_FOREIGN_POINTER_ADDRESS 128
/* Return the value of the FOREIGN-TYPE- TYPE at OFFSET bytes from the foreign POINTER. */
#define MISER_PRIM_FOREIGN_REF 129
/* Store VALUE as the FOREIGN-TYPE- TYPE at OFFSET bytes from the foreign POINTER, and return VALUE. */
#define MISER_PRIM_FOREIGN_SET 130
/* Return a foreign pointer to BYTES bytes of new foreign memory, or NIL if there is none. */
#define MISER_PRIM_FOREIGN_ALLOC 131
/* Free the foreign memory that FOREIGN-ALLOC gave, and return NIL. */
#define MISER_PRIM_FOREIGN_FREE 132
/* Return a foreign pointer to the data of a simple specialized vector or the NUL-terminated UTF-8 bytes of a simple string. The pointer does not keep VECTOR alive. */
#define MISER_PRIM_VECTOR_DATA_POINTER 133
/* Call the foreign FUNCTION with the simple vector of ARGUMENTS, as SIGNATURE, a u8-vector of the FOREIGN-TYPE- result type and argument types, says, and return its result, NIL for VOID. */
#define MISER_PRIM_FOREIGN_CALL 134
/* Return a foreign pointer to a foreign function, with SIGNATURE as FOREIGN-CALL takes it, that calls FUNCTION, or NIL if the VM has no libffi. */
#define MISER_PRIM_FOREIGN_CALLBACK 135
/* Return the current thread's mask of the float traps that are enabled, of the FLOAT-TRAP- bits, and make MASK the mask, unless MASK is NIL. */
#define MISER_PRIM_FLOAT_TRAPS 136
/* Return the current thread's cleanup depth. */
#define MISER_PRIM_CLEANUP_DEPTH 137
/* Make the fixnum DEPTH, at least 0, the current thread's cleanup depth, and return DEPTH. */
#define MISER_PRIM_SET_CLEANUP_DEPTH 138
/* Check the world file open on FD, or if FD is NIL, the file named by the string PATH or PATH with .mir added. Return NIL if this VM can run it, or a string that says why not, leaving FD open at its original position. If START is true and the world can run, instead of returning, take ownership of the file, use PATH for its name on the command line, unload the image, and call the initial function of the new world, whose program arguments are the strings of the simple vector ARGUMENTS, with a control stack of the fixnum CONTROL-STACK-SIZE megabytes, or the world's own if it is NIL. Only the main thread, with no other thread running, can do this. */
#define MISER_PRIM_RUN_WORLD 139
/* Return a new u8-vector of the 32 bytes of the SHA-256 digest of bytes START to END of a u8-vector or of the UTF-8 encoding of a string. */
#define MISER_PRIM_SHA256 140
/* Clear the entries of weak vectors for the objects that the image's roots, with OBJECT in place of root INITIAL-FUNCTION, do not reach, as a full collection would if the threads were not roots, but leave weak pointers alone; then collect garbage as GC does with FULL true. Return T, or NIL, having done nothing, if memory ran out. Stripping calls it, so that a saved program keeps no symbol that only the program that saves it refers to. */
#define MISER_PRIM_WEAKEN_FROM_ROOTS 141
/* Rename the file FROM to TO, replacing the file TO, and give FROM the permissions of TO, and its owner where the process can; and return 0. */
#define MISER_PRIM_OS_REPLACE_FILE 142
/* Store in the first COUNT bits of the bit vector RESULT the bits that the fixnum TABLE makes of those of the bit vectors A and B: bit 2a+b of TABLE for bits a and b. Return RESULT. */
#define MISER_PRIM_BIT_BOOLE 143
/* Return a simple vector of four fixnums describing this VM's FFI: capability bits (FFI-CAP-LIBFFI, FFI-CAP-DYNAMIC-LOADING), sizeof(long), sizeof(wchar_t), and 1 if C char is signed or 0 otherwise. */
#define MISER_PRIM_FFI_INFO 144
/* Call the variadic foreign FUNCTION with the simple vector of ARGUMENTS, as SIGNATURE, a u8-vector of the FOREIGN-TYPE- result type and argument types, says, with FIXED-COUNT fixed arguments and the rest variadic, and return its result, NIL for VOID. */
#define MISER_PRIM_FOREIGN_CALL_VAR 145
/* Return the current thread's OS error code (errno on POSIX, GetLastError on Windows) saved by the most recent FOREIGN-CALL or FOREIGN-CALL-VAR. If VALUE is not NIL, set both the saved code and the thread's OS error code to the fixnum VALUE first. */
#define MISER_PRIM_FOREIGN_LAST_ERROR 146
/* Call the foreign FUNCTION using a SIGNATURE simple vector of foreign type descriptors (each a FOREIGN-TYPE- fixnum or a non-empty simple vector of field descriptors for a C struct), optional FIXED-COUNT fixnum for variadic calls or NIL, simple vector ARGUMENTS (Lisp values for scalars, non-null foreign pointers for structs), and RESULT-BUFFER (a non-null foreign pointer if the return type is a struct, or NIL otherwise). Return the result, NIL for VOID, or RESULT-BUFFER for a struct return. Requires libffi. */
#define MISER_PRIM_FOREIGN_CALL_STRUCT 147
/* Connect socket FD to ADDRESS and PORT, waiting at most TIMEOUT microseconds unless it is NIL, and return 0, NIL if interrupted, or a negative error code. When ADDRESS is NIL, resume waiting on an already-initiated connect on FD. */
#define MISER_PRIM_OS_CONNECT_TIMEOUT 148
/* Return the value of the SOCKET- OPTION of socket FD (0 or 1 for flag options, microseconds for timeouts, bytes for buffer sizes), or a negative error code. */
#define MISER_PRIM_OS_GET_SOCKET_OPTION 149
/* Return the host name for the 4- or 16-byte u8-vector ADDRESS, or a negative error code. */
#define MISER_PRIM_OS_REVERSE_LOOKUP 150
/* Return the SOCKET-ERROR- kind of the negative OS error CODE. */
#define MISER_PRIM_OS_SOCKET_ERROR_KIND 151
/* Accept the next connection on listening socket FD without blocking, returning its descriptor, NIL if interrupted, or a negative error code (such as EAGAIN/WSAEWOULDBLOCK if none is waiting). */
#define MISER_PRIM_OS_ACCEPT_NONBLOCKING 152
/* Stop the world and write into the simple vector BUFFER, for each other thread with a Lisp stack, its id, T if in the system or NIL otherwise, a frame count, the template last saved at the time of the request (possibly stale), the microseconds from request to poll, and one template and byte offset pair per frame as in FRAMES, innermost first. A thread that did not stop at a poll gives NIL and 0 for the request. Negate the count if the positive fixnum DEPTH cut the stack short. Return the number of words written, or NIL if the buffer was too small, in which case discard its contents. */
#define MISER_PRIM_THREAD_FRAMES 153
/* Like PARK, but use a high-resolution timer for finite waits. Return a negative OS error code if the timer cannot be used. UNPARK wakes both kinds of waiters. */
#define MISER_PRIM_PARK_PRECISE 154
/* Return pairs of caller-relative frame index and active catch tag, innermost first, as a simple vector. Exclude catches beyond a foreign callback boundary. */
#define MISER_PRIM_FRAME_CATCHES 155
/* Return T if SYMBOL has the global flag set, else NIL. */
#define MISER_PRIM_SYMBOL_GLOBAL_P 156
/* Set SYMBOL's global flag if FLAG is true and SYMBOL has no thread-local index, returning T if set or NIL if SYMBOL already has a thread-local index; or clear the global flag and return NIL if FLAG is NIL. */
#define MISER_PRIM_SET_SYMBOL_GLOBAL 157
/* Fill bytes START to END of the u8-vector OBJECT with cryptographically strong random bytes from the operating system, and return 0, or a negative error code. */
#define MISER_PRIM_OS_RANDOM_BYTES 158
/* Return a simple vector of NAME=VALUE strings of the process environment, or a negative error code. */
#define MISER_PRIM_OS_ENVIRON 159
/* Return the current Unix time in microseconds since 1970 began, GMT. */
#define MISER_PRIM_OS_UNIX_TIME_MICROSECONDS 160
/* Save the current terminal mode and enable raw virtual-terminal mode on standard input and output, installing a SIGWINCH resize watcher on POSIX. Return 0, or a negative error code. */
#define MISER_PRIM_OS_TERM_ENABLE_RAW 161
/* Restore the terminal mode saved by OS-TERM-ENABLE-RAW and clean up its resize watcher. Return 0, or a negative error code. */
#define MISER_PRIM_OS_TERM_DISABLE_RAW 162
/* Return #(rows cols) for the current terminal size in character cells, or NIL if not a terminal. */
#define MISER_PRIM_OS_TERM_SIZE 163
/* Wait up to TIMEOUT microseconds (NIL to wait indefinitely, 0 to poll) for raw terminal input into bytes START to END of the u8-vector OBJECT. Return a positive fixnum byte count on data, 0 on EOF, NIL on timeout, T on terminal resize, a cons on interrupt, or a negative OS error code. */
#define MISER_PRIM_OS_TERM_READ 164
/* Compare bytes A-START to A-END of string or u8-vector A against bytes B-START to B-END of string or u8-vector B lexicographically as unsigned bytes. Return 0 if equal, -(k + 1) if A < B at relative byte offset k, or +(k + 1) if A > B at relative byte offset k. Here and in the other primitives that read bytes, NIL as the end stands for all bytes. */
#define MISER_PRIM_COMPARE_BYTES 165
/* Return the 32-bit hash of bytes START to END of the string or u8-vector OBJECT, as the header of a symbol with that name holds it. */
#define MISER_PRIM_NAME_HASH 166
/* Look up ARG's current wrapper in the 1-key CLOS dispatch cache held in CELL; return the entry's value, T if ARG needs the Lisp wrapper fallback, or NIL. */
#define MISER_PRIM_CLOS_LOOKUP_1 167
/* Look up ARG1 and ARG2's current wrappers in the 2-key CLOS dispatch cache held in CELL; return the entry's value, T if either argument needs the Lisp wrapper fallback, or NIL. */
#define MISER_PRIM_CLOS_LOOKUP_2 168
/* Atomically install the file FROM at TO only if TO does not already exist, removing FROM on success and failing without modifying TO or FROM if TO exists; and return 0. */
#define MISER_PRIM_OS_INSTALL_FILE 169
/* Return a new temporary file descriptor open for reading and writing, or a negative error code. The system removes the file when its last handle and mapping are gone. */
#define MISER_PRIM_OS_OPEN_TEMPORARY_FILE 170
/* Return true if the running VM includes the JIT. */
#define MISER_PRIM_JIT_AVAILABLE_P 171
/* Return true if this thread may enter native code. */
#define MISER_PRIM_JIT_ENABLED_P 172
/* Enable or disable native execution in this VM. Return NIL. */
#define MISER_PRIM_SET_JIT_ENABLED 173
/* Set the thread's local JIT inhibition and return the old setting. */
#define MISER_PRIM_SET_JIT_INHIBITED 174
/* Discard the shared native code and all threads' cached entries. Return NIL. */
#define MISER_PRIM_JIT_CLEAR_CACHE 175
/* Return true if a body or loop of FUNCTION has native code. */
#define MISER_PRIM_JIT_COMPILED_P 176
/* For NIL return #(blocks bytes compilations evictions thread-entries); for a function, return #(body-p bytes loops bytecode-bytes rejection). See src/ext/jit.lisp. */
#define MISER_PRIM_JIT_DEBUG_INFO 177
/* Return the nonnegative greatest common divisor of two integers, zero if both are zero. */
#define MISER_PRIM_INTEGER_GCD 178
/* Return the operating system's own descriptor of the socket FD, a non-negative integer: FD itself on POSIX, the SOCKET on Windows; or a negative error code if FD is not an open socket. */
#define MISER_PRIM_OS_SOCKET_DESCRIPTOR 179
/* Forget the socket FD without closing it, as OS-CLOSE forgets a descriptor that it closes, and return the operating system's own descriptor of it, as OS-SOCKET-DESCRIPTOR does: the caller then owns that descriptor. Return a negative error code, having changed nothing, if FD is not an open socket. */
#define MISER_PRIM_OS_DETACH_SOCKET 180
/* Relocate the image in the u8-vector BYTES in place to preferred base BASE, a nonnegative fixnum multiple of SEGMENT-ALIGNMENT, and return NIL, or a string describing why BYTES cannot be rebased. */
#define MISER_PRIM_REBASE_IMAGE 181
/* Return the least number of bytes to allocate between collections if WHICH is 0, or that number as a percentage of the live bytes, 0 if automatic, if WHICH is 1. Unless VALUE is NIL, set it to the fixnum VALUE first. */
#define MISER_PRIM_GC_SETTING 182
/* Return a new string of characters START to END, or to the last if END is NIL, of the simple STRING. */
#define MISER_PRIM_SUBSTRING 183
/* Return a new string of the characters of the simple STRING, with those from START to END, or to the last if END is NIL, in upper case if MAP is 1, in lower case if MAP is 2, or in reverse order if MAP is 3. */
#define MISER_PRIM_MAPPED_STRING 184
/* Return a new simple string of LENGTH characters, each CHARACTER. */
#define MISER_PRIM_FILLED_STRING 185
/* Return T if the simple strings A and B have the same characters, or NIL. */
#define MISER_PRIM_SAME_STRING_P 186
/* Copy the UTF-8 encoding of characters START to END, or to the last if END is NIL, of the simple STRING to the u8-vector TARGET from TARGET-START, and return the index after it; or if it does not fit, return minus the number of bytes it takes. */
#define MISER_PRIM_ENCODE_STRING 187
/* Compare characters A-START to A-END of the simple string A with characters B-START to B-END of the simple string B, or their uppercase counterparts if FOLDED is true; NIL as the end stands for the length. Return 0 if they are the same, -(k + 1) if those of A are less and the k-th from A-START is the first that differs, or k + 1 if they are greater. */
#define MISER_PRIM_COMPARE_STRINGS 188
/* Return the hash for EQUALP of the simple STRING. */
#define MISER_PRIM_FOLDED_HASH 189
/* Return the number of characters whose encodings are bytes START to END of the string or u8-vector OBJECT. */
#define MISER_PRIM_COUNT_CHARACTERS 190
/* Return the index, from B-START, of the first place in characters B-START to B-END of the simple string B with characters A-START to A-END of the simple string A, or of the last if FROM-END is true, or NIL if there is none. Compare uppercase counterparts if FOLDED is true. Either can be a u8-vector, whose bytes stand for characters. */
#define MISER_PRIM_SEARCH_STRING 191
/* Return the symbol named by the simple string NAME, whose hash is HASH, in the symbol table TABLE of a package, or 0. */
#define MISER_PRIM_FIND_IN_TABLE 192
/* Return the symbol accessible in PACKAGE whose name is bytes START to END of the string or u8-vector NAME, or 0. SYMBOL-STATUS returns where it was. */
#define MISER_PRIM_FIND_SYMBOL 193
/* Return the word of VECTOR, the pairs of an EQUAL hash table with the index INDEX, that holds the simple string KEY, searching from SLOT; or -1 minus the empty slot that ends the search; or NIL if there is a key that is neither a string nor a symbol before that. */
#define MISER_PRIM_PROBE_STRING 194
/* Return a new string of the characters of the list of simple strings STRINGS, or NIL if it holds anything else. */
#define MISER_PRIM_CONCATENATED_STRING 195
/* Return a new string of the digits of INTEGER in BASE, from 2 to 36, with a minus sign if it is negative; or NIL if it is longer than 3840 bits and BASE is not a power of two. */
#define MISER_PRIM_INTEGER_DIGITS 196
/* Return true if STRING can be printed between double quotes as it is, if QUOTED is true; or else if it is an ASCII letter in uppercase and then only such letters, digits, and punctuation that the standard syntax reads as part of a symbol. */
#define MISER_PRIM_READS_AS_WRITTEN 197
/* Return the rational A / B if A, B and it are rationals with fixnum parts, or else NIL. B can be zero, and A and B any objects. */
#define MISER_PRIM_DIVIDE_RATIONALS 198
/* Return where the last FIND-SYMBOL of this thread found its symbol: 0 nowhere, 1 among the external symbols, 2 among the internal ones, or 3 in a package that the package uses. */
#define MISER_PRIM_SYMBOL_STATUS 199
/* Return what the simple vector TABLE, pairs of a simple string and a value, holds for bytes START to END of the string or u8-vector NAME, or NIL. The search starts at the hash of the name, modulo the number of pairs, a power of two, and ends at NIL. */
#define MISER_PRIM_FIND_NAMED 200
/* Return a new string of the first COUNT elements of the simple vector VECTOR, or NIL if one is not a character. */
#define MISER_PRIM_STRING_FROM_ELEMENTS 201
/* Return the word of VECTOR, the pairs of the hash table TABLE, that holds KEY; or a negative fixnum if TABLE does not have KEY; or NIL if only Lisp code can tell. */
#define MISER_PRIM_PROBE_TABLE 202
/* Return the index of the first character of the simple string STRING from START on that is not a digit in BASE, or END; or NIL if STRING is not ASCII. */
#define MISER_PRIM_DIGITS_END 203
/* Return the integer that the characters of the simple string STRING from START to END, digits in BASE, denote; or NIL if STRING is not ASCII or there is another character. The time is quadratic. */
#define MISER_PRIM_DIGITS_INTEGER 204
/* Return a hash of INTEGER of 28 bits, which for a fixnum is its low bits. */
#define MISER_PRIM_INTEGER_HASH 205
/* Return the SIZE bits of INTEGER from POSITION on, both nonnegative fixnums, as CL:LDB does. */
#define MISER_PRIM_INTEGER_FIELD 206
/* Return a cons of the string of the fewest decimal digits that read back as the magnitude of FLOAT, which is finite and not zero, and the position of the decimal point in it. */
#define MISER_PRIM_FLOAT_DECIMAL 207
/* Return the double-float, or if SINGLE-P is true the single-float, nearest to INTEGER times ten to the SCALE; or NIL if that is zero or infinite, or if INTEGER is negative or has over 256 bits. */
#define MISER_PRIM_DECIMAL_FLOAT 208
/* Return the double-float, or if SINGLE-P is true the single-float, nearest to the quotient of the integers NUMERATOR and DENOMINATOR; or NIL if that is zero or infinite, or if one is over 1536 bits. */
#define MISER_PRIM_RATIO_FLOAT 209
/* Return the exact rational value of FLOAT, which is finite. */
#define MISER_PRIM_FLOAT_RATIONAL 210
/* Return the string of the decimal digits of the magnitude of the finite FLOAT times ten to the PLACES, a nonnegative fixnum, rounded to an integer, ties to even; or NIL if that takes long integers. */
#define MISER_PRIM_FLOAT_FIXED 211
#define MISER_PRIM_COUNT 212
#define MISER_PRIM_WRITE_BYTES_ARGS 4
#define MISER_PRIM_READ_BYTES_ARGS 4
#define MISER_PRIM_EXIT_ARGS 1
#define MISER_PRIM_GC_ARGS 1
#define MISER_PRIM_INTEGER_ADD_ARGS 2
#define MISER_PRIM_INTEGER_SUBTRACT_ARGS 2
#define MISER_PRIM_INTEGER_MULTIPLY_ARGS 2
#define MISER_PRIM_INTEGER_TRUNCATE_ARGS 2
#define MISER_PRIM_INTEGER_NEGATE_ARGS 1
#define MISER_PRIM_INTEGER_COMPARE_ARGS 2
#define MISER_PRIM_INTEGER_LOGAND_ARGS 2
#define MISER_PRIM_INTEGER_LOGIOR_ARGS 2
#define MISER_PRIM_INTEGER_LOGXOR_ARGS 2
#define MISER_PRIM_INTEGER_LOGNOT_ARGS 1
#define MISER_PRIM_INTEGER_ASH_ARGS 2
#define MISER_PRIM_INTEGER_LENGTH_ARGS 1
#define MISER_PRIM_INTEGER_LOGCOUNT_ARGS 1
#define MISER_PRIM_INTEGER_TO_DOUBLE_ARGS 1
#define MISER_PRIM_INTEGER_TO_SINGLE_ARGS 1
#define MISER_PRIM_FLOAT_TO_INTEGER_ARGS 1
#define MISER_PRIM_DOUBLE_BITS_ARGS 1
#define MISER_PRIM_BITS_DOUBLE_ARGS 1
#define MISER_PRIM_SINGLE_BITS_ARGS 1
#define MISER_PRIM_BITS_SINGLE_ARGS 1
#define MISER_PRIM_FLOAT_DECODE_ARGS 1
#define MISER_PRIM_FLOAT_ADD_ARGS 2
#define MISER_PRIM_FLOAT_SUBTRACT_ARGS 2
#define MISER_PRIM_FLOAT_MULTIPLY_ARGS 2
#define MISER_PRIM_FLOAT_DIVIDE_ARGS 2
#define MISER_PRIM_FLOAT_SQRT_ARGS 1
#define MISER_PRIM_FLOAT_EXP_ARGS 1
#define MISER_PRIM_FLOAT_LOG_ARGS 1
#define MISER_PRIM_FLOAT_SIN_ARGS 1
#define MISER_PRIM_FLOAT_COS_ARGS 1
#define MISER_PRIM_FLOAT_TAN_ARGS 1
#define MISER_PRIM_FLOAT_ASIN_ARGS 1
#define MISER_PRIM_FLOAT_ACOS_ARGS 1
#define MISER_PRIM_FLOAT_ATAN2_ARGS 2
#define MISER_PRIM_FLOAT_SINH_ARGS 1
#define MISER_PRIM_FLOAT_COSH_ARGS 1
#define MISER_PRIM_FLOAT_TANH_ARGS 1
#define MISER_PRIM_FLOAT_ASINH_ARGS 1
#define MISER_PRIM_FLOAT_ACOSH_ARGS 1
#define MISER_PRIM_FLOAT_ATANH_ARGS 1
#define MISER_PRIM_FLOAT_POW_ARGS 2
#define MISER_PRIM_FLOAT_FLOOR_ARGS 1
#define MISER_PRIM_FLOAT_CEILING_ARGS 1
#define MISER_PRIM_FLOAT_SCALE_ARGS 2
#define MISER_PRIM_FLOAT_TO_DOUBLE_ARGS 1
#define MISER_PRIM_FLOAT_TO_SINGLE_ARGS 1
#define MISER_PRIM_FLOAT_CLASSIFY_ARGS 1
#define MISER_PRIM_SAVE_IMAGE_ARGS 2
#define MISER_PRIM_RELOCATION_COUNTER_ARGS 0
#define MISER_PRIM_MAKE_TEMPLATE_ARGS 4
#define MISER_PRIM_ROOT_ARGS 1
#define MISER_PRIM_SET_ROOT_ARGS 2
#define MISER_PRIM_ADDRESS_ARGS 1
#define MISER_PRIM_STRING_FROM_BYTES_ARGS 3
#define MISER_PRIM_MAKE_WEAK_VECTOR_ARGS 2
#define MISER_PRIM_OS_OPEN_ARGS 2
#define MISER_PRIM_OS_CLOSE_ARGS 1
#define MISER_PRIM_OS_SEEK_ARGS 3
#define MISER_PRIM_OS_FILE_SIZE_ARGS 1
#define MISER_PRIM_OS_TERMINAL_P_ARGS 1
#define MISER_PRIM_OS_STAT_ARGS 1
#define MISER_PRIM_OS_DELETE_FILE_ARGS 1
#define MISER_PRIM_OS_RENAME_FILE_ARGS 2
#define MISER_PRIM_OS_MAKE_DIRECTORY_ARGS 1
#define MISER_PRIM_OS_DELETE_DIRECTORY_ARGS 1
#define MISER_PRIM_OS_DELETE_TREE_ARGS 1
#define MISER_PRIM_OS_LIST_DIRECTORY_ARGS 1
#define MISER_PRIM_OS_CURRENT_DIRECTORY_ARGS 1
#define MISER_PRIM_OS_TRUENAME_ARGS 1
#define MISER_PRIM_OS_UNIVERSAL_TIME_ARGS 0
#define MISER_PRIM_OS_REAL_TIME_ARGS 0
#define MISER_PRIM_OS_RUN_TIME_ARGS 0
#define MISER_PRIM_OS_SLEEP_ARGS 1
#define MISER_PRIM_OS_GETENV_ARGS 1
#define MISER_PRIM_OS_SETENV_ARGS 2
#define MISER_PRIM_OS_COMMAND_LINE_ARGS 0
#define MISER_PRIM_OS_MACHINE_INFO_ARGS 0
#define MISER_PRIM_OS_ERROR_MESSAGE_ARGS 1
#define MISER_PRIM_FILL_VECTOR_ARGS 4
#define MISER_PRIM_REPLACE_VECTOR_ARGS 5
#define MISER_PRIM_FLOAT_COMPLEX_ARGS 2
#define MISER_PRIM_COMPLEX_PART_ARGS 2
#define MISER_PRIM_OS_SPAWN_ARGS 8
#define MISER_PRIM_OS_WAIT_ARGS 2
#define MISER_PRIM_OS_KILL_ARGS 2
#define MISER_PRIM_OS_SOCKET_ARGS 2
#define MISER_PRIM_OS_BIND_ARGS 3
#define MISER_PRIM_OS_LISTEN_ARGS 2
#define MISER_PRIM_OS_CONNECT_ARGS 3
#define MISER_PRIM_OS_ACCEPT_ARGS 1
#define MISER_PRIM_OS_SOCKET_ADDRESS_ARGS 2
#define MISER_PRIM_OS_SEND_TO_ARGS 6
#define MISER_PRIM_OS_RECEIVE_FROM_ARGS 4
#define MISER_PRIM_OS_LOOKUP_ARGS 1
#define MISER_PRIM_OS_POLL_ARGS 2
#define MISER_PRIM_OS_SOCKET_OPTION_ARGS 3
#define MISER_PRIM_OS_SHUTDOWN_ARGS 2
#define MISER_PRIM_OS_LOCAL_TIME_ZONE_ARGS 1
#define MISER_PRIM_SYMBOL_VALUE_ARGS 1
#define MISER_PRIM_SET_SYMBOL_VALUE_ARGS 2
#define MISER_PRIM_COLD_BYTES_ARGS 2
#define MISER_PRIM_FRAMES_ARGS 2
#define MISER_PRIM_MAKE_THREAD_ARGS 1
#define MISER_PRIM_JOIN_THREAD_ARGS 1
#define MISER_PRIM_CURRENT_THREAD_ARGS 0
#define MISER_PRIM_THREAD_YIELD_ARGS 0
#define MISER_PRIM_INTERRUPT_THREAD_ARGS 1
#define MISER_PRIM_PARK_ARGS 4
#define MISER_PRIM_UNPARK_ARGS 2
#define MISER_PRIM_COMPARE_AND_SWAP_ARGS 4
#define MISER_PRIM_CAS_SYMBOL_VALUE_ARGS 3
#define MISER_PRIM_ATOMIC_ADD_ARGS 3
#define MISER_PRIM_MEMORY_BARRIER_ARGS 0
#define MISER_PRIM_WRITE_IMAGE_ARGS 4
#define MISER_PRIM_OS_EXECUTABLE_PATH_ARGS 0
#define MISER_PRIM_OS_PROCESS_ID_ARGS 0
#define MISER_PRIM_IMAGE_ARGUMENTS_ARGS 0
#define MISER_PRIM_OS_MAKE_EXECUTABLE_ARGS 1
#define MISER_PRIM_HEAP_STATISTICS_ARGS 0
#define MISER_PRIM_REPLACE_BYTES_ARGS 5
#define MISER_PRIM_FOREIGN_LIBRARY_OPEN_ARGS 1
#define MISER_PRIM_FOREIGN_LIBRARY_SYMBOL_ARGS 2
#define MISER_PRIM_FOREIGN_LIBRARY_CLOSE_ARGS 1
#define MISER_PRIM_MAKE_FOREIGN_POINTER_ARGS 1
#define MISER_PRIM_FOREIGN_POINTER_ADDRESS_ARGS 1
#define MISER_PRIM_FOREIGN_REF_ARGS 3
#define MISER_PRIM_FOREIGN_SET_ARGS 4
#define MISER_PRIM_FOREIGN_ALLOC_ARGS 1
#define MISER_PRIM_FOREIGN_FREE_ARGS 1
#define MISER_PRIM_VECTOR_DATA_POINTER_ARGS 1
#define MISER_PRIM_FOREIGN_CALL_ARGS 3
#define MISER_PRIM_FOREIGN_CALLBACK_ARGS 2
#define MISER_PRIM_FLOAT_TRAPS_ARGS 1
#define MISER_PRIM_CLEANUP_DEPTH_ARGS 0
#define MISER_PRIM_SET_CLEANUP_DEPTH_ARGS 1
#define MISER_PRIM_RUN_WORLD_ARGS 5
#define MISER_PRIM_SHA256_ARGS 3
#define MISER_PRIM_WEAKEN_FROM_ROOTS_ARGS 1
#define MISER_PRIM_OS_REPLACE_FILE_ARGS 2
#define MISER_PRIM_BIT_BOOLE_ARGS 5
#define MISER_PRIM_FFI_INFO_ARGS 0
#define MISER_PRIM_FOREIGN_CALL_VAR_ARGS 4
#define MISER_PRIM_FOREIGN_LAST_ERROR_ARGS 1
#define MISER_PRIM_FOREIGN_CALL_STRUCT_ARGS 5
#define MISER_PRIM_OS_CONNECT_TIMEOUT_ARGS 4
#define MISER_PRIM_OS_GET_SOCKET_OPTION_ARGS 2
#define MISER_PRIM_OS_REVERSE_LOOKUP_ARGS 1
#define MISER_PRIM_OS_SOCKET_ERROR_KIND_ARGS 1
#define MISER_PRIM_OS_ACCEPT_NONBLOCKING_ARGS 1
#define MISER_PRIM_THREAD_FRAMES_ARGS 2
#define MISER_PRIM_PARK_PRECISE_ARGS 4
#define MISER_PRIM_FRAME_CATCHES_ARGS 0
#define MISER_PRIM_SYMBOL_GLOBAL_P_ARGS 1
#define MISER_PRIM_SET_SYMBOL_GLOBAL_ARGS 2
#define MISER_PRIM_OS_RANDOM_BYTES_ARGS 3
#define MISER_PRIM_OS_ENVIRON_ARGS 0
#define MISER_PRIM_OS_UNIX_TIME_MICROSECONDS_ARGS 0
#define MISER_PRIM_OS_TERM_ENABLE_RAW_ARGS 0
#define MISER_PRIM_OS_TERM_DISABLE_RAW_ARGS 0
#define MISER_PRIM_OS_TERM_SIZE_ARGS 0
#define MISER_PRIM_OS_TERM_READ_ARGS 4
#define MISER_PRIM_COMPARE_BYTES_ARGS 6
#define MISER_PRIM_NAME_HASH_ARGS 3
#define MISER_PRIM_CLOS_LOOKUP_1_ARGS 3
#define MISER_PRIM_CLOS_LOOKUP_2_ARGS 4
#define MISER_PRIM_OS_INSTALL_FILE_ARGS 2
#define MISER_PRIM_OS_OPEN_TEMPORARY_FILE_ARGS 0
#define MISER_PRIM_JIT_AVAILABLE_P_ARGS 0
#define MISER_PRIM_JIT_ENABLED_P_ARGS 0
#define MISER_PRIM_SET_JIT_ENABLED_ARGS 1
#define MISER_PRIM_SET_JIT_INHIBITED_ARGS 1
#define MISER_PRIM_JIT_CLEAR_CACHE_ARGS 0
#define MISER_PRIM_JIT_COMPILED_P_ARGS 1
#define MISER_PRIM_JIT_DEBUG_INFO_ARGS 1
#define MISER_PRIM_INTEGER_GCD_ARGS 2
#define MISER_PRIM_OS_SOCKET_DESCRIPTOR_ARGS 1
#define MISER_PRIM_OS_DETACH_SOCKET_ARGS 1
#define MISER_PRIM_REBASE_IMAGE_ARGS 2
#define MISER_PRIM_GC_SETTING_ARGS 2
#define MISER_PRIM_SUBSTRING_ARGS 3
#define MISER_PRIM_MAPPED_STRING_ARGS 4
#define MISER_PRIM_FILLED_STRING_ARGS 2
#define MISER_PRIM_SAME_STRING_P_ARGS 2
#define MISER_PRIM_ENCODE_STRING_ARGS 5
#define MISER_PRIM_COMPARE_STRINGS_ARGS 7
#define MISER_PRIM_FOLDED_HASH_ARGS 1
#define MISER_PRIM_COUNT_CHARACTERS_ARGS 3
#define MISER_PRIM_SEARCH_STRING_ARGS 8
#define MISER_PRIM_FIND_IN_TABLE_ARGS 3
#define MISER_PRIM_FIND_SYMBOL_ARGS 4
#define MISER_PRIM_PROBE_STRING_ARGS 5
#define MISER_PRIM_CONCATENATED_STRING_ARGS 1
#define MISER_PRIM_INTEGER_DIGITS_ARGS 2
#define MISER_PRIM_READS_AS_WRITTEN_ARGS 2
#define MISER_PRIM_DIVIDE_RATIONALS_ARGS 2
#define MISER_PRIM_SYMBOL_STATUS_ARGS 0
#define MISER_PRIM_FIND_NAMED_ARGS 4
#define MISER_PRIM_STRING_FROM_ELEMENTS_ARGS 2
#define MISER_PRIM_PROBE_TABLE_ARGS 3
#define MISER_PRIM_DIGITS_END_ARGS 4
#define MISER_PRIM_DIGITS_INTEGER_ARGS 4
#define MISER_PRIM_INTEGER_HASH_ARGS 1
#define MISER_PRIM_INTEGER_FIELD_ARGS 3
#define MISER_PRIM_FLOAT_DECIMAL_ARGS 1
#define MISER_PRIM_DECIMAL_FLOAT_ARGS 3
#define MISER_PRIM_RATIO_FLOAT_ARGS 3
#define MISER_PRIM_FLOAT_RATIONAL_ARGS 1
#define MISER_PRIM_FLOAT_FIXED_ARGS 2

/* X(NAME, "name", number of arguments) */
#define MISER_PRIMITIVE_LIST(X) \
    X(WRITE_BYTES, "write-bytes", 4) \
    X(READ_BYTES, "read-bytes", 4) \
    X(EXIT, "exit", 1) \
    X(GC, "gc", 1) \
    X(INTEGER_ADD, "integer-add", 2) \
    X(INTEGER_SUBTRACT, "integer-subtract", 2) \
    X(INTEGER_MULTIPLY, "integer-multiply", 2) \
    X(INTEGER_TRUNCATE, "integer-truncate", 2) \
    X(INTEGER_NEGATE, "integer-negate", 1) \
    X(INTEGER_COMPARE, "integer-compare", 2) \
    X(INTEGER_LOGAND, "integer-logand", 2) \
    X(INTEGER_LOGIOR, "integer-logior", 2) \
    X(INTEGER_LOGXOR, "integer-logxor", 2) \
    X(INTEGER_LOGNOT, "integer-lognot", 1) \
    X(INTEGER_ASH, "integer-ash", 2) \
    X(INTEGER_LENGTH, "integer-length", 1) \
    X(INTEGER_LOGCOUNT, "integer-logcount", 1) \
    X(INTEGER_TO_DOUBLE, "integer-to-double", 1) \
    X(INTEGER_TO_SINGLE, "integer-to-single", 1) \
    X(FLOAT_TO_INTEGER, "float-to-integer", 1) \
    X(DOUBLE_BITS, "double-bits", 1) \
    X(BITS_DOUBLE, "bits-double", 1) \
    X(SINGLE_BITS, "single-bits", 1) \
    X(BITS_SINGLE, "bits-single", 1) \
    X(FLOAT_DECODE, "float-decode", 1) \
    X(FLOAT_ADD, "float-add", 2) \
    X(FLOAT_SUBTRACT, "float-subtract", 2) \
    X(FLOAT_MULTIPLY, "float-multiply", 2) \
    X(FLOAT_DIVIDE, "float-divide", 2) \
    X(FLOAT_SQRT, "float-sqrt", 1) \
    X(FLOAT_EXP, "float-exp", 1) \
    X(FLOAT_LOG, "float-log", 1) \
    X(FLOAT_SIN, "float-sin", 1) \
    X(FLOAT_COS, "float-cos", 1) \
    X(FLOAT_TAN, "float-tan", 1) \
    X(FLOAT_ASIN, "float-asin", 1) \
    X(FLOAT_ACOS, "float-acos", 1) \
    X(FLOAT_ATAN2, "float-atan2", 2) \
    X(FLOAT_SINH, "float-sinh", 1) \
    X(FLOAT_COSH, "float-cosh", 1) \
    X(FLOAT_TANH, "float-tanh", 1) \
    X(FLOAT_ASINH, "float-asinh", 1) \
    X(FLOAT_ACOSH, "float-acosh", 1) \
    X(FLOAT_ATANH, "float-atanh", 1) \
    X(FLOAT_POW, "float-pow", 2) \
    X(FLOAT_FLOOR, "float-floor", 1) \
    X(FLOAT_CEILING, "float-ceiling", 1) \
    X(FLOAT_SCALE, "float-scale", 2) \
    X(FLOAT_TO_DOUBLE, "float-to-double", 1) \
    X(FLOAT_TO_SINGLE, "float-to-single", 1) \
    X(FLOAT_CLASSIFY, "float-classify", 1) \
    X(SAVE_IMAGE, "save-image", 2) \
    X(RELOCATION_COUNTER, "relocation-counter", 0) \
    X(MAKE_TEMPLATE, "make-template", 4) \
    X(ROOT, "root", 1) \
    X(SET_ROOT, "set-root", 2) \
    X(ADDRESS, "address", 1) \
    X(STRING_FROM_BYTES, "string-from-bytes", 3) \
    X(MAKE_WEAK_VECTOR, "make-weak-vector", 2) \
    X(OS_OPEN, "os-open", 2) \
    X(OS_CLOSE, "os-close", 1) \
    X(OS_SEEK, "os-seek", 3) \
    X(OS_FILE_SIZE, "os-file-size", 1) \
    X(OS_TERMINAL_P, "os-terminal-p", 1) \
    X(OS_STAT, "os-stat", 1) \
    X(OS_DELETE_FILE, "os-delete-file", 1) \
    X(OS_RENAME_FILE, "os-rename-file", 2) \
    X(OS_MAKE_DIRECTORY, "os-make-directory", 1) \
    X(OS_DELETE_DIRECTORY, "os-delete-directory", 1) \
    X(OS_DELETE_TREE, "os-delete-tree", 1) \
    X(OS_LIST_DIRECTORY, "os-list-directory", 1) \
    X(OS_CURRENT_DIRECTORY, "os-current-directory", 1) \
    X(OS_TRUENAME, "os-truename", 1) \
    X(OS_UNIVERSAL_TIME, "os-universal-time", 0) \
    X(OS_REAL_TIME, "os-real-time", 0) \
    X(OS_RUN_TIME, "os-run-time", 0) \
    X(OS_SLEEP, "os-sleep", 1) \
    X(OS_GETENV, "os-getenv", 1) \
    X(OS_SETENV, "os-setenv", 2) \
    X(OS_COMMAND_LINE, "os-command-line", 0) \
    X(OS_MACHINE_INFO, "os-machine-info", 0) \
    X(OS_ERROR_MESSAGE, "os-error-message", 1) \
    X(FILL_VECTOR, "fill-vector", 4) \
    X(REPLACE_VECTOR, "replace-vector", 5) \
    X(FLOAT_COMPLEX, "float-complex", 2) \
    X(COMPLEX_PART, "complex-part", 2) \
    X(OS_SPAWN, "os-spawn", 8) \
    X(OS_WAIT, "os-wait", 2) \
    X(OS_KILL, "os-kill", 2) \
    X(OS_SOCKET, "os-socket", 2) \
    X(OS_BIND, "os-bind", 3) \
    X(OS_LISTEN, "os-listen", 2) \
    X(OS_CONNECT, "os-connect", 3) \
    X(OS_ACCEPT, "os-accept", 1) \
    X(OS_SOCKET_ADDRESS, "os-socket-address", 2) \
    X(OS_SEND_TO, "os-send-to", 6) \
    X(OS_RECEIVE_FROM, "os-receive-from", 4) \
    X(OS_LOOKUP, "os-lookup", 1) \
    X(OS_POLL, "os-poll", 2) \
    X(OS_SOCKET_OPTION, "os-socket-option", 3) \
    X(OS_SHUTDOWN, "os-shutdown", 2) \
    X(OS_LOCAL_TIME_ZONE, "os-local-time-zone", 1) \
    X(SYMBOL_VALUE, "symbol-value", 1) \
    X(SET_SYMBOL_VALUE, "set-symbol-value", 2) \
    X(COLD_BYTES, "cold-bytes", 2) \
    X(FRAMES, "frames", 2) \
    X(MAKE_THREAD, "make-thread", 1) \
    X(JOIN_THREAD, "join-thread", 1) \
    X(CURRENT_THREAD, "current-thread", 0) \
    X(THREAD_YIELD, "thread-yield", 0) \
    X(INTERRUPT_THREAD, "interrupt-thread", 1) \
    X(PARK, "park", 4) \
    X(UNPARK, "unpark", 2) \
    X(COMPARE_AND_SWAP, "compare-and-swap", 4) \
    X(CAS_SYMBOL_VALUE, "cas-symbol-value", 3) \
    X(ATOMIC_ADD, "atomic-add", 3) \
    X(MEMORY_BARRIER, "memory-barrier", 0) \
    X(WRITE_IMAGE, "write-image", 4) \
    X(OS_EXECUTABLE_PATH, "os-executable-path", 0) \
    X(OS_PROCESS_ID, "os-process-id", 0) \
    X(IMAGE_ARGUMENTS, "image-arguments", 0) \
    X(OS_MAKE_EXECUTABLE, "os-make-executable", 1) \
    X(HEAP_STATISTICS, "heap-statistics", 0) \
    X(REPLACE_BYTES, "replace-bytes", 5) \
    X(FOREIGN_LIBRARY_OPEN, "foreign-library-open", 1) \
    X(FOREIGN_LIBRARY_SYMBOL, "foreign-library-symbol", 2) \
    X(FOREIGN_LIBRARY_CLOSE, "foreign-library-close", 1) \
    X(MAKE_FOREIGN_POINTER, "make-foreign-pointer", 1) \
    X(FOREIGN_POINTER_ADDRESS, "foreign-pointer-address", 1) \
    X(FOREIGN_REF, "foreign-ref", 3) \
    X(FOREIGN_SET, "foreign-set", 4) \
    X(FOREIGN_ALLOC, "foreign-alloc", 1) \
    X(FOREIGN_FREE, "foreign-free", 1) \
    X(VECTOR_DATA_POINTER, "vector-data-pointer", 1) \
    X(FOREIGN_CALL, "foreign-call", 3) \
    X(FOREIGN_CALLBACK, "foreign-callback", 2) \
    X(FLOAT_TRAPS, "float-traps", 1) \
    X(CLEANUP_DEPTH, "cleanup-depth", 0) \
    X(SET_CLEANUP_DEPTH, "set-cleanup-depth", 1) \
    X(RUN_WORLD, "run-world", 5) \
    X(SHA256, "sha256", 3) \
    X(WEAKEN_FROM_ROOTS, "weaken-from-roots", 1) \
    X(OS_REPLACE_FILE, "os-replace-file", 2) \
    X(BIT_BOOLE, "bit-boole", 5) \
    X(FFI_INFO, "ffi-info", 0) \
    X(FOREIGN_CALL_VAR, "foreign-call-var", 4) \
    X(FOREIGN_LAST_ERROR, "foreign-last-error", 1) \
    X(FOREIGN_CALL_STRUCT, "foreign-call-struct", 5) \
    X(OS_CONNECT_TIMEOUT, "os-connect-timeout", 4) \
    X(OS_GET_SOCKET_OPTION, "os-get-socket-option", 2) \
    X(OS_REVERSE_LOOKUP, "os-reverse-lookup", 1) \
    X(OS_SOCKET_ERROR_KIND, "os-socket-error-kind", 1) \
    X(OS_ACCEPT_NONBLOCKING, "os-accept-nonblocking", 1) \
    X(THREAD_FRAMES, "thread-frames", 2) \
    X(PARK_PRECISE, "park-precise", 4) \
    X(FRAME_CATCHES, "frame-catches", 0) \
    X(SYMBOL_GLOBAL_P, "symbol-global-p", 1) \
    X(SET_SYMBOL_GLOBAL, "set-symbol-global", 2) \
    X(OS_RANDOM_BYTES, "os-random-bytes", 3) \
    X(OS_ENVIRON, "os-environ", 0) \
    X(OS_UNIX_TIME_MICROSECONDS, "os-unix-time-microseconds", 0) \
    X(OS_TERM_ENABLE_RAW, "os-term-enable-raw", 0) \
    X(OS_TERM_DISABLE_RAW, "os-term-disable-raw", 0) \
    X(OS_TERM_SIZE, "os-term-size", 0) \
    X(OS_TERM_READ, "os-term-read", 4) \
    X(COMPARE_BYTES, "compare-bytes", 6) \
    X(NAME_HASH, "name-hash", 3) \
    X(CLOS_LOOKUP_1, "clos-lookup-1", 3) \
    X(CLOS_LOOKUP_2, "clos-lookup-2", 4) \
    X(OS_INSTALL_FILE, "os-install-file", 2) \
    X(OS_OPEN_TEMPORARY_FILE, "os-open-temporary-file", 0) \
    X(JIT_AVAILABLE_P, "jit-available-p", 0) \
    X(JIT_ENABLED_P, "jit-enabled-p", 0) \
    X(SET_JIT_ENABLED, "set-jit-enabled", 1) \
    X(SET_JIT_INHIBITED, "set-jit-inhibited", 1) \
    X(JIT_CLEAR_CACHE, "jit-clear-cache", 0) \
    X(JIT_COMPILED_P, "jit-compiled-p", 1) \
    X(JIT_DEBUG_INFO, "jit-debug-info", 1) \
    X(INTEGER_GCD, "integer-gcd", 2) \
    X(OS_SOCKET_DESCRIPTOR, "os-socket-descriptor", 1) \
    X(OS_DETACH_SOCKET, "os-detach-socket", 1) \
    X(REBASE_IMAGE, "rebase-image", 2) \
    X(GC_SETTING, "gc-setting", 2) \
    X(SUBSTRING, "substring", 3) \
    X(MAPPED_STRING, "mapped-string", 4) \
    X(FILLED_STRING, "filled-string", 2) \
    X(SAME_STRING_P, "same-string-p", 2) \
    X(ENCODE_STRING, "encode-string", 5) \
    X(COMPARE_STRINGS, "compare-strings", 7) \
    X(FOLDED_HASH, "folded-hash", 1) \
    X(COUNT_CHARACTERS, "count-characters", 3) \
    X(SEARCH_STRING, "search-string", 8) \
    X(FIND_IN_TABLE, "find-in-table", 3) \
    X(FIND_SYMBOL, "find-symbol", 4) \
    X(PROBE_STRING, "probe-string", 5) \
    X(CONCATENATED_STRING, "concatenated-string", 1) \
    X(INTEGER_DIGITS, "integer-digits", 2) \
    X(READS_AS_WRITTEN, "reads-as-written", 2) \
    X(DIVIDE_RATIONALS, "divide-rationals", 2) \
    X(SYMBOL_STATUS, "symbol-status", 0) \
    X(FIND_NAMED, "find-named", 4) \
    X(STRING_FROM_ELEMENTS, "string-from-elements", 2) \
    X(PROBE_TABLE, "probe-table", 3) \
    X(DIGITS_END, "digits-end", 4) \
    X(DIGITS_INTEGER, "digits-integer", 4) \
    X(INTEGER_HASH, "integer-hash", 1) \
    X(INTEGER_FIELD, "integer-field", 3) \
    X(FLOAT_DECIMAL, "float-decimal", 1) \
    X(DECIMAL_FLOAT, "decimal-float", 3) \
    X(RATIO_FLOAT, "ratio-float", 3) \
    X(FLOAT_RATIONAL, "float-rational", 1) \
    X(FLOAT_FIXED, "float-fixed", 2)

/* Image roots. */
/* The symbol NIL. */
#define MISER_ROOT_NIL 0
/* The symbol T. */
#define MISER_ROOT_T 1
/* The function the VM calls at startup with no arguments. */
#define MISER_ROOT_INITIAL_FUNCTION 2
/* A simple vector of trap handlers, indexed by trap number. */
#define MISER_ROOT_TRAP_VECTOR 3
/* The template stored in the function slot of a symbol without one. */
#define MISER_ROOT_UNDEFINED_FUNCTION 4
/* A simple vector the Lisp side uses for its own roots; opaque to the VM. */
#define MISER_ROOT_LISP_ROOTS 5
/* The keyword :ALLOW-OTHER-KEYS, which ENTRY recognizes among keyword arguments. */
#define MISER_ROOT_ALLOW_OTHER_KEYS 6
/* A fixnum from which the relocation counter starts. */
#define MISER_ROOT_RELOCATION_COUNTER 7
#define MISER_ROOT_COUNT 8

/* Image header words. */
/* IMAGE-MAGIC. */
#define MISER_IMAGE_HEADER_MAGIC 0
/* The ABI fingerprint of the VM the image is for: MISER_ABI_FINGERPRINT of src/vm/abi.h, a hash of the generated layout.h and opcodes.h. */
#define MISER_IMAGE_HEADER_ABI 1
/* Address where the object segment is meant to be mapped. */
#define MISER_IMAGE_HEADER_PREFERRED_BASE 2
/* File offset of the object segment, a multiple of SEGMENT-ALIGNMENT. */
#define MISER_IMAGE_HEADER_OBJECTS_FILE_OFFSET 3
/* Size of the object segment. */
#define MISER_IMAGE_HEADER_OBJECTS_BYTES 4
/* Offset of the cons segment from the preferred base, a multiple of CARD-BYTES. */
#define MISER_IMAGE_HEADER_CONSES_OFFSET 5
/* Size of the cons segment, which follows the object segment in the file at the same distance. */
#define MISER_IMAGE_HEADER_CONSES_BYTES 6
/* File offset of the object-start table: one little-endian u32 per CARD-BYTES of the object segment, the number of words from the card's start back to the header of the object that covers it (0 if an object starts there). */
#define MISER_IMAGE_HEADER_CARDS_FILE_OFFSET 7
/* Number of entries in the object-start table. */
#define MISER_IMAGE_HEADER_CARDS_COUNT 8
/* File offset of the cold section. */
#define MISER_IMAGE_HEADER_COLD_FILE_OFFSET 9
/* Size of the cold section. */
#define MISER_IMAGE_HEADER_COLD_BYTES 10
/* Megabytes of control stack for the main thread, or 0 for the VM's default. */
#define MISER_IMAGE_HEADER_CONTROL_STACK_SIZE 11
/* Number of roots that follow. */
#define MISER_IMAGE_HEADER_ROOT_COUNT 12
/* First root word. Roots are tagged words, valid at the preferred base. */
#define MISER_IMAGE_HEADER_ROOTS 13
#define MISER_IMAGE_HEADER_COUNT 14

#endif
