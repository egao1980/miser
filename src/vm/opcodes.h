/* Generated from src/layout.lisp by tools/gen-headers.lisp. Do not edit. */

#ifndef MISER_OPCODES_H
#define MISER_OPCODES_H

/* Operand letters: r register, R wide register, d packed register pair, k constant, K wide constant, n count, N wide count, i signed byte, j 8-bit jump, J 32-bit jump, c type class, w widetag, p primitive. */
/* Do nothing. */
#define MISER_OP_NOP 0
/* acc := register. */
#define MISER_OP_LDA 1
/* register := acc. */
#define MISER_OP_STA 2
/* Second register := first register. */
#define MISER_OP_MOVE 3
/* acc := constant. */
#define MISER_OP_LDA_CONST 4
/* acc := the fixnum operand. */
#define MISER_OP_LDA_FIXNUM 5
/* acc := NIL. */
#define MISER_OP_LDA_NIL 6
/* acc := T. */
#define MISER_OP_LDA_T 7
/* acc := closed-over value number count of the current closure. */
#define MISER_OP_LDA_CLOSED 8
/* acc := value of the symbol constant. Trap UNBOUND-VARIABLE if unbound. */
#define MISER_OP_LDA_SPECIAL 9
/* Set the value of the symbol constant to acc, in the current binding. */
#define MISER_OP_STA_SPECIAL 10
/* acc := global function of the symbol or function cell constant. Trap UNDEFINED-FUNCTION if none. */
#define MISER_OP_LDA_FUNCTION 11
/* acc := a new value cell holding acc. */
#define MISER_OP_MAKE_CELL 12
/* acc := the value in the value cell acc. */
#define MISER_OP_CELL_REF 13
/* Store acc in the value cell held in register. */
#define MISER_OP_CELL_SET 14
/* Wide LDA. */
#define MISER_OP_LDA_W 15
/* Wide STA. */
#define MISER_OP_STA_W 16
/* Wide MOVE. */
#define MISER_OP_MOVE_W 17
/* Wide LDA-CONST. */
#define MISER_OP_LDA_CONST_W 18
/* Wide LDA-CLOSED; the operand is the value number. */
#define MISER_OP_LDA_CLOSED_W 19
/* Jump. */
#define MISER_OP_JUMP 20
/* Jump, with a 32-bit offset. */
#define MISER_OP_JUMP_W 21
/* Jump if acc is NIL. */
#define MISER_OP_JUMP_IF_NIL 22
/* Jump if acc is not NIL. */
#define MISER_OP_JUMP_IF_NOT_NIL 23
/* Jump if register is EQ to acc. */
#define MISER_OP_JUMP_IF_EQ 24
/* Jump if register is not EQ to acc. */
#define MISER_OP_JUMP_IF_NOT_EQ 25
/* Jump if register holds the unbound marker. */
#define MISER_OP_JUMP_IF_UNBOUND 26
/* Call the function in the first register. */
#define MISER_OP_CALL 27
/* Call the global function of the symbol constant. */
#define MISER_OP_CALL_GLOBAL 28
/* Tail-call the function in the first register. */
#define MISER_OP_TAIL_CALL 29
/* Tail-call the global function of the symbol constant. */
#define MISER_OP_TAIL_CALL_GLOBAL 30
/* Call, spreading the last argument, a proper list. */
#define MISER_OP_APPLY 31
/* Tail-call, spreading the last argument. */
#define MISER_OP_TAIL_APPLY 32
/* Call with the count arguments followed by the current values. */
#define MISER_OP_MV_CALL 33
/* Tail-call with the count arguments followed by the current values. */
#define MISER_OP_TAIL_MV_CALL 34
/* Wide CALL. */
#define MISER_OP_CALL_W 35
/* Wide CALL-GLOBAL. */
#define MISER_OP_CALL_GLOBAL_W 36
/* Wide TAIL-CALL. */
#define MISER_OP_TAIL_CALL_W 37
/* Wide TAIL-CALL-GLOBAL. */
#define MISER_OP_TAIL_CALL_GLOBAL_W 38
/* Return acc as the only value; set the value count to 1. */
#define MISER_OP_RETURN 39
/* Return the current values. */
#define MISER_OP_RETURN_MV 40
/* Check that exactly count arguments were passed, and set up the frame. */
#define MISER_OP_ENTRY_EXACT 41
/* Parse the arguments with the lambda-list descriptor constant, a simple vector: #(required optional rest-p key-p allow-other-keys-p defaults...), where defaults are one per optional parameter, then a keyword and a default per key parameter. A default is a constant, or the unbound marker if the prologue computes it. Parameters occupy registers in order: required, optional, rest, keys. */
#define MISER_OP_ENTRY 42
/* acc := a closure of the template constant over count registers. */
#define MISER_OP_MAKE_CLOSURE 43
/* Wide MAKE-CLOSURE, also for more than 255 registers. */
#define MISER_OP_MAKE_CLOSURE_W 44
/* Make the count registers the current values (acc := NIL if none). */
#define MISER_OP_VALUES 45
/* Store the current values in count registers, padding with NIL. */
#define MISER_OP_MV_BIND 46
/* acc := a list of the current values. */
#define MISER_OP_MV_LIST 47
/* Make the elements of the list in acc the current values. */
#define MISER_OP_VALUES_LIST 48
/* Bind the special symbol constant to acc. */
#define MISER_OP_BIND 49
/* Undo count special bindings. */
#define MISER_OP_UNBIND 50
/* Establish a catch tag from register. A throw lands at the target. */
#define MISER_OP_CATCH 51
/* Disestablish the innermost catch. */
#define MISER_OP_UNCATCH 52
/* Throw the current values to the catch tag in register. */
#define MISER_OP_THROW 53
/* Establish an unwind-protect with cleanup code at the target. When unwinding enters the cleanup, register holds the pending exit; on a normal exit the compiler stores NIL. */
#define MISER_OP_PROTECT 54
/* Disestablish the innermost unwind-protect, whose cleanup follows, and make the cleanup depth one more than when it was established. */
#define MISER_OP_UNPROTECT 55
/* End a cleanup: decrease the cleanup depth unless it is 0, and if that makes it 0, take an interrupt or finalizers that waited for it. Then, if register holds a pending exit, continue it. */
#define MISER_OP_CLEANUP_END 56
/* Establish an exit point for a block or tagbody that a closure can reach. Register receives its token. A nonlocal exit lands at the target with the exit's values; for GO, acc is the tag's index. */
#define MISER_OP_EXIT_POINT 57
/* Disestablish the exit point whose token is in register, invalidating it. */
#define MISER_OP_EXIT_POINT_END 58
/* Exit to the exit point whose token is in register, with the current values. */
#define MISER_OP_EXIT_TO 59
/* acc := (car acc). */
#define MISER_OP_CAR 60
/* acc := (cdr acc). */
#define MISER_OP_CDR 61
/* acc := (cons register acc). */
#define MISER_OP_CONS 62
/* (setf (car register) acc). */
#define MISER_OP_SET_CAR 63
/* (setf (cdr register) acc). */
#define MISER_OP_SET_CDR 64
/* acc := (eq register acc). */
#define MISER_OP_EQ 65
/* acc := (eql register acc). */
#define MISER_OP_EQL 66
/* acc := (not acc). */
#define MISER_OP_NOT 67
/* acc := register + acc. */
#define MISER_OP_ADD 68
/* acc := register - acc. */
#define MISER_OP_SUB 69
/* acc := register * acc. */
#define MISER_OP_MUL 70
/* acc := acc + the immediate. */
#define MISER_OP_ADD_FIXNUM 71
/* acc := (< register acc). */
#define MISER_OP_LESS 72
/* acc := (> register acc). */
#define MISER_OP_GREATER 73
/* acc := (<= register acc). */
#define MISER_OP_LESS_EQ 74
/* acc := (>= register acc). */
#define MISER_OP_GREATER_EQ 75
/* acc := (= register acc). */
#define MISER_OP_NUM_EQ 76
/* acc := (svref register acc). */
#define MISER_OP_SVREF 77
/* (setf (svref first-register second-register) acc). */
#define MISER_OP_SET_SVREF 78
/* acc := (schar register acc). */
#define MISER_OP_SCHAR 79
/* acc := the length of the simple vector, string, or specialized vector in acc. */
#define MISER_OP_VECTOR_LENGTH 80
/* acc := T if acc is of the type class, else NIL. */
#define MISER_OP_TYPEP_CLASS 81
/* Trap TYPE-ERROR unless acc is of the type class. */
#define MISER_OP_CHECK_CLASS 82
/* acc := the fixnum type code of acc: its widetag, or an immediate type code. */
#define MISER_OP_TYPE_CODE 83
/* acc := word number count (from 1) of the headered object in register. */
#define MISER_OP_OBJECT_REF 84
/* Store acc in word number count of the headered object in register. */
#define MISER_OP_OBJECT_SET 85
/* acc := the word of the headered object in register whose number is the fixnum acc. */
#define MISER_OP_OBJECT_REF_X 86
/* Store acc in the word, numbered by the second register, of the object in the first. */
#define MISER_OP_OBJECT_SET_X 87
/* acc := the info field of the header of the object in acc, as a fixnum; TYPE-ERROR with class HEADERED if acc has no header. */
#define MISER_OP_HEADER_INFO 88
/* acc := a new object with the widetag and header info acc, whose layout sizes it: a fixed number of words, and for a layout with a tail, a tail of acc elements. Its tagged words are NIL. */
#define MISER_OP_ALLOCATE 89
/* acc := a new vector-like object with the widetag and length acc, zeroed or NIL. */
#define MISER_OP_ALLOCATE_VECTOR 90
/* acc := the result of the primitive applied to count registers. */
#define MISER_OP_CALL_PRIM 91
/* Bind the special symbol in register to acc. */
#define MISER_OP_BIND_X 92
/* acc := the code of the character acc. */
#define MISER_OP_CHAR_CODE 93
/* acc := the character whose code is the fixnum acc. */
#define MISER_OP_CODE_CHAR 94
/* acc := (logand register acc). */
#define MISER_OP_LOGAND 95
/* acc := (logior register acc). */
#define MISER_OP_LOGIOR 96
/* acc := (logxor register acc). */
#define MISER_OP_LOGXOR 97
/* acc := (ash register acc). */
#define MISER_OP_ASH 98
/* acc := the quotient of (truncate register acc). */
#define MISER_OP_QUOTIENT 99
/* acc := (rem register acc). */
#define MISER_OP_REMAINDER 100
/* acc := byte number acc of the u8-vector in register, of the UTF-8 encoding of the string in register, or of the bytecode of the template in register. */
#define MISER_OP_BYTE_REF 101
/* Store the fixnum acc as byte number second register of the u8-vector in the first. */
#define MISER_OP_BYTE_SET 102
/* acc := the number of bytes of the u8-vector acc, of the UTF-8 encoding of the string acc, or of the bytecode of the template acc. */
#define MISER_OP_BYTE_LENGTH 103
/* acc := element acc of the vector in register: a simple vector, string, specialized vector, or array header of rank 1, whose element is found through its data and displacement. The bound is the dimension, not the fill pointer. */
#define MISER_OP_AREF1 104
/* Store acc as element (second register) of the vector in the first register, found as by AREF1. Trap ELEMENT-TYPE-ERROR if acc is not of the vector's element type. */
#define MISER_OP_SET_AREF1 105
/* Wide VALUES. */
#define MISER_OP_VALUES_W 106
/* Wide MV-BIND. */
#define MISER_OP_MV_BIND_W 107
/* Wide APPLY. */
#define MISER_OP_APPLY_W 108
/* Wide TAIL-APPLY. */
#define MISER_OP_TAIL_APPLY_W 109
/* Wide MV-CALL. */
#define MISER_OP_MV_CALL_W 110
/* Wide TAIL-MV-CALL. */
#define MISER_OP_TAIL_MV_CALL_W 111
/* Wide CALL-PRIM. */
#define MISER_OP_CALL_PRIM_W 112
/* Wide PROTECT. */
#define MISER_OP_PROTECT_W 113
/* acc := slot count of acc, an instance of the structure named by the symbol constant whose layout allows that slot; else trap STRUCTURE-TYPE-ERROR. */
#define MISER_OP_STRUCT_REF 114
/* Store acc in slot count of the instance in register, checked as STRUCT-REF checks acc. */
#define MISER_OP_STRUCT_SET 115
/* acc := T if acc is an instance of the structure named by the symbol constant, else NIL. */
#define MISER_OP_STRUCT_TYPEP 116
/* First register := acc, then acc := second register: STA, then LDA. */
#define MISER_OP_STLD 117
/* Wide LDA-SPECIAL. */
#define MISER_OP_LDA_SPECIAL_W 118
/* Wide STA-SPECIAL. */
#define MISER_OP_STA_SPECIAL_W 119
/* Wide LDA-FUNCTION. */
#define MISER_OP_LDA_FUNCTION_W 120
/* Wide BIND. */
#define MISER_OP_BIND_W 121
/* Wide STRUCT-REF. */
#define MISER_OP_STRUCT_REF_W 122
/* Wide STRUCT-SET. */
#define MISER_OP_STRUCT_SET_W 123
/* Wide STRUCT-TYPEP. */
#define MISER_OP_STRUCT_TYPEP_W 124
/* LDA then CAR. */
#define MISER_OP_LD_CAR 125
/* LDA then CDR. */
#define MISER_OP_LD_CDR 126
/* LDA then RETURN. */
#define MISER_OP_LD_RETURN 127
/* LDA then TYPEP-CLASS. */
#define MISER_OP_LD_TYPE 128
/* LDA then LESS. */
#define MISER_OP_LD_LESS 129
/* LDA then LESS-EQ. */
#define MISER_OP_LD_LESS_EQ 130
/* LDA then ADD-FIXNUM. */
#define MISER_OP_LD_ADDI 131
/* LDA then ADD. */
#define MISER_OP_LD_ADD 132
/* LDA of the index then AREF1 of the vector. */
#define MISER_OP_LD_AREF1 133
/* STA then JUMP, polling on a back edge. */
#define MISER_OP_STORE_JUMP 134
/* Like ENTRY, but store the original argument list just after the parameter registers. */
#define MISER_OP_DEBUG_ENTRY 135
/* MOVE between two of the first sixteen registers. */
#define MISER_OP_MOVE4 136
/* STLD with two of the first sixteen registers. */
#define MISER_OP_STLD4 137
/* Register 0 := acc. */
#define MISER_OP_STA_0 138
/* Register 1 := acc. */
#define MISER_OP_STA_1 139
/* Register 2 := acc. */
#define MISER_OP_STA_2 140
/* Register 3 := acc. */
#define MISER_OP_STA_3 141
/* Register 4 := acc. */
#define MISER_OP_STA_4 142
/* Register 5 := acc. */
#define MISER_OP_STA_5 143
/* Register 6 := acc. */
#define MISER_OP_STA_6 144
/* Register 7 := acc. */
#define MISER_OP_STA_7 145
/* Register 8 := acc. */
#define MISER_OP_STA_8 146
/* Register 9 := acc. */
#define MISER_OP_STA_9 147
/* Register 10 := acc. */
#define MISER_OP_STA_10 148
/* Register 11 := acc. */
#define MISER_OP_STA_11 149
/* Register 12 := acc. */
#define MISER_OP_STA_12 150
/* Register 13 := acc. */
#define MISER_OP_STA_13 151
/* Register 14 := acc. */
#define MISER_OP_STA_14 152
/* Register 15 := acc. */
#define MISER_OP_STA_15 153
/* acc := global value of the symbol constant. Trap UNBOUND-VARIABLE if unbound. */
#define MISER_OP_LDA_GLOBAL 154
/* Store acc in the global value slot of the symbol constant. */
#define MISER_OP_STA_GLOBAL 155
/* Wide LDA-GLOBAL. */
#define MISER_OP_LDA_GLOBAL_W 156
/* Wide STA-GLOBAL. */
#define MISER_OP_STA_GLOBAL_W 157
/* acc := -acc, reversing the sign of a floating-point zero. */
#define MISER_OP_NEGATE 158
/* acc := 0 - acc, giving positive zero for either floating-point zero. */
#define MISER_OP_SUB_FROM_ZERO 159
/* Wide JUMP-IF-NIL. */
#define MISER_OP_JUMP_IF_NIL_W 160
/* Wide JUMP-IF-NOT-NIL. */
#define MISER_OP_JUMP_IF_NOT_NIL_W 161
/* Wide JUMP-IF-EQ. */
#define MISER_OP_JUMP_IF_EQ_W 162
/* Wide JUMP-IF-NOT-EQ. */
#define MISER_OP_JUMP_IF_NOT_EQ_W 163
/* Wide JUMP-IF-UNBOUND. */
#define MISER_OP_JUMP_IF_UNBOUND_W 164
/* Wide STORE-JUMP. */
#define MISER_OP_STORE_JUMP_W 165
/* Select one of the following count jumps, all JUMP or all JUMP-W, by acc. On a miss continue past them. The constant is the lowest fixnum or character, or #(structurep slots key...) for symbols or structure names in clause order. SLOTS holds a power of two one-based key indices (zero if empty), then one zero-based jump index per key. Elements are bytes up to 255 keys, then u16. Probe linearly by name hash; take the earliest matching arm. */
#define MISER_OP_SWITCH 166
/* ADD of fixnums, promoting on overflow. */
#define MISER_OP_ADD_FX 167
/* SUB of fixnums, promoting on overflow. */
#define MISER_OP_SUB_FX 168
/* MUL of fixnums, promoting on overflow. */
#define MISER_OP_MUL_FX 169
/* LDA then ADD-FX. */
#define MISER_OP_LD_ADD_FX 170
/* ADD of double-floats. */
#define MISER_OP_ADD_F64 171
/* SUB of double-floats. */
#define MISER_OP_SUB_F64 172
/* MUL of double-floats. */
#define MISER_OP_MUL_F64 173
/* Double-float addition: acc := acc + register. */
#define MISER_OP_ADD_RIGHT_F64 174
/* Double-float subtraction: acc := acc - register. */
#define MISER_OP_SUB_RIGHT_F64 175
/* Double-float multiplication: acc := acc * register. */
#define MISER_OP_MUL_RIGHT_F64 176
/* LDA then ADD-F64. */
#define MISER_OP_LD_ADD_F64 177
/* AREF1 of a double-float vector. */
#define MISER_OP_AREF1_F64 178
/* LDA then AREF1-F64. */
#define MISER_OP_LD_AREF1_F64 179
/* ADD of single-floats. */
#define MISER_OP_ADD_F32 180
/* SUB of single-floats. */
#define MISER_OP_SUB_F32 181
/* MUL of single-floats. */
#define MISER_OP_MUL_F32 182
/* Single-float addition: acc := acc + register. */
#define MISER_OP_ADD_RIGHT_F32 183
/* Single-float subtraction: acc := acc - register. */
#define MISER_OP_SUB_RIGHT_F32 184
/* Single-float multiplication: acc := acc * register. */
#define MISER_OP_MUL_RIGHT_F32 185
/* LDA then ADD-F32. */
#define MISER_OP_LD_ADD_F32 186
/* AREF1 of a single-float vector. */
#define MISER_OP_AREF1_F32 187
/* LDA then AREF1-F32. */
#define MISER_OP_LD_AREF1_F32 188
/* ADD of machine integers, promoting on overflow. */
#define MISER_OP_ADD_WORD 189
/* SUB of machine integers, promoting on overflow. */
#define MISER_OP_SUB_WORD 190
/* MUL of machine integers, promoting on overflow. */
#define MISER_OP_MUL_WORD 191
/* LOGAND of machine integers. */
#define MISER_OP_LOGAND_WORD 192
/* LOGIOR of machine integers. */
#define MISER_OP_LOGIOR_WORD 193
/* LOGXOR of machine integers. */
#define MISER_OP_LOGXOR_WORD 194
/* STLD into a temporary used only as the left operand after the next AREF1. */
#define MISER_OP_STLD_ARG 195
/* Store the current DX stack word offset as a fixnum in register. */
#define MISER_OP_DX_SAVE 196
/* Restore the DX stack pointer to the fixnum word offset in register. */
#define MISER_OP_DX_RESTORE 197
/* acc := (cons register acc), on the DX stack if it fits, else the heap. */
#define MISER_OP_DX_CONS 198
/* acc := a new value cell holding acc, on the DX stack if it fits, else the heap. */
#define MISER_OP_DX_MAKE_CELL 199
/* acc := a closure of the template constant over count registers, on the DX stack if it fits. */
#define MISER_OP_DX_MAKE_CLOSURE 200
/* Wide DX-MAKE-CLOSURE. */
#define MISER_OP_DX_MAKE_CLOSURE_W 201
/* Like ALLOCATE, on the DX stack if eligible and it fits, else the heap. */
#define MISER_OP_DX_ALLOCATE 202
/* Like ALLOCATE-VECTOR, on the DX stack if eligible and it fits, else the heap. */
#define MISER_OP_DX_ALLOCATE_VECTOR 203
/* Like MV-LIST, on the DX stack if it fits, else the heap. */
#define MISER_OP_DX_MV_LIST 204
/* Like EXIT-POINT, allocating the token on the DX stack if it fits, else the heap. */
#define MISER_OP_DX_EXIT_POINT 205
/* acc := slot count of the structure instance in register, whatever its structure. Trap TYPE-ERROR with class STRUCTURE if it is no structure instance, and INDEX-OUT-OF-BOUNDS if it has no such slot. */
#define MISER_OP_INSTANCE_REF 206
/* Store acc in slot count of the structure instance in register, checked as INSTANCE-REF checks it. */
#define MISER_OP_INSTANCE_SET 207
#define MISER_OP_COUNT 208

/* X(NAME, number, "operand letters", length in bytes) */
#define MISER_OPCODE_LIST(X) \
    X(NOP, 0, "", 1) \
    X(LDA, 1, "r", 2) \
    X(STA, 2, "r", 2) \
    X(MOVE, 3, "rr", 3) \
    X(LDA_CONST, 4, "k", 2) \
    X(LDA_FIXNUM, 5, "i", 2) \
    X(LDA_NIL, 6, "", 1) \
    X(LDA_T, 7, "", 1) \
    X(LDA_CLOSED, 8, "n", 2) \
    X(LDA_SPECIAL, 9, "k", 2) \
    X(STA_SPECIAL, 10, "k", 2) \
    X(LDA_FUNCTION, 11, "k", 2) \
    X(MAKE_CELL, 12, "", 1) \
    X(CELL_REF, 13, "", 1) \
    X(CELL_SET, 14, "r", 2) \
    X(LDA_W, 15, "R", 3) \
    X(STA_W, 16, "R", 3) \
    X(MOVE_W, 17, "RR", 5) \
    X(LDA_CONST_W, 18, "K", 3) \
    X(LDA_CLOSED_W, 19, "R", 3) \
    X(JUMP, 20, "j", 2) \
    X(JUMP_W, 21, "J", 5) \
    X(JUMP_IF_NIL, 22, "j", 2) \
    X(JUMP_IF_NOT_NIL, 23, "j", 2) \
    X(JUMP_IF_EQ, 24, "rj", 3) \
    X(JUMP_IF_NOT_EQ, 25, "rj", 3) \
    X(JUMP_IF_UNBOUND, 26, "rj", 3) \
    X(CALL, 27, "rrn", 4) \
    X(CALL_GLOBAL, 28, "krn", 4) \
    X(TAIL_CALL, 29, "rrn", 4) \
    X(TAIL_CALL_GLOBAL, 30, "krn", 4) \
    X(APPLY, 31, "rrn", 4) \
    X(TAIL_APPLY, 32, "rrn", 4) \
    X(MV_CALL, 33, "rrn", 4) \
    X(TAIL_MV_CALL, 34, "rrn", 4) \
    X(CALL_W, 35, "RRn", 6) \
    X(CALL_GLOBAL_W, 36, "KRn", 6) \
    X(TAIL_CALL_W, 37, "RRn", 6) \
    X(TAIL_CALL_GLOBAL_W, 38, "KRn", 6) \
    X(RETURN, 39, "", 1) \
    X(RETURN_MV, 40, "", 1) \
    X(ENTRY_EXACT, 41, "n", 2) \
    X(ENTRY, 42, "k", 2) \
    X(MAKE_CLOSURE, 43, "krn", 4) \
    X(MAKE_CLOSURE_W, 44, "KRN", 7) \
    X(VALUES, 45, "rn", 3) \
    X(MV_BIND, 46, "rn", 3) \
    X(MV_LIST, 47, "", 1) \
    X(VALUES_LIST, 48, "", 1) \
    X(BIND, 49, "k", 2) \
    X(UNBIND, 50, "n", 2) \
    X(CATCH, 51, "rJ", 6) \
    X(UNCATCH, 52, "", 1) \
    X(THROW, 53, "r", 2) \
    X(PROTECT, 54, "rJ", 6) \
    X(UNPROTECT, 55, "", 1) \
    X(CLEANUP_END, 56, "r", 2) \
    X(EXIT_POINT, 57, "rJ", 6) \
    X(EXIT_POINT_END, 58, "r", 2) \
    X(EXIT_TO, 59, "r", 2) \
    X(CAR, 60, "", 1) \
    X(CDR, 61, "", 1) \
    X(CONS, 62, "r", 2) \
    X(SET_CAR, 63, "r", 2) \
    X(SET_CDR, 64, "r", 2) \
    X(EQ, 65, "r", 2) \
    X(EQL, 66, "r", 2) \
    X(NOT, 67, "", 1) \
    X(ADD, 68, "r", 2) \
    X(SUB, 69, "r", 2) \
    X(MUL, 70, "r", 2) \
    X(ADD_FIXNUM, 71, "i", 2) \
    X(LESS, 72, "r", 2) \
    X(GREATER, 73, "r", 2) \
    X(LESS_EQ, 74, "r", 2) \
    X(GREATER_EQ, 75, "r", 2) \
    X(NUM_EQ, 76, "r", 2) \
    X(SVREF, 77, "r", 2) \
    X(SET_SVREF, 78, "rr", 3) \
    X(SCHAR, 79, "r", 2) \
    X(VECTOR_LENGTH, 80, "", 1) \
    X(TYPEP_CLASS, 81, "c", 2) \
    X(CHECK_CLASS, 82, "c", 2) \
    X(TYPE_CODE, 83, "", 1) \
    X(OBJECT_REF, 84, "rn", 3) \
    X(OBJECT_SET, 85, "rn", 3) \
    X(OBJECT_REF_X, 86, "r", 2) \
    X(OBJECT_SET_X, 87, "rr", 3) \
    X(HEADER_INFO, 88, "", 1) \
    X(ALLOCATE, 89, "w", 2) \
    X(ALLOCATE_VECTOR, 90, "w", 2) \
    X(CALL_PRIM, 91, "prn", 5) \
    X(BIND_X, 92, "r", 2) \
    X(CHAR_CODE, 93, "", 1) \
    X(CODE_CHAR, 94, "", 1) \
    X(LOGAND, 95, "r", 2) \
    X(LOGIOR, 96, "r", 2) \
    X(LOGXOR, 97, "r", 2) \
    X(ASH, 98, "r", 2) \
    X(QUOTIENT, 99, "r", 2) \
    X(REMAINDER, 100, "r", 2) \
    X(BYTE_REF, 101, "r", 2) \
    X(BYTE_SET, 102, "rr", 3) \
    X(BYTE_LENGTH, 103, "", 1) \
    X(AREF1, 104, "r", 2) \
    X(SET_AREF1, 105, "rr", 3) \
    X(VALUES_W, 106, "Rn", 4) \
    X(MV_BIND_W, 107, "Rn", 4) \
    X(APPLY_W, 108, "RRn", 6) \
    X(TAIL_APPLY_W, 109, "RRn", 6) \
    X(MV_CALL_W, 110, "RRn", 6) \
    X(TAIL_MV_CALL_W, 111, "RRn", 6) \
    X(CALL_PRIM_W, 112, "pRn", 6) \
    X(PROTECT_W, 113, "RJ", 7) \
    X(STRUCT_REF, 114, "kn", 3) \
    X(STRUCT_SET, 115, "rkn", 4) \
    X(STRUCT_TYPEP, 116, "k", 2) \
    X(STLD, 117, "rr", 3) \
    X(LDA_SPECIAL_W, 118, "K", 3) \
    X(STA_SPECIAL_W, 119, "K", 3) \
    X(LDA_FUNCTION_W, 120, "K", 3) \
    X(BIND_W, 121, "K", 3) \
    X(STRUCT_REF_W, 122, "Kn", 4) \
    X(STRUCT_SET_W, 123, "RKn", 6) \
    X(STRUCT_TYPEP_W, 124, "K", 3) \
    X(LD_CAR, 125, "r", 2) \
    X(LD_CDR, 126, "r", 2) \
    X(LD_RETURN, 127, "r", 2) \
    X(LD_TYPE, 128, "rc", 3) \
    X(LD_LESS, 129, "rr", 3) \
    X(LD_LESS_EQ, 130, "rr", 3) \
    X(LD_ADDI, 131, "ri", 3) \
    X(LD_ADD, 132, "rr", 3) \
    X(LD_AREF1, 133, "rr", 3) \
    X(STORE_JUMP, 134, "rj", 3) \
    X(DEBUG_ENTRY, 135, "k", 2) \
    X(MOVE4, 136, "d", 2) \
    X(STLD4, 137, "d", 2) \
    X(STA_0, 138, "", 1) \
    X(STA_1, 139, "", 1) \
    X(STA_2, 140, "", 1) \
    X(STA_3, 141, "", 1) \
    X(STA_4, 142, "", 1) \
    X(STA_5, 143, "", 1) \
    X(STA_6, 144, "", 1) \
    X(STA_7, 145, "", 1) \
    X(STA_8, 146, "", 1) \
    X(STA_9, 147, "", 1) \
    X(STA_10, 148, "", 1) \
    X(STA_11, 149, "", 1) \
    X(STA_12, 150, "", 1) \
    X(STA_13, 151, "", 1) \
    X(STA_14, 152, "", 1) \
    X(STA_15, 153, "", 1) \
    X(LDA_GLOBAL, 154, "k", 2) \
    X(STA_GLOBAL, 155, "k", 2) \
    X(LDA_GLOBAL_W, 156, "K", 3) \
    X(STA_GLOBAL_W, 157, "K", 3) \
    X(NEGATE, 158, "", 1) \
    X(SUB_FROM_ZERO, 159, "", 1) \
    X(JUMP_IF_NIL_W, 160, "J", 5) \
    X(JUMP_IF_NOT_NIL_W, 161, "J", 5) \
    X(JUMP_IF_EQ_W, 162, "rJ", 6) \
    X(JUMP_IF_NOT_EQ_W, 163, "rJ", 6) \
    X(JUMP_IF_UNBOUND_W, 164, "rJ", 6) \
    X(STORE_JUMP_W, 165, "rJ", 6) \
    X(SWITCH, 166, "KN", 5) \
    X(ADD_FX, 167, "r", 2) \
    X(SUB_FX, 168, "r", 2) \
    X(MUL_FX, 169, "r", 2) \
    X(LD_ADD_FX, 170, "rr", 3) \
    X(ADD_F64, 171, "r", 2) \
    X(SUB_F64, 172, "r", 2) \
    X(MUL_F64, 173, "r", 2) \
    X(ADD_RIGHT_F64, 174, "r", 2) \
    X(SUB_RIGHT_F64, 175, "r", 2) \
    X(MUL_RIGHT_F64, 176, "r", 2) \
    X(LD_ADD_F64, 177, "rr", 3) \
    X(AREF1_F64, 178, "r", 2) \
    X(LD_AREF1_F64, 179, "rr", 3) \
    X(ADD_F32, 180, "r", 2) \
    X(SUB_F32, 181, "r", 2) \
    X(MUL_F32, 182, "r", 2) \
    X(ADD_RIGHT_F32, 183, "r", 2) \
    X(SUB_RIGHT_F32, 184, "r", 2) \
    X(MUL_RIGHT_F32, 185, "r", 2) \
    X(LD_ADD_F32, 186, "rr", 3) \
    X(AREF1_F32, 187, "r", 2) \
    X(LD_AREF1_F32, 188, "rr", 3) \
    X(ADD_WORD, 189, "rc", 3) \
    X(SUB_WORD, 190, "rc", 3) \
    X(MUL_WORD, 191, "rc", 3) \
    X(LOGAND_WORD, 192, "rc", 3) \
    X(LOGIOR_WORD, 193, "rc", 3) \
    X(LOGXOR_WORD, 194, "rc", 3) \
    X(STLD_ARG, 195, "rr", 3) \
    X(DX_SAVE, 196, "r", 2) \
    X(DX_RESTORE, 197, "r", 2) \
    X(DX_CONS, 198, "r", 2) \
    X(DX_MAKE_CELL, 199, "", 1) \
    X(DX_MAKE_CLOSURE, 200, "krn", 4) \
    X(DX_MAKE_CLOSURE_W, 201, "KRN", 7) \
    X(DX_ALLOCATE, 202, "w", 2) \
    X(DX_ALLOCATE_VECTOR, 203, "w", 2) \
    X(DX_MV_LIST, 204, "", 1) \
    X(DX_EXIT_POINT, 205, "rJ", 6) \
    X(INSTANCE_REF, 206, "rn", 3) \
    X(INSTANCE_SET, 207, "rn", 3)

#endif
