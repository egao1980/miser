/* jit.c -- Compile hot loops and function bodies.
 *
 * Native code uses the interpreter's tagged frames. All fragments have
 * the same SLJIT register convention, so a Lisp call or return is a jump,
 * never C recursion. A failed guard returns the bytecode PC at which to
 * resume, with the instruction's inputs intact. No helper may collect or
 * stop the world while the native return addresses are in use.
 */

#include "miser.h"

#ifdef MISER_JIT

#include <stdio.h>
#include <stdlib.h>
#include <sljitLir.h>

#if !SLJIT_CONFIG_X86_64 && !SLJIT_CONFIG_ARM_64
#error "Miser's loop JIT requires x86-64 or AArch64"
#endif

typedef const unsigned char *(SLJIT_FUNC *native_fn)(struct thread *, uintptr_t);

_Static_assert(sizeof(native_fn) == sizeof(void *), "function and data pointer sizes differ");
_Static_assert(sizeof(sljit_sw) == WORD_BYTES, "a register holds a Lisp word");
_Static_assert(sizeof(atomic_int) == 4 && _Alignof(atomic_int) >= 4, "native poll width and alignment");

#define LOOP_BYTES 1024
#define FUNCTION_BYTES 2048
#define JIT_HIGH_WATER (3 * JIT_BLOCKS / 4)

static const struct {
    const char *format;
    unsigned length;
} instructions[] = {
#define X(name, number, format, length) {format, length},
    MISER_OPCODE_LIST(X)
#undef X
};

static struct native_code *find_or_compile(struct thread *at_poll, struct jit_site *site, value *tp,
                                           const unsigned char *pc, size_t bytes, const value *sample);
static value complex_dispatch(struct thread *th, const value *handler, unsigned op, value a, value b);

/* A cache hit should not set up the compiler's stack frame. */
static inline struct native_code *callee_code(struct thread *th, value *tp, const value *sample)
{
    const unsigned char *pc = template_code(tp);
    struct jit_site *site = jit_site(th, pc, 1);

    if (site->pc == pc) {
        if (site->compiled || !site->countdown) {
            return site->compiled;
        }
        if (site->countdown > 1) {
            site->countdown--;
            return NULL;
        }
    }
    return find_or_compile(NULL, site, tp, pc, 0, sample);
}

static int arithmetic_call(unsigned op)
{
    return op == MISER_OP_ADD || op == MISER_OP_LD_ADD || op == MISER_OP_SUB || op == MISER_OP_MUL;
}

static int complex_float(value v)
{
    unsigned w = is_headered(v) ? widetag_of(v) : 0;

    return w == MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT || w == MISER_WIDETAG_COMPLEX_SINGLE_FLOAT;
}

struct parameters {
    const value *defaults;
    size_t positional, keys;
    int rest;
};

/* Leave keyword parsing and APPLY's shared list to ENTRY. An ordinary
 * CALL can build a fresh rest list if no cons will need a refill. */
static int entry_parameters(struct thread *th, value *tp, unsigned index, size_t count,
                            struct parameters *params)
{
    value descriptor;
    const value *d;
    size_t length, required, optional, key_words;

    if (index >= header_info(tp[0])) {
        return 0;
    }
    descriptor = template_constants(tp)[index];
    if (!is_type(descriptor, MISER_WIDETAG_SIMPLE_VECTOR)) {
        return 0;
    }
    d = obj(descriptor);
    length = header_length(d[0]);
    if (length < 5 || !is_fixnum(d[1]) || !is_fixnum(d[2])) {
        return 0;
    }
    required = (size_t)fixnum_value(d[1]);
    optional = (size_t)fixnum_value(d[2]);
    if (required > count || optional > length - 5) {
        return 0;
    }
    key_words = length - 5 - optional;
    if (key_words % 2 || (key_words && d[4] == vm.nil)) {
        return 0;
    }
    params->positional = required + optional;
    params->keys = key_words / 2;
    params->rest = d[3] != vm.nil;
    if (count > params->positional) {
        if (!params->rest || d[4] != vm.nil ||
            (count - params->positional) * 2 * WORD_BYTES > th->conses.limit - th->conses.ptr) {
            return 0;
        }
        count = params->positional;
    }
    params->defaults = d + 6 + (count - required);
    return 1;
}

static size_t supply_arguments(struct thread *th, value *dest, size_t count, struct parameters params)
{
    const value *defaults = params.defaults;
    value rest = vm.nil;
    size_t i;

    while (count > params.positional) {
        rest = make_cons(th, dest[--count], rest);
    }
    while (count < params.positional) {
        dest[count++] = *defaults++;
    }
    if (params.rest) {
        dest[count++] = rest;
    }
    for (i = 0; i < params.keys; i++) {
        dest[count++] = defaults[2 * i + 1];
    }
    return count;
}

/* A tail call reuses the caller's header. Otherwise the return offset
 * is sufficient to unwind even if we discard every native address. */
static inline value *call_frame(struct thread *th, value caller, size_t first, size_t count,
                                uintptr_t resume, size_t offset)
{
    value *fp = th->fp, *dest = fp + first;

    if (!resume) {
        if (first) {
            memmove(fp, dest, count * sizeof *fp);
        }
        return fp;
    }
    th->jit_returns[th->jit_depth].address = resume;
    th->jit_returns[th->jit_depth++].top = th->sp;
    dest[MISER_FRAME_CALLER_FUNCTION] = caller;
    dest[MISER_FRAME_RETURN_PC] = make_fixnum((int64_t)offset);
    dest[MISER_FRAME_CALLER_FP] = make_fixnum(fp - th->regs.base);
    return dest;
}

static inline void enter_frame(struct thread *th, value *dest, size_t count, size_t size)
{
    while (count < size) {
        dest[count++] = vm.nil;
    }
    th->fp = dest;
    th->sp = dest + size;
}

/* The caller has guarded the function identity and the compiler has
 * checked the arity. Jump back to the same body, with no cache lookup. */
static int SLJIT_FUNC recursive_call(struct thread *th, const unsigned char *pc,
                                    uintptr_t resume, uintptr_t offset)
{
    size_t size = (size_t)(th->sp - th->fp);
    value *dest;

    if ((resume && (th->jit_depth == JIT_DEPTH || th->regs.fast - th->sp < pc[2])) ||
        th->nread_deadlines || atomic_load_explicit(&th->pending, memory_order_relaxed)) {
        return 0;
    }
    dest = call_frame(th, atomic_load_explicit(&th->fn, memory_order_relaxed),
                      pc[2], pc[3], resume, offset);
    enter_frame(th, dest, pc[3], size);
    return 1;
}

/* Resolve the binding on every call. Before changing any frame, check
 * everything that could require an interpreter slow path, including the
 * entry poll. A numeric trap has its arguments just above the live frame. */
static uintptr_t SLJIT_FUNC native_call(struct thread *th, const unsigned char *pc,
                                       uintptr_t resume, value acc)
{
    value caller = atomic_load_explicit(&th->fn, memory_order_relaxed);
    value *tp = template_of(caller), *fp = th->fp, *dest, *ctp;
    struct parameters params = {0};
    const unsigned char *entry;
    unsigned op = *pc;
    int trap = arithmetic_call(op);
    size_t first, count, size, top;
    value f, callee, a = 0, b = 0;
    struct native_code *target;

    if ((resume && th->jit_depth == JIT_DEPTH) || th->nread_deadlines) {
        return 0;
    }
    if (trap) {
        unsigned number = op == MISER_OP_MUL ? MISER_TRAP_GENERIC_MUL
                          : op == MISER_OP_SUB ? MISER_TRAP_GENERIC_SUB : MISER_TRAP_GENERIC_ADD;
        value vector = vm.roots[MISER_ROOT_TRAP_VECTOR];

        a = fp[pc[op == MISER_OP_LD_ADD ? 2 : 1]];
        b = op == MISER_OP_LD_ADD ? fp[pc[1]] : acc;
        if ((!complex_float(a) && !complex_float(b)) ||
            !is_type(vector, MISER_WIDETAG_SIMPLE_VECTOR) ||
            number >= header_length(obj(vector)[0])) {
            return 0;
        }
        f = word_load(&obj(vector)[1 + number]);
        if (f == vm.nil) {
            return 0;
        }
        first = (size_t)(th->sp - fp) + MISER_FRAME_HEADER_WORDS;
        count = 2;
    } else {
        f = op == MISER_OP_CALL_GLOBAL || op == MISER_OP_TAIL_CALL_GLOBAL
                ? template_constants(tp)[pc[1]] : fp[pc[1]];
        first = pc[2];
        count = pc[3];
    }
    /* A recursive call can reuse the current template, but only after
     * checking the live binding and the identity of the closure. */
    if (is_type(f, MISER_WIDETAG_SYMBOL)) {
        f = word_load(&obj(f)[MISER_SYMBOL_FUNCTION]);
    }
    if (f == caller) {
        callee = caller;
        ctp = tp;
    } else {
        callee = jit_callee(f);
        if (!callee) {
            return 0;
        }
        ctp = template_of(callee);
    }
    entry = template_code(ctp);
    size = template_frame_size(ctp);
    top = (size > count ? size : count) + (resume ? first : 0);
    if (fixnum_value(ctp[MISER_TEMPLATE_BYTECODE_LENGTH]) <= 2 || top > (size_t)(th->regs.fast - fp)) {
        return 0;
    }
    if (*entry == MISER_OP_ENTRY) {
        /* Account for ENTRY's scratch register and keyword slots too. */
        if (!entry_parameters(th, ctp, entry[1], count, &params) ||
            params.positional + params.rest + params.keys > size ||
            top + 1 + params.keys > (size_t)(th->regs.fast - fp)) {
            return 0;
        }
    } else if (*entry != MISER_OP_ENTRY_EXACT || entry[1] != count || size < count) {
        return 0;
    } else if (trap && !atomic_load_explicit(&th->pending, memory_order_relaxed)) {
        value result = complex_dispatch(th, ctp, op, a, b);

        if (result) {
            th->acc = result;
            th->mv_count = 1;
            return resume;
        }
    }
    target = callee_code(th, ctp, trap || params.defaults ? NULL : fp + first);
    if (!target || atomic_load_explicit(&th->pending, memory_order_relaxed)) {
        return 0;
    }
    dest = call_frame(th, caller, first, count, resume,
                      (size_t)(pc - template_code(tp)) + instructions[op].length);
    if (trap) {
        dest[0] = a;
        dest[1] = b;
        th->acc = b;
    }
    if (params.defaults) {
        count = supply_arguments(th, dest, count, params);
    }
    enter_frame(th, dest, count, size);
    atomic_store_explicit(&th->fn, callee, memory_order_relaxed);
    return target->body;
}

static uintptr_t SLJIT_FUNC native_return(struct thread *th)
{
    value *fp = th->fp;

    if (!th->jit_depth) {
        return 0;
    }
    atomic_store_explicit(&th->fn, fp[MISER_FRAME_CALLER_FUNCTION], memory_order_relaxed);
    th->fp = th->regs.base + fixnum_value(fp[MISER_FRAME_CALLER_FP]);
    raise_sp(th, th->jit_returns[--th->jit_depth].top, vm.nil);
    return th->jit_returns[th->jit_depth].address;
}

/* These primitives allocate at most one boxed double or complex. With
 * this much room alloc_raw cannot take its slow path. */
static int float_primitive(unsigned prim)
{
    return prim == MISER_PRIM_INTEGER_TO_DOUBLE || prim == MISER_PRIM_INTEGER_TO_SINGLE ||
           (prim >= MISER_PRIM_FLOAT_ADD && prim <= MISER_PRIM_FLOAT_CLASSIFY) ||
           prim == MISER_PRIM_COMPLEX_PART || prim == MISER_PRIM_FLOAT_COMPLEX;
}

static int room_to_box(struct thread *th)
{
    return th->small.limit - th->small.ptr >= MISER_COMPLEX_DOUBLE_FLOAT_FIXED_WORDS * WORD_BYTES;
}

static const value *specialization(const value *tp, size_t length)
{
    value flags = word_load(&tp[MISER_TEMPLATE_FLAGS]);

    if (is_type(flags, MISER_WIDETAG_SIMPLE_VECTOR) && header_length(word_load(obj(flags))) == length) {
        return obj(flags) + 1;
    }
    return NULL;
}

/* %COMPLEX-OP supplies #(widetag kind add subtract multiply). The
 * operation symbols and kind numbers belong to Lisp, not to the VM. */
static const value *complex_ops(const value *tp)
{
    const value *ops = specialization(tp, 5);

    return ops && word_load(ops) == make_fixnum(MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT) ? ops : NULL;
}

/* Keep both components unboxed, but decline any intermediate that
 * would leave the ordinary VM's immediate arithmetic path. */
static value complex_result(struct thread *th, const value *ops, value op, value a, value b)
{
    double ar, ai, br, bi, real, imag;
    value *p;

    if (!room_to_box(th) || th->nhandles > THREAD_HANDLES - 2 ||
        !is_type(a, MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT) ||
        !is_type(b, MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT)) {
        return 0;
    }
    ar = bits_double(obj(a)[MISER_COMPLEX_DOUBLE_FLOAT_REAL]);
    ai = bits_double(obj(a)[MISER_COMPLEX_DOUBLE_FLOAT_IMAG]);
    br = bits_double(obj(b)[MISER_COMPLEX_DOUBLE_FLOAT_REAL]);
    bi = bits_double(obj(b)[MISER_COMPLEX_DOUBLE_FLOAT_IMAG]);
    if (!flonum_encode(ar) || !flonum_encode(ai) || !flonum_encode(br) || !flonum_encode(bi)) {
        return 0;
    }
    if (op == word_load(&ops[2])) {
        real = ar + br;
        imag = ai + bi;
    } else if (op == word_load(&ops[3])) {
        real = ar - br;
        imag = ai - bi;
    } else if (op == word_load(&ops[4])) {
        /* Round all four products separately, as the Lisp code does. */
        double ac = ar * br, bd = ai * bi, ad = ar * bi, bc = ai * br;

        if (!flonum_encode(ac) || !flonum_encode(bd) || !flonum_encode(ad) || !flonum_encode(bc)) {
            return 0;
        }
        real = ac - bd;
        imag = ad + bc;
    } else {
        return 0;
    }
    if (!flonum_encode(real) || !flonum_encode(imag)) {
        return 0;
    }
    p = alloc_raw(th, MISER_COMPLEX_DOUBLE_FLOAT_FIXED_WORDS,
                  make_header(MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT, 0, 0));
    p[MISER_COMPLEX_DOUBLE_FLOAT_REAL] = double_bits(real);
    p[MISER_COMPLEX_DOUBLE_FLOAT_IMAG] = double_bits(imag);
    return tag_pointer(p, MISER_OBJECT_LOWTAG);
}

static value SLJIT_FUNC complex_double(struct thread *th)
{
    const value *args = th->fp;
    value fn = atomic_load_explicit(&th->fn, memory_order_relaxed);
    const value *ops = complex_ops(template_of(fn));

    if (!ops || args[3] != word_load(&ops[1]) || args[4] != args[3]) {
        return 0;
    }
    return complex_result(th, ops, args[0], args[1], args[2]);
}

/* Both calls in the standard handler are tail calls. Even when we omit
 * their frames, respect the stack limit and debugger entry checks. */
static const value *arithmetic_target(value name, unsigned arity, size_t available)
{
    value f;
    const unsigned char *entry;

    if (!is_type(name, MISER_WIDETAG_SYMBOL)) {
        return NULL;
    }
    f = word_load(&obj(name)[MISER_SYMBOL_FUNCTION]);
    if (!is_type(f, MISER_WIDETAG_TEMPLATE) || template_frame_size(obj(f)) > available ||
        fixnum_value(obj(f)[MISER_TEMPLATE_BYTECODE_LENGTH]) <= 2) {
        return NULL;
    }
    entry = template_code(obj(f));
    return entry[0] == MISER_OP_ENTRY_EXACT && entry[1] == arity ? obj(f) : NULL;
}

/* The trap vector and its function designator have already been resolved.
 * Follow #(operation %binary) and #(*kinds* %complex-op) afresh. */
static value complex_dispatch(struct thread *th, const value *handler, unsigned op, value a, value b)
{
    const value *wrapper = specialization(handler, 2), *binary, *path, *kernel, *ops;
    size_t available = (size_t)(th->regs.fast - th->sp) - MISER_FRAME_HEADER_WORDS;
    unsigned tag = MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT;
    unsigned index = op == MISER_OP_MUL ? 4 : op == MISER_OP_SUB ? 3 : 2;
    value kinds, operation;

    if (!wrapper) {
        return 0;
    }
    binary = arithmetic_target(word_load(&wrapper[1]), 3, available);
    path = binary ? specialization(binary, 2) : NULL;
    if (!path) {
        return 0;
    }
    kernel = arithmetic_target(word_load(&path[1]), 5, available);
    ops = kernel ? complex_ops(kernel) : NULL;
    operation = word_load(wrapper);
    kinds = word_load(path);
    if (!ops || operation != word_load(&ops[index]) || !is_type(kinds, MISER_WIDETAG_SYMBOL)) {
        return 0;
    }
    kinds = word_load(&obj(kinds)[MISER_SYMBOL_VALUE]);
    if (!is_type(kinds, MISER_WIDETAG_S8_VECTOR) || header_length(obj(kinds)[0]) <= tag ||
        make_fixnum(((const int8_t *)(obj(kinds) + 1))[tag]) != word_load(&ops[1])) {
        return 0;
    }
    return complex_result(th, ops, operation, a, b);
}

static int supported_primitive(unsigned prim)
{
    switch (prim) {
    case MISER_PRIM_SYMBOL_VALUE:
    case MISER_PRIM_SET_SYMBOL_VALUE:
    case MISER_PRIM_SYMBOL_GLOBAL_P:
    case MISER_PRIM_CLOS_LOOKUP_1:
    case MISER_PRIM_CLOS_LOOKUP_2:
    case MISER_PRIM_MEMORY_BARRIER:
    case MISER_PRIM_ADDRESS:
    case MISER_PRIM_RELOCATION_COUNTER:
    case MISER_PRIM_REPLACE_VECTOR:
    case MISER_PRIM_COMPARE_BYTES:
    case MISER_PRIM_FNV1A_BYTES:
    case MISER_PRIM_REPLACE_BYTES:
    case MISER_PRIM_INTEGER_COMPARE:
    case MISER_PRIM_INTEGER_ASH:
    case MISER_PRIM_INTEGER_LOGAND:
        return 1;
    default:
        return float_primitive(prim);
    }
}

static int SLJIT_FUNC native_primitive(struct thread *th, unsigned prim, value *args)
{
    if (prim == MISER_PRIM_REPLACE_VECTOR) {
        return jit_replace_vector(th, args);
    }
    /* The integer primitives can allocate bignums even though the
     * bytecode fast paths for these same operations never do. */
    if (prim == MISER_PRIM_INTEGER_ASH || prim == MISER_PRIM_INTEGER_LOGAND) {
        unsigned op = prim == MISER_PRIM_INTEGER_ASH ? MISER_OP_ASH : MISER_OP_LOGAND;

        return th->nhandles <= THREAD_HANDLES - 2 && is_fixnum(args[0]) && is_fixnum(args[1]) &&
               fixnum_arithmetic(op, args[0], args[1], &th->acc);
    }
    return (!float_primitive(prim) || room_to_box(th)) &&
           prim_call(th, prim, args, &th->acc) == PRIM_OK;
}

/* Keep IEEE unordered comparisons the same on both backends. Zero
 * denotes a miss, not NIL (which, like T, is a symbol). */
static value SLJIT_FUNC float_compare(value a, value b, unsigned op)
{
    double x, y;
    int result;

    if (!comparison_double(a, &x) || !comparison_double(b, &y)) {
        return 0;
    }
    switch (op) {
    case MISER_OP_LESS:
    case MISER_OP_LD_LESS:
        result = x < y;
        break;
    case MISER_OP_LESS_EQ:
    case MISER_OP_LD_LESS_EQ:
        result = x <= y;
        break;
    case MISER_OP_GREATER:
        result = x > y;
        break;
    case MISER_OP_GREATER_EQ:
        result = x >= y;
        break;
    default:
        result = x == y;
        break;
    }
    return result ? vm.t : vm.nil;
}

/* Only narrow registers and constants are translated. Check their
 * indices before turning them into native memory operands. */
static int operands_fit(unsigned op, const unsigned char *p, size_t frame, size_t constants)
{
    const char *format;

    if (op >= MISER_OP_STA_0 && op <= MISER_OP_STA_15) {
        return op - MISER_OP_STA_0 < frame;
    }
    if (op >= MISER_OP_CALL && op <= MISER_OP_TAIL_CALL_GLOBAL) {
        int global = op == MISER_OP_CALL_GLOBAL || op == MISER_OP_TAIL_CALL_GLOBAL;
        int tail = op == MISER_OP_TAIL_CALL || op == MISER_OP_TAIL_CALL_GLOBAL;

        return p[0] < (global ? constants : frame) && (tail || p[1] >= MISER_FRAME_HEADER_WORDS)
               && (size_t)p[1] + p[2] <= frame;
    }
    if (op == MISER_OP_VALUES || op == MISER_OP_MV_BIND) {
        return (size_t)p[0] + p[1] <= frame;
    }
    if (op == MISER_OP_CALL_PRIM) {
        return (size_t)p[2] + p[3] <= frame;
    }
    for (format = instructions[op].format; *format; format++, p++) {
        if ((*format == 'r' && *p >= frame) || (*format == 'k' && *p >= constants) ||
            (*format == 'd' && ((*p & 15) >= frame || (*p >> 4) >= frame))) {
            return 0;
        }
        if (strchr("RKpN", *format)) {
            p++;
        } else if (*format == 'J') {
            p += 3;
        }
    }
    return 1;
}

enum {
    TH = SLJIT_S0, FP = SLJIT_S1, ACC = SLJIT_S2, NIL_REG = SLJIT_S3, T_REG = SLJIT_S4,
    A = SLJIT_R0, B = SLJIT_R1, TMP = SLJIT_R2, HEADER = SLJIT_R3
};

#define SLOT(i) SLJIT_MEM1(FP), ((sljit_sw)(i) * WORD_BYTES)
#define FIELD(name) SLJIT_MEM1(TH), offsetof(struct thread, name)
#define FIX8(x) SLJIT_IMM, to_signed(make_fixnum((int8_t)(x)))
#define CALL(c, args, fn) sljit_emit_icall(c, SLJIT_CALL, args, SLJIT_IMM, SLJIT_FUNC_ADDR(fn))

struct point {
    unsigned length;            /* zero between instruction boundaries */
    struct sljit_label *label;  /* non-NULL once emitted */
};

struct patch {
    struct sljit_jump *jump;
    unsigned target;
    struct patch *next;
};

struct builder {
    struct sljit_compiler *c;
    const unsigned char *start;
    value self;                 /* fixed-arity body, never a loop fragment */
    unsigned pc, bytes;
    size_t frame;
    const value *sample;
    size_t sampled;
    struct point *points;
    struct patch *branches, *exits;
};

static void patch(struct builder *b, struct sljit_jump *jump, unsigned target, int native)
{
    struct patch **list = native ? &b->branches : &b->exits;
    struct patch *p = sljit_alloc_memory(b->c, sizeof *p);

    if (!p) {
        return; /* SLJIT records the allocation failure. */
    }
    *p = (struct patch){jump, target, *list};
    *list = p;
}

static void guard(struct builder *b, struct sljit_jump *failure)
{
    patch(b, failure, b->pc, 0);
}

static void emit_call(struct builder *b, int tail, int recursive)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *resume = NULL;

    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, B, 0, SLJIT_IMM, (sljit_sw)(uintptr_t)(b->start + b->pc));
    if (tail) {
        sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_IMM, 0);
    } else {
        resume = sljit_emit_op_addr(c, SLJIT_MOV_ADDR, TMP, 0);
    }
    if (recursive) {
        /* The body starts just past the two-byte ENTRY-EXACT. */
        sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_IMM, 2 + b->pc + b->points[b->pc].length);
        CALL(c, SLJIT_ARGS4(32, P, P, W, W), recursive_call);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));
        sljit_emit_op1(c, SLJIT_MOV_P, FP, 0, FIELD(fp));
        sljit_set_label(sljit_emit_jump(c, SLJIT_JUMP), b->points[0].label);
    } else {
        sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, ACC, 0);
        CALL(c, SLJIT_ARGS4(W, P, P, W, W), native_call);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0));
        sljit_emit_op1(c, SLJIT_MOV_P, FP, 0, FIELD(fp));
        if (arithmetic_call(b->start[b->pc])) {
            /* The handler's right argument, or the result on a direct hit. */
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));
        }
        sljit_emit_ijump(c, SLJIT_JUMP, A, 0);
    }
    if (!tail) {
        sljit_set_label(resume, sljit_emit_label(c));
    }
}

static void emit_return(struct builder *b, unsigned op, const unsigned char *p)
{
    struct sljit_compiler *c = b->c;

    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
    CALL(c, SLJIT_ARGS1(W, P), native_return);
    guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0));
    if (op == MISER_OP_LD_RETURN) {
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLOT(p[0]));
    }
    if (op != MISER_OP_RETURN_MV) {
        sljit_emit_op1(c, SLJIT_MOV32, FIELD(mv_count), SLJIT_IMM, 1);
    }
    sljit_emit_op1(c, SLJIT_MOV_P, FP, 0, FIELD(fp));
    sljit_emit_ijump(c, SLJIT_JUMP, A, 0);
}

static void check_fixnum(struct builder *b, int reg)
{
    sljit_emit_op2u(b->c, SLJIT_AND | SLJIT_SET_Z, reg, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
    guard(b, sljit_emit_jump(b->c, SLJIT_NOT_ZERO));
}

static void check_tag(struct builder *b, int reg, unsigned mask, unsigned tag)
{
    sljit_emit_op2(b->c, SLJIT_AND, TMP, 0, reg, 0, SLJIT_IMM, mask);
    guard(b, sljit_emit_cmp(b->c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, tag));
}

/* Compare A and B and put a Lisp boolean in ACC. SLJIT's condition
 * pairs share a flag, selected by the even member of the pair. */
static void compare(struct sljit_compiler *c, int condition)
{
    int flag = condition == SLJIT_EQUAL ? SLJIT_SET_Z : SLJIT_SET(condition & ~1);

    sljit_emit_op2u(c, SLJIT_SUB | flag, A, 0, B, 0);
    sljit_emit_select(c, condition, ACC, T_REG, 0, NIL_REG);
}

enum leaf {
    NO_LEAF, LEAF_ARG, LEAF_EQ, LEAF_EQL, LEAF_TEST, LEAF_CDR, LEAF_CDDR, LEAF_ENDP,
    LEAF_MATRIX_REF, LEAF_MATRIX_SET
};

/* %RANK-2-DATA calls ARRAY-DATA for displaced arrays. Keep that call
 * and all error handling in Lisp. The column must fit its own axis,
 * not just the enclosing vector. */
static int SLJIT_FUNC matrix_element(struct thread *th, const value *args, int set)
{
    value array = args[set], row = args[set + 1], column = args[set + 2];
    const value *p;
    value columns, data, index;

    if (!is_type(array, MISER_WIDETAG_ARRAY_HEADER) || !is_fixnum(row | column)) {
        return 0;
    }
    p = obj(array);
    if (header_info(word_load(p)) != 2 || is_fixnum(word_load(&p[MISER_ARRAY_HEADER_DISPLACEMENT]))) {
        return 0;
    }
    columns = word_load(&p[MISER_ARRAY_HEADER_FIXED_WORDS + 1]);
    if (row >= word_load(&p[MISER_ARRAY_HEADER_FIXED_WORDS]) || column >= columns) {
        return 0;
    }
    data = word_load(&p[MISER_ARRAY_HEADER_DATA]);
    index = (row >> MISER_FIXNUM_TAG_BITS) * columns + column;
    if (!set) {
        return jit_vector_ref(data, index, th);
    }
    if (!jit_vector_set(data, index, args[0], th)) {
        return 0;
    }
    th->acc = args[0];
    return 1;
}

#define NIL_GUARDS 3

struct short_path {
    unsigned left, right;
    unsigned test;              /* which NIL guard can also accept EQ */
    unsigned ntests, nil[NIL_GUARDS];
};

/* A non-NIL test can replace the default EQL with a tail call on the
 * same two arguments. Recognize EQ by the actual callback's code, not
 * by the name or a previous invocation's test. */
static value SLJIT_FUNC compare_with_test(value a, value b, value test)
{
    static const unsigned char eq_code[] = {
        MISER_OP_ENTRY_EXACT, 2, MISER_OP_LDA, 1, MISER_OP_EQ, 0, MISER_OP_RETURN
    };

    if (test == vm.nil) {
        return jit_eql(a, b);
    }
    if (is_type(test, MISER_WIDETAG_TEMPLATE) && template_frame_size(obj(test)) == 2 &&
        obj(test)[MISER_TEMPLATE_BYTECODE_LENGTH] == make_fixnum(sizeof eq_code) &&
        !memcmp(template_code(obj(test)), eq_code, sizeof eq_code) && jit_callee(test)) {
        return a == b ? vm.t : vm.nil;
    }
    return 0;
}

/* Follow only the NIL arms of optional callbacks, e.g. %KEY and
 * SATISFIES-TEST-P. Along this path the accumulator must always name
 * an original argument, and no register may change. */
static enum leaf recognize_path(const unsigned char *code, size_t length, unsigned nargs,
                                struct short_path *path)
{
    unsigned acc = nargs;
    const unsigned char *callback = NULL;
    size_t pc = 2;

    while (pc < length) {
        unsigned op = code[pc];
        const unsigned char *p = code + pc + 1;

        if (op >= MISER_OP_COUNT || (pc += instructions[op].length) > length) {
            return NO_LEAF;
        }
        switch (op) {
        case MISER_OP_LDA:
            acc = p[0];
            break;
        case MISER_OP_STLD4:
            if (acc >= nargs || (p[0] & 15u) != acc) {
                return NO_LEAF;
            }
            acc = p[0] >> 4;
            break;
        case MISER_OP_JUMP_IF_NIL: {
            int delta = (int8_t)p[0];

            if (delta <= 0 || acc >= nargs || path->ntests == NIL_GUARDS) {
                return NO_LEAF;
            }
            path->nil[path->ntests++] = acc;
            /* Two moves into fresh registers followed by a tail call. */
            if (delta >= 8 && length - pc >= 8) {
                const unsigned char *arm = code + pc;

                if (arm[0] == MISER_OP_MOVE4 && arm[2] == MISER_OP_MOVE4 &&
                    arm[4] == MISER_OP_TAIL_CALL && arm[5] == acc && arm[7] == 2 &&
                    arm[6] >= nargs && (arm[1] >> 4) == arm[6] && (arm[3] >> 4) == arm[6] + 1) {
                    callback = arm;
                    path->test = path->ntests - 1;
                }
            }
            pc += (size_t)delta;
            break;
        }
        case MISER_OP_LD_RETURN:
            acc = p[0];
            /* fall through */
        case MISER_OP_RETURN:
            path->left = acc;
            return acc < nargs ? LEAF_ARG : NO_LEAF;
        case MISER_OP_EQ:
        case MISER_OP_EQL:
            if (acc >= nargs || p[0] >= nargs || pc == length || code[pc] != MISER_OP_RETURN) {
                return NO_LEAF;
            }
            path->left = p[0];
            path->right = acc;
            if (op == MISER_OP_EQL && callback && (callback[1] & 15) == p[0] &&
                (callback[3] & 15u) == acc) {
                return LEAF_TEST;
            }
            return op == MISER_OP_EQ ? LEAF_EQ : LEAF_EQL;
        default:
            return NO_LEAF;
        }
        if (acc >= nargs) {
            return NO_LEAF;
        }
    }
    return NO_LEAF;
}

/* Recognize the bytecode, not a Lisp function name. For ENDP only
 * inline the fall-through case (a cons). An image template's address
 * cannot be recycled while the code is cached. */
static enum leaf recognize_leaf(value f, unsigned nargs, struct short_path *path)
{
    static const unsigned char cdr_prefix[] = {
        MISER_OP_ENTRY_EXACT, 1, MISER_OP_LD_CDR, 0
    };
    static const unsigned char endp_prefix[] = {
        MISER_OP_ENTRY_EXACT, 1, MISER_OP_LD_TYPE, 0, MISER_CLASS_CONS, MISER_OP_JUMP_IF_NIL
    };
    const unsigned char *code;
    size_t n;

    if (!is_function(f) || !in_image(obj(f)) || widetag_of(f) != MISER_WIDETAG_TEMPLATE ||
        !jit_callee(f)) {
        return NO_LEAF;
    }
    code = template_code(obj(f));
    n = (size_t)fixnum_value(obj(f)[MISER_TEMPLATE_BYTECODE_LENGTH]);
    if (n < 2 || code[0] != MISER_OP_ENTRY_EXACT || code[1] != nargs ||
        template_frame_size(obj(f)) < nargs) {
        return NO_LEAF;
    }
    if (nargs == 3 || nargs == 4) {
        const value *op = specialization(obj(f), 1);

        if (op && word_load(op) == make_fixnum(nargs == 3 ? MISER_OP_AREF1 : MISER_OP_SET_AREF1)) {
            return nargs == 3 ? LEAF_MATRIX_REF : LEAF_MATRIX_SET;
        }
    }
    if (nargs == 1 && (n == 5 || n == 6) && !memcmp(code, cdr_prefix, sizeof cdr_prefix) &&
        code[n - 1] == MISER_OP_RETURN && (n == 5 || code[4] == MISER_OP_CDR)) {
        return n == 5 ? LEAF_CDR : LEAF_CDDR;
    }
    if (nargs == 1 && n >= 9 && !memcmp(code, endp_prefix, sizeof endp_prefix) &&
        code[7] == MISER_OP_LDA_NIL && code[8] == MISER_OP_RETURN) {
        return LEAF_ENDP;
    }
    return n <= 64 ? recognize_path(code, n, nargs, path) : NO_LEAF;
}

/* Sample only the live input registers. Recheck the actual function
 * every time, and keep the regular call path for misses (including NIL
 * at the end of a list) rather than abandoning the enclosing loop. */
static void emit_lisp_call(struct builder *b, const unsigned char *p, const value *k, int tail)
{
    struct sljit_compiler *c = b->c;
    struct short_path path = {0};
    struct sljit_jump *miss[2 + NIL_GUARDS], *finish = NULL;
    struct sljit_label *slow;
    unsigned r = p[0], first = p[1], nmiss = 0, i;
    const value *slot = NULL;
    value f = 0;
    enum leaf kind;
    int recursive;

    if (p[-1] == MISER_OP_CALL_GLOBAL || p[-1] == MISER_OP_TAIL_CALL_GLOBAL) {
        if (is_type(k[r], MISER_WIDETAG_SYMBOL)) {
            slot = &obj(k[r])[MISER_SYMBOL_FUNCTION];
            f = word_load(slot);
        }
    } else if (b->sample && r < b->sampled) {
        f = b->sample[r];
    }
    recursive = b->self && f == b->self && p[2] == b->start[-1];
    kind = recursive ? NO_LEAF : recognize_leaf(f, p[2], &path);
    if (!recursive && kind == NO_LEAF) {
        emit_call(b, tail, 0);
        return;
    }
    if (slot) {
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)slot);
    } else {
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(r));
    }
    if (recursive) {
        guard(b, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, A, 0, FIELD(fn)));
        emit_call(b, tail, 1);
        return;
    }
    miss[nmiss++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, A, 0, SLJIT_IMM, to_signed(f));
    for (i = 0; i < path.ntests; i++) {
        if (kind != LEAF_TEST || i != path.test) {
            miss[nmiss++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, SLOT(first + path.nil[i]), NIL_REG, 0);
        }
    }
    guard(b, sljit_emit_cmp(c, SLJIT_NOT_EQUAL | SLJIT_32, FIELD(pending), SLJIT_IMM, 0));
    guard(b, sljit_emit_cmp(c, SLJIT_NOT_EQUAL | SLJIT_32, FIELD(nread_deadlines), SLJIT_IMM, 0));
    if (tail) {
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, FIELD(jit_depth), SLJIT_IMM, 0));
    }
    sljit_emit_op2(c, SLJIT_ADD, TMP, 0, FP, 0, SLJIT_IMM,
                   (template_frame_size(obj(f)) + (tail ? 0 : first)) * WORD_BYTES);
    guard(b, sljit_emit_cmp(c, SLJIT_GREATER, TMP, 0, FIELD(regs.fast)));
    if (kind == LEAF_ARG) {
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLOT(first + path.left));
    } else if (kind == LEAF_MATRIX_REF || kind == LEAF_MATRIX_SET) {
        sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
        sljit_emit_op2(c, SLJIT_ADD, B, 0, FP, 0, SLJIT_IMM, first * WORD_BYTES);
        sljit_emit_op1(c, SLJIT_MOV32, TMP, 0, SLJIT_IMM, kind == LEAF_MATRIX_SET);
        CALL(c, SLJIT_ARGS3(32, P, P, 32), matrix_element);
        miss[nmiss++] = sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));
    } else if (kind == LEAF_EQ || kind == LEAF_EQL || kind == LEAF_TEST) {
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(first + path.left));
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(first + path.right));
        if (kind == LEAF_EQ) {
            compare(c, SLJIT_EQUAL);
        } else {
            if (kind == LEAF_TEST) {
                sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLOT(first + path.nil[path.test]));
                CALL(c, SLJIT_ARGS3(W, W, W, W), compare_with_test);
                miss[nmiss++] = sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0);
            } else {
                CALL(c, SLJIT_ARGS2(W, W, W), jit_eql);
            }
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
        }
    } else {
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(first));
        sljit_emit_op2(c, SLJIT_AND, TMP, 0, A, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
        miss[nmiss++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_CONS_LOWTAG);
        if (kind == LEAF_ENDP) {
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, NIL_REG, 0);
        } else {
            if (kind == LEAF_CDDR) {
                sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM1(A), WORD_BYTES - MISER_CONS_LOWTAG);
                check_tag(b, A, MISER_LOWTAG_MASK, MISER_CONS_LOWTAG);
            }
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM1(A), WORD_BYTES - MISER_CONS_LOWTAG);
        }
    }
    if (tail) {
        emit_return(b, MISER_OP_RETURN, p);
    } else {
        sljit_emit_op1(c, SLJIT_MOV32, FIELD(mv_count), SLJIT_IMM, 1);
        finish = sljit_emit_jump(c, SLJIT_JUMP);
    }
    slow = sljit_emit_label(c);
    for (i = 0; i < nmiss; i++) {
        sljit_set_label(miss[i], slow);
    }
    emit_call(b, tail, 0);
    if (finish) {
        sljit_set_label(finish, sljit_emit_label(c));
    }
}

static void checked_arithmetic(struct builder *b, int op, int rhs, sljit_sw arg)
{
    sljit_emit_op2(b->c, op | SLJIT_SET_OVERFLOW, TMP, 0, A, 0, rhs, arg);
    guard(b, sljit_emit_jump(b->c, SLJIT_OVERFLOW));
    sljit_emit_op1(b->c, SLJIT_MOV, ACC, 0, TMP, 0);
}

/* Invert flonum_encode. The rotated exponent bits that the tag replaced
 * are 10 or 01 according to the high bit. For the two zero codes the
 * XOR leaves just the rotated sign bit. */
static void unpack_double(struct sljit_compiler *c, int word, int freg)
{
    struct sljit_jump *zero;

    sljit_emit_op2(c, SLJIT_XOR, TMP, 0, word, 0, SLJIT_IMM, to_signed(MISER_FLONUM_POSITIVE_ZERO));
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, TMP, 0, SLJIT_IMM, ~4);
    zero = sljit_emit_jump(c, SLJIT_ZERO);
    sljit_emit_op2(c, SLJIT_ASHR, TMP, 0, word, 0, SLJIT_IMM, 63);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, TMP, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
    sljit_emit_op2(c, SLJIT_XOR, TMP, 0, TMP, 0, word, 0);
    sljit_set_label(zero, sljit_emit_label(c));
    sljit_emit_op2(c, SLJIT_ROTR, TMP, 0, TMP, 0, SLJIT_IMM, MISER_FLONUM_ROTATION);
    sljit_emit_fcopy(c, SLJIT_COPY_TO_F64, freg, TMP);
}

static void double_result(struct builder *b, int pack)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *zero, *done;

    sljit_emit_fcopy(c, SLJIT_COPY_FROM_F64, SLJIT_FR0, TMP);
    sljit_emit_op2(c, SLJIT_AND | SLJIT_SET_Z, HEADER, 0, TMP, 0, SLJIT_IMM, INT64_MAX);
    zero = sljit_emit_jump(c, SLJIT_ZERO);
    /* Only magnitudes strictly between 0x3000... and 0x5000... fit.
     * On a miss the interpreter boxes or traps, with the original inputs. */
    sljit_emit_op2(c, SLJIT_SUB, HEADER, 0, HEADER, 0, SLJIT_IMM, MISER_FLONUM_EXCLUDED_BITS + 1);
    guard(b, sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, HEADER, 0, SLJIT_IMM, (INT64_C(1) << 61) - 1));
    if (!pack) {
        sljit_set_label(zero, sljit_emit_label(c));
        return;
    }
    sljit_emit_op2(c, SLJIT_ROTL, TMP, 0, TMP, 0, SLJIT_IMM, MISER_FLONUM_ROTATION);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, TMP, 0, SLJIT_IMM, ~MISER_FIXNUM_TAG_MASK);
    sljit_emit_op2(c, SLJIT_OR, ACC, 0, TMP, 0, SLJIT_IMM, MISER_FLONUM_TAG);
    done = sljit_emit_jump(c, SLJIT_JUMP);
    sljit_set_label(zero, sljit_emit_label(c));
    sljit_emit_op2(c, SLJIT_LSHR, TMP, 0, TMP, 0, SLJIT_IMM, 61);
    sljit_emit_op2(c, SLJIT_OR, ACC, 0, TMP, 0, SLJIT_IMM, to_signed(MISER_FLONUM_POSITIVE_ZERO));
    sljit_set_label(done, sljit_emit_label(c));
}

static void single_result(struct builder *b, int pack)
{
    struct sljit_compiler *c = b->c;

    sljit_emit_fcopy(c, SLJIT_COPY32_FROM_F32, SLJIT_FR0, TMP);
    sljit_emit_op2(c, SLJIT_AND32, HEADER, 0, TMP, 0, SLJIT_IMM, 0x7f800000);
    guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, HEADER, 0, SLJIT_IMM, 0x7f800000));
    if (pack) {
        sljit_emit_op1(c, SLJIT_MOV_U32, TMP, 0, TMP, 0);
        sljit_emit_op2(c, SLJIT_SHL, TMP, 0, TMP, 0, SLJIT_IMM, MISER_IMMEDIATE_PAYLOAD_SHIFT);
        sljit_emit_op2(c, SLJIT_OR, ACC, 0, TMP, 0, SLJIT_IMM, MISER_SINGLE_FLOAT_SUBTAG);
    }
}

static int float_op(unsigned op)
{
    return op == MISER_OP_SUB ? SLJIT_SUB_F64 : op == MISER_OP_MUL ? SLJIT_MUL_F64 : SLJIT_ADD_F64;
}

static void float_arithmetic(struct builder *b, int op)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *other, *done, *generic, *single_done;

    sljit_emit_op2(c, SLJIT_AND, TMP, 0, A, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
    other = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_FLONUM_TAG);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, B, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
    generic = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_FLONUM_TAG);
    unpack_double(c, A, SLJIT_FR0);
    unpack_double(c, B, SLJIT_FR1);
    sljit_emit_fop2(c, op, SLJIT_FR0, 0, SLJIT_FR0, 0, SLJIT_FR1, 0);
    double_result(b, 1);
    done = sljit_emit_jump(c, SLJIT_JUMP);

    sljit_set_label(other, sljit_emit_label(c));
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, A, 0, SLJIT_IMM, MISER_IMMEDIATE_SUBTAG_MASK);
    other = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_SINGLE_FLOAT_SUBTAG);
    check_tag(b, B, MISER_IMMEDIATE_SUBTAG_MASK, MISER_SINGLE_FLOAT_SUBTAG);
    sljit_emit_op2(c, SLJIT_LSHR, A, 0, A, 0, SLJIT_IMM, MISER_IMMEDIATE_PAYLOAD_SHIFT);
    sljit_emit_op2(c, SLJIT_LSHR, B, 0, B, 0, SLJIT_IMM, MISER_IMMEDIATE_PAYLOAD_SHIFT);
    sljit_emit_fcopy(c, SLJIT_COPY32_TO_F32, SLJIT_FR0, A);
    sljit_emit_fcopy(c, SLJIT_COPY32_TO_F32, SLJIT_FR1, B);
    sljit_emit_fop2(c, op | SLJIT_32, SLJIT_FR0, 0, SLJIT_FR0, 0, SLJIT_FR1, 0);
    single_result(b, 1);
    single_done = sljit_emit_jump(c, SLJIT_JUMP);

    /* Resolve the current generic handler before trying its specialization. */
    sljit_set_label(other, sljit_emit_label(c));
    sljit_set_label(generic, sljit_emit_label(c));
    emit_call(b, 0, 0);
    sljit_set_label(done, sljit_emit_label(c));
    sljit_set_label(single_done, sljit_emit_label(c));
}

static void binary(struct builder *b, unsigned op)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *other, *done;

    sljit_emit_op2(c, SLJIT_OR, TMP, 0, A, 0, B, 0);
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, TMP, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
    other = sljit_emit_jump(c, SLJIT_NOT_ZERO);
    switch (op) {
    case MISER_OP_LD_ADD:
    case MISER_OP_ADD:
        checked_arithmetic(b, SLJIT_ADD, B, 0);
        break;
    case MISER_OP_SUB:
        checked_arithmetic(b, SLJIT_SUB, B, 0);
        break;
    case MISER_OP_MUL:
        /* Untag just one factor: signed word overflow is then exactly
         * fixnum overflow. */
        sljit_emit_op2(c, SLJIT_ASHR, A, 0, A, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
        checked_arithmetic(b, SLJIT_MUL, B, 0);
        break;
    case MISER_OP_LOGAND:
    case MISER_OP_LOGIOR:
    case MISER_OP_LOGXOR:
        guard(b, other);
        sljit_emit_op2(c, op == MISER_OP_LOGAND ? SLJIT_AND
                          : op == MISER_OP_LOGIOR ? SLJIT_OR : SLJIT_XOR, ACC, 0, A, 0, B, 0);
        return;
    case MISER_OP_LD_LESS:
    case MISER_OP_LESS:
        compare(c, SLJIT_SIG_LESS);
        break;
    case MISER_OP_LD_LESS_EQ:
    case MISER_OP_LESS_EQ:
        compare(c, SLJIT_SIG_LESS_EQUAL);
        break;
    case MISER_OP_GREATER:
        compare(c, SLJIT_SIG_GREATER);
        break;
    case MISER_OP_GREATER_EQ:
        compare(c, SLJIT_SIG_GREATER_EQUAL);
        break;
    case MISER_OP_NUM_EQ:
        compare(c, SLJIT_EQUAL);
        break;
    }
    done = sljit_emit_jump(c, SLJIT_JUMP);
    sljit_set_label(other, sljit_emit_label(c));
    if (op == MISER_OP_ADD || op == MISER_OP_LD_ADD || op == MISER_OP_SUB || op == MISER_OP_MUL) {
        float_arithmetic(b, float_op(op));
    } else {
        sljit_emit_op1(c, SLJIT_MOV32, TMP, 0, SLJIT_IMM, op);
        CALL(c, SLJIT_ARGS3(W, W, W, 32), float_compare);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0));
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
    }
    sljit_set_label(done, sljit_emit_label(c));
}

/* With a tagged pointer in A, check the header and leave its length in
 * HEADER. Aligned word loads on both targets have word_load semantics. */
static void load_length(struct builder *b, int lowtag, unsigned widetag)
{
    struct sljit_compiler *c = b->c;

    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(A), -lowtag);
    check_tag(b, HEADER, MISER_HEADER_WIDETAG_MASK, widetag);
    sljit_emit_op2(c, SLJIT_LSHR, HEADER, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
}

/* A and B become the base of the data and an untagged, checked index. */
static void vector_address(struct builder *b)
{
    struct sljit_compiler *c = b->c;

    sljit_emit_op2(c, SLJIT_LSHR, B, 0, B, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
    guard(b, sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, B, 0, HEADER, 0));
    sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM, WORD_BYTES - MISER_OBJECT_LOWTAG);
}

/* SET-AREF1 leaves the stored value in ACC. Only omit that result
 * when the next instruction unconditionally replaces it. */
static int discards_acc(unsigned op)
{
    return op == MISER_OP_LDA || op == MISER_OP_LDA_CONST || op == MISER_OP_LDA_FIXNUM ||
           op == MISER_OP_LDA_NIL || op == MISER_OP_LDA_T || op == MISER_OP_LD_ADDI ||
           op == MISER_OP_LD_RETURN;
}

/* Keep the right operand in FR0 from a float-vector load through
 * consecutive arithmetic. No Lisp state changes before the final store
 * or pack: a failed check can replay the original AREF1. The ordinary
 * path still emits every instruction for other types and branch targets. */
static void float_vector_path(struct builder *b, unsigned next, unsigned end, int write, int single)
{
    struct sljit_compiler *c = b->c;
    int tag = single ? MISER_WIDETAG_SINGLE_FLOAT_VECTOR : MISER_WIDETAG_DOUBLE_FLOAT_VECTOR;
    int move = single ? SLJIT_MOV_F32 : SLJIT_MOV_F64;
    struct sljit_jump *other = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, tag);

    sljit_emit_op2(c, SLJIT_LSHR, HEADER, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
    vector_address(b);
    sljit_emit_fop1(c, move, SLJIT_FR0, 0, SLJIT_MEM2(A, B), single ? 2 : 3);
    while (next < end) {
        int op = float_op(b->start[next]);

        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(b->start[next + 1]));
        if (single) {
            check_tag(b, A, MISER_IMMEDIATE_SUBTAG_MASK, MISER_SINGLE_FLOAT_SUBTAG);
            sljit_emit_op2(c, SLJIT_LSHR, A, 0, A, 0, SLJIT_IMM, MISER_IMMEDIATE_PAYLOAD_SHIFT);
            sljit_emit_fcopy(c, SLJIT_COPY32_TO_F32, SLJIT_FR1, A);
        } else {
            /* A boxed operand would call the live arithmetic handler. */
            double_result(b, 0);
            check_tag(b, A, MISER_FIXNUM_TAG_MASK, MISER_FLONUM_TAG);
            unpack_double(c, A, SLJIT_FR1);
        }
        sljit_emit_fop2(c, op | (single ? SLJIT_32 : 0), SLJIT_FR0, 0, SLJIT_FR1, 0, SLJIT_FR0, 0);
        next += b->points[next].length;
        if (single) {
            single_result(b, !write && next == end);
        }
    }
    if (write) {
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(b->start[end + 1]));
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(b->start[end + 2]));
        check_fixnum(b, B);
        check_tag(b, A, MISER_LOWTAG_MASK, MISER_OBJECT_LOWTAG);
        load_length(b, MISER_OBJECT_LOWTAG, tag);
        vector_address(b);
        sljit_emit_fop1(c, move, SLJIT_MEM2(A, B), single ? 2 : 3, SLJIT_FR0, 0);
        next += b->points[end].length;
    } else if (!single) {
        double_result(b, 1);
    }
    patch(b, sljit_emit_jump(c, SLJIT_JUMP), next, 1);
    sljit_set_label(other, sljit_emit_label(c));
}

static void float_vector_paths(struct builder *b)
{
    unsigned next = b->pc + b->points[b->pc].length, end = next;
    int write = 0;

    while (end < b->bytes && (b->start[end] == MISER_OP_ADD || b->start[end] == MISER_OP_SUB ||
                              b->start[end] == MISER_OP_MUL) && b->start[end + 1] < b->frame) {
        end += b->points[end].length;
    }
    if (end >= b->bytes) {
        return;
    }
    if (b->start[end] == MISER_OP_SET_AREF1 && b->start[end + 1] < b->frame &&
        b->start[end + 2] < b->frame && end + b->points[end].length < b->bytes) {
        write = discards_acc(b->start[end + b->points[end].length]);
    }
    if (end != next || write) {
        float_vector_path(b, next, end, write, 0);
        float_vector_path(b, next, end, write, 1);
    }
}

/* Inline the sampled integer width, or a simple-vector load. SVREF
 * must not accept a specialized vector even if its index is in range. */
static void vector_read(struct builder *b, unsigned reg, int simple_only)
{
    static const int loads[] = {SLJIT_MOV_U8, SLJIT_MOV_S8, SLJIT_MOV_U16, SLJIT_MOV_S16,
                                SLJIT_MOV_U32, SLJIT_MOV_S32};
    struct sljit_compiler *c = b->c;
    struct sljit_jump *other;
    unsigned tag = MISER_WIDETAG_SIMPLE_VECTOR;

    if (!simple_only && b->sample && reg < b->sampled && is_headered(b->sample[reg])) {
        unsigned w = widetag_of(b->sample[reg]);

        if (w >= MISER_WIDETAG_U8_VECTOR && w <= MISER_WIDETAG_S32_VECTOR) {
            tag = w;
        }
    }
    check_fixnum(b, B);
    check_tag(b, A, MISER_LOWTAG_MASK, MISER_OBJECT_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(A), -MISER_OBJECT_LOWTAG);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_WIDETAG_MASK);
    other = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, tag);
    sljit_emit_op2(c, SLJIT_LSHR, HEADER, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
    vector_address(b);
    if (tag == MISER_WIDETAG_SIMPLE_VECTOR) {
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM2(A, B), 3);
    } else {
        unsigned kind = tag - MISER_WIDETAG_U8_VECTOR;

        sljit_emit_op1(c, loads[kind], ACC, 0, SLJIT_MEM2(A, B), kind / 2);
        sljit_emit_op2(c, SLJIT_SHL, ACC, 0, ACC, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
    }
    if (simple_only) {
        guard(b, other);
    } else {
        struct sljit_jump *done = sljit_emit_jump(c, SLJIT_JUMP);

        sljit_set_label(other, sljit_emit_label(c));
        float_vector_paths(b);
        sljit_emit_op1(c, SLJIT_MOV_P, TMP, 0, TH, 0);
        CALL(c, SLJIT_ARGS3(32, W, W, P), jit_vector_ref);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));
        sljit_set_label(done, sljit_emit_label(c));
    }
}

static void multiple_values(struct builder *b, unsigned op, unsigned first, unsigned count)
{
    struct sljit_compiler *c = b->c;
    unsigned i;

    if (count > 1) {
        sljit_emit_op1(c, SLJIT_MOV_P, A, 0, FIELD(mv_buf));
    }
    if (op == MISER_OP_VALUES) {
        if (count) {
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLOT(first));
        } else {
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, NIL_REG, 0);
        }
        for (i = 1; i < count; i++) {
            sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), (i - 1) * WORD_BYTES, SLOT(first + i));
        }
        sljit_emit_op1(c, SLJIT_MOV32, FIELD(mv_count), SLJIT_IMM, count);
    } else if (count) {
        guard(b, sljit_emit_cmp(c, SLJIT_LESS | SLJIT_32, FIELD(mv_count), SLJIT_IMM, count));
        sljit_emit_op1(c, SLJIT_MOV, SLOT(first), ACC, 0);
        for (i = 1; i < count; i++) {
            sljit_emit_op1(c, SLJIT_MOV, SLOT(first + i), SLJIT_MEM1(A), (i - 1) * WORD_BYTES);
        }
    }
}

/* Emit a non-branch, or return 0 to resume interpretation here. */
static int instruction(struct builder *b, unsigned op, const unsigned char *p, const value *k)
{
    struct sljit_compiler *c = b->c;
    int from, to;

    if (op >= MISER_OP_STA_0 && op <= MISER_OP_STA_15) {
        sljit_emit_op1(c, SLJIT_MOV, SLOT(op - MISER_OP_STA_0), ACC, 0);
        return 1;
    }
    switch (op) {
    case MISER_OP_NOP:
        break;
    case MISER_OP_LDA:
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLOT(p[0]));
        break;
    case MISER_OP_STA:
        sljit_emit_op1(c, SLJIT_MOV, SLOT(p[0]), ACC, 0);
        break;
    case MISER_OP_MOVE:
    case MISER_OP_MOVE4:
        from = op == MISER_OP_MOVE ? p[0] : p[0] & 15;
        to = op == MISER_OP_MOVE ? p[1] : p[0] >> 4;
        sljit_emit_op1(c, SLJIT_MOV, SLOT(to), SLOT(from));
        break;
    case MISER_OP_STLD:
    case MISER_OP_STLD4:
        to = op == MISER_OP_STLD ? p[0] : p[0] & 15;
        from = op == MISER_OP_STLD ? p[1] : p[0] >> 4;
        sljit_emit_op1(c, SLJIT_MOV, SLOT(to), ACC, 0);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLOT(from));
        break;
    case MISER_OP_LDA_CONST:
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)&k[p[0]]);
        break;
    case MISER_OP_LDA_SPECIAL:
    case MISER_OP_STA_SPECIAL:
    case MISER_OP_BIND:
    case MISER_OP_BIND_X:
    case MISER_OP_UNBIND:
    case MISER_OP_LDA_FUNCTION:
    case MISER_OP_CELL_REF:
    case MISER_OP_ALLOCATE:
    case MISER_OP_ALLOCATE_VECTOR:
    case MISER_OP_OBJECT_REF:
    case MISER_OP_OBJECT_SET:
    case MISER_OP_OBJECT_REF_X:
    case MISER_OP_HEADER_INFO:
    case MISER_OP_STRUCT_TYPEP:
    case MISER_OP_STRUCT_REF:
    case MISER_OP_STRUCT_SET:
    case MISER_OP_CONS:
    case MISER_OP_SET_CAR:
    case MISER_OP_SET_CDR:
    case MISER_OP_ASH:
    case MISER_OP_QUOTIENT:
    case MISER_OP_REMAINDER:
    case MISER_OP_BYTE_REF:
    case MISER_OP_BYTE_SET:
    case MISER_OP_BYTE_LENGTH:
    case MISER_OP_SCHAR:
    case MISER_OP_VECTOR_LENGTH:
        sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
        sljit_emit_op1(c, SLJIT_MOV_P, B, 0, SLJIT_IMM, (sljit_sw)(uintptr_t)(p - 1));
        sljit_emit_op1(c, SLJIT_MOV, TMP, 0, ACC, 0);
        CALL(c, SLJIT_ARGS3(32, P, P, W), jit_step);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));
        break;
    case MISER_OP_LDA_GLOBAL:
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)&k[p[0]]);
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM1(A),
                       MISER_SYMBOL_VALUE * WORD_BYTES - MISER_OBJECT_LOWTAG);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, MISER_UNBOUND_MARKER));
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
        break;
    case MISER_OP_LDA_CLOSED:
        /* The code belongs to the template, not to any one closure. */
        sljit_emit_op1(c, SLJIT_MOV, A, 0, FIELD(fn));
        load_length(b, MISER_FUNCTION_LOWTAG, MISER_WIDETAG_CLOSURE);
        guard(b, sljit_emit_cmp(c, SLJIT_LESS_EQUAL, HEADER, 0, SLJIT_IMM, p[0]));
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM1(A),
                       (MISER_CLOSURE_FIXED_WORDS + p[0]) * WORD_BYTES - MISER_FUNCTION_LOWTAG);
        break;
    case MISER_OP_LDA_FIXNUM:
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIX8(p[0]));
        break;
    case MISER_OP_CHAR_CODE:
        check_tag(b, ACC, MISER_IMMEDIATE_SUBTAG_MASK, MISER_CHARACTER_SUBTAG);
        sljit_emit_op2(c, SLJIT_LSHR, ACC, 0, ACC, 0, SLJIT_IMM,
                       MISER_IMMEDIATE_PAYLOAD_SHIFT - MISER_FIXNUM_TAG_BITS);
        break;
    case MISER_OP_CODE_CHAR:
        check_fixnum(b, ACC);
        guard(b, sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, ACC, 0, SLJIT_IMM,
                               make_fixnum(MISER_CHAR_CODE_LIMIT)));
        sljit_emit_op2(c, SLJIT_SHL, ACC, 0, ACC, 0, SLJIT_IMM,
                       MISER_IMMEDIATE_PAYLOAD_SHIFT - MISER_FIXNUM_TAG_BITS);
        sljit_emit_op2(c, SLJIT_OR, ACC, 0, ACC, 0, SLJIT_IMM, MISER_CHARACTER_SUBTAG);
        break;
    case MISER_OP_LDA_NIL:
    case MISER_OP_LDA_T:
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, op == MISER_OP_LDA_NIL ? NIL_REG : T_REG, 0);
        break;
    case MISER_OP_CHECK_CLASS:
        if (p[0] == MISER_CLASS_FIXNUM) {
            check_fixnum(b, ACC);
        } else {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, ACC, 0);
            sljit_emit_op1(c, SLJIT_MOV32, B, 0, SLJIT_IMM, p[0]);
            CALL(c, SLJIT_ARGS2(W, W, 32), jit_typep);
            guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, NIL_REG, 0));
        }
        break;
    case MISER_OP_TYPE_CODE:
        sljit_emit_op1(c, SLJIT_MOV, A, 0, ACC, 0);
        CALL(c, SLJIT_ARGS1(W, W), jit_type_code);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
        break;
    case MISER_OP_NOT:
        sljit_emit_op2u(c, SLJIT_SUB | SLJIT_SET_Z, ACC, 0, NIL_REG, 0);
        sljit_emit_select(c, SLJIT_EQUAL, ACC, T_REG, 0, NIL_REG);
        break;
    case MISER_OP_EQL:
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        sljit_emit_op1(c, SLJIT_MOV, B, 0, ACC, 0);
        CALL(c, SLJIT_ARGS2(W, W, W), jit_eql);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
        break;
    case MISER_OP_LD_TYPE:
    case MISER_OP_TYPEP_CLASS:
        if (op == MISER_OP_LD_TYPE) {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(*p++));
        } else {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, ACC, 0);
        }
        if (*p != MISER_CLASS_CONS && *p != MISER_CLASS_FIXNUM) {
            sljit_emit_op1(c, SLJIT_MOV32, B, 0, SLJIT_IMM, *p);
            CALL(c, SLJIT_ARGS2(W, W, 32), jit_typep);
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
            break;
        }
        sljit_emit_op2(c, SLJIT_AND, A, 0, A, 0, SLJIT_IMM,
                       *p == MISER_CLASS_CONS ? MISER_LOWTAG_MASK : MISER_FIXNUM_TAG_MASK);
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLJIT_IMM,
                       *p == MISER_CLASS_CONS ? MISER_CONS_LOWTAG : MISER_FIXNUM_TAG);
        compare(c, SLJIT_EQUAL);
        break;
    case MISER_OP_LD_CAR:
    case MISER_OP_LD_CDR:
    case MISER_OP_CAR:
    case MISER_OP_CDR:
        if (op == MISER_OP_LD_CAR || op == MISER_OP_LD_CDR) {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        } else {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, ACC, 0);
        }
        check_tag(b, A, MISER_LOWTAG_MASK, MISER_CONS_LOWTAG);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM1(A),
                       (op == MISER_OP_CDR || op == MISER_OP_LD_CDR ? WORD_BYTES : 0)
                       - MISER_CONS_LOWTAG);
        break;
    case MISER_OP_NEGATE:
    case MISER_OP_SUB_FROM_ZERO:
        /* Only equivalent for fixnums: the signs of floating zeros differ. */
        check_fixnum(b, ACC);
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_IMM, 0);
        checked_arithmetic(b, SLJIT_SUB, ACC, 0);
        break;
    case MISER_OP_LD_ADDI:
    case MISER_OP_ADD_FIXNUM:
        if (op == MISER_OP_LD_ADDI) {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(*p++));
        } else {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, ACC, 0);
        }
        check_fixnum(b, A);
        checked_arithmetic(b, SLJIT_ADD, FIX8(p[0]));
        break;
    case MISER_OP_LD_ADD:
    case MISER_OP_LD_LESS:
    case MISER_OP_LD_LESS_EQ:
    case MISER_OP_LD_AREF1:
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(*p++));
        goto pair;
    case MISER_OP_EQ:
    case MISER_OP_ADD:
    case MISER_OP_SUB:
    case MISER_OP_MUL:
    case MISER_OP_LOGAND:
    case MISER_OP_LOGIOR:
    case MISER_OP_LOGXOR:
    case MISER_OP_LESS:
    case MISER_OP_LESS_EQ:
    case MISER_OP_GREATER:
    case MISER_OP_GREATER_EQ:
    case MISER_OP_NUM_EQ:
    case MISER_OP_AREF1:
    case MISER_OP_SVREF:
        sljit_emit_op1(c, SLJIT_MOV, B, 0, ACC, 0);
    pair:
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        if (op == MISER_OP_EQ) {
            compare(c, SLJIT_EQUAL);
        } else if (op == MISER_OP_AREF1 || op == MISER_OP_LD_AREF1 || op == MISER_OP_SVREF) {
            vector_read(b, p[0], op == MISER_OP_SVREF);
        } else {
            binary(b, op);
        }
        break;
    case MISER_OP_SET_SVREF:
    case MISER_OP_SET_AREF1:
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(p[1]));
        sljit_emit_op1(c, SLJIT_MOV, TMP, 0, ACC, 0);
        if (op == MISER_OP_SET_SVREF) {
            sljit_emit_op1(c, SLJIT_MOV32, HEADER, 0, SLJIT_IMM, 1);
            CALL(c, SLJIT_ARGS4(32, W, W, W, 32), store_element);
        } else {
            sljit_emit_op1(c, SLJIT_MOV_P, HEADER, 0, TH, 0);
            CALL(c, SLJIT_ARGS4(32, W, W, W, P), jit_vector_set);
        }
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));
        break;
    case MISER_OP_VALUES:
    case MISER_OP_MV_BIND:
        if (p[1] > 4) {
            return 0;
        }
        multiple_values(b, op, p[0], p[1]);
        break;
    case MISER_OP_CALL_PRIM: {
        unsigned prim = p[0] | (unsigned)p[1] << 8;

        if (!supported_primitive(prim) || prim_arg_counts[prim] != p[3]) {
            return 0;
        }
        sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
        sljit_emit_op1(c, SLJIT_MOV32, B, 0, SLJIT_IMM, prim);
        sljit_emit_op2(c, SLJIT_ADD, TMP, 0, FP, 0, SLJIT_IMM, p[2] * WORD_BYTES);
        CALL(c, SLJIT_ARGS3(32, P, 32, P), native_primitive);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));
        break;
    }
    default:
        return 0;
    }
    return 1;
}

/* Only the displacement widens; the register and condition stay the same. */
static unsigned narrow_branch(unsigned op)
{
    switch (op) {
    case MISER_OP_JUMP_W:             return MISER_OP_JUMP;
    case MISER_OP_JUMP_IF_NIL_W:      return MISER_OP_JUMP_IF_NIL;
    case MISER_OP_JUMP_IF_NOT_NIL_W:  return MISER_OP_JUMP_IF_NOT_NIL;
    case MISER_OP_JUMP_IF_EQ_W:       return MISER_OP_JUMP_IF_EQ;
    case MISER_OP_JUMP_IF_NOT_EQ_W:   return MISER_OP_JUMP_IF_NOT_EQ;
    case MISER_OP_JUMP_IF_UNBOUND_W:  return MISER_OP_JUMP_IF_UNBOUND;
    case MISER_OP_STORE_JUMP_W:       return MISER_OP_STORE_JUMP;
    default:                          return op;
    }
}

static struct sljit_jump *branch(struct sljit_compiler *c, unsigned op, const unsigned char *p)
{
    switch (op) {
    case MISER_OP_STORE_JUMP:
        sljit_emit_op1(c, SLJIT_MOV, SLOT(p[0]), ACC, 0);
        /* fall through */
    case MISER_OP_JUMP:
        return sljit_emit_jump(c, SLJIT_JUMP);
    case MISER_OP_JUMP_IF_NIL:
    case MISER_OP_JUMP_IF_NOT_NIL:
        return sljit_emit_cmp(c, op == MISER_OP_JUMP_IF_NIL ? SLJIT_EQUAL : SLJIT_NOT_EQUAL,
                              ACC, 0, NIL_REG, 0);
    case MISER_OP_JUMP_IF_UNBOUND:
        return sljit_emit_cmp(c, SLJIT_EQUAL, SLOT(p[0]), SLJIT_IMM, MISER_UNBOUND_MARKER);
    default:
        return sljit_emit_cmp(c, op == MISER_OP_JUMP_IF_EQ ? SLJIT_EQUAL : SLJIT_NOT_EQUAL,
                              ACC, 0, SLOT(p[0]));
    }
}

static void resume_at(struct builder *b, unsigned offset)
{
    struct sljit_compiler *c = b->c;

    sljit_emit_op1(c, SLJIT_MOV, FIELD(acc), ACC, 0);
    sljit_emit_return(c, SLJIT_MOV_P, SLJIT_IMM, (sljit_sw)(uintptr_t)(b->start + offset));
}

/* Unresolved branches double as the worklist. A block can be reached
 * solely by a backward edge, for example the step of a DO loop. */
static int next_block(struct builder *b)
{
    while (b->branches) {
        struct patch *p = b->branches;
        struct sljit_label *label = b->points[p->target].label;

        if (!label) {
            b->pc = p->target;
            return 1;
        }
        sljit_set_label(p->jump, label);
        b->branches = p->next;
    }
    return 0;
}

/* The interpreter can hand control back after these instructions. Don't
 * cross a control transfer or bounce back just to execute a return. */
static int can_resume(const unsigned char *start, unsigned pc, unsigned bytes)
{
    unsigned op = start[pc], next = pc + instructions[op].length;

    if (next >= bytes || start[next] == MISER_OP_RETURN || start[next] == MISER_OP_LD_RETURN ||
        start[next] == MISER_OP_RETURN_MV) {
        return 0;
    }
    return op == MISER_OP_CALL || op == MISER_OP_CALL_GLOBAL || op == MISER_OP_CALL_PRIM ||
           op == MISER_OP_MAKE_CELL || op == MISER_OP_MAKE_CLOSURE || op == MISER_OP_CONS ||
           op == MISER_OP_ALLOCATE || op == MISER_OP_ALLOCATE_VECTOR ||
           op == MISER_OP_BIND || op == MISER_OP_BIND_X;
}

static void link_exits(struct builder *b, unsigned bytes)
{
    struct patch *p;
    struct sljit_label *exit = NULL;
    unsigned last = 0;

    for (p = b->exits; p; p = p->next) {
        /* All guards for one instruction share its exit. */
        if (!exit || last != p->target) {
            exit = sljit_emit_label(b->c);
            last = p->target;
            if (last < bytes && can_resume(b->start, last, bytes)) {
                unsigned next = last + b->points[last].length;

                sljit_set_label(sljit_emit_op_addr(b->c, SLJIT_MOV_ADDR, FIELD(jit_next)),
                                b->points[next].label);
            }
            resume_at(b, last);
        }
        sljit_set_label(p->jump, exit);
    }
}

/* An outer loop must have a native path back to its header. A function
 * starts after argument setup and must have a return or tail call. */
static struct sljit_label *emit_code(struct sljit_compiler *c, value *tp,
                                     const unsigned char *start, unsigned bytes, int loop,
                                     const value *sample, struct point *points)
{
    struct builder b = {0};
    const value *k = template_constants(tp);
    const unsigned char *entry = template_code(tp);
    size_t length = (size_t)fixnum_value(tp[MISER_TEMPLATE_BYTECODE_LENGTH]);
    size_t offset = (size_t)(start - entry);
    unsigned next;
    int complete = 0;
    struct sljit_label *body;
    struct sljit_jump *fast_return = NULL;

    if (offset > length || bytes > length - offset) {
        return 0;
    }
    for (next = 0; next < bytes; next += points[next].length) {
        unsigned op = start[next];

        if (op >= MISER_OP_COUNT || instructions[op].length > bytes - next) {
            return 0;
        }
        points[next].length = instructions[op].length;
    }
    b.c = c;
    b.start = start;
    b.bytes = bytes;
    b.frame = template_frame_size(tp);
    b.sample = sample;
    b.sampled = !loop && entry[0] == MISER_OP_ENTRY_EXACT ? entry[1] : b.frame;
    if (!loop && entry[0] == MISER_OP_ENTRY_EXACT) {
        b.self = tag_pointer(tp, MISER_FUNCTION_LOWTAG);
    }
    b.points = points;
    sljit_emit_enter(c, 0, SLJIT_ARGS2(P, P, W_R), 4 | SLJIT_ENTER_FLOAT(2), 5, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, FP, 0, FIELD(fp));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));
    sljit_emit_op1(c, SLJIT_MOV, NIL_REG, 0, SLJIT_IMM, to_signed(vm.nil));
    sljit_emit_op1(c, SLJIT_MOV, T_REG, 0, SLJIT_IMM, to_signed(vm.t));
    /* The second argument selects the body or a continuation. */
    sljit_emit_ijump(c, SLJIT_JUMP, B, 0);
    body = sljit_emit_label(c);
    if (!loop && entry[0] == MISER_OP_ENTRY_EXACT && entry[1] == 5 && complex_ops(tp)) {
        struct sljit_jump *ordinary;

        sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
        CALL(c, SLJIT_ARGS1(W, P), complex_double);
        ordinary = sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
        fast_return = sljit_emit_jump(c, SLJIT_JUMP);
        sljit_set_label(ordinary, sljit_emit_label(c));
    }
    for (;;) {
        unsigned op = start[b.pc];
        const unsigned char *p = start + b.pc + 1;
        int fallthrough = 1;

        next = b.pc + points[b.pc].length;
        if (!operands_fit(op, p, b.frame, header_info(tp[0]))) {
            return 0;
        }
        points[b.pc].label = sljit_emit_label(c);
        if (!points[b.pc].label) {
            return 0;
        }
        op = narrow_branch(op);
        if ((op >= MISER_OP_JUMP && op <= MISER_OP_JUMP_IF_UNBOUND) || op == MISER_OP_STORE_JUMP) {
            int32_t delta;
            int64_t target;

            if (op != start[b.pc]) {
                memcpy(&delta, start + next - sizeof delta, sizeof delta);
            } else {
                delta = (int8_t)start[next - 1];
            }
            target = (int64_t)next + delta;
            if (target < 0 || (size_t)target >= length - offset ||
                (target < bytes && !points[target].length)) {
                return 0;
            }
            if (delta < 0) {
                /* Re-execute the jump, including any store, in the
                 * interpreter to poll at exactly the usual PC. */
                guard(&b, sljit_emit_cmp(c, SLJIT_NOT_EQUAL | SLJIT_32, FIELD(pending), SLJIT_IMM, 0));
                complete |= loop && target == 0;
            }
            patch(&b, branch(c, op, p), (unsigned)target, target < bytes);
            fallthrough = op != MISER_OP_JUMP && op != MISER_OP_STORE_JUMP;
        } else if (op >= MISER_OP_CALL && op <= MISER_OP_TAIL_CALL_GLOBAL) {
            int tail = op == MISER_OP_TAIL_CALL || op == MISER_OP_TAIL_CALL_GLOBAL;

            emit_lisp_call(&b, p, k, tail);
            complete |= !loop && tail;
            fallthrough = !tail;
        } else if (!loop && (op == MISER_OP_RETURN || op == MISER_OP_LD_RETURN ||
                             op == MISER_OP_RETURN_MV)) {
            /* Reuse a real single-value return, including its bytecode
             * PC when we must return to an interpreted caller. */
            if (op == MISER_OP_RETURN && fast_return) {
                sljit_set_label(fast_return, points[b.pc].label);
                fast_return = NULL;
            }
            emit_return(&b, op, p);
            complete = 1;
            fallthrough = 0;
        } else if (!instruction(&b, op, p, k)) {
            if (can_resume(start, b.pc, bytes)) {
                guard(&b, sljit_emit_jump(c, SLJIT_JUMP));
            } else {
                resume_at(&b, b.pc);
                fallthrough = 0;
            }
        }
        if (fallthrough) {
            if (next == bytes) {
                if (bytes == length - offset) {
                    return 0;
                }
                resume_at(&b, bytes);
            } else if (points[next].label) {
                sljit_set_label(sljit_emit_jump(c, SLJIT_JUMP), points[next].label);
            } else {
                b.pc = next;
                continue;
            }
        }
        if (!next_block(&b)) {
            break;
        }
    }
    if (fast_return || !complete) {
        return 0;
    }
    link_exits(&b, bytes);
    return body;
}

static int compile(value *tp, const unsigned char *pc, size_t bytes, const value *sample,
                   struct native_code *block)
{
    struct sljit_compiler *c;
    struct sljit_label *body;
    void *code = NULL;
    struct point *points;
    size_t length = (size_t)fixnum_value(tp[MISER_TEMPLATE_BYTECODE_LENGTH]);
    int loop = bytes != 0;
    unsigned span;

    if ((loop && bytes > LOOP_BYTES) || (!loop && (length <= 2 || length - 2 > FUNCTION_BYTES))) {
        return 0;
    }
    span = (unsigned)(loop ? bytes : length - 2);
    points = calloc(span, sizeof *points);
    c = points ? sljit_create_compiler(NULL) : NULL;
    if (!c) {
        free(points);
        fputs("miser: cannot allocate a JIT compiler; interpreting bytecode\n", stderr);
        return 0;
    }
    /* SLJIT remembers an emission error through code generation. */
    body = emit_code(c, tp, loop ? pc : pc + 2, span, loop, sample, points);
    free(points);
    if (body && (code = sljit_generate_code(c, 0, NULL))) {
        block->template = tag_pointer(tp, MISER_FUNCTION_LOWTAG);
        block->pc = pc;
        block->loop_bytes = bytes;
        block->code_bytes = sljit_get_generated_code_size(c);
        block->code = code;
        block->body = sljit_get_label_addr(body);
    } else if (sljit_get_compiler_error(c)) {
        fprintf(stderr, "miser: SLJIT error %d; interpreting bytecode\n", sljit_get_compiler_error(c));
    }
    sljit_free_compiler(c);
    return code != NULL;
}

/* Invalidate every cached entry point before moving or freeing code. */
static void invalidate_sites(void)
{
    struct thread *t;

    for (t = vm.threads; t; t = t->next) {
        memset(t->sites, 0, sizeof t->sites);
        t->jit_resume = (struct jit_continuation){0};
        t->jit_depth = 0;
    }
}

/* A loop that doesn't allocate may never see a collection. Only an
 * interpreter poll can stop the world, never a call from native code.
 * Retire the oldest quarter together to amortize the stop. */
static void make_room(struct thread *th)
{
    size_t i, drop = JIT_BLOCKS - JIT_HIGH_WATER;

    stop_world(th);
    invalidate_sites();
    for (i = 0; i < drop; i++) {
        sljit_free_code(vm.jit[i].code, NULL);
    }
    vm.njit -= drop;
    vm.jit_evictions += drop;
    memmove(vm.jit, vm.jit + drop, vm.njit * sizeof *vm.jit);
    start_world();
}

/* The world lock serializes installation, not execution. Only a stopped
 * world can discard code, and threads cannot stop while in native code. */
static struct native_code *find_or_compile(struct thread *at_poll, struct jit_site *site, value *tp,
                                           const unsigned char *pc, size_t bytes, const value *sample)
{
    struct native_code *block = NULL;
    unsigned countdown = 0;
    size_t i;

    world_lock();
    for (i = 0; i < vm.njit; i++) {
        if (vm.jit[i].pc == pc) {
            block = &vm.jit[i];
            break;
        }
    }
    if (!block) {
        struct native_code fresh = {0};

        /* Near capacity, count calls instead of compiling every callee.
         * Don't evict anything for a body the emitter cannot handle. */
        if ((!at_poll && vm.njit >= JIT_HIGH_WATER && site->pc != pc) ||
            (vm.njit == JIT_BLOCKS && (!at_poll || vm.stopping))) {
            countdown = JIT_THRESHOLD;
        } else if (compile(tp, pc, bytes, sample, &fresh)) {
            if (vm.njit == JIT_BLOCKS) {
                make_room(at_poll);
            }
            block = &vm.jit[vm.njit++];
            *block = fresh;
            vm.jit_compilations++;
        }
    }
    if (block) {
        block->last_use = vm.heap.collections;
    }
    world_unlock();
    *site = (struct jit_site){pc, block, countdown};
    return block;
}

/* A guard miss usually repeats; a poll or an allocation refill does not.
 * Normal exits include a return from the outermost compiled function
 * and a branch past the end of the loop. */
static int retry_later(struct thread *th, const unsigned char *key, size_t bytes)
{
    unsigned op = *th->pc;

    if (atomic_load_explicit(&th->pending, memory_order_relaxed) ||
        (op == MISER_OP_CONS && th->conses.limit - th->conses.ptr < 2 * WORD_BYTES) ||
        (op == MISER_OP_CALL_PRIM && !room_to_box(th))) {
        return 0;
    }
    return op != MISER_OP_RETURN && op != MISER_OP_LD_RETURN && op != MISER_OP_RETURN_MV &&
           (!bytes || (uintptr_t)th->pc - (uintptr_t)key < bytes);
}

/* All fragments have the same entry prologue. On falling back inside a
 * callee, we can still pick up its caller when the interpreter returns.
 * The actual call chain and all its return PCs remain ordinary Lisp data. */
static int execute(struct thread *th, void *code, uintptr_t address)
{
    native_fn run;
    struct jit_continuation next;

    memcpy(&run, &code, sizeof run);
    th->jit_entries++;
    th->pc = run(th, address);
    if (th->jit_next) {
        next.pc = th->pc + instructions[*th->pc].length;
        next.fp = th->fp;
        next.address = th->jit_next;
        th->jit_next = 0;
    } else if (th->jit_depth) {
        value *fp = th->fp;
        value *caller = template_of(fp[MISER_FRAME_CALLER_FUNCTION]);

        next.pc = template_code(caller) + fixnum_value(fp[MISER_FRAME_RETURN_PC]);
        next.fp = th->regs.base + fixnum_value(fp[MISER_FRAME_CALLER_FP]);
        next.address = th->jit_returns[--th->jit_depth].address;
    } else {
        return 0;
    }
    next.code = code;
    th->jit_resume = next;
    return 1;
}

void jit_resume(struct thread *th)
{
    th->jit_resume.pc = NULL;
    if (jit_enabled(th) && !th->nread_deadlines &&
        !atomic_load_explicit(&th->pending, memory_order_relaxed)) {
        execute(th, th->jit_resume.code, th->jit_resume.address);
    }
}

void jit_run(struct thread *th, value *tp, size_t bytes)
{
    const unsigned char *key = bytes ? th->pc : template_code(tp);
    struct jit_site *site = jit_site(th, key, 0);
    struct native_code *block = site->pc == key ? site->compiled : NULL;

    if (!block) {
        block = find_or_compile(th, site, tp, key, bytes, th->fp);
        if (!block) {
            return;
        }
    }
    /* A fresh entry can overwrite the pending return stack. Its
     * innermost continuation still has a self-contained address. */
    th->jit_depth = 0;
    if (!execute(th, block->code, block->body) && retry_later(th, key, block->loop_bytes) &&
        site->pc == key) {
        site->countdown = JIT_THRESHOLD;
    }
}

void jit_sweep(int all)
{
    size_t i, kept = 0;
    int crowded = vm.njit >= JIT_HIGH_WATER;

    invalidate_sites();
    /* Per-thread hits need no shared write. The first lookup after
     * each collection records use under the world lock. */
    for (i = 0; i < vm.njit; i++) {
        if (all || !gc_is_live(vm.jit[i].template)) {
            sljit_free_code(vm.jit[i].code, NULL);
        } else if (crowded && vm.jit[i].last_use != vm.heap.collections) {
            sljit_free_code(vm.jit[i].code, NULL);
            vm.jit_evictions++;
        } else {
            vm.jit[kept++] = vm.jit[i];
        }
    }
    vm.njit = kept;
    /* On Apple silicon even an empty allocator toggles JIT write
     * protection, which can trap on startup without the entitlement. */
    if (all && vm.jit_compilations) {
        sljit_free_unused_memory_exec();
    }
}

/* Take a snapshot under the installation lock. Only copy immediates and
 * booleans out: allocating the result can collect and move cache entries. */
static int cache_info(struct thread *th, value function, int details, value *result)
{
    value fields[5], *tp = NULL;
    size_t i, blocks = 0, bytes = 0;
    int body = 0;

    if (function != vm.nil) {
        value callee = jit_callee(function);

        if (!callee) {
            *result = vm.nil;
            return PRIM_OK;
        }
        tp = template_of(callee);
    }
    world_lock();
    for (i = 0; i < vm.njit; i++) {
        const struct native_code *block = &vm.jit[i];

        if (!tp || obj(block->template) == tp) {
            blocks++;
            bytes += block->code_bytes;
            body |= !block->loop_bytes;
        }
    }
    if (!details) {
        world_unlock();
        *result = blocks ? vm.t : vm.nil;
        return PRIM_OK;
    }
    fields[1] = make_fixnum((int64_t)bytes);
    if (tp) {
        const unsigned char *pc = template_code(tp);
        const struct jit_site *site = jit_site(th, pc, 0);
        int64_t length = fixnum_value(tp[MISER_TEMPLATE_BYTECODE_LENGTH]);

        fields[0] = body ? vm.t : vm.nil;
        fields[2] = make_fixnum((int64_t)blocks - body);
        fields[3] = tp[MISER_TEMPLATE_BYTECODE_LENGTH];
        fields[4] = vm.nil;
        if (length > 0 && *pc == MISER_OP_DEBUG_ENTRY) {
            fields[4] = make_fixnum(1);
        } else if (length > FUNCTION_BYTES + 2) {
            fields[4] = make_fixnum(2);
        } else if (!body && site->pc == pc && !site->countdown && !site->compiled) {
            fields[4] = make_fixnum(3);
        }
    } else {
        fields[0] = make_fixnum((int64_t)blocks);
        fields[2] = make_fixnum((int64_t)vm.jit_compilations);
        fields[3] = make_fixnum((int64_t)vm.jit_evictions);
        fields[4] = make_fixnum((int64_t)th->jit_entries);
    }
    world_unlock();
    *result = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 5);
    if (!*result) {
        return prim_heap_error(th, 6 * WORD_BYTES);
    }
    memcpy(obj(*result) + 1, fields, sizeof fields);
    return PRIM_OK;
}

/* These primitives always run in the interpreter. Stopping the world
 * on a policy change gets every native thread back to a bytecode PC
 * without adding a second poll inside generated loops. */
int jit_prim(struct thread *th, unsigned prim, const value *args, value *result)
{
    *result = vm.nil;
    switch (prim) {
    case MISER_PRIM_JIT_AVAILABLE_P:
        *result = vm.t;
        break;
    case MISER_PRIM_JIT_ENABLED_P:
        *result = jit_enabled(th) ? vm.t : vm.nil;
        break;
    case MISER_PRIM_SET_JIT_INHIBITED:
        *result = th->jit_inhibited ? vm.t : vm.nil;
        th->jit_inhibited = args[0] != vm.nil;
        break;
    case MISER_PRIM_SET_JIT_ENABLED:
        if (vm.jit_enabled == (args[0] != vm.nil)) {
            break;
        }
        /* fall through */
    case MISER_PRIM_JIT_CLEAR_CACHE:
        world_lock();
        stop_world(th);
        if (prim == MISER_PRIM_JIT_CLEAR_CACHE) {
            jit_sweep(1);
        } else {
            vm.jit_enabled = args[0] != vm.nil;
        }
        start_world();
        world_unlock();
        break;
    case MISER_PRIM_JIT_COMPILED_P:
    case MISER_PRIM_JIT_DEBUG_INFO:
        return cache_info(th, args[0], prim == MISER_PRIM_JIT_DEBUG_INFO, result);
    }
    return PRIM_OK;
}

#endif /* MISER_JIT */
