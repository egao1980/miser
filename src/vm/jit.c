/* jit.c -- Compile hot loops and function bodies.
 *
 * Native code uses the interpreter's tagged frames. All fragments have
 * the same SLJIT register convention, so a Lisp call or return is a jump,
 * never C recursion. A failed guard returns the bytecode PC at which to
 * resume, with the instruction's inputs intact. No helper may collect or
 * stop the world while the native return addresses are in use.
 *
 * A block takes whole pages, so code size counts. A call just names its
 * struct call_site and jumps to code that all blocks share. The callee
 * clears its own locals.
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
_Static_assert(offsetof(struct thread, pending) % 8 == 0 &&
                   offsetof(struct thread, nread_deadlines) == offsetof(struct thread, pending) + 4,
               "one load tests both reasons not to call");
_Static_assert((JIT_DEPTH & (JIT_DEPTH - 1)) == 0 && sizeof(struct jit_return) == 32,
               "the offset of a return wraps with a mask");

#define LOOP_BYTES 4096
#define FUNCTION_BYTES 16384
#define JIT_RESERVE_BYTES ((size_t)16 * 1024)
#define JIT_RESERVE_BLOCKS 16
#define RETURN_MASK ((JIT_DEPTH - 1) * (unsigned)sizeof(struct jit_return))

static const struct {
    const char *name, *format;
    unsigned length;
} instructions[] = {
#define X(name, number, format, length) {#name, format, length},
    MISER_OPCODE_LIST(X)
#undef X
};

static unsigned u16(const unsigned char *p)
{
    return (unsigned)p[0] | (unsigned)p[1] << 8;
}

/* A wide instruction differs from its narrow form only in the size of
 * its operands: two bytes for each register or constant, or four for the
 * displacement of a branch. */
static unsigned narrow_form(unsigned op)
{
    switch (op) {
#define W(name) case MISER_OP_##name##_W: return MISER_OP_##name;
    W(LDA) W(STA) W(MOVE) W(LDA_CONST) W(LDA_CLOSED) W(LDA_GLOBAL) W(STA_GLOBAL)
    W(LDA_SPECIAL) W(STA_SPECIAL) W(LDA_FUNCTION) W(BIND)
    W(CALL) W(CALL_GLOBAL) W(TAIL_CALL) W(TAIL_CALL_GLOBAL) W(APPLY) W(TAIL_APPLY)
    W(MV_CALL) W(TAIL_MV_CALL) W(CALL_PRIM) W(MAKE_CLOSURE) W(VALUES) W(MV_BIND) W(PROTECT)
    W(STRUCT_REF) W(STRUCT_SET) W(STRUCT_TYPEP)
    W(JUMP) W(JUMP_IF_NIL) W(JUMP_IF_NOT_NIL) W(JUMP_IF_EQ) W(JUMP_IF_NOT_EQ)
    W(JUMP_IF_UNBOUND) W(STORE_JUMP)
#undef W
    default: return op;
    }
}

/* Return the narrow opcode of the instruction at pc, and set p to its
 * operands. Leave a wide displacement, always last, to branch_delta. */
static unsigned decode(const unsigned char *pc, unsigned p[3])
{
    const char *format = instructions[*pc].format;
    unsigned op = narrow_form(*pc++);

    for (; *format && *format != 'J'; format++) {
        int wide = strchr("RKNp", *format) != NULL;

        *p++ = wide ? u16(pc) : *pc;
        pc += 1 + wide;
    }
    return op;
}

static struct native_code *find_or_compile(struct thread *at_poll, struct jit_site *site, value *tp,
                                           const unsigned char *pc, size_t bytes, const value *sample);

/* CALLEE doubles as the clock's reference bit. */
static inline value block_callee(const struct native_code *block)
{
    return block->entry ? block->template : NON_DIRECT_CALLEE;
}

static inline int is_used(struct native_code *block)
{
    return atomic_load_explicit(&block->callee, memory_order_relaxed) != NO_CALLEE;
}

static inline struct native_code *mark_used(struct native_code *block)
{
    if (!is_used(block)) {
        atomic_store_explicit(&block->callee, block_callee(block), memory_order_relaxed);
    }
    return block;
}

/* The target of a call site that hasn't found one. */
static struct native_code no_code = {.callee = NO_CALLEE};

/* For a site that has not called a generic function, and for one that should
 * go on calling the discriminating function. */
static struct method_site no_methods, refused_methods;

#define NO_ARGUMENT UINT32_MAX
#define METHOD_REFILLS 8
#define METHOD_PROBES 4

static inline struct method_site *site_methods(struct call_site *site)
{
    return atomic_load_explicit(&site->methods, memory_order_acquire);
}

/* The byte offset in a thread's jit_callees. Functions made one after
 * another are often the same distance apart, so mix in some higher bits. */
#define CALLEE_MIX 8
#define CALLEE_SHIFT 1
#define CALLEE_MASK ((JIT_CALLEES - 1) * sizeof(struct native_code *))

static inline size_t callee_offset(value template)
{
    return (size_t)((template ^ template >> CALLEE_MIX) >> CALLEE_SHIFT) & CALLEE_MASK;
}

/* A cache hit should not set up the compiler's stack frame. */
static inline struct native_code *callee_code(struct thread *th, value *tp, const value *sample)
{
    const unsigned char *pc = template_code(tp);
    struct jit_site *site = jit_site(th, pc, 1);

    if (site->pc == pc) {
        if (site->compiled) {
            return mark_used(site->compiled);
        }
        if (!site->countdown) {
            return NULL;
        }
        if (site->countdown > 1) {
            site->countdown--;
            return NULL;
        }
    }
    return find_or_compile(NULL, site, tp, pc, 0, sample);
}

/* The trap of an instruction that calls its handler natively, or zero. */
static unsigned arithmetic_trap(unsigned op)
{
    return op == MISER_OP_ADD || op == MISER_OP_LD_ADD ? MISER_TRAP_GENERIC_ADD
           : op == MISER_OP_SUB ? MISER_TRAP_GENERIC_SUB
           : op == MISER_OP_MUL ? MISER_TRAP_GENERIC_MUL : 0;
}

/* Including a complex number with float parts. */
static int is_float(value v)
{
    unsigned code = type_code(v);

    return code == MISER_TYPE_CODE_FLONUM || code == MISER_TYPE_CODE_SINGLE_FLOAT ||
           code == MISER_WIDETAG_DOUBLE_FLOAT || code == MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT ||
           code == MISER_WIDETAG_COMPLEX_SINGLE_FLOAT;
}

#define APPLY_MAX_ARGS 64
#define MAX_OPTIONAL 12
#define MAX_KEYS 32

struct parameters {
    const value *defaults, *keywords;
    size_t positional, keys;
    int rest;
};

static int can_forward_rest_apply(value *tp, size_t fixed)
{
    const unsigned char *code = template_code(tp);
    value descriptor, rest;

    if (code[0] != MISER_OP_ENTRY || code[1] >= header_info(tp[0])) {
        return 0;
    }
    descriptor = template_constants(tp)[code[1]];
    if (!is_type(descriptor, MISER_WIDETAG_SIMPLE_VECTOR) ||
        header_length(obj(descriptor)[0]) < 5) {
        return 0;
    }
    rest = obj(descriptor)[3];
    return is_fixnum(rest) && obj(descriptor)[4] == vm.nil &&
           (uint64_t)fixnum_value(rest) <= fixed;
}

/* Check an ordinary call or APPLY before changing either frame. Leave
 * argument errors, long spread lists, and allocation refills to ENTRY. */
static int entry_parameters(struct thread *th, value *tp, unsigned index, const value *args,
                            size_t count, value *scratch, struct parameters *params)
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
        size_t extra = count - params->positional;

        if (params->rest && !alloc_room(th, &th->conses, extra * 2 * WORD_BYTES)) {
            return 0;
        }
        if (d[4] != vm.nil) {
            /* Scratch starts above both the live caller and the new frame,
             * even when APPLY spreads more arguments than the caller's slots. */
            if (!args || extra % 2 || scratch > th->regs.fast ||
                params->keys > (size_t)(th->regs.fast - scratch) ||
                collect_keywords(args + params->positional, extra, d + 6 + optional,
                                 params->keys, d[5] != vm.nil, scratch) < extra) {
                return 0;
            }
            params->keywords = scratch;
        } else if (!params->rest) {
            return 0;
        }
        count = params->positional;
    }
    params->defaults = d + 6 + (count - required);
    return 1;
}

static size_t supply_arguments(struct thread *th, value *dest, const value *args,
                               size_t count, value rest, struct parameters params)
{
    const value *defaults = params.defaults;
    size_t i;

    if (params.rest) {
        while (count > params.positional) {
            rest = make_cons(th, args[--count], rest);
        }
    } else if (count > params.positional) {
        count = params.positional;
    }
    if (args != dest && count) {
        memcpy(dest, args, count * sizeof *dest);
    }
    while (count < params.positional) {
        dest[count++] = *defaults++;
    }
    if (params.rest) {
        dest[count++] = rest;
    }
    for (i = 0; i < params.keys; i++) {
        dest[count++] = params.keywords ? params.keywords[i] : defaults[2 * i + 1];
    }
    return count;
}

/* Where th->sp belongs. Native code doesn't keep it up to date. */
static inline value *frame_end(struct thread *th, value *tp)
{
    return th->fp + template_frame_size(tp);
}

/* A tail call reuses the caller's header. Otherwise the return offset
 * is sufficient to unwind even if we discard or overwrite native addresses. */
static inline value *call_frame(struct thread *th, value caller, size_t first, size_t count,
                                const struct call_site *site)
{
    value *fp = th->fp, *dest = fp + first;

    if (!site->resume) {
        if (first) {
            memmove(fp, dest, count * sizeof *fp);
        }
        return fp;
    }
    th->jit_head = (th->jit_head + (unsigned)sizeof(struct jit_return)) & RETURN_MASK;
    *newest_return(th) = (struct jit_return){site->resume, dest, fp, 0};
    dest[MISER_FRAME_CALLER_FUNCTION] = caller;
    dest[MISER_FRAME_RETURN_PC] = site->return_pc;
    dest[MISER_FRAME_CALLER_FP] = make_fixnum(fp - th->regs.base);
    th->fp = dest;
    return dest;
}

/* Let the next calls go straight to the callee, from this site if it is
 * the first, and otherwise by way of the table. Another thread can then
 * read the site without a lock, so what it points to must come first. */
static inline void add_callee(struct thread *th, struct call_site *site, struct native_code *target)
{
    if (atomic_load_explicit(&site->target, memory_order_relaxed) == &no_code) {
        atomic_store_explicit(&site->target, target, memory_order_release);
    }
    th->jit_callees[callee_offset(target->template) / sizeof target] = target;
}

/* The discriminating function of a generic function that dispatches on at most
 * two classes closes over its cache cell. The CDR of that is then
 * (function code . #(unbound-marker built-in-wrappers)), with what %DISPATCH-CODE
 * in clos/dispatch.lisp returns for CODE. */
static const value *cache_cell(value function)
{
    const value *f = obj(function);
    size_t i, end = 1 + header_length(f[0]);

    for (i = MISER_CLOSURE_FIXED_WORDS; i < end; i++) {
        if (is_cons(f[i])) {
            value about = word_load_acquire(&obj(f[i])[1]);

            if (is_cons(about) && car(about) == function && is_cons(cdr(about)) &&
                is_fixnum(car(cdr(about))) &&
                is_type(cdr(cdr(about)), MISER_WIDETAG_SIMPLE_VECTOR)) {
                return obj(f[i]);
            }
        }
    }
    return NULL;
}

/* The site calls GENERIC. Let it find the methods by itself from now on. */
static void add_methods(struct call_site *site, value generic, size_t held, size_t first, size_t count)
{
    struct method_site *old = site_methods(site), *m = &refused_methods;
    value function = word_load_acquire(&obj(generic)[MISER_FUNCALLABLE_INSTANCE_FUNCTION]);
    const value *cell;
    uint32_t refills = old == &no_methods ? 0 : old->refills + (old->generic != generic);

    if (old == &refused_methods || (old->generic == generic && old->function == function)) {
        return;
    }
    if (refills <= METHOD_REFILLS && is_type(function, MISER_WIDETAG_CLOSURE) &&
        (cell = cache_cell(function))) {
        value about = cdr(cell[1]);
        uint64_t code = (uint64_t)fixnum_value(car(about));
        const value *shared = obj(cdr(about)) + 1;
        size_t required = code >> 6 & 7, i;

        if (count >= required && count - required <= code >> 12 && (m = calloc(1, sizeof *m))) {
            m->site = *site;
            atomic_init(&m->site.target, &no_code);
            atomic_init(&m->site.methods, m);
            m->site.count += 3;
            m->base = site;
            m->generic = generic;
            m->function = function;
            m->cell = cell;
            m->unbound = shared[0];
            m->builtins = obj(shared[1]) + 1;
            m->by_eql = header_length(shared[-1]) > 2;
            for (i = 0; i < 2; i++) {
                m->eqls[i] = m->by_eql ? shared[2 + i] : vm.nil;
            }
            for (i = 0; i < 2; i++) {
                size_t position = code >> 3 * i & 7;

                m->argument[i] = position == 7 ? NO_ARGUMENT
                                               : (uint32_t)((first + position) * WORD_BYTES);
            }
            m->added = (uint32_t)((first + required) * WORD_BYTES);
            m->further = (uint32_t)((count - required) * WORD_BYTES);
            m->held = held >= first + required && held < first + count + 3 ? (uint32_t)held : NO_ARGUMENT;
            m->keys = code >> 9 & 1;
            m->reader = code >> 10 & 1;
            m->writer = code >> 11 & 1;
            m->refills = refills;
            m->next = atomic_load_explicit(&vm.method_sites, memory_order_relaxed);
            while (!atomic_compare_exchange_weak(&vm.method_sites, &m->next, m)) {
            }
        } else {
            m = &refused_methods;
        }
    }
    old = atomic_exchange(&site->methods, m);
    if (old != &no_methods && old != &refused_methods) {
        old->stale = 1;
    }
}

/* The world is stopped. After a collection, first find what died. */
static void sweep_methods(int collected)
{
    struct method_site *m = atomic_load_explicit(&vm.method_sites, memory_order_relaxed);
    struct method_site *kept = NULL;

    while (m) {
        struct method_site *next = m->next;

        if (collected && !m->stale &&
            (!gc_is_live(m->generic) || !gc_is_live(m->function) ||
             obj(m->generic)[MISER_FUNCALLABLE_INSTANCE_FUNCTION] != m->function)) {
            atomic_store_explicit(&m->base->methods, &no_methods, memory_order_relaxed);
            m->stale = 1;
        }
        if (m->stale) {
            free(m);
        } else {
            m->next = kept;
            kept = m;
        }
        m = next;
    }
    atomic_store_explicit(&vm.method_sites, kept, memory_order_relaxed);
}

/* Resolve the binding on every call. Before changing any frame, check
 * everything that could require an interpreter slow path, including the
 * entry poll. */
static uintptr_t native_call(struct thread *th, struct call_site *site, const unsigned char *pc)
{
    value caller = atomic_load_explicit(&th->fn, memory_order_relaxed);
    value *tp = template_of(caller), *fp = th->fp, *dest, *ctp;
    value spread[APPLY_MAX_ARGS], rest_tail = vm.nil;
    const value *args;
    struct parameters params = {0};
    const unsigned char *entry;
    unsigned op = *pc, index = pc[1];
    int apply;
    size_t first = pc[2], count = pc[3], size, top;
    value f, callee;
    struct native_code *target;

    if (th->nread_deadlines) {
        return 0;
    }
    /* Don't make every call pay for decode, or for a form this rare. */
    if (op > MISER_OP_TAIL_APPLY) {
        op = narrow_form(op);
        index = u16(pc + 1);
        first = u16(pc + 3);
        count = pc[5];
    }
    apply = op == MISER_OP_APPLY || op == MISER_OP_TAIL_APPLY;
    f = op == MISER_OP_CALL_GLOBAL || op == MISER_OP_TAIL_CALL_GLOBAL
            ? template_constants(tp)[index] : fp[index];
    if (is_type(f, MISER_WIDETAG_SYMBOL)) {
        f = word_load(&obj(f)[MISER_SYMBOL_FUNCTION]);
    } else if (is_type(f, MISER_WIDETAG_FUNCTION_CELL)) {
        f = word_load(&obj(f)[MISER_FUNCTION_CELL_FUNCTION]);
    }
    if (is_type(f, MISER_WIDETAG_FUNCALLABLE_INSTANCE) && !apply) {
        int global = op == MISER_OP_CALL_GLOBAL || op == MISER_OP_TAIL_CALL_GLOBAL;

        add_methods(site, f, global ? SIZE_MAX : index, first, count);
    }
    /* A recursive call can reuse the current template, but only after
     * checking the live binding and the identity of the closure. */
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
    if (fixnum_value(ctp[MISER_TEMPLATE_BYTECODE_LENGTH]) <= 2) {
        return 0;
    }
    entry = template_code(ctp);
    if (apply) {
        size_t fixed = count - 1, length = 0;
        value list = fp[first + fixed], cur = list;

        if (is_cons(list) && can_forward_rest_apply(ctp, fixed)) {
            while (length <= 1024 && is_cons(cur)) {
                cur = cdr(cur);
                length++;
            }
            if (cur != vm.nil) {
                return 0;
            }
            rest_tail = list;
            count = fixed;
            args = fp + first;
        } else {
            if (fixed > APPLY_MAX_ARGS) {
                return 0;
            }
            while (length <= APPLY_MAX_ARGS - fixed && is_cons(cur)) {
                if (fixed + length < APPLY_MAX_ARGS) {
                    spread[fixed + length] = car(cur);
                }
                cur = cdr(cur);
                length++;
            }
            if (cur != vm.nil || fixed + length > APPLY_MAX_ARGS) {
                return 0;
            }
            if (fixed) {
                memcpy(spread, fp + first, fixed * sizeof *spread);
            }
            count = fixed + length;
            args = spread;
        }
    } else {
        args = fp + first;
    }
    size = template_frame_size(ctp);
    top = (args == spread ? size : (size > count ? size : count)) + (site->resume ? first : 0);
    if (top > (size_t)(th->regs.fast - fp)) {
        return 0;
    }
    if (*entry == MISER_OP_ENTRY) {
        /* Account for ENTRY's scratch register and keyword slots too. */
        value *end = frame_end(th, tp);
        value *scratch = fp + top > end ? fp + top : end;

        if (!entry_parameters(th, ctp, entry[1], args, count, scratch, &params) ||
            params.positional + params.rest + params.keys > size ||
            (size_t)(scratch - fp) + 1 + params.keys > (size_t)(th->regs.fast - fp)) {
            return 0;
        }
    } else if (*entry != MISER_OP_ENTRY_EXACT || entry[1] != count || size < count) {
        return 0;
    }
    target = callee_code(th, ctp, params.defaults ? NULL : args);
    if (!target || atomic_load_explicit(&th->pending, memory_order_relaxed)) {
        return 0;
    }
    dest = call_frame(th, caller, first, args == spread ? 0 : count, site);
    atomic_store_explicit(&th->fn, callee, memory_order_relaxed);
    if (params.defaults) {
        if (apply) {
            /* A call of a method from another site may need it there. */
            if (target->entry) {
                th->jit_callees[callee_offset(target->template) / sizeof target] = target;
            }
        } else if (target->entry) {
            if (count - target->arity <= target->optional) {
                add_callee(th, site, target);
            } else if (target->full_entry) {
                th->jit_callees[callee_offset(target->template) / sizeof target] = target;
            }
        }
        count = supply_arguments(th, dest, args == spread ? spread : dest, count, rest_tail, params);
        while (count < size) {
            dest[count++] = vm.nil;
        }
        return target->body;
    }
    if (args == spread) {
        memcpy(dest, spread, count * sizeof *dest);
    } else {
        add_callee(th, site, target);
    }
    return target->entry;
}

/* Do arithmetic on any but a pair of fixnums, flonums, or singles. With a
 * float among the operands, try the shortcut and then a call of the
 * handler, whose arguments go just above the live frame. */
static uintptr_t native_arithmetic(struct thread *th, const struct call_site *site,
                                   const unsigned char *pc, value acc)
{
    value caller = atomic_load_explicit(&th->fn, memory_order_relaxed);
    unsigned trap = arithmetic_trap(*pc);
    int load = *pc == MISER_OP_LD_ADD;
    value *fp = th->fp, *dest, *handler;
    value a = fp[pc[1 + load]], b = load ? fp[pc[1]] : acc, result;
    size_t available = 0;
    struct native_code *target;

    th->sp = frame_end(th, template_of(caller));
    if (number_dispatch(th, trap, a, b, &result)) {
        th->acc = result;
        th->mv_count = 1;
        return site->resume;
    }
    handler = is_float(a) || is_float(b) ? trap_handler(th, trap, 2, &available) : NULL;
    if (!handler || template_frame_size(handler) < 2) {
        return 0;
    }
    target = callee_code(th, handler, NULL);
    if (!target || atomic_load_explicit(&th->pending, memory_order_relaxed)) {
        return 0;
    }
    dest = call_frame(th, caller, (size_t)(th->sp - fp) + MISER_FRAME_HEADER_WORDS, 2, site);
    dest[0] = a;
    dest[1] = b;
    th->acc = b;
    atomic_store_explicit(&th->fn, tag_pointer(handler, MISER_FUNCTION_LOWTAG), memory_order_relaxed);
    return target->entry;
}

/* Do what the shared code can't. Return the native address at which to
 * continue, or else leave the whole instruction to the interpreter. */
static uintptr_t SLJIT_FUNC make_call(struct thread *th, struct call_site *site, value acc, value *fp)
{
    value *tp = template_of(atomic_load_explicit(&th->fn, memory_order_relaxed));
    const unsigned char *pc = template_code(tp) + site->pc;
    uintptr_t address;

    if (site_methods(site) == (struct method_site *)site) {
        struct method_site *m = (struct method_site *)site;
        value *added = fp + m->added / WORD_BYTES;

        /* Call the generic function, so without the arguments for the method. */
        memmove(added, added + 3, m->further);
        if (m->held != NO_ARGUMENT) {
            fp[m->held] = m->generic;
        }
        site = m->base;
    }
    th->fp = fp;
    address = arithmetic_trap(*pc) ? native_arithmetic(th, site, pc, acc)
                                   : native_call(th, site, pc);
    if (!address) {
        th->acc = acc;
        th->sp = frame_end(th, tp);
        th->pc = pc;
        th->jit_next = site->resumable ? site->resume : 0;
    }
    return address;
}

/* The handler must have room for its frame above this one. */
static int SLJIT_FUNC native_word_handler(struct thread *th, unsigned op, value *fp)
{
    th->fp = fp;
    th->sp = frame_end(th, template_of(atomic_load_explicit(&th->fn, memory_order_relaxed)));
    return word_handler(th, op);
}

/* LOGAND, LOGIOR, LOGXOR, or ASH of the register that the high bits of code
 * number and b, unless both are fixnums that native code could do. */
static int SLJIT_FUNC native_integer(struct thread *th, unsigned code, value b, value *fp)
{
    unsigned op = code & 255;

    if (!native_word_handler(th, op, fp) || !integer_arithmetic(th, op, fp[code >> 8], b, &th->acc)) {
        return 0;
    }
    th->mv_count = 1;
    return 1;
}

/* These primitives allocate at most one boxed double or complex. With
 * this much room alloc_raw cannot take its slow path. */
static int float_primitive(unsigned prim)
{
    return prim == MISER_PRIM_INTEGER_TO_DOUBLE || prim == MISER_PRIM_INTEGER_TO_SINGLE ||
           (prim >= MISER_PRIM_FLOAT_ADD && prim <= MISER_PRIM_FLOAT_CLASSIFY) ||
           prim == MISER_PRIM_COMPLEX_PART || prim == MISER_PRIM_FLOAT_COMPLEX ||
           prim == MISER_PRIM_DIVIDE_RATIONALS;
}

/* Those for which number_room answers. */
static int number_primitive(unsigned prim)
{
    switch (prim) {
    case MISER_PRIM_INTEGER_ADD:
    case MISER_PRIM_INTEGER_SUBTRACT:
    case MISER_PRIM_INTEGER_MULTIPLY:
    case MISER_PRIM_INTEGER_TRUNCATE:
    case MISER_PRIM_INTEGER_GCD:
    case MISER_PRIM_INTEGER_NEGATE:
    case MISER_PRIM_INTEGER_COMPARE:
    case MISER_PRIM_INTEGER_LOGAND:
    case MISER_PRIM_INTEGER_LOGIOR:
    case MISER_PRIM_INTEGER_LOGXOR:
    case MISER_PRIM_INTEGER_LOGNOT:
    case MISER_PRIM_INTEGER_ASH:
    case MISER_PRIM_INTEGER_DIGITS:
    case MISER_PRIM_INTEGER_HASH:
    case MISER_PRIM_INTEGER_FIELD:
    case MISER_PRIM_DIGITS_INTEGER:
    case MISER_PRIM_FLOAT_DECIMAL:
    case MISER_PRIM_DECIMAL_FLOAT:
    case MISER_PRIM_RATIO_FLOAT:
    case MISER_PRIM_FLOAT_RATIONAL:
    case MISER_PRIM_FLOAT_FIXED:
        return 1;
    default:
        return 0;
    }
}

static int supported_primitive(unsigned prim)
{
    switch (prim) {
    case MISER_PRIM_SYMBOL_VALUE:
    case MISER_PRIM_SET_SYMBOL_VALUE:
    case MISER_PRIM_SYMBOL_GLOBAL_P:
    case MISER_PRIM_CURRENT_THREAD:
    case MISER_PRIM_CLOS_LOOKUP_1:
    case MISER_PRIM_CLOS_LOOKUP_2:
    case MISER_PRIM_MEMORY_BARRIER:
    case MISER_PRIM_ADDRESS:
    case MISER_PRIM_RELOCATION_COUNTER:
    case MISER_PRIM_REPLACE_VECTOR:
    case MISER_PRIM_COMPARE_BYTES:
    case MISER_PRIM_NAME_HASH:
    case MISER_PRIM_REPLACE_BYTES:
    case MISER_PRIM_STRING_FROM_BYTES:
    case MISER_PRIM_SUBSTRING:
    case MISER_PRIM_MAPPED_STRING:
    case MISER_PRIM_FILLED_STRING:
    case MISER_PRIM_SAME_STRING_P:
    case MISER_PRIM_ENCODE_STRING:
    case MISER_PRIM_COMPARE_STRINGS:
    case MISER_PRIM_FOLDED_HASH:
    case MISER_PRIM_COUNT_CHARACTERS:
    case MISER_PRIM_INTEGER_LENGTH:
    case MISER_PRIM_INTEGER_LOGCOUNT:
    case MISER_PRIM_DIGITS_END:
    case MISER_PRIM_READS_AS_WRITTEN:
    case MISER_PRIM_SEARCH_STRING:
    case MISER_PRIM_FIND_IN_TABLE:
    case MISER_PRIM_FIND_SYMBOL:
    case MISER_PRIM_SYMBOL_STATUS:
    case MISER_PRIM_FIND_NAMED:
    case MISER_PRIM_PROBE_STRING:
    case MISER_PRIM_PROBE_TABLE:
    case MISER_PRIM_CONCATENATED_STRING:
    case MISER_PRIM_STRING_FROM_ELEMENTS:
        return 1;
    default:
        return float_primitive(prim) || number_primitive(prim);
    }
}

/* Whether a string of at most n bytes fits without a collection. */
static int room_for_string(struct thread *th, uint64_t n)
{
    size_t most = (size_t)(3 + (n + 8) / 8) * WORD_BYTES;

    /* A shorter string than that may go where short objects go. */
    return n <= 2048 && object_room(th, most) &&
           (most <= LINE_BYTES || alloc_room(th, &th->small, LINE_BYTES));
}

static int string_room(struct thread *th, unsigned prim, const value *args)
{
    size_t n, sum = 0;
    value tail;

    switch (prim) {
    case MISER_PRIM_STRING_FROM_BYTES:
        return is_fixnum(args[1] | args[2]) && !word_less(args[2], args[1]) &&
               room_for_string(th, (uint64_t)fixnum_value(args[2] - args[1]));
    case MISER_PRIM_FILLED_STRING:
        return is_fixnum(args[0]) && args[0] <= make_fixnum(512) &&
               room_for_string(th, 4 * (uint64_t)fixnum_value(args[0]));
    case MISER_PRIM_STRING_FROM_ELEMENTS:
        return is_fixnum(args[1]) && args[1] <= make_fixnum(512) &&
               room_for_string(th, 4 * (uint64_t)fixnum_value(args[1]));
    case MISER_PRIM_CONCATENATED_STRING:
        for (tail = args[0]; is_cons(tail); tail = word_load(&obj(tail)[1])) {
            value string = word_load(&obj(tail)[0]);

            if (!is_type(string, MISER_WIDETAG_STRING)) {
                return 1;
            }
            sum += 4 * header_length(word_load(obj(string)));
        }
        return room_for_string(th, sum);
    default:
        /* Another thread can store wider characters after this, so leave room
         * for the longest encodings. */
        n = 0;
        if (is_type(args[0], MISER_WIDETAG_STRING)) {
            n = header_length(word_load(obj(args[0])));
        }
        if (prim == MISER_PRIM_SUBSTRING && is_fixnum(args[1] | args[2]) &&
            word_less(args[1], args[2]) && args[2] <= make_fixnum((int64_t)n)) {
            n = (size_t)fixnum_value(args[2] - args[1]);
        }
        return n && n <= 512 && room_for_string(th, 4 * n);
    }
}

#define DIRECT_PRIMITIVE(name)                                                    \
    static int SLJIT_FUNC native_##name(struct thread *th, value *args)           \
    {                                                                             \
        return name(th, args, &th->acc) == PRIM_OK;                               \
    }
DIRECT_PRIMITIVE(replace_bytes)
DIRECT_PRIMITIVE(compare_bytes)
DIRECT_PRIMITIVE(encode_string)
DIRECT_PRIMITIVE(compare_strings)
DIRECT_PRIMITIVE(hash_name)
DIRECT_PRIMITIVE(count_characters)
DIRECT_PRIMITIVE(integer_length)
DIRECT_PRIMITIVE(integer_logcount)
DIRECT_PRIMITIVE(digits_end)
DIRECT_PRIMITIVE(search_string)
DIRECT_PRIMITIVE(find_in_table)
DIRECT_PRIMITIVE(find_symbol)
DIRECT_PRIMITIVE(find_named)
DIRECT_PRIMITIVE(probe_string)
DIRECT_PRIMITIVE(probe_table)
#undef DIRECT_PRIMITIVE

/* The address of the function for a primitive that needs no more than its
 * arguments, or 0 if native_primitive must look at it. */
static sljit_sw direct_primitive(unsigned prim)
{
    switch (prim) {
    case MISER_PRIM_REPLACE_BYTES: return SLJIT_FUNC_ADDR(native_replace_bytes);
    case MISER_PRIM_COMPARE_BYTES: return SLJIT_FUNC_ADDR(native_compare_bytes);
    case MISER_PRIM_ENCODE_STRING: return SLJIT_FUNC_ADDR(native_encode_string);
    case MISER_PRIM_COMPARE_STRINGS: return SLJIT_FUNC_ADDR(native_compare_strings);
    case MISER_PRIM_NAME_HASH: return SLJIT_FUNC_ADDR(native_hash_name);
    case MISER_PRIM_COUNT_CHARACTERS: return SLJIT_FUNC_ADDR(native_count_characters);
    case MISER_PRIM_INTEGER_LENGTH: return SLJIT_FUNC_ADDR(native_integer_length);
    case MISER_PRIM_INTEGER_LOGCOUNT: return SLJIT_FUNC_ADDR(native_integer_logcount);
    case MISER_PRIM_DIGITS_END: return SLJIT_FUNC_ADDR(native_digits_end);
    case MISER_PRIM_SEARCH_STRING: return SLJIT_FUNC_ADDR(native_search_string);
    case MISER_PRIM_FIND_IN_TABLE: return SLJIT_FUNC_ADDR(native_find_in_table);
    case MISER_PRIM_FIND_SYMBOL: return SLJIT_FUNC_ADDR(native_find_symbol);
    case MISER_PRIM_FIND_NAMED: return SLJIT_FUNC_ADDR(native_find_named);
    case MISER_PRIM_PROBE_STRING: return SLJIT_FUNC_ADDR(native_probe_string);
    case MISER_PRIM_PROBE_TABLE: return SLJIT_FUNC_ADDR(native_probe_table);
    default: return 0;
    }
}

static value SLJIT_FUNC native_same_string(value a, value b)
{
    if (!is_type(a, MISER_WIDETAG_STRING) || !is_type(b, MISER_WIDETAG_STRING)) {
        return 0;
    }
    return same_string(a, b) ? vm.t : vm.nil;
}

static int SLJIT_FUNC native_primitive(struct thread *th, unsigned prim, value *args)
{
    if ((prim == MISER_PRIM_STRING_FROM_BYTES || prim == MISER_PRIM_SUBSTRING ||
         prim == MISER_PRIM_MAPPED_STRING || prim == MISER_PRIM_FILLED_STRING || prim == MISER_PRIM_CONCATENATED_STRING ||
         prim == MISER_PRIM_STRING_FROM_ELEMENTS) && !string_room(th, prim, args)) {
        return 0;
    }
    if (prim == MISER_PRIM_REPLACE_VECTOR) {
        return jit_replace_vector(th, args);
    }
    if (prim == MISER_PRIM_INTEGER_LOGNOT && is_fixnum(args[0])) {
        th->acc = ~args[0] & ~(value)MISER_FIXNUM_TAG_MASK;
        return 1;
    }
    if ((prim == MISER_PRIM_INTEGER_ASH ||
         (prim >= MISER_PRIM_INTEGER_LOGAND && prim <= MISER_PRIM_INTEGER_LOGXOR)) &&
        is_fixnum(args[0] | args[1])) {
        unsigned op = prim == MISER_PRIM_INTEGER_ASH ? MISER_OP_ASH
                      : prim == MISER_PRIM_INTEGER_LOGAND ? MISER_OP_LOGAND
                      : prim == MISER_PRIM_INTEGER_LOGIOR ? MISER_OP_LOGIOR : MISER_OP_LOGXOR;

        if (fixnum_arithmetic(op, args[0], args[1], &th->acc)) {
            return 1;
        }
    }
    if (number_primitive(prim) && !number_room(th, prim, args)) {
        return 0;
    }
    return (!float_primitive(prim) || room_to_box(th)) &&
           prim_call(th, prim, args, &th->acc) == PRIM_OK;
}

/* Keep IEEE unordered comparisons the same on both backends. Zero
 * denotes a miss, not NIL (which, like T, is a symbol). */
static value SLJIT_FUNC number_compare(value a, value b, unsigned op)
{
    double x, y;
    int result;

    if (!comparison_double(a, &x) || !comparison_double(b, &y)) {
        int order;

        if (!rational_order(a, b, &order)) {
            return 0;
        }
        x = order;
        y = 0;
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

/* Check the indices of decoded registers and constants before turning
 * them into native memory operands. */
static int operands_fit(unsigned op, const unsigned *p, size_t frame, size_t constants)
{
    const char *format;

    if (op >= MISER_OP_STA_0 && op <= MISER_OP_STA_15) {
        return op - MISER_OP_STA_0 < frame;
    }
    if (op >= MISER_OP_CALL && op <= MISER_OP_TAIL_MV_CALL) {
        int global = op == MISER_OP_CALL_GLOBAL || op == MISER_OP_TAIL_CALL_GLOBAL;
        int tail = op == MISER_OP_TAIL_CALL || op == MISER_OP_TAIL_CALL_GLOBAL ||
                   op == MISER_OP_TAIL_APPLY || op == MISER_OP_TAIL_MV_CALL;
        int apply = op == MISER_OP_APPLY || op == MISER_OP_TAIL_APPLY;

        return p[0] < (global ? constants : frame) && (tail || p[1] >= MISER_FRAME_HEADER_WORDS)
               && (!apply || p[2] >= 1) && (size_t)p[1] + p[2] <= frame;
    }
    if (op == MISER_OP_MAKE_CLOSURE) {
        return p[0] < constants && (size_t)p[1] + p[2] <= frame;
    }
    if (op == MISER_OP_VALUES || op == MISER_OP_MV_BIND) {
        return (size_t)p[0] + p[1] <= frame;
    }
    if (op == MISER_OP_CALL_PRIM) {
        return (size_t)p[1] + p[2] <= frame;
    }
    for (format = instructions[op].format; *format; format++, p++) {
        if ((*format == 'r' && *p >= frame) || (*format == 'k' && *p >= constants) ||
            (*format == 'd' && ((*p & 15) >= frame || (*p >> 4) >= frame))) {
            return 0;
        }
    }
    return 1;
}

enum {
    TH = SLJIT_S0, FP = SLJIT_S1, ACC = SLJIT_S2, NIL_REG = SLJIT_S3, T_REG = SLJIT_S4,
    HEAD = SLJIT_S5,            /* th->jit_head */
    A = SLJIT_R0, B = SLJIT_R1, TMP = SLJIT_R2, HEADER = SLJIT_R3, X = SLJIT_R4
};

enum { SCRATCHES = 5, SAVEDS = 6 };

#define WORD(reg, i) SLJIT_MEM1(reg), ((sljit_sw)(i) * WORD_BYTES)
#define SLOT(i) WORD(FP, i)
#define FIELD(name) SLJIT_MEM1(TH), offsetof(struct thread, name)
#define FIX8(x) SLJIT_IMM, to_signed(make_fixnum((int8_t)(x)))
#define CALL_C(c, args, fn) sljit_emit_icall(c, SLJIT_CALL, args, SLJIT_IMM, SLJIT_FUNC_ADDR(fn))
#ifdef MISER_JIT_ROOM
#define CALL(c, args, fn) (emit_no_room(c), CALL_C(c, args, fn))
#else
#define CALL CALL_C
#endif

#ifdef MISER_JIT_ROOM
static void emit_no_room(struct sljit_compiler *c)
{
    int i;

    for (i = 0; i < 3; i++) {
        sljit_emit_op1(c, SLJIT_MOV, FIELD(room[i]), SLJIT_IMM, 0);
    }
}
#endif

/* A loop without calls keeps floats in registers. Bit i of a set stands for
 * the slot float_loop.slot[i], whose home is register FLOAT_HOME(i). While
 * the bit is set in IN, the value is in the register, and the frame can have
 * an older one. The accumulator's register is FR0. A double in a register
 * can always be packed without allocating. */
enum { FLOAT_SCRATCHES = 2 };
#define MAX_FLOAT_HOMES 12
#define FLOAT_HOMES (SLJIT_NUMBER_OF_SCRATCH_FLOAT_REGISTERS - FLOAT_SCRATCHES < MAX_FLOAT_HOMES \
                         ? SLJIT_NUMBER_OF_SCRATCH_FLOAT_REGISTERS - FLOAT_SCRATCHES : MAX_FLOAT_HOMES)
#define FLOAT_HOME(i) SLJIT_FR(FLOAT_SCRATCHES + (i))
_Static_assert(MAX_FLOAT_HOMES + FLOAT_SCRATCHES <= JIT_FLOATS, "every float has room in a thread");

enum float_kind { NO_FLOAT, DOUBLE, SINGLE };

struct float_state {
    uint16_t in;
    unsigned char acc;          /* the kind of the float in FR0 */
    unsigned char boxed;        /* ACC has it too */
    unsigned char seen, entered;        /* reached, and by a branch */
};

struct float_loop {
    unsigned head, end, n;
    unsigned slot[MAX_FLOAT_HOMES];
    unsigned char kind[MAX_FLOAT_HOMES];
    uint16_t written;           /* homes that differ from the frame */
    struct sljit_label *spill;
    struct float_loop *next;
    /* For each offset from HEAD, the slots that can be read before they are
     * written. In the high half, only by the loop. */
    uint32_t live[];
};

#define ACC_LIVE ((uint32_t)1 << 15)

struct point {
    unsigned length;            /* zero between instruction boundaries */
    unsigned destination;       /* bytecode offset for a switch entry */
    struct sljit_label *label;  /* non-NULL once emitted */
    struct float_state floats;  /* before the instruction, in a float loop */
};

struct patch {
    struct sljit_jump *jump;
    unsigned target;
    int tagged;                 /* an exit at which no float is in a register */
    struct patch *next;
};

/* A branch that moves floats on the way. */
struct float_edge {
    struct sljit_jump *jump;
    unsigned target;
    struct float_loop *from;
    struct float_state state;
    struct float_edge *next;
};

struct jump_table {
    struct sljit_read_only_buffer data;
    unsigned first, stride;
    struct jump_table *next;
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
    struct float_loop *loops, *loop;    /* all, and the one at pc */
    struct float_edge *edges;
    const value *constants;
    size_t nconstants;
    size_t offset;              /* of start in the template's code */
    struct call_site *sites;
    size_t nsites;
    struct sljit_label *entry, *tail_entry, *full_entry, *full_tail_entry;
    struct sljit_label *leave, *leave_next;     /* see emit_exit_code */
    unsigned char acc_tag, reg_tag[256];
};

enum { TAG_SELF = 254, TAG_CELL = 255 };

/* A tag is only a hint, so don't keep one for a distant register. */
static unsigned char reg_tag(const struct builder *b, unsigned slot)
{
    return slot < sizeof b->reg_tag ? b->reg_tag[slot] : 0;
}

static void set_reg_tag(struct builder *b, unsigned slot, unsigned char tag)
{
    if (slot < sizeof b->reg_tag) {
        b->reg_tag[slot] = tag;
    }
}

static void patch(struct builder *b, struct sljit_jump *jump, unsigned target, int native)
{
    struct patch **list = native ? &b->branches : &b->exits;
    struct patch *p = sljit_alloc_memory(b->c, sizeof *p);

    if (!p) {
        return; /* SLJIT records the allocation failure. */
    }
    *p = (struct patch){jump, target, 0, *list};
    *list = p;
}

static void guard(struct builder *b, struct sljit_jump *failure)
{
    patch(b, failure, b->pc, 0);
}

/* Leave for the interpreter at target with every value in the frame. */
static void tagged_exit(struct builder *b, struct sljit_jump *jump, unsigned target)
{
    patch(b, jump, target, 0);
    if (b->exits) {
        b->exits->tagged = 1;
    }
}

static struct float_loop *float_loop_at(const struct builder *b, unsigned pc)
{
    struct float_loop *l = b->loops;

    while (l && (pc < l->head || pc >= l->end)) {
        l = l->next;
    }
    return l;
}

/* C code does not preserve the registers with floats. */
static void keep_floats(struct builder *b, int restore)
{
    unsigned i, in;

    if (!b->loop) {
        return;
    }
    in = b->points[b->pc].floats.in;
    for (i = 0; i < b->loop->n + 1; i++) {
        int reg = i ? FLOAT_HOME(i - 1) : SLJIT_FR0;

        if (i ? !(in >> (i - 1) & 1) : !b->points[b->pc].floats.acc) {
            continue;
        }
        if (restore) {
            sljit_emit_fop1(b->c, SLJIT_MOV_F64, reg, 0, FIELD(jit_floats[i]));
        } else {
            sljit_emit_fop1(b->c, SLJIT_MOV_F64, FIELD(jit_floats[i]), reg, 0);
        }
    }
}

static void jump_to(struct sljit_compiler *c, struct sljit_label *label)
{
    sljit_set_label(sljit_emit_jump(c, SLJIT_JUMP), label);
}

/* A stop, an interrupt, or a deadline belongs to the interpreter. */
static struct sljit_jump *poll(struct sljit_compiler *c)
{
    return sljit_emit_cmp(c, SLJIT_NOT_EQUAL, FIELD(pending), SLJIT_IMM, 0);
}

static int can_resume(const unsigned char *start, unsigned pc, unsigned bytes);
static int32_t branch_delta(const unsigned char *end, int wide);

/* The word that holds the global function of constant i now. */
static const value *global_function_word(const struct builder *b, unsigned i)
{
    value f = b->constants[i];

    return is_type(f, MISER_WIDETAG_SYMBOL) ? &obj(f)[MISER_SYMBOL_FUNCTION]
           : is_type(f, MISER_WIDETAG_FUNCTION_CELL) ? &obj(f)[MISER_FUNCTION_CELL_FUNCTION]
                                                     : &b->constants[i];
}

static void emit_call(struct builder *b, int tail)
{
    struct sljit_compiler *c = b->c;
    struct call_site *site = &b->sites[b->nsites++];
    unsigned p[3] = {0}, op = decode(b->start + b->pc, p);
    size_t pc = b->offset + b->pc;
    int global = op == MISER_OP_CALL_GLOBAL || op == MISER_OP_TAIL_CALL_GLOBAL;

    atomic_init(&site->target, &no_code);
    atomic_init(&site->methods, &no_methods);
    site->pc = (uint32_t)pc;
    site->return_pc = (uint32_t)make_fixnum((int64_t)(pc + b->points[b->pc].length));
    site->first = p[1] * WORD_BYTES;
    site->count = p[2];
    site->resumable = can_resume(b->start, b->pc, b->bytes);
    if (global) {
        site->function = global_function_word(b, p[0]);
    } else if (op == MISER_OP_CALL || op == MISER_OP_TAIL_CALL) {
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
    } else {
        /* APPLY and arithmetic are for make_call. Nothing can call zero. */
        sljit_emit_op1(c, SLJIT_MOV_U32, A, 0, SLJIT_IMM, 0);
    }
    sljit_emit_op1(c, SLJIT_MOV_P, B, 0, SLJIT_IMM, to_signed((uintptr_t)site));
    sljit_set_target(sljit_emit_jump(c, SLJIT_JUMP),
                     global ? vm.jit_shared.call_global : vm.jit_shared.call);
    if (!tail) {
        /* The label, until compile can ask for its address. */
        site->resume = (uintptr_t)sljit_emit_label(c);
    }
}

/* The interpreter does what jit_exit declines. */
static void emit_exit_to(struct builder *b, unsigned slot)
{
    struct sljit_compiler *c = b->c;

    sljit_emit_op1(c, SLJIT_MOV_P, FIELD(fp), FP, 0);
    sljit_emit_op1(c, SLJIT_MOV_U32, FIELD(jit_head), HEAD, 0);
    sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(slot));
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
    CALL(c, SLJIT_ARGS2(W, P, W), jit_exit);
    guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0));
    sljit_emit_op1(c, SLJIT_MOV_P, FP, 0, FIELD(fp));
    sljit_emit_op1(c, SLJIT_MOV_U32, HEAD, 0, FIELD(jit_head));
    sljit_emit_ijump(c, SLJIT_JUMP, A, 0);
}

/* Compile the landing of an exit point, which no branch may lead to. */
static void add_landing(struct builder *b, struct native_code *block, unsigned next)
{
    int64_t target = (int64_t)next + branch_delta(b->start + next, 1);
    size_t i;

    if (target < 0 || target >= b->bytes || !b->points[target].length) {
        return;
    }
    for (i = 0; i < block->nlandings; i++) {
        if (block->landings[i].pc == (size_t)target) {
            return;
        }
    }
    patch(b, NULL, (unsigned)target, 1);
    /* Once there is code, compile fills in the rest. */
    block->landings[block->nlandings++].pc = (size_t)target;
}

static void emit_return(struct builder *b, unsigned op, const unsigned *p)
{
    if (op == MISER_OP_LD_RETURN) {
        sljit_emit_op1(b->c, SLJIT_MOV, ACC, 0, SLOT(p[0]));
    }
    sljit_set_target(sljit_emit_jump(b->c, SLJIT_JUMP), op == MISER_OP_RETURN_MV
                         ? vm.jit_shared.return_values : vm.jit_shared.return_one);
}

struct shared_labels {
    struct sljit_label *call_global, *call, *return_one, *return_values;
};

#define SITE(name) SLJIT_MEM1(B), offsetof(struct call_site, name)
#define TARGET(name) SLJIT_MEM1(TMP), offsetof(struct native_code, name)
#define RETURN(name) SLJIT_MEM1(X), offsetof(struct thread, jit_returns[0].name)

/* Enter the callee A, whose code is TMP, with its arguments at HEADER. */
static void emit_enter_callee(struct sljit_compiler *c, sljit_sw entry, sljit_sw tail_entry)
{
    struct sljit_jump *tail;

    sljit_emit_op1(c, SLJIT_MOV, X, 0, FIELD(fn));
    sljit_emit_op1(c, SLJIT_MOV, FIELD(fn), A, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, SITE(resume));
    tail = sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0);
    sljit_emit_op1(c, SLJIT_MOV, WORD(HEADER, MISER_FRAME_CALLER_FUNCTION), X, 0);
    sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, SITE(return_pc));
    sljit_emit_op1(c, SLJIT_MOV, WORD(HEADER, MISER_FRAME_RETURN_PC), X, 0);
    sljit_emit_op2(c, SLJIT_SUB, X, 0, FP, 0, FIELD(regs.base));
    sljit_emit_op2(c, SLJIT_LSHR, X, 0, X, 0, SLJIT_IMM, SLJIT_WORD_SHIFT - MISER_FIXNUM_TAG_BITS);
    sljit_emit_op1(c, SLJIT_MOV, WORD(HEADER, MISER_FRAME_CALLER_FP), X, 0);
    sljit_emit_op2(c, SLJIT_ADD, HEAD, 0, HEAD, 0, SLJIT_IMM, sizeof(struct jit_return));
    sljit_emit_op2(c, SLJIT_AND, HEAD, 0, HEAD, 0, SLJIT_IMM, RETURN_MASK);
    sljit_emit_op2(c, SLJIT_ADD, X, 0, TH, 0, HEAD, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, RETURN(address), A, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, RETURN(caller_fp), FP, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, RETURN(fp), HEADER, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, FP, 0, HEADER, 0);
    sljit_emit_ijump(c, SLJIT_JUMP, SLJIT_MEM1(TMP), entry);
    sljit_set_label(tail, sljit_emit_label(c));
    sljit_emit_ijump(c, SLJIT_JUMP, SLJIT_MEM1(TMP), tail_entry);
}

/* Copy whole words, at least one, from FROM to TO until TO is END. */
static void emit_copy_words(struct sljit_compiler *c, int to, int from, int end, int temp)
{
    struct sljit_label *loop = sljit_emit_label(c);

    sljit_emit_op1(c, SLJIT_MOV, temp, 0, WORD(from, 0));
    sljit_emit_op1(c, SLJIT_MOV, WORD(to, 0), temp, 0);
    sljit_emit_op2(c, SLJIT_ADD, from, 0, from, 0, SLJIT_IMM, WORD_BYTES);
    sljit_emit_op2(c, SLJIT_ADD, to, 0, to, 0, SLJIT_IMM, WORD_BYTES);
    sljit_set_label(sljit_emit_cmp(c, SLJIT_LESS, to, 0, end, 0), loop);
}

enum { EXTRA_WORDS = 16 };      /* the most that are matched with &KEY here */

#ifdef MISER_JIT_UNDO
/* For tests: MISER_JIT_UNDO=N makes native calls take their Nth way out
 * whenever they reach it, and prints how often. */
static int undo_points;
static sljit_sw undone;

static void print_undone(void)
{
    fprintf(stderr, "%d ways out, %ld calls undone\n", undo_points, (long)undone);
}

static struct sljit_jump *way_out(struct sljit_compiler *c, struct sljit_jump *jump)
{
    char *text = os_getenv("MISER_JIT_UNDO");
    int chosen = text ? atoi(text) : -1;

    free(text);
    if (++undo_points == chosen) {
        sljit_set_label(jump, sljit_emit_label(c));
        sljit_emit_op2(c, SLJIT_ADD, SLJIT_MEM0(), to_signed((uintptr_t)&undone), SLJIT_MEM0(),
                       to_signed((uintptr_t)&undone), SLJIT_IMM, 1);
        jump = sljit_emit_jump(c, SLJIT_JUMP);
        atexit(print_undone);
    }
    return jump;
}
#else
#define way_out(c, jump) (jump)
#endif

/* The site in B passes the callee A, whose code is TMP, more arguments than
 * it has positional parameters, or too few. Give &REST and &KEY parameters
 * their values here, as ENTRY would. Leave to C, before anything else has
 * changed, what is an error, needs a collection, or is rare. */
static void emit_extra_arguments(struct sljit_compiler *c, struct sljit_label **slow)
{
    /* The values that these registers hold are the same everywhere. */
    enum { ARG = ACC, EXTRA = NIL_REG, WORD_REG = T_REG };
    struct sljit_jump *fail[4], *undo[6], *no_keys, *no_list, *no_rest, *none, *done, *found, *known;
    struct sljit_label *next, *match, *build, *label;
    size_t i;

    fail[0] = way_out(c, sljit_emit_cmp(c, SLJIT_EQUAL, TARGET(full_entry), SLJIT_IMM, 0));
    fail[1] = way_out(c, poll(c));
    sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, SITE(count));
    fail[2] = way_out(c, sljit_emit_cmp(c, SLJIT_LESS | SLJIT_32, X, 0, TARGET(arity)));
    fail[3] = way_out(c, sljit_emit_cmp(c, SLJIT_GREATER | SLJIT_32, X, 0, SLJIT_IMM, 255));
    sljit_emit_op1(c, SLJIT_MOV, FIELD(acc), A, 0);

    sljit_emit_op1(c, SLJIT_MOV_U32, HEADER, 0, SITE(first));
    sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, HEADER, 0, FP, 0);
    sljit_emit_op2(c, SLJIT_SHL, X, 0, X, 0, SLJIT_IMM, SLJIT_WORD_SHIFT);
    sljit_emit_op2(c, SLJIT_ADD, ARG, 0, HEADER, 0, X, 0);
    sljit_emit_op1(c, SLJIT_MOV_U32, EXTRA, 0, TARGET(positional));
    sljit_emit_op2(c, SLJIT_ADD, EXTRA, 0, EXTRA, 0, HEADER, 0);
    /* Keyword values wait above the arguments and the new frame. */
    sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, TARGET(frame));
    sljit_emit_op2(c, SLJIT_ADD, X, 0, X, 0, ARG, 0);
    sljit_emit_op1(c, SLJIT_MOV_U32, A, 0, TARGET(key_bytes));
    sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, X, 0);
    undo[0] = way_out(c, sljit_emit_cmp(c, SLJIT_GREATER, A, 0, FIELD(regs.fast)));
    sljit_emit_op2(c, SLJIT_SUB, WORD_REG, 0, ARG, 0, EXTRA, 0);
    /* Two words for each cons. */
    no_list = sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, TARGET(rest), SLJIT_IMM, 0);
    sljit_emit_op2(c, SLJIT_SHL, HEADER, 0, WORD_REG, 0, SLJIT_IMM, 1);
    sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, HEADER, 0, FIELD(conses.ptr));
    undo[1] = way_out(c, sljit_emit_cmp(c, SLJIT_GREATER, HEADER, 0, FIELD(conses.limit)));
    sljit_set_label(no_list, sljit_emit_label(c));

    no_keys = sljit_emit_cmp(c, SLJIT_EQUAL, X, 0, A, 0);
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, WORD_REG, 0, SLJIT_IMM, WORD_BYTES);
    undo[2] = way_out(c, sljit_emit_jump(c, SLJIT_NOT_ZERO));
    undo[3] = way_out(c, sljit_emit_cmp(c, SLJIT_GREATER, WORD_REG, 0, SLJIT_IMM, EXTRA_WORDS * WORD_BYTES));
    sljit_emit_op1(c, SLJIT_MOV_P, HEADER, 0, TARGET(keys));
    label = sljit_emit_label(c);
    sljit_emit_op1(c, SLJIT_MOV, WORD_REG, 0, WORD(HEADER, 1));
    sljit_emit_op1(c, SLJIT_MOV, WORD(X, 0), WORD_REG, 0);
    sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, HEADER, 0, SLJIT_IMM, 2 * WORD_BYTES);
    sljit_emit_op2(c, SLJIT_ADD, X, 0, X, 0, SLJIT_IMM, WORD_BYTES);
    sljit_set_label(sljit_emit_cmp(c, SLJIT_LESS, X, 0, A, 0), label);
    sljit_emit_op1(c, SLJIT_MOV_U32, A, 0, TARGET(key_bytes));
    sljit_emit_op2(c, SLJIT_SUB, X, 0, X, 0, A, 0);

    /* From the last pair to the first, so that the first one wins. */
    next = sljit_emit_label(c);
    done = sljit_emit_cmp(c, SLJIT_LESS_EQUAL, ARG, 0, EXTRA, 0);
    sljit_emit_op2(c, SLJIT_SUB, ARG, 0, ARG, 0, SLJIT_IMM, 2 * WORD_BYTES);
    sljit_emit_op1(c, SLJIT_MOV, WORD_REG, 0, WORD(ARG, 0));
    sljit_emit_op1(c, SLJIT_MOV_P, HEADER, 0, TARGET(keys));
    match = sljit_emit_label(c);
    sljit_emit_op1(c, SLJIT_MOV, A, 0, WORD(HEADER, 0));
    found = sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, WORD_REG, 0);
    sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, HEADER, 0, SLJIT_IMM, 2 * WORD_BYTES);
    sljit_set_label(sljit_emit_cmp(c, SLJIT_LESS, HEADER, 0, TARGET(keys_end)), match);
    known = sljit_emit_cmp(c, SLJIT_NOT_EQUAL | SLJIT_32, TARGET(allow_other_keys), SLJIT_IMM, 0);
    sljit_set_label(known, next);
    undo[4] = way_out(c, sljit_emit_jump(c, SLJIT_JUMP));
    sljit_set_label(found, sljit_emit_label(c));
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TARGET(keys));
    sljit_emit_op2(c, SLJIT_SUB, HEADER, 0, HEADER, 0, A, 0);
    sljit_emit_op2(c, SLJIT_LSHR, HEADER, 0, HEADER, 0, SLJIT_IMM, 1);
    sljit_emit_op1(c, SLJIT_MOV, A, 0, WORD(ARG, 1));
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM2(X, HEADER), 0, A, 0);
    jump_to(c, next);

    /* Without &KEY, more arguments than parameters are wrong without &REST. */
    sljit_set_label(no_keys, sljit_emit_label(c));
    undo[5] = way_out(c, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, TARGET(rest), SLJIT_IMM, 0));
    sljit_set_label(done, sljit_emit_label(c));

    no_rest = sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, TARGET(rest), SLJIT_IMM, 0);
    sljit_emit_op1(c, SLJIT_MOV_U32, HEADER, 0, SITE(first));
    sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, HEADER, 0, FP, 0);
    sljit_emit_op1(c, SLJIT_MOV_U32, ARG, 0, SITE(count));
    sljit_emit_op2(c, SLJIT_SHL, ARG, 0, ARG, 0, SLJIT_IMM, SLJIT_WORD_SHIFT);
    sljit_emit_op2(c, SLJIT_ADD, ARG, 0, ARG, 0, HEADER, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, HEADER, 0, FIELD(conses.ptr));
    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_IMM, to_signed(vm.nil));
    build = sljit_emit_label(c);
    sljit_emit_op2(c, SLJIT_SUB, ARG, 0, ARG, 0, SLJIT_IMM, WORD_BYTES);
    sljit_emit_op1(c, SLJIT_MOV, WORD_REG, 0, WORD(ARG, 0));
    sljit_emit_op1(c, SLJIT_MOV, WORD(HEADER, 0), WORD_REG, 0);
    sljit_emit_op1(c, SLJIT_MOV, WORD(HEADER, 1), A, 0);
    sljit_emit_op2(c, SLJIT_ADD, A, 0, HEADER, 0, SLJIT_IMM, MISER_CONS_LOWTAG);
    sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, HEADER, 0, SLJIT_IMM, 2 * WORD_BYTES);
    sljit_set_label(sljit_emit_cmp(c, SLJIT_GREATER, ARG, 0, EXTRA, 0), build);
    sljit_emit_op1(c, SLJIT_MOV_P, FIELD(conses.ptr), HEADER, 0);
    sljit_emit_op1(c, SLJIT_MOV, WORD(EXTRA, 0), A, 0);
    sljit_emit_op2(c, SLJIT_ADD, EXTRA, 0, EXTRA, 0, SLJIT_IMM, WORD_BYTES);
    sljit_set_label(no_rest, sljit_emit_label(c));

    sljit_emit_op1(c, SLJIT_MOV_U32, A, 0, TARGET(key_bytes));
    none = sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0);
    sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, EXTRA, 0);
    emit_copy_words(c, EXTRA, X, A, WORD_REG);
    sljit_set_label(none, sljit_emit_label(c));

    sljit_emit_op1(c, SLJIT_MOV_U32, HEADER, 0, SITE(first));
    sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, HEADER, 0, FP, 0);
    sljit_emit_op1(c, SLJIT_MOV, NIL_REG, 0, SLJIT_IMM, to_signed(vm.nil));
    sljit_emit_op1(c, SLJIT_MOV, T_REG, 0, SLJIT_IMM, to_signed(vm.t));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, NIL_REG, 0);
    sljit_emit_op1(c, SLJIT_MOV, A, 0, FIELD(acc));
    emit_enter_callee(c, offsetof(struct native_code, full_entry),
                      offsetof(struct native_code, full_tail_entry));

    label = sljit_emit_label(c);
    for (i = 0; i < sizeof undo / sizeof *undo; i++) {
        sljit_set_label(undo[i], label);
    }
    sljit_emit_op1(c, SLJIT_MOV, NIL_REG, 0, SLJIT_IMM, to_signed(vm.nil));
    sljit_emit_op1(c, SLJIT_MOV, T_REG, 0, SLJIT_IMM, to_signed(vm.t));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, NIL_REG, 0);
    *slow = sljit_emit_label(c);
    for (i = 0; i < sizeof fail / sizeof *fail; i++) {
        sljit_set_label(fail[i], *slow);
    }
}

static void emit_slot_store(struct sljit_compiler *c, int addr);

#define METHODS(name) SLJIT_MEM1(B), offsetof(struct method_site, name)

/* Set ACC to the wrapper of the value there. B holds the method site. */
static void emit_wrapper(struct sljit_compiler *c, struct sljit_jump *fail[7])
{
    struct sljit_jump *immediate, *other, *instance, *structure, *code[2], *done[2];
    struct sljit_label *label;

    sljit_emit_op2(c, SLJIT_AND, X, 0, ACC, 0, SLJIT_IMM, 3);
    immediate = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, X, 0, SLJIT_IMM, 3);
    sljit_emit_op2(c, SLJIT_AND, A, 0, ACC, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
    sljit_emit_op1(c, SLJIT_MOV_U8, X, 0, WORD(A, 0));
    instance = sljit_emit_cmp(c, SLJIT_EQUAL, X, 0, SLJIT_IMM, MISER_WIDETAG_STANDARD_INSTANCE);
    structure = sljit_emit_cmp(c, SLJIT_EQUAL, X, 0, SLJIT_IMM, MISER_WIDETAG_STRUCTURE_INSTANCE);
    fail[0] = way_out(c, sljit_emit_cmp(c, SLJIT_EQUAL, X, 0, SLJIT_IMM, MISER_WIDETAG_ARRAY_HEADER));
    fail[1] = way_out(c, sljit_emit_cmp(c, SLJIT_EQUAL, X, 0, SLJIT_IMM, MISER_WIDETAG_FUNCALLABLE_INSTANCE));
    /* The wrapper of NIL comes first. */
    other = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, ACC, 0, NIL_REG, 0);
    sljit_emit_op1(c, SLJIT_MOV, X, 0, SLJIT_IMM, 0);
    code[0] = sljit_emit_jump(c, SLJIT_JUMP);

    sljit_set_label(immediate, sljit_emit_label(c));
    sljit_emit_op1(c, SLJIT_MOV, A, 0, X, 0);
    sljit_emit_op1(c, SLJIT_MOV, X, 0, SLJIT_IMM, MISER_TYPE_CODE_FIXNUM);
    code[1] = sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0);
    sljit_emit_op1(c, SLJIT_MOV, X, 0, SLJIT_IMM, MISER_TYPE_CODE_CONS);
    sljit_emit_op2(c, SLJIT_AND, A, 0, ACC, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
    fail[2] = way_out(c, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, A, 0, SLJIT_IMM, MISER_CONS_LOWTAG));
    label = sljit_emit_label(c);
    sljit_set_label(other, label);
    sljit_set_label(code[0], label);
    sljit_set_label(code[1], label);
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, METHODS(builtins));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM2(A, X), SLJIT_WORD_SHIFT);
    fail[3] = way_out(c, sljit_emit_cmp(c, SLJIT_EQUAL, ACC, 0, NIL_REG, 0));
    done[0] = sljit_emit_jump(c, SLJIT_JUMP);

    sljit_set_label(structure, sljit_emit_label(c));
    sljit_emit_op1(c, SLJIT_MOV, A, 0, WORD(A, MISER_STRUCTURE_INSTANCE_LAYOUT));
    sljit_emit_op2(c, SLJIT_AND, A, 0, A, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
    sljit_emit_op1(c, SLJIT_MOV, X, 0, WORD(A, 0));
    sljit_emit_op2(c, SLJIT_AND, ACC, 0, X, 0, SLJIT_IMM, MISER_HEADER_WIDETAG_MASK);
    fail[4] = way_out(c, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, ACC, 0, SLJIT_IMM, MISER_WIDETAG_STRUCTURE_INSTANCE));
    sljit_emit_op2(c, SLJIT_LSHR, X, 0, X, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
    fail[5] = way_out(c, sljit_emit_cmp(c, SLJIT_LESS_EQUAL, X, 0, SLJIT_IMM, MISER_LAYOUT_WRAPPER_SLOT));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0,
                   WORD(A, MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_LAYOUT_WRAPPER_SLOT));
    fail[6] = way_out(c, sljit_emit_cmp(c, SLJIT_EQUAL, ACC, 0, NIL_REG, 0));
    done[1] = sljit_emit_jump(c, SLJIT_JUMP);

    sljit_set_label(instance, sljit_emit_label(c));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, WORD(A, MISER_STANDARD_INSTANCE_WRAPPER));
    label = sljit_emit_label(c);
    sljit_set_label(done[0], label);
    sljit_set_label(done[1], label);
}

/* Go to the result with the entry of a cache in TMP if its first key, or each
 * of two, is the one in KEY1 and KEY2. */
static struct sljit_jump *emit_match_keys(struct sljit_compiler *c, int two, struct sljit_jump **other)
{
    enum { ENTRY = TMP, KEY1 = T_REG, KEY2 = ACC, TEMP = NIL_REG };

    sljit_emit_op1(c, SLJIT_MOV, TEMP, 0, SLJIT_MEM1(ENTRY), -MISER_CONS_LOWTAG);
    if (!two) {
        return sljit_emit_cmp(c, SLJIT_EQUAL, KEY1, 0, SLJIT_MEM1(TEMP), -MISER_CONS_LOWTAG);
    }
    *other = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, KEY1, 0, SLJIT_MEM1(TEMP), -MISER_CONS_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, TEMP, 0, SLJIT_MEM1(TEMP), WORD_BYTES - MISER_CONS_LOWTAG);
    return sljit_emit_cmp(c, SLJIT_EQUAL, KEY2, 0, SLJIT_MEM1(TEMP), -MISER_CONS_LOWTAG);
}

/* Look in the cache TMP for the wrapper in T_REG, or for that and the one in
 * ACC, and leave the entry in TMP. */
static void emit_probe(struct sljit_compiler *c, int two, struct sljit_jump *fail[],
                       size_t *nfail, struct sljit_jump *found[], size_t *nfound)
{
    struct sljit_jump *vector, *other = NULL;
    unsigned i;

    /* One entry, or a table of them, or a number if there is none. */
    sljit_emit_op2(c, SLJIT_AND, X, 0, TMP, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
    vector = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, X, 0, SLJIT_IMM, MISER_CONS_LOWTAG);
    found[(*nfound)++] = emit_match_keys(c, two, &other);
    if (other) {
        fail[(*nfail)++] = other;
    }
    fail[(*nfail)++] = way_out(c, sljit_emit_jump(c, SLJIT_JUMP));

    sljit_set_label(vector, sljit_emit_label(c));
    fail[(*nfail)++] = way_out(c, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, X, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG));
    sljit_emit_op2(c, SLJIT_SUB, HEADER, 0, TMP, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV_U8, X, 0, WORD(HEADER, 0));
    fail[(*nfail)++] = way_out(c, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, X, 0, SLJIT_IMM, MISER_WIDETAG_SIMPLE_VECTOR));
    sljit_emit_op2(c, SLJIT_AND, A, 0, T_REG, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
    sljit_emit_op1(c, SLJIT_MOV, A, 0,
                   WORD(A, MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_WRAPPER_HASH_SLOT));
    if (two) {
        /* As %HASH: the first one, xor seven times the second. */
        sljit_emit_op2(c, SLJIT_AND, X, 0, ACC, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
        sljit_emit_op1(c, SLJIT_MOV, X, 0,
                       WORD(X, MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_WRAPPER_HASH_SLOT));
        sljit_emit_op2(c, SLJIT_SHL, TMP, 0, X, 0, SLJIT_IMM, 3);
        sljit_emit_op2(c, SLJIT_SUB, X, 0, TMP, 0, X, 0);
        sljit_emit_op2(c, SLJIT_XOR, A, 0, A, 0, X, 0);
    }
    sljit_emit_op2(c, SLJIT_LSHR, A, 0, A, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
    sljit_emit_op1(c, SLJIT_MOV, X, 0, WORD(HEADER, 0));
    sljit_emit_op2(c, SLJIT_LSHR, X, 0, X, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
    sljit_emit_op2(c, SLJIT_SUB, X, 0, X, 0, SLJIT_IMM, 1);
    for (i = 0; i < METHOD_PROBES; i++) {
        if (i) {
            sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM, 1);
        }
        sljit_emit_op2(c, SLJIT_AND, A, 0, A, 0, X, 0);
        sljit_emit_op2(c, SLJIT_SHL, TMP, 0, A, 0, SLJIT_IMM, SLJIT_WORD_SHIFT);
        sljit_emit_op2(c, SLJIT_ADD, TMP, 0, TMP, 0, HEADER, 0);
        sljit_emit_op1(c, SLJIT_MOV, TMP, 0, WORD(TMP, 1));
        fail[(*nfail)++] = way_out(c, sljit_emit_cmp(c, SLJIT_EQUAL, TMP, 0, SLJIT_IMM, to_signed(vm.nil)));
        other = NULL;
        found[(*nfound)++] = emit_match_keys(c, two, &other);
        if (other) {
            sljit_set_label(other, sljit_emit_label(c));
        }
    }
    fail[(*nfail)++] = way_out(c, sljit_emit_jump(c, SLJIT_JUMP));
}

/* Check that the names among the arguments from X to NIL_REG are all in the
 * list T_REG, or symbols if that is T. Leave the values to the method. */
static void emit_check_names(struct sljit_compiler *c, struct sljit_jump *fail[], size_t *nfail)
{
    struct sljit_jump *any, *found, *none, *done;
    struct sljit_label *next, *match;

    none = sljit_emit_cmp(c, SLJIT_EQUAL, T_REG, 0, SLJIT_IMM, to_signed(vm.nil));
    sljit_emit_op2(c, SLJIT_SUB, ACC, 0, NIL_REG, 0, X, 0);
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, ACC, 0, SLJIT_IMM, WORD_BYTES);
    fail[(*nfail)++] = way_out(c, sljit_emit_jump(c, SLJIT_NOT_ZERO));
    next = sljit_emit_label(c);
    done = sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, X, 0, NIL_REG, 0);
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, WORD(X, 0));
    sljit_emit_op2(c, SLJIT_ADD, X, 0, X, 0, SLJIT_IMM, 2 * WORD_BYTES);
    any = sljit_emit_cmp(c, SLJIT_EQUAL, T_REG, 0, SLJIT_IMM, to_signed(vm.t));
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, T_REG, 0);
    match = sljit_emit_label(c);
    found = sljit_emit_cmp(c, SLJIT_EQUAL, ACC, 0, SLJIT_MEM1(HEADER), -MISER_CONS_LOWTAG);
    sljit_set_label(found, next);
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(HEADER), WORD_BYTES - MISER_CONS_LOWTAG);
    sljit_set_label(sljit_emit_cmp(c, SLJIT_NOT_EQUAL, HEADER, 0, SLJIT_IMM, to_signed(vm.nil)), match);
    fail[(*nfail)++] = way_out(c, sljit_emit_jump(c, SLJIT_JUMP));
    sljit_set_label(any, sljit_emit_label(c));
    sljit_emit_op2(c, SLJIT_AND, HEADER, 0, ACC, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
    fail[(*nfail)++] = way_out(c, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, HEADER, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG));
    sljit_emit_op1(c, SLJIT_MOV_U8, ACC, 0, SLJIT_MEM1(ACC), -MISER_OBJECT_LOWTAG);
    fail[(*nfail)++] = way_out(c, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, ACC, 0, SLJIT_IMM, MISER_WIDETAG_SYMBOL));
    jump_to(c, next);
    match = sljit_emit_label(c);
    sljit_set_label(none, match);
    sljit_set_label(done, match);
}

/* The method in TMP, a fixnum, is a slot's reader or writer. B holds the method site. */
static void emit_access_slot(struct sljit_compiler *c, struct shared_labels *shared,
                             struct sljit_jump *fail[], size_t *nfail)
{
    struct sljit_jump *writer, *tail;
    struct sljit_label *done;

    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, TMP, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
    fail[(*nfail)++] = way_out(c, sljit_emit_jump(c, SLJIT_NOT_ZERO));
    sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, METHODS(argument[0]));
    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM2(FP, X), 0);
    /* Other instances have their slots elsewhere. */
    sljit_emit_op2(c, SLJIT_AND, A, 0, A, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
    sljit_emit_op1(c, SLJIT_MOV_U8, X, 0, WORD(A, 0));
    fail[(*nfail)++] = way_out(c, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, X, 0, SLJIT_IMM, MISER_WIDETAG_STANDARD_INSTANCE));
    sljit_emit_op1(c, SLJIT_MOV, A, 0, WORD(A, MISER_STANDARD_INSTANCE_SLOTS));
    /* Another thread may have given it fewer slots since its wrapper was read. */
    sljit_emit_op1(c, SLJIT_MOV, X, 0, SLJIT_MEM1(A), -MISER_OBJECT_LOWTAG);
    sljit_emit_op2(c, SLJIT_LSHR, X, 0, X, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
    sljit_emit_op2(c, SLJIT_SHL, X, 0, X, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
    fail[(*nfail)++] = way_out(c, sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, TMP, 0, X, 0));
    sljit_emit_op2(c, SLJIT_SHL, TMP, 0, TMP, 0, SLJIT_IMM, SLJIT_WORD_SHIFT - MISER_FIXNUM_TAG_BITS);
    sljit_emit_op2(c, SLJIT_ADD, X, 0, A, 0, TMP, 0);
    writer = sljit_emit_cmp(c, SLJIT_NOT_EQUAL | SLJIT_32, METHODS(writer), SLJIT_IMM, 0);
    fail[(*nfail)++] = way_out(c, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, METHODS(reader), SLJIT_IMM, 0));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM1(X), WORD_BYTES - MISER_OBJECT_LOWTAG);
    fail[(*nfail)++] = way_out(c, sljit_emit_cmp(c, SLJIT_EQUAL, ACC, 0, METHODS(unbound)));

    done = sljit_emit_label(c);
    sljit_emit_op1(c, SLJIT_MOV, NIL_REG, 0, SLJIT_IMM, to_signed(vm.nil));
    sljit_emit_op1(c, SLJIT_MOV, T_REG, 0, SLJIT_IMM, to_signed(vm.t));
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, SITE(resume));
    tail = sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0);
    sljit_emit_op1(c, SLJIT_MOV32, FIELD(mv_count), SLJIT_IMM, 1);
    sljit_emit_ijump(c, SLJIT_JUMP, A, 0);
    sljit_set_label(tail, shared->return_one);

    /* The new value is the first argument, and the object the second. */
    sljit_set_label(writer, sljit_emit_label(c));
    sljit_emit_op1(c, SLJIT_MOV_U32, A, 0, METHODS(argument[0]));
    sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, FP, 0);
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, WORD(A, -1));
    sljit_emit_op2(c, SLJIT_ADD, X, 0, X, 0, SLJIT_IMM, WORD_BYTES - MISER_OBJECT_LOWTAG);
    emit_slot_store(c, X);
    jump_to(c, done);
}

/* The site in B calls the generic function A, untagged in X. Find the method
 * in the cache, and leave its entry in A, its site in B, and the arguments to
 * add in place; or go to *DECLINED, with everything but A, X, and B as before,
 * to call the discriminating function; or, if the site knows another generic
 * function or none, to *UNKNOWN. A reader or writer needs no call at all. */
static void emit_find_method(struct sljit_compiler *c, struct shared_labels *shared,
                             struct sljit_label **declined, struct sljit_jump *unknown[2])
{
    struct sljit_jump *fail[56], *found[2 * METHOD_PROBES + 3], *any, *one = 0, *access, *plain, *none, *by_eql;
    struct sljit_label *loop, *label;
    size_t nfail = 0, nfound = 0, i;

    /* Load this once: another thread can give the site another one. */
    sljit_emit_op1(c, SLJIT_MOV_P, HEADER, 0, SITE(methods));
    unknown[0] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, A, 0, SLJIT_MEM1(HEADER),
                                offsetof(struct method_site, generic));
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, WORD(X, MISER_FUNCALLABLE_INSTANCE_FUNCTION));
    unknown[1] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_MEM1(HEADER),
                                offsetof(struct method_site, function));
    sljit_emit_op1(c, SLJIT_MOV_P, B, 0, HEADER, 0);

    by_eql = sljit_emit_cmp(c, SLJIT_NOT_EQUAL | SLJIT_32, METHODS(by_eql), SLJIT_IMM, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, TMP, 0, METHODS(cell));
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, WORD(TMP, 0));
    sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, METHODS(argument[0]));
    any = sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, X, 0, SLJIT_IMM, (sljit_s32)NO_ARGUMENT);
    for (i = 0; i < 2; i++) {
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM2(FP, X), 0);
        emit_wrapper(c, fail + nfail);
        nfail += 7;
        sljit_emit_op2(c, SLJIT_AND, A, 0, ACC, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
        fail[nfail++] = way_out(c, sljit_emit_cmp(c, SLJIT_NOT_EQUAL,
                                       WORD(A, MISER_STRUCTURE_INSTANCE_FIXED_WORDS +
                                                   MISER_WRAPPER_SUCCESSOR_SLOT), NIL_REG, 0));
        if (!i) {
            sljit_emit_op1(c, SLJIT_MOV, T_REG, 0, ACC, 0);
            sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, METHODS(argument[1]));
            one = sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, X, 0, SLJIT_IMM, (sljit_s32)NO_ARGUMENT);
        }
    }
    for (i = 2; i--;) {
        emit_probe(c, (int)i, fail, &nfail, found, &nfound);
        if (i) {
            sljit_set_label(one, sljit_emit_label(c));
        }
    }

    /* Finding an EQL specializer takes a loop, which C does as well. */
    sljit_set_label(by_eql, sljit_emit_label(c));
    sljit_emit_op1(c, SLJIT_MOV, T_REG, 0, B, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, B, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, B, 0, FP, 0);
    CALL(c, SLJIT_ARGS2(W, P, P), find_by_eql);
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, A, 0);
    sljit_emit_op1(c, SLJIT_MOV, B, 0, T_REG, 0);
    found[nfound++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, 0);
    fail[nfail++] = way_out(c, sljit_emit_jump(c, SLJIT_JUMP));

    /* Without a class to dispatch on there can be only one entry. */
    sljit_set_label(any, sljit_emit_label(c));
    sljit_emit_op2(c, SLJIT_AND, X, 0, TMP, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
    fail[nfail++] = way_out(c, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, X, 0, SLJIT_IMM, MISER_CONS_LOWTAG));

    label = sljit_emit_label(c);
    for (i = 0; i < nfound; i++) {
        sljit_set_label(found[i], label);
    }
    /* (entry . context), (entry keys . context), a location, or a function. */
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_MEM1(TMP), WORD_BYTES - MISER_CONS_LOWTAG);
    sljit_emit_op2(c, SLJIT_AND, X, 0, TMP, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
    access = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, X, 0, SLJIT_IMM, MISER_CONS_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM1(TMP), -MISER_CONS_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_MEM1(TMP), WORD_BYTES - MISER_CONS_LOWTAG);
    /* What is above the arguments is free, if there is any room. */
    sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, METHODS(added));
    sljit_emit_op2(c, SLJIT_ADD, X, 0, X, 0, FP, 0);
    sljit_emit_op1(c, SLJIT_MOV_U32, ACC, 0, METHODS(further));
    sljit_emit_op2(c, SLJIT_ADD, NIL_REG, 0, X, 0, ACC, 0);
    sljit_emit_op2(c, SLJIT_ADD, ACC, 0, NIL_REG, 0, SLJIT_IMM, 3 * WORD_BYTES);
    fail[nfail++] = way_out(c, sljit_emit_cmp(c, SLJIT_GREATER, ACC, 0, FIELD(regs.fast)));
    plain = sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, METHODS(keys), SLJIT_IMM, 0);
    sljit_emit_op1(c, SLJIT_MOV, T_REG, 0, SLJIT_MEM1(TMP), -MISER_CONS_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_MEM1(TMP), WORD_BYTES - MISER_CONS_LOWTAG);
    none = sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, X, 0, NIL_REG, 0);
    emit_check_names(c, fail, &nfail);
    sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, METHODS(added));
    sljit_emit_op2(c, SLJIT_ADD, X, 0, X, 0, FP, 0);
    /* Move the further arguments up, from the last to the first. */
    loop = sljit_emit_label(c);
    sljit_emit_op2(c, SLJIT_SUB, NIL_REG, 0, NIL_REG, 0, SLJIT_IMM, WORD_BYTES);
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, WORD(NIL_REG, 0));
    sljit_emit_op1(c, SLJIT_MOV, WORD(NIL_REG, 3), ACC, 0);
    sljit_set_label(sljit_emit_cmp(c, SLJIT_GREATER, NIL_REG, 0, X, 0), loop);

    label = sljit_emit_label(c);
    sljit_set_label(plain, label);
    sljit_set_label(none, label);
    /* The context is (generic-function method . next-methods). */
    sljit_emit_op1(c, SLJIT_MOV, WORD(X, 2), TMP, 0);
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_MEM1(TMP), WORD_BYTES - MISER_CONS_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM1(TMP), -MISER_CONS_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, WORD(X, 1), ACC, 0);
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM1(TMP), WORD_BYTES - MISER_CONS_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, WORD(X, 0), ACC, 0);
    sljit_emit_op1(c, SLJIT_MOV, NIL_REG, 0, SLJIT_IMM, to_signed(vm.nil));
    sljit_emit_op1(c, SLJIT_MOV, T_REG, 0, SLJIT_IMM, to_signed(vm.t));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, NIL_REG, 0);
    jump_to(c, shared->call);

    sljit_set_label(access, sljit_emit_label(c));
    emit_access_slot(c, shared, fail, &nfail);

    *declined = sljit_emit_label(c);
    for (i = 0; i < nfail; i++) {
        sljit_set_label(fail[i], *declined);
    }
    sljit_emit_op1(c, SLJIT_MOV, NIL_REG, 0, SLJIT_IMM, to_signed(vm.nil));
    sljit_emit_op1(c, SLJIT_MOV, T_REG, 0, SLJIT_IMM, to_signed(vm.t));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, NIL_REG, 0);
    sljit_emit_op1(c, SLJIT_MOV, A, 0, METHODS(generic));
    sljit_emit_op2(c, SLJIT_AND, X, 0, A, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
    sljit_emit_op1(c, SLJIT_MOV_P, B, 0, METHODS(base));
}

/* A call from the site in B, of its global function or of the value in A.
 * Change nothing before it is certain to go ahead. */
static void emit_shared_call(struct sljit_compiler *c, struct shared_labels *shared)
{
    struct sljit_jump *other, *closure, *instance, *symbol, *slow[8], *extra, *failed, *unknown[2];
    struct sljit_label *after_sym, *after_inst, *hit, *label, *declined;
    size_t i;

    shared->call_global = sljit_emit_label(c);
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, SITE(function));
    sljit_emit_op1(c, SLJIT_MOV, A, 0, WORD(A, 0));
    shared->call = sljit_emit_label(c);
    sljit_emit_op1(c, SLJIT_MOV_P, TMP, 0, SITE(target));
    other = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, A, 0, TARGET(callee));
    hit = sljit_emit_label(c);
    slow[0] = way_out(c, poll(c));
    /* The new frame goes over the arguments. A tail call needs less. */
    sljit_emit_op1(c, SLJIT_MOV_U32, HEADER, 0, SITE(first));
    sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, HEADER, 0, FP, 0);
    sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, TARGET(frame));
    sljit_emit_op2(c, SLJIT_ADD, X, 0, X, 0, HEADER, 0);
    slow[1] = way_out(c, sljit_emit_cmp(c, SLJIT_GREATER, X, 0, FIELD(regs.fast)));

    emit_enter_callee(c, offsetof(struct native_code, entry),
                      offsetof(struct native_code, tail_entry));

    /* Any closure over the same code will do. A generic function and a
     * symbol stand for the function that they hold now. */
    sljit_set_label(other, sljit_emit_label(c));
    sljit_emit_op2(c, SLJIT_AND, HEADER, 0, A, 0, SLJIT_IMM, 3);
    slow[2] = way_out(c, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, HEADER, 0, SLJIT_IMM, 3));
    sljit_emit_op2(c, SLJIT_AND, X, 0, A, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
    sljit_emit_op1(c, SLJIT_MOV_U8, HEADER, 0, WORD(X, 0));
    symbol = sljit_emit_cmp(c, SLJIT_EQUAL, HEADER, 0, SLJIT_IMM, MISER_WIDETAG_SYMBOL);
    after_sym = sljit_emit_label(c);
    instance = sljit_emit_cmp(c, SLJIT_EQUAL, HEADER, 0, SLJIT_IMM, MISER_WIDETAG_FUNCALLABLE_INSTANCE);
    after_inst = sljit_emit_label(c);
    closure = sljit_emit_cmp(c, SLJIT_EQUAL, HEADER, 0, SLJIT_IMM, MISER_WIDETAG_CLOSURE);
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, A, 0);

    /* The site has seen another callee, or none. Try the table. */
    label = sljit_emit_label(c);
    sljit_emit_op2(c, SLJIT_LSHR, X, 0, HEADER, 0, SLJIT_IMM, CALLEE_MIX);
    sljit_emit_op2(c, SLJIT_XOR, X, 0, X, 0, HEADER, 0);
    sljit_emit_op2(c, SLJIT_LSHR, X, 0, X, 0, SLJIT_IMM, CALLEE_SHIFT);
    sljit_emit_op2(c, SLJIT_AND, X, 0, X, 0, SLJIT_IMM, CALLEE_MASK);
    sljit_emit_op2(c, SLJIT_ADD, X, 0, X, 0, TH, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, TMP, 0, SLJIT_MEM1(X), offsetof(struct thread, jit_callees));
    slow[3] = way_out(c, sljit_emit_cmp(c, SLJIT_EQUAL, TMP, 0, SLJIT_IMM, 0));
    slow[4] = way_out(c, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, HEADER, 0, TARGET(callee)));
    sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, SITE(count));
    sljit_emit_op2(c, SLJIT_SUB32, X, 0, X, 0, TARGET(arity));
    extra = sljit_emit_cmp(c, SLJIT_GREATER | SLJIT_32, X, 0, TARGET(optional));
    sljit_emit_op1(c, SLJIT_MOV_P, X, 0, SLJIT_IMM, to_signed((uintptr_t)&no_code));
    sljit_set_label(sljit_emit_cmp(c, SLJIT_NOT_EQUAL, X, 0, SITE(target)), hit);
    sljit_emit_op1(c, SLJIT_MOV_P, SITE(target), TMP, 0);
    jump_to(c, hit);

    sljit_set_label(closure, sljit_emit_label(c));
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, WORD(X, MISER_CLOSURE_TEMPLATE));
    sljit_set_label(sljit_emit_cmp(c, SLJIT_EQUAL, HEADER, 0, TARGET(callee)), hit);
    jump_to(c, label);
    sljit_set_label(symbol, sljit_emit_label(c));
    sljit_emit_op1(c, SLJIT_MOV, A, 0, WORD(X, MISER_SYMBOL_FUNCTION));
    sljit_set_label(sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, TARGET(callee)), hit);
    sljit_emit_op2(c, SLJIT_AND, HEADER, 0, A, 0, SLJIT_IMM, 3);
    slow[5] = way_out(c, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, HEADER, 0, SLJIT_IMM, 3));
    sljit_emit_op2(c, SLJIT_AND, X, 0, A, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
    sljit_emit_op1(c, SLJIT_MOV_U8, HEADER, 0, WORD(X, 0));
    jump_to(c, after_sym);
    sljit_set_label(instance, sljit_emit_label(c));
    emit_find_method(c, shared, &declined, unknown);
    label = sljit_emit_label(c);
    sljit_emit_op1(c, SLJIT_MOV, A, 0, WORD(X, MISER_FUNCALLABLE_INSTANCE_FUNCTION));
    sljit_emit_op1(c, SLJIT_MOV_P, TMP, 0, SITE(target));
    sljit_set_label(sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, TARGET(callee)), hit);
    sljit_emit_op2(c, SLJIT_AND, HEADER, 0, A, 0, SLJIT_IMM, 3);
    slow[6] = way_out(c, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, HEADER, 0, SLJIT_IMM, 3));
    sljit_emit_op2(c, SLJIT_AND, X, 0, A, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
    sljit_emit_op1(c, SLJIT_MOV_U8, HEADER, 0, WORD(X, 0));
    jump_to(c, after_inst);
    sljit_set_label(unknown[0], sljit_emit_label(c));
    sljit_set_label(unknown[1], sljit_emit_label(c));
    sljit_emit_op1(c, SLJIT_MOV_P, TMP, 0, SLJIT_IMM, to_signed((uintptr_t)&refused_methods));
    sljit_set_label(sljit_emit_cmp(c, SLJIT_EQUAL, HEADER, 0, TMP, 0), label);
    slow[7] = sljit_emit_jump(c, SLJIT_JUMP);

    sljit_set_label(extra, sljit_emit_label(c));
    emit_extra_arguments(c, &label);
    for (i = 0; i < sizeof slow / sizeof *slow; i++) {
        sljit_set_label(slow[i], label);
    }
    sljit_emit_op1(c, SLJIT_MOV_U32, FIELD(jit_head), HEAD, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, ACC, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, HEADER, 0, FP, 0);
    CALL(c, SLJIT_ARGS4(W, P, P, W, P), make_call);
    failed = sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0);
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));   /* only matters after arithmetic */
    sljit_emit_op1(c, SLJIT_MOV_P, FP, 0, FIELD(fp));
    sljit_emit_op1(c, SLJIT_MOV_U32, HEAD, 0, FIELD(jit_head));
    sljit_emit_ijump(c, SLJIT_JUMP, A, 0);
    sljit_set_label(failed, sljit_emit_label(c));
    sljit_emit_return(c, SLJIT_MOV_P, FIELD(pc));
}

/* A return with one value, or with those that are already set. */
static void emit_shared_return(struct sljit_compiler *c, struct shared_labels *shared)
{
    static const unsigned char return_values[] = {MISER_OP_RETURN_MV};
    struct sljit_jump *interpreted;

    shared->return_one = sljit_emit_label(c);
    sljit_emit_op1(c, SLJIT_MOV32, FIELD(mv_count), SLJIT_IMM, 1);
    shared->return_values = sljit_emit_label(c);
    sljit_emit_op2(c, SLJIT_ADD, X, 0, TH, 0, HEAD, 0);
    interpreted = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, RETURN(fp), FP, 0);
    sljit_emit_op2(c, SLJIT_SUB, HEAD, 0, HEAD, 0, SLJIT_IMM, sizeof(struct jit_return));
    sljit_emit_op2(c, SLJIT_AND, HEAD, 0, HEAD, 0, SLJIT_IMM, RETURN_MASK);
    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(MISER_FRAME_CALLER_FUNCTION));
    sljit_emit_op1(c, SLJIT_MOV, FIELD(fn), A, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, FP, 0, RETURN(caller_fp));
    sljit_emit_ijump(c, SLJIT_JUMP, RETURN(address));

    /* Native code did not call this frame, or called too many since. The
     * interpreter only needs an instruction that returns these values. */
    sljit_set_label(interpreted, sljit_emit_label(c));
    sljit_emit_op1(c, SLJIT_MOV, FIELD(acc), ACC, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, FIELD(fp), FP, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, FIELD(sp), FP, 0);
    sljit_emit_op1(c, SLJIT_MOV_U32, FIELD(jit_head), HEAD, 0);
    sljit_emit_return(c, SLJIT_MOV_P, SLJIT_IMM, to_signed((uintptr_t)return_values));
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

/* As in is_headered, both object (011) and function (111) pointers
 * have a header. Strip all three tag bits before addressing its words. */
static void header_address(struct builder *b, int reg)
{
    check_tag(b, reg, 3, 3);
    sljit_emit_op2(b->c, SLJIT_AND, A, 0, reg, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
}

static void check_object(struct builder *b, unsigned widetag)
{
    check_tag(b, ACC, MISER_LOWTAG_MASK, MISER_OBJECT_LOWTAG);
    sljit_emit_op1(b->c, SLJIT_MOV, A, 0, SLJIT_MEM1(ACC), -MISER_OBJECT_LOWTAG);
    check_tag(b, A, MISER_HEADER_WIDETAG_MASK, widetag);
}

/* Compare A and B and put a Lisp boolean in ACC. SLJIT's condition
 * pairs share a flag, selected by the even member of the pair. */
static void compare(struct sljit_compiler *c, int condition)
{
    int flag = condition == SLJIT_EQUAL ? SLJIT_SET_Z : SLJIT_SET(condition & ~1);

    sljit_emit_op2u(c, SLJIT_SUB | flag, A, 0, B, 0);
    sljit_emit_select(c, condition, ACC, T_REG, 0, NIL_REG);
}

/* A failed predicate is a normal result, not an exit. Test the lowtag
 * before accessing a header, even when the sampled value has one. */
static void type_test(struct sljit_compiler *c, unsigned class)
{
    struct sljit_jump *done = NULL, *extra = NULL;
    unsigned tag = class_widetag(class);

    if (class == MISER_CLASS_INTEGER) {
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, T_REG, 0);
        sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, A, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
        extra = sljit_emit_jump(c, SLJIT_ZERO);
        tag = MISER_WIDETAG_BIGNUM;
    }
    if (tag) {
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, NIL_REG, 0);
        sljit_emit_op2(c, SLJIT_AND, TMP, 0, A, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
        done = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
        sljit_emit_op2(c, SLJIT_AND, A, 0, SLJIT_MEM1(A), -MISER_OBJECT_LOWTAG,
                       SLJIT_IMM, MISER_HEADER_WIDETAG_MASK);
    } else if (class == MISER_CLASS_NUMBER) {
        struct sljit_jump *imm, *not_obj;
        struct sljit_label *end;

        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, T_REG, 0);
        sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, A, 0, SLJIT_IMM, 1);
        done = sljit_emit_jump(c, SLJIT_ZERO);
        sljit_emit_op2(c, SLJIT_AND, TMP, 0, A, 0, SLJIT_IMM, MISER_IMMEDIATE_SUBTAG_MASK);
        imm = sljit_emit_cmp(c, SLJIT_EQUAL, TMP, 0, SLJIT_IMM, MISER_SINGLE_FLOAT_SUBTAG);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, NIL_REG, 0);
        sljit_emit_op2(c, SLJIT_AND, TMP, 0, A, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
        not_obj = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
        sljit_emit_op2(c, SLJIT_AND, A, 0, SLJIT_MEM1(A), -MISER_OBJECT_LOWTAG,
                       SLJIT_IMM, MISER_HEADER_WIDETAG_MASK);
        sljit_emit_op2(c, SLJIT_SUB, A, 0, A, 0, SLJIT_IMM, MISER_WIDETAG_DOUBLE_FLOAT);
        sljit_emit_op2u(c, SLJIT_SUB | SLJIT_SET_LESS_EQUAL, A, 0, SLJIT_IMM,
                        MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT - MISER_WIDETAG_DOUBLE_FLOAT);
        sljit_emit_select(c, SLJIT_LESS_EQUAL, ACC, T_REG, 0, NIL_REG);
        end = sljit_emit_label(c);
        sljit_set_label(done, end);
        sljit_set_label(imm, end);
        sljit_set_label(not_obj, end);
        return;
    } else if (class == MISER_CLASS_NULL) {
        sljit_emit_op2u(c, SLJIT_SUB | SLJIT_SET_Z, A, 0, NIL_REG, 0);
        sljit_emit_select(c, SLJIT_EQUAL, ACC, T_REG, 0, NIL_REG);
        return;
    } else if (class == MISER_CLASS_HEADERED) {
        sljit_emit_op2(c, SLJIT_AND, A, 0, A, 0, SLJIT_IMM, 3);
        tag = 3;
    } else if (class == MISER_CLASS_LIST || class == MISER_CLASS_CONS ||
               class == MISER_CLASS_FUNCTION) {
        if (class == MISER_CLASS_LIST) {
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, T_REG, 0);
            done = sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, NIL_REG, 0);
        }
        sljit_emit_op2(c, SLJIT_AND, A, 0, A, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
        tag = class == MISER_CLASS_FUNCTION ? MISER_FUNCTION_LOWTAG : MISER_CONS_LOWTAG;
    } else if (class == MISER_CLASS_CHARACTER || class == MISER_CLASS_SINGLE_FLOAT) {
        sljit_emit_op2(c, SLJIT_AND, A, 0, A, 0, SLJIT_IMM, MISER_IMMEDIATE_SUBTAG_MASK);
        tag = class == MISER_CLASS_CHARACTER ? MISER_CHARACTER_SUBTAG : MISER_SINGLE_FLOAT_SUBTAG;
    } else if (class == MISER_CLASS_FIXNUM || unsigned_byte_mask(class)) {
        sljit_sw mask = class == MISER_CLASS_FIXNUM ? MISER_FIXNUM_TAG_MASK
                                                    : to_signed(~unsigned_byte_mask(class));

        sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, A, 0, SLJIT_IMM, mask);
        sljit_emit_select(c, SLJIT_ZERO, ACC, T_REG, 0, NIL_REG);
        return;
    } else {
        sljit_emit_op1(c, SLJIT_MOV32, B, 0, SLJIT_IMM, class);
        CALL(c, SLJIT_ARGS2(W, W, 32), jit_typep);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
        return;
    }
    sljit_emit_op2u(c, SLJIT_SUB | SLJIT_SET_Z, A, 0, SLJIT_IMM, tag);
    sljit_emit_select(c, SLJIT_EQUAL, ACC, T_REG, 0, NIL_REG);
    if (done || extra) {
        struct sljit_label *end = sljit_emit_label(c);

        if (done) {
            sljit_set_label(done, end);
        }
        if (extra) {
            sljit_set_label(extra, end);
        }
    }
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
    columns = word_load_acquire(&p[MISER_ARRAY_HEADER_FIXED_WORDS + 1]);
    if (row >= word_load_acquire(&p[MISER_ARRAY_HEADER_FIXED_WORDS]) || column >= columns) {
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
static void emit_lisp_call(struct builder *b, unsigned op, const unsigned *p, const value *k,
                           int tail)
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

    if (op == MISER_OP_CALL_GLOBAL || op == MISER_OP_TAIL_CALL_GLOBAL) {
        if (is_type(k[r], MISER_WIDETAG_SYMBOL)) {
            slot = &obj(k[r])[MISER_SYMBOL_FUNCTION];
            f = word_load(slot);
        }
    } else if (b->sample && r < b->sampled) {
        f = b->sample[r];
    } else if (reg_tag(b, r) == TAG_SELF || (tail && reg_tag(b, r) == TAG_CELL)) {
        f = b->self;
    }
    recursive = tail && b->self && f == b->self && p[2] == b->start[-1];
    kind = recursive ? NO_LEAF : recognize_leaf(f, p[2], &path);
    if (!recursive && kind == NO_LEAF) {
        emit_call(b, tail);
        return;
    }
    if (slot) {
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)slot);
    } else {
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(r));
    }
    if (recursive) {
        struct sljit_jump *not_self = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, A, 0, FIELD(fn));

        guard(b, poll(c));
        sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, FP, 0, SLJIT_IMM, first * WORD_BYTES);
        jump_to(c, b->tail_entry);
        sljit_set_label(not_self, sljit_emit_label(c));
        emit_call(b, tail);
        return;
    }
    miss[nmiss++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, A, 0, SLJIT_IMM, to_signed(f));
    for (i = 0; i < path.ntests; i++) {
        if (kind != LEAF_TEST || i != path.test) {
            miss[nmiss++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, SLOT(first + path.nil[i]), NIL_REG, 0);
        }
    }
    guard(b, poll(c));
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
    emit_call(b, tail);
    if (finish) {
        sljit_set_label(finish, sljit_emit_label(c));
    }
}

/* Return the jump taken on overflow, with ACC unchanged. */
static struct sljit_jump *overflow_arithmetic(struct builder *b, int op, int rhs, sljit_sw arg)
{
    struct sljit_jump *overflow;

    sljit_emit_op2(b->c, op | SLJIT_SET_OVERFLOW, TMP, 0, A, 0, rhs, arg);
    overflow = sljit_emit_jump(b->c, SLJIT_OVERFLOW);
    sljit_emit_op1(b->c, SLJIT_MOV, ACC, 0, TMP, 0);
    return overflow;
}

static void checked_arithmetic(struct builder *b, int op, int rhs, sljit_sw arg)
{
    guard(b, overflow_arithmetic(b, op, rhs, arg));
}

/* Call native_integer for the operands in the slot and ACC. */
static void emit_integer(struct builder *b, unsigned op, unsigned slot)
{
    struct sljit_compiler *c = b->c;

    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
    sljit_emit_op1(c, SLJIT_MOV32, B, 0, SLJIT_IMM, (sljit_sw)(op | slot << 8));
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, ACC, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, HEADER, 0, FP, 0);
    CALL(c, SLJIT_ARGS4(32, P, 32, W, P), native_integer);
    guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));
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

/* TMP holds the bits of a known immediate double. */
static void pack_double(struct sljit_compiler *c, struct sljit_jump *zero)
{
    struct sljit_jump *done;

    sljit_emit_op2(c, SLJIT_ROTL, TMP, 0, TMP, 0, SLJIT_IMM, MISER_FLONUM_ROTATION);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, TMP, 0, SLJIT_IMM, ~MISER_FIXNUM_TAG_MASK);
    sljit_emit_op2(c, SLJIT_OR, ACC, 0, TMP, 0, SLJIT_IMM, MISER_FLONUM_TAG);
    done = sljit_emit_jump(c, SLJIT_JUMP);
    sljit_set_label(zero, sljit_emit_label(c));
    sljit_emit_op2(c, SLJIT_LSHR, TMP, 0, TMP, 0, SLJIT_IMM, 61);
    sljit_emit_op2(c, SLJIT_OR, ACC, 0, TMP, 0, SLJIT_IMM, to_signed(MISER_FLONUM_POSITIVE_ZERO));
    sljit_set_label(done, sljit_emit_label(c));
}

static void double_result(struct builder *b, int freg, int pack)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *zero;

    sljit_emit_fcopy(c, SLJIT_COPY_FROM_F64, freg, TMP);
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
    pack_double(c, zero);
}

static void pack_single(struct sljit_compiler *c)
{
    sljit_emit_op1(c, SLJIT_MOV_U32, TMP, 0, TMP, 0);
    sljit_emit_op2(c, SLJIT_SHL, TMP, 0, TMP, 0, SLJIT_IMM, MISER_IMMEDIATE_PAYLOAD_SHIFT);
    sljit_emit_op2(c, SLJIT_OR, ACC, 0, TMP, 0, SLJIT_IMM, MISER_SINGLE_FLOAT_SUBTAG);
}

static void single_result(struct builder *b, int freg, int pack)
{
    struct sljit_compiler *c = b->c;

    sljit_emit_fcopy(c, SLJIT_COPY32_FROM_F32, freg, TMP);
    sljit_emit_op2(c, SLJIT_AND32, HEADER, 0, TMP, 0, SLJIT_IMM, 0x7f800000);
    guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, HEADER, 0, SLJIT_IMM, 0x7f800000));
    if (pack) {
        pack_single(c);
    }
}

static int float_op(unsigned op)
{
    return op == MISER_OP_SUB ? SLJIT_SUB_F64 : op == MISER_OP_MUL ? SLJIT_MUL_F64 : SLJIT_ADD_F64;
}

static void float_arithmetic(struct builder *b, int op, struct sljit_jump *overflow)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *other, *done, *generic, *mixed, *single_done;

    sljit_emit_op2(c, SLJIT_AND, TMP, 0, A, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
    other = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_FLONUM_TAG);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, B, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
    generic = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_FLONUM_TAG);
    unpack_double(c, A, SLJIT_FR0);
    unpack_double(c, B, SLJIT_FR1);
    sljit_emit_fop2(c, op, SLJIT_FR0, 0, SLJIT_FR0, 0, SLJIT_FR1, 0);
    double_result(b, SLJIT_FR0, 1);
    done = sljit_emit_jump(c, SLJIT_JUMP);

    sljit_set_label(other, sljit_emit_label(c));
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, A, 0, SLJIT_IMM, MISER_IMMEDIATE_SUBTAG_MASK);
    other = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_SINGLE_FLOAT_SUBTAG);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, B, 0, SLJIT_IMM, MISER_IMMEDIATE_SUBTAG_MASK);
    mixed = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_SINGLE_FLOAT_SUBTAG);
    sljit_emit_op2(c, SLJIT_LSHR, A, 0, A, 0, SLJIT_IMM, MISER_IMMEDIATE_PAYLOAD_SHIFT);
    sljit_emit_op2(c, SLJIT_LSHR, B, 0, B, 0, SLJIT_IMM, MISER_IMMEDIATE_PAYLOAD_SHIFT);
    sljit_emit_fcopy(c, SLJIT_COPY32_TO_F32, SLJIT_FR0, A);
    sljit_emit_fcopy(c, SLJIT_COPY32_TO_F32, SLJIT_FR1, B);
    sljit_emit_fop2(c, op | SLJIT_32, SLJIT_FR0, 0, SLJIT_FR0, 0, SLJIT_FR1, 0);
    single_result(b, SLJIT_FR0, 1);
    single_done = sljit_emit_jump(c, SLJIT_JUMP);

    /* Any other pair, even if the shortcut can take it, depends on the
     * current generic handler. */
    sljit_set_label(other, sljit_emit_label(c));
    sljit_set_label(generic, sljit_emit_label(c));
    sljit_set_label(mixed, sljit_emit_label(c));
    sljit_set_label(overflow, sljit_emit_label(c));
    if (b->loop) {
        /* The handler is a call. */
        guard(b, sljit_emit_jump(c, SLJIT_JUMP));
    } else {
        emit_call(b, 0);
    }
    sljit_set_label(done, sljit_emit_label(c));
    sljit_set_label(single_done, sljit_emit_label(c));
}

/* A left shift fits if shifting back restores the tagged operand. A
 * right shift must clear the bits shifted into the tag. Never let the
 * hardware reduce an out-of-range shift count modulo the word size. */
static void shift_fixnum(struct builder *b, unsigned slot)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *right, *done, *miss[3], *shifted;
    struct sljit_label *slow;
    size_t i;

    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(slot));
    sljit_emit_op2(c, SLJIT_OR, TMP, 0, A, 0, ACC, 0);
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, TMP, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
    miss[0] = sljit_emit_jump(c, SLJIT_NOT_ZERO);
    sljit_emit_op2(c, SLJIT_ASHR, B, 0, ACC, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
    right = sljit_emit_cmp(c, SLJIT_SIG_LESS, B, 0, SLJIT_IMM, 0);
    miss[1] = sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, B, 0, SLJIT_IMM, 64);
    sljit_emit_op2(c, SLJIT_SHL, TMP, 0, A, 0, B, 0);
    sljit_emit_op2(c, SLJIT_ASHR, HEADER, 0, TMP, 0, B, 0);
    miss[2] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, HEADER, 0, A, 0);
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, TMP, 0);
    done = sljit_emit_jump(c, SLJIT_JUMP);

    sljit_set_label(right, sljit_emit_label(c));
    sljit_emit_op2(c, SLJIT_SUB, B, 0, SLJIT_IMM, 0, B, 0);
    sljit_emit_op2u(c, SLJIT_SUB | SLJIT_SET(SLJIT_GREATER), B, 0, SLJIT_IMM, 63);
    sljit_emit_select(c, SLJIT_GREATER, B, SLJIT_IMM, 63, B);
    sljit_emit_op2(c, SLJIT_ASHR, A, 0, A, 0, B, 0);
    sljit_emit_op2(c, SLJIT_AND, ACC, 0, A, 0, SLJIT_IMM, ~MISER_FIXNUM_TAG_MASK);
    if (b->loop) {
        for (i = 0; i < 3; i++) {
            guard(b, miss[i]);
        }
        sljit_set_label(done, sljit_emit_label(c));
        return;
    }
    shifted = sljit_emit_jump(c, SLJIT_JUMP);
    slow = sljit_emit_label(c);
    for (i = 0; i < 3; i++) {
        sljit_set_label(miss[i], slow);
    }
    emit_integer(b, MISER_OP_ASH, slot);
    sljit_set_label(done, sljit_emit_label(c));
    sljit_set_label(shifted, sljit_emit_label(c));
}

static void binary(struct builder *b, unsigned op, unsigned slot)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *other, *done, *overflow = NULL;

    sljit_emit_op2(c, SLJIT_OR, TMP, 0, A, 0, B, 0);
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, TMP, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
    other = sljit_emit_jump(c, SLJIT_NOT_ZERO);
    switch (op) {
    case MISER_OP_LD_ADD_FX:
    case MISER_OP_ADD_FX:
    case MISER_OP_LD_ADD:
    case MISER_OP_ADD:
        overflow = overflow_arithmetic(b, SLJIT_ADD, B, 0);
        break;
    case MISER_OP_SUB_FX:
    case MISER_OP_SUB:
        overflow = overflow_arithmetic(b, SLJIT_SUB, B, 0);
        break;
    case MISER_OP_MUL_FX:
    case MISER_OP_MUL:
        /* Untag just one factor: signed word overflow is then exactly
         * fixnum overflow. */
        sljit_emit_op2(c, SLJIT_ASHR, A, 0, A, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
        overflow = overflow_arithmetic(b, SLJIT_MUL, B, 0);
        break;
    case MISER_OP_LOGAND:
    case MISER_OP_LOGIOR:
    case MISER_OP_LOGXOR:
        sljit_emit_op2(c, op == MISER_OP_LOGAND ? SLJIT_AND
                          : op == MISER_OP_LOGIOR ? SLJIT_OR : SLJIT_XOR, ACC, 0, A, 0, B, 0);
        break;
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
    if ((op >= MISER_OP_ADD_FX && op <= MISER_OP_LD_ADD_FX) ||
        (b->loop && (op == MISER_OP_LOGAND || op == MISER_OP_LOGIOR || op == MISER_OP_LOGXOR))) {
        guard(b, other);
        if (overflow) {
            guard(b, overflow);
        }
        return;
    }
    done = sljit_emit_jump(c, SLJIT_JUMP);
    sljit_set_label(other, sljit_emit_label(c));
    if (op == MISER_OP_ADD || op == MISER_OP_LD_ADD || op == MISER_OP_SUB || op == MISER_OP_MUL) {
        float_arithmetic(b, float_op(op), overflow);
    } else if (op == MISER_OP_LOGAND || op == MISER_OP_LOGIOR || op == MISER_OP_LOGXOR) {
        emit_integer(b, op, slot);
    } else {
        sljit_emit_op1(c, SLJIT_MOV32, TMP, 0, SLJIT_IMM, op);
        keep_floats(b, 0);
        CALL(c, SLJIT_ARGS3(W, W, W, 32), number_compare);
        keep_floats(b, 1);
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

static void emit_acquire_fence(struct sljit_compiler *c)
{
#if SLJIT_CONFIG_ARM_64
    /* DMB ISHLD: order preceding loads before later memory accesses. */
    uint32_t dmb_ishld = 0xD50339BFu;

    sljit_emit_op_custom(c, &dmb_ishld, sizeof dmb_ishld);
#else
    (void)c;
#endif
}

static void emit_release_fence(struct sljit_compiler *c)
{
#if SLJIT_CONFIG_ARM_64
    /* DMB ISH: order preceding accesses before a publishing store. */
    uint32_t dmb_ish = 0xD5033BBFu;

    sljit_emit_op_custom(c, &dmb_ish, sizeof dmb_ish);
#else
    (void)c;
#endif
}

/* Check the current layout on each read: a store can move the bytes to
 * a buffer. Leave the original index in ACC until every guard succeeds. */
static unsigned string_read(struct builder *b, unsigned slot, unsigned next)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *other, *retry, *done;
    struct sljit_label *slow;

    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(slot));
    check_tag(b, A, MISER_LOWTAG_MASK, MISER_OBJECT_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(A), -MISER_OBJECT_LOWTAG);
    check_tag(b, HEADER, MISER_HEADER_WIDETAG_MASK, MISER_WIDETAG_STRING);
    check_fixnum(b, ACC);
    sljit_emit_op2(c, SLJIT_LSHR, B, 0, ACC, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
    sljit_emit_op2(c, SLJIT_LSHR, TMP, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
    guard(b, sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, B, 0, TMP, 0));
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, HEADER, 0, SLJIT_IMM,
                   HEADER_FLAG(MISER_FLAG_ASCII) | HEADER_FLAG(MISER_FLAG_INDIRECT));
    other = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, HEADER_FLAG(MISER_FLAG_ASCII));
    sljit_emit_op2(c, SLJIT_ADD, TMP, 0, A, 0, SLJIT_IMM, WORD_BYTES - MISER_OBJECT_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV_U8, TMP, 0, SLJIT_MEM2(TMP, B), 0);
    emit_acquire_fence(c);
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(A), -MISER_OBJECT_LOWTAG);
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, HEADER, 0, SLJIT_IMM,
                    HEADER_FLAG(MISER_FLAG_INDIRECT));
    retry = sljit_emit_jump(c, SLJIT_NOT_ZERO);
    sljit_emit_op1(c, SLJIT_MOV, A, 0, TMP, 0);
    done = sljit_emit_jump(c, SLJIT_JUMP);

    slow = sljit_emit_label(c);
    sljit_set_label(other, slow);
    sljit_set_label(retry, slow);
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, B, 0);
    sljit_emit_op1(c, SLJIT_MOV, B, 0, A, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
    CALL(c, SLJIT_ARGS3(32, P, W, W), string_char);
    sljit_emit_op1(c, SLJIT_MOV_U32, A, 0, A, 0);
    sljit_set_label(done, sljit_emit_label(c));
    if (next < b->bytes && b->start[next] == MISER_OP_CHAR_CODE) {
        sljit_emit_op2(c, SLJIT_SHL, ACC, 0, A, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
        return next + b->points[next].length;
    }
    sljit_emit_op2(c, SLJIT_SHL, ACC, 0, A, 0, SLJIT_IMM, MISER_IMMEDIATE_PAYLOAD_SHIFT);
    sljit_emit_op2(c, SLJIT_OR, ACC, 0, ACC, 0, SLJIT_IMM, MISER_CHARACTER_SUBTAG);
    return next;
}

/* B can hold the previous load or the result until the header checks
 * have finished using TMP. Leave ACC and the entire frame replayable. */
static void word_address(struct builder *b, unsigned vector, int index, unsigned tag, int save)
{
    struct sljit_compiler *c = b->c;

    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(vector));
    check_tag(b, A, MISER_LOWTAG_MASK, MISER_OBJECT_LOWTAG);
    load_length(b, MISER_OBJECT_LOWTAG, tag);
    if (save) {
        sljit_emit_op1(c, SLJIT_MOV, TMP, 0, B, 0);
    }
    if (index < 0) {
        sljit_emit_op1(c, SLJIT_MOV, B, 0, ACC, 0);
    } else {
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(index));
    }
    check_fixnum(b, B);
    vector_address(b);
}

static int word_vector_path(struct builder *b, unsigned op, const unsigned *p, unsigned next)
{
    struct sljit_compiler *c = b->c;
    struct word_map map;
    unsigned i;
    int sign, arithmetic;

    if (b->bytes - next <= WORD_MAP_BYTES || !decode_word_map(b->start + next, &map)) {
        return 0;
    }
    for (i = next; i < next + WORD_MAP_BYTES; i += b->points[i].length) {
        unsigned x[3], step = decode(b->start + i, x);

        if (!operands_fit(step, x, b->frame, 0)) {
            return 0;
        }
    }
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
    sljit_emit_op1(c, SLJIT_MOV32, B, 0, SLJIT_IMM, map.op);
    sljit_emit_op1(c, SLJIT_MOV_P, TMP, 0, FP, 0);
    CALL(c, SLJIT_ARGS3(32, P, 32, P), native_word_handler);
    guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));

    if (op == MISER_OP_LD_AREF1) {
        word_address(b, p[1], p[0], map.tag, 0);
    } else {
        word_address(b, p[0], -1, map.tag, 0);
    }
    sljit_emit_op1(c, SLJIT_MOV, B, 0, SLJIT_MEM2(A, B), 3);
    word_address(b, map.right, map.index, map.tag, 1);
    sljit_emit_op1(c, SLJIT_MOV, B, 0, SLJIT_MEM2(A, B), 3);

    sign = map.tag == MISER_WIDETAG_S64_VECTOR;
    if (map.op == MISER_OP_LOGAND || map.op == MISER_OP_LOGIOR || map.op == MISER_OP_LOGXOR) {
        arithmetic = map.op == MISER_OP_LOGAND ? SLJIT_AND : map.op == MISER_OP_LOGIOR ? SLJIT_OR : SLJIT_XOR;
        sljit_emit_op2(c, arithmetic, B, 0, TMP, 0, B, 0);
    } else if (!sign && map.op == MISER_OP_MUL) {
        /* LMUL leaves the low half in A and the high half in B. */
        sljit_emit_op1(c, SLJIT_MOV, A, 0, TMP, 0);
        sljit_emit_op0(c, SLJIT_LMUL_UW);
        guard(b, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, B, 0, SLJIT_IMM, 0));
        sljit_emit_op1(c, SLJIT_MOV, B, 0, A, 0);
    } else {
        arithmetic = map.op == MISER_OP_ADD ? SLJIT_ADD : map.op == MISER_OP_SUB ? SLJIT_SUB : SLJIT_MUL;
        sljit_emit_op2(c, arithmetic | (sign ? SLJIT_SET_OVERFLOW : 0), B, 0, TMP, 0, B, 0);
        if (sign) {
            guard(b, sljit_emit_jump(c, SLJIT_OVERFLOW));
        } else {
            guard(b, sljit_emit_cmp(c, map.op == MISER_OP_ADD ? SLJIT_LESS : SLJIT_GREATER,
                                    B, 0, TMP, 0));
        }
    }
    word_address(b, map.dest, map.dest_index, map.tag, 1);
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM2(A, B), 3, TMP, 0);
    sljit_emit_op1(c, SLJIT_MOV32, FIELD(mv_count), SLJIT_IMM, 1);
    return 1;
}

static void unpack_float(struct sljit_compiler *c, int word, int freg, int single)
{
    if (single) {
        sljit_emit_op2(c, SLJIT_LSHR, TMP, 0, word, 0, SLJIT_IMM, MISER_IMMEDIATE_PAYLOAD_SHIFT);
        sljit_emit_fcopy(c, SLJIT_COPY32_TO_F32, freg, TMP);
    } else {
        unpack_double(c, word, freg);
    }
}

static void float_input(struct builder *b, int word, int freg, int single)
{
    check_tag(b, word, single ? MISER_IMMEDIATE_SUBTAG_MASK : MISER_FIXNUM_TAG_MASK,
              single ? MISER_SINGLE_FLOAT_SUBTAG : MISER_FLONUM_TAG);
    unpack_float(b->c, word, freg, single);
}

static void float_slot(struct builder *b, unsigned slot, int freg, int single)
{
    sljit_emit_op1(b->c, SLJIT_MOV, A, 0, SLOT(slot));
    float_input(b, A, freg, single);
}

static void float_binary(struct sljit_compiler *c, unsigned op, int single, int right)
{
    sljit_emit_fop2(c, float_op(float_operation(op)) | (single ? SLJIT_32 : 0), SLJIT_FR0, 0,
                    right ? SLJIT_FR0 : SLJIT_FR1, 0, right ? SLJIT_FR1 : SLJIT_FR0, 0);
}

static int generic_float_step(unsigned op)
{
    return op == MISER_OP_ADD || op == MISER_OP_SUB || op == MISER_OP_MUL;
}

static int float_store(struct builder *b, unsigned pc)
{
    return pc < b->bytes && b->start[pc] == MISER_OP_SET_AREF1 &&
           b->start[pc + 1] < b->frame && b->start[pc + 2] < b->frame &&
           pc + b->points[pc].length < b->bytes && discards_acc(b->start[pc + b->points[pc].length]);
}

/* FR0 holds the intermediate. FR1 still holds slot LAST, or LAST is -1
 * after a vector load. No Lisp state changes until the final store or
 * pack, so every failed guard can restart at b->pc. */
static unsigned float_tail(struct builder *b, unsigned next, int single, int last)
{
    struct sljit_compiler *c = b->c;
    int vector = last < 0;

    while (next < b->bytes) {
        unsigned op = b->start[next];
        int reg;

        if (op == MISER_OP_CHECK_CLASS &&
            b->start[next + 1] == (single ? MISER_CLASS_SINGLE_FLOAT : MISER_CLASS_DOUBLE_FLOAT)) {
            next += b->points[next].length;
            continue;
        }
        if ((!float_step(op, single) && !(vector && generic_float_step(op))) ||
            b->start[next + 1] >= b->frame) {
            break;
        }
        reg = b->start[next + 1];
        /* Do not repeatedly exit on a mixed operation, e.g. multiplying
         * a complex signal by a real window. Leave it to generic dispatch. */
        if (generic_float_step(op) && b->sample && (size_t)reg < b->sampled &&
            (single ? !is_single_float(b->sample[reg]) : !is_flonum(b->sample[reg]))) {
            break;
        }
        if (!single) {
            /* A boxed operand would call the live arithmetic handler. */
            double_result(b, SLJIT_FR0, 0);
        } else if (last >= 0) {
            single_result(b, SLJIT_FR0, 0);
        }
        if (reg != last) {
            float_slot(b, (unsigned)reg, SLJIT_FR1, single);
            last = reg;
        }
        float_binary(c, op, single, register_on_right(op));
        next += b->points[next].length;
    }
    if (float_store(b, next)) {
        int tag = single ? MISER_WIDETAG_SINGLE_FLOAT_VECTOR : MISER_WIDETAG_DOUBLE_FLOAT_VECTOR;
        int move = single ? SLJIT_MOV_F32 : SLJIT_MOV_F64;

        if (single && last >= 0) {
            single_result(b, SLJIT_FR0, 0);
        }
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(b->start[next + 1]));
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(b->start[next + 2]));
        check_fixnum(b, B);
        check_tag(b, A, MISER_LOWTAG_MASK, MISER_OBJECT_LOWTAG);
        load_length(b, MISER_OBJECT_LOWTAG, tag);
        vector_address(b);
        sljit_emit_fop1(c, move, SLJIT_MEM2(A, B), single ? 2 : 3, SLJIT_FR0, 0);
        next += b->points[next].length;
    } else if (single) {
        single_result(b, SLJIT_FR0, 1);
    } else {
        double_result(b, SLJIT_FR0, 1);
    }
    return next;
}

static unsigned typed_float(struct builder *b, unsigned op, const unsigned *p, unsigned next)
{
    struct sljit_compiler *c = b->c;
    int single = op >= MISER_OP_ADD_F32;
    int reg = p[0], right = register_on_right(op);

    if (op == MISER_OP_AREF1_F32 || op == MISER_OP_AREF1_F64 ||
        op == MISER_OP_LD_AREF1_F32 || op == MISER_OP_LD_AREF1_F64) {
        if (op == MISER_OP_LD_AREF1_F32 || op == MISER_OP_LD_AREF1_F64) {
            sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(*p++));
        } else {
            sljit_emit_op1(c, SLJIT_MOV, B, 0, ACC, 0);
        }
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        check_fixnum(b, B);
        check_tag(b, A, MISER_LOWTAG_MASK, MISER_OBJECT_LOWTAG);
        load_length(b, MISER_OBJECT_LOWTAG, single ? MISER_WIDETAG_SINGLE_FLOAT_VECTOR
                                                   : MISER_WIDETAG_DOUBLE_FLOAT_VECTOR);
        vector_address(b);
        sljit_emit_fop1(c, single ? SLJIT_MOV_F32 : SLJIT_MOV_F64,
                        SLJIT_FR0, 0, SLJIT_MEM2(A, B), single ? 2 : 3);
        return float_tail(b, next, single, -1);
    }
    if (op == MISER_OP_LD_ADD_F32 || op == MISER_OP_LD_ADD_F64) {
        /* Leave the loaded (right) operand in FR1 for a repeated use. */
        float_slot(b, p[1], SLJIT_FR0, single);
        right = 1;
    } else {
        float_input(b, ACC, SLJIT_FR0, single);
    }
    float_slot(b, (unsigned)reg, SLJIT_FR1, single);
    float_binary(c, op, single, right);
    return float_tail(b, next, single, reg);
}

/* The untyped path still emits all the individual instructions for
 * other element types and branches into the middle of the sequence. */
static void float_vector_paths(struct builder *b)
{
    struct sljit_compiler *c = b->c;
    unsigned next = b->pc + b->points[b->pc].length;
    int single;

    if (next == b->bytes || (!generic_float_step(b->start[next]) && !float_store(b, next))) {
        return;
    }
    for (single = 0; single <= 1; single++) {
        int tag = single ? MISER_WIDETAG_SINGLE_FLOAT_VECTOR : MISER_WIDETAG_DOUBLE_FLOAT_VECTOR;
        struct sljit_jump *other = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, tag);
        unsigned end;

        sljit_emit_op2(c, SLJIT_LSHR, HEADER, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
        vector_address(b);
        sljit_emit_fop1(c, single ? SLJIT_MOV_F32 : SLJIT_MOV_F64,
                        SLJIT_FR0, 0, SLJIT_MEM2(A, B), single ? 2 : 3);
        end = float_tail(b, next, single, -1);
        patch(b, sljit_emit_jump(c, SLJIT_JUMP), end, end < b->bytes);
        sljit_set_label(other, sljit_emit_label(c));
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

    if (!simple_only) {
        if (b->sample && reg < b->sampled && is_headered(b->sample[reg])) {
            unsigned w = widetag_of(b->sample[reg]);

            if (w >= MISER_WIDETAG_U8_VECTOR && w <= MISER_WIDETAG_S64_VECTOR) {
                tag = w;
            }
        } else if (reg_tag(b, reg) && reg_tag(b, reg) < TAG_SELF) {
            tag = reg_tag(b, reg);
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
    } else if (tag == MISER_WIDETAG_U64_VECTOR || tag == MISER_WIDETAG_S64_VECTOR) {
        /* The full-width word can require a bignum. Guard before
         * overwriting ACC, which may still hold the original index. */
        sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_MEM2(A, B), 3);
        if (tag == MISER_WIDETAG_U64_VECTOR) {
            guard(b, sljit_emit_cmp(c, SLJIT_GREATER, TMP, 0, SLJIT_IMM, MISER_MOST_POSITIVE_FIXNUM));
        } else {
            sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, TMP, 0, SLJIT_IMM, -MISER_MOST_NEGATIVE_FIXNUM);
            guard(b, sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, HEADER, 0, SLJIT_IMM, INT64_C(1) << 62));
        }
        sljit_emit_op2(c, SLJIT_SHL, ACC, 0, TMP, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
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
        if (!b->loop) {
            float_vector_paths(b);
        }
        keep_floats(b, 0);
        sljit_emit_op1(c, SLJIT_MOV_P, TMP, 0, TH, 0);
        CALL(c, SLJIT_ARGS3(32, W, W, P), jit_vector_ref);
        keep_floats(b, 1);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));
        sljit_set_label(done, sljit_emit_label(c));
    }
}

#ifdef MISER_PROFILE_IMAGE
static void SLJIT_FUNC jit_mark_card(const value *slot)
{
    mark_card(slot);
}
#endif

/* ADDR holds the exact word address just written. */
static void emit_card_mark(struct sljit_compiler *c, int addr)
{
#ifdef MISER_PROFILE_IMAGE
    if (addr != A) {
        sljit_emit_op1(c, SLJIT_MOV_P, A, 0, addr, 0);
    }
    CALL(c, SLJIT_ARGS1V(P), jit_mark_card);
#else
    struct sljit_jump *marked;

    sljit_emit_op2(c, SLJIT_LSHR, TMP, 0, addr, 0, SLJIT_IMM, LINE_SHIFT);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, TMP, 0, SLJIT_IMM, (1 << CARD_TABLE_BITS) - 1);
    sljit_emit_op1(c, SLJIT_MOV_P, HEADER, 0, SLJIT_IMM, to_signed((uintptr_t)card_table));
    /* Threads that store into the same objects would fight over the card. */
    sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, HEADER, 0, TMP, 0);
    sljit_emit_op1(c, SLJIT_MOV_U8, TMP, 0, SLJIT_MEM1(HEADER), 0);
    marked = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, 0);
    sljit_emit_op1(c, SLJIT_MOV_U8, SLJIT_MEM1(HEADER), 0, SLJIT_IMM, 1);
    sljit_set_label(marked, sljit_emit_label(c));
#endif
}

static void emit_slot_store(struct sljit_compiler *c, int addr)
{
    emit_release_fence(c);
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(addr), 0, ACC, 0);
    emit_card_mark(c, addr);
}

static void emit_step(struct builder *b)
{
    struct sljit_compiler *c = b->c;

    sljit_emit_op1(c, SLJIT_MOV_P, FIELD(fp), FP, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, B, 0, SLJIT_IMM, (sljit_sw)(uintptr_t)(b->start + b->pc));
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, ACC, 0);
    CALL(c, SLJIT_ARGS3(32, P, P, W), jit_step);
    guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));
}

static int emit_lda_special(struct builder *b, value sym)
{
#ifdef MISER_PROFILE_IMAGE
    (void)b;
    (void)sym;
    return 0;
#else
    struct sljit_compiler *c = b->c;
    struct sljit_jump *global = NULL, *bound;
    unsigned idx;

    if (!is_type(sym, MISER_WIDETAG_SYMBOL)) {
        return 0;
    }
    idx = tls_index(sym);
    if (idx) {
        sljit_emit_op1(c, SLJIT_MOV_P, A, 0, FIELD(tls));
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM1(A), (sljit_sw)idx * WORD_BYTES);
    } else {
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)obj(sym));
        sljit_emit_op2(c, SLJIT_LSHR, B, 0, A, 0, SLJIT_IMM, TLS_INDEX_SHIFT);
        global = sljit_emit_cmp(c, SLJIT_EQUAL, B, 0, SLJIT_IMM, 0);
        sljit_emit_op1(c, SLJIT_MOV_P, TMP, 0, FIELD(tls));
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM2(TMP, B), 3);
    }
    bound = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, A, 0, SLJIT_IMM, MISER_NO_BINDING_MARKER);
    if (global) {
        sljit_set_label(global, sljit_emit_label(c));
    }
    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM0(),
                   (sljit_sw)(uintptr_t)&obj(sym)[MISER_SYMBOL_VALUE]);
    sljit_set_label(bound, sljit_emit_label(c));
    guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, MISER_UNBOUND_MARKER));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
    return 1;
#endif
}

static int emit_sta_special(struct builder *b, value sym)
{
#ifdef MISER_PROFILE_IMAGE
    (void)b;
    (void)sym;
    return 0;
#else
    struct sljit_compiler *c = b->c;
    struct sljit_jump *global = NULL, *absent, *done;
    struct sljit_label *slow;
    unsigned idx;

    if (!is_type(sym, MISER_WIDETAG_SYMBOL)) {
        return 0;
    }
    idx = tls_index(sym);
    if (idx) {
        sljit_emit_op1(c, SLJIT_MOV_P, A, 0, FIELD(tls));
        absent = sljit_emit_cmp(c, SLJIT_EQUAL, SLJIT_MEM1(A), (sljit_sw)idx * WORD_BYTES,
                                SLJIT_IMM, MISER_NO_BINDING_MARKER);
        sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), (sljit_sw)idx * WORD_BYTES, ACC, 0);
    } else {
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)obj(sym));
        sljit_emit_op2(c, SLJIT_LSHR, B, 0, A, 0, SLJIT_IMM, TLS_INDEX_SHIFT);
        global = sljit_emit_cmp(c, SLJIT_EQUAL, B, 0, SLJIT_IMM, 0);
        sljit_emit_op1(c, SLJIT_MOV_P, TMP, 0, FIELD(tls));
        absent = sljit_emit_cmp(c, SLJIT_EQUAL, SLJIT_MEM2(TMP, B), 3,
                                SLJIT_IMM, MISER_NO_BINDING_MARKER);
        sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM2(TMP, B), 3, ACC, 0);
    }
    done = sljit_emit_jump(c, SLJIT_JUMP);
    slow = sljit_emit_label(c);
    sljit_set_label(absent, slow);
    if (global) {
        sljit_set_label(global, slow);
    }
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0,
                   SLJIT_IMM, to_signed((uintptr_t)&obj(sym)[MISER_SYMBOL_VALUE]));
    emit_slot_store(c, A);
    sljit_set_label(done, sljit_emit_label(c));
    return 1;
#endif
}

static int emit_bind(struct builder *b, value sym)
{
#ifdef MISER_PROFILE_IMAGE
    (void)b;
    (void)sym;
    return 0;
#else
    struct sljit_compiler *c = b->c;
    unsigned idx;

    if (!is_type(sym, MISER_WIDETAG_SYMBOL) || !(idx = tls_index(sym))) {
        return 0;
    }
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, FIELD(bsp));
    sljit_emit_op2(c, SLJIT_SUB, B, 0, FIELD(binds.fast), A, 0);
    guard(b, sljit_emit_cmp(c, SLJIT_SIG_LESS, B, 0, SLJIT_IMM, 2 * WORD_BYTES));
    sljit_emit_op1(c, SLJIT_MOV_P, B, 0, FIELD(tls));
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_MEM1(B), (sljit_sw)idx * WORD_BYTES);
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), 0, SLJIT_IMM, to_signed(sym));
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), WORD_BYTES, TMP, 0);
    sljit_emit_op2(c, SLJIT_ADD, FIELD(bsp), A, 0, SLJIT_IMM, 2 * WORD_BYTES);
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(B), (sljit_sw)idx * WORD_BYTES, ACC, 0);
    return 1;
#endif
}

static int emit_bind_x(struct builder *b, unsigned slot)
{
#ifdef MISER_PROFILE_IMAGE
    (void)b;
    (void)slot;
    return 0;
#else
    struct sljit_compiler *c = b->c;

    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(slot));
    check_tag(b, A, MISER_LOWTAG_MASK, MISER_OBJECT_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(A), -MISER_OBJECT_LOWTAG);
    check_tag(b, HEADER, MISER_HEADER_WIDETAG_MASK, MISER_WIDETAG_SYMBOL);
    sljit_emit_op2(c, SLJIT_LSHR, HEADER, 0, HEADER, 0, SLJIT_IMM, TLS_INDEX_SHIFT);
    guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, HEADER, 0, SLJIT_IMM, 0));
    sljit_emit_op1(c, SLJIT_MOV_P, B, 0, FIELD(bsp));
    sljit_emit_op2(c, SLJIT_SUB, TMP, 0, FIELD(binds.fast), B, 0);
    guard(b, sljit_emit_cmp(c, SLJIT_SIG_LESS, TMP, 0, SLJIT_IMM, 2 * WORD_BYTES));
    sljit_emit_op1(c, SLJIT_MOV_P, TMP, 0, FIELD(tls));
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(B), 0, A, 0);
    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM2(TMP, HEADER), 3);
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(B), WORD_BYTES, A, 0);
    sljit_emit_op2(c, SLJIT_ADD, FIELD(bsp), B, 0, SLJIT_IMM, 2 * WORD_BYTES);
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM2(TMP, HEADER), 3, ACC, 0);
    return 1;
#endif
}

static int emit_unbind(struct builder *b, unsigned count)
{
#ifdef MISER_PROFILE_IMAGE
    (void)b;
    (void)count;
    return 0;
#else
    struct sljit_compiler *c = b->c;
    unsigned i;

    if (count > 4) {
        return 0;
    }
    if (!count) {
        return 1;
    }
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, FIELD(bsp));
    sljit_emit_op2(c, SLJIT_SUB, B, 0, A, 0, FIELD(binds.base));
    guard(b, sljit_emit_cmp(c, SLJIT_SIG_LESS, B, 0, SLJIT_IMM,
                            (sljit_sw)count * 2 * WORD_BYTES));
    sljit_emit_op1(c, SLJIT_MOV_P, B, 0, FIELD(tls));
    for (i = 0; i < count; i++) {
        sljit_emit_op2(c, SLJIT_SUB, A, 0, A, 0, SLJIT_IMM, 2 * WORD_BYTES);
        sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_MEM1(A), 0);
        sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_MEM1(TMP), -MISER_OBJECT_LOWTAG);
        sljit_emit_op2(c, SLJIT_LSHR, TMP, 0, TMP, 0, SLJIT_IMM, TLS_INDEX_SHIFT);
        sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(A), WORD_BYTES);
        sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM2(B, TMP), 3, HEADER, 0);
    }
    sljit_emit_op1(c, SLJIT_MOV_P, FIELD(bsp), A, 0);
    return 1;
#endif
}

static int SLJIT_FUNC cons_room(struct thread *th)
{
    return alloc_room(th, &th->conses, 2 * WORD_BYTES);
}

static int SLJIT_FUNC small_room(struct thread *th, size_t bytes)
{
    return alloc_room(th, &th->small, bytes);
}

/* Make a simple vector of NILs, or return 0 if that is for the interpreter. */
static value SLJIT_FUNC new_vector(struct thread *th, value length)
{
    size_t n, i;
    value nil = vm.nil, *p;

    if (!is_fixnum(length) || length >= make_fixnum(MISER_LARGE_OBJECT_BYTES / WORD_BYTES - 1)) {
        return 0; /* A negative one is large too. */
    }
    n = (size_t)fixnum_value(length);
    if (!object_room(th, (n + 1) * WORD_BYTES) ||
        !(p = alloc_raw(th, n + 1, make_header(MISER_WIDETAG_SIMPLE_VECTOR, 0, n)))) {
        return 0;
    }
    for (i = 1; i <= n; i++) {
        p[i] = nil;
    }
    return tag_pointer(p, MISER_OBJECT_LOWTAG);
}

/* Take bytes for a cons or a small object, and leave their address in A.
 * If that needs a collection, leave the whole instruction to the
 * interpreter, before anything has been written. */
static void emit_allocate(struct builder *b, int cons, size_t bytes)
{
    struct sljit_compiler *c = b->c;
    sljit_sw ptr = cons ? offsetof(struct thread, conses.ptr) : offsetof(struct thread, small.ptr);
    sljit_sw limit = cons ? offsetof(struct thread, conses.limit)
                          : offsetof(struct thread, small.limit);
    struct sljit_label *again;
    struct sljit_jump *room;

#ifdef MISER_JIT_ROOM
    /* Ask each time, so that the answer can be that there is none. */
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
    sljit_emit_op1(c, SLJIT_MOV, B, 0, SLJIT_IMM, (sljit_sw)bytes);
    CALL(c, SLJIT_ARGS2(32, P, W), small_room);
    guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));
#endif
    again = sljit_emit_label(c);
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, SLJIT_MEM1(TH), ptr);
    sljit_emit_op2(c, SLJIT_SUB, B, 0, SLJIT_MEM1(TH), limit, A, 0);
    room = sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, B, 0, SLJIT_IMM, (sljit_sw)bytes);
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
    if (cons) {
        CALL(c, SLJIT_ARGS1(32, P), cons_room);
    } else {
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLJIT_IMM, (sljit_sw)bytes);
        CALL(c, SLJIT_ARGS2(32, P, W), small_room);
    }
    guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));
    jump_to(c, again);
    sljit_set_label(room, sljit_emit_label(c));
    sljit_emit_op2(c, SLJIT_ADD, SLJIT_MEM1(TH), ptr, A, 0, SLJIT_IMM, (sljit_sw)bytes);
}

/* An ALLOCATE of a structure whose length was just loaded, a store of it in a
 * register, and stores in its words of what a register or constant holds.
 * Nothing between them can start a collection or let another thread see the
 * object, so they need no fences or card marks. Return where the instructions
 * end, or 0 if they are something else. */
static unsigned emit_new_structure(struct builder *b, unsigned next, int length)
{
    struct sljit_compiler *c = b->c;
    const unsigned char *start = b->start;
    unsigned p[3] = {0}, q[3], op, set, home, i, at, count = 0;
    unsigned words = MISER_STRUCTURE_INSTANCE_FIXED_WORDS + (unsigned)length;
    struct { unsigned op, operand; } source[LINE_BYTES / WORD_BYTES] = {{0, 0}};

    if (length < 0 || words > LINE_BYTES / WORD_BYTES || vm.heap.verify ||
        next >= b->bytes || !b->points[next].length) {
        return 0;
    }
    op = decode(start + next, p);
    if (op == MISER_OP_STLD4) {
        op = MISER_OP_STLD;
        p[1] = p[0] >> 4;
        p[0] &= 15;
    }
    if (op >= MISER_OP_STA_0 && op <= MISER_OP_STA_15) {
        home = op - MISER_OP_STA_0;
    } else if (op == MISER_OP_STA || op == MISER_OP_STLD) {
        home = p[0];
    } else {
        return 0;
    }
    if (home >= b->frame) {
        return 0;
    }
    at = next + b->points[next].length;
    for (;;) {
        unsigned then = at;

        if (at >= b->bytes || !b->points[at].length) {
            break;
        }
        if (op == MISER_OP_STLD) {
            /* It has loaded the first word too. */
            op = MISER_OP_LDA;
            p[0] = p[1];
        } else {
            op = decode(start + at, p);
            then = at + b->points[at].length;
        }
        if (then >= b->bytes || !b->points[then].length) {
            break;
        }
        set = decode(start + then, q);
        if (set != MISER_OP_OBJECT_SET || q[0] != home || !q[1] || q[1] >= words ||
            source[q[1]].op ||
            !(op == MISER_OP_LDA_NIL || op == MISER_OP_LDA_T || op == MISER_OP_LDA_FIXNUM ||
              (op == MISER_OP_LDA && p[0] != home && p[0] < b->frame) ||
              (op == MISER_OP_LDA_CONST && p[0] < b->nconstants))) {
            break;
        }
        source[q[1]].op = op;
        source[q[1]].operand = p[0];
        count = q[1];
        at = then + b->points[then].length;
    }
    if (!count) {
        return 0;
    }
    guard(b, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, ACC, 0, SLJIT_IMM,
                            to_signed(make_fixnum(length))));
    emit_allocate(b, 0, (size_t)words * WORD_BYTES);
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), 0, SLJIT_IMM,
                   to_signed(make_header(MISER_WIDETAG_STRUCTURE_INSTANCE, 0, length)));
    for (i = 1; i < words; i++) {
        int reg = B;

        switch (source[i].op) {
        case MISER_OP_LDA:
            sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(source[i].operand));
            break;
        case MISER_OP_LDA_CONST:
            sljit_emit_op1(c, SLJIT_MOV, B, 0, SLJIT_MEM0(),
                           (sljit_sw)(uintptr_t)&b->constants[source[i].operand]);
            break;
        case MISER_OP_LDA_FIXNUM:
            sljit_emit_op1(c, SLJIT_MOV, B, 0, FIX8(source[i].operand));
            break;
        default:
            reg = source[i].op == MISER_OP_LDA_T ? T_REG : NIL_REG;
        }
        sljit_emit_op1(c, SLJIT_MOV, WORD(A, i), reg, 0);
        if (i == count) {
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, reg, 0);
        }
    }
    emit_release_fence(c);
    sljit_emit_op2(c, SLJIT_OR, A, 0, A, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, SLOT(home), A, 0);
    set_reg_tag(b, home, 0);
    /* If the interpreter makes the object, native code goes on from there. */
    patch(b, NULL, next, 1);
    return at;
}

static int emit_make_closure(struct builder *b, const unsigned *p, const value *k)
{
    struct sljit_compiler *c = b->c;
    unsigned first = p[1], count = p[2], i;
    size_t bytes = (MISER_CLOSURE_FIXED_WORDS + (size_t)count) * WORD_BYTES;

    /* alloc_raw gives an object this large a reservation of its own. */
    if (bytes >= MISER_LARGE_OBJECT_BYTES) {
        return 0;
    }
    emit_allocate(b, 0, bytes);
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), 0, SLJIT_IMM,
                   to_signed(make_header(MISER_WIDETAG_CLOSURE, 0, count)));
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), MISER_CLOSURE_TEMPLATE * WORD_BYTES,
                   SLJIT_MEM0(), (sljit_sw)(uintptr_t)&k[p[0]]);
    sljit_emit_op2(c, SLJIT_OR, ACC, 0, A, 0, SLJIT_IMM, MISER_FUNCTION_LOWTAG);
    if (count <= 8) {
        for (i = 0; i < count; i++) {
            sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A),
                           (sljit_sw)(MISER_CLOSURE_FIXED_WORDS + i) * WORD_BYTES,
                           SLOT(first + i));
        }
    } else {
        struct sljit_label *copy;

        sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM,
                       MISER_CLOSURE_FIXED_WORDS * WORD_BYTES);
        sljit_emit_op2(c, SLJIT_ADD, B, 0, FP, 0, SLJIT_IMM, (sljit_sw)first * WORD_BYTES);
        sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_IMM, 0);
        copy = sljit_emit_label(c);
        sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_MEM2(B, HEADER), 3);
        sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM2(A, HEADER), 3, TMP, 0);
        sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, HEADER, 0, SLJIT_IMM, 1);
        sljit_set_label(sljit_emit_cmp(c, SLJIT_LESS, HEADER, 0, SLJIT_IMM, count), copy);
    }
    emit_release_fence(c);
    return 1;
}

/* Jump if the string at src is indirect by now. */
static struct sljit_jump *moved_string(struct sljit_compiler *c, int src)
{
    emit_acquire_fence(c);
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_MEM1(src), -MISER_OBJECT_LOWTAG);
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, TMP, 0, SLJIT_IMM,
                    HEADER_FLAG(MISER_FLAG_INDIRECT));
    return sljit_emit_jump(c, SLJIT_NOT_ZERO);
}

static void emit_byte_op(struct builder *b, unsigned op, const unsigned *p)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *not_obj, *fast, *slow, *retry = NULL, *done, *inline_done, *wide[3] = {0};
    unsigned i;
    struct sljit_label *slow_label;
    int src = op == MISER_OP_BYTE_REF ? A : ACC;

    if (op == MISER_OP_BYTE_REF) {
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
    }
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, src, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
    not_obj = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(src), -MISER_OBJECT_LOWTAG);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_WIDETAG_MASK);
    fast = sljit_emit_cmp(c, SLJIT_EQUAL, TMP, 0, SLJIT_IMM, MISER_WIDETAG_U8_VECTOR);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, HEADER, 0, SLJIT_IMM,
                   MISER_HEADER_WIDETAG_MASK | HEADER_FLAG(MISER_FLAG_ASCII) |
                   HEADER_FLAG(MISER_FLAG_INDIRECT));
    slow = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM,
                          MISER_WIDETAG_STRING | HEADER_FLAG(MISER_FLAG_ASCII));
    sljit_set_label(fast, sljit_emit_label(c));
    if (op == MISER_OP_BYTE_LENGTH) {
        sljit_emit_op2(c, SLJIT_LSHR, A, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
        sljit_emit_op2(c, SLJIT_SHL, ACC, 0, A, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
    } else {
        check_fixnum(b, ACC);
        sljit_emit_op2(c, SLJIT_LSHR, HEADER, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
        sljit_emit_op1(c, SLJIT_MOV, B, 0, ACC, 0);
        vector_address(b);
        sljit_emit_op1(c, SLJIT_MOV_U8, TMP, 0, SLJIT_MEM2(A, B), 0);
        emit_acquire_fence(c);
        sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(A), -WORD_BYTES);
        sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, HEADER, 0, SLJIT_IMM,
                        HEADER_FLAG(MISER_FLAG_INDIRECT));
        retry = sljit_emit_jump(c, SLJIT_NOT_ZERO);
        sljit_emit_op2(c, SLJIT_SHL, ACC, 0, TMP, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
    }
    done = sljit_emit_jump(c, SLJIT_JUMP);

    /* A string that is not ASCII, with its bytes in it. */
    sljit_set_label(slow, sljit_emit_label(c));
    slow = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_WIDETAG_STRING);
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(src), WORD_BYTES - MISER_OBJECT_LOWTAG);
    wide[0] = moved_string(c, src);
    if (op == MISER_OP_BYTE_LENGTH) {
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, HEADER, 0);
    } else {
        check_fixnum(b, ACC);
        wide[1] = sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, ACC, 0, HEADER, 0);
        sljit_emit_op2(c, SLJIT_LSHR, B, 0, ACC, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
        sljit_emit_op2(c, SLJIT_ADD, B, 0, B, 0, A, 0);
        sljit_emit_op1(c, SLJIT_MOV_U8, B, 0, SLJIT_MEM1(B), 3 * WORD_BYTES - MISER_OBJECT_LOWTAG);
        wide[2] = moved_string(c, src);
        sljit_emit_op2(c, SLJIT_SHL, ACC, 0, B, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
    }
    inline_done = sljit_emit_jump(c, SLJIT_JUMP);

    slow_label = sljit_emit_label(c);
    sljit_set_label(not_obj, slow_label);
    sljit_set_label(slow, slow_label);
    for (i = 0; i < 3; i++) {
        if (wide[i]) {
            sljit_set_label(wide[i], slow_label);
        }
    }
    if (retry) {
        sljit_set_label(retry, slow_label);
    }
    emit_step(b);
    sljit_set_label(done, sljit_emit_label(c));
    sljit_set_label(inline_done, sljit_emit_label(c));
}

static unsigned char small_vector_tag(value v)
{
#ifdef MISER_PROFILE_IMAGE
    (void)v;
    return 0;
#else
    unsigned w = is_headered(v) ? widetag_of(v) : 0;

    return w >= MISER_WIDETAG_U8_VECTOR && w <= MISER_WIDETAG_S32_VECTOR ? (unsigned char)w : 0;
#endif
}

static void multiple_values(struct sljit_compiler *c, unsigned op, unsigned first, unsigned count)
{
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
        sljit_emit_op1(c, SLJIT_MOV_U32, B, 0, FIELD(mv_count));
        sljit_emit_op2u(c, SLJIT_SUB | SLJIT_SET_Z, B, 0, SLJIT_IMM, 0);
        sljit_emit_select(c, SLJIT_EQUAL, TMP, NIL_REG, 0, ACC);
        sljit_emit_op1(c, SLJIT_MOV, SLOT(first), TMP, 0);
        for (i = 1; i < count; i++) {
            sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(A), (i - 1) * WORD_BYTES);
            sljit_emit_op2u(c, SLJIT_SUB | SLJIT_SET_LESS_EQUAL, B, 0, SLJIT_IMM, i);
            sljit_emit_select(c, SLJIT_LESS_EQUAL, TMP, NIL_REG, 0, HEADER);
            sljit_emit_op1(c, SLJIT_MOV, SLOT(first + i), TMP, 0);
        }
    }
}

enum { STRUCTURE_JUMPS = 8 };

/* Compare the name in the layout of the object in A, a structure if no jump in
 * other[0..1] is taken, with *name, or that of the layout it includes where
 * structure_place says. The other jumps, which may be NULL, are taken if the
 * object can still be such a structure. TMP is then the address of the
 * layout, and HEADER the object's header. */
static void emit_structure_name(struct sljit_compiler *c, const value *name,
                                struct sljit_jump *other[STRUCTURE_JUMPS])
{
    int place = structure_place(*name);
    struct sljit_jump *same;

    memset(other, 0, STRUCTURE_JUMPS * sizeof *other);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, A, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
    other[0] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(A), -MISER_OBJECT_LOWTAG);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_WIDETAG_MASK);
    other[1] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM,
                              MISER_WIDETAG_STRUCTURE_INSTANCE);
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_MEM1(A),
                   MISER_STRUCTURE_INSTANCE_LAYOUT * WORD_BYTES - MISER_OBJECT_LOWTAG);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, TMP, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
    sljit_emit_op1(c, SLJIT_MOV_U8, B, 0, WORD(TMP, 0));
    other[2] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, B, 0, SLJIT_IMM,
                              MISER_WIDETAG_STRUCTURE_INSTANCE);
    sljit_emit_op1(c, SLJIT_MOV, B, 0,
                   WORD(TMP, MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_LAYOUT_NAME_SLOT));
    sljit_emit_op1(c, SLJIT_MOV, X, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)name);
    if (place < 0) {
        other[3] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, B, 0, X, 0);
        return;
    }
    same = sljit_emit_cmp(c, SLJIT_EQUAL, B, 0, X, 0);
    sljit_emit_op1(c, SLJIT_MOV, B, 0,
                   WORD(TMP, MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_LAYOUT_INHERITS_SLOT));
    sljit_emit_op2(c, SLJIT_AND, HEADER, 0, B, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
    other[3] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, HEADER, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV_U8, HEADER, 0, SLJIT_MEM1(B), -MISER_OBJECT_LOWTAG);
    other[4] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, HEADER, 0, SLJIT_IMM,
                              MISER_WIDETAG_SIMPLE_VECTOR);
    sljit_emit_op2(c, SLJIT_LSHR, HEADER, 0, SLJIT_MEM1(B), -MISER_OBJECT_LOWTAG,
                   SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
    other[5] = sljit_emit_cmp(c, SLJIT_LESS_EQUAL, HEADER, 0, SLJIT_IMM, place);
    sljit_emit_op1(c, SLJIT_MOV, B, 0, SLJIT_MEM1(B),
                   (place + 1) * WORD_BYTES - MISER_OBJECT_LOWTAG);
    sljit_emit_op2(c, SLJIT_AND, B, 0, B, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
    sljit_emit_op1(c, SLJIT_MOV_U8, HEADER, 0, WORD(B, 0));
    other[6] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, HEADER, 0, SLJIT_IMM,
                              MISER_WIDETAG_STRUCTURE_INSTANCE);
    sljit_emit_op1(c, SLJIT_MOV, B, 0,
                   WORD(B, MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_LAYOUT_NAME_SLOT));
    other[7] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, B, 0, X, 0);
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(A), -MISER_OBJECT_LOWTAG);
    sljit_set_label(same, sljit_emit_label(c));
}

/* The ones that are not NULL come here. */
static void land_structure_jumps(struct sljit_compiler *c, struct sljit_jump **other, int n)
{
    struct sljit_label *label = sljit_emit_label(c);

    while (n--) {
        if (other[n]) {
            sljit_set_label(other[n], label);
        }
    }
}

/* Put the address of the slots of the object in A, a structure named *name
 * with at least need of them, in A, as structure_slots does. */
static void emit_structure_slots(struct builder *b, const value *name, size_t need)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *other[STRUCTURE_JUMPS + 2], *done;

    emit_structure_name(c, name, other);
    sljit_emit_op2(c, SLJIT_LSHR, HEADER, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
    other[STRUCTURE_JUMPS] = sljit_emit_cmp(c, SLJIT_LESS, HEADER, 0, SLJIT_IMM, (sljit_sw)need);
    sljit_emit_op1(c, SLJIT_MOV, B, 0,
                   WORD(TMP, MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_LAYOUT_LENGTH_SLOT));
    other[STRUCTURE_JUMPS + 1] = sljit_emit_cmp(c, SLJIT_LESS, B, 0, SLJIT_IMM,
                                                to_signed(make_fixnum((int64_t)need)));
    sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM,
                   MISER_STRUCTURE_INSTANCE_FIXED_WORDS * WORD_BYTES - MISER_OBJECT_LOWTAG);
    done = sljit_emit_jump(c, SLJIT_JUMP);
    land_structure_jumps(c, other, STRUCTURE_JUMPS + 2);
    sljit_emit_op1(c, SLJIT_MOV, B, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)name);
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_IMM, (sljit_sw)need);
    CALL(c, SLJIT_ARGS3(P, W, W, W), structure_slots);
    guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0));
    sljit_set_label(done, sljit_emit_label(c));
}

/* Set ACC to whether it is a structure named *name, or one that includes it. */
static void emit_structure_test(struct builder *b, const value *name)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *other[STRUCTURE_JUMPS], *done[2];
    struct sljit_label *label;

    sljit_emit_op1(c, SLJIT_MOV, A, 0, ACC, 0);
    emit_structure_name(c, name, other);
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, T_REG, 0);
    done[0] = sljit_emit_jump(c, SLJIT_JUMP);
    land_structure_jumps(c, other + 2, STRUCTURE_JUMPS - 2);
    sljit_emit_op1(c, SLJIT_MOV, B, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)name);
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_IMM, 0);
    CALL(c, SLJIT_ARGS3(P, W, W, W), structure_slots);
    sljit_emit_op2u(c, SLJIT_SUB | SLJIT_SET_Z, A, 0, SLJIT_IMM, 0);
    sljit_emit_select(c, SLJIT_NOT_ZERO, ACC, T_REG, 0, NIL_REG);
    done[1] = sljit_emit_jump(c, SLJIT_JUMP);
    land_structure_jumps(c, other, 2);
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, NIL_REG, 0);
    label = sljit_emit_label(c);
    sljit_set_label(done[0], label);
    sljit_set_label(done[1], label);
}

/* Emit a non-branch, or return 0 to resume interpretation here. */
static int instruction(struct builder *b, unsigned op, const unsigned *p, const value *k)
{
    struct sljit_compiler *c = b->c;
    unsigned char next_tag = 0;
    unsigned from, to, i;

    if (op >= MISER_OP_STA_0 && op <= MISER_OP_STA_15) {
        b->reg_tag[op - MISER_OP_STA_0] = b->acc_tag;
        sljit_emit_op1(c, SLJIT_MOV, SLOT(op - MISER_OP_STA_0), ACC, 0);
        return 1;
    }
    switch (op) {
    case MISER_OP_NOP:
        next_tag = b->acc_tag;
        break;
    case MISER_OP_LDA:
        next_tag = reg_tag(b, p[0]);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLOT(p[0]));
        break;
    case MISER_OP_STA:
        next_tag = b->acc_tag;
        set_reg_tag(b, p[0], next_tag);
        sljit_emit_op1(c, SLJIT_MOV, SLOT(p[0]), ACC, 0);
        break;
    case MISER_OP_MOVE:
    case MISER_OP_MOVE4:
        from = op == MISER_OP_MOVE ? p[0] : p[0] & 15;
        to = op == MISER_OP_MOVE ? p[1] : p[0] >> 4;
        set_reg_tag(b, to, reg_tag(b, from));
        next_tag = b->acc_tag;
        sljit_emit_op1(c, SLJIT_MOV, SLOT(to), SLOT(from));
        break;
    case MISER_OP_STLD_ARG:
    case MISER_OP_STLD:
    case MISER_OP_STLD4:
        to = op == MISER_OP_STLD4 ? p[0] & 15 : p[0];
        from = op == MISER_OP_STLD4 ? p[0] >> 4 : p[1];
        next_tag = reg_tag(b, from);
        set_reg_tag(b, to, b->acc_tag);
        sljit_emit_op1(c, SLJIT_MOV, SLOT(to), ACC, 0);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLOT(from));
        break;
    case MISER_OP_LDA_CONST:
        next_tag = b->self && k[p[0]] == b->self ? TAG_SELF : small_vector_tag(k[p[0]]);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)&k[p[0]]);
        break;
    case MISER_OP_HEADER_INFO:
        header_address(b, ACC);
        sljit_emit_op2(c, SLJIT_LSHR, A, 0, SLJIT_MEM1(A), 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
        sljit_emit_op2(c, SLJIT_SHL, ACC, 0, A, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
        break;
    case MISER_OP_MAKE_CELL:
        emit_allocate(b, 0, MISER_VALUE_CELL_FIXED_WORDS * WORD_BYTES);
        sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), 0, SLJIT_IMM,
                       to_signed(make_header(MISER_WIDETAG_VALUE_CELL, 0, 0)));
        sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), MISER_VALUE_CELL_VALUE * WORD_BYTES, ACC, 0);
        emit_release_fence(c);
        sljit_emit_op2(c, SLJIT_OR, ACC, 0, A, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
        break;
    case MISER_OP_MAKE_CLOSURE:
        if (!emit_make_closure(b, p, k)) {
            return 0;
        }
        break;
    case MISER_OP_CELL_REF:
        next_tag = TAG_CELL;
        check_object(b, MISER_WIDETAG_VALUE_CELL);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM1(ACC),
                       MISER_VALUE_CELL_VALUE * WORD_BYTES - MISER_OBJECT_LOWTAG);
        break;
    case MISER_OP_CELL_SET:
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        check_tag(b, A, MISER_LOWTAG_MASK, MISER_OBJECT_LOWTAG);
        sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(A), -MISER_OBJECT_LOWTAG);
        check_tag(b, HEADER, MISER_HEADER_WIDETAG_MASK, MISER_WIDETAG_VALUE_CELL);
        sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM,
                       MISER_VALUE_CELL_VALUE * WORD_BYTES - MISER_OBJECT_LOWTAG);
        emit_slot_store(c, A);
        break;
    case MISER_OP_CONS:
        emit_allocate(b, 1, 2 * WORD_BYTES);
        sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), 0, SLOT(p[0]));
        sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), WORD_BYTES, ACC, 0);
        emit_release_fence(c);
        sljit_emit_op2(c, SLJIT_OR, ACC, 0, A, 0, SLJIT_IMM, MISER_CONS_LOWTAG);
        break;
    case MISER_OP_SET_CAR:
    case MISER_OP_SET_CDR:
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        check_tag(b, A, MISER_LOWTAG_MASK, MISER_CONS_LOWTAG);
        sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM,
                       (op == MISER_OP_SET_CDR ? WORD_BYTES : 0) - MISER_CONS_LOWTAG);
        emit_slot_store(c, A);
        break;
    case MISER_OP_STRUCT_TYPEP:
        emit_structure_test(b, &k[p[0]]);
        break;
    case MISER_OP_STRUCT_REF:
        sljit_emit_op1(c, SLJIT_MOV, A, 0, ACC, 0);
        emit_structure_slots(b, &k[p[0]], p[1] + 1);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM1(A), p[1] * WORD_BYTES);
        break;
    case MISER_OP_STRUCT_SET:
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        emit_structure_slots(b, &k[p[1]], p[2] + 1);
        sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM, p[2] * WORD_BYTES);
        emit_slot_store(c, A);
        break;
    case MISER_OP_OBJECT_REF:
    case MISER_OP_OBJECT_SET:
        if (!vm.heap.verify && (op == MISER_OP_OBJECT_REF || p[1] > 0)) {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
            header_address(b, A);
            if (op == MISER_OP_OBJECT_REF) {
                sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM1(A), (sljit_sw)p[1] * WORD_BYTES);
                emit_acquire_fence(c);
            } else {
                sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM, (sljit_sw)p[1] * WORD_BYTES);
                emit_slot_store(c, A);
            }
            break;
        }
        /* With MISER_GC_VERIFY, let object_word check the slot too. */
        emit_step(b);
        break;
    case MISER_OP_OBJECT_REF_X:
    case MISER_OP_OBJECT_SET_X:
        if (!vm.heap.verify) {
            int idx = op == MISER_OP_OBJECT_REF_X ? ACC : B;

            sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
            header_address(b, A);
            if (op == MISER_OP_OBJECT_SET_X) {
                sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(p[1]));
            }
            check_fixnum(b, idx);
            guard(b, sljit_emit_cmp(c, SLJIT_SIG_LESS_EQUAL, idx, 0, SLJIT_IMM, 0));
            if (op == MISER_OP_OBJECT_REF_X) {
                sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM2(A, ACC), 1);
                emit_acquire_fence(c);
            } else {
                sljit_emit_op2(c, SLJIT_SHL, B, 0, B, 0, SLJIT_IMM, 1);
                sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, B, 0);
                emit_slot_store(c, A);
            }
            break;
        }
        emit_step(b);
        break;
    case MISER_OP_LDA_SPECIAL:
        if (emit_lda_special(b, k[p[0]])) {
            break;
        }
        emit_step(b);
        break;
    case MISER_OP_STA_SPECIAL:
        next_tag = b->acc_tag;
        if (emit_sta_special(b, k[p[0]])) {
            break;
        }
        emit_step(b);
        break;
    case MISER_OP_BIND:
        next_tag = b->acc_tag;
        if (emit_bind(b, k[p[0]])) {
            break;
        }
        emit_step(b);
        break;
    case MISER_OP_BIND_X:
        next_tag = b->acc_tag;
        if (emit_bind_x(b, p[0])) {
            break;
        }
        emit_step(b);
        break;
    case MISER_OP_UNBIND:
        next_tag = b->acc_tag;
        if (emit_unbind(b, p[0])) {
            break;
        }
        emit_step(b);
        break;
    case MISER_OP_EXIT_POINT:
        set_reg_tag(b, p[0], 0);
        /* fall through */
    case MISER_OP_EXIT_POINT_END:
    case MISER_OP_CATCH:
    case MISER_OP_UNCATCH:
    case MISER_OP_PROTECT:
    case MISER_OP_UNPROTECT:
    case MISER_OP_CLEANUP_END:
        next_tag = b->acc_tag;
        emit_step(b);
        break;
    case MISER_OP_ALLOCATE_VECTOR:
        if (p[0] == MISER_WIDETAG_SIMPLE_VECTOR) {
            sljit_emit_op1(c, SLJIT_MOV, B, 0, ACC, 0);
            sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
            CALL(c, SLJIT_ARGS2(W, P, W), new_vector);
            guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0));
            emit_release_fence(c);
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
            break;
        }
        emit_step(b);
        break;
    case MISER_OP_ALLOCATE:
    case MISER_OP_ADD_WORD: case MISER_OP_SUB_WORD: case MISER_OP_MUL_WORD:
    case MISER_OP_LOGAND_WORD: case MISER_OP_LOGIOR_WORD: case MISER_OP_LOGXOR_WORD:
    case MISER_OP_MV_LIST:
    case MISER_OP_VALUES_LIST:
        emit_step(b);
        break;
    case MISER_OP_VECTOR_LENGTH:
        check_tag(b, ACC, MISER_LOWTAG_MASK, MISER_OBJECT_LOWTAG);
        sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(ACC), -MISER_OBJECT_LOWTAG);
        sljit_emit_op2(c, SLJIT_AND, A, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_WIDETAG_MASK);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, MISER_WIDETAG_STRING_BUFFER));
        sljit_emit_op2(c, SLJIT_SUB, A, 0, A, 0, SLJIT_IMM, MISER_WIDETAG_SIMPLE_VECTOR);
        guard(b, sljit_emit_cmp(c, SLJIT_GREATER, A, 0, SLJIT_IMM,
                               MISER_WIDETAG_DOUBLE_FLOAT_VECTOR - MISER_WIDETAG_SIMPLE_VECTOR));
        sljit_emit_op2(c, SLJIT_LSHR, A, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
        sljit_emit_op2(c, SLJIT_SHL, ACC, 0, A, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
        break;
    case MISER_OP_BYTE_REF:
    case MISER_OP_BYTE_LENGTH:
        emit_byte_op(b, op, p);
        break;
    case MISER_OP_BYTE_SET:
        word_address(b, p[0], p[1], MISER_WIDETAG_U8_VECTOR, 0);
        sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, ACC, 0, SLJIT_IMM,
                        to_signed(~unsigned_byte_mask(MISER_CLASS_U8)));
        guard(b, sljit_emit_jump(c, SLJIT_NOT_ZERO));
        sljit_emit_op2(c, SLJIT_LSHR, TMP, 0, ACC, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
        sljit_emit_op1(c, SLJIT_MOV_U8, SLJIT_MEM2(A, B), 0, TMP, 0);
        break;
    case MISER_OP_LDA_GLOBAL:
        if (is_type(k[p[0]], MISER_WIDETAG_SYMBOL)) {
            next_tag = small_vector_tag(word_load(&obj(k[p[0]])[MISER_SYMBOL_VALUE]));
        }
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)&k[p[0]]);
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM1(A),
                       MISER_SYMBOL_VALUE * WORD_BYTES - MISER_OBJECT_LOWTAG);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, MISER_UNBOUND_MARKER));
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
        break;
    case MISER_OP_QUOTIENT:
    case MISER_OP_REMAINDER: {
        struct sljit_jump *negate, *done;
        struct sljit_label *end;

        sljit_emit_op1(c, SLJIT_MOV, B, 0, ACC, 0);
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        sljit_emit_op2(c, SLJIT_OR, TMP, 0, A, 0, B, 0);
        check_fixnum(b, TMP);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, B, 0, SLJIT_IMM, 0));
        /* Only by -1 can the quotient overflow. The tags divide away, and
         * stay in the remainder. */
        negate = sljit_emit_cmp(c, SLJIT_EQUAL, B, 0, SLJIT_IMM, to_signed(make_fixnum(-1)));
        if (op == MISER_OP_QUOTIENT) {
            sljit_emit_op0(c, SLJIT_DIV_SW);
            sljit_emit_op2(c, SLJIT_SHL, ACC, 0, A, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
        } else {
            sljit_emit_op0(c, SLJIT_DIVMOD_SW);
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, B, 0);
        }
        done = sljit_emit_jump(c, SLJIT_JUMP);
        sljit_set_label(negate, sljit_emit_label(c));
        if (op == MISER_OP_QUOTIENT) {
            sljit_emit_op2(c, SLJIT_SUB | SLJIT_SET_OVERFLOW, A, 0, SLJIT_IMM, 0, A, 0);
            guard(b, sljit_emit_jump(c, SLJIT_OVERFLOW));
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
        } else {
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_IMM, 0);
        }
        end = sljit_emit_label(c);
        sljit_set_label(done, end);
        break;
    }
    case MISER_OP_LDA_FUNCTION: {
        /* An undefined function may be a closure, one for each name. */
        value undefined = word_load(&vm.roots[MISER_ROOT_UNDEFINED_FUNCTION]);
        struct sljit_jump *plain;

        if (!is_function(undefined)) {
            emit_step(b);
            break;
        }
        undefined = tag_pointer(template_of(undefined), MISER_FUNCTION_LOWTAG);
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM0(),
                       (sljit_sw)(uintptr_t)global_function_word(b, p[0]));
        sljit_emit_op2(c, SLJIT_AND, X, 0, A, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
        sljit_emit_op1(c, SLJIT_MOV_U8, TMP, 0, WORD(X, 0));
        sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, A, 0);
        plain = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_WIDETAG_CLOSURE);
        sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, WORD(X, MISER_CLOSURE_TEMPLATE));
        sljit_set_label(plain, sljit_emit_label(c));
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, HEADER, 0, SLJIT_IMM, to_signed(undefined)));
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
        break;
    }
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
    case MISER_OP_CHECK_CLASS: {
        unsigned tag = class_widetag(p[0]);

        if (p[0] == MISER_CLASS_FIXNUM) {
            check_fixnum(b, ACC);
        } else if (p[0] == MISER_CLASS_LIST) {
            struct sljit_jump *empty = sljit_emit_cmp(c, SLJIT_EQUAL, ACC, 0, NIL_REG, 0);

            check_tag(b, ACC, MISER_LOWTAG_MASK, MISER_CONS_LOWTAG);
            sljit_set_label(empty, sljit_emit_label(c));
        } else if (p[0] == MISER_CLASS_CHARACTER) {
            check_tag(b, ACC, MISER_IMMEDIATE_SUBTAG_MASK, MISER_CHARACTER_SUBTAG);
        } else if (unsigned_byte_mask(p[0])) {
            sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, ACC, 0, SLJIT_IMM,
                            to_signed(~unsigned_byte_mask(p[0])));
            guard(b, sljit_emit_jump(c, SLJIT_NOT_ZERO));
        } else if (p[0] == MISER_CLASS_SINGLE_FLOAT) {
            check_tag(b, ACC, MISER_IMMEDIATE_SUBTAG_MASK, MISER_SINGLE_FLOAT_SUBTAG);
        } else if (p[0] == MISER_CLASS_DOUBLE_FLOAT) {
            /* The interpreter accepts boxed doubles as well. */
            check_tag(b, ACC, MISER_FIXNUM_TAG_MASK, MISER_FLONUM_TAG);
        } else if (tag) {
            check_object(b, tag);
        } else {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, ACC, 0);
            sljit_emit_op1(c, SLJIT_MOV32, B, 0, SLJIT_IMM, p[0]);
            CALL(c, SLJIT_ARGS2(W, W, 32), jit_typep);
            guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, NIL_REG, 0));
        }
        break;
    }
    case MISER_OP_TYPE_CODE: {
        struct sljit_jump *not_fix, *not_hdr, *fix_done, *hdr_done;
        struct sljit_label *end;

        sljit_emit_op2(c, SLJIT_AND | SLJIT_SET_Z, TMP, 0, ACC, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
        not_fix = sljit_emit_jump(c, SLJIT_NOT_ZERO);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_IMM, make_fixnum(MISER_TYPE_CODE_FIXNUM));
        fix_done = sljit_emit_jump(c, SLJIT_JUMP);

        sljit_set_label(not_fix, sljit_emit_label(c));
        not_hdr = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, 3);
        sljit_emit_op2(c, SLJIT_AND, A, 0, ACC, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
        sljit_emit_op2(c, SLJIT_AND, A, 0, SLJIT_MEM1(A), 0, SLJIT_IMM, MISER_HEADER_WIDETAG_MASK);
        sljit_emit_op2(c, SLJIT_SHL, ACC, 0, A, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
        hdr_done = sljit_emit_jump(c, SLJIT_JUMP);

        sljit_set_label(not_hdr, sljit_emit_label(c));
        sljit_emit_op1(c, SLJIT_MOV, A, 0, ACC, 0);
        CALL(c, SLJIT_ARGS1(W, W), jit_type_code);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
        end = sljit_emit_label(c);
        sljit_set_label(fix_done, end);
        sljit_set_label(hdr_done, end);
        break;
    }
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
        type_test(c, *p);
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
    case MISER_OP_ASH:
        shift_fixnum(b, p[0]);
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
    case MISER_OP_LD_ADD_FX:
    case MISER_OP_LD_ADD:
    case MISER_OP_LD_LESS:
    case MISER_OP_LD_LESS_EQ:
    case MISER_OP_LD_AREF1:
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(*p++));
        goto pair;
    case MISER_OP_EQ:
    case MISER_OP_ADD_FX:
    case MISER_OP_SUB_FX:
    case MISER_OP_MUL_FX:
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
            binary(b, op, p[0]);
        }
        break;
    case MISER_OP_SET_SVREF:
        word_address(b, p[0], p[1], MISER_WIDETAG_SIMPLE_VECTOR, 0);
        sljit_emit_op2(c, SLJIT_SHL, B, 0, B, 0, SLJIT_IMM, 3);
        sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, B, 0);
        emit_slot_store(c, A);
        break;
    case MISER_OP_SET_AREF1:
        keep_floats(b, 0);
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(p[1]));
        sljit_emit_op1(c, SLJIT_MOV, TMP, 0, ACC, 0);
        sljit_emit_op1(c, SLJIT_MOV_P, HEADER, 0, TH, 0);
        CALL(c, SLJIT_ARGS4(32, W, W, W, P), jit_vector_set);
        keep_floats(b, 1);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));
        break;
    case MISER_OP_VALUES:
    case MISER_OP_MV_BIND:
        if (op == MISER_OP_MV_BIND) {
            for (i = 0; i < p[1]; i++) {
                set_reg_tag(b, p[0] + i, 0);
            }
        }
        if (p[1] > 4) {
            emit_step(b);
        } else {
            multiple_values(c, op, p[0], p[1]);
        }
        break;
    case MISER_OP_CALL_PRIM:
        if (!supported_primitive(p[0]) || prim_arg_counts[p[0]] != p[2]) {
            return 0;
        }
        if (p[0] == MISER_PRIM_SYMBOL_STATUS) {
            sljit_emit_op2(c, SLJIT_SHL, ACC, 0, FIELD(symbol_status), SLJIT_IMM,
                           MISER_FIXNUM_TAG_BITS);
            break;
        }
        if (p[0] == MISER_PRIM_SAME_STRING_P) {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[1]));
            sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(p[1] + 1));
            CALL(c, SLJIT_ARGS2(W, W, W), native_same_string);
            guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0));
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
            break;
        }
        sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
        if (direct_primitive(p[0])) {
            sljit_emit_op2(c, SLJIT_ADD, B, 0, FP, 0, SLJIT_IMM, p[1] * WORD_BYTES);
            sljit_emit_icall(c, SLJIT_CALL, SLJIT_ARGS2(32, P, P), SLJIT_IMM,
                             direct_primitive(p[0]));
            guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));
            break;
        }
        sljit_emit_op1(c, SLJIT_MOV32, B, 0, SLJIT_IMM, p[0]);
        sljit_emit_op2(c, SLJIT_ADD, TMP, 0, FP, 0, SLJIT_IMM, p[1] * WORD_BYTES);
        CALL(c, SLJIT_ARGS3(32, P, 32, P), native_primitive);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));
        break;
    default:
        return 0;
    }
    b->acc_tag = next_tag;
    return 1;
}

static int32_t branch_delta(const unsigned char *end, int wide)
{
    int32_t delta;

    if (!wide) {
        return (int8_t)end[-1];
    }
    memcpy(&delta, end - sizeof delta, sizeof delta);
    return delta;
}

static void resume_at(struct builder *b, unsigned offset, struct sljit_label *exit)
{
    sljit_emit_op1(b->c, SLJIT_MOV_U32, A, 0, SLJIT_IMM, offset);
    jump_to(b->c, exit);
}

/* Floats in registers. */

static int float_home(const struct float_loop *l, unsigned slot)
{
    unsigned i;

    for (i = 0; i < l->n; i++) {
        if (l->slot[i] == slot) {
            return (int)i;
        }
    }
    return -1;
}

/* The kind of the float that is in slot's home now. */
static int home_kind(const struct float_loop *l, const struct float_state *s, unsigned slot)
{
    int i = float_home(l, slot);

    return i >= 0 && (s->in >> i & 1) ? l->kind[i] : NO_FLOAT;
}

/* The kind that a typed instruction takes or makes. */
static int float_instruction_kind(unsigned op)
{
    return op < MISER_OP_ADD_F64 || op > MISER_OP_LD_AREF1_F32 ? NO_FLOAT
           : op >= MISER_OP_ADD_F32 ? SINGLE : DOUBLE;
}

static int float_read(unsigned op)
{
    return op == MISER_OP_AREF1_F64 || op == MISER_OP_LD_AREF1_F64 ||
           op == MISER_OP_AREF1_F32 || op == MISER_OP_LD_AREF1_F32;
}

static int constant_kind(value v)
{
    return is_flonum(v) ? DOUBLE : is_single_float(v) ? SINGLE : NO_FLOAT;
}

static int class_kind(unsigned class)
{
    return class == MISER_CLASS_DOUBLE_FLOAT ? DOUBLE
           : class == MISER_CLASS_SINGLE_FLOAT ? SINGLE : NO_FLOAT;
}

static int is_branch(unsigned op)
{
    return (op >= MISER_OP_JUMP && op <= MISER_OP_JUMP_IF_UNBOUND) || op == MISER_OP_STORE_JUMP;
}

static int is_generic_arithmetic(unsigned op)
{
    return op == MISER_OP_ADD || op == MISER_OP_SUB || op == MISER_OP_MUL || op == MISER_OP_LD_ADD;
}

static int is_comparison(unsigned op)
{
    return op == MISER_OP_LESS || op == MISER_OP_LESS_EQ || op == MISER_OP_GREATER ||
           op == MISER_OP_GREATER_EQ || op == MISER_OP_NUM_EQ || op == MISER_OP_LD_LESS ||
           op == MISER_OP_LD_LESS_EQ;
}

/* Every slot that op stores the accumulator in, or -1. */
static int stored_slot(unsigned op, const unsigned *p)
{
    return op >= MISER_OP_STA_0 && op <= MISER_OP_STA_15 ? (int)(op - MISER_OP_STA_0)
           : op == MISER_OP_STA || op == MISER_OP_STLD || op == MISER_OP_STLD_ARG ||
             op == MISER_OP_STORE_JUMP ? (int)p[0]
           : op == MISER_OP_STLD4 ? (int)(p[0] & 15) : -1;
}

/* What a loop with floats in registers can do. None of these can call Lisp,
 * collect, or give the interpreter a way back into the middle. */
static int fits_float_loop(unsigned op, const unsigned *p)
{
    if ((op >= MISER_OP_STA_0 && op <= MISER_OP_STA_15) || is_branch(op) || is_comparison(op) ||
        is_generic_arithmetic(op) || (op >= MISER_OP_ADD_FX && op <= MISER_OP_LD_AREF1_F32)) {
        return 1;
    }
    switch (op) {
    case MISER_OP_NOP: case MISER_OP_LDA: case MISER_OP_STA: case MISER_OP_MOVE: case MISER_OP_MOVE4:
    case MISER_OP_STLD: case MISER_OP_STLD4: case MISER_OP_LDA_CONST: case MISER_OP_LDA_FIXNUM:
    case MISER_OP_LDA_NIL: case MISER_OP_LDA_T: case MISER_OP_LDA_CLOSED: case MISER_OP_LDA_GLOBAL:
    case MISER_OP_RETURN: case MISER_OP_LD_RETURN: case MISER_OP_EQ: case MISER_OP_NOT:
    case MISER_OP_ADD_FIXNUM: case MISER_OP_LD_ADDI: case MISER_OP_LOGAND: case MISER_OP_LOGIOR:
    case MISER_OP_LOGXOR: case MISER_OP_SVREF: case MISER_OP_AREF1: case MISER_OP_LD_AREF1:
    case MISER_OP_SET_AREF1: case MISER_OP_VECTOR_LENGTH:
        return 1;
    case MISER_OP_CHECK_CLASS:
        return p[0] == MISER_CLASS_FIXNUM || class_kind(p[0]) || unsigned_byte_mask(p[0]) != 0;
    default:
        return 0;
    }
}

static uint32_t home_set(const struct float_loop *l, size_t first, size_t count)
{
    uint32_t set = 0;
    unsigned i;

    for (i = 0; i < l->n; i++) {
        if (l->slot[i] >= first && l->slot[i] - first < count) {
            set |= (uint32_t)1 << i;
        }
    }
    return set;
}

/* The slots and the accumulator that an instruction of a loop reads and
 * writes. */
static void slots_used(const struct float_loop *l, unsigned op, const unsigned *p,
                       uint32_t *reads, uint32_t *writes)
{
    const char *format = instructions[op].format;
    int stored = stored_slot(op, p);

    *reads = ACC_LIVE;
    *writes = 0;
    if (stored >= 0) {
        *writes = home_set(l, (size_t)stored, 1);
        if (op == MISER_OP_STLD || op == MISER_OP_STLD_ARG || op == MISER_OP_STLD4) {
            *reads |= home_set(l, op == MISER_OP_STLD4 ? p[0] >> 4 : p[1], 1);
            /* The accumulator is stored first. */
            *reads &= ~*writes;
        }
        return;
    }
    switch (op) {
    case MISER_OP_MOVE:
    case MISER_OP_MOVE4:
        *reads = home_set(l, op == MISER_OP_MOVE ? p[0] : p[0] & 15, 1);
        *writes = home_set(l, op == MISER_OP_MOVE ? p[1] : p[0] >> 4, 1);
        return;
    case MISER_OP_NOP:
    case MISER_OP_JUMP:
        *reads = 0;
        return;
    case MISER_OP_LDA: case MISER_OP_LDA_CONST: case MISER_OP_LDA_FIXNUM: case MISER_OP_LDA_NIL:
    case MISER_OP_LDA_T: case MISER_OP_LDA_CLOSED: case MISER_OP_LDA_GLOBAL: case MISER_OP_LD_RETURN:
    case MISER_OP_LD_LESS: case MISER_OP_LD_LESS_EQ: case MISER_OP_LD_ADDI: case MISER_OP_LD_ADD:
    case MISER_OP_LD_AREF1: case MISER_OP_LD_ADD_FX: case MISER_OP_LD_ADD_F64:
    case MISER_OP_LD_AREF1_F64: case MISER_OP_LD_ADD_F32: case MISER_OP_LD_AREF1_F32:
        *reads = 0;
        *writes = ACC_LIVE;
        break;
    }
    for (; *format; format++, p++) {
        if (*format == 'r') {
            *reads |= home_set(l, *p, 1);
        }
    }
}

/* An instruction of the function, for looking at all of its loops. */
struct step {
    unsigned pc, next;          /* bytecode offsets in the template */
    int64_t target;             /* of a branch or a landing, or -1 */
    int branch;
};

/* What can be read at pc before it is written. Outside of the loop, that is
 * anything. */
static uint32_t live_at(const struct float_loop *l, unsigned pc)
{
    return pc >= l->head && pc < l->end ? l->live[pc - l->head] : UINT16_MAX;
}

/* Find what is live at each instruction of the loop. If the function has a
 * landing, a trap can go there from anywhere, so all is live. */
static void find_live(const struct builder *b, struct float_loop *l, const struct step *steps,
                      unsigned first, unsigned last, int landings)
{
    int changed = 1;

    while (changed) {
        unsigned k;

        changed = 0;
        for (k = last + 1; k-- > first;) {
            const struct step *t = &steps[k];
            unsigned pc = t->pc - (unsigned)b->offset, p[3] = {0}, op = decode(b->start + pc, p);
            uint32_t reads, writes, live = 0;

            if (op != MISER_OP_JUMP && op != MISER_OP_STORE_JUMP && op != MISER_OP_RETURN &&
                op != MISER_OP_LD_RETURN) {
                live = live_at(l, t->next - (unsigned)b->offset);
            }
            if (t->branch) {
                /* This can be before the block, but is then outside too. */
                live |= t->target < (int64_t)b->offset ? UINT16_MAX
                                                       : live_at(l, (unsigned)t->target - (unsigned)b->offset);
            }
            slots_used(l, op, p, &reads, &writes);
            live = (live & ~(writes | writes << 16)) | reads | reads << 16 | (landings ? UINT16_MAX : 0);
            if (live != l->live[pc - l->head]) {
                l->live[pc - l->head] = live;
                changed = 1;
            }
        }
    }
}

/* The kind that a generic instruction can assume, as one operand is in a
 * register, or NO_FLOAT if none is or they differ. */
static int assumed_kind(const struct float_loop *l, const struct float_state *s, unsigned op,
                        const unsigned *p)
{
    int two = op == MISER_OP_LD_ADD || op == MISER_OP_LD_LESS || op == MISER_OP_LD_LESS_EQ;
    int left = home_kind(l, s, p[two]), right = two ? home_kind(l, s, p[0]) : s->acc;

    return left && right && left != right ? NO_FLOAT : left | right;
}

static void now_in(const struct float_loop *l, struct float_state *s, unsigned slot, int kind)
{
    int i = float_home(l, slot);

    if (i >= 0 && l->kind[i] == kind) {
        s->in |= (uint16_t)(1 << i);
    }
}

static void store_state(const struct float_loop *l, struct float_state *s, unsigned slot, int kind)
{
    int i = float_home(l, slot);

    if (i >= 0) {
        s->in &= (uint16_t)~(1 << i);
        if (kind) {
            now_in(l, s, slot, kind);
        }
    }
}

/* Where values are after an instruction. The emitters do just this. */
static struct float_state float_after(const struct float_loop *l, struct float_state s, unsigned op,
                                      const unsigned *p, const value *k)
{
    int stored = stored_slot(op, p), kind = float_instruction_kind(op);

    if (stored >= 0) {
        store_state(l, &s, (unsigned)stored, s.acc);
        if (op == MISER_OP_STLD || op == MISER_OP_STLD4) {
            s.acc = (unsigned char)home_kind(l, &s, op == MISER_OP_STLD ? p[1] : p[0] >> 4);
            s.boxed = 0;
        }
        return s;
    }
    switch (op) {
    case MISER_OP_NOP:
    case MISER_OP_SET_AREF1:
        return s;
    case MISER_OP_MOVE:
        store_state(l, &s, p[1], home_kind(l, &s, p[0]));
        return s;
    case MISER_OP_MOVE4:
        store_state(l, &s, p[0] >> 4, home_kind(l, &s, p[0] & 15));
        return s;
    case MISER_OP_LDA:
        s.acc = (unsigned char)home_kind(l, &s, p[0]);
        s.boxed = 0;
        return s;
    case MISER_OP_LDA_CONST:
        s.acc = (unsigned char)constant_kind(k[p[0]]);
        s.boxed = s.acc != NO_FLOAT;
        return s;
    case MISER_OP_CHECK_CLASS:
        if (s.acc && s.acc == class_kind(p[0])) {
            return s;
        }
        break;
    }
    if (is_branch(op)) {
        return s;
    }
    if (is_generic_arithmetic(op)) {
        kind = assumed_kind(l, &s, op, p);
    }
    s.acc = (unsigned char)kind;
    s.boxed = 0;
    if (kind && !float_read(op)) {
        now_in(l, &s, p[0], kind);
        if (op == MISER_OP_LD_ADD || op == MISER_OP_LD_ADD_F64 || op == MISER_OP_LD_ADD_F32) {
            now_in(l, &s, p[1], kind);
        }
    }
    return s;
}

/* Control can reach pc in state s. Keep only what all ways agree on. */
static int meet(const struct builder *b, struct float_loop *l, unsigned pc, struct float_state s)
{
    struct float_state *at = &b->points[pc].floats, old = *at;

    s.in &= (uint16_t)live_at(l, pc);
    if (!at->seen) {
        at->in = s.in;
        at->acc = s.acc;
        at->boxed = s.boxed;
        at->seen = 1;
        return 1;
    }
    at->in &= s.in;
    at->boxed &= s.boxed;
    if (at->acc != s.acc) {
        at->acc = NO_FLOAT;
        at->boxed = 0;
    }
    return at->in != old.in || at->acc != old.acc || at->boxed != old.boxed;
}

/* A fixnum that the instruction before pc has loaded, for a constant that
 * the program wrote as an integer. */
static int literal_at(const struct builder *b, unsigned pc, int *n)
{
    if (pc < 2 || b->points[pc].floats.entered || b->points[pc - 2].length != 2 ||
        b->start[pc - 2] != MISER_OP_LDA_FIXNUM) {
        return 0;
    }
    *n = (int8_t)b->start[pc - 1];
    return 1;
}

/* Choose the slots with the most typed uses. Return whether there is one. */
static int choose_homes(const struct builder *b, struct float_loop *l)
{
    struct {
        unsigned uses;
        unsigned char kind;
    } slots[256] = {{0, 0}};
    unsigned pc, i, before = 0;

    for (pc = l->head; pc < l->end; pc += b->points[pc].length) {
        unsigned p[3] = {0}, op = decode(b->start + pc, p);
        int kind = float_instruction_kind(op), stored = stored_slot(op, p);

        if (kind && !float_read(op)) {
            for (i = 0; i < (op == MISER_OP_LD_ADD_F64 || op == MISER_OP_LD_ADD_F32 ? 2u : 1u); i++) {
                if (p[i] < 256) {
                    slots[p[i]].uses++;
                    slots[p[i]].kind = (unsigned char)kind;
                }
            }
        }
        if (stored >= 0 && stored < 256 && before) {
            slots[stored].uses++;
            slots[stored].kind = (unsigned char)before;
        }
        if (op != MISER_OP_CHECK_CLASS && op != MISER_OP_SET_AREF1) {
            before = (unsigned)(kind ? kind : op == MISER_OP_LDA_CONST
                                                  ? constant_kind(b->constants[p[0]]) : NO_FLOAT);
        }
    }
    for (l->n = 0; l->n < FLOAT_HOMES; l->n++) {
        unsigned best = 0;

        for (i = 1; i < 256; i++) {
            if (slots[i].uses > slots[best].uses) {
                best = i;
            }
        }
        if (!slots[best].uses) {
            break;
        }
        l->slot[l->n] = best;
        l->kind[l->n] = slots[best].kind;
        slots[best].uses = 0;
    }
    return l->n > 0;
}

/* The homes whose slots surely hold floats of their kind when the loop
 * starts. A wrong guess leaves for the interpreter each time. */
static unsigned loaded_homes(const struct builder *b, const struct float_loop *l,
                             const unsigned char *code, const struct step *steps, unsigned n)
{
    unsigned set = 0, i, pc, k;

    for (i = 0; i < l->n; i++) {
        if (b->sample && l->slot[i] < b->sampled && constant_kind(b->sample[l->slot[i]]) == l->kind[i]) {
            set |= 1u << i;
        }
    }
    for (pc = l->head; pc < l->end; pc += b->points[pc].length) {
        unsigned p[3] = {0}, op = decode(b->start + pc, p);

        if (float_instruction_kind(op) && !float_read(op)) {
            set |= home_set(l, p[0], 1);
            if (op == MISER_OP_LD_ADD_F64 || op == MISER_OP_LD_ADD_F32) {
                set |= home_set(l, p[1], 1);
            }
        }
    }
    for (k = 0; k + 1 < n; k++) {
        unsigned p[3] = {0}, q[3] = {0}, op = decode(code + steps[k].pc, p);
        int stored = stored_slot(decode(code + steps[k].next, q), q);
        int home = stored < 0 ? -1 : float_home(l, (unsigned)stored);

        if (home >= 0 && op == MISER_OP_LDA_CONST && p[0] < b->nconstants &&
            constant_kind(b->constants[p[0]]) == l->kind[home]) {
            set |= 1u << home;
        }
    }
    return set;
}

static int surely_float(const struct builder *b, const struct float_loop *l,
                        const struct float_state *s, unsigned slot, int kind)
{
    return home_kind(l, s, slot) == kind || (b->sample && slot < b->sampled &&
                                             constant_kind(b->sample[slot]) == kind);
}

/* Find where every value of the loop is, or return 0. */
static int place_floats(struct builder *b, struct float_loop *l, const unsigned char *code,
                        const struct step *steps, unsigned n)
{
    struct float_state start = {0};
    unsigned pc;
    int changed = 1;

    start.in = (uint16_t)(loaded_homes(b, l, code, steps, n) & l->live[0] >> 16 & ((1u << l->n) - 1));
    for (pc = l->head; pc < l->end; pc += b->points[pc].length) {
        b->points[pc].floats.seen = 0;
    }
    meet(b, l, l->head, start);
    while (changed) {
        changed = 0;
        for (pc = l->head; pc < l->end; pc += b->points[pc].length) {
            unsigned p[3] = {0}, op = decode(b->start + pc, p), next = pc + b->points[pc].length;
            struct float_state s = b->points[pc].floats;

            if (!s.seen) {
                continue;
            }
            s = float_after(l, s, op, p, b->constants);
            if (is_branch(op)) {
                int64_t target = (int64_t)next + branch_delta(b->start + next, op != b->start[pc]);

                if (target >= l->head && target < l->end) {
                    changed |= meet(b, l, (unsigned)target, s);
                }
            }
            if (next < l->end && op != MISER_OP_JUMP && op != MISER_OP_STORE_JUMP &&
                op != MISER_OP_RETURN && op != MISER_OP_LD_RETURN) {
                changed |= meet(b, l, next, s);
            }
        }
    }
    l->written = 0;
    for (pc = l->head; pc < l->end; pc += b->points[pc].length) {
        unsigned p[3] = {0}, op = decode(b->start + pc, p);
        struct float_state s = b->points[pc].floats;
        int stored = stored_slot(op, p), kind = s.acc, i, literal;

        if (!s.seen) {
            continue;
        }
        if (op == MISER_OP_MOVE || op == MISER_OP_MOVE4) {
            stored = (int)(op == MISER_OP_MOVE ? p[1] : p[0] >> 4);
            kind = home_kind(l, &s, op == MISER_OP_MOVE ? p[0] : p[0] & 15);
        }
        i = stored < 0 ? -1 : float_home(l, (unsigned)stored);
        if (i >= 0 && kind == l->kind[i]) {
            l->written |= (uint16_t)(1 << i);
        }
        /* A sum of a float and something else calls the handler, so it would
         * leave the loop each time. */
        if (is_generic_arithmetic(op)) {
            int two = op == MISER_OP_LD_ADD, sum = assumed_kind(l, &s, op, p);

            if (!sum ? s.acc || home_kind(l, &s, p[0]) || home_kind(l, &s, p[two])
                     : !surely_float(b, l, &s, p[two], sum) ||
                       (two ? !surely_float(b, l, &s, p[0], sum)
                            : !s.acc && literal_at(b, pc, &literal))) {
                return 0;
            }
        }
    }
    return 1;
}

/* Look for loops of only such instructions, the outermost first, that no
 * branch enters but at the head. */
static void find_float_loops(struct builder *b, const unsigned char *code, unsigned length)
{
    struct step *steps = malloc((size_t)length * sizeof *steps);
    unsigned n = 0, pc, i, k, first;
    int landings = 0;

    for (pc = 0; steps && pc < length; pc = steps[n++].next) {
        struct step *t = &steps[n];
        unsigned p[3] = {0}, op;

        if (code[pc] >= MISER_OP_COUNT || instructions[code[pc]].length > length - pc) {
            break;
        }
        op = decode(code + pc, p);
        *t = (struct step){pc, pc + instructions[code[pc]].length, -1, is_branch(op)};
        if (t->branch || strchr(instructions[code[pc]].format, 'J')) {
            t->target = (int64_t)t->next +
                        branch_delta(code + t->next, strchr(instructions[code[pc]].format, 'J') != NULL);
            landings |= !t->branch;
        }
    }
    if (!steps || pc < length) {
        free(steps);
        return;
    }
    for (k = n; k-- > 0;) {
        struct float_loop *l;
        int64_t head = steps[k].target;
        unsigned next = steps[k].next, end = next - (unsigned)b->offset;
        int fits, floats = 0;

        if (!steps[k].branch || steps[k].pc < b->offset || next > b->offset + b->bytes ||
            head < (int64_t)b->offset || head > steps[k].pc) {
            continue;
        }
        fits = b->points[head - (int64_t)b->offset].length &&
               !float_loop_at(b, (unsigned)head - (unsigned)b->offset) &&
               !float_loop_at(b, steps[k].pc - (unsigned)b->offset);
        for (first = k + 1; fits && first > 0 && steps[first - 1].pc >= head; first--) {
            unsigned p[3] = {0}, op = decode(code + steps[first - 1].pc, p);

            fits = fits_float_loop(op, p) && operands_fit(op, p, b->frame, b->nconstants);
            floats |= float_instruction_kind(op) != NO_FLOAT;
        }
        for (i = 0; fits && floats && i < n; i++) {
            if (i < first || i > k) {
                /* A landing is also an entry. */
                fits = steps[i].target < head || steps[i].target >= next ||
                       (steps[i].target == head && steps[i].branch);
            }
        }
        if (!fits || !floats) {
            continue;
        }
        l = calloc(1, sizeof *l + (size_t)(next - head) * sizeof *l->live);
        if (!l) {
            break;
        }
        l->head = (unsigned)head - (unsigned)b->offset;
        l->end = end;
        for (i = first; i <= k; i++) {
            if (steps[i].branch && steps[i].target >= head && steps[i].target < next) {
                b->points[steps[i].target - (int64_t)b->offset].floats.entered = 1;
            }
        }
        b->points[l->head].floats.entered = 1;
        if (choose_homes(b, l)) {
            find_live(b, l, steps, first, k, landings);
            if (place_floats(b, l, code, steps, n)) {
                l->next = b->loops;
                b->loops = l;
                continue;
            }
        }
        free(l);
    }
    free(steps);
}

static void move_float(struct sljit_compiler *c, int to, int from)
{
    /* This copies a single too. A move of the whole register is faster, as
     * it does not have to merge or clear the high half. */
    if (to != from && sljit_emit_simd_mov(c, SLJIT_SIMD_LOAD | SLJIT_SIMD_REG_128 | SLJIT_SIMD_FLOAT |
                                                 SLJIT_SIMD_ELEM_64,
                                          to, from, 0) == SLJIT_ERR_UNSUPPORTED) {
        sljit_emit_fop1(c, SLJIT_MOV_F64, to, 0, from, 0);
    }
}

/* Put the float in a register into ACC. It is always immediate. */
static void pack_float(struct sljit_compiler *c, int freg, int kind)
{
    if (kind == SINGLE) {
        sljit_emit_fcopy(c, SLJIT_COPY32_FROM_F32, freg, TMP);
        pack_single(c);
    } else {
        sljit_emit_fcopy(c, SLJIT_COPY_FROM_F64, freg, TMP);
        sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, TMP, 0, SLJIT_IMM, INT64_MAX);
        pack_double(c, sljit_emit_jump(c, SLJIT_ZERO));
    }
}

static void pack_acc(struct builder *b, const struct float_state *s)
{
    if (s->acc && !s->boxed) {
        pack_float(b->c, SLJIT_FR0, s->acc);
    }
}

/* Bring the frame up to date for these homes, and keep ACC. */
static void save_homes(struct builder *b, const struct float_loop *l, unsigned set)
{
    unsigned i;

    if (!set) {
        return;
    }
    sljit_emit_op1(b->c, SLJIT_MOV, HEADER, 0, ACC, 0);
    for (i = 0; i < l->n; i++) {
        if (set >> i & 1) {
            pack_float(b->c, FLOAT_HOME(i), l->kind[i]);
            sljit_emit_op1(b->c, SLJIT_MOV, SLOT(l->slot[i]), ACC, 0);
        }
    }
    sljit_emit_op1(b->c, SLJIT_MOV, ACC, 0, HEADER, 0);
}

/* What has to move on the way to target. */
static int float_moves(const struct builder *b, const struct float_loop *from,
                       const struct float_state *s, unsigned target, unsigned *save, unsigned *load)
{
    const struct float_loop *to = target < b->bytes ? float_loop_at(b, target) : NULL;
    const struct float_state *there = to ? &b->points[target].floats : NULL;
    uint32_t live = from ? live_at(from, target) : 0;

    *save = *load = 0;
    if (from) {
        *save = s->in & live & from->written;
        if (to == from) {
            *save &= ~(unsigned)there->in;
        }
    }
    if (to && to != from) {
        *load = there->in;
    }
    return from && s->acc && !s->boxed && (live & ACC_LIVE) && (to != from || !there->acc);
}

static void move_floats(struct builder *b, const struct float_loop *from,
                        const struct float_state *s, unsigned target)
{
    struct sljit_compiler *c = b->c;
    const struct float_loop *to = target < b->bytes ? float_loop_at(b, target) : NULL;
    unsigned save, load, i;
    int pack = float_moves(b, from, s, target, &save, &load);

    save_homes(b, from, save);
    if (pack) {
        pack_acc(b, s);
    }
    for (i = 0; load >> i; i++) {
        if (load >> i & 1) {
            int single = to->kind[i] == SINGLE;

            sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(to->slot[i]));
            sljit_emit_op2(c, SLJIT_AND, TMP, 0, A, 0, SLJIT_IMM,
                           single ? MISER_IMMEDIATE_SUBTAG_MASK : MISER_FIXNUM_TAG_MASK);
            tagged_exit(b, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM,
                                          single ? MISER_SINGLE_FLOAT_SUBTAG : MISER_FLONUM_TAG), target);
            unpack_float(c, A, FLOAT_HOME(i), single);
        }
    }
}

/* Link a branch from the instruction at pc, which leaves the state s. */
static void float_branch(struct builder *b, struct sljit_jump *jump, unsigned target,
                         const struct float_state *s)
{
    unsigned save, load;
    int native = target < b->bytes;
    struct float_edge *e;

    if (!float_moves(b, b->loop, s, target, &save, &load) && !save && !load) {
        patch(b, jump, target, native);
        return;
    }
    e = sljit_alloc_memory(b->c, sizeof *e);
    if (e) {
        *e = (struct float_edge){jump, target, b->loop, *s, b->edges};
        b->edges = e;
    }
    if (native) {
        patch(b, NULL, target, 1);
    }
}

static void link_float_edges(struct builder *b)
{
    struct float_edge *e;

    for (e = b->edges; e; e = e->next) {
        sljit_set_label(e->jump, sljit_emit_label(b->c));
        move_floats(b, e->from, &e->state, e->target);
        if (e->target < b->bytes) {
            jump_to(b->c, b->points[e->target].label);
        } else {
            resume_at(b, e->target, b->leave);
        }
    }
}

/* At an exit in a loop, bring the frame up to date. Return whether this has
 * emitted all of the exit. */
static int spill_floats_at(struct builder *b, unsigned pc)
{
    enum { SPILL_SINGLE = 1 << 14, SPILL_DOUBLE = 1 << 15 };
    struct sljit_compiler *c = b->c;
    struct float_loop *l = pc < b->bytes ? float_loop_at(b, pc) : NULL;
    const struct float_state *s = &b->points[pc < b->bytes ? pc : 0].floats;
    struct sljit_jump *skip;
    unsigned set, i;

    if (!l) {
        return 0;
    }
    set = s->in & l->written;
    if (s->acc && !s->boxed && (live_at(l, pc) & ACC_LIVE)) {
        set |= s->acc == SINGLE ? SPILL_SINGLE : SPILL_DOUBLE;
    }
    if (!set) {
        return 0;
    }
    sljit_emit_op1(c, SLJIT_MOV_U32, A, 0, SLJIT_IMM, pc);
    sljit_emit_op1(c, SLJIT_MOV_U32, B, 0, SLJIT_IMM, set);
    if (l->spill) {
        jump_to(c, l->spill);
        return 1;
    }
    l->spill = sljit_emit_label(c);
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, ACC, 0);
    for (i = 0; i < l->n; i++) {
        if (l->written >> i & 1) {
            sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, B, 0, SLJIT_IMM, (sljit_sw)1 << i);
            skip = sljit_emit_jump(c, SLJIT_ZERO);
            pack_float(c, FLOAT_HOME(i), l->kind[i]);
            sljit_emit_op1(c, SLJIT_MOV, SLOT(l->slot[i]), ACC, 0);
            sljit_set_label(skip, sljit_emit_label(c));
        }
    }
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, HEADER, 0);
    for (i = SINGLE; i >= DOUBLE; i--) {
        sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, B, 0, SLJIT_IMM,
                        i == SINGLE ? SPILL_SINGLE : SPILL_DOUBLE);
        skip = sljit_emit_jump(c, SLJIT_ZERO);
        pack_float(c, SLJIT_FR0, (int)i);
        sljit_set_label(skip, sljit_emit_label(c));
    }
    jump_to(c, b->leave);
    return 1;
}

static void check_float_result(struct builder *b, int freg, int kind)
{
    if (kind == SINGLE) {
        single_result(b, freg, 0);
    } else {
        double_result(b, freg, 0);
    }
}

/* The register with the float in slot, which is the spare one if the slot
 * has no home. */
static int float_operand(struct builder *b, const struct float_state *s, unsigned slot, int kind,
                         int spare)
{
    int i = float_home(b->loop, slot);

    if (i >= 0 && b->loop->kind[i] == kind) {
        spare = FLOAT_HOME(i);
    } else if (i >= 0 && (s->in >> i & 1)) {
        save_homes(b, b->loop, 1u << i);
    }
    if (home_kind(b->loop, s, slot) != kind) {
        float_slot(b, slot, spare, kind == SINGLE);
    }
    return spare;
}

/* FR0 can hold a float that read_float has not checked, but every result is.
 * An exit needs FR0 as it was, so the result replaces it last. */
static void float_instruction_code(struct builder *b, const struct float_state *s, unsigned op,
                                   const unsigned *p, int kind)
{
    struct sljit_compiler *c = b->c;
    int two = op == MISER_OP_LD_ADD || op == MISER_OP_LD_ADD_F64 || op == MISER_OP_LD_ADD_F32;
    int x = SLJIT_FR0, y, right = register_on_right(op);
    unsigned base = is_generic_arithmetic(op) ? op : float_operation(op);

    if (two) {
        /* This replaces the accumulator, so FR0 is free. */
        base = MISER_OP_ADD;
        x = float_operand(b, s, p[1], kind, SLJIT_FR0);
    } else if (s->acc != kind) {
        pack_acc(b, s);
        float_input(b, ACC, SLJIT_FR0, kind == SINGLE);
    }
    y = float_operand(b, s, p[0], kind, SLJIT_FR1);
    sljit_emit_fop2(c, float_op(base) | (kind == SINGLE ? SLJIT_32 : 0), SLJIT_FR1, 0,
                    right ? x : y, 0, right ? y : x, 0);
    check_float_result(b, SLJIT_FR1, kind);
    move_float(c, SLJIT_FR0, SLJIT_FR1);
}

/* Store FR0 in a vector of its kind. Return the jump for any other. */
static struct sljit_jump *store_float(struct builder *b, const unsigned *p, int kind)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *other;

    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
    sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(p[1]));
    check_fixnum(b, B);
    check_tag(b, A, MISER_LOWTAG_MASK, MISER_OBJECT_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(A), -MISER_OBJECT_LOWTAG);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_WIDETAG_MASK);
    other = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM,
                           kind == SINGLE ? MISER_WIDETAG_SINGLE_FLOAT_VECTOR
                                          : MISER_WIDETAG_DOUBLE_FLOAT_VECTOR);
    sljit_emit_op2(c, SLJIT_LSHR, HEADER, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
    vector_address(b);
    sljit_emit_fop1(c, kind == SINGLE ? SLJIT_MOV_F32 : SLJIT_MOV_F64,
                    SLJIT_MEM2(A, B), kind == SINGLE ? 2 : 3, SLJIT_FR0, 0);
    return other;
}

/* Read a vector into FR0, together with the arithmetic or the store that
 * uses the float. A float that has to be boxed can then stay as it is, and
 * every guard restarts at the read. Return the offset of the next one, and
 * set *after if this took in another. */
static unsigned read_float(struct builder *b, unsigned op, const unsigned *p, unsigned next, int kind,
                           struct float_state *after)
{
    struct sljit_compiler *c = b->c;
    unsigned end = b->loop->end, q[3] = {0}, use;

    if (op == MISER_OP_LD_AREF1_F64 || op == MISER_OP_LD_AREF1_F32) {
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(*p++));
    } else {
        sljit_emit_op1(c, SLJIT_MOV, B, 0, ACC, 0);
    }
    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
    check_fixnum(b, B);
    check_tag(b, A, MISER_LOWTAG_MASK, MISER_OBJECT_LOWTAG);
    load_length(b, MISER_OBJECT_LOWTAG, kind == SINGLE ? MISER_WIDETAG_SINGLE_FLOAT_VECTOR
                                                       : MISER_WIDETAG_DOUBLE_FLOAT_VECTOR);
    vector_address(b);
    sljit_emit_fop1(c, kind == SINGLE ? SLJIT_MOV_F32 : SLJIT_MOV_F64, SLJIT_FR0, 0,
                    SLJIT_MEM2(A, B), kind == SINGLE ? 2 : 3);
    while (next < end && b->start[next] == MISER_OP_CHECK_CLASS &&
           class_kind(b->start[next + 1]) == kind && !b->points[next].floats.entered) {
        next += b->points[next].length;
    }
    if (next < end && !b->points[next].floats.entered) {
        use = decode(b->start + next, q);
        if (float_instruction_kind(use) == kind && !float_read(use) &&
            use != MISER_OP_LD_ADD_F64 && use != MISER_OP_LD_ADD_F32) {
            float_instruction_code(b, &b->points[next].floats, use, q, kind);
            *after = float_after(b->loop, b->points[next].floats, use, q, b->constants);
            return next + b->points[next].length;
        }
    }
    check_float_result(b, SLJIT_FR0, kind);
    return next;
}

/* Compare when one operand is in a register. The other one can be anything. */
static void compare_floats(struct builder *b, const struct float_state *s, unsigned op,
                           const unsigned *p, int kind)
{
    struct sljit_compiler *c = b->c;
    int two = op == MISER_OP_LD_LESS || op == MISER_OP_LD_LESS_EQ;
    unsigned left = p[two];
    int x = SLJIT_FR1, y = SLJIT_FR1, literal, condition;
    struct sljit_jump *other = NULL, *done;

    if (home_kind(b->loop, s, left)) {
        x = FLOAT_HOME(float_home(b->loop, left));
    }
    if (!two && s->acc) {
        y = SLJIT_FR0;
    } else if (two && home_kind(b->loop, s, p[0])) {
        y = FLOAT_HOME(float_home(b->loop, p[0]));
    }
    if (x == SLJIT_FR1 || y == SLJIT_FR1) {
        if (y == SLJIT_FR1 && !two && literal_at(b, b->pc, &literal)) {
            if (kind == SINGLE) {
                sljit_emit_fset32(c, y, (float)literal);
            } else {
                sljit_emit_fset64(c, y, (double)literal);
            }
        } else {
            if (x == SLJIT_FR1) {
                sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(left));
            } else if (two) {
                sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
            } else {
                sljit_emit_op1(c, SLJIT_MOV, A, 0, ACC, 0);
            }
            sljit_emit_op2(c, SLJIT_AND, TMP, 0, A, 0, SLJIT_IMM,
                           kind == SINGLE ? MISER_IMMEDIATE_SUBTAG_MASK : MISER_FIXNUM_TAG_MASK);
            other = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM,
                                   kind == SINGLE ? MISER_SINGLE_FLOAT_SUBTAG : MISER_FLONUM_TAG);
            unpack_float(c, A, SLJIT_FR1, kind == SINGLE);
        }
    }
    condition = op == MISER_OP_LESS || op == MISER_OP_LD_LESS ? SLJIT_ORDERED_LESS
                : op == MISER_OP_LESS_EQ || op == MISER_OP_LD_LESS_EQ ? SLJIT_ORDERED_LESS_EQUAL
                : op == MISER_OP_GREATER ? SLJIT_ORDERED_GREATER
                : op == MISER_OP_GREATER_EQ ? SLJIT_ORDERED_GREATER_EQUAL : SLJIT_ORDERED_EQUAL;
    sljit_emit_fop1(c, SLJIT_CMP_F64 | (kind == SINGLE ? SLJIT_32 : 0) | SLJIT_SET(condition & ~1),
                    x, 0, y, 0);
    sljit_emit_select(c, condition, ACC, T_REG, 0, NIL_REG);
    if (!other) {
        return;
    }
    done = sljit_emit_jump(c, SLJIT_JUMP);

    /* A is the operand that is not a float of this kind. */
    sljit_set_label(other, sljit_emit_label(c));
    keep_floats(b, 0);
    sljit_emit_op1(c, SLJIT_MOV, FIELD(acc), ACC, 0);
    pack_float(c, x == SLJIT_FR1 ? y : x, kind);
    if (x == SLJIT_FR1) {
        sljit_emit_op1(c, SLJIT_MOV, B, 0, ACC, 0);
    } else {
        sljit_emit_op1(c, SLJIT_MOV, B, 0, A, 0);
        sljit_emit_op1(c, SLJIT_MOV, A, 0, ACC, 0);
    }
    sljit_emit_op1(c, SLJIT_MOV32, TMP, 0, SLJIT_IMM, op);
    CALL(c, SLJIT_ARGS3(W, W, W, 32), number_compare);
    keep_floats(b, 1);
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));
    guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
    sljit_set_label(done, sljit_emit_label(c));
}

static void store_acc(struct builder *b, const struct float_state *s, unsigned slot)
{
    int i = float_home(b->loop, slot);

    set_reg_tag(b, slot, s->acc ? 0 : b->acc_tag);
    if (i >= 0 && s->acc == b->loop->kind[i]) {
        move_float(b->c, FLOAT_HOME(i), SLJIT_FR0);
        return;
    }
    pack_acc(b, s);
    sljit_emit_op1(b->c, SLJIT_MOV, SLOT(slot), ACC, 0);
}

static void load_acc(struct builder *b, const struct float_state *s, unsigned slot)
{
    if (home_kind(b->loop, s, slot)) {
        b->acc_tag = 0;
        move_float(b->c, SLJIT_FR0, FLOAT_HOME(float_home(b->loop, slot)));
    } else {
        b->acc_tag = reg_tag(b, slot);
        sljit_emit_op1(b->c, SLJIT_MOV, ACC, 0, SLOT(slot));
    }
}

/* Emit an instruction that moves floats or computes with them, and return
 * the offset of the next one. Return 0 for any other, whose operands are
 * then in ACC and the frame. */
static unsigned float_loop_instruction(struct builder *b, unsigned op, const unsigned *p,
                                       const value *k, unsigned next, struct float_state *after)
{
    struct sljit_compiler *c = b->c;
    struct float_state s = b->points[b->pc].floats, between;
    int stored = stored_slot(op, p), kind = float_instruction_kind(op);
    uint32_t reads, writes;

    if (kind) {
        b->acc_tag = 0;
        if (float_read(op)) {
            return read_float(b, op, p, next, kind, after);
        }
        float_instruction_code(b, &s, op, p, kind);
        return next;
    }
    if (is_generic_arithmetic(op) || is_comparison(op)) {
        kind = assumed_kind(b->loop, &s, op, p);
        if (kind) {
            b->acc_tag = 0;
            if (is_comparison(op)) {
                compare_floats(b, &s, op, p, kind);
            } else {
                float_instruction_code(b, &s, op, p, kind);
            }
            return next;
        }
    }
    if (stored >= 0 && op != MISER_OP_STORE_JUMP) {
        store_acc(b, &s, (unsigned)stored);
        if (op == MISER_OP_STLD || op == MISER_OP_STLD4) {
            between = s;
            store_state(b->loop, &between, (unsigned)stored, s.acc);
            load_acc(b, &between, op == MISER_OP_STLD ? p[1] : p[0] >> 4);
        }
        return next;
    }
    switch (op) {
    case MISER_OP_LDA:
        load_acc(b, &s, p[0]);
        return next;
    case MISER_OP_MOVE:
    case MISER_OP_MOVE4: {
        unsigned from = op == MISER_OP_MOVE ? p[0] : p[0] & 15;
        unsigned to = op == MISER_OP_MOVE ? p[1] : p[0] >> 4;
        int home = float_home(b->loop, to);

        kind = home_kind(b->loop, &s, from);
        if (!kind) {
            break;
        }
        set_reg_tag(b, to, 0);
        if (home >= 0 && b->loop->kind[home] == kind) {
            move_float(c, FLOAT_HOME(home), FLOAT_HOME(float_home(b->loop, from)));
        } else {
            save_homes(b, b->loop, home_set(b->loop, from, 1));
            sljit_emit_op1(c, SLJIT_MOV, SLOT(to), SLOT(from));
        }
        return next;
    }
    case MISER_OP_LDA_CONST:
        kind = constant_kind(k[p[0]]);
        if (kind == SINGLE) {
            sljit_emit_fset32(c, SLJIT_FR0, single_float_value(k[p[0]]));
        } else if (kind) {
            sljit_emit_fset64(c, SLJIT_FR0, flonum_value(k[p[0]]));
        }
        return 0;
    case MISER_OP_CHECK_CLASS:
        if (s.acc && s.acc == class_kind(p[0])) {
            return next;
        }
        break;
    case MISER_OP_SET_AREF1:
        if (s.acc && !home_kind(b->loop, &s, p[0]) && !home_kind(b->loop, &s, p[1])) {
            struct sljit_jump *other = store_float(b, p, s.acc);
            struct sljit_jump *done = sljit_emit_jump(c, SLJIT_JUMP);

            sljit_set_label(other, sljit_emit_label(c));
            pack_acc(b, &s);
            instruction(b, op, p, k);
            sljit_set_label(done, sljit_emit_label(c));
            return next;
        }
        break;
    }
    slots_used(b->loop, op, p, &reads, &writes);
    save_homes(b, b->loop, s.in & reads & b->loop->written);
    if (reads & ACC_LIVE) {
        pack_acc(b, &s);
    }
    return 0;
}

/* Go back to the interpreter at the offset in A, and store the state that
 * native code only keeps in registers. If the interpreter can continue in
 * native code after that instruction, HEADER is the address. */
static void emit_exit_code(struct builder *b)
{
    struct sljit_compiler *c = b->c;

    b->leave_next = sljit_emit_label(c);
    sljit_emit_op1(c, SLJIT_MOV_P, FIELD(jit_next), HEADER, 0);
    b->leave = sljit_emit_label(c);
    sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM, to_signed((uintptr_t)b->start));
    sljit_emit_op1(c, SLJIT_MOV, FIELD(acc), ACC, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, FIELD(fp), FP, 0);
    sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, FP, 0, SLJIT_IMM, (sljit_sw)b->frame * WORD_BYTES);
    sljit_emit_op1(c, SLJIT_MOV_P, FIELD(sp), HEADER, 0);
    sljit_emit_op1(c, SLJIT_MOV_U32, FIELD(jit_head), HEAD, 0);
    sljit_emit_return(c, SLJIT_MOV_P, A, 0);
}

static struct sljit_jump *branch(struct sljit_compiler *c, unsigned op, const unsigned *p)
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
        if (p->jump) {
            sljit_set_label(p->jump, label);
        }
        b->branches = p->next;
    }
    return 0;
}

/* Use native labels directly for forward branches within the fragment.
 * Schedule the jump itself for an exit or a back edge that must poll. */
static int emit_switch(struct builder *b, const value *k, size_t constants,
                       unsigned *next, struct jump_table **tables)
{
    struct sljit_compiler *c = b->c;
    const unsigned char *p = b->start + b->pc + 1;
    unsigned index = u16(p), n = u16(p + 2);
    unsigned first = *next, stride, op, i;
    struct jump_table *table;
    struct sljit_jump *base, *miss, *wrong_type = NULL;
    value selector;

    if (index >= constants || !n || first >= b->bytes) {
        return 0;
    }
    op = b->start[first];
    if (op != MISER_OP_JUMP && op != MISER_OP_JUMP_W) {
        return 0;
    }
    stride = instructions[op].length;
    *next = first + n * stride;
    if (*next > b->bytes) {
        return 0;
    }
    for (i = first; i < *next; i += stride) {
        int32_t delta;
        unsigned dest;

        if (b->start[i] != op) {
            return 0;
        }
        delta = branch_delta(b->start + i + stride, op == MISER_OP_JUMP_W);
        dest = i + stride + (unsigned)delta;
        b->points[i].destination = delta >= 0 && dest < b->bytes && b->points[dest].length &&
                                   !float_loop_at(b, dest) ? dest : i;
    }
    selector = k[index];
    /* For a short run of single symbol keys, native comparisons cost
     * less than a call to the hash probe. Keys are in clause order. */
    if (n <= 16 && is_type(selector, MISER_WIDETAG_SIMPLE_VECTOR) &&
        header_length(obj(selector)[0]) == n + 2 && obj(selector)[1] == vm.nil) {
        for (i = 0; i < n; i++) {
            patch(b, sljit_emit_cmp(c, SLJIT_EQUAL, ACC, 0, SLJIT_IMM, to_signed(obj(selector)[3 + i])),
                  b->points[first + i * stride].destination, 1);
        }
        return 1;
    }
    if (n > 3 && (is_fixnum(selector) || is_character(selector))) {
        /* Subtraction cancels the tag only when the key has the right type.
         * The unsigned range check below also rejects keys below the base. */
        int chars = is_character(selector);
        sljit_emit_op2(c, SLJIT_SUB, A, 0, ACC, 0, SLJIT_IMM, to_signed(selector));
        sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, A, 0, SLJIT_IMM,
                        chars ? MISER_IMMEDIATE_SUBTAG_MASK : MISER_FIXNUM_TAG_MASK);
        wrong_type = sljit_emit_jump(c, SLJIT_NOT_ZERO);
        sljit_emit_op2(c, SLJIT_LSHR, A, 0, A, 0, SLJIT_IMM,
                       chars ? MISER_IMMEDIATE_PAYLOAD_SHIFT : MISER_FIXNUM_TAG_BITS);
    } else {
        sljit_emit_op1(c, SLJIT_MOV, A, 0, ACC, 0);
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLJIT_IMM, to_signed(selector));
        sljit_emit_op1(c, SLJIT_MOV32, TMP, 0, SLJIT_IMM, n);
        CALL(c, SLJIT_ARGS3(32, W, W, 32), switch_index);
        sljit_emit_op1(c, SLJIT_MOV_U32, A, 0, A, 0);
    }
    /* Several keys often share a single arm. */
    if (n <= 3) {
        for (i = 0; i < n; i++) {
            patch(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, i),
                  b->points[first + i * stride].destination, 1);
        }
        return 1;
    }
    table = sljit_alloc_memory(c, sizeof *table);
    if (!table) {
        return 0;
    }
    *table = (struct jump_table){.data.size = n * sizeof(sljit_uw), .first = first,
                                 .stride = stride, .next = *tables};
    *tables = table;
    for (i = first; i < *next; i += stride) {
        patch(b, NULL, b->points[i].destination, 1);
    }
    miss = sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, A, 0, SLJIT_IMM, n);
    base = sljit_emit_op_addr(c, SLJIT_MOV_ABS_ADDR, B, 0);
    sljit_emit_ijump(c, SLJIT_JUMP, SLJIT_MEM2(B, A), SLJIT_WORD_SHIFT);
    sljit_set_label(base, sljit_emit_aligned_label(c, SLJIT_LABEL_ALIGN_W, &table->data));
    sljit_set_label(miss, sljit_emit_label(c));
    if (wrong_type) {
        sljit_set_label(wrong_type, sljit_emit_label(c));
    }
    return 1;
}

static void fill_tables(struct sljit_compiler *c, struct jump_table *table, struct point *points)
{
    sljit_sw offset = sljit_get_executable_offset(c);

    for (; table; table = table->next) {
        sljit_uw addr = sljit_get_label_abs_addr(table->data.u.label);
        sljit_uw size = table->data.size, i;
        sljit_uw *entries = sljit_read_only_buffer_start_writing(addr, size, offset);

        for (i = 0; i < size / sizeof *entries; i++) {
            unsigned target = points[table->first + i * table->stride].destination;
            entries[i] = sljit_get_label_addr(points[target].label);
        }
        sljit_read_only_buffer_end_writing(addr, size, offset);
    }
}

/* The interpreter can hand control back after these instructions. Don't
 * cross a control transfer or bounce back just to execute a return. */
static int can_resume(const unsigned char *start, unsigned pc, unsigned bytes)
{
    unsigned op = narrow_form(start[pc]), next = pc + instructions[start[pc]].length;

    if (next >= bytes || start[next] == MISER_OP_RETURN || start[next] == MISER_OP_LD_RETURN ||
        start[next] == MISER_OP_RETURN_MV) {
        return 0;
    }
    return op == MISER_OP_CALL || op == MISER_OP_CALL_GLOBAL || op == MISER_OP_APPLY ||
           op == MISER_OP_CALL_PRIM || op == MISER_OP_MAKE_CELL || op == MISER_OP_MAKE_CLOSURE ||
           op == MISER_OP_CONS || op == MISER_OP_ALLOCATE || op == MISER_OP_ALLOCATE_VECTOR ||
           op == MISER_OP_BIND || op == MISER_OP_BIND_X || op == MISER_OP_MV_LIST ||
           op == MISER_OP_EXIT_POINT;
}

static int takes_list(unsigned op)
{
    return op == MISER_OP_CAR || op == MISER_OP_CDR || op == MISER_OP_LD_CAR ||
           op == MISER_OP_LD_CDR;
}

static void link_exits(struct builder *b, unsigned bytes)
{
    struct patch *p;
    struct sljit_label *exit = NULL;
    unsigned last = 0;
    int tagged = 0;

    for (p = b->exits; p; p = p->next) {
        /* All guards for one instruction share its exit. */
        if (!exit || last != p->target || tagged != p->tagged) {
            int resumable;

            exit = sljit_emit_label(b->c);
            last = p->target;
            tagged = p->tagged;
            if (last < bytes && takes_list(b->start[last]) &&
                last + b->points[last].length < bytes &&
                !float_loop_at(b, last + b->points[last].length)) {
                /* The object, in A, is not a cons. The end of a list is
                 * too common to leave for. */
                struct sljit_jump *other = sljit_emit_cmp(b->c, SLJIT_NOT_EQUAL, A, 0, NIL_REG, 0);

                sljit_emit_op1(b->c, SLJIT_MOV, ACC, 0, NIL_REG, 0);
                jump_to(b->c, b->points[last + b->points[last].length].label);
                sljit_set_label(other, sljit_emit_label(b->c));
            }
            resumable = last < bytes && can_resume(b->start, last, bytes) &&
                        !float_loop_at(b, last + b->points[last].length);
            if (resumable) {
                sljit_set_label(sljit_emit_op_addr(b->c, SLJIT_MOV_ADDR, HEADER, 0),
                                b->points[last + b->points[last].length].label);
            }
            if (tagged || !spill_floats_at(b, last)) {
                resume_at(b, last, resumable ? b->leave_next : b->leave);
            }
        }
        sljit_set_label(p->jump, exit);
    }
}

/* Read the parameter descriptor of ENTRY, if native code can enter it, into
 * *block and return its words, or else NULL. */
static const value *direct_parameters(const value *k, unsigned index, size_t constants,
                                      size_t frame, struct native_code *block)
{
    const value *d;
    size_t length, required, optional, key_words, rest;

    if (index >= constants || !is_type(k[index], MISER_WIDETAG_SIMPLE_VECTOR)) {
        return NULL;
    }
    d = obj(k[index]);
    length = header_length(d[0]);
    if (length < 5 || !is_fixnum(d[1]) || !is_fixnum(d[2])) {
        return NULL;
    }
    required = (size_t)fixnum_value(d[1]);
    optional = (size_t)fixnum_value(d[2]);
    rest = d[3] != vm.nil;
    if (optional > MAX_OPTIONAL || length - 5 < optional) {
        return NULL;
    }
    key_words = length - 5 - optional;
    if (key_words % 2 || key_words > 2 * MAX_KEYS || (d[4] != vm.nil) != (key_words != 0) ||
        required + optional + rest + key_words / 2 > frame) {
        return NULL;
    }
    block->arity = (uint32_t)required;
    block->optional = (uint32_t)optional;
    block->positional = (uint32_t)((required + optional) * WORD_BYTES);
    block->rest = (uint32_t)rest;
    block->keys = d + 6 + optional;
    block->keys_end = block->keys + key_words;
    block->key_bytes = (uint32_t)(key_words / 2 * WORD_BYTES);
    block->allow_other_keys = d[5] != vm.nil;
    return d;
}

/* For a tail call, move COUNT arguments from the address in HEADER. */
static void emit_move_arguments(struct sljit_compiler *c, unsigned count)
{
    unsigned i;

    if (count <= 16) {
        for (i = 0; i + 1 < count; i += 2) {
            sljit_emit_mem(c, SLJIT_MOV, SLJIT_REG_PAIR(A, X), WORD(HEADER, i));
            sljit_emit_mem(c, SLJIT_MOV | SLJIT_MEM_STORE, SLJIT_REG_PAIR(A, X), SLOT(i));
        }
        if (i < count) {
            sljit_emit_op1(c, SLJIT_MOV, SLOT(i), WORD(HEADER, i));
        }
    } else {
        struct sljit_label *loop;

        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_IMM, 0);
        loop = sljit_emit_label(c);
        sljit_emit_op1(c, SLJIT_MOV, X, 0, SLJIT_MEM2(HEADER, A), SLJIT_WORD_SHIFT);
        sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM2(FP, A), SLJIT_WORD_SHIFT, X, 0);
        sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM, 1);
        sljit_set_label(sljit_emit_cmp(c, SLJIT_LESS, A, 0, SLJIT_IMM, count), loop);
    }
}

/* Store REG in the slots from I to END, two at a time, which takes two
 * registers: X becomes the other one. */
static void emit_fill(struct sljit_compiler *c, unsigned i, unsigned end, int reg)
{
    if (i + 1 < end) {
        sljit_emit_op1(c, SLJIT_MOV, X, 0, reg, 0);
    }
    for (; i + 1 < end; i += 2) {
        sljit_emit_mem(c, SLJIT_MOV | SLJIT_MEM_STORE, SLJIT_REG_PAIR(reg, X), SLOT(i));
    }
    if (i < end) {
        sljit_emit_op1(c, SLJIT_MOV, SLOT(i), reg, 0);
    }
}

/* A direct call with just positional arguments enters here, with them in
 * place or, for a tail call, at the address in HEADER. The site in B says
 * how many of the last OPTIONAL there are; the rest get DEFAULTS. A call that
 * has given all parameters their values has entries of its own. */
static void emit_entries(struct builder *b, const struct native_code *block,
                         const value *defaults)
{
    struct sljit_compiler *c = b->c;
    struct sljit_label *loop;
    struct sljit_jump *missing[MAX_OPTIONAL], *supplied, *supplied_too, *full = NULL;
    unsigned required = block->arity, optional = block->optional;
    unsigned i, arity = required + optional, end = (unsigned)b->frame;
    unsigned keys = block->key_bytes / WORD_BYTES;

    if (block->rest || keys) {
        b->full_tail_entry = sljit_emit_label(c);
        emit_move_arguments(c, arity + block->rest + keys);
        b->full_entry = sljit_emit_label(c);
        full = sljit_emit_jump(c, SLJIT_JUMP);
    }
    b->tail_entry = sljit_emit_label(c);
    emit_move_arguments(c, arity);
    b->entry = sljit_emit_label(c);
    if (optional) {
        /* Mostly they are all the same: load that value just once. */
        int reg = HEADER, same = optional > 1;

        for (i = 1; i < optional; i++) {
            same &= defaults[i] == defaults[0];
        }
        if (same && defaults[0] == vm.nil) {
            reg = NIL_REG;
        } else if (same) {
            sljit_emit_op1(c, SLJIT_MOV, reg, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)&defaults[0]);
        }
        sljit_emit_op1(c, SLJIT_MOV_U32, A, 0, SITE(count));
        for (i = 0; i < optional; i++) {
            missing[i] = sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, required + i);
        }
        supplied = sljit_emit_jump(c, SLJIT_JUMP);
        if (same) {
            struct sljit_label *even[MAX_OPTIONAL + 1];

            /* Two at a time to the last. An odd number starts with one more. */
            for (i = optional % 2; i < optional; i += 2) {
                even[i] = sljit_emit_label(c);
                sljit_set_label(missing[i], even[i]);
                emit_fill(c, required + i, required + i + 2, reg);
            }
            even[optional] = sljit_emit_label(c);
            supplied_too = sljit_emit_jump(c, SLJIT_JUMP);
            for (i = 1 - optional % 2; i < optional; i += 2) {
                sljit_set_label(missing[i], sljit_emit_label(c));
                emit_fill(c, required + i, required + i + 1, reg);
                jump_to(c, even[i + 1]);
            }
            sljit_set_label(supplied_too, sljit_emit_label(c));
        } else {
            for (i = 0; i < optional; i++) {
                sljit_set_label(missing[i], sljit_emit_label(c));
                sljit_emit_op1(c, SLJIT_MOV, X, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)&defaults[i]);
                sljit_emit_op1(c, SLJIT_MOV, SLOT(required + i), X, 0);
            }
        }
        sljit_set_label(supplied, sljit_emit_label(c));
    }
    i = arity;
    if (block->rest) {
        sljit_emit_op1(c, SLJIT_MOV, SLOT(i++), NIL_REG, 0);
    }
    if (keys) {
        sljit_emit_op1(c, SLJIT_MOV_P, A, 0, SLJIT_IMM, to_signed((uintptr_t)block->keys));
        for (; keys; keys--, i++) {
            sljit_emit_op1(c, SLJIT_MOV, SLOT(i),
                           WORD(A, 2 * (i - arity - block->rest) + 1));
        }
    }
    if (full) {
        sljit_set_label(full, sljit_emit_label(c));
    }
    if (end - i <= 24) {
        emit_fill(c, i, end, NIL_REG);
        i = end;
    }
    for (; i < end && (end - i) % 4; i++) {
        sljit_emit_op1(c, SLJIT_MOV, SLOT(i), NIL_REG, 0);
    }
    if (i < end) {
        unsigned rest = end - i;

        sljit_emit_op2(c, SLJIT_ADD, A, 0, FP, 0, SLJIT_IMM, (sljit_sw)i * WORD_BYTES);
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLJIT_IMM, rest / 4);
        sljit_emit_op1(c, SLJIT_MOV, X, 0, NIL_REG, 0);
        loop = sljit_emit_label(c);
        for (i = 0; i < 4; i += 2) {
            sljit_emit_mem(c, SLJIT_MOV | SLJIT_MEM_STORE, SLJIT_REG_PAIR(NIL_REG, X), WORD(A, i));
        }
        sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM, 4 * WORD_BYTES);
        sljit_emit_op2(c, SLJIT_SUB | SLJIT_SET_Z, B, 0, B, 0, SLJIT_IMM, 1);
        sljit_set_label(sljit_emit_jump(c, SLJIT_NOT_ZERO), loop);
    }
}

static void log_name(value name)
{
    char *text = NULL;

    if (is_cons(name)) {
        fputc('(', stderr);
        for (; is_cons(name); name = cdr(name)) {
            log_name(car(name));
            fputs(is_cons(cdr(name)) ? " " : ")", stderr);
        }
        return;
    }
    if (is_type(name, MISER_WIDETAG_SYMBOL)) {
        name = obj(name)[MISER_SYMBOL_NAME];
    }
    if (is_type(name, MISER_WIDETAG_STRING)) {
        text = c_string(name);
    }
    fputs(text ? text : "?", stderr);
    free(text);
}

/* MISER_JIT_LOG says what got native code, and which instructions ended it. */
static void log_function(const value *tp)
{
    fprintf(stderr, "jit: %p ", (const void *)tp);
    log_name(tp[MISER_TEMPLATE_NAME]);
}

/* An outer loop must have a native path back to its header. A function
 * starts after argument setup and must have a return or tail call. */
static struct sljit_label *emit_code(struct sljit_compiler *c, value *tp,
                                     const unsigned char *start, unsigned bytes, int loop,
                                     const value *sample, struct point *points,
                                     struct jump_table **tables, struct float_loop **float_loops,
                                     struct native_code *block)
{
    struct builder b = {0};
    const value *k = template_constants(tp), *d;
    const unsigned char *entry = template_code(tp);
    size_t length = (size_t)fixnum_value(tp[MISER_TEMPLATE_BYTECODE_LENGTH]);
    size_t offset = (size_t)(start - entry);
    unsigned next;
    size_t calls = 0, exits = 0;
    int loaded = -1;            /* the fixnum in ACC, if the last instruction loaded it */
    int complete = 0, floats = 0;
    struct float_state floating = {0};
    struct sljit_label *body;

    if (offset > length || bytes > length - offset) {
        return 0;
    }
    for (next = 0; next < bytes; next += points[next].length) {
        unsigned op = start[next];

        if (op >= MISER_OP_COUNT || instructions[op].length > bytes - next) {
            return 0;
        }
        points[next].length = instructions[op].length;
        floats |= op >= MISER_OP_ADD_F64 && op <= MISER_OP_LD_AREF1_F32;
        op = narrow_form(op);
        exits += op == MISER_OP_EXIT_POINT || op == MISER_OP_CATCH;
        calls += (op >= MISER_OP_CALL && op <= MISER_OP_TAIL_APPLY) || arithmetic_trap(op);
    }
    if (calls && !(block->sites = calloc(calls, sizeof *block->sites))) {
        return 0;
    }
    if (!loop && exits && !(block->landings = calloc(exits, sizeof *block->landings))) {
        return 0;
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
    b.constants = k;
    b.nconstants = header_info(tp[0]);
    b.offset = offset;
    b.sites = block->sites;
    if (floats) {
        find_float_loops(&b, entry, (unsigned)length);
        *float_loops = b.loops;
    }
    /* All are scratch registers, so every block has the same frame. */
    sljit_emit_enter(c, 0, SLJIT_ARGS2(P, P, W_R),
                     SCRATCHES | SLJIT_ENTER_FLOAT(FLOAT_SCRATCHES + (b.loops ? FLOAT_HOMES : 0)) |
                         SLJIT_ENTER_VECTOR(b.loops ? FLOAT_SCRATCHES + FLOAT_HOMES : 0),
                     SAVEDS, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, FP, 0, FIELD(fp));
    sljit_emit_op1(c, SLJIT_MOV_U32, HEAD, 0, FIELD(jit_head));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));
    sljit_emit_op1(c, SLJIT_MOV, NIL_REG, 0, SLJIT_IMM, to_signed(vm.nil));
    sljit_emit_op1(c, SLJIT_MOV, T_REG, 0, SLJIT_IMM, to_signed(vm.t));
    /* The second argument selects the body or a continuation. */
    sljit_emit_ijump(c, SLJIT_JUMP, B, 0);
    emit_exit_code(&b);
    if (b.self) {
        block->arity = entry[1];
        emit_entries(&b, block, NULL);
    } else if (!loop && entry[0] == MISER_OP_ENTRY &&
               (d = direct_parameters(k, entry[1], header_info(tp[0]), b.frame, block)) != NULL) {
        emit_entries(&b, block, d + 6);
    }
    body = sljit_emit_label(c);
    move_floats(&b, NULL, &floating, 0);
    for (;;) {
        unsigned p[3] = {0}, after, op = decode(start + b.pc, p);
        int fallthrough = 1;

        next = b.pc + points[b.pc].length;
        if (!operands_fit(op, p, b.frame, header_info(tp[0]))) {
            return 0;
        }
        points[b.pc].label = sljit_emit_label(c);
        if (!points[b.pc].label) {
            return 0;
        }
        b.loop = float_loop_at(&b, b.pc);
        memset(&floating, 0, sizeof floating);
        if (b.loop) {
            floating = float_after(b.loop, points[b.pc].floats, op, p, k);
        }
        if ((op >= MISER_OP_JUMP && op <= MISER_OP_JUMP_IF_UNBOUND) || op == MISER_OP_STORE_JUMP) {
            int32_t delta = branch_delta(start + next, op != start[b.pc]);
            int64_t target = (int64_t)next + delta;
            if (target < 0 || (size_t)target >= length - offset ||
                (target < bytes && !points[target].length)) {
                return 0;
            }
            if (delta < 0) {
                /* Re-execute the jump, including any store, in the
                 * interpreter to poll at exactly the usual PC. */
                guard(&b, sljit_emit_cmp(c, SLJIT_NOT_EQUAL | SLJIT_32, FIELD(pending), SLJIT_IMM, 0));
                complete |= !loop || target == 0;
            }
            if (op == MISER_OP_STORE_JUMP) {
                if (b.loop) {
                    store_acc(&b, &points[b.pc].floats, p[0]);
                    op = MISER_OP_JUMP;
                } else {
                    set_reg_tag(&b, p[0], b.acc_tag);
                }
            } else if (b.loop) {
                float_loop_instruction(&b, op, p, k, next, &floating);
            }
            float_branch(&b, branch(c, op, p), (unsigned)target, &floating);
            fallthrough = op != MISER_OP_JUMP && op != MISER_OP_STORE_JUMP;
        } else if (b.loop && (after = float_loop_instruction(&b, op, p, k, next, &floating)) != 0) {
            next = after;
        } else if (op == MISER_OP_SWITCH) {
            b.acc_tag = 0;
            if (!emit_switch(&b, k, header_info(tp[0]), &next, tables)) {
                return 0;
            }
        } else if (op >= MISER_OP_CALL && op <= MISER_OP_TAIL_APPLY) {
            int tail = op == MISER_OP_TAIL_CALL || op == MISER_OP_TAIL_CALL_GLOBAL ||
                       op == MISER_OP_TAIL_APPLY;

            b.acc_tag = 0;
            if (op == MISER_OP_APPLY || op == MISER_OP_TAIL_APPLY) {
                emit_call(&b, tail);
            } else {
                emit_lisp_call(&b, op, p, k, tail);
            }
            complete |= !loop && tail;
            fallthrough = !tail;
        } else if (!loop && (op == MISER_OP_RETURN || op == MISER_OP_LD_RETURN ||
                             op == MISER_OP_RETURN_MV)) {
            emit_return(&b, op, p);
            complete = 1;
            fallthrough = 0;
        } else if (op == MISER_OP_ALLOCATE && p[0] == MISER_WIDETAG_STRUCTURE_INSTANCE &&
                   (after = emit_new_structure(&b, next, loaded)) != 0) {
            b.acc_tag = 0;
            next = after;
        } else if (op == MISER_OP_SCHAR) {
            b.acc_tag = 0;
            next = string_read(&b, p[0], next);
        } else if (op == MISER_OP_EXIT_TO) {
            emit_exit_to(&b, p[0]);
            /* It ends a function as a return does. */
            complete |= !loop;
            fallthrough = 0;
        } else if (op >= MISER_OP_ADD_F64 && op <= MISER_OP_LD_AREF1_F32) {
            b.acc_tag = 0;
            next = typed_float(&b, op, p, next);
        } else if ((op == MISER_OP_AREF1 || op == MISER_OP_LD_AREF1) &&
                   !b.loop && word_vector_path(&b, op, p, next)) {
            b.acc_tag = 0;
            next += WORD_MAP_BYTES;
        } else if (!instruction(&b, op, p, k)) {
            b.acc_tag = 0;
            if (can_resume(start, b.pc, bytes)) {
                guard(&b, sljit_emit_jump(c, SLJIT_JUMP));
            } else {
                if (vm.jit_log) {
                    log_function(tp);
                    fprintf(stderr, " leaves at %lu %s\n", (unsigned long)(offset + b.pc),
                            instructions[op].name);
                }
                if (b.loop) {
                    guard(&b, sljit_emit_jump(c, SLJIT_JUMP));
                } else {
                    resume_at(&b, b.pc, b.leave);
                }
                fallthrough = 0;
                /* An exit to elsewhere ends a function as a return does. */
                complete |= !loop && op == MISER_OP_THROW;
            }
        }
        if (block->landings && (op == MISER_OP_EXIT_POINT || op == MISER_OP_CATCH)) {
            add_landing(&b, block, b.pc + points[b.pc].length);
        }
        if (fallthrough) {
            move_floats(&b, b.loop, &floating, next);
            if (next == bytes) {
                if (bytes == length - offset) {
                    return 0;
                }
                resume_at(&b, bytes, b.leave);
            } else if (points[next].label) {
                jump_to(c, points[next].label);
            } else {
                loaded = op == MISER_OP_LDA_FIXNUM ? (int8_t)p[0] : -1;
                b.pc = next;
                continue;
            }
        }
        b.acc_tag = 0;
        loaded = -1;
        if (!next_block(&b)) {
            break;
        }
    }
    if (!complete) {
        if (vm.jit_log) {
            log_function(tp);
            fputs(" declined\n", stderr);
        }
        return 0;
    }
    link_float_edges(&b);
    link_exits(&b, bytes);
    /* Labels, until compile can ask for their addresses. */
    block->entry = (uintptr_t)b.entry;
    block->tail_entry = (uintptr_t)b.tail_entry;
    block->full_entry = (uintptr_t)b.full_entry;
    block->full_tail_entry = (uintptr_t)b.full_tail_entry;
    block->nsites = b.nsites;
    return body;
}

static size_t executable_bytes(size_t size)
{
#if defined(SLJIT_WX_EXECUTABLE_ALLOCATOR) && SLJIT_WX_EXECUTABLE_ALLOCATOR
    size_t page = os_page_size();

    return (size + sizeof(sljit_uw) + page - 1) & ~(page - 1);
#else
    return size;
#endif
}

static uintptr_t label_address(uintptr_t label)
{
    return label ? sljit_get_label_addr((struct sljit_label *)label) : 0;
}

/* SLJIT remembers an emission error through code generation. Report the
 * first one only: the likely cause is that memory is short, and then every
 * compilation fails. For the same reason this avoids stderr, whose lock
 * needs memory on Windows when several threads want it. */
static void report_error(struct sljit_compiler *c)
{
    static atomic_flag reported = ATOMIC_FLAG_INIT;
    char text[80];
    int n;

    if ((c && !sljit_get_compiler_error(c)) || atomic_flag_test_and_set(&reported)) {
        return;
    }
    n = c ? snprintf(text, sizeof text, "miser: SLJIT error %d; interpreting bytecode\n",
                     (int)sljit_get_compiler_error(c))
          : snprintf(text, sizeof text,
                     "miser: cannot allocate a JIT compiler; interpreting bytecode\n");
    os_write(2, text, (size_t)n);
}

/* Calls and returns get everything they need from the site, the callee,
 * and the thread. With just one copy, it stays in the processor's cache. */
static int compile_shared(void)
{
    struct sljit_compiler *c;
    struct shared_labels labels;
    void *code;

    if (vm.jit_shared.code) {
        return 1;
    }
    c = sljit_create_compiler(NULL);
    if (!c) {
        report_error(c);
        return 0;
    }
    /* There is no C entry, only the way out of the one in a block. */
    sljit_set_context(c, 0, SLJIT_ARGS2(P, P, W_R), SCRATCHES | SLJIT_ENTER_FLOAT(2), SAVEDS, 0);
    emit_shared_return(c, &labels);
    emit_shared_call(c, &labels);
    code = sljit_generate_code(c, 0, NULL);
    if (code) {
        vm.jit_shared.call_global = sljit_get_label_addr(labels.call_global);
        vm.jit_shared.call = sljit_get_label_addr(labels.call);
        vm.jit_shared.return_one = sljit_get_label_addr(labels.return_one);
        vm.jit_shared.return_values = sljit_get_label_addr(labels.return_values);
        vm.jit_code_bytes += executable_bytes(sljit_get_generated_code_size(c));
    } else {
        report_error(c);
    }
    sljit_free_compiler(c);
    vm.jit_shared.code = code;
    return code != NULL;
}

static int compile(value *tp, const unsigned char *pc, size_t bytes, const value *sample,
                   struct native_code *block)
{
    struct sljit_compiler *c;
    struct sljit_label *body;
    void *code = NULL;
    struct point *points;
    struct jump_table *tables = NULL;
    struct float_loop *float_loops = NULL;
    size_t length = (size_t)fixnum_value(tp[MISER_TEMPLATE_BYTECODE_LENGTH]);
    int loop = bytes != 0;
    unsigned span;

    if ((loop && bytes > LOOP_BYTES) || (!loop && (length <= 2 || length - 2 > FUNCTION_BYTES)) ||
        length > UINT32_MAX >> MISER_FIXNUM_TAG_BITS ||
        template_frame_size(tp) > UINT32_MAX / WORD_BYTES) {
        return 0;
    }
    if (!compile_shared()) {
        return 0;
    }
    span = (unsigned)(loop ? bytes : length - 2);
    points = calloc(span, sizeof *points);
    c = points ? sljit_create_compiler(NULL) : NULL;
    if (!c) {
        report_error(c);
        free(points);
        return 0;
    }
    body = emit_code(c, tp, loop ? pc : pc + 2, span, loop, sample, points, &tables,
                     &float_loops, block);
    if (body && (code = sljit_generate_code(c, 0, NULL))) {
        size_t i;

        fill_tables(c, tables, points);
        for (i = 0; i < block->nsites; i++) {
            block->sites[i].resume = label_address(block->sites[i].resume);
        }
        for (i = 0; i < block->nlandings; i++) {
            struct landing *l = &block->landings[i];

            l->address = sljit_get_label_addr(points[l->pc].label);
            l->pc += 2;         /* the native code starts after ENTRY */
        }
        block->entry = label_address(block->entry);
        block->tail_entry = label_address(block->tail_entry);
        block->full_entry = label_address(block->full_entry);
        block->full_tail_entry = label_address(block->full_tail_entry);
        block->frame = (uint32_t)(template_frame_size(tp) * WORD_BYTES);
        block->template = tag_pointer(tp, MISER_FUNCTION_LOWTAG);
        block->pc = pc;
        block->loop_bytes = bytes;
        block->code_bytes = executable_bytes(sljit_get_generated_code_size(c)) +
                            block->nsites * sizeof *block->sites;
        block->code = code;
        block->body = sljit_get_label_addr(body);
    } else {
        report_error(c);
        free(block->sites);
        free(block->landings);
    }
    while (float_loops) {
        struct float_loop *l = float_loops;

        float_loops = l->next;
        free(l);
    }
    free(points);
    sljit_free_compiler(c);
    return code != NULL;
}

static void free_block(struct native_code *block)
{
    size_t i;

    for (i = 0; i < block->nsites; i++) {
        site_methods(&block->sites[i])->stale = 1;
    }
    sljit_free_code(block->code, NULL);
    free(block->sites);
    free(block->landings);
}

static size_t jit_byte_limit_for(size_t heap)
{
    size_t min = vm.jit_min_bytes, max = JIT_MAX_BYTES;
    size_t share = heap / 16;

#if defined(SLJIT_WX_EXECUTABLE_ALLOCATOR) && SLJIT_WX_EXECUTABLE_ALLOCATOR
    size_t scale = os_page_size() / 4096;

    if (scale > 1) {
        min *= scale;
        max *= scale;
    }
#endif
    return share > max - min ? max : min + share;
}

static size_t jit_byte_limit(void)
{
    size_t heap = vm.heap.live > SIZE_MAX - vm.heap.allocated
                      ? SIZE_MAX : vm.heap.live + vm.heap.allocated;

    return jit_byte_limit_for(heap);
}

static int jit_crowded(size_t limit)
{
    return vm.jit_code_bytes >= limit - limit / 4 ||
           vm.njit >= JIT_MAX_BLOCKS - JIT_MAX_BLOCKS / 4;
}

static size_t jit_hash(const unsigned char *pc)
{
    uint64_t h = (uint64_t)(uintptr_t)pc * UINT64_C(0x9E3779B97F4A7C15);

    return (size_t)(h ^ (h >> 32));
}

static void jit_table_put(uint32_t *table, size_t mask, const unsigned char *pc, uint32_t entry)
{
    size_t slot = jit_hash(pc) & mask;

    while (table[slot]) {
        slot = (slot + 1) & mask;
    }
    table[slot] = entry;
}

static void jit_rebuild_table(void)
{
    size_t i;

    if (!vm.jit_table) {
        return;
    }
    memset(vm.jit_table, 0, (vm.jit_table_mask + 1) * sizeof *vm.jit_table);
    for (i = 0; i < vm.njit; i++) {
        jit_table_put(vm.jit_table, vm.jit_table_mask, vm.jit[i]->pc, (uint32_t)(i + 1));
    }
}

static struct native_code *jit_lookup(const unsigned char *pc)
{
    size_t slot, entry;

    if (!vm.njit) {
        return NULL;
    }
    for (slot = jit_hash(pc) & vm.jit_table_mask; (entry = vm.jit_table[slot]) != 0;
         slot = (slot + 1) & vm.jit_table_mask) {
        struct native_code *block = vm.jit[entry - 1];

        if (block->pc == pc) {
            return block;
        }
    }
    return NULL;
}

static struct native_code *jit_insert(const struct native_code *fresh)
{
    struct native_code *block;

    if (vm.njit == vm.jit_capacity) {
        size_t cap = vm.jit_capacity ? 2 * vm.jit_capacity : 128;
        struct native_code **blocks;

        if (cap > JIT_MAX_BLOCKS) {
            cap = JIT_MAX_BLOCKS;
        }
        blocks = realloc(vm.jit, cap * sizeof *blocks);
        if (!blocks) {
            return NULL;
        }
        vm.jit = blocks;
        vm.jit_capacity = cap;
    }
    if (!vm.jit_table || (vm.njit + 1) * 2 > vm.jit_table_mask + 1) {
        size_t size = vm.jit_table ? 2 * (vm.jit_table_mask + 1) : 256;
        uint32_t *table = calloc(size, sizeof *table);
        size_t i;

        if (!table) {
            return NULL;
        }
        for (i = 0; i < vm.njit; i++) {
            jit_table_put(table, size - 1, vm.jit[i]->pc, (uint32_t)(i + 1));
        }
        free(vm.jit_table);
        vm.jit_table = table;
        vm.jit_table_mask = size - 1;
    }
    block = malloc(sizeof *block);
    if (!block) {
        return NULL;
    }
    *block = *fresh;
    atomic_init(&block->callee, block_callee(block));
    atomic_thread_fence(memory_order_release);
    vm.jit[vm.njit++] = block;
    vm.jit_code_bytes += block->code_bytes;
    jit_table_put(vm.jit_table, vm.jit_table_mask, block->pc, (uint32_t)vm.njit);
    vm.jit_compilations++;
    if (vm.jit_log) {
        log_function(obj(block->template));
        fprintf(stderr, " %s at %p, %lu bytes\n", block->loop_bytes ? "loop" : "body",
                block->code, (unsigned long)block->code_bytes);
    }
    return block;
}

/* No call may still go straight to code that is about to be freed. */
static void forget_callees(void)
{
    struct thread *t;
    struct method_site *m;
    size_t i, j;

    for (t = vm.threads; t; t = t->next) {
        for (i = 0; i < JIT_CALLEES; i++) {
            if (t->jit_callees[i] && t->jit_callees[i]->evicted) {
                t->jit_callees[i] = NULL;
            }
        }
    }
    for (i = 0; i < vm.njit; i++) {
        for (j = 0; j < vm.jit[i]->nsites; j++) {
            struct call_site *site = &vm.jit[i]->sites[j];

            if (atomic_load_explicit(&site->target, memory_order_relaxed)->evicted) {
                atomic_store_explicit(&site->target, &no_code, memory_order_relaxed);
            }
        }
    }
    for (m = atomic_load_explicit(&vm.method_sites, memory_order_relaxed); m; m = m->next) {
        if (atomic_load_explicit(&m->site.target, memory_order_relaxed)->evicted) {
            atomic_store_explicit(&m->site.target, &no_code, memory_order_relaxed);
        }
    }
}

/* Clear continuations and any site entries that point to retiring code.
 * Every thread is stopped at a safepoint or safe in the system. */
static void retire_blocks(int all, int any_evicted)
{
    struct thread *t;
    size_t i, kept = 0, next_hand = 0;

    if (!all && !any_evicted) {
        return;
    }
    for (t = vm.threads; t; t = t->next) {
        jit_forget_returns(t);
        if (all) {
            memset(t->sites, 0, sizeof t->sites);
            memset(t->jit_callees, 0, sizeof t->jit_callees);
        } else {
            size_t s;

            for (s = 0; s < JIT_SETS; s++) {
                if (t->sites[s][0].compiled && t->sites[s][0].compiled->evicted) {
                    t->sites[s][0] = (struct jit_site){0};
                }
                if (t->sites[s][1].compiled && t->sites[s][1].compiled->evicted) {
                    t->sites[s][1] = (struct jit_site){0};
                }
            }
        }
    }
    if (!all) {
        forget_callees();
    }
    for (i = 0; i < vm.njit; i++) {
        struct native_code *block = vm.jit[i];

        if (all || block->evicted) {
            vm.jit_code_bytes -= block->code_bytes;
            free_block(block);
            free(block);
        } else {
            if (i < vm.jit_hand) {
                next_hand++;
            }
            vm.jit[kept++] = block;
        }
    }
    vm.njit = kept;
    sweep_methods(0);
    vm.jit_hand = kept && next_hand < kept ? next_hand : 0;
    if (all) {
        if (vm.jit_shared.code) {
            sljit_free_code(vm.jit_shared.code, NULL);
            vm.jit_shared.code = NULL;
        }
        free(vm.jit);
        free(vm.jit_table);
        vm.jit = NULL;
        vm.jit_table = NULL;
        vm.jit_capacity = 0;
        vm.jit_table_mask = 0;
        vm.jit_code_bytes = 0;
    } else {
        jit_rebuild_table();
    }
    /* On Apple silicon even an empty allocator toggles JIT write
     * protection, which can trap on startup without the entitlement. */
    if (vm.jit_compilations) {
        sljit_free_unused_memory_exec();
    }
}

/* Advance the clock hand until both byte and block targets are met,
 * visiting each cached block at most passes times. */
static int clock_select(size_t target_bytes, size_t target_blocks, unsigned passes)
{
    size_t bytes = vm.jit_code_bytes, blocks = vm.njit;
    size_t limit, steps, hand;
    int any = 0;

    if (!vm.njit || (bytes <= target_bytes && blocks <= target_blocks)) {
        return 0;
    }
    hand = vm.jit_hand < vm.njit ? vm.jit_hand : 0;
    limit = passes * vm.njit;
    for (steps = 0; steps < limit && (bytes > target_bytes || blocks > target_blocks); steps++) {
        struct native_code *block = vm.jit[hand];

        hand = hand + 1 < vm.njit ? hand + 1 : 0;
        if (block->evicted) {
            continue;
        }
        if (is_used(block)) {
            atomic_store_explicit(&block->callee, NO_CALLEE, memory_order_relaxed);
        } else {
            block->evicted = 1;
            bytes -= block->code_bytes;
            blocks--;
            vm.jit_evictions++;
            any = 1;
        }
    }
    vm.jit_hand = hand;
    return any;
}

/* A loop that doesn't allocate may never see a collection. Only an
 * interpreter poll can stop the world, never a call from native code.
 * Evict cold blocks together with second-chance clock to amortize the stop. */
static void make_room(struct thread *th, size_t needed)
{
    size_t limit, keep_bytes, keep_blocks;
    int any;

    stop_world(th);
    limit = jit_byte_limit();
    keep_bytes = limit - limit / 4;
    keep_bytes = keep_bytes > needed ? keep_bytes - needed : 0;
    keep_blocks = JIT_MAX_BLOCKS - JIT_MAX_BLOCKS / 4;
    if (vm.njit > 0 && vm.njit <= keep_blocks) {
        keep_blocks = vm.njit - (vm.njit / 4 ? vm.njit / 4 : 1);
    }
    any = clock_select(keep_bytes, keep_blocks, 2);
    retire_blocks(0, any);
    start_world();
}

/* The world lock serializes installation, not execution. Only a stopped
 * world can discard code, and threads cannot stop while in native code. */
static struct native_code *find_or_compile(struct thread *at_poll, struct jit_site *site, value *tp,
                                           const unsigned char *pc, size_t bytes, const value *sample)
{
    struct native_code *block;
    unsigned countdown = 0;

    world_lock();
    block = jit_lookup(pc);
    if (block) {
        mark_used(block);
    } else {
        size_t limit = jit_byte_limit();
        int full = vm.njit >= JIT_MAX_BLOCKS || vm.jit_code_bytes >= limit;
        struct native_code fresh = {0};

        /* Count the calls from native code too: the forms that a program
         * loads run once. Don't evict anything for a body the emitter
         * cannot handle. */
        if (!at_poll && (vm.jit_callee_threshold || jit_crowded(limit)) && site->pc != pc) {
            countdown = jit_crowded(limit) ? JIT_THRESHOLD : vm.jit_callee_threshold;
        } else if (full && (!at_poll || vm.stopping)) {
            countdown = site->pc == pc && site->countdown == 1 ? 1 : JIT_THRESHOLD;
        } else if (compile(tp, pc, bytes, sample, &fresh)) {
            if (at_poll && !vm.stopping && vm.njit > 0 &&
                (vm.njit >= JIT_MAX_BLOCKS || vm.jit_code_bytes + fresh.code_bytes > limit)) {
                make_room(at_poll, fresh.code_bytes);
            }
            block = jit_insert(&fresh);
            if (!block) {
                free_block(&fresh);
                countdown = JIT_THRESHOLD;
            }
        }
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
        (op == MISER_OP_MV_LIST &&
         th->conses.limit - th->conses.ptr < (size_t)th->mv_count * 2 * WORD_BYTES) ||
        (op == MISER_OP_MAKE_CELL &&
         th->small.limit - th->small.ptr < MISER_VALUE_CELL_FIXED_WORDS * WORD_BYTES) ||
        (op == MISER_OP_MAKE_CLOSURE &&
         th->small.limit - th->small.ptr <
             (MISER_CLOSURE_FIXED_WORDS + (size_t)th->pc[3]) * WORD_BYTES) ||
        (op == MISER_OP_MAKE_CLOSURE_W &&
         th->small.limit - th->small.ptr <
             (MISER_CLOSURE_FIXED_WORDS + (size_t)u16(th->pc + 5)) * WORD_BYTES) ||
        ((op == MISER_OP_CALL_PRIM || op == MISER_OP_CALL_PRIM_W) && !room_to_box(th))) {
        return 0;
    }
    return op != MISER_OP_RETURN && op != MISER_OP_LD_RETURN && op != MISER_OP_RETURN_MV &&
           op != MISER_OP_EXIT_TO && op != MISER_OP_THROW &&
           (!bytes || (uintptr_t)th->pc - (uintptr_t)key < bytes);
}

static void push_resume(struct thread *th, struct jit_continuation next)
{
    jit_leave_frames(th, next.fp);
    if (th->jit_resume.fp) {
        th->jit_waiting[th->jit_next_waiting++ % JIT_DEPTH] = th->jit_resume;
        if (th->jit_nwaiting < JIT_DEPTH) {
            th->jit_nwaiting++;
        }
    }
    th->jit_resume = next;
}

/* The continuation of the caller of the frame fp, without an address. */
static struct jit_continuation caller_of(struct thread *th, const value *fp)
{
    struct jit_continuation caller = {0};

    if (fp[MISER_FRAME_CALLER_FUNCTION] != vm.nil) {
        caller.pc = template_code(template_of(fp[MISER_FRAME_CALLER_FUNCTION])) +
                    fixnum_value(fp[MISER_FRAME_RETURN_PC]);
        caller.fp = th->regs.base + fixnum_value(fp[MISER_FRAME_CALLER_FP]);
    }
    return caller;
}

/* All fragments have the same entry prologue. On falling back inside a
 * callee, we can still pick up its callers when the interpreter returns,
 * so the returns that native code was waiting for become continuations.
 * If the caller of this frame has one, it is made a return again.
 * The actual call chain and all its return PCs remain ordinary Lisp data.
 * Return whether native code will go on after the exit. */
static int execute(struct thread *th, void *code, uintptr_t address)
{
    native_fn run;
    struct jit_continuation next = {0};
    const value *frames[JIT_DEPTH];
    uintptr_t addresses[JIT_DEPTH];
    const value *fp;
    unsigned n = 0;
    int resumes;

    th->jit_head = 0;
    if (th->jit_resume.fp) {
        next = caller_of(th, th->fp);
    }
    if (next.pc && next.pc == th->jit_resume.pc && next.fp == th->jit_resume.fp) {
        /* The entry below the first one names no frame. */
        newest_return(th)->fp = NULL;
        th->jit_head = sizeof(struct jit_return);
        *newest_return(th) = (struct jit_return){th->jit_resume.address, th->fp, next.fp, 0};
        jit_drop_resume(th);
    } else {
        newest_return(th)->fp = NULL;
    }
    memcpy(&run, &code, sizeof run);
    th->jit_entries++;
#ifdef MISER_JIT_ROOM
    memset(th->room, 0, sizeof th->room);
    th->native = 1;
#endif
    th->pc = run(th, address);
#ifdef MISER_JIT_ROOM
    th->native = 0;
#endif
    fp = th->fp;
    while (n < JIT_DEPTH && newest_return(th)->fp == fp) {
        const struct jit_return *newest = newest_return(th);

        frames[n] = fp;
        addresses[n++] = newest->address;
        fp = newest->caller_fp;
        th->jit_head = (th->jit_head - (unsigned)sizeof *newest) & RETURN_MASK;
    }
    newest_return(th)->fp = NULL;
    resumes = n > 0 || th->jit_next != 0;
    while (n > 0) {
        n--;
        next = caller_of(th, frames[n]);
        next.code = code;
        next.address = addresses[n];
        push_resume(th, next);
    }
    if (th->jit_next) {
        next.pc = th->pc + instructions[*th->pc].length;
        next.fp = th->fp;
        next.code = code;
        next.address = th->jit_next;
        th->jit_next = 0;
        push_resume(th, next);
    }
    return resumes;
}

void jit_resume(struct thread *th)
{
    struct jit_continuation next = th->jit_resume;

    jit_drop_resume(th);
    if (jit_enabled(th) && !th->nread_deadlines &&
        !atomic_load_explicit(&th->pending, memory_order_relaxed)) {
        execute(th, next.code, next.address);
    }
}

/* Where the native code of the function fn goes on after an exit to the
 * offset pc, or 0. Any code for the whole function will do: at a landing,
 * all that it needs is in the frame. */
uintptr_t jit_landing(struct thread *th, value fn, size_t pc)
{
    const unsigned char *key = template_code(template_of(fn));
    const struct jit_site *site = jit_site(th, key, 0);
    size_t i;

    if (site->pc == key && site->compiled) {
        struct native_code *block = site->compiled;

        for (i = 0; i < block->nlandings; i++) {
            if (block->landings[i].pc == pc) {
                mark_used(block);
                return block->landings[i].address;
            }
        }
    }
    return 0;
}

/* Go on in native code after the interpreter has done an exit. */
int jit_land(struct thread *th)
{
    value fn = atomic_load_explicit(&th->fn, memory_order_relaxed);
    const unsigned char *code = template_code(template_of(fn));
    uintptr_t address;

    if (!jit_enabled(th) || th->nread_deadlines ||
        atomic_load_explicit(&th->pending, memory_order_relaxed)) {
        return 0;
    }
    address = jit_landing(th, fn, (size_t)(th->pc - code));
    if (!address) {
        return 0;
    }
    execute(th, jit_site(th, code, 0)->compiled->code, address);
    return 1;
}

/* An exit has left the frames above fp. Forget what they would return to. */
void jit_return_to(struct thread *th, const value *fp)
{
    unsigned n;

    for (n = 0; newest_return(th)->fp > fp; n++) {
        if (n == JIT_DEPTH) {
            newest_return(th)->fp = NULL;
            return;
        }
        th->jit_head = (th->jit_head - (unsigned)sizeof(struct jit_return)) & RETURN_MASK;
    }
}

void jit_run(struct thread *th, value *tp, size_t bytes)
{
    const unsigned char *key = bytes ? th->pc : template_code(tp);
    struct jit_site *site = jit_site(th, key, 0);
    struct native_code *block = site->pc == key ? site->compiled : NULL;

    if (block) {
        mark_used(block);
    } else {
        block = find_or_compile(th, site, tp, key, bytes, th->fp);
        if (!block) {
            return;
        }
    }
    if (!execute(th, block->code, block->body) && retry_later(th, key, block->loop_bytes) &&
        site->pc == key) {
        site->countdown = JIT_THRESHOLD;
    }
}

/* Native code doesn't clear the slots that a return exposes above a small
 * callee. They hold valid values unless a collection has skipped them. If
 * the stack may now end within a caller's frame, only the interpreter can
 * return to it. */
void jit_clear_stack(struct thread *th)
{
    value *fp = th->fp, *high = th->sp, *p;

    if (th->sp == th->regs.base) {
        jit_forget_returns(th);
        return;
    }
    while (fp >= th->regs.base + MISER_FRAME_HEADER_WORDS && fp <= th->sp) {
        value caller = fp[MISER_FRAME_CALLER_FUNCTION];
        value *end;

        if (caller == vm.nil) {
            break;
        }
        fp = th->regs.base + fixnum_value(fp[MISER_FRAME_CALLER_FP]);
        end = fp + template_frame_size(template_of(caller));
        if (end > high) {
            high = end;
        }
    }
    if (high > th->regs.fast) {
        jit_forget_returns(th);
        if (high > th->regs.committed) {
            high = th->regs.committed;
        }
    }
    for (p = th->sp; p < high; p++) {
        *p = vm.nil;
    }
}

void jit_sweep(int all, size_t live_bytes)
{
    size_t i, dead_bytes = 0, dead_blocks = 0, limit, reserve;
    int any = 0;

    if (all) {
        retire_blocks(1, 0);
        return;
    }
    sweep_methods(1);
    for (i = 0; i < vm.njit; i++) {
        struct native_code *block = vm.jit[i];

        if (!gc_is_live(block->template)) {
            block->evicted = 1;
            dead_bytes += block->code_bytes;
            dead_blocks++;
            any = 1;
        }
    }
    limit = jit_byte_limit_for(live_bytes);
    reserve = JIT_RESERVE_BYTES;
#if defined(SLJIT_WX_EXECUTABLE_ALLOCATOR) && SLJIT_WX_EXECUTABLE_ALLOCATOR
    if (4 * os_page_size() > reserve) {
        reserve = 4 * os_page_size();
    }
#endif
    if (vm.jit_code_bytes - dead_bytes + reserve >= limit ||
        vm.njit - dead_blocks + JIT_RESERVE_BLOCKS >= JIT_MAX_BLOCKS) {
        size_t target_bytes = (limit - limit / 4) + dead_bytes;
        size_t target_blocks = (JIT_MAX_BLOCKS - JIT_MAX_BLOCKS / 4) + dead_blocks;

        any |= clock_select(target_bytes, target_blocks, 1);
    }
    retire_blocks(0, any);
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
    if (!tp) {
        blocks = vm.njit;
        bytes = vm.jit_code_bytes;
    } else {
        for (i = 0; i < vm.njit; i++) {
            const struct native_code *block = vm.jit[i];

            if (obj(block->template) == tp) {
                blocks++;
                bytes += block->code_bytes;
                body |= !block->loop_bytes;
            }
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
            jit_sweep(1, 0);
        } else {
            struct thread *t;

            vm.jit_enabled = args[0] != vm.nil;
            for (t = vm.threads; t; t = t->next) {
                jit_forget_returns(t);
            }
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
