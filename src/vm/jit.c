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

#ifdef MISER_PROFILE_IMAGE
#error "MISER_JIT and MISER_PROFILE_IMAGE cannot be combined"
#endif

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

/* Neither is a Lisp value: tagged pointers at address zero. */
#define NO_CALLEE ((value)MISER_CONS_LOWTAG)
#define NON_DIRECT_CALLEE ((value)MISER_OBJECT_LOWTAG)
/* The arity of code that takes any number of arguments, or none directly. */

#define JIT_MAX_BYTES ((size_t)16 * 1024 * 1024)
#define LOOP_BYTES 8192
#define FUNCTION_BYTES 16384
#define JIT_RESERVE_BYTES ((size_t)16 * 1024)
#define JIT_RESERVE_BLOCKS 16
#define RETURN_MASK ((JIT_DEPTH - 1) * (unsigned)sizeof(struct jit_return))

static const struct {
    const char *format;
    unsigned length;
} instructions[] = {
#define X(name, number, format, length) {format, length},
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
    W(MV_CALL) W(TAIL_MV_CALL) W(CALL_PRIM) W(MAKE_CLOSURE) W(DX_MAKE_CLOSURE)
    W(VALUES) W(MV_BIND) W(PROTECT)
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

/* How a call site finds the methods of the generic function that it calls,
 * without calling the discriminating function. It looks in the generic
 * function's cache on every call, and jumps to the method that it finds as to
 * any function, from a site of its own that passes three arguments more. So
 * nothing here needs to be changed when a class or a method is. Lisp values
 * are weak, and nothing but the target changes once other threads can see it. */
struct method_site {
    struct call_site site;      /* first, for a pointer to either */
    struct call_site *base;
    value generic, function;    /* the discriminating function that it had */
    const value *cell;          /* whose first word is the cache */
    value unbound;              /* the marker of an unbound slot */
    const value *builtins;      /* the wrappers of built-in classes, by type code */
    uint32_t argument[2];       /* those to dispatch on, in bytes from FP */
    uint32_t added;             /* where to add arguments, in bytes from FP */
    uint32_t keys;              /* whether entries have a list of keywords */
    uint32_t further;           /* bytes of arguments after the required ones */
    uint32_t held;              /* the register of the function, if they go over it */
    uint32_t reader, writer;    /* whether an entry can be a slot location */
    uint32_t refills;
    int stale;
    struct method_site *next;
};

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

/* Double a thread's table of sites. If there is no memory for that, the
 * table stays as it is until as many sites are lost again. */
static void grow_sites(struct thread *th)
{
    unsigned sets = th->site_sets, i, way;
    struct jit_site (*sites)[2] = th->sites, (*grown)[2] = calloc(2 * (size_t)sets, sizeof *grown);

    th->site_losses = 0;
    if (!grown) {
        return;
    }
    th->sites = grown;
    th->site_sets = 2 * sets;
    for (i = 0; i < sets; i++) {
        for (way = 0; way < 2; way++) {
            const unsigned char *pc = sites[i][way].pc;

            if (pc) {
                struct jit_site *first = &grown[jit_set_index(th, pc)][0];

                *(first->pc ? &grown[jit_secondary_index(th, pc)][1] : first) = sites[i][way];
            }
        }
    }
    free(sites);
}

/* Whether a thread would miss this site: it has code, or was declined
 * some, or has counted more than once toward it. */
static int site_matters(const struct jit_site *site)
{
    return site->pc && (site->compiled || site->countdown < JIT_THRESHOLD - 1);
}

/* A slot for a new site of pc: its primary one or, with that taken, its
 * secondary one. With both taken, the site in the primary slot moves to
 * its own secondary slot, unless that would cost a site its code where
 * taking the new site's secondary slot would not. A site that matters and
 * loses its slot must count down again before the interpreter finds its
 * code, so a table that keeps losing them is too small for what the
 * thread runs. */
struct jit_site *jit_new_site(struct thread *th, const unsigned char *pc)
{
    struct jit_site *first, *second, *moved;

    if (th->site_losses >= th->site_sets / 2 && th->site_sets < JIT_MAX_SETS) {
        grow_sites(th);
    }
    first = &th->sites[jit_set_index(th, pc)][0];
    second = &th->sites[jit_secondary_index(th, pc)][1];
    if (!first->pc || !second->pc) {
        return first->pc ? second : first;
    }
    moved = &th->sites[jit_secondary_index(th, first->pc)][1];
    if (moved->compiled && !second->compiled) {
        th->site_losses += site_matters(second);
        return second;
    }
    th->site_losses += site_matters(moved);
    *moved = *first;
    return first;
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
#define MAX_OPTIONAL 8
#define MAX_KEYS 32

struct parameters {
    const value *defaults, *keywords;
    size_t positional, keys;
    int rest;
    int dx_rest;
};

/* Return 2 if callee takes a DX &rest that permits forwarding, 1 if it takes
 * a heap &rest that permits forwarding (heap lists only), or 0 otherwise. */
static int can_forward_rest_apply(value *tp, size_t fixed)
{
    const unsigned char *code = template_code(tp);
    value descriptor, rest;
    int64_t threshold;

    if (code[0] != MISER_OP_ENTRY || code[1] >= header_info(tp[0])) {
        return 0;
    }
    descriptor = template_constants(tp)[code[1]];
    if (!is_type(descriptor, MISER_WIDETAG_SIMPLE_VECTOR) ||
        header_length(obj(descriptor)[0]) < 5) {
        return 0;
    }
    rest = obj(descriptor)[3];
    if (!is_fixnum(rest) || obj(descriptor)[4] != vm.nil) {
        return 0;
    }
    threshold = fixnum_value(rest);
    if (threshold < 0) {
        return threshold <= -2 && (uint64_t)(-threshold - 2) <= fixed ? 2 : 0;
    }
    return (uint64_t)threshold <= fixed ? 1 : 0;
}

/* Return the words of the parameter descriptor at INDEX of a template's
 * constants, and count its parameters, or return NULL if it isn't one. */
static const value *read_descriptor(value *tp, unsigned index, size_t *required,
                                    size_t *optional, size_t *key_words)
{
    const value *d;
    size_t length;

    if (index >= header_info(tp[0]) ||
        !is_type(template_constants(tp)[index], MISER_WIDETAG_SIMPLE_VECTOR)) {
        return NULL;
    }
    d = obj(template_constants(tp)[index]);
    length = header_length(d[0]);
    if (length < 5 || !is_fixnum(d[1]) || !is_fixnum(d[2])) {
        return NULL;
    }
    *required = (size_t)fixnum_value(d[1]);
    *optional = (size_t)fixnum_value(d[2]);
    if (*optional > length - 5) {
        return NULL;
    }
    *key_words = length - 5 - *optional;
    return *key_words % 2 || (*key_words && d[4] == vm.nil) ? NULL : d;
}

/* Check an ordinary call or APPLY before changing either frame. Leave
 * argument errors, long spread lists, and allocation refills to ENTRY. */
static int entry_parameters(struct thread *th, value *tp, unsigned index, const value *args,
                            size_t count, value *scratch, struct parameters *params)
{
    size_t required, optional, key_words;
    const value *d = read_descriptor(tp, index, &required, &optional, &key_words);

    if (!d || required > count) {
        return 0;
    }
    params->positional = required + optional;
    params->keys = key_words / 2;
    params->rest = d[3] != vm.nil;
    params->dx_rest = is_fixnum(d[3]) && fixnum_value(d[3]) < 0;
    if (count > params->positional) {
        size_t extra = count - params->positional;

        if (params->rest) {
            if (params->dx_rest) {
                size_t words = 1 + extra * 2;

                if (words > DX_MAX_OBJECT_WORDS || words > (size_t)(th->dx.fast - th->dxp)) {
                    return 0;
                }
            } else if (!region_room(&th->conses, extra * 2 * WORD_BYTES)) {
                return 0;
            }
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
    value dx_mark = params.dx_rest ? make_fixnum(th->dxp - th->dx.base) : vm.nil;
    size_t i;

    if (params.rest) {
        if (params.dx_rest && count > params.positional) {
            size_t run = count - params.positional;
            value *p = th->dxp;

            th->dxp = p + 1 + run * 2;
            p[0] = (value)run << MISER_HEADER_INFO_SHIFT;
            p++;
            for (i = run; i > 0; i--) {
                rest = init_cons(p + (i - 1) * 2, args[params.positional + i - 1], rest);
            }
            count = params.positional;
        } else {
            while (count > params.positional) {
                rest = make_cons(th, args[--count], rest);
            }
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
    if (params.dx_rest) {
        dest[count++] = dx_mark;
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

static inline void keep_callee(struct thread *th, struct native_code *target)
{
    th->jit_callees[callee_offset(target->template) / sizeof target] = target;
}

/* Let the next calls go straight to the callee, from this site if it is
 * the first, and otherwise by way of the table. Another thread can then
 * read the site without a lock, so what it points to must come first. */
static inline void add_callee(struct thread *th, struct call_site *site, struct native_code *target)
{
    if (atomic_load_explicit(&site->target, memory_order_relaxed) == &no_code) {
        atomic_store_explicit(&site->target, target, memory_order_release);
    }
    keep_callee(th, target);
}

/* The discriminating function of a generic function that dispatches on at most
 * two classes closes over its cache cell. The CDR of that is then
 * (function code . #(tag unbound-marker built-in-wrappers)), with what %DISPATCH-CODE
 * in clos/dispatch.lisp returns for CODE. */
static const value *cache_cell(value function, uint64_t *code, const value **shared)
{
    const value *f = obj(function);
    size_t i, end = 1 + header_length(f[0]);

    for (i = MISER_CLOSURE_FIXED_WORDS; i < end; i++) {
        if (is_cons(f[i])) {
            value about = word_load_acquire(&obj(f[i])[1]);

            if (is_cons(about) && car(about) == function && is_cons(cdr(about)) &&
                is_fixnum(car(cdr(about))) &&
                is_type(cdr(cdr(about)), MISER_WIDETAG_SIMPLE_VECTOR)) {
                const value *v = obj(cdr(cdr(about)));

                if (header_length(v[0]) == 3 && v[1] == make_fixnum(MISER_DISPATCH_TAG)) {
                    *code = (uint64_t)fixnum_value(car(cdr(about)));
                    *shared = v + 2;
                    return obj(f[i]);
                }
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
    if (refills <= METHOD_REFILLS) {
        enum { BITS = MISER_DISPATCH_FIELD_BITS, MASK = (1 << BITS) - 1 };
        uint64_t code = 0;
        const value *shared = NULL;
        size_t required, i;

        m = calloc(1, sizeof *m);
        if (!m) {
            return;
        }
        /* Remember an ineligible function only until it changes. A NULL
         * cell sends this pair through ordinary discriminating dispatch. */
        m->site = *site;
        atomic_init(&m->site.target, &no_code);
        atomic_init(&m->site.methods, m);
        m->site.count += 3;
        m->base = site;
        m->generic = generic;
        m->function = function;
        m->refills = refills;
        cell = is_type(function, MISER_WIDETAG_CLOSURE)
                   ? cache_cell(function, &code, &shared) : NULL;
        required = code >> (2 * BITS) & MASK;
        if (cell && (count == required || (count > required && (code & MISER_DISPATCH_KEYWORDS)))) {
            m->cell = cell;
            m->unbound = shared[0];
            m->builtins = obj(shared[1]) + 1;
            for (i = 0; i < 2; i++) {
                size_t position = code >> (BITS * i) & MASK;

                m->argument[i] = position == MASK ? NO_ARGUMENT
                                                 : (uint32_t)((first + position) * WORD_BYTES);
            }
            m->added = (uint32_t)((first + required) * WORD_BYTES);
            m->further = (uint32_t)((count - required) * WORD_BYTES);
            m->held = held >= first + required && held < first + count + 3 ? (uint32_t)held : NO_ARGUMENT;
            m->keys = code & MISER_DISPATCH_KEYWORDS;
            m->reader = code & MISER_DISPATCH_READER;
            m->writer = code & MISER_DISPATCH_WRITER;
        }
        m->next = atomic_load_explicit(&vm.method_sites, memory_order_relaxed);
        while (!atomic_compare_exchange_weak(&vm.method_sites, &m->next, m)) {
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
    const value *args = NULL;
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
        int forward = is_cons(list) ? can_forward_rest_apply(ctp, fixed) : 0;

        if (forward) {
            while (length <= 1024 && is_cons(cur)) {
                if (forward == 1 && in_dx_arena(object_address(cur))) {
                    forward = 0;
                    break;
                }
                cur = cdr(cur);
                length++;
            }
            if (forward) {
                if (cur != vm.nil) {
                    return 0;
                }
                rest_tail = list;
                count = fixed;
                args = fp + first;
            }
        }
        if (!forward) {
            cur = list;
            length = 0;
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
            params.positional + params.rest + params.keys + params.dx_rest > size ||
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
        if (target->entry) {
            if (!apply && count - target->arity <= target->optional) {
                add_callee(th, site, target);
            } else {
                /* After APPLY too, for a call of the method from another site. */
                keep_callee(th, target);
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
    result = float_dispatch(th, trap, a, b);
    if (result) {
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
        value method = jit_callee(acc);

        /* The discriminating function may already call this method directly,
         * leaving this thread's callee table cold. Learn it here as well. */
        if (method && !atomic_load_explicit(&th->pending, memory_order_relaxed)) {
            struct native_code *target = callee_code(th, template_of(method), NULL);

            if (target && target->entry &&
                site->count - target->arity <= target->optional) {
                add_callee(th, site, target);
            } else if (target && target->full_entry) {
                /* Rest and keyword calls must still go through the argument
                 * matcher. It finds the code in the per-thread table. */
                keep_callee(th, target);
            }
        }
        acc = vm.nil;

        /* The method has no native code yet, or the stack or a collection
         * needs C. Call the generic function instead. All that is live and
         * has changed are the arguments, moved up for three more, and the
         * register of the function, which a tail call may have right after
         * the arguments, where the three went. */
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

/* These primitives allocate at most one boxed double or complex. With
 * this much room alloc_raw cannot take its slow path. */
static int float_primitive(unsigned prim)
{
    return prim == MISER_PRIM_INTEGER_TO_DOUBLE || prim == MISER_PRIM_INTEGER_TO_SINGLE ||
           (prim >= MISER_PRIM_FLOAT_ADD && prim <= MISER_PRIM_FLOAT_CLASSIFY) ||
           prim == MISER_PRIM_COMPLEX_PART || prim == MISER_PRIM_FLOAT_COMPLEX;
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
    case MISER_PRIM_F32_AXPY:
    case MISER_PRIM_F32_AXPY_STEPS:
    case MISER_PRIM_F32_SUM:
    case MISER_PRIM_FNV1A_BYTES:
    case MISER_PRIM_SCAN_BYTES:
    case MISER_PRIM_REPLACE_BYTES:
    case MISER_PRIM_COMPARE_STRINGS:
    case MISER_PRIM_SEARCH_STRING:
    case MISER_PRIM_ENCODE_STRING:
    case MISER_PRIM_CHANGE_CASE:
    case MISER_PRIM_INTEGER_ADD:
    case MISER_PRIM_INTEGER_SUBTRACT:
    case MISER_PRIM_INTEGER_MULTIPLY:
    case MISER_PRIM_INTEGER_NEGATE:
    case MISER_PRIM_INTEGER_COMPARE:
    case MISER_PRIM_INTEGER_LOGAND:
    case MISER_PRIM_INTEGER_LOGIOR:
    case MISER_PRIM_INTEGER_LOGXOR:
    case MISER_PRIM_INTEGER_LOGNOT:
    case MISER_PRIM_INTEGER_ASH:
    case MISER_PRIM_INTEGER_LENGTH:
    case MISER_PRIM_INTEGER_LOGCOUNT:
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
    if (prim == MISER_PRIM_INTEGER_NEGATE || prim == MISER_PRIM_INTEGER_LOGNOT) {
        if (th->nhandles > THREAD_HANDLES - 1 || !is_fixnum(args[0])) {
            return 0;
        }
        if (prim == MISER_PRIM_INTEGER_LOGNOT) {
            th->acc = ~args[0] & ~(value)MISER_FIXNUM_TAG_MASK;
            return 1;
        }
        if (args[0] != make_fixnum(MISER_MOST_NEGATIVE_FIXNUM)) {
            th->acc = 0 - args[0];
            return 1;
        }
        return room_to_box(th) && prim_call(th, prim, args, &th->acc) == PRIM_OK;
    }
    if (prim == MISER_PRIM_INTEGER_ADD || prim == MISER_PRIM_INTEGER_SUBTRACT ||
        prim == MISER_PRIM_INTEGER_MULTIPLY) {
        return is_fixnum(args[0] | args[1]) && room_to_box(th) &&
               prim_call(th, prim, args, &th->acc) == PRIM_OK;
    }
    if (prim == MISER_PRIM_INTEGER_ASH ||
        (prim >= MISER_PRIM_INTEGER_LOGAND && prim <= MISER_PRIM_INTEGER_LOGXOR)) {
        unsigned op = prim == MISER_PRIM_INTEGER_ASH ? MISER_OP_ASH
                      : prim == MISER_PRIM_INTEGER_LOGAND ? MISER_OP_LOGAND
                      : prim == MISER_PRIM_INTEGER_LOGIOR ? MISER_OP_LOGIOR : MISER_OP_LOGXOR;

        return th->nhandles <= THREAD_HANDLES - 2 && is_fixnum(args[0] | args[1]) &&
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
    if (op == MISER_OP_MAKE_CLOSURE || op == MISER_OP_DX_MAKE_CLOSURE) {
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
#define CALL(c, args, fn) sljit_emit_icall(c, SLJIT_CALL, args, SLJIT_IMM, SLJIT_FUNC_ADDR(fn))

struct point {
    unsigned length;            /* zero between instruction boundaries */
    unsigned destination;       /* bytecode offset for a switch entry */
    struct sljit_label *label;  /* non-NULL once emitted */
};

struct patch {
    struct sljit_jump *jump;
    unsigned target;
    struct patch *next;
};

struct jump_table {
    struct sljit_read_only_buffer data;
    unsigned first, stride;
    struct jump_table *next;
};

struct float_carry {
    unsigned slot, store, load;
    int single;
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
    struct float_carry *carry;
    const value *constants;
    size_t offset;              /* of start in the template's code */
    struct call_site *sites;
    size_t nsites;
    struct sljit_label *entry, *tail_entry, *full_entry, *full_tail_entry;
    struct sljit_label *leave, *leave_next;     /* see emit_exit_code */
    unsigned char acc_tag, reg_tag[256];
    unsigned char acc_from, reg_from[256];      /* see reg_source */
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
        b->reg_from[slot] = 0;
    }
}

/* What to keep as the origin of a copy of reg: one more than it, or 0
 * for a distant register. */
static unsigned char copy_of(unsigned reg)
{
    return reg < UCHAR_MAX ? (unsigned char)(reg + 1) : 0;
}

static void set_reg_from(struct builder *b, unsigned slot, unsigned char from)
{
    if (slot < sizeof b->reg_from) {
        b->reg_from[slot] = from;
    }
}

/* The register that slot was last copied from, or else slot: where a
 * sample of an argument is, since a call overwrites the argument itself.
 * Also only a hint. */
static unsigned reg_source(const struct builder *b, unsigned slot)
{
    return slot < sizeof b->reg_from && b->reg_from[slot] ? b->reg_from[slot] - 1u : slot;
}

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

static void jump_to(struct sljit_compiler *c, struct sljit_label *label)
{
    sljit_set_label(sljit_emit_jump(c, SLJIT_JUMP), label);
}

/* Land n jumps on the next instruction. */
static void set_labels(struct sljit_compiler *c, struct sljit_jump **jumps, unsigned n)
{
    struct sljit_label *label = sljit_emit_label(c);

    while (n--) {
        sljit_set_label(jumps[n], label);
    }
}

/* A stop, an interrupt, or a deadline belongs to the interpreter. */
static struct sljit_jump *poll(struct sljit_compiler *c)
{
    return sljit_emit_cmp(c, SLJIT_NOT_EQUAL, FIELD(pending), SLJIT_IMM, 0);
}

static int can_resume(const unsigned char *start, unsigned pc, unsigned bytes);
static int32_t branch_delta(const unsigned char *end, int wide);

/* Where the function named by constant k is: in a symbol or in the
 * function cell of another name. */
static const value *global_function_slot(const struct builder *b, unsigned k)
{
    value name = b->constants[k];

    return is_type(name, MISER_WIDETAG_SYMBOL) ? &obj(name)[MISER_SYMBOL_FUNCTION]
           : is_type(name, MISER_WIDETAG_FUNCTION_CELL)
                 ? &obj(name)[MISER_FUNCTION_CELL_FUNCTION] : &b->constants[k];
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
        site->function = global_function_slot(b, p[0]);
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
    struct sljit_label *call_global, *call, *return_one, *return_values, *remember, *remember_cons;
};

#define SITE(name) SLJIT_MEM1(B), offsetof(struct call_site, name)
#define TARGET(name) SLJIT_MEM1(TMP), offsetof(struct native_code, name)
#define RETURN(name) SLJIT_MEM1(X), offsetof(struct thread, jit_returns[0].name)

/* If A is a headered pointer, leave its untagged address in X and its
 * widetag in HEADER; otherwise jump out through the returned jump. */
static struct sljit_jump *emit_load_widetag(struct sljit_compiler *c)
{
    struct sljit_jump *not_headered;

    sljit_emit_op2(c, SLJIT_AND, HEADER, 0, A, 0, SLJIT_IMM, 3);
    not_headered = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, HEADER, 0, SLJIT_IMM, 3);
    sljit_emit_op2(c, SLJIT_AND, X, 0, A, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
    sljit_emit_op1(c, SLJIT_MOV_U8, HEADER, 0, WORD(X, 0));
    return not_headered;
}

/* NIL and T stay in registers of their own. */
static void emit_constants(struct sljit_compiler *c)
{
    sljit_emit_op1(c, SLJIT_MOV, NIL_REG, 0, SLJIT_IMM, to_signed(vm.nil));
    sljit_emit_op1(c, SLJIT_MOV, T_REG, 0, SLJIT_IMM, to_signed(vm.t));
}

/* Leave the address of the first argument of the site in B in HEADER. */
static void emit_first_argument(struct sljit_compiler *c)
{
    sljit_emit_op1(c, SLJIT_MOV_U32, HEADER, 0, SITE(first));
    sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, HEADER, 0, FP, 0);
}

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

    fail[0] = sljit_emit_cmp(c, SLJIT_EQUAL, TARGET(full_entry), SLJIT_IMM, 0);
    fail[1] = poll(c);
    sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, SITE(count));
    fail[2] = sljit_emit_cmp(c, SLJIT_LESS | SLJIT_32, X, 0, TARGET(arity));
    fail[3] = sljit_emit_cmp(c, SLJIT_GREATER | SLJIT_32, X, 0, SLJIT_IMM, 255);
    sljit_emit_op1(c, SLJIT_MOV, FIELD(acc), A, 0);

    emit_first_argument(c);
    sljit_emit_op2(c, SLJIT_SHL, X, 0, X, 0, SLJIT_IMM, SLJIT_WORD_SHIFT);
    sljit_emit_op2(c, SLJIT_ADD, ARG, 0, HEADER, 0, X, 0);
    sljit_emit_op1(c, SLJIT_MOV_U32, EXTRA, 0, TARGET(positional));
    sljit_emit_op2(c, SLJIT_ADD, EXTRA, 0, EXTRA, 0, HEADER, 0);
    /* Keyword values wait above the arguments and the new frame. */
    sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, TARGET(frame));
    sljit_emit_op2(c, SLJIT_ADD, X, 0, X, 0, ARG, 0);
    sljit_emit_op1(c, SLJIT_MOV_U32, A, 0, TARGET(key_bytes));
    sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, X, 0);
    undo[0] = sljit_emit_cmp(c, SLJIT_GREATER, A, 0, FIELD(regs.fast));
    sljit_emit_op2(c, SLJIT_SUB, WORD_REG, 0, ARG, 0, EXTRA, 0);
    /* Two words for each cons. */
    no_list = sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, TARGET(rest), SLJIT_IMM, 0);
    sljit_emit_op2(c, SLJIT_SHL, HEADER, 0, WORD_REG, 0, SLJIT_IMM, 1);
    sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, HEADER, 0, FIELD(conses.ptr));
    undo[1] = sljit_emit_cmp(c, SLJIT_GREATER, HEADER, 0, FIELD(conses.limit));
    sljit_set_label(no_list, sljit_emit_label(c));

    no_keys = sljit_emit_cmp(c, SLJIT_EQUAL, X, 0, A, 0);
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, WORD_REG, 0, SLJIT_IMM, WORD_BYTES);
    undo[2] = sljit_emit_jump(c, SLJIT_NOT_ZERO);
    undo[3] = sljit_emit_cmp(c, SLJIT_GREATER, WORD_REG, 0, SLJIT_IMM, EXTRA_WORDS * WORD_BYTES);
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
    undo[4] = sljit_emit_jump(c, SLJIT_JUMP);
    sljit_set_label(found, sljit_emit_label(c));
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TARGET(keys));
    sljit_emit_op2(c, SLJIT_SUB, HEADER, 0, HEADER, 0, A, 0);
    sljit_emit_op2(c, SLJIT_LSHR, HEADER, 0, HEADER, 0, SLJIT_IMM, 1);
    sljit_emit_op1(c, SLJIT_MOV, A, 0, WORD(ARG, 1));
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM2(X, HEADER), 0, A, 0);
    jump_to(c, next);

    /* Without &KEY, more arguments than parameters are wrong without &REST. */
    sljit_set_label(no_keys, sljit_emit_label(c));
    undo[5] = sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, TARGET(rest), SLJIT_IMM, 0);
    sljit_set_label(done, sljit_emit_label(c));

    no_rest = sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, TARGET(rest), SLJIT_IMM, 0);
    emit_first_argument(c);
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

    emit_first_argument(c);
    emit_constants(c);
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, NIL_REG, 0);
    sljit_emit_op1(c, SLJIT_MOV, A, 0, FIELD(acc));
    emit_enter_callee(c, offsetof(struct native_code, full_entry),
                      offsetof(struct native_code, full_tail_entry));

    label = sljit_emit_label(c);
    for (i = 0; i < sizeof undo / sizeof *undo; i++) {
        sljit_set_label(undo[i], label);
    }
    emit_constants(c);
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, NIL_REG, 0);
    *slow = sljit_emit_label(c);
    for (i = 0; i < sizeof fail / sizeof *fail; i++) {
        sljit_set_label(fail[i], *slow);
    }
}

static void emit_release_fence(struct sljit_compiler *c);

#define METHODS(name) SLJIT_MEM1(B), offsetof(struct method_site, name)

/* Jumps to one label that comes later. */
struct jumps {
    struct sljit_compiler *compiler;
    struct sljit_jump *jump[56];
    size_t count;
};

static void add_jump(struct jumps *list, struct sljit_jump *jump)
{
    if (list->count == sizeof list->jump / sizeof *list->jump) {
        sljit_set_compiler_memory_error(list->compiler);
        return;
    }
    list->jump[list->count++] = jump;
}

static struct sljit_label *land_jumps(struct sljit_compiler *c, const struct jumps *list)
{
    struct sljit_label *label = sljit_emit_label(c);
    size_t i;

    for (i = 0; i < list->count; i++) {
        sljit_set_label(list->jump[i], label);
    }
    return label;
}

/* Set ACC to the wrapper of the value there. B holds the method site. */
static void emit_wrapper(struct sljit_compiler *c, struct jumps *fail)
{
    struct sljit_jump *immediate, *other, *instance, *structure, *code[2], *done[2];
    struct sljit_label *label;

    sljit_emit_op2(c, SLJIT_AND, X, 0, ACC, 0, SLJIT_IMM, 3);
    immediate = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, X, 0, SLJIT_IMM, 3);
    sljit_emit_op2(c, SLJIT_AND, A, 0, ACC, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
    sljit_emit_op1(c, SLJIT_MOV_U8, X, 0, WORD(A, 0));
    instance = sljit_emit_cmp(c, SLJIT_EQUAL, X, 0, SLJIT_IMM, MISER_WIDETAG_STANDARD_INSTANCE);
    structure = sljit_emit_cmp(c, SLJIT_EQUAL, X, 0, SLJIT_IMM, MISER_WIDETAG_STRUCTURE_INSTANCE);
    add_jump(fail, sljit_emit_cmp(c, SLJIT_EQUAL, X, 0, SLJIT_IMM, MISER_WIDETAG_ARRAY_HEADER));
    add_jump(fail, sljit_emit_cmp(c, SLJIT_EQUAL, X, 0, SLJIT_IMM, MISER_WIDETAG_FUNCALLABLE_INSTANCE));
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
    add_jump(fail, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, A, 0, SLJIT_IMM, MISER_CONS_LOWTAG));
    label = sljit_emit_label(c);
    sljit_set_label(other, label);
    sljit_set_label(code[0], label);
    sljit_set_label(code[1], label);
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, METHODS(builtins));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM2(A, X), SLJIT_WORD_SHIFT);
    add_jump(fail, sljit_emit_cmp(c, SLJIT_EQUAL, ACC, 0, NIL_REG, 0));
    done[0] = sljit_emit_jump(c, SLJIT_JUMP);

    sljit_set_label(structure, sljit_emit_label(c));
    sljit_emit_op1(c, SLJIT_MOV, A, 0, WORD(A, MISER_STRUCTURE_INSTANCE_LAYOUT));
    sljit_emit_op2(c, SLJIT_AND, A, 0, A, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
    sljit_emit_op1(c, SLJIT_MOV, X, 0, WORD(A, 0));
    sljit_emit_op2(c, SLJIT_AND, ACC, 0, X, 0, SLJIT_IMM, MISER_HEADER_WIDETAG_MASK);
    add_jump(fail, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, ACC, 0, SLJIT_IMM, MISER_WIDETAG_STRUCTURE_INSTANCE));
    sljit_emit_op2(c, SLJIT_LSHR, X, 0, X, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
    add_jump(fail, sljit_emit_cmp(c, SLJIT_LESS_EQUAL, X, 0, SLJIT_IMM, MISER_LAYOUT_WRAPPER_SLOT));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0,
                   WORD(A, MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_LAYOUT_WRAPPER_SLOT));
    add_jump(fail, sljit_emit_cmp(c, SLJIT_EQUAL, ACC, 0, NIL_REG, 0));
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

/* The discriminator publishes only wrappers with fixnum hashes here. Probe
 * at most four slots and let Lisp handle longer chains and cache misses. */
static void emit_probe(struct sljit_compiler *c, int two, struct jumps *fail, struct jumps *found)
{
    struct sljit_jump *vector, *other = NULL;
    unsigned i;

    /* One entry, or a table of them, or a number if there is none. */
    sljit_emit_op2(c, SLJIT_AND, X, 0, TMP, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
    vector = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, X, 0, SLJIT_IMM, MISER_CONS_LOWTAG);
    add_jump(found, emit_match_keys(c, two, &other));
    if (other) {
        add_jump(fail, other);
    }
    add_jump(fail, sljit_emit_jump(c, SLJIT_JUMP));

    sljit_set_label(vector, sljit_emit_label(c));
    add_jump(fail, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, X, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG));
    sljit_emit_op2(c, SLJIT_SUB, HEADER, 0, TMP, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV_U8, X, 0, WORD(HEADER, 0));
    add_jump(fail, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, X, 0, SLJIT_IMM, MISER_WIDETAG_SIMPLE_VECTOR));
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
        add_jump(fail, sljit_emit_cmp(c, SLJIT_EQUAL, TMP, 0, SLJIT_IMM, to_signed(vm.nil)));
        other = NULL;
        add_jump(found, emit_match_keys(c, two, &other));
        if (other) {
            sljit_set_label(other, sljit_emit_label(c));
        }
    }
    add_jump(fail, sljit_emit_jump(c, SLJIT_JUMP));
}

/* Check that the names among the arguments from X to NIL_REG are all in the
 * list T_REG, or symbols if that is T. Leave the values to the method. */
static void emit_check_names(struct sljit_compiler *c, struct jumps *fail)
{
    struct sljit_jump *any, *found, *done;
    struct sljit_label *next, *match;

    add_jump(fail, sljit_emit_cmp(c, SLJIT_EQUAL, T_REG, 0, SLJIT_IMM, to_signed(vm.nil)));
    sljit_emit_op2(c, SLJIT_SUB, ACC, 0, NIL_REG, 0, X, 0);
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, ACC, 0, SLJIT_IMM, WORD_BYTES);
    add_jump(fail, sljit_emit_jump(c, SLJIT_NOT_ZERO));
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
    add_jump(fail, sljit_emit_jump(c, SLJIT_JUMP));
    sljit_set_label(any, sljit_emit_label(c));
    sljit_emit_op2(c, SLJIT_AND, HEADER, 0, ACC, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
    add_jump(fail, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, HEADER, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG));
    sljit_emit_op1(c, SLJIT_MOV_U8, ACC, 0, SLJIT_MEM1(ACC), -MISER_OBJECT_LOWTAG);
    add_jump(fail, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, ACC, 0, SLJIT_IMM, MISER_WIDETAG_SYMBOL));
    jump_to(c, next);
    match = sljit_emit_label(c);
    sljit_set_label(done, match);
}

/* The method in TMP, a fixnum, is a slot's reader or writer. B holds the method site. */
static void emit_access_slot(struct sljit_compiler *c, struct shared_labels *shared,
                             struct jumps *fail)
{
    struct sljit_jump *writer, *tail;
    struct sljit_label *done;

    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, TMP, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
    add_jump(fail, sljit_emit_jump(c, SLJIT_NOT_ZERO));
    sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, METHODS(argument[0]));
    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM2(FP, X), 0);
    /* Other instances have their slots elsewhere. */
    sljit_emit_op2(c, SLJIT_AND, A, 0, A, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
    sljit_emit_op1(c, SLJIT_MOV_U8, X, 0, WORD(A, 0));
    add_jump(fail, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, X, 0, SLJIT_IMM, MISER_WIDETAG_STANDARD_INSTANCE));
    sljit_emit_op1(c, SLJIT_MOV, A, 0, WORD(A, MISER_STANDARD_INSTANCE_SLOTS));
    /* Another thread may have given it fewer slots since its wrapper was read. */
    sljit_emit_op1(c, SLJIT_MOV, X, 0, SLJIT_MEM1(A), -MISER_OBJECT_LOWTAG);
    sljit_emit_op2(c, SLJIT_LSHR, X, 0, X, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
    sljit_emit_op2(c, SLJIT_SHL, X, 0, X, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
    add_jump(fail, sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, TMP, 0, X, 0));
    sljit_emit_op2(c, SLJIT_SHL, TMP, 0, TMP, 0, SLJIT_IMM, SLJIT_WORD_SHIFT - MISER_FIXNUM_TAG_BITS);
    sljit_emit_op2(c, SLJIT_ADD, X, 0, A, 0, TMP, 0);
    writer = sljit_emit_cmp(c, SLJIT_NOT_EQUAL | SLJIT_32, METHODS(writer), SLJIT_IMM, 0);
    add_jump(fail, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, METHODS(reader), SLJIT_IMM, 0));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM1(X), WORD_BYTES - MISER_OBJECT_LOWTAG);
    add_jump(fail, sljit_emit_cmp(c, SLJIT_EQUAL, ACC, 0, METHODS(unbound)));

    done = sljit_emit_label(c);
    emit_constants(c);
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, SITE(resume));
    tail = sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0);
    sljit_emit_op1(c, SLJIT_MOV32, FIELD(mv_count), SLJIT_IMM, 1);
    sljit_emit_ijump(c, SLJIT_JUMP, A, 0);
    sljit_set_label(tail, shared->return_one);

    /* The new value is the first argument, and the object the second. */
    sljit_set_label(writer, sljit_emit_label(c));
    sljit_emit_op1(c, SLJIT_MOV_U32, TMP, 0, METHODS(argument[0]));
    sljit_emit_op2(c, SLJIT_ADD, TMP, 0, TMP, 0, FP, 0);
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, WORD(TMP, -1));
    emit_release_fence(c);
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(X), WORD_BYTES - MISER_OBJECT_LOWTAG, ACC, 0);
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, ACC, 0, SLJIT_IMM, 1);
    sljit_set_label(sljit_emit_jump(c, SLJIT_ZERO), done);
    /* Save the site across the barrier. DONE reloads the constant registers. */
    sljit_emit_op1(c, SLJIT_MOV_P, T_REG, 0, B, 0);
    sljit_emit_op2(c, SLJIT_SUB, B, 0, A, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
    sljit_emit_op2(c, SLJIT_ADD, A, 0, X, 0, SLJIT_IMM, WORD_BYTES - MISER_OBJECT_LOWTAG);
    sljit_set_label(sljit_emit_jump(c, SLJIT_FAST_CALL), shared->remember);
    sljit_emit_op1(c, SLJIT_MOV_P, B, 0, T_REG, 0);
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
    struct jumps fail = {.compiler = c}, found = {.compiler = c};
    struct sljit_jump *any, *one = NULL, *access, *plain, *none;
    struct sljit_label *loop, *label;
    int i;

    /* Load this once: another thread can give the site another one. */
    sljit_emit_op1(c, SLJIT_MOV_P, HEADER, 0, SITE(methods));
    unknown[0] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, A, 0, SLJIT_MEM1(HEADER),
                                offsetof(struct method_site, generic));
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, WORD(X, MISER_FUNCALLABLE_INSTANCE_FUNCTION));
    unknown[1] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_MEM1(HEADER),
                                offsetof(struct method_site, function));
    sljit_emit_op1(c, SLJIT_MOV_P, B, 0, HEADER, 0);

    sljit_emit_op1(c, SLJIT_MOV_P, TMP, 0, METHODS(cell));
    add_jump(&fail, sljit_emit_cmp(c, SLJIT_EQUAL, TMP, 0, SLJIT_IMM, 0));
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, WORD(TMP, 0));
    sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, METHODS(argument[0]));
    any = sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, X, 0, SLJIT_IMM, (sljit_s32)NO_ARGUMENT);
    for (i = 0; i < 2; i++) {
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM2(FP, X), 0);
        emit_wrapper(c, &fail);
        sljit_emit_op2(c, SLJIT_AND, A, 0, ACC, 0, SLJIT_IMM, ~MISER_LOWTAG_MASK);
        add_jump(&fail, sljit_emit_cmp(c, SLJIT_NOT_EQUAL,
                                       WORD(A, MISER_STRUCTURE_INSTANCE_FIXED_WORDS +
                                                   MISER_WRAPPER_SUCCESSOR_SLOT), NIL_REG, 0));
        if (!i) {
            sljit_emit_op1(c, SLJIT_MOV, T_REG, 0, ACC, 0);
            sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, METHODS(argument[1]));
            one = sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, X, 0, SLJIT_IMM, (sljit_s32)NO_ARGUMENT);
        }
    }
    for (i = 2; i--;) {
        emit_probe(c, i, &fail, &found);
        if (i) {
            sljit_set_label(one, sljit_emit_label(c));
        }
    }

    /* Without a class to dispatch on there can be only one entry. */
    sljit_set_label(any, sljit_emit_label(c));
    sljit_emit_op2(c, SLJIT_AND, X, 0, TMP, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
    add_jump(&fail, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, X, 0, SLJIT_IMM, MISER_CONS_LOWTAG));

    land_jumps(c, &found);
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
    add_jump(&fail, sljit_emit_cmp(c, SLJIT_GREATER, ACC, 0, FIELD(regs.fast)));
    plain = sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, METHODS(keys), SLJIT_IMM, 0);
    sljit_emit_op1(c, SLJIT_MOV, T_REG, 0, SLJIT_MEM1(TMP), -MISER_CONS_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_MEM1(TMP), WORD_BYTES - MISER_CONS_LOWTAG);
    none = sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, X, 0, NIL_REG, 0);
    emit_check_names(c, &fail);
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
    emit_constants(c);
    /* Keep the method entry for make_call on a miss. */
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
    jump_to(c, shared->call);

    sljit_set_label(access, sljit_emit_label(c));
    emit_access_slot(c, shared, &fail);

    *declined = land_jumps(c, &fail);
    emit_constants(c);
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
    slow[0] = poll(c);
    /* The new frame goes over the arguments. A tail call needs less. */
    emit_first_argument(c);
    sljit_emit_op1(c, SLJIT_MOV_U32, X, 0, TARGET(frame));
    sljit_emit_op2(c, SLJIT_ADD, X, 0, X, 0, HEADER, 0);
    slow[1] = sljit_emit_cmp(c, SLJIT_GREATER, X, 0, FIELD(regs.fast));

    emit_enter_callee(c, offsetof(struct native_code, entry),
                      offsetof(struct native_code, tail_entry));

    /* Any closure over the same code will do. A generic function and a
     * symbol stand for the function that they hold now. */
    sljit_set_label(other, sljit_emit_label(c));
    slow[2] = emit_load_widetag(c);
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
    slow[3] = sljit_emit_cmp(c, SLJIT_EQUAL, TMP, 0, SLJIT_IMM, 0);
    slow[4] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, HEADER, 0, TARGET(callee));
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
    slow[5] = emit_load_widetag(c);
    jump_to(c, after_sym);
    sljit_set_label(instance, sljit_emit_label(c));
    emit_find_method(c, shared, &declined, unknown);
    label = sljit_emit_label(c);
    sljit_emit_op1(c, SLJIT_MOV, A, 0, WORD(X, MISER_FUNCALLABLE_INSTANCE_FUNCTION));
    sljit_emit_op1(c, SLJIT_MOV_P, TMP, 0, SITE(target));
    sljit_set_label(sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, TARGET(callee)), hit);
    slow[6] = emit_load_widetag(c);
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
    sljit_emit_op1(c, SLJIT_MOV_P, B, 0, FIELD(jit_site));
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

/* The write barrier, as remember and remember_cons have it, for a fast
 * call after a store into the word at A of the headered object at B, or
 * of a cons. It uses every scratch register. */
static void emit_shared_barrier(struct sljit_compiler *c, struct shared_labels *shared)
{
    struct sljit_jump *image = NULL, *special, *large, *outside, *young;
    struct sljit_label *block, *dx, *in_image = NULL;
    sljit_sw image_base = to_signed((uintptr_t)vm.image.base), span = (sljit_sw)vm.image.span;
    sljit_sw dx_base = to_signed(vm.dx_arena.base), dx_bytes = (sljit_sw)vm.dx_arena.bytes;

    shared->remember = sljit_emit_label(c);
    sljit_emit_op_dst(c, SLJIT_FAST_ENTER, X, 0);
    if (span) {
        sljit_emit_op2(c, SLJIT_SUB, TMP, 0, A, 0, SLJIT_IMM, image_base);
        image = sljit_emit_cmp(c, SLJIT_LESS, TMP, 0, SLJIT_IMM, span);
    }
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(B), 0);
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, HEADER, 0, SLJIT_IMM,
                    HEADER_FLAG(MISER_FLAG_LARGE) | HEADER_FLAG(MISER_FLAG_DX));
    special = sljit_emit_jump(c, SLJIT_NOT_ZERO);

    /* What starts at B is in a block, and old if its line is marked. */
    block = sljit_emit_label(c);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, B, 0, SLJIT_IMM, BLOCK_BYTES - 1);
    sljit_emit_op2(c, SLJIT_AND, B, 0, B, 0, SLJIT_IMM, ~(sljit_sw)(BLOCK_BYTES - 1));
    sljit_emit_op2(c, SLJIT_LSHR, HEADER, 0, TMP, 0, SLJIT_IMM, LINE_SHIFT);
    sljit_emit_op2(c, SLJIT_ADD, HEADER, 0, HEADER, 0, B, 0);
    sljit_emit_op1(c, SLJIT_MOV_U8, HEADER, 0, SLJIT_MEM1(HEADER), offsetof(struct block, lines));
    young = sljit_emit_cmp(c, SLJIT_EQUAL, HEADER, 0, SLJIT_IMM, 0);
    sljit_emit_op2(c, SLJIT_LSHR, TMP, 0, TMP, 0, SLJIT_IMM, CARD_SHIFT);
    sljit_emit_op2(c, SLJIT_ADD, B, 0, B, 0, TMP, 0);
    sljit_emit_op1(c, SLJIT_MOV_U8, SLJIT_MEM1(B), offsetof(struct block, cards),
                   SLJIT_IMM, CARD_DIRTY);
    sljit_set_label(young, sljit_emit_label(c));
    sljit_emit_op_src(c, SLJIT_FAST_RETURN, X, 0);

    sljit_set_label(special, sljit_emit_label(c));
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, HEADER, 0, SLJIT_IMM, HEADER_FLAG(MISER_FLAG_DX));
    large = sljit_emit_jump(c, SLJIT_ZERO);

    /* What starts at B is on a DX stack, if anywhere. */
    dx = sljit_emit_label(c);
    sljit_emit_op2(c, SLJIT_SUB, TMP, 0, B, 0, SLJIT_IMM, dx_base);
    outside = sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, TMP, 0, SLJIT_IMM, dx_bytes);
    sljit_emit_op2(c, SLJIT_LSHR, TMP, 0, TMP, 0, SLJIT_IMM, DX_SLOT_SHIFT);
    sljit_emit_op2(c, SLJIT_MUL, TMP, 0, TMP, 0, SLJIT_IMM, sizeof(struct dx_slot));
    sljit_emit_op1(c, SLJIT_MOV_P, HEADER, 0, SLJIT_IMM, to_signed((uintptr_t)vm.dx_arena.slots));
    sljit_emit_op2(c, SLJIT_ADD, TMP, 0, TMP, 0, HEADER, 0);
    sljit_emit_op1(c, SLJIT_MOV_U8, SLJIT_MEM1(TMP), offsetof(struct dx_slot, written),
                   SLJIT_IMM, 1);
    sljit_set_label(outside, sljit_emit_label(c));
    sljit_emit_op_src(c, SLJIT_FAST_RETURN, X, 0);

    /* A large object, old if marked: its cards go down from its prefix. */
    sljit_set_label(large, sljit_emit_label(c));
    sljit_emit_op1(c, SLJIT_MOV_U8, TMP, 0, SLJIT_MEM1(B),
                   (sljit_sw)offsetof(struct large, mark) - (sljit_sw)sizeof(struct large));
    young = sljit_emit_cmp(c, SLJIT_EQUAL, TMP, 0, SLJIT_IMM, 0);
    sljit_emit_op1(c, SLJIT_MOV_U8, SLJIT_MEM1(B),
                   (sljit_sw)offsetof(struct large, dirty) - (sljit_sw)sizeof(struct large),
                   SLJIT_IMM, 1);
    sljit_emit_op2(c, SLJIT_SUB, TMP, 0, A, 0, B, 0);
    sljit_emit_op2(c, SLJIT_LSHR, TMP, 0, TMP, 0, SLJIT_IMM, CARD_SHIFT);
    sljit_emit_op2(c, SLJIT_SUB, B, 0, B, 0, TMP, 0);
    sljit_emit_op1(c, SLJIT_MOV_U8, SLJIT_MEM1(B), -(sljit_sw)sizeof(struct large) - 1,
                   SLJIT_IMM, CARD_DIRTY);
    sljit_set_label(young, sljit_emit_label(c));
    sljit_emit_op_src(c, SLJIT_FAST_RETURN, X, 0);

    if (span) {
        /* The word is at offset TMP of the image. */
        in_image = sljit_emit_label(c);
        sljit_set_label(image, in_image);
        sljit_emit_op2(c, SLJIT_LSHR, TMP, 0, TMP, 0, SLJIT_IMM, CARD_SHIFT);
        sljit_emit_op1(c, SLJIT_MOV_P, HEADER, 0, SLJIT_IMM, to_signed((uintptr_t)vm.image.cards));
        sljit_emit_op1(c, SLJIT_MOV_U8, SLJIT_MEM2(HEADER, TMP), 0, SLJIT_IMM, CARD_DIRTY);
        sljit_emit_op_src(c, SLJIT_FAST_RETURN, X, 0);
    }

    shared->remember_cons = sljit_emit_label(c);
    sljit_emit_op_dst(c, SLJIT_FAST_ENTER, X, 0);
    if (span) {
        sljit_emit_op2(c, SLJIT_SUB, TMP, 0, A, 0, SLJIT_IMM, image_base);
        sljit_set_label(sljit_emit_cmp(c, SLJIT_LESS, TMP, 0, SLJIT_IMM, span), in_image);
    }
    sljit_emit_op1(c, SLJIT_MOV, B, 0, A, 0);
    sljit_emit_op2(c, SLJIT_SUB, TMP, 0, A, 0, SLJIT_IMM, dx_base);
    sljit_set_label(sljit_emit_cmp(c, SLJIT_LESS, TMP, 0, SLJIT_IMM, dx_bytes), dx);
    jump_to(c, block);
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

/* Check that reg holds an object with the given widetag, leaving its
 * header word in HEADER. */
static void check_object(struct builder *b, int reg, unsigned widetag)
{
    check_tag(b, reg, MISER_LOWTAG_MASK, MISER_OBJECT_LOWTAG);
    sljit_emit_op1(b->c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(reg), -MISER_OBJECT_LOWTAG);
    check_tag(b, HEADER, MISER_HEADER_WIDETAG_MASK, widetag);
}

enum { INSTANCE_MISSES = 3 };

/* Jump unless reg holds a structure instance of at least LENGTH slots.
 * Returns the number of jumps. */
static unsigned check_instance(struct sljit_compiler *c, int reg, size_t length,
                               struct sljit_jump **miss)
{
    unsigned n = 0;

    sljit_emit_op2(c, SLJIT_AND, TMP, 0, reg, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
    miss[n++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV_U8, TMP, 0, SLJIT_MEM1(reg), -MISER_OBJECT_LOWTAG);
    miss[n++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0,
                               SLJIT_IMM, MISER_WIDETAG_STRUCTURE_INSTANCE);
    if (length) {
        miss[n++] = sljit_emit_cmp(c, SLJIT_LESS, SLJIT_MEM1(reg), -MISER_OBJECT_LOWTAG,
                                   SLJIT_IMM, (sljit_sw)length << MISER_HEADER_INFO_SHIFT);
    }
    return n;
}

/* Jump unless the structure instance in reg has the layout of the
 * structure named in B or one that includes it, and enough slots.
 * PLACE is a hint. A different chain of includes goes to structure_slots.
 * Returns the number of jumps. */
static unsigned check_layout(struct sljit_compiler *c, int reg, unsigned need, int place,
                             struct sljit_jump **miss)
{
    sljit_sw slots = MISER_STRUCTURE_INSTANCE_FIXED_WORDS * WORD_BYTES - MISER_OBJECT_LOWTAG;
    unsigned n;

    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(reg),
                   MISER_STRUCTURE_INSTANCE_LAYOUT * WORD_BYTES - MISER_OBJECT_LOWTAG);
    n = check_instance(c, HEADER, MISER_LAYOUT_LENGTH_SLOT + 1, miss);
    if (need) {
        sljit_emit_op1(c, SLJIT_MOV, TMP, 0,
                       SLJIT_MEM1(HEADER), slots + MISER_LAYOUT_LENGTH_SLOT * WORD_BYTES);
        sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, TMP, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
        miss[n++] = sljit_emit_jump(c, SLJIT_NOT_ZERO);
        miss[n++] = sljit_emit_cmp(c, SLJIT_SIG_LESS, TMP, 0,
                                   SLJIT_IMM, to_signed(make_fixnum(need)));
    }
    if (place >= 0) {
        struct sljit_jump *same = sljit_emit_cmp(c, SLJIT_EQUAL, B, 0, SLJIT_MEM1(HEADER),
                                                 slots + MISER_LAYOUT_NAME_SLOT * WORD_BYTES);

        sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(HEADER),
                       slots + MISER_LAYOUT_INHERITS_SLOT * WORD_BYTES);
        sljit_emit_op2(c, SLJIT_AND, TMP, 0, HEADER, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
        miss[n++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
        sljit_emit_op1(c, SLJIT_MOV_U8, TMP, 0, SLJIT_MEM1(HEADER), -MISER_OBJECT_LOWTAG);
        miss[n++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM,
                                   MISER_WIDETAG_SIMPLE_VECTOR);
        miss[n++] = sljit_emit_cmp(c, SLJIT_LESS, SLJIT_MEM1(HEADER), -MISER_OBJECT_LOWTAG,
                                   SLJIT_IMM, ((sljit_sw)place + 1) << MISER_HEADER_INFO_SHIFT);
        sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(HEADER),
                       ((sljit_sw)place + 1) * WORD_BYTES - MISER_OBJECT_LOWTAG);
        n += check_instance(c, HEADER, MISER_LAYOUT_LENGTH_SLOT + 1, miss + n);
        miss[n++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, B, 0, SLJIT_MEM1(HEADER),
                                   slots + MISER_LAYOUT_NAME_SLOT * WORD_BYTES);
        sljit_set_label(same, sljit_emit_label(c));
    } else {
        miss[n++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, B, 0, SLJIT_MEM1(HEADER),
                                   slots + MISER_LAYOUT_NAME_SLOT * WORD_BYTES);
    }
    return n;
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

enum { MATRIX_MISSES = 7, VECTOR_WRITE_MISSES = 6 };

static struct sljit_jump *typed_vector_read(struct builder *b, unsigned tag);
static unsigned vector_write(struct builder *b, unsigned tag, struct sljit_jump **miss);

/* The widetag to expect of the data vector of the rank-2 array that is
 * the argument in reg, or 0 if native code does not read and store such
 * elements itself. Without a sample, expect a simple vector. */
static unsigned matrix_tag(const struct builder *b, unsigned reg, int set)
{
    unsigned last = set ? MISER_WIDETAG_DOUBLE_FLOAT_VECTOR : MISER_WIDETAG_S64_VECTOR;
    const value *p;
    value data;
    unsigned w;

    reg = reg_source(b, reg);
    if (!b->sample || reg >= b->sampled) {
        return MISER_WIDETAG_SIMPLE_VECTOR;
    }
    if (!is_type(b->sample[reg], MISER_WIDETAG_ARRAY_HEADER)) {
        return 0;
    }
    p = obj(b->sample[reg]);
    data = word_load(&p[MISER_ARRAY_HEADER_DATA]);
    if (header_info(word_load(p)) != 2 || is_fixnum(word_load(&p[MISER_ARRAY_HEADER_DISPLACEMENT])) ||
        !is_headered(data)) {
        return 0;
    }
    w = widetag_of(data);
    return w == MISER_WIDETAG_SIMPLE_VECTOR || (w >= MISER_WIDETAG_U8_VECTOR && w <= last) ? w : 0;
}

/* The registers from reg on hold an array, a row and a column. Leave
 * the array's data vector in A and the element's index in B if the array
 * has rank 2 and is not displaced, and each subscript is within its own
 * axis, as matrix_element requires. Otherwise jump. Returns the number
 * of jumps. */
static unsigned matrix_index(struct sljit_compiler *c, unsigned reg, struct sljit_jump **miss)
{
    unsigned n = 0;

    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(reg));
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, A, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
    miss[n++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
    sljit_emit_op2(c, SLJIT_SUB, A, 0, A, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(A), 0);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_WIDETAG_MASK);
    miss[n++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_WIDETAG_ARRAY_HEADER);
    sljit_emit_op2(c, SLJIT_LSHR, HEADER, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
    miss[n++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, HEADER, 0, SLJIT_IMM, 2);
    /* A displaced array has a fixnum offset. */
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, WORD(A, MISER_ARRAY_HEADER_DISPLACEMENT));
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, TMP, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
    miss[n++] = sljit_emit_jump(c, SLJIT_ZERO);
    sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(reg + 1));
    sljit_emit_op1(c, SLJIT_MOV, X, 0, SLOT(reg + 2));
    sljit_emit_op2(c, SLJIT_OR, TMP, 0, B, 0, X, 0);
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, TMP, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
    miss[n++] = sljit_emit_jump(c, SLJIT_NOT_ZERO);
    miss[n++] = sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, B, 0,
                               WORD(A, MISER_ARRAY_HEADER_FIXED_WORDS));
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, WORD(A, MISER_ARRAY_HEADER_FIXED_WORDS + 1));
    miss[n++] = sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, X, 0, HEADER, 0);
    sljit_emit_op2(c, SLJIT_LSHR, B, 0, B, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
    sljit_emit_op2(c, SLJIT_MUL, B, 0, B, 0, HEADER, 0);
    sljit_emit_op2(c, SLJIT_ADD, B, 0, B, 0, X, 0);
    sljit_emit_op1(c, SLJIT_MOV, A, 0, WORD(A, MISER_ARRAY_HEADER_DATA));
    return n;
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
        int set = kind == LEAF_MATRIX_SET;
        unsigned tag = matrix_tag(b, first + set, set), n;
        struct sljit_jump *other[MATRIX_MISSES + VECTOR_WRITE_MISSES], *hit = NULL;

        if (tag) {
            n = matrix_index(c, first + set, other);
            if (set) {
                sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLOT(first));
                n += vector_write(b, tag, other + n);
            } else {
                other[n++] = typed_vector_read(b, tag);
            }
            hit = sljit_emit_jump(c, SLJIT_JUMP);
            /* Another kind of array or element, or an error for Lisp. */
            set_labels(c, other, n);
        }
        sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
        sljit_emit_op2(c, SLJIT_ADD, B, 0, FP, 0, SLJIT_IMM, first * WORD_BYTES);
        sljit_emit_op1(c, SLJIT_MOV32, TMP, 0, SLJIT_IMM, set);
        CALL(c, SLJIT_ARGS3(32, P, P, 32), matrix_element);
        miss[nmiss++] = sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));
        if (hit) {
            sljit_set_label(hit, sljit_emit_label(c));
        }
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
    set_labels(c, miss, nmiss);
    emit_call(b, tail);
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

static void double_result(struct builder *b, int pack)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *zero;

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
    pack_double(c, zero);
}

static void pack_single(struct sljit_compiler *c)
{
    sljit_emit_op1(c, SLJIT_MOV_U32, TMP, 0, TMP, 0);
    sljit_emit_op2(c, SLJIT_SHL, TMP, 0, TMP, 0, SLJIT_IMM, MISER_IMMEDIATE_PAYLOAD_SHIFT);
    sljit_emit_op2(c, SLJIT_OR, ACC, 0, TMP, 0, SLJIT_IMM, MISER_SINGLE_FLOAT_SUBTAG);
}

static void single_result(struct builder *b, int pack)
{
    struct sljit_compiler *c = b->c;

    sljit_emit_fcopy(c, SLJIT_COPY32_FROM_F32, SLJIT_FR0, TMP);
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

static void float_arithmetic(struct builder *b, int op)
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
    double_result(b, 1);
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
    single_result(b, 1);
    single_done = sljit_emit_jump(c, SLJIT_JUMP);

    /* Any other pair, even if the shortcut can take it, depends on the
     * current generic handler. */
    sljit_set_label(other, sljit_emit_label(c));
    sljit_set_label(generic, sljit_emit_label(c));
    sljit_set_label(mixed, sljit_emit_label(c));
    emit_call(b, 0);
    sljit_set_label(done, sljit_emit_label(c));
    sljit_set_label(single_done, sljit_emit_label(c));
}

/* A left shift fits if shifting back restores the tagged operand. A
 * right shift must clear the bits shifted into the tag. Never let the
 * hardware reduce an out-of-range shift count modulo the word size. */
static void shift_fixnum(struct builder *b, unsigned slot)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *right, *done;

    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(slot));
    sljit_emit_op2(c, SLJIT_OR, TMP, 0, A, 0, ACC, 0);
    check_fixnum(b, TMP);
    sljit_emit_op2(c, SLJIT_ASHR, B, 0, ACC, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
    right = sljit_emit_cmp(c, SLJIT_SIG_LESS, B, 0, SLJIT_IMM, 0);
    guard(b, sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, B, 0, SLJIT_IMM, 64));
    sljit_emit_op2(c, SLJIT_SHL, TMP, 0, A, 0, B, 0);
    sljit_emit_op2(c, SLJIT_ASHR, HEADER, 0, TMP, 0, B, 0);
    guard(b, sljit_emit_cmp(c, SLJIT_NOT_EQUAL, HEADER, 0, A, 0));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, TMP, 0);
    done = sljit_emit_jump(c, SLJIT_JUMP);

    sljit_set_label(right, sljit_emit_label(c));
    sljit_emit_op2(c, SLJIT_SUB, B, 0, SLJIT_IMM, 0, B, 0);
    sljit_emit_op2u(c, SLJIT_SUB | SLJIT_SET(SLJIT_GREATER), B, 0, SLJIT_IMM, 63);
    sljit_emit_select(c, SLJIT_GREATER, B, SLJIT_IMM, 63, B);
    sljit_emit_op2(c, SLJIT_ASHR, A, 0, A, 0, B, 0);
    sljit_emit_op2(c, SLJIT_AND, ACC, 0, A, 0, SLJIT_IMM, ~MISER_FIXNUM_TAG_MASK);
    sljit_set_label(done, sljit_emit_label(c));
}

static void binary(struct builder *b, unsigned op)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *other, *done;

    sljit_emit_op2(c, SLJIT_OR, TMP, 0, A, 0, B, 0);
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, TMP, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
    other = sljit_emit_jump(c, SLJIT_NOT_ZERO);
    switch (op) {
    case MISER_OP_LD_ADD_FX:
    case MISER_OP_ADD_FX:
    case MISER_OP_LD_ADD:
    case MISER_OP_ADD:
        checked_arithmetic(b, SLJIT_ADD, B, 0);
        break;
    case MISER_OP_SUB_FX:
    case MISER_OP_SUB:
        checked_arithmetic(b, SLJIT_SUB, B, 0);
        break;
    case MISER_OP_MUL_FX:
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
    /* A comparison in a promoted loop must exit rather than call a
     * helper that could clobber the loop-carried floating register. */
    if (b->carry || (op >= MISER_OP_ADD_FX && op <= MISER_OP_LD_ADD_FX)) {
        guard(b, other);
        return;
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
    if (b->carry && slot == b->carry->slot) {
        sljit_emit_fop1(b->c, single ? SLJIT_MOV_F32 : SLJIT_MOV_F64, freg, 0, SLJIT_FR2, 0);
    } else {
        sljit_emit_op1(b->c, SLJIT_MOV, A, 0, SLOT(slot));
        float_input(b, A, freg, single);
    }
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
            double_result(b, 0);
        } else if (last >= 0) {
            single_result(b, 0);
        }
        if (reg != last) {
            float_slot(b, (unsigned)reg, SLJIT_FR1, single);
            last = reg;
        }
        float_binary(c, op, single, register_on_right(op));
        next += b->points[next].length;
    }
    if (b->carry && next == b->carry->store) {
        /* Commit the STLD only after every guard, including the last
         * result's representation check. Until then FR2 holds the old sum. */
        if (single) {
            single_result(b, 0);
        } else {
            double_result(b, 0);
        }
        sljit_emit_fop1(c, single ? SLJIT_MOV_F32 : SLJIT_MOV_F64, SLJIT_FR2, 0, SLJIT_FR0, 0);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLOT(b->carry->load));
        next += b->points[next].length;
    } else if (float_store(b, next)) {
        unsigned tag = single ? MISER_WIDETAG_SINGLE_FLOAT_VECTOR : MISER_WIDETAG_DOUBLE_FLOAT_VECTOR;
        int move = single ? SLJIT_MOV_F32 : SLJIT_MOV_F64;

        if (single && last >= 0) {
            single_result(b, 0);
        }
        word_address(b, b->start[next + 1], b->start[next + 2], tag, 0);
        sljit_emit_fop1(c, move, SLJIT_MEM2(A, B), single ? 2 : 3, SLJIT_FR0, 0);
        next += b->points[next].length;
    } else if (single) {
        single_result(b, 1);
    } else {
        double_result(b, 1);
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
        unsigned tag = single ? MISER_WIDETAG_SINGLE_FLOAT_VECTOR : MISER_WIDETAG_DOUBLE_FLOAT_VECTOR;

        if (op == MISER_OP_LD_AREF1_F32 || op == MISER_OP_LD_AREF1_F64) {
            word_address(b, p[1], (int)p[0], tag, 0);
        } else {
            word_address(b, p[0], -1, tag, 0);
        }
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

/* The widetag to expect of the vector in reg: that of its sampled
 * value, or of a hint, if it is a specialized vector up to LAST; else a
 * simple vector's. */
static unsigned expected_vector(const struct builder *b, unsigned reg, unsigned last)
{
    if (b->sample && reg < b->sampled && is_headered(b->sample[reg])) {
        unsigned w = widetag_of(b->sample[reg]);

        if (w >= MISER_WIDETAG_U8_VECTOR && w <= last) {
            return w;
        }
    } else if (reg_tag(b, reg) && reg_tag(b, reg) < TAG_SELF) {
        return reg_tag(b, reg);
    }
    return MISER_WIDETAG_SIMPLE_VECTOR;
}

/* Read element B of the vector in A into ACC if the vector has the
 * widetag. Otherwise jump, with A and B as they were. */
static struct sljit_jump *typed_vector_read(struct builder *b, unsigned tag)
{
    static const int loads[] = {SLJIT_MOV_U8, SLJIT_MOV_S8, SLJIT_MOV_U16, SLJIT_MOV_S16,
                                SLJIT_MOV_U32, SLJIT_MOV_S32};
    struct sljit_compiler *c = b->c;
    struct sljit_jump *other;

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
    return other;
}

/* Inline the sampled integer width, or a simple-vector load. SVREF
 * must not accept a specialized vector even if its index is in range. */
static void vector_read(struct builder *b, unsigned reg, int simple_only)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *other = typed_vector_read(
        b, simple_only ? MISER_WIDETAG_SIMPLE_VECTOR
                       : expected_vector(b, reg, MISER_WIDETAG_S64_VECTOR));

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

/* Store ACC in the word at A, which belongs to a cons, or else to the
 * headered object at B, and call the shared write barrier, which uses
 * every scratch register. A fixnum or a flonum refers to nothing, and
 * needs no barrier: they alone have the low bit clear. */
static void emit_slot_store(struct sljit_compiler *c, int cons)
{
    struct sljit_jump *number;

    emit_release_fence(c);
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), 0, ACC, 0);
    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, ACC, 0, SLJIT_IMM, 1);
    number = sljit_emit_jump(c, SLJIT_ZERO);
    sljit_set_target(sljit_emit_jump(c, SLJIT_FAST_CALL),
                     cons ? vm.jit_shared.remember_cons : vm.jit_shared.remember);
    sljit_set_label(number, sljit_emit_label(c));
}

/* Store ACC as element B of the vector in A if the vector has the
 * widetag, B is an index into it, and ACC is one of its elements: for a
 * vector of integers, a fixnum in its range, and for one of floats, a
 * float that needs no box. Otherwise jump, with A and B perhaps changed.
 * Returns the number of jumps. */
static unsigned vector_write(struct builder *b, unsigned tag, struct sljit_jump **miss)
{
    static const int stores[] = {SLJIT_MOV_U8, SLJIT_MOV_U16, SLJIT_MOV_U32, SLJIT_MOV};
    struct sljit_compiler *c = b->c;
    unsigned n = 0;

    sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, B, 0, SLJIT_IMM, MISER_FIXNUM_TAG_MASK);
    miss[n++] = sljit_emit_jump(c, SLJIT_NOT_ZERO);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, A, 0, SLJIT_IMM, MISER_LOWTAG_MASK);
    miss[n++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
    sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(A), -MISER_OBJECT_LOWTAG);
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_WIDETAG_MASK);
    miss[n++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, tag);
    sljit_emit_op2(c, SLJIT_LSHR, HEADER, 0, HEADER, 0, SLJIT_IMM, MISER_HEADER_INFO_SHIFT);
    sljit_emit_op2(c, SLJIT_LSHR, B, 0, B, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
    miss[n++] = sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, B, 0, HEADER, 0);
    sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM, WORD_BYTES - MISER_OBJECT_LOWTAG);
    if (tag == MISER_WIDETAG_SIMPLE_VECTOR) {
        sljit_emit_op2(c, SLJIT_SHL, TMP, 0, B, 0, SLJIT_IMM, 3);
        sljit_emit_op2(c, SLJIT_SUB, B, 0, A, 0, SLJIT_IMM, WORD_BYTES);
        sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, TMP, 0);
        emit_slot_store(c, 0);
    } else if (tag >= MISER_WIDETAG_SINGLE_FLOAT_VECTOR) {
        int single = tag == MISER_WIDETAG_SINGLE_FLOAT_VECTOR;

        sljit_emit_op2(c, SLJIT_AND, TMP, 0, ACC, 0, SLJIT_IMM,
                       single ? MISER_IMMEDIATE_SUBTAG_MASK : MISER_FIXNUM_TAG_MASK);
        miss[n++] = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM,
                                   single ? MISER_SINGLE_FLOAT_SUBTAG : MISER_FLONUM_TAG);
        unpack_float(c, ACC, SLJIT_FR0, single);
        sljit_emit_fop1(c, single ? SLJIT_MOV_F32 : SLJIT_MOV_F64,
                        SLJIT_MEM2(A, B), single ? 2 : 3, SLJIT_FR0, 0);
    } else {
        unsigned kind = tag - MISER_WIDETAG_U8_VECTOR, bits = 8u << (kind / 2);
        int is_signed = kind & 1;
        /* Every bit a fixnum in the range leaves clear, once a signed
         * range has been moved up to start at zero. */
        uint64_t outside = bits < 64 ? ~(((UINT64_C(1) << bits) - 1) << MISER_FIXNUM_TAG_BITS)
                           : is_signed ? MISER_FIXNUM_TAG_MASK
                                       : MISER_FIXNUM_TAG_MASK | UINT64_C(1) << 63;

        if (is_signed && bits < 64) {
            sljit_emit_op2(c, SLJIT_ADD, TMP, 0, ACC, 0,
                           SLJIT_IMM, to_signed(UINT64_C(1) << (bits - 1 + MISER_FIXNUM_TAG_BITS)));
            sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, TMP, 0, SLJIT_IMM, to_signed(outside));
        } else {
            sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, ACC, 0, SLJIT_IMM, to_signed(outside));
        }
        miss[n++] = sljit_emit_jump(c, SLJIT_NOT_ZERO);
        sljit_emit_op2(c, SLJIT_ASHR, TMP, 0, ACC, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
        sljit_emit_op1(c, stores[kind / 2], SLJIT_MEM2(A, B), kind / 2, TMP, 0);
    }
    return n;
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

static int emit_special_access(struct builder *b, value sym, int is_store)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *global = NULL, *done;
    const value *value_slot;
    sljit_s32 mem;
    sljit_sw off;
    unsigned idx;

    if (!is_type(sym, MISER_WIDETAG_SYMBOL)) {
        return 0;
    }
    value_slot = &obj(sym)[MISER_SYMBOL_VALUE];
    idx = tls_index(sym);
    if (idx) {
        sljit_emit_op1(c, SLJIT_MOV_P, A, 0, FIELD(tls));
        mem = SLJIT_MEM1(A);
        off = (sljit_sw)idx * WORD_BYTES;
    } else {
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)obj(sym));
        sljit_emit_op2(c, SLJIT_LSHR, B, 0, A, 0, SLJIT_IMM, TLS_INDEX_SHIFT);
        global = sljit_emit_cmp(c, SLJIT_EQUAL, B, 0, SLJIT_IMM, 0);
        sljit_emit_op1(c, SLJIT_MOV_P, TMP, 0, FIELD(tls));
        mem = SLJIT_MEM2(TMP, B);
        off = 3;
    }
    if (!is_store) {
        sljit_emit_op1(c, SLJIT_MOV, A, 0, mem, off);
        done = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, A, 0, SLJIT_IMM, MISER_NO_BINDING_MARKER);
        if (global) {
            sljit_set_label(global, sljit_emit_label(c));
        }
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)value_slot);
        sljit_set_label(done, sljit_emit_label(c));
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, MISER_UNBOUND_MARKER));
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
    } else {
        struct sljit_jump *absent = sljit_emit_cmp(c, SLJIT_EQUAL, mem, off,
                                                   SLJIT_IMM, MISER_NO_BINDING_MARKER);
        struct sljit_label *slow;

        sljit_emit_op1(c, SLJIT_MOV, mem, off, ACC, 0);
        done = sljit_emit_jump(c, SLJIT_JUMP);
        slow = sljit_emit_label(c);
        sljit_set_label(absent, slow);
        if (global) {
            sljit_set_label(global, slow);
        }
        /* A symbol is in the image or in a block, and stays there while
         * this code does, so its card is known now. */
        emit_release_fence(c);
        sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM0(), (sljit_sw)(uintptr_t)value_slot, ACC, 0);
        sljit_emit_op1(c, SLJIT_MOV_U8, SLJIT_MEM0(),
                       (sljit_sw)(uintptr_t)(in_image(value_slot) ? image_card(value_slot)
                                                                  : block_card(obj(sym))),
                       SLJIT_IMM, CARD_DIRTY);
        sljit_set_label(done, sljit_emit_label(c));
    }
    return 1;
}

static int emit_bind(struct builder *b, value sym, int slot)
{
    struct sljit_compiler *c = b->c;
    int sym_op;
    sljit_sw sym_w, tls_off;
    sljit_s32 tls_mem;

    if (slot >= 0) {
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT((unsigned)slot));
        check_object(b, A, MISER_WIDETAG_SYMBOL);
        sljit_emit_op2(c, SLJIT_LSHR, HEADER, 0, HEADER, 0, SLJIT_IMM, TLS_INDEX_SHIFT);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, HEADER, 0, SLJIT_IMM, 0));
        sym_op = A;
        sym_w = 0;
        tls_mem = SLJIT_MEM2(TMP, HEADER);
        tls_off = 3;
    } else {
        unsigned idx;

        if (!is_type(sym, MISER_WIDETAG_SYMBOL) || !(idx = tls_index(sym))) {
            return 0;
        }
        sym_op = SLJIT_IMM;
        sym_w = to_signed(sym);
        tls_mem = SLJIT_MEM1(TMP);
        tls_off = (sljit_sw)idx * WORD_BYTES;
    }
    sljit_emit_op1(c, SLJIT_MOV_P, B, 0, FIELD(bsp));
    sljit_emit_op2(c, SLJIT_SUB, TMP, 0, FIELD(binds.fast), B, 0);
    guard(b, sljit_emit_cmp(c, SLJIT_SIG_LESS, TMP, 0, SLJIT_IMM, 2 * WORD_BYTES));
    sljit_emit_op1(c, SLJIT_MOV_P, TMP, 0, FIELD(tls));
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(B), 0, sym_op, sym_w);
    sljit_emit_op1(c, SLJIT_MOV, A, 0, tls_mem, tls_off);
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(B), WORD_BYTES, A, 0);
    sljit_emit_op2(c, SLJIT_ADD, FIELD(bsp), B, 0, SLJIT_IMM, 2 * WORD_BYTES);
    sljit_emit_op1(c, SLJIT_MOV, tls_mem, tls_off, ACC, 0);
    return 1;
}

static int emit_unbind(struct builder *b, unsigned count)
{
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
}

/* Stay in the thread's small region. A collection needs an interpreter exit. */
static value SLJIT_FUNC native_string(struct thread *th, value length)
{
    uint64_t n;
    size_t words;

    if (!is_fixnum(length) || fixnum_value(length) < 0) {
        return 0;
    }
    n = (uint64_t)fixnum_value(length);
    words = layout_words(MISER_WIDETAG_STRING, n);
    if (!words || words > LINE_BYTES / WORD_BYTES || !region_room(&th->small, words * WORD_BYTES)) {
        return 0;
    }
    return alloc_object(th, MISER_WIDETAG_STRING, n);
}

static int SLJIT_FUNC native_region_room(struct thread *th, size_t region_offset, size_t bytes)
{
    return region_room((struct region *)((char *)th + region_offset), bytes);
}

/* Bump-allocate bytes from the region at region_offset in struct thread,
 * leaving the untagged object address in A. */
static void emit_bump_alloc(struct builder *b, size_t region_offset, size_t bytes)
{
    struct sljit_compiler *c = b->c;
    sljit_sw ptr = (sljit_sw)(region_offset + offsetof(struct region, ptr));
    sljit_sw limit = (sljit_sw)(region_offset + offsetof(struct region, limit));

    struct sljit_label *again = sljit_emit_label(c);
    struct sljit_jump *room;

    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, SLJIT_MEM1(TH), ptr);
    sljit_emit_op2(c, SLJIT_SUB, B, 0, SLJIT_MEM1(TH), limit, A, 0);
    room = sljit_emit_cmp(c, SLJIT_GREATER_EQUAL, B, 0, SLJIT_IMM, (sljit_sw)bytes);
    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
    sljit_emit_op1(c, SLJIT_MOV, B, 0, SLJIT_IMM, (sljit_sw)region_offset);
    sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_IMM, (sljit_sw)bytes);
    CALL(c, SLJIT_ARGS3(32, P, W, W), native_region_room);
    guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));
    jump_to(c, again);
    sljit_set_label(room, sljit_emit_label(c));
    sljit_emit_op2(c, SLJIT_ADD, SLJIT_MEM1(TH), ptr, A, 0, SLJIT_IMM, (sljit_sw)bytes);
}

/* Bump-allocate bytes from the thread's DX stack, leaving the untagged
 * address in A. */
static void emit_dx_alloc(struct builder *b, size_t bytes)
{
    struct sljit_compiler *c = b->c;

    sljit_emit_op1(c, SLJIT_MOV_P, A, 0, FIELD(dxp));
    sljit_emit_op2(c, SLJIT_SUB, B, 0, FIELD(dx.fast), A, 0);
    guard(b, sljit_emit_cmp(c, SLJIT_LESS, B, 0, SLJIT_IMM, (sljit_sw)bytes));
    sljit_emit_op2(c, SLJIT_ADD, FIELD(dxp), A, 0, SLJIT_IMM, (sljit_sw)bytes);
}

static int emit_make_closure(struct builder *b, const unsigned *p, const value *k, int dx)
{
    struct sljit_compiler *c = b->c;
    unsigned first = p[1], count = p[2], i;
    size_t bytes = (MISER_CLOSURE_FIXED_WORDS + (size_t)count) * WORD_BYTES;

    if (dx ? bytes > DX_MAX_OBJECT_WORDS * WORD_BYTES : bytes >= MISER_LARGE_OBJECT_BYTES) {
        return 0;
    }
    if (dx) {
        emit_dx_alloc(b, bytes);
    } else {
        emit_bump_alloc(b, offsetof(struct thread, small), bytes);
    }
    sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), 0, SLJIT_IMM,
                   to_signed(make_header(MISER_WIDETAG_CLOSURE,
                                         dx ? 1u << MISER_FLAG_DX : 0, count)));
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

static void emit_byte_op(struct builder *b, unsigned op, const unsigned *p)
{
    struct sljit_compiler *c = b->c;
    struct sljit_jump *not_obj, *fast, *slow, *retry = NULL, *done;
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

    slow_label = sljit_emit_label(c);
    sljit_set_label(not_obj, slow_label);
    sljit_set_label(slow, slow_label);
    if (retry) {
        sljit_set_label(retry, slow_label);
    }
    emit_step(b);
    sljit_set_label(done, sljit_emit_label(c));
}

static unsigned char small_vector_tag(value v)
{
    unsigned w = is_headered(v) ? widetag_of(v) : 0;

    return w >= MISER_WIDETAG_U8_VECTOR && w <= MISER_WIDETAG_S32_VECTOR ? (unsigned char)w : 0;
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

/* Emit a non-branch, or return 0 to resume interpretation here. */
static int instruction(struct builder *b, unsigned op, const unsigned *p, const value *k)
{
    struct sljit_compiler *c = b->c;
    unsigned char next_tag = 0, next_from = 0;
    unsigned from, to, i;

    if (op >= MISER_OP_STA_0 && op <= MISER_OP_STA_15) {
        b->reg_tag[op - MISER_OP_STA_0] = b->acc_tag;
        b->reg_from[op - MISER_OP_STA_0] = b->acc_from;
        sljit_emit_op1(c, SLJIT_MOV, SLOT(op - MISER_OP_STA_0), ACC, 0);
        return 1;
    }
    switch (op) {
    case MISER_OP_NOP:
        next_tag = b->acc_tag;
        next_from = b->acc_from;
        break;
    case MISER_OP_LDA:
        next_tag = reg_tag(b, p[0]);
        next_from = copy_of(p[0]);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLOT(p[0]));
        break;
    case MISER_OP_STA:
        next_tag = b->acc_tag;
        next_from = b->acc_from;
        set_reg_tag(b, p[0], next_tag);
        set_reg_from(b, p[0], next_from);
        sljit_emit_op1(c, SLJIT_MOV, SLOT(p[0]), ACC, 0);
        break;
    case MISER_OP_MOVE:
    case MISER_OP_MOVE4:
        from = op == MISER_OP_MOVE ? p[0] : p[0] & 15;
        to = op == MISER_OP_MOVE ? p[1] : p[0] >> 4;
        set_reg_tag(b, to, reg_tag(b, from));
        set_reg_from(b, to, copy_of(from));
        next_tag = b->acc_tag;
        next_from = b->acc_from;
        sljit_emit_op1(c, SLJIT_MOV, SLOT(to), SLOT(from));
        break;
    case MISER_OP_STLD_ARG:
    case MISER_OP_STLD:
    case MISER_OP_STLD4:
        to = op == MISER_OP_STLD4 ? p[0] & 15 : p[0];
        from = op == MISER_OP_STLD4 ? p[0] >> 4 : p[1];
        next_tag = reg_tag(b, from);
        next_from = copy_of(from);
        set_reg_tag(b, to, b->acc_tag);
        set_reg_from(b, to, b->acc_from);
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
    case MISER_OP_DX_MAKE_CELL:
        if (op == MISER_OP_DX_MAKE_CELL) {
            emit_dx_alloc(b, MISER_VALUE_CELL_FIXED_WORDS * WORD_BYTES);
        } else {
            emit_bump_alloc(b, offsetof(struct thread, small),
                            MISER_VALUE_CELL_FIXED_WORDS * WORD_BYTES);
        }
        sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), 0, SLJIT_IMM,
                       to_signed(make_header(MISER_WIDETAG_VALUE_CELL,
                                             op == MISER_OP_DX_MAKE_CELL ? 1u << MISER_FLAG_DX : 0,
                                             0)));
        sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), MISER_VALUE_CELL_VALUE * WORD_BYTES, ACC, 0);
        emit_release_fence(c);
        sljit_emit_op2(c, SLJIT_OR, ACC, 0, A, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
        break;
    case MISER_OP_MAKE_CLOSURE:
    case MISER_OP_DX_MAKE_CLOSURE:
        if (!emit_make_closure(b, p, k, op == MISER_OP_DX_MAKE_CLOSURE)) {
            return 0;
        }
        break;
    case MISER_OP_CELL_REF:
        next_tag = TAG_CELL;
        check_object(b, ACC, MISER_WIDETAG_VALUE_CELL);
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM1(ACC),
                       MISER_VALUE_CELL_VALUE * WORD_BYTES - MISER_OBJECT_LOWTAG);
        break;
    case MISER_OP_CELL_SET:
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        check_object(b, A, MISER_WIDETAG_VALUE_CELL);
        sljit_emit_op2(c, SLJIT_SUB, B, 0, A, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
        sljit_emit_op2(c, SLJIT_ADD, A, 0, B, 0, SLJIT_IMM, MISER_VALUE_CELL_VALUE * WORD_BYTES);
        emit_slot_store(c, 0);
        break;
    case MISER_OP_CONS:
    case MISER_OP_DX_CONS:
        /* An exit for a collection must leave the original operands,
         * before either word has been written. */
        if (op == MISER_OP_DX_CONS) {
            emit_dx_alloc(b, 3 * WORD_BYTES);
            sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), 0, SLJIT_IMM, 0);
            sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), WORD_BYTES, SLOT(p[0]));
            sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), 2 * WORD_BYTES, ACC, 0);
            emit_release_fence(c);
            sljit_emit_op2(c, SLJIT_ADD, ACC, 0, A, 0, SLJIT_IMM, WORD_BYTES + MISER_CONS_LOWTAG);
        } else {
            emit_bump_alloc(b, offsetof(struct thread, conses), 2 * WORD_BYTES);
            sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), 0, SLOT(p[0]));
            sljit_emit_op1(c, SLJIT_MOV, SLJIT_MEM1(A), WORD_BYTES, ACC, 0);
            emit_release_fence(c);
            sljit_emit_op2(c, SLJIT_OR, ACC, 0, A, 0, SLJIT_IMM, MISER_CONS_LOWTAG);
        }
        break;
    case MISER_OP_DX_SAVE:
        next_tag = b->acc_tag;
        sljit_emit_op1(c, SLJIT_MOV_P, A, 0, FIELD(dxp));
        sljit_emit_op2(c, SLJIT_SUB, A, 0, A, 0, FIELD(dx.base));
        sljit_emit_op2(c, SLJIT_LSHR, A, 0, A, 0, SLJIT_IMM, 1);
        sljit_emit_op1(c, SLJIT_MOV, SLOT(p[0]), A, 0);
        break;
    case MISER_OP_DX_RESTORE:
        next_tag = b->acc_tag;
        if (vm.heap.stress || vm.heap.verify) {
            emit_step(b);
        } else {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
            sljit_emit_op2(c, SLJIT_SHL, A, 0, A, 0, SLJIT_IMM, 1);
            sljit_emit_op1(c, SLJIT_MOV_P, B, 0, FIELD(dx.base));
            sljit_emit_op2(c, SLJIT_ADD, FIELD(dxp), B, 0, A, 0);
        }
        break;
    case MISER_OP_SET_CAR:
    case MISER_OP_SET_CDR:
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        check_tag(b, A, MISER_LOWTAG_MASK, MISER_CONS_LOWTAG);
        sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM,
                       (op == MISER_OP_SET_CDR ? WORD_BYTES : 0) - MISER_CONS_LOWTAG);
        emit_slot_store(c, 1);
        break;
    case MISER_OP_STRUCT_TYPEP:
    case MISER_OP_STRUCT_REF:
    case MISER_OP_STRUCT_SET: {
        const value *name = &k[op == MISER_OP_STRUCT_SET ? p[1] : p[0]];
        unsigned slot = op == MISER_OP_STRUCT_SET ? p[2]
                        : op == MISER_OP_STRUCT_REF ? p[1] : 0;
        unsigned need = op == MISER_OP_STRUCT_TYPEP ? 0 : slot + 1;
        sljit_sw word = (MISER_STRUCTURE_INSTANCE_FIXED_WORDS + (sljit_sw)slot) * WORD_BYTES -
                        MISER_OBJECT_LOWTAG;
        int object = op == MISER_OP_STRUCT_REF ? ACC : A;
        struct sljit_jump *miss[3 * INSTANCE_MISSES + 6], *hit;
        unsigned n, settled = 0;

        if (op == MISER_OP_STRUCT_SET) {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        } else if (op == MISER_OP_STRUCT_TYPEP) {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, ACC, 0);
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, NIL_REG, 0);
        }
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)name);
        n = check_instance(c, object, need, miss);
        if (op == MISER_OP_STRUCT_TYPEP) {
            /* What is no structure instance is of no structure type. */
            settled = n;
        }
        n += check_layout(c, object, need, structure_place(*name), miss + n);
        if (op == MISER_OP_STRUCT_TYPEP) {
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, T_REG, 0);
        }
        hit = sljit_emit_jump(c, SLJIT_JUMP);

        /* Perhaps an instance of a structure that includes this one. */
        set_labels(c, miss + settled, n - settled);
        if (object != A) {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, object, 0);
        }
        sljit_emit_op1(c, SLJIT_MOV, TMP, 0, SLJIT_IMM, need);
        CALL(c, SLJIT_ARGS3(P, W, W, W), structure_slots);
        if (op == MISER_OP_STRUCT_TYPEP) {
            sljit_emit_op2u(c, SLJIT_SUB | SLJIT_SET_Z, A, 0, SLJIT_IMM, 0);
            sljit_emit_select(c, SLJIT_NOT_ZERO, ACC, T_REG, 0, NIL_REG);
        } else {
            guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0));
        }
        if (op == MISER_OP_STRUCT_SET) {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        }
        sljit_set_label(hit, sljit_emit_label(c));
        set_labels(c, miss, settled);
        if (op == MISER_OP_STRUCT_REF) {
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM1(ACC), word);
        } else if (op == MISER_OP_STRUCT_SET) {
            sljit_emit_op2(c, SLJIT_SUB, B, 0, A, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
            sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM, word);
            emit_slot_store(c, 0);
        }
        break;
    }
    case MISER_OP_INSTANCE_REF:
    case MISER_OP_INSTANCE_SET: {
        sljit_sw word = (MISER_STRUCTURE_INSTANCE_FIXED_WORDS + (sljit_sw)p[1]) * WORD_BYTES -
                        MISER_OBJECT_LOWTAG;
        struct sljit_jump *miss[INSTANCE_MISSES];
        unsigned n;

        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        n = check_instance(c, A, p[1] + 1, miss);
        while (n--) {
            guard(b, miss[n]);
        }
        if (op == MISER_OP_INSTANCE_REF) {
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM1(A), word);
        } else {
            sljit_emit_op2(c, SLJIT_SUB, B, 0, A, 0, SLJIT_IMM, MISER_OBJECT_LOWTAG);
            sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM, word);
            emit_slot_store(c, 0);
        }
        break;
    }
    case MISER_OP_OBJECT_REF:
    case MISER_OP_OBJECT_SET:
        if (!vm.heap.verify && (op == MISER_OP_OBJECT_REF || p[1] > 0)) {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
            header_address(b, A);
            if (op == MISER_OP_OBJECT_REF) {
                sljit_emit_op1(c, SLJIT_MOV, ACC, 0, SLJIT_MEM1(A), (sljit_sw)p[1] * WORD_BYTES);
                emit_acquire_fence(c);
            } else {
                sljit_emit_op1(c, SLJIT_MOV, B, 0, A, 0);
                sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM, (sljit_sw)p[1] * WORD_BYTES);
                emit_slot_store(c, 0);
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
                sljit_emit_op2(c, SLJIT_SHL, TMP, 0, B, 0, SLJIT_IMM, 1);
                sljit_emit_op1(c, SLJIT_MOV, B, 0, A, 0);
                sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, TMP, 0);
                emit_slot_store(c, 0);
            }
            break;
        }
        emit_step(b);
        break;
    case MISER_OP_LDA_SPECIAL:
    case MISER_OP_STA_SPECIAL:
        if (op == MISER_OP_STA_SPECIAL) {
            next_tag = b->acc_tag;
        }
        if (!emit_special_access(b, k[p[0]], op == MISER_OP_STA_SPECIAL)) {
            return 0;
        }
        break;
    case MISER_OP_BIND:
    case MISER_OP_BIND_X:
        next_tag = b->acc_tag;
        if (emit_bind(b, op == MISER_OP_BIND ? k[p[0]] : 0,
                      op == MISER_OP_BIND_X ? (int)p[0] : -1)) {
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
    case MISER_OP_DX_EXIT_POINT:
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
    case MISER_OP_LDA_FUNCTION: {
        /* An undefined function can be a closure, one for each name. */
        value undefined = word_load(&vm.roots[MISER_ROOT_UNDEFINED_FUNCTION]);
        struct sljit_jump *plain;

        if (!is_function(undefined)) {
            emit_step(b);
            break;
        }
        undefined = tag_pointer(template_of(undefined), MISER_FUNCTION_LOWTAG);
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLJIT_MEM0(),
                       (sljit_sw)(uintptr_t)global_function_slot(b, p[0]));
        check_tag(b, A, MISER_LOWTAG_MASK, MISER_FUNCTION_LOWTAG);
        sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, A, 0);
        sljit_emit_op1(c, SLJIT_MOV_U8, TMP, 0, SLJIT_MEM1(A), -MISER_FUNCTION_LOWTAG);
        plain = sljit_emit_cmp(c, SLJIT_NOT_EQUAL, TMP, 0, SLJIT_IMM, MISER_WIDETAG_CLOSURE);
        sljit_emit_op1(c, SLJIT_MOV, HEADER, 0, SLJIT_MEM1(A),
                       MISER_CLOSURE_TEMPLATE * WORD_BYTES - MISER_FUNCTION_LOWTAG);
        sljit_set_label(plain, sljit_emit_label(c));
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, HEADER, 0, SLJIT_IMM, to_signed(undefined)));
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
        break;
    }
    case MISER_OP_ALLOCATE_VECTOR:
        if (p[0] == MISER_WIDETAG_STRING) {
            sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
            sljit_emit_op1(c, SLJIT_MOV, B, 0, ACC, 0);
            CALL(c, SLJIT_ARGS2(W, P, W), native_string);
            guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, 0));
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
        } else {
            emit_step(b);
        }
        break;
    case MISER_OP_ALLOCATE:
    case MISER_OP_DX_ALLOCATE:
    case MISER_OP_DX_ALLOCATE_VECTOR:
    case MISER_OP_ADD_WORD: case MISER_OP_SUB_WORD: case MISER_OP_MUL_WORD:
    case MISER_OP_LOGAND_WORD: case MISER_OP_LOGIOR_WORD: case MISER_OP_LOGXOR_WORD:
    case MISER_OP_MV_LIST:
    case MISER_OP_DX_MV_LIST:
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

        sljit_emit_op1(c, SLJIT_MOV, B, 0, ACC, 0);
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        sljit_emit_op2(c, SLJIT_OR, TMP, 0, A, 0, B, 0);
        check_fixnum(b, TMP);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL, B, 0, SLJIT_IMM, 0));
        /* The tags divide away, and stay in the remainder. */
        if (op == MISER_OP_REMAINDER) {
            sljit_emit_op0(c, SLJIT_DIVMOD_SW);
            sljit_emit_op1(c, SLJIT_MOV, ACC, 0, B, 0);
            break;
        }
        /* Only by -1 can the quotient overflow. */
        negate = sljit_emit_cmp(c, SLJIT_EQUAL, B, 0, SLJIT_IMM, to_signed(make_fixnum(-1)));
        sljit_emit_op0(c, SLJIT_DIV_SW);
        sljit_emit_op2(c, SLJIT_SHL, ACC, 0, A, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
        done = sljit_emit_jump(c, SLJIT_JUMP);
        sljit_set_label(negate, sljit_emit_label(c));
        sljit_emit_op2(c, SLJIT_SUB | SLJIT_SET_OVERFLOW, A, 0, SLJIT_IMM, 0, A, 0);
        guard(b, sljit_emit_jump(c, SLJIT_OVERFLOW));
        sljit_emit_op1(c, SLJIT_MOV, ACC, 0, A, 0);
        sljit_set_label(done, sljit_emit_label(c));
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
            check_object(b, ACC, tag);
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
        /* link_exits expects every guard here to leave the operand in A. */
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
            binary(b, op);
        }
        break;
    case MISER_OP_SET_SVREF:
        word_address(b, p[0], p[1], MISER_WIDETAG_SIMPLE_VECTOR, 0);
        sljit_emit_op2(c, SLJIT_SHL, TMP, 0, B, 0, SLJIT_IMM, 3);
        sljit_emit_op2(c, SLJIT_SUB, B, 0, A, 0, SLJIT_IMM, WORD_BYTES);
        sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, TMP, 0);
        emit_slot_store(c, 0);
        break;
    case MISER_OP_SET_AREF1: {
        struct sljit_jump *miss[VECTOR_WRITE_MISSES], *done;
        unsigned n;

        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(p[1]));
        n = vector_write(b, expected_vector(b, p[0], MISER_WIDETAG_DOUBLE_FLOAT_VECTOR), miss);
        done = sljit_emit_jump(c, SLJIT_JUMP);
        set_labels(c, miss, n);
        sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[0]));
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLOT(p[1]));
        sljit_emit_op1(c, SLJIT_MOV, TMP, 0, ACC, 0);
        sljit_emit_op1(c, SLJIT_MOV_P, HEADER, 0, TH, 0);
        CALL(c, SLJIT_ARGS4(32, W, W, W, P), jit_vector_set);
        guard(b, sljit_emit_cmp(c, SLJIT_EQUAL | SLJIT_32, A, 0, SLJIT_IMM, 0));
        sljit_set_label(done, sljit_emit_label(c));
        break;
    }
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
        /* Packed records carry single floats in unsigned 32-bit lanes.
         * Reinterpret their bits in registers, including NaN payloads. */
        if (p[2] == 1 && p[0] == MISER_PRIM_BITS_SINGLE) {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[1]));
            check_fixnum(b, A);
            sljit_emit_op2(c, SLJIT_LSHR, TMP, 0, A, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
            guard(b, sljit_emit_cmp(c, SLJIT_GREATER, TMP, 0, SLJIT_IMM, UINT32_MAX));
            pack_single(c);
            break;
        }
        if (p[2] == 1 && p[0] == MISER_PRIM_SINGLE_BITS) {
            sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(p[1]));
            check_tag(b, A, MISER_IMMEDIATE_SUBTAG_MASK, MISER_SINGLE_FLOAT_SUBTAG);
            sljit_emit_op2(c, SLJIT_LSHR, TMP, 0, A, 0, SLJIT_IMM, MISER_IMMEDIATE_PAYLOAD_SHIFT);
            sljit_emit_op2(c, SLJIT_SHL, ACC, 0, TMP, 0, SLJIT_IMM, MISER_FIXNUM_TAG_BITS);
            break;
        }
        if (!supported_primitive(p[0]) || prim_arg_counts[p[0]] != p[2]) {
            return 0;
        }
        sljit_emit_op1(c, SLJIT_MOV_P, A, 0, TH, 0);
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
    b->acc_from = next_from;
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

/* Keep one slot in FR2 across a call-free loop. Its only write must be
 * a float result consumed by STLD; every read must have that precision.
 * No other edge may enter between the producer and the store. */
static int loop_carry(struct builder *b, struct float_carry *carry)
{
    const unsigned char *code = b->start;
    unsigned pc, slot;
    int read = 0;

    for (pc = 0; pc < b->bytes; pc += b->points[pc].length) {
        unsigned op = code[pc], next = pc + b->points[pc].length;
        int single = op >= MISER_OP_ADD_F32;

        if (!float_step(op, single) && op != MISER_OP_LD_ADD_F32 && op != MISER_OP_LD_ADD_F64) {
            continue;
        }
        if (next < b->bytes && code[next] == MISER_OP_CHECK_CLASS &&
            code[next + 1] == (single ? MISER_CLASS_SINGLE_FLOAT : MISER_CLASS_DOUBLE_FLOAT)) {
            next += b->points[next].length;
        }
        if (next >= b->bytes || (code[next] != MISER_OP_STLD4 && code[next] != MISER_OP_STLD)) {
            continue;
        }
        carry->slot = code[next] == MISER_OP_STLD4 ? code[next + 1] & 15 : code[next + 1];
        carry->load = code[next] == MISER_OP_STLD4 ? code[next + 1] >> 4 : code[next + 2];
        carry->single = single;
        carry->store = next;
        break;
    }
    if (pc == b->bytes || carry->slot == carry->load ||
        carry->slot >= b->frame || carry->load >= b->frame) {
        return 0;
    }
    slot = carry->slot;
    for (pc = 0; pc < b->bytes; pc += b->points[pc].length) {
        unsigned p[3], op = decode(code + pc, p);
        const char *format = instructions[op].format;

        if (pc == carry->store) {
            continue;
        }
        if (op >= MISER_OP_STA_0 && op <= MISER_OP_STA_15) {
            if (op - MISER_OP_STA_0 == slot) {
                return 0;
            }
            continue;
        }
        if ((op >= MISER_OP_JUMP && op <= MISER_OP_JUMP_IF_UNBOUND) || op == MISER_OP_STORE_JUMP) {
            unsigned next = pc + b->points[pc].length;
            int64_t target = (int64_t)next + branch_delta(code + next, op != code[pc]);

            if (target != 0 && target < b->bytes) {
                return 0;
            }
        } else if (op == MISER_OP_CHECK_CLASS) {
            if (p[0] != MISER_CLASS_FIXNUM && p[0] != MISER_CLASS_SINGLE_FLOAT &&
                p[0] != MISER_CLASS_DOUBLE_FLOAT) {
                return 0;
            }
        } else if (op < MISER_OP_ADD_FX || op > MISER_OP_LD_AREF1_F32) {
            switch (op) {
            case MISER_OP_LDA: case MISER_OP_STA: case MISER_OP_LDA_CONST: case MISER_OP_LDA_FIXNUM:
            case MISER_OP_MOVE: case MISER_OP_MOVE4: case MISER_OP_STLD: case MISER_OP_STLD4:
            case MISER_OP_LD_LESS: case MISER_OP_LD_LESS_EQ: case MISER_OP_LESS: case MISER_OP_LESS_EQ:
            case MISER_OP_GREATER: case MISER_OP_GREATER_EQ: case MISER_OP_NUM_EQ:
            case MISER_OP_LD_ADDI: case MISER_OP_ADD_FIXNUM:
                break;
            default:
                return 0;
            }
        }
        if (*format == 'd') {
            unsigned pair = p[0];

            if ((pair & 15) == slot || (pair >> 4) == slot) {
                return 0;
            }
        }
        if (*format == 'r' && (p[0] == slot || (format[1] == 'r' && p[1] == slot))) {
            unsigned load_add = carry->single ? MISER_OP_LD_ADD_F32 : MISER_OP_LD_ADD_F64;

            if (!float_step(op, carry->single) && op != load_add) {
                return 0;
            }
            read = 1;
        }
    }
    return read;
}

/* Interpreter entry, never a native backedge. On a bad seed the tagged
 * frame is already current. After import every exit spills an
 * allocation-free value from FR2. */
static void import_carry(struct builder *b)
{
    struct sljit_compiler *c = b->c;
    struct float_carry *carry = b->carry;
    struct sljit_jump *hit;

    sljit_emit_op1(c, SLJIT_MOV, A, 0, SLOT(carry->slot));
    sljit_emit_op2(c, SLJIT_AND, TMP, 0, A, 0, SLJIT_IMM,
                   carry->single ? MISER_IMMEDIATE_SUBTAG_MASK : MISER_FIXNUM_TAG_MASK);
    hit = sljit_emit_cmp(c, SLJIT_EQUAL, TMP, 0, SLJIT_IMM,
                         carry->single ? MISER_SINGLE_FLOAT_SUBTAG : MISER_FLONUM_TAG);
    sljit_emit_return(c, SLJIT_MOV_P, SLJIT_IMM, (sljit_sw)(uintptr_t)b->start);
    sljit_set_label(hit, sljit_emit_label(c));
    unpack_float(c, A, SLJIT_FR2, carry->single);
}

/* Go back to the interpreter at the offset in A, and store the state that
 * native code only keeps in registers. If the interpreter can continue in
 * native code after that instruction, HEADER is the address. */
static void emit_exit_code(struct builder *b)
{
    struct sljit_compiler *c = b->c;
    struct float_carry *carry = b->carry;

    b->leave_next = sljit_emit_label(c);
    sljit_emit_op1(c, SLJIT_MOV_P, FIELD(jit_next), HEADER, 0);
    b->leave = sljit_emit_label(c);
    sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM, to_signed((uintptr_t)b->start));
    sljit_emit_op1(c, SLJIT_MOV, FIELD(acc), ACC, 0);
    if (carry) {
        if (carry->single) {
            sljit_emit_fcopy(c, SLJIT_COPY32_FROM_F32, SLJIT_FR2, TMP);
            pack_single(c);
        } else {
            sljit_emit_fcopy(c, SLJIT_COPY_FROM_F64, SLJIT_FR2, TMP);
            sljit_emit_op2u(c, SLJIT_AND | SLJIT_SET_Z, TMP, 0, SLJIT_IMM, INT64_MAX);
            pack_double(c, sljit_emit_jump(c, SLJIT_ZERO));
        }
        sljit_emit_op1(c, SLJIT_MOV, SLOT(carry->slot), ACC, 0);
    }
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

static void resume_at(struct builder *b, unsigned offset, struct sljit_label *exit)
{
    sljit_emit_op1(b->c, SLJIT_MOV_U32, A, 0, SLJIT_IMM, offset);
    jump_to(b->c, exit);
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
        b->points[i].destination = delta >= 0 && dest < b->bytes && b->points[dest].length ? dest : i;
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
           op == MISER_OP_DX_MAKE_CELL || op == MISER_OP_DX_MAKE_CLOSURE ||
           op == MISER_OP_DX_CONS || op == MISER_OP_DX_ALLOCATE ||
           op == MISER_OP_DX_ALLOCATE_VECTOR || op == MISER_OP_DX_MV_LIST ||
           op == MISER_OP_EXIT_POINT || op == MISER_OP_DX_EXIT_POINT;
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

    for (p = b->exits; p; p = p->next) {
        /* All guards for one instruction share its exit. */
        if (!exit || last != p->target) {
            int resumable;

            exit = sljit_emit_label(b->c);
            last = p->target;
            if (last < bytes && takes_list(b->start[last]) &&
                last + b->points[last].length < bytes) {
                /* The object, in A, is not a cons. The end of a list is
                 * too common to leave for. */
                struct sljit_jump *other = sljit_emit_cmp(b->c, SLJIT_NOT_EQUAL, A, 0, NIL_REG, 0);

                sljit_emit_op1(b->c, SLJIT_MOV, ACC, 0, NIL_REG, 0);
                jump_to(b->c, b->points[last + b->points[last].length].label);
                sljit_set_label(other, sljit_emit_label(b->c));
            }
            resumable = last < bytes && can_resume(b->start, last, bytes);
            if (resumable) {
                sljit_set_label(sljit_emit_op_addr(b->c, SLJIT_MOV_ADDR, HEADER, 0),
                                b->points[last + b->points[last].length].label);
            }
            resume_at(b, last, resumable ? b->leave_next : b->leave);
        }
        sljit_set_label(p->jump, exit);
    }
}

/* If native code can enter the function, describe its parameters in *BLOCK
 * and return the words of its descriptor, or else NULL. */
static const value *direct_parameters(value *tp, unsigned index, size_t frame,
                                      struct native_code *block)
{
    size_t required, optional, key_words, rest;
    const value *d = read_descriptor(tp, index, &required, &optional, &key_words);

    if (!d || optional > MAX_OPTIONAL || key_words > 2 * MAX_KEYS ||
        (d[4] != vm.nil && !key_words)) {
        return NULL;
    }
    /* The native entries don't put the rest list on the DX stack. */
    if (is_fixnum(d[3]) && fixnum_value(d[3]) < 0) {
        return NULL;
    }
    rest = d[3] != vm.nil;
    if (required + optional + rest + key_words / 2 > frame) {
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

    if (count <= 8) {
        for (i = 0; i < count; i++) {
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

/* A direct call with just positional arguments enters here, with them in
 * place or, for a tail call, at the address in HEADER. The site in B says
 * how many of the last OPTIONAL there are; the rest get DEFAULTS. A call that
 * has given all parameters their values has entries of its own. */
static void emit_entries(struct builder *b, const struct native_code *block,
                         const value *defaults)
{
    struct sljit_compiler *c = b->c;
    struct sljit_label *loop;
    struct sljit_jump *missing[MAX_OPTIONAL], *supplied, *full = NULL;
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
        sljit_emit_op1(c, SLJIT_MOV_U32, A, 0, SITE(count));
        for (i = 0; i < optional; i++) {
            missing[i] = sljit_emit_cmp(c, SLJIT_EQUAL, A, 0, SLJIT_IMM, required + i);
        }
        supplied = sljit_emit_jump(c, SLJIT_JUMP);
        for (i = 0; i < optional; i++) {
            sljit_set_label(missing[i], sljit_emit_label(c));
            sljit_emit_op1(c, SLJIT_MOV, X, 0, SLJIT_MEM0(), (sljit_sw)(uintptr_t)&defaults[i]);
            sljit_emit_op1(c, SLJIT_MOV, SLOT(required + i), X, 0);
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
    for (; i < end && (end - i <= 12 || (end - i) % 4); i++) {
        sljit_emit_op1(c, SLJIT_MOV, SLOT(i), NIL_REG, 0);
    }
    if (i < end) {
        unsigned rest = end - i;

        sljit_emit_op2(c, SLJIT_ADD, A, 0, FP, 0, SLJIT_IMM, (sljit_sw)i * WORD_BYTES);
        sljit_emit_op1(c, SLJIT_MOV, B, 0, SLJIT_IMM, rest / 4);
        loop = sljit_emit_label(c);
        for (i = 0; i < 4; i++) {
            sljit_emit_op1(c, SLJIT_MOV, WORD(A, i), NIL_REG, 0);
        }
        sljit_emit_op2(c, SLJIT_ADD, A, 0, A, 0, SLJIT_IMM, 4 * WORD_BYTES);
        sljit_emit_op2(c, SLJIT_SUB | SLJIT_SET_Z, B, 0, B, 0, SLJIT_IMM, 1);
        sljit_set_label(sljit_emit_jump(c, SLJIT_NOT_ZERO), loop);
    }
}

/* An outer loop must have a native path back to its header. A function
 * starts after argument setup and must have a return, tail call, or loop. */
static struct sljit_label *emit_code(struct sljit_compiler *c, value *tp,
                                     const unsigned char *start, unsigned bytes, int loop,
                                     int direct, const value *sample, struct point *points,
                                     struct jump_table **tables, struct native_code *block)
{
    struct builder b = {0};
    struct float_carry carry = {0};
    const value *k = template_constants(tp);
    const unsigned char *entry = template_code(tp);
    const value *d;
    size_t length = (size_t)fixnum_value(tp[MISER_TEMPLATE_BYTECODE_LENGTH]);
    size_t offset = (size_t)(start - entry);
    unsigned next;
    size_t calls = 0, exits = 0;
    int complete = 0, floats = 0;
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
        exits += op == MISER_OP_EXIT_POINT || op == MISER_OP_DX_EXIT_POINT || op == MISER_OP_CATCH;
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
    if (!loop && direct && entry[0] == MISER_OP_ENTRY_EXACT) {
        b.self = tag_pointer(tp, MISER_FUNCTION_LOWTAG);
    }
    b.points = points;
    b.constants = k;
    b.offset = offset;
    b.sites = block->sites;
    if (loop && floats && loop_carry(&b, &carry)) {
        b.carry = &carry;
    }
    sljit_emit_enter(c, 0, SLJIT_ARGS2(P, P, W_R), SCRATCHES | SLJIT_ENTER_FLOAT(b.carry ? 3 : 2),
                     SAVEDS, 0);
    sljit_emit_op1(c, SLJIT_MOV_P, FP, 0, FIELD(fp));
    sljit_emit_op1(c, SLJIT_MOV_U32, HEAD, 0, FIELD(jit_head));
    sljit_emit_op1(c, SLJIT_MOV, ACC, 0, FIELD(acc));
    emit_constants(c);
    /* The second argument selects the body or a continuation. */
    sljit_emit_ijump(c, SLJIT_JUMP, B, 0);
    emit_exit_code(&b);
    if (b.self) {
        block->arity = entry[1];
        emit_entries(&b, block, NULL);
    } else if (!loop && direct && entry[0] == MISER_OP_ENTRY &&
               (d = direct_parameters(tp, entry[1], b.frame, block)) != NULL) {
        emit_entries(&b, block, d + 6);
    }
    body = sljit_emit_label(c);
    if (b.carry) {
        import_carry(&b);
    }
    for (;;) {
        unsigned p[3], op = decode(start + b.pc, p);
        int fallthrough = 1;

        next = b.pc + points[b.pc].length;
        if (!operands_fit(op, p, b.frame, header_info(tp[0]))) {
            return 0;
        }
        points[b.pc].label = sljit_emit_label(c);
        if (!points[b.pc].label) {
            return 0;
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
                complete |= target == 0;
            }
            if (op == MISER_OP_STORE_JUMP) {
                set_reg_tag(&b, p[0], b.acc_tag);
            }
            patch(&b, branch(c, op, p), (unsigned)target, target < bytes);
            fallthrough = op != MISER_OP_JUMP && op != MISER_OP_STORE_JUMP;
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
                   word_vector_path(&b, op, p, next)) {
            b.acc_tag = 0;
            next += WORD_MAP_BYTES;
        } else if (!instruction(&b, op, p, k)) {
            b.acc_tag = 0;
            if (can_resume(start, b.pc, bytes)) {
                guard(&b, sljit_emit_jump(c, SLJIT_JUMP));
            } else {
                resume_at(&b, b.pc, b.leave);
                fallthrough = 0;
                /* An exit to elsewhere ends a function as a return does. */
                complete |= !loop && op == MISER_OP_THROW;
            }
        }
        if (block->landings && (op == MISER_OP_EXIT_POINT || op == MISER_OP_DX_EXIT_POINT ||
                                op == MISER_OP_CATCH)) {
            add_landing(&b, block, b.pc + points[b.pc].length);
        }
        if (fallthrough) {
            if (next == bytes) {
                if (bytes == length - offset) {
                    return 0;
                }
                resume_at(&b, bytes, b.leave);
            } else if (points[next].label) {
                jump_to(c, points[next].label);
            } else {
                b.pc = next;
                continue;
            }
        }
        b.acc_tag = 0;
        if (!next_block(&b)) {
            break;
        }
    }
    if (!complete) {
        return 0;
    }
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
    emit_shared_barrier(c, &labels);
    emit_shared_call(c, &labels);
    code = sljit_generate_code(c, 0, NULL);
    if (code) {
        vm.jit_shared.call_global = sljit_get_label_addr(labels.call_global);
        vm.jit_shared.call = sljit_get_label_addr(labels.call);
        vm.jit_shared.return_one = sljit_get_label_addr(labels.return_one);
        vm.jit_shared.return_values = sljit_get_label_addr(labels.return_values);
        vm.jit_shared.remember = sljit_get_label_addr(labels.remember);
        vm.jit_shared.remember_cons = sljit_get_label_addr(labels.remember_cons);
        vm.jit_code_bytes += executable_bytes(sljit_get_generated_code_size(c));
    } else {
        report_error(c);
    }
    sljit_free_compiler(c);
    vm.jit_shared.code = code;
    return code != NULL;
}

/* Extend a loop fragment to the furthest backward jump targeting START,
 * so multi-arm tail loops don't drop back to the interpreter on later arms. */
static size_t loop_span(value *tp, const unsigned char *start, size_t bytes,
                        size_t limit, int *floats)
{
    const unsigned char *entry = template_code(tp);
    size_t length = (size_t)fixnum_value(tp[MISER_TEMPLATE_BYTECODE_LENGTH]);
    size_t offset = (size_t)(start - entry);
    size_t end, pc, span = bytes;
    int seen_float = 0;

    *floats = 0;
    if (offset > length || bytes > length - offset) {
        return bytes;
    }
    end = length - offset;
    if (end > limit) {
        end = limit;
    }
    for (pc = 0; pc < end; ) {
        unsigned op = start[pc], narrow = narrow_form(op), len;

        if (op >= MISER_OP_COUNT || (len = instructions[op].length) > end - pc) {
            break;
        }
        if (op >= MISER_OP_ADD_F64 && op <= MISER_OP_LD_AREF1_F32) {
            seen_float = 1;
        }
        pc += len;
        if ((narrow >= MISER_OP_JUMP && narrow <= MISER_OP_JUMP_IF_UNBOUND) ||
            narrow == MISER_OP_STORE_JUMP) {
            int32_t delta = branch_delta(start + pc, op != narrow);

            if ((int64_t)pc + delta == 0 && pc >= span) {
                span = pc;
                *floats = seen_float;
            }
        }
    }
    return span;
}

static int compile(value *tp, const unsigned char *pc, size_t bytes, const value *sample,
                   struct native_code *block)
{
    struct sljit_compiler *c;
    struct sljit_label *body;
    void *code = NULL;
    struct point *points;
    struct jump_table *tables = NULL;
    const unsigned char *entry = template_code(tp);
    size_t length = (size_t)fixnum_value(tp[MISER_TEMPLATE_BYTECODE_LENGTH]);
    size_t orig_bytes = bytes;
    int loop = bytes != 0;
    int at_entry = loop && pc == entry + 2 &&
                   (entry[0] == MISER_OP_ENTRY_EXACT || entry[0] == MISER_OP_ENTRY);
    unsigned span;

    if (loop) {
        int floats = 0;

        bytes = loop_span(tp, pc, bytes, at_entry ? FUNCTION_BYTES : LOOP_BYTES, &floats);
        if (at_entry && (bytes > orig_bytes || bytes > LOOP_BYTES) &&
            length > 2 && length - 2 <= FUNCTION_BYTES &&
            (bytes > LOOP_BYTES || !floats)) {
            loop = 0;
            bytes = 0;
        } else if (bytes > LOOP_BYTES) {
            bytes = orig_bytes;
        }
    }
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
    body = emit_code(c, tp, pc == entry ? pc + 2 : pc, span, loop, !at_entry,
                     sample, points, &tables, block);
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
        /* Keep the original back edge's span so exits past it are not
         * mistaken for guard misses in retry_later. */
        block->loop_bytes = orig_bytes;
        block->code_bytes = executable_bytes(sljit_get_generated_code_size(c)) +
                            block->nsites * sizeof *block->sites;
        block->code = code;
        block->body = sljit_get_label_addr(body);
    } else {
        report_error(c);
        free(block->sites);
        free(block->landings);
    }
    free(points);
    sljit_free_compiler(c);
    return code != NULL;
}

static void free_block(struct native_code *block)
{
    size_t i;

    for (i = 0; i < block->nsites; i++) {
        struct method_site *m = site_methods(&block->sites[i]);

        if (m != &no_methods && m != &refused_methods) {
            m->stale = 1;
        }
    }
    sljit_free_code(block->code, NULL);
    free(block->sites);
    free(block->landings);
}

static size_t jit_byte_limit_for(size_t heap)
{
    size_t min = JIT_MIN_BYTES, max = JIT_MAX_BYTES;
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
        uint32_t *table = malloc(size * sizeof *table);

        if (!table) {
            return NULL;
        }
        free(vm.jit_table);
        vm.jit_table = table;
        vm.jit_table_mask = size - 1;
        jit_rebuild_table();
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
        size_t s;

        jit_forget_returns(t);
        if (all) {
            memset(t->jit_callees, 0, sizeof t->jit_callees);
        }
        /* A thread that has exited has no sites left. */
        for (s = 0; s < 2 * (size_t)t->site_sets; s++) {
            struct jit_site *site = &t->sites[s / 2][s % 2];

            if (all || (site->compiled && site->compiled->evicted)) {
                *site = (struct jit_site){0};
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
 * Normal exits include a return from the outermost compiled function,
 * a branch past the end of the loop, and a callee's entry that leaves
 * its arguments to ENTRY. */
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
        (op == MISER_OP_DX_CONS && (size_t)(th->dx.fast - th->dxp) < 3 &&
         (size_t)(th->dx.end - th->dxp) >= 3) ||
        (op == MISER_OP_DX_MV_LIST && th->mv_count &&
         (size_t)(th->dx.fast - th->dxp) < 1 + (size_t)th->mv_count * 2 &&
         (size_t)(th->dx.end - th->dxp) >= 1 + (size_t)th->mv_count * 2) ||
        (op == MISER_OP_DX_MAKE_CELL &&
         (size_t)(th->dx.fast - th->dxp) < MISER_VALUE_CELL_FIXED_WORDS &&
         (size_t)(th->dx.end - th->dxp) >= MISER_VALUE_CELL_FIXED_WORDS) ||
        (op == MISER_OP_DX_MAKE_CLOSURE &&
         (size_t)(th->dx.fast - th->dxp) < MISER_CLOSURE_FIXED_WORDS + (size_t)th->pc[3] &&
         (size_t)(th->dx.end - th->dxp) >= MISER_CLOSURE_FIXED_WORDS + (size_t)th->pc[3]) ||
        (op == MISER_OP_DX_MAKE_CLOSURE_W &&
         (size_t)(th->dx.fast - th->dxp) < MISER_CLOSURE_FIXED_WORDS + (size_t)u16(th->pc + 5) &&
         (size_t)(th->dx.end - th->dxp) >= MISER_CLOSURE_FIXED_WORDS + (size_t)u16(th->pc + 5)) ||
        ((op == MISER_OP_DX_ALLOCATE || op == MISER_OP_DX_ALLOCATE_VECTOR) &&
         is_fixnum(th->acc) && !word_less(th->acc, 0) &&
         dx_eligible_widetag(th->pc[1]) &&
         layout_words(th->pc[1], (uint64_t)fixnum_value(th->acc)) <= DX_MAX_OBJECT_WORDS &&
         layout_words(th->pc[1], (uint64_t)fixnum_value(th->acc)) > (size_t)(th->dx.fast - th->dxp) &&
         layout_words(th->pc[1], (uint64_t)fixnum_value(th->acc)) <= (size_t)(th->dx.end - th->dxp)) ||
        ((op == MISER_OP_CALL_PRIM || op == MISER_OP_CALL_PRIM_W) && !room_to_box(th))) {
        return 0;
    }
    return op != MISER_OP_RETURN && op != MISER_OP_LD_RETURN && op != MISER_OP_RETURN_MV &&
           op != MISER_OP_ENTRY && (!bytes || (uintptr_t)th->pc - (uintptr_t)key < bytes);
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
    } else {
        const value *fp = th->fp;
        const struct jit_return *newest = newest_return(th);

        if (newest->fp != fp) {
            return 0;
        }
        next.pc = template_code(template_of(fp[MISER_FRAME_CALLER_FUNCTION])) +
                  fixnum_value(fp[MISER_FRAME_RETURN_PC]);
        next.fp = newest->caller_fp;
        next.address = newest->address;
        th->jit_head = (th->jit_head - (unsigned)sizeof *newest) & RETURN_MASK;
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

    for (n = 0; newest_return(th)->fp && newest_return(th)->fp > fp; n++) {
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
    /* This frame returns to the interpreter. The one that is waiting for
     * it may still continue in native code: see jit_resume. */
    newest_return(th)->fp = NULL;
    if (!execute(th, block->code, block->body) && retry_later(th, key, block->loop_bytes)) {
        /* The calls that the code made can have moved the table. */
        site = jit_site(th, key, 0);
        if (site->pc == key) {
            site->countdown = JIT_THRESHOLD;
        }
    }
}

/* Native code doesn't clear the slots that a return exposes above a small
 * callee. They hold valid values unless a collection has skipped them. If
 * the stack may now end within a caller's frame, only the interpreter can
 * return to it. */
static void clear_stack_frames(struct stack *regs, value *sp, value *high, struct thread *th)
{
    value *p;

    if (sp == regs->base) {
        if (th) {
            jit_forget_returns(th);
        }
        return;
    }
    if (high > regs->fast) {
        if (th) {
            jit_forget_returns(th);
        }
        if (high > regs->committed) {
            high = regs->committed;
        }
    }
    for (p = sp; p < high; p++) {
        *p = vm.nil;
    }
}

void jit_clear_stack(struct thread *th, value *high)
{
    clear_stack_frames(&th->regs, th->sp, high, th);
}

void jit_clear_context(struct context *c, value *high)
{
    clear_stack_frames(&c->regs, c->sp, high, NULL);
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
