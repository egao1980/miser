/* interp.c -- The bytecode interpreter, threads, and traps.
 *
 * A Lisp call never recurses in C: it pushes a frame on the thread's
 * register stack and continues in the interpreter loop. A trap calls
 * its handler the same way.
 */

#include <math.h>
#include <stdio.h>
#include <stdlib.h>

#include "miser.h"

struct vm vm;

#ifdef MISER_PROFILE_DISPATCH
/* Count trips through the switch, not instructions reached by direct
 * branches. Only the thread that initializes the VM writes the counters. */
static _Thread_local int profiling;
static unsigned long long dispatches[MISER_OP_COUNT + 1][MISER_OP_COUNT + 1][MISER_OP_COUNT];

static void count_dispatch(unsigned op)
{
    static unsigned older = MISER_OP_COUNT, previous = MISER_OP_COUNT;

    if (profiling && op < MISER_OP_COUNT) {
        dispatches[older][previous][op]++;
        older = previous;
        previous = op;
    }
}

static void report_dispatches(void)
{
    static const char *const names[] = {
#define X(name, number, operands, size) #name,
        MISER_OPCODE_LIST(X)
#undef X
        "START"
    };
    unsigned i, j, k;

    if (!profiling) {
        fputs("miser: worker exit interrupted dispatch profiling\n", stderr);
        return;
    }
    for (i = 0; i <= MISER_OP_COUNT; i++) {
        for (j = 0; j <= MISER_OP_COUNT; j++) {
            for (k = 0; k < MISER_OP_COUNT; k++) {
                if (dispatches[i][j][k]) {
                    fprintf(stderr, "dispatch,%s,%s,%s,%llu\n", names[i], names[j], names[k],
                            dispatches[i][j][k]);
                }
            }
        }
    }
}
#endif

static const char *const trap_names[] = {
#define X(name, string, count) string,
    MISER_TRAP_LIST(X)
#undef X
};

static const unsigned char trap_arg_counts[] = {
#define X(name, string, count) count,
    MISER_TRAP_LIST(X)
#undef X
};

const unsigned char prim_arg_counts[] = {
#define X(name, string, count) count,
    MISER_PRIMITIVE_LIST(X)
#undef X
};

static const char *const widetag_names[] = {
    "?",
#define X(name, string) string,
    MISER_WIDETAG_LIST(X)
#undef X
};

void vm_init(void)
{
    char *stress = os_getenv("MISER_GC_STRESS");
    char *threshold = os_getenv("MISER_GC_THRESHOLD");
    char *verify = os_getenv("MISER_GC_VERIFY");
    char *verbose = os_getenv("MISER_GC_VERBOSE");

#ifdef MISER_PROFILE_DISPATCH
    if (!profiling) {
        if (atexit(report_dispatches)) {
            vm_fatal("cannot register dispatch report");
        }
        profiling = 1;
    }
#endif
    os_init();
    memset(&vm, 0, sizeof vm);
#ifdef MISER_JIT
    {
        char *jit = os_getenv("MISER_JIT");

        vm.jit_enabled = !jit || strcmp(jit, "0") != 0;
        free(jit);
    }
#endif
    vm.argv = os_arguments(&vm.argc, 0);
    vm.first_argument = 1;
    heap_init();
    vm.heap.stress = stress != 0;
    vm.heap.verify = verify != 0;
    vm.heap.verbose = verbose != 0;
    if (threshold && strtoul(threshold, 0, 10) > 0) {
        vm.heap.threshold = vm.heap.fixed_threshold = (size_t)strtoul(threshold, 0, 10);
    }
    free(stress);
    free(threshold);
    free(verify);
    free(verbose);
    if (threads_init() != 0) {
        vm_fatal("cannot make the locks for threads");
    }
}

void vm_free(void)
{
    image_unload();
    heap_free();
    threads_free();
    ffi_free();
    memset(&vm, 0, sizeof vm);
}

_Noreturn void vm_fatal(const char *message)
{
    static const char prefix[] = "miser: fatal error: ";

    os_write(2, prefix, sizeof prefix - 1);
    os_write(2, message, strlen(message));
    os_write(2, "\n", 1);
    os_exit(VM_TRAP_EXIT);
}

/* Stacks. Each is committed 64 KB at a time as it grows, and trimmed
 * back after a collection. */

#define STACK_STEP ((size_t)64 * 1024)
#define SMALL_STACK ((size_t)16 * 1024 * 1024)
#define SMALL_RESERVE ((size_t)16 * 1024)

static void stack_update(struct stack *s)
{
    s->fast = s->committed < s->limit ? s->committed : s->limit;
}

static int stack_init(struct stack *s, size_t bytes, size_t reserve)
{
    size_t page = os_page_size();
    size_t total = (bytes + reserve + page - 1) / page * page;
    value *p = total < bytes || total > PTRDIFF_MAX ? 0 : os_reserve(total, page);

    if (!p) {
        return -1;
    }
    s->base = s->committed = p;
    s->end = p + total / WORD_BYTES;
    s->reserve = reserve / WORD_BYTES;
    s->limit = s->end - s->reserve;
    stack_update(s);
    return 0;
}

static void stack_free(struct stack *s)
{
    if (s->base) {
        os_release(s->base, (size_t)(s->end - s->base) * WORD_BYTES);
    }
    memset(s, 0, sizeof *s);
}

int stack_reach(struct stack *s, value *from, size_t count)
{
    size_t need = (size_t)(from - s->base) + count;
    int status = STACK_OK;

    if (need < count || need > (size_t)(s->end - s->base)) {
        return STACK_EXHAUSTED;
    }
    if (need > (size_t)(s->limit - s->base)) {
        s->limit = s->end;
        status = STACK_OVERFLOW;
    }
    if (need > (size_t)(s->committed - s->base)) {
        size_t bytes = (need * WORD_BYTES + STACK_STEP - 1) / STACK_STEP * STACK_STEP;
        value *to = bytes / WORD_BYTES < (size_t)(s->end - s->base)
                        ? s->base + bytes / WORD_BYTES : s->end;

        if (os_commit(s->committed, (size_t)(to - s->committed) * WORD_BYTES) != 0) {
            return STACK_EXHAUSTED;
        }
        s->committed = to;
    }
    stack_update(s);
    return status;
}

void stack_trim(struct stack *s, value *top)
{
    size_t keep = ((size_t)(top - s->base) * WORD_BYTES + 2 * STACK_STEP - 1) / STACK_STEP * STACK_STEP;

    if (keep / WORD_BYTES < (size_t)(s->committed - s->base)) {
        value *from = s->base + keep / WORD_BYTES;

        os_decommit(from, (size_t)(s->committed - from) * WORD_BYTES);
        s->committed = from;
        stack_update(s);
    }
}

/* Close the reserve zone again once the stack is back below it. */
static void stack_rearm(struct stack *s, value *top)
{
    if (s->limit == s->end && (size_t)(s->end - top) > s->reserve) {
        s->limit = s->end - s->reserve;
        stack_update(s);
    }
}

/* Threads. */

/* Commit and fill the first words of th's tls, which it reserves for
 * every thread-local index. */
static int tls_commit(struct thread *th, size_t words)
{
    size_t i;

    if (th->tls_words >= words) {
        return 0;
    }
    if (os_commit(th->tls + th->tls_words, (words - th->tls_words) * WORD_BYTES) != 0) {
        return -1;
    }
    for (i = th->tls_words; i < words; i++) {
        th->tls[i] = MISER_NO_BINDING_MARKER;
    }
    th->tls_words = words;
    return 0;
}

/* Give symbol a thread-local index, with room for it in every thread;
 * return it, or 0 if none is left or memory runs out. The world stops,
 * since other threads read the symbol's header. */
/* Give symbol a thread-local index if it has none. Return the index (> 0),
 * 0 if special variables are exhausted or memory ran out, or -1 if symbol
 * is a global variable (MISER_FLAG_GLOBAL) and cannot be dynamically bound. */
static int tls_assign(struct thread *th, value symbol)
{
    size_t page = os_page_size() / WORD_BYTES;
    unsigned index;
    struct thread *t;

    if (word_load(obj(symbol)) & HEADER_FLAG(MISER_FLAG_GLOBAL)) {
        return -1;
    }
    world_lock();
    stop_world(th);
    if (word_load(obj(symbol)) & HEADER_FLAG(MISER_FLAG_GLOBAL)) {
        start_world();
        world_unlock();
        return -1;
    }
    index = tls_index(symbol);
    if (!index && vm.tls_count + 1 < MISER_TLS_INDEX_LIMIT) {
        index = vm.tls_count + 1;
        for (t = vm.threads; t && index >= vm.tls_words; t = t->next) {
            if (t->state != THREAD_EXITED && tls_commit(t, vm.tls_words + page) != 0) {
                index = 0;
            }
        }
        if (index && index >= vm.tls_words) {
            vm.tls_words += page;
        }
        if (index) {
            vm.tls_count = index;
            word_fetch_or(obj(symbol), (value)index << TLS_INDEX_SHIFT);
        }
    }
    start_world();
    world_unlock();
    return (int)index;
}

int thread_setup(struct thread *th, size_t stack_bytes, int state)
{
    int failed;

    memset(th, 0, sizeof *th);
    atomic_init(&th->pending, 0);
#ifdef MISER_JIT
    /* Native code polls with an aligned load. MSVC reports "sometimes
     * lock-free" even on targets where this particular word qualifies. */
    if (!atomic_is_lock_free(&th->pending)) {
        vm_fatal("the JIT requires lock-free interrupt flags");
    }
#endif
    atomic_init(&th->fn, vm.nil);
    th->mv_buf = malloc((MISER_MULTIPLE_VALUES_LIMIT - 1) * sizeof *th->mv_buf);
    th->tls = os_reserve(MISER_TLS_INDEX_LIMIT * WORD_BYTES, os_page_size());
    if (!th->mv_buf || !th->tls || stack_init(&th->regs, stack_bytes, REGISTER_RESERVE) != 0 ||
        stack_init(&th->binds, SMALL_STACK, SMALL_RESERVE) != 0 ||
        stack_init(&th->ctl, SMALL_STACK, SMALL_RESERVE) != 0) {
        thread_release(th);
        return -1;
    }
    th->sp = th->regs.base;
    th->bsp = th->binds.base;
    th->csp = th->ctl.base;
    th->acc = vm.nil;
    th->float_traps = MISER_FLOAT_TRAP_OVERFLOW | MISER_FLOAT_TRAP_INVALID |
                      MISER_FLOAT_TRAP_DIVISION_BY_ZERO;
    /* Listed, the thread is a root of collections in other threads. */
    world_lock();
    failed = tls_commit(th, vm.tls_words) != 0;
    if (!failed) {
        th->id = ++vm.last_thread_id;
        th->state = state;
        vm.running += state == THREAD_RUNNING;
        th->next = vm.threads;
        vm.threads = th;
    }
    world_unlock();
    if (failed) {
        thread_release(th);
        return -1;
    }
    return 0;
}

int thread_init(struct thread *th, size_t stack_bytes)
{
    return thread_setup(th, stack_bytes, THREAD_RUNNING);
}

void thread_free(struct thread *th)
{
    struct thread **link = &vm.threads;

    world_lock();
    while (*link && *link != th) {
        link = &(*link)->next;
    }
    if (*link) {
        *link = th->next;
        vm.running -= th->state == THREAD_RUNNING;
    }
    world_unlock();
    thread_release(th);
}

void thread_release(struct thread *th)
{
    if (th->tls) {
        os_release(th->tls, MISER_TLS_INDEX_LIMIT * WORD_BYTES);
        th->tls = 0;
    }
    stack_free(&th->regs);
    stack_free(&th->binds);
    stack_free(&th->ctl);
    free(th->mv_buf);
    th->mv_buf = 0;
}

static void bind_special(struct thread *th, value symbol, unsigned slot, value v)
{
    th->bsp[0] = symbol;
    th->bsp[1] = th->tls[slot];
    th->bsp += 2;
    th->tls[slot] = v;
}

static void unbind_to(struct thread *th, value *to)
{
    while (th->bsp > to) {
        th->bsp -= 2;
        th->tls[tls_index(th->bsp[0])] = th->bsp[1];
    }
}

void thread_reset(struct thread *th)
{
    unbind_to(th, th->binds.base);
#ifdef MISER_JIT
    th->jit_resume.pc = NULL;
    th->jit_inhibited = 0;
#endif
    th->sp = th->regs.base;
    th->csp = th->ctl.base;
    th->nhandles = 0;
    th->mv_count = 0;
    th->cleanup_depth = 0;
    th->acc = vm.nil;
    atomic_store_explicit(&th->fn, vm.nil, memory_order_relaxed);
    atomic_store(&th->pending, 0);
    stack_rearm(&th->regs, th->sp);
    stack_rearm(&th->binds, th->bsp);
    stack_rearm(&th->ctl, th->csp);
    heap_reset_regions(th);
}

/* Diagnostics. */

void print_value(int fd, value v)
{
    char text[80];
    size_t length;
    const unsigned char *bytes;

    if (is_fixnum(v)) {
        snprintf(text, sizeof text, "%lld", (long long)fixnum_value(v));
    } else if (is_flonum(v)) {
        snprintf(text, sizeof text, "%.17gd0", flonum_value(v));
    } else if (is_character(v)) {
        snprintf(text, sizeof text, "#\\U+%04lX", (unsigned long)character_code(v));
    } else if (is_single_float(v)) {
        snprintf(text, sizeof text, "%.9g", (double)single_float_value(v));
    } else if (v == MISER_UNBOUND_MARKER || v == MISER_TOMBSTONE_MARKER) {
        snprintf(text, sizeof text, v == MISER_UNBOUND_MARKER ? "#<unbound>" : "#<tombstone>");
    } else if (is_type(v, MISER_WIDETAG_SYMBOL) &&
               is_type(obj(v)[MISER_SYMBOL_NAME], MISER_WIDETAG_STRING)) {
        bytes = string_bytes(obj(v)[MISER_SYMBOL_NAME], &length);
        os_write(fd, bytes, length);
        return;
    } else if (is_type(v, MISER_WIDETAG_STRING)) {
        bytes = string_bytes(v, &length);
        os_write(fd, "\"", 1);
        os_write(fd, bytes, length);
        os_write(fd, "\"", 1);
        return;
    } else if (is_cons(v)) {
        snprintf(text, sizeof text, "#<cons %p>", (void *)obj(v));
    } else if (is_headered(v) && widetag_of(v) <= MISER_WIDETAG_COUNT) {
        snprintf(text, sizeof text, "#<%s %p>", widetag_names[widetag_of(v)], (void *)obj(v));
    } else {
        snprintf(text, sizeof text, "#<0x%llx>", (unsigned long long)v);
    }
    os_write(fd, text, strlen(text));
}

/* Print a trap that has no handler. */
static void report_trap(int trap, const value *args)
{
    unsigned i;

    os_write(2, "miser: trap ", 12);
    os_write(2, trap_names[trap], strlen(trap_names[trap]));
    for (i = 0; i < trap_arg_counts[trap]; i++) {
        os_write(2, " ", 1);
        print_value(2, args[i]);
    }
    os_write(2, "\n", 1);
}

/* Classify a float result that is not a flonum by its operands.
 * Return the trap to raise, or -1. */
int float_trap(double result, double x, double y, int division, unsigned mask)
{
    if (isnan(result)) {
        return !isnan(x) && !isnan(y) && (mask & MISER_FLOAT_TRAP_INVALID)
                   ? MISER_TRAP_FLOATING_POINT_INVALID_OPERATION : -1;
    }
    if (isinf(result) && !isinf(x) && !isinf(y)) {
        if (division && y == 0.0) {
            return mask & MISER_FLOAT_TRAP_DIVISION_BY_ZERO ? MISER_TRAP_DIVISION_BY_ZERO : -1;
        }
        return mask & MISER_FLOAT_TRAP_OVERFLOW ? MISER_TRAP_FLOATING_POINT_OVERFLOW : -1;
    }
    return -1;
}

/* Helpers of the interpreter. */

static int eql(value a, value b)
{
    value *p = obj(a);
    value *q = obj(b);
    size_t i;

    if (a == b) {
        return 1;
    }
    if (!is_headered(a) || !is_headered(b) ||
        header_widetag(p[0]) != header_widetag(q[0]) ||
        header_info(p[0]) != header_info(q[0])) {
        return 0;
    }
    switch (header_widetag(p[0])) {
    case MISER_WIDETAG_DOUBLE_FLOAT:
    case MISER_WIDETAG_COMPLEX_SINGLE_FLOAT:
        return p[1] == q[1];
    case MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT:
        return p[1] == q[1] && p[2] == q[2];
    case MISER_WIDETAG_RATIO:
    case MISER_WIDETAG_COMPLEX_RATIONAL:
        return eql(p[1], q[1]) && eql(p[2], q[2]);
    case MISER_WIDETAG_BIGNUM:
        for (i = 1; i <= header_info(p[0]); i++) {
            if (p[i] != q[i]) {
                return 0;
            }
        }
        return 1;
    default:
        return 0;
    }
}

static int typep_class(value v, unsigned class)
{
    switch (class) {
    case MISER_CLASS_T:
        return 1;
    case MISER_CLASS_FIXNUM:
        return is_fixnum(v);
    case MISER_CLASS_CONS:
        return is_cons(v);
    case MISER_CLASS_LIST:
        return is_cons(v) || v == vm.nil;
    case MISER_CLASS_NULL:
        return v == vm.nil;
    case MISER_CLASS_SYMBOL:
        return is_type(v, MISER_WIDETAG_SYMBOL);
    case MISER_CLASS_FUNCTION:
        return is_function(v);
    case MISER_CLASS_CHARACTER:
        return is_character(v);
    case MISER_CLASS_SINGLE_FLOAT:
        return is_single_float(v);
    case MISER_CLASS_DOUBLE_FLOAT:
        return is_flonum(v) || is_type(v, MISER_WIDETAG_DOUBLE_FLOAT);
    case MISER_CLASS_INTEGER:
        return is_fixnum(v) || is_type(v, MISER_WIDETAG_BIGNUM);
    case MISER_CLASS_SIMPLE_VECTOR:
        return is_type(v, MISER_WIDETAG_SIMPLE_VECTOR);
    case MISER_CLASS_SIMPLE_STRING:
        return is_type(v, MISER_WIDETAG_STRING);
    case MISER_CLASS_STRUCTURE:
        return is_type(v, MISER_WIDETAG_STRUCTURE_INSTANCE);
    case MISER_CLASS_VALUE_CELL:
        return is_type(v, MISER_WIDETAG_VALUE_CELL);
    case MISER_CLASS_EXIT_POINT:
        return is_type(v, MISER_WIDETAG_EXIT_POINT);
    case MISER_CLASS_U8_VECTOR:
        return is_type(v, MISER_WIDETAG_U8_VECTOR);
    case MISER_CLASS_ARRAY:
        return is_data_vector(v) || is_type(v, MISER_WIDETAG_ARRAY_HEADER);
    case MISER_CLASS_VECTOR:
        return is_data_vector(v) ||
               (is_type(v, MISER_WIDETAG_ARRAY_HEADER) && header_info(obj(v)[0]) == 1);
    case MISER_CLASS_HEADERED:
        return is_headered(v);
    case MISER_CLASS_NUMBER:
        if (is_fixnum(v) || is_single_float(v) || is_flonum(v)) {
            return 1;
        }
        if (is_headered(v)) {
            unsigned tag = widetag_of(v);
            return tag >= MISER_WIDETAG_DOUBLE_FLOAT &&
                   tag <= MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT;
        }
        return 0;
    default:
        return 0;
    }
}

static unsigned type_code(value v)
{
    if (is_fixnum(v)) {
        return MISER_TYPE_CODE_FIXNUM;
    }
    if (is_flonum(v)) {
        return MISER_TYPE_CODE_FLONUM;
    }
    if (is_cons(v)) {
        return MISER_TYPE_CODE_CONS;
    }
    if (is_headered(v)) {
        return widetag_of(v);
    }
    if (is_character(v)) {
        return MISER_TYPE_CODE_CHARACTER;
    }
    if (is_single_float(v)) {
        return MISER_TYPE_CODE_SINGLE_FLOAT;
    }
    return v == MISER_UNBOUND_MARKER ? MISER_TYPE_CODE_UNBOUND_MARKER
                                     : MISER_TYPE_CODE_TOMBSTONE_MARKER;
}

/* Return the template or closure that a call of f runs, or 0 if f is not
 * callable. Store the symbol or function name called through, if any,
 * in *name. */
static inline value callable(value f, value *name)
{
    for (;;) {
        if (is_function(f)) {
            if (widetag_of(f) != MISER_WIDETAG_FUNCALLABLE_INSTANCE) {
                return f;
            }
            f = word_load(&obj(f)[MISER_FUNCALLABLE_INSTANCE_FUNCTION]);
        } else if (is_type(f, MISER_WIDETAG_SYMBOL)) {
            *name = f;
            f = word_load(&obj(f)[MISER_SYMBOL_FUNCTION]);
        } else if (is_type(f, MISER_WIDETAG_FUNCTION_CELL)) {
            *name = obj(f)[MISER_FUNCTION_CELL_NAME];
            f = word_load(&obj(f)[MISER_FUNCTION_CELL_FUNCTION]);
        } else {
            return 0;
        }
    }
}

static value *undefined_template(void)
{
    value f = vm.roots[MISER_ROOT_UNDEFINED_FUNCTION];

    return is_function(f) ? template_of(f) : 0;
}

static inline value global_function(value cell, value *name)
{
    if (is_type(cell, MISER_WIDETAG_FUNCTION_CELL)) {
        *name = obj(cell)[MISER_FUNCTION_CELL_NAME];
        return word_load(&obj(cell)[MISER_FUNCTION_CELL_FUNCTION]);
    }
    *name = cell;
    return word_load(&obj(cell)[MISER_SYMBOL_FUNCTION]);
}

#ifdef MISER_JIT
/* Leave traps, including the name of an undefined function, to run(). */
value jit_callee(value f)
{
    value name, callee = callable(f, &name);

    return callee && template_of(callee) != undefined_template() ? callee : 0;
}

value jit_eql(value a, value b)
{
    return eql(a, b) ? vm.t : vm.nil;
}

value jit_type_code(value v)
{
    return make_fixnum(type_code(v));
}

value jit_typep(value v, unsigned class)
{
    return typep_class(v, class) ? vm.t : vm.nil;
}
#endif

/* Multiply two fixnums; return 0 if the product is not a fixnum. */
static int fixnum_multiply(value a, value b, value *product)
{
    int64_t x = fixnum_value(a);
    int64_t y = fixnum_value(b);
    uint64_t ux = x < 0 ? 0 - (uint64_t)x : (uint64_t)x;
    uint64_t uy = y < 0 ? 0 - (uint64_t)y : (uint64_t)y;
    int negative = (x < 0) != (y < 0);
    uint64_t limit = (UINT64_C(1) << 61) - (negative ? 0 : 1);
    uint64_t m;

    if ((ux | uy) >> 30 && uy && ux > limit / uy) {
        return 0;
    }
    m = ux * uy;
    *product = (negative ? 0 - m : m) << MISER_FIXNUM_TAG_BITS;
    return 1;
}

/* The fast paths of LOGAND, LOGIOR, LOGXOR, ASH, QUOTIENT, and
 * REMAINDER on two fixnums. Return 0 if the result is not a fixnum or
 * the divisor is zero. */
int fixnum_arithmetic(unsigned op, value a, value b, value *result)
{
    int64_t x = fixnum_value(a);
    int64_t y = fixnum_value(b);

    switch (op) {
    case MISER_OP_LOGAND:
        *result = a & b;
        return 1;
    case MISER_OP_LOGIOR:
        *result = a | b;
        return 1;
    case MISER_OP_LOGXOR:
        *result = a ^ b;
        return 1;
    case MISER_OP_ASH:
        if (y <= 0) {
            *result = make_fixnum(x >> (y < -63 ? 63 : -y));
            return 1;
        }
        if (x == 0) {
            *result = a;
            return 1;
        }
        if (y < 62 && to_signed(a << y) >> y == to_signed(a)) {
            *result = a << y;
            return 1;
        }
        return 0;
    case MISER_OP_QUOTIENT:
        if (y == 0 || (y == -1 && x == MISER_MOST_NEGATIVE_FIXNUM)) {
            return 0;
        }
        *result = make_fixnum(x / y);
        return 1;
    default:
        if (y == 0) {
            return 0;
        }
        *result = make_fixnum(y == -1 ? 0 : x % y);
        return 1;
    }
}

/* The bytes of a u8-vector, of the UTF-8 encoding of a string, or of a
 * template's bytecode, and their number in *bytes, or 0 if v is none of
 * these. */
static const unsigned char *byte_data(value v, size_t *bytes)
{
    if (is_type(v, MISER_WIDETAG_U8_VECTOR)) {
        *bytes = header_length(obj(v)[0]);
        return (const unsigned char *)(obj(v) + 1);
    }
    if (is_type(v, MISER_WIDETAG_STRING)) {
        return string_bytes(v, bytes);
    }
    if (is_type(v, MISER_WIDETAG_TEMPLATE)) {
        *bytes = (size_t)fixnum_value(obj(v)[MISER_TEMPLATE_BYTECODE_LENGTH]);
        return template_code(obj(v));
    }
    return 0;
}

/* Make a list of the current values in *slot, which the collector
 * scans. Return 0, or -1 if the heap is exhausted. */
static int values_to_list(struct thread *th, value *slot)
{
    unsigned i;

    *slot = vm.nil;
    for (i = th->mv_count; i > 0; i--) {
        value c = make_cons(th, i == 1 ? th->acc : th->mv_buf[i - 2], *slot);

        if (!c) {
            return -1;
        }
        *slot = c;
    }
    return 0;
}

/* Make the elements of a proper list the current values, and return
 * the first, or NIL. */
static value list_to_values(struct thread *th, value list)
{
    value first = vm.nil;
    unsigned n = 0;

    for (; is_cons(list); list = cdr(list), n++) {
        if (n == 0) {
            first = car(list);
        } else {
            th->mv_buf[n - 1] = car(list);
        }
    }
    th->mv_count = n;
    return first;
}

/* The template that safepoint traps return through. Its frame holds acc
 * and a list of the values the trap interrupted; the handler returns to
 * the instruction after its ENTRY-EXACT, which makes them current again
 * and returns them to the interrupted code. */
#define SAFEPOINT_RETURN_PC 2

static value make_safepoint_template(struct thread *th)
{
    static const unsigned char code[] = {
        MISER_OP_ENTRY_EXACT, 2, MISER_OP_LDA, 1, MISER_OP_VALUES_LIST, MISER_OP_LDA, 0,
        MISER_OP_RETURN_MV,
    };
    value *p = alloc_raw(th, MISER_TEMPLATE_FIXED_WORDS + 1,
                         make_header(MISER_WIDETAG_TEMPLATE, 0, 0));

    if (!p) {
        return 0;
    }
    p[MISER_TEMPLATE_NAME] = vm.nil;
    p[MISER_TEMPLATE_FRAME_SIZE] = make_fixnum(2);
    p[MISER_TEMPLATE_BYTECODE_LENGTH] = make_fixnum(sizeof code);
    p[MISER_TEMPLATE_DEBUG_INFO] = vm.nil;
    p[MISER_TEMPLATE_FLAGS] = make_fixnum(0);
    p[MISER_TEMPLATE_FIXED_WORDS] = 0;
    memcpy(p + MISER_TEMPLATE_FIXED_WORDS, code, sizeof code);
    return tag_pointer(p, MISER_FUNCTION_LOWTAG);
}

int make_safepoint(struct thread *th)
{
    value made;
    int have;

    world_lock();
    have = vm.safepoint != 0;
    world_unlock();
    if (have) {
        return 0;
    }
    made = make_safepoint_template(th);
    if (!made) {
        return -1;
    }
    /* Two threads may have made one; the first stays. */
    world_lock();
    if (!vm.safepoint) {
        vm.safepoint = made;
    }
    world_unlock();
    return 0;
}

/* Push a control stack entry. Return STACK_OK, STACK_OVERFLOW if it
 * went into the reserve zone, or STACK_EXHAUSTED if it was not pushed. */
static int push_entry(struct thread *th, int kind, value *fp, value fn, size_t landing,
                      value datum)
{
    value *e = th->csp;
    int status = STACK_OK;

    if ((size_t)(th->ctl.fast - e) < ENTRY_WORDS) {
        status = stack_reach(&th->ctl, e, ENTRY_WORDS);
        if (status == STACK_EXHAUSTED) {
            return status;
        }
    }
    e[ENTRY_KIND] = make_fixnum(kind);
    e[ENTRY_FP] = make_fixnum(fp - th->regs.base);
    e[ENTRY_FN] = fn;
    e[ENTRY_PC] = make_fixnum((int64_t)landing);
    e[ENTRY_BINDINGS] = make_fixnum((th->bsp - th->binds.base) / 2);
    e[ENTRY_DEPTH] = make_fixnum((int64_t)th->cleanup_depth);
    e[ENTRY_DATUM] = datum;
    th->csp = e + ENTRY_WORDS;
    return status;
}

/* Operands: pc points just past the opcode. */
#define U16(i) ((unsigned)pc[i] | (unsigned)pc[(i) + 1] << 8)
#define S8(i) ((int)pc[i] - ((pc[i] & 0x80) << 1))
#define S32(i) ((int64_t)((U16(i) | (uint32_t)U16((i) + 2) << 16) ^ 0x80000000u) - \
                INT64_C(0x80000000))

/* Dispatch a frequent successor directly, but only after success. A trap
 * must still return to the next opcode, not past it. */
#define FOLLOW(name, label)                                               \
    do {                                                                  \
        if (*pc == MISER_OP_##name) {                                     \
            pc++;                                                         \
            goto label;                                                   \
        }                                                                 \
    } while (0)

/* Store the interpreter's registers before anything that can collect. */
#define SAVE() (th->acc = acc, atomic_store_explicit(&th->fn, fn, memory_order_relaxed), \
                th->fp = fp, th->pc = pc)

/* A safepoint: backward jumps and function entries. */
#define POLL()                                                            \
    do {                                                                  \
        if (atomic_load_explicit(&th->pending, memory_order_relaxed)) {   \
            goto poll;                                                    \
        }                                                                 \
    } while (0)

#ifdef MISER_JIT
/* Count short loops across invocations, even when they call other loops.
 * Without warmup, only reuse a compiled body: a miss must not displace
 * another site. A zero count with no code means compilation was declined. */
static inline int hot_site(struct thread *th, const unsigned char *pc, int warmup)
{
    struct jit_site *site = jit_site(th, pc, warmup);

    if (!warmup && (site->pc != pc || !site->compiled)) {
        return 0;
    }
    if (site->pc != pc) {
        *site = (struct jit_site){pc, NULL, JIT_THRESHOLD};
    }
    if (site->countdown > 1) {
        site->countdown--;
        return 0;
    }
    return site->countdown || site->compiled;
}

/* Only at the completion of operations which can split a native region,
 * not in the dispatch loop. A nonlocal exit need not return here. */
#define RESUME_NATIVE()                                                   \
    do {                                                                  \
        if (pc == th->jit_resume.pc && fp == th->jit_resume.fp) {         \
            goto resume_native;                                           \
        }                                                                 \
    } while (0)
#else
#define RESUME_NATIVE() ((void)0)
#endif

#define TRAP1(number, a0)                                                 \
    do {                                                                  \
        th->trap_args[0] = (a0);                                          \
        trapno = (number);                                                \
        goto trap;                                                        \
    } while (0)

#define TRAP2(number, a0, a1)                                             \
    do {                                                                  \
        th->trap_args[1] = (a1);                                          \
        TRAP1(number, a0);                                                \
    } while (0)

#define TYPE_ERROR(datum, class) TRAP2(MISER_TRAP_TYPE_ERROR, datum, make_fixnum(class))

/* Index is not below limit, the number of elements of object. */
#define INDEX_ERROR(object, index, limit)                                 \
    do {                                                                  \
        th->trap_args[2] = make_fixnum((int64_t)(limit));                 \
        TRAP2(MISER_TRAP_INDEX_OUT_OF_BOUNDS, object, index);             \
    } while (0)

#define CHECK_INDEX(object, index, widetag, class)                        \
    do {                                                                  \
        if (!is_type(object, widetag)) {                                  \
            TYPE_ERROR(object, class);                                    \
        }                                                                 \
        if (!is_fixnum(index)) {                                          \
            TYPE_ERROR(index, MISER_CLASS_FIXNUM);                        \
        }                                                                 \
        if ((index) >= header_info(obj(object)[0]) << MISER_FIXNUM_TAG_BITS) { \
            INDEX_ERROR(object, index, header_info(obj(object)[0]));      \
        }                                                                 \
    } while (0)

/* Return to the frame and cleanup depth recorded in control stack
 * entry e. */
#define RESUME(e)                                                         \
    do {                                                                  \
        fn = (e)[ENTRY_FN];                                               \
        tp = template_of(fn);                                             \
        k = template_constants(tp);                                       \
        code = template_code(tp);                                         \
        pc = code + fixnum_value((e)[ENTRY_PC]);                          \
        fp = base + fixnum_value((e)[ENTRY_FP]);                          \
        unbind_to(th, th->binds.base + 2 * fixnum_value((e)[ENTRY_BINDINGS])); \
        th->cleanup_depth = (size_t)fixnum_value((e)[ENTRY_DEPTH]);       \
        raise_sp(th, fp + template_frame_size(tp), nil);                  \
    } while (0)

/* Use local doubles for comparisons. Taking the addresses of run's x and
 * y can make the C compiler spill the operands of ADD, SUB and MUL. */
#define COMPARE(OP, number)                                               \
    a = fp[pc[0]];                                                        \
    b = acc;                                                              \
    pc += 1;                                                              \
    if (((a | b) & 3) == 0) {                                             \
        acc = (a ^ SIGN_BIT) OP (b ^ SIGN_BIT) ? t : nil;                 \
    } else if (is_flonum(a) && is_flonum(b)) {                            \
        acc = flonum_value(a) OP flonum_value(b) ? t : nil;               \
    } else if (is_single_float(a) && is_single_float(b)) {                \
        acc = single_float_value(a) OP single_float_value(b) ? t : nil;   \
    } else {                                                              \
        double lhs, rhs;                                                  \
                                                                          \
        if (!comparison_double(a, &lhs) || !comparison_double(b, &rhs)) { \
            TRAP2(number, a, b);                                          \
        }                                                                 \
        acc = lhs OP rhs ? t : nil;                                       \
    }                                                                     \
    goto test_result

/* Nonfinite results go through the ordinary arithmetic handler with the
 * original operands, so float_prim still applies the thread's trap mask. */
#define SINGLE_ARITHMETIC(OP)                                             \
    if (is_single_float(a) && is_single_float(b)) {                       \
        float result = single_float_value(a) OP single_float_value(b);    \
                                                                          \
        if (isfinite(result)) {                                           \
            acc = make_single_float(result);                              \
            op = MISER_CLASS_SINGLE_FLOAT;                                \
            goto numeric_result;                                          \
        }                                                                 \
    }

/* Whether OBJECT-REF and its kin may use word i of v: v must have a
 * header, and with MISER_GC_VERIFY, i must number one of its words
 * after the header. */
static int object_word(value v, int64_t i)
{
    return is_headered(v) &&
           (!vm.heap.verify || (i >= 1 && (uint64_t)i < object_words(obj(v))));
}

/* The limit of the INDEX-OUT-OF-BOUNDS trap when object_word fails. */
static size_t object_limit(value v)
{
    return is_headered(v) ? object_words(obj(v)) : 0;
}

/* The narrow form of a wide call instruction, which the call code
 * tests. */
static unsigned narrow_call(unsigned op)
{
    return op == MISER_OP_CALL_W          ? MISER_OP_CALL
           : op == MISER_OP_TAIL_CALL_W   ? MISER_OP_TAIL_CALL
           : op == MISER_OP_APPLY_W       ? MISER_OP_APPLY
           : op == MISER_OP_TAIL_APPLY_W  ? MISER_OP_TAIL_APPLY
           : op == MISER_OP_MV_CALL_W     ? MISER_OP_MV_CALL
                                          : MISER_OP_TAIL_MV_CALL;
}

/* The slots of x if it is a structure instance with slots up to
 * LAYOUT-LENGTH-SLOT, as a layout has; else 0. */
static value *layout_slots(value x)
{
    return is_type(x, MISER_WIDETAG_STRUCTURE_INSTANCE) &&
                   header_info(obj(x)[0]) > MISER_LAYOUT_LENGTH_SLOT
               ? obj(x) + MISER_STRUCTURE_INSTANCE_FIXED_WORDS
               : 0;
}

/* Whether v is an instance of the structure named name: whether its
 * layout, or a layout that its layout inherits, has that name. If so,
 * set *slots to the number of slots its layout allows. Each object read
 * on the way is checked first. */
static int structure_of(value v, value name, size_t *slots)
{
    value *l, *e, inherits;
    size_t i, n;
    int64_t length;

    if (!is_type(v, MISER_WIDETAG_STRUCTURE_INSTANCE) ||
        !(l = layout_slots(obj(v)[MISER_STRUCTURE_INSTANCE_LAYOUT]))) {
        return 0;
    }
    if (l[MISER_LAYOUT_NAME_SLOT] != name) {
        inherits = l[MISER_LAYOUT_INHERITS_SLOT];
        if (!is_type(inherits, MISER_WIDETAG_SIMPLE_VECTOR)) {
            return 0;
        }
        n = header_length(obj(inherits)[0]);
        for (i = 0; i < n; i++) {
            e = layout_slots(obj(inherits)[1 + i]);
            if (e && e[MISER_LAYOUT_NAME_SLOT] == name) {
                break;
            }
        }
        if (i == n) {
            return 0;
        }
    }
    n = header_length(obj(v)[0]);
    length = is_fixnum(l[MISER_LAYOUT_LENGTH_SLOT]) ? fixnum_value(l[MISER_LAYOUT_LENGTH_SLOT]) : 0;
    *slots = length <= 0 ? 0 : (uint64_t)length < n ? (size_t)length : n;
    return 1;
}

static inline int store_structure_slot(value object, value name, size_t index, value x)
{
    size_t slots;

    if (!structure_of(object, name, &slots) || index >= slots) {
        return 0;
    }
    store(&obj(object)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + index], x);
    return 1;
}

#ifdef MISER_JIT
/* A miss must precede any store. Leave traps, assigning a TLS index and
 * growing a stack or allocation region to the interpreter at this PC. */
int jit_step(struct thread *th, const unsigned char *pc, value acc)
{
    value fn = atomic_load_explicit(&th->fn, memory_order_relaxed);
    const value *k = template_constants(template_of(fn));
    value v = acc, name, object;
    size_t slots;

    switch (*pc) {
    case MISER_OP_BIND:
    case MISER_OP_BIND_X: {
        unsigned slot;

        name = *pc == MISER_OP_BIND ? k[pc[1]] : th->fp[pc[1]];
        if (!is_type(name, MISER_WIDETAG_SYMBOL) || !(slot = tls_index(name)) ||
            th->binds.fast - th->bsp < 2) {
            return 0;
        }
        bind_special(th, name, slot, acc);
        break;
    }
    case MISER_OP_UNBIND:
        if (th->bsp - th->binds.base < 2 * pc[1]) {
            return 0;
        }
        unbind_to(th, th->bsp - 2 * pc[1]);
        break;
    case MISER_OP_STA_SPECIAL:
        store(special_cell(th, k[pc[1]]), acc);
        break;
    case MISER_OP_LDA_SPECIAL:
        v = word_load(special_cell(th, k[pc[1]]));
        if (v == MISER_UNBOUND_MARKER) {
            return 0;
        }
        break;
    case MISER_OP_LDA_FUNCTION:
        v = global_function(k[pc[1]], &name);
        if (is_function(v) && template_of(v) == undefined_template()) {
            return 0;
        }
        break;
    case MISER_OP_CELL_REF:
        if (!is_type(acc, MISER_WIDETAG_VALUE_CELL)) {
            return 0;
        }
        v = word_load(&obj(acc)[MISER_VALUE_CELL_VALUE]);
        break;
    case MISER_OP_ALLOCATE:
    case MISER_OP_ALLOCATE_VECTOR: {
        uint64_t info;
        size_t words;

        /* Only alloc_raw's bump path is safe with native returns. */
        if (!is_fixnum(acc) || word_less(acc, 0)) {
            return 0;
        }
        info = (uint64_t)fixnum_value(acc);
        words = layout_words(pc[1], info);
        if (!words || words >= MISER_LARGE_OBJECT_BYTES / WORD_BYTES ||
            words > (th->small.limit - th->small.ptr) / WORD_BYTES) {
            return 0;
        }
        v = alloc_object(th, pc[1], info);
        break;
    }
    case MISER_OP_OBJECT_REF:
    case MISER_OP_OBJECT_SET:
    case MISER_OP_OBJECT_REF_X: {
        int64_t index = *pc == MISER_OP_OBJECT_REF_X ? fixnum_value(acc) : pc[2];

        object = th->fp[pc[1]];
        if ((*pc == MISER_OP_OBJECT_REF_X && !is_fixnum(acc)) || !object_word(object, index)) {
            return 0;
        }
        if (*pc == MISER_OP_OBJECT_SET) {
            store(&obj(object)[index], acc);
        } else {
            v = word_load(&obj(object)[index]);
        }
        break;
    }
    case MISER_OP_HEADER_INFO:
        if (!is_headered(acc)) {
            return 0;
        }
        v = make_fixnum((int64_t)header_info(word_load(obj(acc))));
        break;
    case MISER_OP_STRUCT_TYPEP:
        v = structure_of(acc, k[pc[1]], &slots) ? vm.t : vm.nil;
        break;
    case MISER_OP_STRUCT_REF:
        if (!structure_of(acc, k[pc[1]], &slots) || pc[2] >= slots) {
            return 0;
        }
        v = word_load(&obj(acc)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + pc[2]]);
        break;
    case MISER_OP_STRUCT_SET:
        if (!store_structure_slot(th->fp[pc[1]], k[pc[2]], pc[3], acc)) {
            return 0;
        }
        break;
    case MISER_OP_CONS:
        if (th->conses.limit - th->conses.ptr < 2 * WORD_BYTES) {
            return 0;
        }
        v = make_cons(th, th->fp[pc[1]], acc);
        break;
    case MISER_OP_SET_CAR:
    case MISER_OP_SET_CDR:
        object = th->fp[pc[1]];
        if (!is_cons(object)) {
            return 0;
        }
        store(&obj(object)[*pc == MISER_OP_SET_CDR], acc);
        break;
    case MISER_OP_ASH:
    case MISER_OP_QUOTIENT:
    case MISER_OP_REMAINDER:
        object = th->fp[pc[1]];
        return is_fixnum(object) && is_fixnum(acc) &&
               fixnum_arithmetic(*pc, object, acc, &th->acc);
    case MISER_OP_BYTE_REF:
    case MISER_OP_BYTE_LENGTH: {
        size_t length;
        const unsigned char *bytes = byte_data(*pc == MISER_OP_BYTE_REF ? th->fp[pc[1]] : acc,
                                               &length);

        if (!bytes) {
            return 0;
        }
        if (*pc == MISER_OP_BYTE_LENGTH) {
            v = make_fixnum((int64_t)length);
        } else {
            if (!is_fixnum(acc) || acc >= make_fixnum((int64_t)length)) {
                return 0;
            }
            v = make_fixnum(bytes[acc >> MISER_FIXNUM_TAG_BITS]);
        }
        break;
    }
    case MISER_OP_BYTE_SET:
        object = th->fp[pc[1]];
        if (!is_type(object, MISER_WIDETAG_U8_VECTOR) ||
            !store_element(object, th->fp[pc[2]], acc, 0)) {
            return 0;
        }
        break;
    case MISER_OP_SCHAR:
        object = th->fp[pc[1]];
        if (!is_type(object, MISER_WIDETAG_STRING) || !is_fixnum(acc) ||
            acc >= header_info(obj(object)[0]) << MISER_FIXNUM_TAG_BITS) {
            return 0;
        }
        v = make_character(string_char(th, object, (size_t)fixnum_value(acc)));
        break;
    case MISER_OP_VECTOR_LENGTH:
        if (!is_data_vector(acc)) {
            return 0;
        }
        v = make_fixnum((int64_t)header_info(obj(acc)[0]));
        break;
    default:
        return 0;
    }
    th->acc = v;
    return 1;
}
#endif

/* Set *length to the number of elements of list, which APPLY of function
 * spreads after fixed other arguments, and return -1; or, if list is
 * improper, circular, or makes CALL-ARGUMENTS-LIMIT arguments or more,
 * return the trap, with its arguments in th->trap_args. */
static int spread_length(struct thread *th, value function, value list, size_t fixed,
                         size_t *length)
{
    size_t limit = MISER_CALL_ARGUMENTS_LIMIT - 1 - fixed;
    size_t n = 0;
    value f;

    for (f = list; is_cons(f) && n <= limit; f = cdr(f)) {
        n++;
    }
    if (f != vm.nil && !is_cons(f)) {
        th->trap_args[0] = list;
        th->trap_args[1] = make_fixnum(MISER_CLASS_LIST);
        return MISER_TRAP_TYPE_ERROR;
    }
    if (n > limit) {
        th->trap_args[0] = function;
        th->trap_args[1] = list;
        return MISER_TRAP_TOO_MANY_ARGUMENTS;
    }
    *length = n;
    return -1;
}

/* A rest register number in the descriptor permits sharing when the
 * fixed arguments already supply every required and optional parameter. */
static int can_forward_rest(value *tp, size_t fixed)
{
    const unsigned char *code = template_code(tp);
    value rest;

    if (code[0] != MISER_OP_ENTRY) {
        return 0;
    }
    rest = obj(template_constants(tp)[code[1]])[3];
    return is_fixnum(rest) && (uint64_t)fixnum_value(rest) <= fixed;
}

/* Pass fn rather than reloading it next to th->acc. Otherwise GCC can
 * keep the pair in a vector and repack it on every trip to dispatch. */
static int run(struct thread *th, value fn)
{
    value *const base = th->regs.base;
    value *const ctl_base = th->ctl.base;
    value *const undefined = undefined_template();
    const value nil = vm.nil;
    const value t = vm.t;
    const value allow_other_keys = vm.roots[MISER_ROOT_ALLOW_OTHER_KEYS];
    value acc = th->acc;
    value *fp = th->fp;
    value *tp = template_of(fn);
    const value *k = template_constants(tp);
    const unsigned char *code = template_code(tp);
    const unsigned char *pc = code;
    unsigned nargs = th->nargs;
    unsigned rest_tail = 0;
    /* What an instruction passes to the shared paths after the switch. */
    value f = nil, callee = nil, name = nil, a = nil, b = nil;
    value *ctp = tp;
    value *entry = 0;
    size_t first = 0, count = 0, target = 0;
    int trapno = 0, tail = 0, status = STACK_OK;
    unsigned op = 0, slot = 0;
    int64_t displacement;
    double x = 0, y = 0, d = 0;
#ifdef MISER_JIT
    int recursive = 0;
#endif

    for (;;) {
#ifdef MISER_PROFILE_DISPATCH
        count_dispatch(*pc);
#endif
        switch (*pc++) {
        case MISER_OP_NOP:
            continue;
        case MISER_OP_LDA:
        load_acc:
            acc = fp[pc[0]];
            pc += 1;
            goto test_result;
        case MISER_OP_STA:
            fp[pc[0]] = acc;
            pc += 1;
            continue;
        case MISER_OP_STA_0:
        case MISER_OP_STA_1:
        case MISER_OP_STA_2:
        case MISER_OP_STA_3:
        case MISER_OP_STA_4:
        case MISER_OP_STA_5:
        case MISER_OP_STA_6:
        case MISER_OP_STA_7:
        case MISER_OP_STA_8:
        case MISER_OP_STA_9:
        case MISER_OP_STA_10:
        case MISER_OP_STA_11:
        case MISER_OP_STA_12:
        case MISER_OP_STA_13:
        case MISER_OP_STA_14:
        case MISER_OP_STA_15:
        short_store:
            fp[pc[-1] - MISER_OP_STA_0] = acc;
            FOLLOW(CALL_GLOBAL, call_global);
            continue;
        case MISER_OP_MOVE4:
        move4:
            fp[*pc >> 4] = fp[*pc & 15];
            pc++;
            FOLLOW(MOVE4, move4);
            FOLLOW(CALL_GLOBAL, call_global);
            continue;
        case MISER_OP_MOVE:
            fp[pc[1]] = fp[pc[0]];
            pc += 2;
            continue;
        case MISER_OP_LDA_CONST:
            acc = k[pc[0]];
            pc += 1;
            continue;
        case MISER_OP_LDA_FIXNUM:
        load_fixnum:
            acc = make_fixnum(S8(0));
            pc += 1;
            FOLLOW(LESS, less);
            continue;
        case MISER_OP_LDA_NIL:
            acc = nil;
            FOLLOW(RETURN, return_one);
            continue;
        case MISER_OP_LDA_T:
            acc = t;
            continue;
        case MISER_OP_LDA_CLOSED:
            acc = obj(fn)[MISER_CLOSURE_FIXED_WORDS + pc[0]];
            pc += 1;
            continue;
        case MISER_OP_LDA_SPECIAL_W:
            f = k[U16(0)];
            pc += 2;
            goto lda_special;
        case MISER_OP_LDA_SPECIAL:
            f = k[pc[0]];
            pc += 1;
        lda_special:
            acc = word_load(special_cell(th, f));
            if (acc == MISER_UNBOUND_MARKER) {
                TRAP1(MISER_TRAP_UNBOUND_VARIABLE, f);
            }
            continue;
        case MISER_OP_STA_SPECIAL:
            store(special_cell(th, k[pc[0]]), acc);
            pc += 1;
            continue;
        case MISER_OP_STA_SPECIAL_W:
            store(special_cell(th, k[U16(0)]), acc);
            pc += 2;
            continue;
        case MISER_OP_LDA_GLOBAL_W:
            f = k[U16(0)];
            pc += 2;
            goto lda_global;
        case MISER_OP_LDA_GLOBAL:
            f = k[pc[0]];
            pc += 1;
        lda_global:
            acc = word_load(&obj(f)[MISER_SYMBOL_VALUE]);
            if (acc == MISER_UNBOUND_MARKER) {
                TRAP1(MISER_TRAP_UNBOUND_VARIABLE, f);
            }
            continue;
        case MISER_OP_STA_GLOBAL:
            store(&obj(k[pc[0]])[MISER_SYMBOL_VALUE], acc);
            pc += 1;
            continue;
        case MISER_OP_STA_GLOBAL_W:
            store(&obj(k[U16(0)])[MISER_SYMBOL_VALUE], acc);
            pc += 2;
            continue;
        case MISER_OP_LDA_FUNCTION_W:
            f = k[U16(0)];
            pc += 2;
            goto lda_function;
        case MISER_OP_LDA_FUNCTION:
            f = k[pc[0]];
            pc += 1;
        lda_function:
            acc = global_function(f, &name);
            if (is_function(acc) && template_of(acc) == undefined) {
                TRAP1(MISER_TRAP_UNDEFINED_FUNCTION, name);
            }
            continue;
        case MISER_OP_MAKE_CELL: {
            value *p;

            SAVE();
            p = alloc_raw(th, 2, make_header(MISER_WIDETAG_VALUE_CELL, 0, 0));
            if (!p) {
                count = 2 * WORD_BYTES;
                goto exhausted;
            }
            p[MISER_VALUE_CELL_VALUE] = acc;
            acc = tag_pointer(p, MISER_OBJECT_LOWTAG);
            RESUME_NATIVE();
            continue;
        }
        case MISER_OP_CELL_REF:
            if (!is_type(acc, MISER_WIDETAG_VALUE_CELL)) {
                TYPE_ERROR(acc, MISER_CLASS_VALUE_CELL);
            }
            acc = word_load(&obj(acc)[MISER_VALUE_CELL_VALUE]);
            continue;
        case MISER_OP_CELL_SET:
            f = fp[pc[0]];
            pc += 1;
            if (!is_type(f, MISER_WIDETAG_VALUE_CELL)) {
                TYPE_ERROR(f, MISER_CLASS_VALUE_CELL);
            }
            store(&obj(f)[MISER_VALUE_CELL_VALUE], acc);
            continue;
        case MISER_OP_LDA_W:
            acc = fp[U16(0)];
            pc += 2;
            continue;
        case MISER_OP_STA_W:
            fp[U16(0)] = acc;
            pc += 2;
            continue;
        case MISER_OP_MOVE_W:
            fp[U16(2)] = fp[U16(0)];
            pc += 4;
            continue;
        case MISER_OP_LDA_CONST_W:
            acc = k[U16(0)];
            pc += 2;
            continue;
        case MISER_OP_LDA_CLOSED_W:
            acc = obj(fn)[MISER_CLOSURE_FIXED_WORDS + U16(0)];
            pc += 2;
            continue;

        case MISER_OP_STORE_JUMP:
        store_jump:
            fp[*pc++] = acc;
            /* fall through */
        case MISER_OP_JUMP:
        jump8:
            displacement = S8(0);
            pc++;
            goto branch;
        case MISER_OP_STORE_JUMP_W:
            fp[*pc++] = acc;
            /* fall through */
        case MISER_OP_JUMP_W:
        jump32:
            displacement = S32(0);
            pc += 4;
        branch:
            pc += displacement;
            if (displacement < 0) {
                POLL();
#ifdef MISER_JIT
                if (jit_enabled(th) && hot_site(th, pc, 1)) {
                    count = (size_t)-displacement;
                    goto hot;
                }
#endif
                FOLLOW(LD_LESS, ld_less);
                FOLLOW(LDA, load_acc);
                FOLLOW(LDA_FIXNUM, load_fixnum);
            }
            continue;
        case MISER_OP_JUMP_IF_NIL:
        case MISER_OP_JUMP_IF_NOT_NIL:
        conditional_jump:
            if ((acc == nil) == (pc[-1] == MISER_OP_JUMP_IF_NIL)) {
                goto jump8;
            }
            pc++;
            continue;
        case MISER_OP_JUMP_IF_NIL_W:
        case MISER_OP_JUMP_IF_NOT_NIL_W:
            if ((acc == nil) == (pc[-1] == MISER_OP_JUMP_IF_NIL_W)) {
                goto jump32;
            }
            pc += 4;
            continue;
        case MISER_OP_JUMP_IF_EQ:
        case MISER_OP_JUMP_IF_NOT_EQ:
        case MISER_OP_JUMP_IF_UNBOUND:
        case MISER_OP_JUMP_IF_EQ_W:
        case MISER_OP_JUMP_IF_NOT_EQ_W:
        case MISER_OP_JUMP_IF_UNBOUND_W: {
            unsigned opcode = pc[-1];
            value r = fp[*pc++];
            int wide = opcode >= MISER_OP_JUMP_IF_EQ_W;
            int eq = opcode == MISER_OP_JUMP_IF_EQ || opcode == MISER_OP_JUMP_IF_EQ_W;
            int ne = opcode == MISER_OP_JUMP_IF_NOT_EQ || opcode == MISER_OP_JUMP_IF_NOT_EQ_W;
            int taken = eq ? r == acc : ne ? r != acc : r == MISER_UNBOUND_MARKER;

            if (!taken) {
                pc += wide ? 4 : 1;
                continue;
            }
            if (wide) {
                goto jump32;
            }
            goto jump8;
        }

        case MISER_OP_CALL:
        case MISER_OP_TAIL_CALL:
        case MISER_OP_APPLY:
        case MISER_OP_TAIL_APPLY:
        case MISER_OP_MV_CALL:
        case MISER_OP_TAIL_MV_CALL:
            op = pc[-1];
            f = fp[pc[0]];
            first = pc[1];
            count = pc[2];
            pc += 3;
            tail = op == MISER_OP_TAIL_CALL || op == MISER_OP_TAIL_APPLY ||
                   op == MISER_OP_TAIL_MV_CALL;
            goto call;
        case MISER_OP_CALL_GLOBAL:
        case MISER_OP_TAIL_CALL_GLOBAL:
        call_global:
            op = pc[-1];
            f = k[pc[0]];
            first = pc[1];
            count = pc[2];
            pc += 3;
            tail = op == MISER_OP_TAIL_CALL_GLOBAL;
            /* Resolve the current binding, not the one at compile time.
             * A plain template needs neither indirection nor spreading. */
            if (is_type(f, MISER_WIDETAG_SYMBOL)) {
                callee = word_load(&obj(f)[MISER_SYMBOL_FUNCTION]);
                if (is_function(callee) && widetag_of(callee) == MISER_WIDETAG_TEMPLATE &&
                    obj(callee) != undefined) {
                    ctp = obj(callee);
                    goto frame;
                }
            }
            goto call;
        case MISER_OP_CALL_W:
        case MISER_OP_TAIL_CALL_W:
        case MISER_OP_APPLY_W:
        case MISER_OP_TAIL_APPLY_W:
        case MISER_OP_MV_CALL_W:
        case MISER_OP_TAIL_MV_CALL_W:
            op = narrow_call(pc[-1]);
            f = fp[U16(0)];
            first = U16(2);
            count = pc[4];
            pc += 5;
            tail = op == MISER_OP_TAIL_CALL || op == MISER_OP_TAIL_APPLY ||
                   op == MISER_OP_TAIL_MV_CALL;
            goto call;
        case MISER_OP_CALL_GLOBAL_W:
        case MISER_OP_TAIL_CALL_GLOBAL_W:
            op = pc[-1];
            f = k[U16(0)];
            first = U16(2);
            count = pc[4];
            pc += 5;
            tail = op == MISER_OP_TAIL_CALL_GLOBAL_W;
            goto call;

        case MISER_OP_LD_RETURN:
            acc = fp[*pc++];
            /* fall through */
        case MISER_OP_RETURN:
        return_one:
            th->mv_count = 1;
            /* fall through */
        case MISER_OP_RETURN_MV:
            f = fp[MISER_FRAME_CALLER_FUNCTION];
            if (f == nil) {
                th->sp = fp - MISER_FRAME_HEADER_WORDS;
                SAVE();
                return VM_RETURNED;
            }
            if (f != fn) {
                fn = f;
                tp = template_of(fn);
                k = template_constants(tp);
                code = template_code(tp);
            }
            pc = code + fixnum_value(fp[MISER_FRAME_RETURN_PC]);
            fp = base + fixnum_value(fp[MISER_FRAME_CALLER_FP]);
            if (th->nread_deadlines != 0) {
                int64_t new_fp = (int64_t)(fp - base);
                unsigned kept = 0, i;

                for (i = 0; i < th->nread_deadlines; i++) {
                    if (th->read_deadlines[i].fp_offset <= new_fp) {
                        th->read_deadlines[kept++] = th->read_deadlines[i];
                    }
                }
                th->nread_deadlines = kept;
            }
            raise_sp(th, fp + template_frame_size(tp), nil);
            RESUME_NATIVE();
            FOLLOW(JUMP_IF_NIL, conditional_jump);
            FOLLOW(STLD4, stld4);
            continue;

        case MISER_OP_ENTRY_EXACT:
        entry_exact: {
            unsigned want = pc[0];
            size_t size = template_frame_size(tp);
            size_t i;

            pc += 1;
            trapno = -1;
            if ((size_t)(th->regs.fast - fp) < size) {
                status = stack_reach(&th->regs, fp, size);
                if (status == STACK_EXHAUSTED) {
                    goto stack_problem;
                }
                if (status == STACK_OVERFLOW) {
                    trapno = MISER_TRAP_CONTROL_STACK_EXHAUSTED;
                }
            }
            for (i = nargs < want ? nargs : want; i < size; i++) {
                fp[i] = nil;
            }
            th->sp = fp + size;
            if (trapno >= 0) {
                goto trap;
            }
            if (nargs != want) {
                TRAP2(MISER_TRAP_WRONG_ARGUMENT_COUNT, fn, make_fixnum(nargs));
            }
            POLL();
#ifdef MISER_JIT
            /* Only self calls warm up here. Other calls can reuse a long
             * body compiled by a native caller. Keeping a site live across
             * frame setup can make Clang spill pc on every dispatch. */
            if (jit_enabled(th) &&
                (recursive || tp[MISER_TEMPLATE_BYTECODE_LENGTH] >= make_fixnum(JIT_REUSE_BYTES)) &&
                hot_site(th, code, recursive)) {
                count = 0;
                goto hot;
            }
#endif
            FOLLOW(MOVE4, move4);
            FOLLOW(LDA, load_acc);
            FOLLOW(LDA_FIXNUM, load_fixnum);
            continue;
        }
        case MISER_OP_DEBUG_ENTRY:
        case MISER_OP_ENTRY:
            f = k[pc[0]];
            pc += 1;
            goto parse_arguments;
        case MISER_OP_MAKE_CLOSURE:
        case MISER_OP_MAKE_CLOSURE_W: {
            int wide = pc[-1] == MISER_OP_MAKE_CLOSURE_W;
            value proto = k[wide ? U16(0) : pc[0]];
            value *p;
            size_t i;

            first = wide ? U16(2) : pc[1];
            count = wide ? U16(4) : pc[2];
            pc += wide ? 6 : 3;
            SAVE();
            p = alloc_raw(th, MISER_CLOSURE_FIXED_WORDS + count,
                          make_header(MISER_WIDETAG_CLOSURE, 0, count));
            if (!p) {
                count = (MISER_CLOSURE_FIXED_WORDS + count) * WORD_BYTES;
                goto exhausted;
            }
            p[MISER_CLOSURE_TEMPLATE] = proto;
            for (i = 0; i < count; i++) {
                p[MISER_CLOSURE_FIXED_WORDS + i] = fp[first + i];
            }
            acc = tag_pointer(p, MISER_FUNCTION_LOWTAG);
            RESUME_NATIVE();
            continue;
        }

        case MISER_OP_VALUES:
        case MISER_OP_VALUES_W: {
            int wide = pc[-1] == MISER_OP_VALUES_W;
            size_t i;

            first = wide ? U16(0) : pc[0];
            count = pc[wide ? 2 : 1];
            pc += wide ? 3 : 2;
            acc = count ? fp[first] : nil;
            for (i = 1; i < count; i++) {
                th->mv_buf[i - 1] = fp[first + i];
            }
            th->mv_count = (unsigned)count;
            continue;
        }
        case MISER_OP_MV_BIND:
        case MISER_OP_MV_BIND_W: {
            int wide = pc[-1] == MISER_OP_MV_BIND_W;
            size_t i;

            first = wide ? U16(0) : pc[0];
            count = pc[wide ? 2 : 1];
            pc += wide ? 3 : 2;
            for (i = 0; i < count; i++) {
                fp[first + i] = i >= th->mv_count ? nil : i ? th->mv_buf[i - 1] : acc;
            }
            continue;
        }
        case MISER_OP_MV_LIST:
            SAVE();
            handle_push(th, nil);
            if (values_to_list(th, &th->handles[th->nhandles - 1]) != 0) {
                handle_pop(th, 1);
                count = 2 * WORD_BYTES;
                goto exhausted;
            }
            acc = th->handles[th->nhandles - 1];
            handle_pop(th, 1);
            continue;
        case MISER_OP_VALUES_LIST:
            count = 0;
            for (f = acc; is_cons(f) && count < MISER_MULTIPLE_VALUES_LIMIT - 1; f = cdr(f)) {
                count++;
            }
            if (is_cons(f)) {
                TRAP1(MISER_TRAP_TOO_MANY_VALUES, acc);
            }
            if (f != nil) {
                TYPE_ERROR(acc, MISER_CLASS_LIST);
            }
            acc = list_to_values(th, acc);
            continue;

        case MISER_OP_BIND_X:
            f = fp[pc[0]];
            pc += 1;
            if (!is_type(f, MISER_WIDETAG_SYMBOL)) {
                TYPE_ERROR(f, MISER_CLASS_SYMBOL);
            }
            goto bind;
        case MISER_OP_BIND_W:
            f = k[U16(0)];
            pc += 2;
            goto bind;
        case MISER_OP_BIND:
            f = k[pc[0]];
            pc += 1;
        bind:
            slot = tls_index(f);
            if (!slot) {
                int assigned;

                SAVE();
                assigned = tls_assign(th, f);
                if (assigned < 0) {
                    TRAP1(MISER_TRAP_BIND_GLOBAL_VARIABLE, f);
                }
                if (assigned == 0) {
                    TRAP1(MISER_TRAP_SPECIAL_VARIABLES_EXHAUSTED, f);
                }
                slot = (unsigned)assigned;
            }
            status = STACK_OK;
            if ((size_t)(th->binds.fast - th->bsp) < 2) {
                status = stack_reach(&th->binds, th->bsp, 2);
                if (status == STACK_EXHAUSTED) {
                    goto stack_problem;
                }
            }
            bind_special(th, f, slot, acc);
            if (status != STACK_OK) {
                goto stack_problem;
            }
            RESUME_NATIVE();
            continue;
        case MISER_OP_UNBIND:
            unbind_to(th, th->bsp - 2 * (size_t)pc[0]);
            pc += 1;
            continue;
        case MISER_OP_CATCH:
        case MISER_OP_PROTECT:
        case MISER_OP_PROTECT_W: {
            int wide = pc[-1] == MISER_OP_PROTECT_W;
            int protect = pc[-1] != MISER_OP_CATCH;
            size_t r = wide ? U16(0) : pc[0];
            int64_t offset = wide ? S32(2) : S32(1);
            value datum = protect ? make_fixnum((int64_t)r) : fp[r];
            size_t landing;

            pc += wide ? 6 : 5;
            landing = (size_t)(pc + offset - code);
            status = push_entry(th, protect ? KIND_PROTECT : KIND_CATCH, fp, fn, landing, datum);
            if (status != STACK_OK) {
                goto stack_problem;
            }
            continue;
        }
        case MISER_OP_UNCATCH:
            th->csp -= ENTRY_WORDS;
            continue;
        case MISER_OP_UNPROTECT:
            th->csp -= ENTRY_WORDS;
            th->cleanup_depth = (size_t)fixnum_value(th->csp[ENTRY_DEPTH]) + 1;
            continue;
        case MISER_OP_THROW:
            f = fp[pc[0]];
            pc += 1;
            for (entry = th->csp; entry > ctl_base + th->exit_floor * ENTRY_WORDS;) {
                entry -= ENTRY_WORDS;
                if (entry[ENTRY_KIND] == make_fixnum(KIND_CATCH) && entry[ENTRY_DATUM] == f) {
                    target = (size_t)(entry - ctl_base) / ENTRY_WORDS;
                    goto unwind;
                }
            }
            TRAP1(MISER_TRAP_INVALID_EXIT, f);
        case MISER_OP_CLEANUP_END:
            f = fp[pc[0]];
            pc += 1;
            if (th->cleanup_depth > 0 && --th->cleanup_depth == 0 &&
                (atomic_load(&th->pending) & (PENDING_INTERRUPT | PENDING_FINALIZERS))) {
                /* Take what waited for the cleanups to end, and then run
                 * this instruction again, at depth 0. */
                pc -= 2;
                goto poll;
            }
            if (is_type(f, MISER_WIDETAG_SIMPLE_VECTOR) && header_info(obj(f)[0]) == 3) {
                target = (size_t)fixnum_value(obj(f)[2]);
                if (target >= (size_t)(th->csp - ctl_base) / ENTRY_WORDS ||
                    target < th->exit_floor) {
                    TRAP1(MISER_TRAP_INVALID_EXIT, f);
                }
                acc = list_to_values(th, obj(f)[3]);
                goto unwind;
            }
            continue;
        case MISER_OP_EXIT_POINT: {
            size_t r = pc[0];
            size_t landing = (size_t)(pc + 5 + S32(1) - code);
            value *p;

            pc += 5;
            SAVE();
            p = alloc_raw(th, MISER_EXIT_POINT_FIXED_WORDS,
                          make_header(MISER_WIDETAG_EXIT_POINT, 0, 0));
            if (!p) {
                count = MISER_EXIT_POINT_FIXED_WORDS * WORD_BYTES;
                goto exhausted;
            }
            p[MISER_EXIT_POINT_ENTRY] = make_fixnum((th->csp - ctl_base) / ENTRY_WORDS);
            p[MISER_EXIT_POINT_STATE] = t;
            fp[r] = tag_pointer(p, MISER_OBJECT_LOWTAG);
            status = push_entry(th, KIND_EXIT_POINT, fp, fn, landing, fp[r]);
            if (status != STACK_OK) {
                goto stack_problem;
            }
            continue;
        }
        case MISER_OP_EXIT_POINT_END:
            f = fp[pc[0]];
            pc += 1;
            if (is_type(f, MISER_WIDETAG_EXIT_POINT) && obj(f)[MISER_EXIT_POINT_STATE] != nil) {
                store(&obj(f)[MISER_EXIT_POINT_STATE], nil);
                th->csp = ctl_base + fixnum_value(obj(f)[MISER_EXIT_POINT_ENTRY]) * ENTRY_WORDS;
            }
            continue;
        case MISER_OP_EXIT_TO:
            f = fp[pc[0]];
            pc += 1;
            if (!is_type(f, MISER_WIDETAG_EXIT_POINT) || obj(f)[MISER_EXIT_POINT_STATE] == nil) {
                TRAP1(MISER_TRAP_INVALID_EXIT, f);
            }
            target = (size_t)fixnum_value(obj(f)[MISER_EXIT_POINT_ENTRY]);
            entry = ctl_base + target * ENTRY_WORDS;
            if (target >= (size_t)(th->csp - ctl_base) / ENTRY_WORDS || target < th->exit_floor ||
                entry[ENTRY_KIND] != make_fixnum(KIND_EXIT_POINT) || entry[ENTRY_DATUM] != f) {
                TRAP1(MISER_TRAP_INVALID_EXIT, f);
            }
            goto unwind;

        case MISER_OP_LD_CAR:
            acc = fp[*pc++];
            /* fall through */
        case MISER_OP_CAR:
            if (is_cons(acc)) {
                acc = word_load(&obj(acc)[0]);
            } else if (acc != nil) {
                TYPE_ERROR(acc, MISER_CLASS_LIST);
            }
            FOLLOW(STLD4, stld4);
            continue;
        case MISER_OP_LD_CDR:
            acc = fp[*pc++];
            /* fall through */
        case MISER_OP_CDR:
            if (is_cons(acc)) {
                acc = word_load(&obj(acc)[1]);
            } else if (acc != nil) {
                TYPE_ERROR(acc, MISER_CLASS_LIST);
            }
            FOLLOW(STORE_JUMP, store_jump);
            FOLLOW(STLD4, stld4);
            continue;
        case MISER_OP_CONS:
            f = fp[pc[0]];
            pc += 1;
            SAVE();
            b = make_cons(th, f, acc);
            if (!b) {
                count = 2 * WORD_BYTES;
                goto exhausted;
            }
            acc = b;
            RESUME_NATIVE();
            continue;
        case MISER_OP_SET_CAR:
        case MISER_OP_SET_CDR:
            f = fp[pc[0]];
            pc += 1;
            if (!is_cons(f)) {
                TYPE_ERROR(f, MISER_CLASS_CONS);
            }
            store(&obj(f)[pc[-2] == MISER_OP_SET_CDR], acc);
            continue;
        case MISER_OP_EQ:
            acc = fp[pc[0]] == acc ? t : nil;
            pc += 1;
            continue;
        case MISER_OP_EQL:
            acc = eql(fp[pc[0]], acc) ? t : nil;
            pc += 1;
            goto test_result;
        case MISER_OP_NOT:
            acc = acc == nil ? t : nil;
            continue;

        case MISER_OP_LD_ADD:
            acc = fp[*pc++];
            /* fall through */
        case MISER_OP_ADD:
            a = fp[pc[0]];
            b = acc;
            pc += 1;
            if (((a | b) & 3) == 0) {
                value sum = a + b;

                if (!(((a ^ sum) & (b ^ sum)) >> 63)) {
                    acc = sum;
                    goto fixnum_result;
                }
            } else if (is_flonum(a) && is_flonum(b)) {
                x = flonum_value(a);
                y = flonum_value(b);
                d = x + y;
                op = MISER_OP_ADD;
                goto float_result;
            }
            SINGLE_ARITHMETIC(+)
            TRAP2(MISER_TRAP_GENERIC_ADD, a, b);
        case MISER_OP_SUB:
            a = fp[pc[0]];
            b = acc;
            pc += 1;
            if (((a | b) & 3) == 0) {
                value difference = a - b;

                if (!(((a ^ b) & (a ^ difference)) >> 63)) {
                    acc = difference;
                    goto fixnum_result;
                }
            } else if (is_flonum(a) && is_flonum(b)) {
                x = flonum_value(a);
                y = flonum_value(b);
                d = x - y;
                op = MISER_OP_SUB;
                goto float_result;
            }
            SINGLE_ARITHMETIC(-)
            TRAP2(MISER_TRAP_GENERIC_SUB, a, b);
        case MISER_OP_NEGATE:
        case MISER_OP_SUB_FROM_ZERO: {
            int unary = pc[-1] == MISER_OP_NEGATE;

            if (is_fixnum(acc) && acc != make_fixnum(MISER_MOST_NEGATIVE_FIXNUM)) {
                acc = 0 - acc;
                goto fixnum_result;
            }
            if (is_flonum(acc)) {
                /* Both signs of a flonum are immediate, including the two zeros. */
                x = flonum_value(acc);
                acc = flonum_encode(unary ? -x : 0.0 - x);
                op = MISER_CLASS_DOUBLE_FLOAT;
                goto numeric_result;
            }
            if (is_single_float(acc)) {
                float s = single_float_value(acc);

                if (isfinite(s)) {
                    acc = make_single_float(unary ? -s : 0.0f - s);
                    op = MISER_CLASS_SINGLE_FLOAT;
                    goto numeric_result;
                }
            }
            if (unary) {
                TRAP1(MISER_TRAP_GENERIC_NEGATE, acc);
            }
            TRAP2(MISER_TRAP_GENERIC_SUB, make_fixnum(0), acc);
        }
        case MISER_OP_MUL:
            a = fp[pc[0]];
            b = acc;
            pc += 1;
            if (((a | b) & 3) == 0) {
                if (fixnum_multiply(a, b, &acc)) {
                    goto fixnum_result;
                }
            } else if (is_flonum(a) && is_flonum(b)) {
                x = flonum_value(a);
                y = flonum_value(b);
                d = x * y;
                op = MISER_OP_MUL;
                goto float_result;
            }
            SINGLE_ARITHMETIC(*)
            TRAP2(MISER_TRAP_GENERIC_MUL, a, b);
        case MISER_OP_LD_ADDI:
            acc = fp[*pc++];
            /* fall through */
        case MISER_OP_ADD_FIXNUM:
        add_fixnum:
            a = acc;
            b = make_fixnum(S8(0));
            pc += 1;
            if (is_fixnum(a)) {
                value sum = a + b;

                if (!(((a ^ sum) & (b ^ sum)) >> 63)) {
                    acc = sum;
                    goto fixnum_result;
                }
            }
            TRAP2(MISER_TRAP_GENERIC_ADD, a, b);
        fixnum_result:
            op = MISER_CLASS_FIXNUM;
        numeric_result:
            if (*pc == MISER_OP_CHECK_CLASS && pc[1] == op) {
                pc += 2;
            }
            FOLLOW(STORE_JUMP, store_jump);
            FOLLOW(STLD4, stld4);
            if ((unsigned)(*pc - MISER_OP_STA_0) < 16) {
                pc++;
                goto short_store;
            }
            continue;
        case MISER_OP_LD_LESS:
        ld_less:
            acc = fp[*pc++];
            /* fall through */
        case MISER_OP_LESS:
        less:
            COMPARE(<, MISER_TRAP_GENERIC_LESS);
        case MISER_OP_GREATER:
            COMPARE(>, MISER_TRAP_GENERIC_GREATER);
        case MISER_OP_LD_LESS_EQ:
            acc = fp[*pc++];
            /* fall through */
        case MISER_OP_LESS_EQ:
            COMPARE(<=, MISER_TRAP_GENERIC_LESS_EQ);
        case MISER_OP_GREATER_EQ:
            COMPARE(>=, MISER_TRAP_GENERIC_GREATER_EQ);
        case MISER_OP_NUM_EQ:
            COMPARE(==, MISER_TRAP_GENERIC_NUM_EQ);

        case MISER_OP_SVREF:
            f = fp[pc[0]];
            pc += 1;
            CHECK_INDEX(f, acc, MISER_WIDETAG_SIMPLE_VECTOR, MISER_CLASS_SIMPLE_VECTOR);
            acc = word_load(&obj(f)[1 + (acc >> MISER_FIXNUM_TAG_BITS)]);
            continue;
        case MISER_OP_SET_SVREF:
            f = fp[pc[0]];
            a = fp[pc[1]];
            pc += 2;
            CHECK_INDEX(f, a, MISER_WIDETAG_SIMPLE_VECTOR, MISER_CLASS_SIMPLE_VECTOR);
            store(&obj(f)[1 + (a >> MISER_FIXNUM_TAG_BITS)], acc);
            continue;
        case MISER_OP_SCHAR:
            f = fp[pc[0]];
            pc += 1;
            CHECK_INDEX(f, acc, MISER_WIDETAG_STRING, MISER_CLASS_SIMPLE_STRING);
            acc = make_character(string_char(th, f, (size_t)(acc >> MISER_FIXNUM_TAG_BITS)));
            continue;
        case MISER_OP_VECTOR_LENGTH: {
            unsigned w = is_headered(acc) ? widetag_of(acc) : 0;

            /* The specialized vectors' widetags run from BIT-VECTOR to
             * DOUBLE-FLOAT-VECTOR. */
            if (w != MISER_WIDETAG_SIMPLE_VECTOR && w != MISER_WIDETAG_STRING &&
                (w < MISER_WIDETAG_BIT_VECTOR || w > MISER_WIDETAG_DOUBLE_FLOAT_VECTOR)) {
                TYPE_ERROR(acc, MISER_CLASS_SIMPLE_VECTOR);
            }
            acc = make_fixnum((int64_t)header_info(obj(acc)[0]));
            continue;
        }
        case MISER_OP_LD_TYPE:
            acc = fp[*pc++];
            /* fall through */
        case MISER_OP_TYPEP_CLASS:
            acc = typep_class(acc, pc[0]) ? t : nil;
            pc += 1;
        test_result:
            FOLLOW(JUMP_IF_NIL, conditional_jump);
            FOLLOW(JUMP_IF_NOT_NIL, conditional_jump);
            continue;
        case MISER_OP_CHECK_CLASS:
            op = pc[0];
            pc += 1;
            if (!typep_class(acc, op)) {
                TYPE_ERROR(acc, op);
            }
            continue;
        case MISER_OP_TYPE_CODE:
            acc = make_fixnum(type_code(acc));
            continue;
        case MISER_OP_OBJECT_REF:
        case MISER_OP_OBJECT_SET:
            a = fp[pc[0]];
            slot = pc[1];
            pc += 2;
            if (!object_word(a, slot)) {
                INDEX_ERROR(a, make_fixnum(slot), object_limit(a));
            }
            if (pc[-3] == MISER_OP_OBJECT_REF) {
                acc = word_load(&obj(a)[slot]);
            } else {
                store(&obj(a)[slot], acc);
            }
            continue;
        case MISER_OP_OBJECT_REF_X:
            a = fp[pc[0]];
            pc += 1;
            if (!is_fixnum(acc) || !object_word(a, fixnum_value(acc))) {
                INDEX_ERROR(a, acc, object_limit(a));
            }
            acc = word_load(&obj(a)[fixnum_value(acc)]);
            continue;
        case MISER_OP_OBJECT_SET_X:
            a = fp[pc[0]];
            b = fp[pc[1]];
            pc += 2;
            if (!is_fixnum(b) || !object_word(a, fixnum_value(b))) {
                INDEX_ERROR(a, b, object_limit(a));
            }
            store(&obj(a)[fixnum_value(b)], acc);
            continue;
        case MISER_OP_HEADER_INFO:
            if (!is_headered(acc)) {
                TYPE_ERROR(acc, MISER_CLASS_HEADERED);
            }
            acc = make_fixnum((int64_t)header_info(word_load(obj(acc))));
            continue;
        case MISER_OP_ALLOCATE:
        case MISER_OP_ALLOCATE_VECTOR:
            op = pc[0];
            pc += 1;
            if (!is_fixnum(acc) || word_less(acc, 0)) {
                TYPE_ERROR(acc, MISER_CLASS_FIXNUM);
            }
            SAVE();
            b = alloc_object(th, op, (uint64_t)fixnum_value(acc));
            if (!b) {
                /* The bytes it would take, even if no header can say so. */
                uint64_t bytes = layout_bytes(op, (uint64_t)fixnum_value(acc));

                TRAP1(MISER_TRAP_HEAP_EXHAUSTED, make_fixnum((int64_t)bytes));
            }
            acc = b;
            RESUME_NATIVE();
            continue;
        case MISER_OP_CALL_PRIM:
        case MISER_OP_CALL_PRIM_W: {
            int wide = pc[-1] == MISER_OP_CALL_PRIM_W;
            unsigned prim = U16(0);

            first = wide ? U16(2) : pc[2];
            count = pc[wide ? 4 : 3];
            pc += wide ? 5 : 4;
            if (prim >= MISER_PRIM_COUNT || count != prim_arg_counts[prim]) {
                TRAP2(MISER_TRAP_WRONG_ARGUMENT_COUNT, make_fixnum(prim),
                      make_fixnum((int64_t)count));
            }
            SAVE();
            status = prim_call(th, prim, fp + first, &b);
            if (status == PRIM_EXIT) {
                return th->exit_code;
            }
            if (status != PRIM_OK) {
                trapno = status;
                goto trap;
            }
            acc = b;
            RESUME_NATIVE();
            continue;
        }
        case MISER_OP_CHAR_CODE:
            if (!is_character(acc)) {
                TYPE_ERROR(acc, MISER_CLASS_CHARACTER);
            }
            acc = make_fixnum(character_code(acc));
            continue;
        case MISER_OP_CODE_CHAR:
            if (!is_fixnum(acc) || acc >= make_fixnum(MISER_CHAR_CODE_LIMIT)) {
                TYPE_ERROR(acc, MISER_CLASS_FIXNUM);
            }
            acc = make_character((uint32_t)(acc >> MISER_FIXNUM_TAG_BITS));
            continue;
        case MISER_OP_LOGAND:
        case MISER_OP_LOGIOR:
        case MISER_OP_LOGXOR:
        case MISER_OP_ASH:
        case MISER_OP_QUOTIENT:
        case MISER_OP_REMAINDER:
            op = pc[-1];
            a = fp[pc[0]];
            b = acc;
            pc += 1;
            if (((a | b) & 3) == 0 && fixnum_arithmetic(op, a, b, &acc)) {
                continue;
            }
            th->trap_args[0] = make_fixnum(op);
            th->trap_args[1] = a;
            th->trap_args[2] = b;
            trapno = (op == MISER_OP_QUOTIENT || op == MISER_OP_REMAINDER) && b == make_fixnum(0)
                         ? MISER_TRAP_DIVISION_BY_ZERO : MISER_TRAP_GENERIC_ARITHMETIC;
            goto trap;
        case MISER_OP_BYTE_REF: {
            size_t length = 0;
            const unsigned char *bytes;

            f = fp[pc[0]];
            pc += 1;
            bytes = byte_data(f, &length);
            if (!bytes) {
                TYPE_ERROR(f, MISER_CLASS_U8_VECTOR);
            }
            if (!is_fixnum(acc)) {
                TYPE_ERROR(acc, MISER_CLASS_FIXNUM);
            }
            if (acc >= make_fixnum((int64_t)length)) {
                INDEX_ERROR(f, acc, length);
            }
            acc = make_fixnum(bytes[acc >> MISER_FIXNUM_TAG_BITS]);
            continue;
        }
        case MISER_OP_BYTE_SET:
            f = fp[pc[0]];
            a = fp[pc[1]];
            pc += 2;
            CHECK_INDEX(f, a, MISER_WIDETAG_U8_VECTOR, MISER_CLASS_U8_VECTOR);
            if (!is_fixnum(acc) || acc >= make_fixnum(256)) {
                TYPE_ERROR(acc, MISER_CLASS_FIXNUM);
            }
            ((unsigned char *)(obj(f) + 1))[a >> MISER_FIXNUM_TAG_BITS] =
                (unsigned char)(acc >> MISER_FIXNUM_TAG_BITS);
            continue;
        case MISER_OP_BYTE_LENGTH: {
            size_t length = 0;

            if (!byte_data(acc, &length)) {
                TYPE_ERROR(acc, MISER_CLASS_U8_VECTOR);
            }
            acc = make_fixnum((int64_t)length);
            continue;
        }
        case MISER_OP_LD_AREF1:
            acc = fp[*pc++];
            /* fall through */
        case MISER_OP_AREF1:
            f = fp[pc[0]];
            pc += 1;
            op = indexed_widetag(f, acc);
            if (op == MISER_WIDETAG_SIMPLE_VECTOR) {
                acc = word_load(&obj(f)[1 + (acc >> MISER_FIXNUM_TAG_BITS)]);
                continue;
            }
            if (op && immediate_element(op, (const unsigned char *)(obj(f) + 1),
                                        (size_t)(acc >> MISER_FIXNUM_TAG_BITS), &b)) {
                acc = b;
                continue;
            }
            SAVE();
            status = vector_ref(th, f, acc, &b);
            if (status != PRIM_OK) {
                trapno = status;
                goto trap;
            }
            acc = b;
            continue;
        case MISER_OP_SET_AREF1:
            f = fp[pc[0]];
            a = fp[pc[1]];
            pc += 2;
            if (store_element(f, a, acc, 0)) {
                continue;
            }
            SAVE();
            status = vector_set(th, f, a, acc);
            if (status != PRIM_OK) {
                trapno = status;
                goto trap;
            }
            continue;
        case MISER_OP_STRUCT_REF_W:
            b = k[U16(0)];
            count = pc[2];
            pc += 3;
            goto struct_ref;
        case MISER_OP_STRUCT_REF:
            b = k[pc[0]];
            count = pc[1];
            pc += 2;
        struct_ref:
            if (!structure_of(acc, b, &first) || count >= first) {
                TRAP2(MISER_TRAP_STRUCTURE_TYPE_ERROR, acc, b);
            }
            acc = word_load(&obj(acc)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + count]);
            continue;
        case MISER_OP_STRUCT_SET_W:
            a = fp[U16(0)];
            b = k[U16(2)];
            count = pc[4];
            pc += 5;
            goto struct_set;
        case MISER_OP_STRUCT_SET:
            a = fp[pc[0]];
            b = k[pc[1]];
            count = pc[2];
            pc += 3;
        struct_set:
            if (!store_structure_slot(a, b, count, acc)) {
                TRAP2(MISER_TRAP_STRUCTURE_TYPE_ERROR, a, b);
            }
            continue;
        case MISER_OP_STRUCT_TYPEP:
            acc = structure_of(acc, k[pc[0]], &first) ? t : nil;
            pc += 1;
            continue;
        case MISER_OP_STRUCT_TYPEP_W:
            acc = structure_of(acc, k[U16(0)], &first) ? t : nil;
            pc += 2;
            continue;
        case MISER_OP_STLD4:
        stld4:
            fp[*pc & 15] = acc;
            acc = fp[*pc >> 4];
            pc++;
            FOLLOW(ADD_FIXNUM, add_fixnum);
            continue;
        case MISER_OP_STLD:
            fp[pc[0]] = acc;
            acc = fp[pc[1]];
            pc += 2;
            FOLLOW(ADD_FIXNUM, add_fixnum);
            continue;
        default:
            vm_fatal("invalid instruction");
        }

    parse_arguments: {
        /* ENTRY with descriptor f. Gather keyword values above the frame
         * so the arguments stay in place, below sp, until the parameters
         * are stored. */
        value *desc = obj(f);
        size_t req = (size_t)fixnum_value(desc[1]);
        size_t opt = (size_t)fixnum_value(desc[2]);
        size_t rest = desc[3] != nil;
        size_t nkeys = desc[4] != nil ? (header_length(desc[0]) - 5 - opt) / 2 : 0;
        const value *defaults = desc + 6;
        size_t size = template_frame_size(tp);
        size_t top = nargs > size ? nargs : size;
        size_t extra = nargs > req + opt ? nargs - req - opt : 0;
        size_t prefix = nargs - rest_tail;
        value *scratch = fp + top;
        size_t i, j;

        rest_tail = 0;
        trapno = -1;
        if ((size_t)(th->regs.fast - fp) < top + 1 + nkeys) {
            status = stack_reach(&th->regs, fp, top + 1 + nkeys);
            if (status == STACK_EXHAUSTED) {
                goto stack_problem;
            }
            if (status == STACK_OVERFLOW) {
                trapno = MISER_TRAP_CONTROL_STACK_EXHAUSTED;
            }
        }
        for (i = nargs; i < top + 1 + nkeys; i++) {
            fp[i] = nil;
        }
        th->sp = scratch + 1 + nkeys;
        if (nargs < req || (!rest && desc[4] == nil && extra)) {
            if (trapno < 0) {
                th->trap_args[0] = fn;
                th->trap_args[1] = make_fixnum(nargs);
                trapno = MISER_TRAP_WRONG_ARGUMENT_COUNT;
            }
        } else if (desc[4] != nil && extra % 2) {
            if (trapno < 0) {
                th->trap_args[0] = fn;
                trapno = MISER_TRAP_ODD_KEYWORD_ARGUMENTS;
            }
        } else if (desc[4] != nil) {
            value *args = fp + req + opt;
            int allow = desc[5] != nil;
            int allow_argument = -1;
            int unknown = 0;

            for (j = 0; j < nkeys; j++) {
                scratch[1 + j] = defaults[opt + 2 * j + 1];
            }
            /* Right to left, so that the leftmost occurrence wins. */
            for (i = extra; i > 0; i -= 2) {
                value key = args[i - 2];
                int known = key == allow_other_keys;

                if (known) {
                    allow_argument = args[i - 1] != nil;
                }
                for (j = 0; j < nkeys && defaults[opt + 2 * j] != key; j++) {
                }
                if (j < nkeys) {
                    scratch[1 + j] = args[i - 1];
                    known = 1;
                }
                if (!known) {
                    unknown = 1;
                    a = key;
                }
            }
            if (unknown && !allow && allow_argument != 1 && trapno < 0) {
                th->trap_args[0] = fn;
                th->trap_args[1] = a;
                trapno = MISER_TRAP_UNKNOWN_KEYWORD_ARGUMENT;
            }
        }
        if (rest && extra) {
            /* APPLY left its validated tail in the last argument register.
             * Keep it rooted in scratch while consing the fixed arguments. */
            if (prefix < nargs) {
                scratch[0] = fp[prefix];
            }
            SAVE();
            for (i = prefix; i > req + opt; i--) {
                b = make_cons(th, fp[i - 1], scratch[0]);
                if (!b) {
                    th->trap_args[0] = make_fixnum(2 * WORD_BYTES);
                    trapno = MISER_TRAP_HEAP_EXHAUSTED;
                    break;
                }
                scratch[0] = b;
            }
        }
        /* DEBUG-ENTRY never forwards APPLY's tail. Keep a separate copy
         * even for &rest, whose spine the function is free to change. */
        if (code[0] == MISER_OP_DEBUG_ENTRY && trapno < 0) {
            acc = nil;
            for (i = nargs; i > 0; i--) {
                SAVE();
                b = make_cons(th, fp[i - 1], acc);
                if (!b) {
                    th->trap_args[0] = make_fixnum(2 * WORD_BYTES);
                    trapno = MISER_TRAP_HEAP_EXHAUSTED;
                    break;
                }
                acc = b;
            }
        }
        for (i = nargs > req ? nargs : req; i < req + opt; i++) {
            fp[i] = defaults[i - req];
        }
        if (rest) {
            fp[req + opt] = scratch[0];
        }
        for (j = 0; j < nkeys; j++) {
            fp[req + opt + rest + j] = scratch[1 + j];
        }
        for (i = req + opt + rest + nkeys; i < nargs && i < size; i++) {
            fp[i] = nil;
        }
        if (code[0] == MISER_OP_DEBUG_ENTRY && trapno < 0) {
            fp[req + opt + rest + nkeys] = acc;
        }
        th->sp = fp + size;
        if (trapno >= 0) {
            goto trap;
        }
        POLL();
#ifdef MISER_JIT
        /* Arguments from the interpreter, including APPLY's shared
         * tail, are already in place. Only compile the body. */
        if (code[0] == MISER_OP_ENTRY && jit_enabled(th) && hot_site(th, code, 1)) {
            count = 0;
            goto hot;
        }
#endif
        continue;
    }

    call:
        /* f is the function, and count arguments start at register first. */
        name = nil;
        callee = callable(f, &name);
        if (!callee) {
            TRAP1(MISER_TRAP_NOT_A_FUNCTION, f);
        }
        ctp = template_of(callee);
        if (ctp == undefined) {
            TRAP1(MISER_TRAP_UNDEFINED_FUNCTION, name);
        }
        if (op == MISER_OP_APPLY || op == MISER_OP_TAIL_APPLY) {
            /* Check the list is proper and fits before writing anything. */
            size_t fixed = count ? count - 1 : 0;
            value *at = fp + first + fixed;
            value list = count ? *at : nil;
            size_t length;

            trapno = spread_length(th, callee, list, fixed, &length);
            if (trapno >= 0) {
                goto trap;
            }
            if (length && can_forward_rest(ctp, fixed)) {
                rest_tail = 1;
            } else {
                if (stack_reach(&th->regs, at, length) != STACK_OK) {
                    TRAP1(MISER_TRAP_CONTROL_STACK_EXHAUSTED, nil);
                }
                for (f = list; is_cons(f); f = cdr(f)) {
                    *at++ = car(f);
                }
                count = (size_t)(at - (fp + first));
            }
        } else if (op == MISER_OP_MV_CALL || op == MISER_OP_TAIL_MV_CALL) {
            value *at = fp + first + count;
            size_t i;

            if (stack_reach(&th->regs, at, th->mv_count) != STACK_OK) {
                TRAP1(MISER_TRAP_CONTROL_STACK_EXHAUSTED, nil);
            }
            for (i = 0; i < th->mv_count; i++) {
                at[i] = i ? th->mv_buf[i - 1] : acc;
            }
            count += th->mv_count;
        }
    frame:
        if (tail) {
            if (th->nread_deadlines != 0) {
                int64_t cur_fp = (int64_t)(fp - base);
                unsigned kept = 0, i;

                for (i = 0; i < th->nread_deadlines; i++) {
                    if (th->read_deadlines[i].fp_offset < cur_fp) {
                        th->read_deadlines[kept++] = th->read_deadlines[i];
                    }
                }
                th->nread_deadlines = kept;
            }
            memmove(fp, fp + first, count * sizeof *fp);
            th->sp = fp + count;
        } else {
            value caller_fp = make_fixnum(fp - base);

            fp += first;
            fp[MISER_FRAME_CALLER_FUNCTION] = fn;
            fp[MISER_FRAME_RETURN_PC] = make_fixnum(pc - code);
            fp[MISER_FRAME_CALLER_FP] = caller_fp;
            if (fp + count > th->sp) {
                th->sp = fp + count;
            }
        }
        nargs = (unsigned)count;
    enter:
#ifdef MISER_JIT
        /* A tail call keeps the caller's header, so compare before
         * changing fn rather than looking at the saved function. */
        recursive = fn == callee;
#endif
        if (fn != callee) {
            fn = callee;
            tp = ctp;
            k = template_constants(tp);
            code = template_code(tp);
        }
        pc = code;
        if (*pc == MISER_OP_ENTRY_EXACT) {
            pc++;
            goto entry_exact;
        }
        continue;

    unwind:
#ifdef MISER_JIT
        /* A later activation can reuse the abandoned frame and PC. */
        th->jit_resume.pc = NULL;
#endif
        /* Exit to control stack entry number target with the current
         * values, running the cleanups of unwind-protects on the way.
         * The target's own entry stays; the landing code removes it. */
        entry = ctl_base + target * ENTRY_WORDS;
        {
            int64_t target_fp = fixnum_value(entry[ENTRY_FP]);
            unsigned kept = 0, i;

            for (i = 0; i < th->nread_deadlines; i++) {
                if (th->read_deadlines[i].fp_offset <= target_fp) {
                    th->read_deadlines[kept++] = th->read_deadlines[i];
                }
            }
            th->nread_deadlines = kept;
        }
        while ((size_t)(th->csp - entry) > ENTRY_WORDS) {
            th->csp -= ENTRY_WORDS;
            if (th->csp[ENTRY_KIND] == make_fixnum(KIND_PROTECT)) {
                goto cleanup;
            }
            if (th->csp[ENTRY_KIND] == make_fixnum(KIND_EXIT_POINT)) {
                store(&obj(th->csp[ENTRY_DATUM])[MISER_EXIT_POINT_STATE], nil);
            }
        }
        RESUME(entry);
        stack_rearm(&th->regs, th->sp);
        stack_rearm(&th->binds, th->bsp);
        stack_rearm(&th->ctl, th->csp);
        continue;

    cleanup:
        /* Run the cleanup of the unwind-protect entry just popped, with
         * the pending exit #(target-kind target values) in its register,
         * at one more than the entry's cleanup depth. */
        RESUME(th->csp);
        th->cleanup_depth++;
        SAVE();
        handle_push(th, nil);
        b = values_to_list(th, &th->handles[th->nhandles - 1]) == 0
                ? alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 3) : 0;
        if (!b) {
            vm_fatal("heap exhausted during a nonlocal exit");
        }
        obj(b)[1] = ctl_base[target * ENTRY_WORDS + ENTRY_KIND];
        obj(b)[2] = make_fixnum((int64_t)target);
        obj(b)[3] = th->handles[th->nhandles - 1];
        handle_pop(th, 1);
        fp[fixnum_value(th->csp[ENTRY_DATUM])] = b;
        continue;

    stack_problem:
        trapno = MISER_TRAP_CONTROL_STACK_EXHAUSTED;
        if (status == STACK_EXHAUSTED) {
            goto unhandled;
        }
        goto trap;

    exhausted:
        /* count is the number of bytes that could not be allocated. */
        TRAP1(MISER_TRAP_HEAP_EXHAUSTED, make_fixnum((int64_t)count));

    float_result: {
        /* d = x op y, where a and b are the operands' values. */
        value v = flonum_encode(d);

        if (v) {
            acc = v;
            op = MISER_CLASS_DOUBLE_FLOAT;
            goto numeric_result;
        }
        trapno = float_trap(d, x, y, 0, th->float_traps);
        if (trapno >= 0) {
            th->trap_args[0] = make_fixnum(op);
            th->trap_args[1] = a;
            th->trap_args[2] = b;
            goto trap;
        }
        SAVE();
        v = make_double(th, d);
        if (!v) {
            count = 2 * WORD_BYTES;
            goto exhausted;
        }
        acc = v;
        continue;
    }

#ifdef MISER_JIT
    resume_native:
        SAVE();
        jit_resume(th);
        goto native_exit;
    hot:
        SAVE();
        jit_run(th, tp, count);
    native_exit:
        /* A side exit can be in a callee, or after a tail call. */
        fn = atomic_load_explicit(&th->fn, memory_order_relaxed);
        tp = template_of(fn);
        k = template_constants(tp);
        code = template_code(tp);
        fp = th->fp;
        pc = th->pc;
        acc = th->acc;
        continue;
#endif

    poll: {
        /* A safepoint. The handler of a pending interrupt or of pending
         * finalizers is called from a frame of the safepoint template,
         * which makes acc and the values current again when it returns,
         * so the interrupted code sees no change. If that frame or the
         * handler's goes into the reserve zone, the trap is
         * CONTROL-STACK-EXHAUSTED instead, and the pending work
         * waits for a later safepoint. While a cleanup runs, a safepoint
         * only stops for another thread, and the work waits for the
         * cleanup depth to be 0. */
        value *frame;
        value values;

        SAVE();
        if (atomic_load(&th->pending) & PENDING_STOP) {
            /* Another thread is stopping the world. */
            safepoint_stop(th);
        }
        if (th->cleanup_depth > 0 ||
            !(atomic_load(&th->pending) & (PENDING_INTERRUPT | PENDING_FINALIZERS))) {
            continue;
        }
        handle_push(th, nil);
        if (make_safepoint(th) != 0 || values_to_list(th, &th->handles[th->nhandles - 1]) != 0) {
            handle_pop(th, 1);
            th->trap_args[0] = make_fixnum(2 * WORD_BYTES);
            trapno = MISER_TRAP_HEAP_EXHAUSTED;
            goto unhandled;
        }
        values = th->handles[th->nhandles - 1];
        handle_pop(th, 1);
        trapno = MISER_TRAP_CONTROL_STACK_EXHAUSTED;
        /* Room for the safepoint's frame of two registers and the
         * handler's, of at most one argument. */
        status = stack_reach(&th->regs, th->sp, 2 * MISER_FRAME_HEADER_WORDS + 3);
        if (status == STACK_EXHAUSTED) {
            goto unhandled;
        }
        if (status == STACK_OK) {
            int was = atomic_fetch_and_explicit(&th->pending, ~(PENDING_INTERRUPT | PENDING_CTRL_C),
                                                memory_order_relaxed);

            if (was & PENDING_INTERRUPT) {
                trapno = MISER_TRAP_INTERRUPT;
                th->trap_args[0] = was & PENDING_CTRL_C ? t : nil;
            } else {
                atomic_fetch_and_explicit(&th->pending, ~PENDING_FINALIZERS, memory_order_relaxed);
                trapno = MISER_TRAP_FINALIZERS_PENDING;
            }
        }
        frame = th->sp;
        frame[0] = fn;
        frame[1] = make_fixnum(pc - code);
        frame[2] = make_fixnum(fp - base);
        fp = frame + MISER_FRAME_HEADER_WORDS;
        fp[0] = acc;
        fp[1] = values;
        th->sp = fp + 2;
        fn = vm.safepoint;
        tp = template_of(fn);
        k = template_constants(tp);
        code = template_code(tp);
        pc = code + SAFEPOINT_RETURN_PC;
        goto trap;
    }

    trap: {
        /* Call the handler of trapno above sp, returning after the
         * trapping instruction. If the handler's frame would enter the
         * reserve zone, raise CONTROL-STACK-EXHAUSTED instead. Its
         * handler takes no arguments. */
        value vector = vm.roots[MISER_ROOT_TRAP_VECTOR];
        value handler = nil;
        value *frame = th->sp;
        size_t i, n = trap_arg_counts[trapno];

        if (is_type(vector, MISER_WIDETAG_SIMPLE_VECTOR) &&
            (size_t)trapno < header_info(obj(vector)[0])) {
            handler = obj(vector)[1 + trapno];
        }
        if (handler == nil || !(callee = callable(handler, &name)) ||
            (ctp = template_of(callee)) == undefined) {
            goto unhandled;
        }
        status = stack_reach(&th->regs, frame, MISER_FRAME_HEADER_WORDS + n);
        if (status == STACK_EXHAUSTED) {
            goto unhandled;
        }
        if (status == STACK_OVERFLOW && trapno != MISER_TRAP_CONTROL_STACK_EXHAUSTED) {
            trapno = MISER_TRAP_CONTROL_STACK_EXHAUSTED;
            goto trap;
        }
        frame[0] = fn;
        frame[1] = make_fixnum(pc - code);
        frame[2] = make_fixnum(fp - base);
        fp = frame + MISER_FRAME_HEADER_WORDS;
        for (i = 0; i < n; i++) {
            fp[i] = th->trap_args[i];
        }
        th->sp = fp + n;
        nargs = (unsigned)n;
        goto enter;
    }

    unhandled:
        SAVE();
        report_trap(trapno, th->trap_args);
        return VM_TRAP_EXIT;
    }
}

/* The thread that last called vm_call on this system thread. */
static _Thread_local struct thread *current;

struct thread *vm_current_thread(void)
{
    return current;
}

int vm_callback(struct thread *th, value f, unsigned nargs,
                int (*argument)(struct thread *th, unsigned i, value *x, void *data), void *data,
                value *result)
{
    value *saved = th->sp, *fp = th->fp;
    const unsigned char *pc = th->pc;
    unsigned n = th->nargs, i;
    size_t floor = th->exit_floor;
    int status = VM_RETURNED, trap;

    /* The caller's function and acc, to which no frame refers, and the
     * arguments go above the caller's frame, where collections find them. */
    *result = vm.nil;
    if (stack_reach(&th->regs, saved, 2 + (size_t)nargs) != STACK_OK) {
        report_trap(MISER_TRAP_CONTROL_STACK_EXHAUSTED, th->trap_args);
        return VM_TRAP_EXIT;
    }
    saved[0] = th->fn;
    saved[1] = th->acc;
    for (i = 0; i < nargs; i++) {
        saved[2 + i] = vm.nil;
    }
    th->sp = saved + 2 + nargs;
    for (i = 0; i < nargs && status == VM_RETURNED; i++) {
        trap = argument(th, i, &saved[2 + i], data);
        if (trap != PRIM_OK) {
            report_trap(trap, th->trap_args);
            status = VM_TRAP_EXIT;
        }
    }
    if (status == VM_RETURNED) {
        th->exit_floor = (size_t)(th->csp - th->ctl.base) / ENTRY_WORDS;
        th->callbacks++;
        status = vm_call(th, f, nargs, saved + 2);
        th->callbacks--;
        *result = th->acc;
    }
    th->exit_floor = floor;
    atomic_store_explicit(&th->fn, saved[0], memory_order_relaxed);
    th->acc = saved[1];
    th->sp = saved;
    th->fp = fp;
    th->pc = pc;
    th->nargs = n;
    th->mv_count = 1;
    return status;
}

int vm_call(struct thread *th, value f, unsigned nargs, const value *args)
{
    value name = vm.nil;
    value callee = callable(f, &name);
    value *frame = th->sp;

    current = th;
    if (!callee || template_of(callee) == undefined_template()) {
        th->trap_args[0] = callee ? name : f;
        report_trap(callee ? MISER_TRAP_UNDEFINED_FUNCTION : MISER_TRAP_NOT_A_FUNCTION,
                    th->trap_args);
        return VM_TRAP_EXIT;
    }
    if (stack_reach(&th->regs, frame, MISER_FRAME_HEADER_WORDS + nargs) != STACK_OK) {
        report_trap(MISER_TRAP_CONTROL_STACK_EXHAUSTED, th->trap_args);
        return VM_TRAP_EXIT;
    }
    frame[0] = vm.nil;
    frame[1] = make_fixnum(0);
    frame[2] = make_fixnum(0);
    if (nargs) {
        memcpy(frame + MISER_FRAME_HEADER_WORDS, args, nargs * sizeof *args);
    }
    th->fp = frame + MISER_FRAME_HEADER_WORDS;
    th->sp = th->fp + nargs;
    th->nargs = nargs;
    atomic_store_explicit(&th->fn, callee, memory_order_relaxed);
    return run(th, callee);
}
