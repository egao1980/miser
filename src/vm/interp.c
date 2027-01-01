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

static void dx_arena_init_locked(void)
{
    size_t page = os_page_size();
    size_t limit = os_address_space_limit();
    size_t n = DX_ARENA_MAX_SLOTS;
    void *p = 0;

    vm.dx_arena.initialized = 1;
    vm.dx_arena.free_head = -1;
    vm.dx_arena.retired_head = -1;
    if (limit) {
        size_t cap = (limit / 16) >> DX_SLOT_SHIFT;

        while (n > cap) {
            n /= 2;
        }
        if (n < 1) {
            return;
        }
    }
    for (; n >= 1; n /= 2) {
        size_t bytes = n << DX_SLOT_SHIFT;

        if (bytes > PTRDIFF_MAX) {
            continue;
        }
        p = os_reserve(bytes, page);
        if (p) {
            break;
        }
    }
    if (!p) {
        return;
    }
    vm.dx_arena.slots = calloc(n, sizeof *vm.dx_arena.slots);
    if (!vm.dx_arena.slots) {
        os_release(p, n << DX_SLOT_SHIFT);
        return;
    }
    vm.dx_arena.base = (uintptr_t)p;
    vm.dx_arena.bytes = n << DX_SLOT_SHIFT;
    vm.dx_arena.nslots = n;
    vm.dx_arena.used = 0;
}

static void dx_arena_free(void)
{
    if (vm.dx_arena.base) {
        os_release((void *)vm.dx_arena.base, vm.dx_arena.bytes);
    }
    free(vm.dx_arena.slots);
    memset(&vm.dx_arena, 0, sizeof vm.dx_arena);
}

void dx_stack_alloc_locked(struct stack *s, size_t step, struct thread *th, struct fiber *f)
{
    size_t page = os_page_size();
    int idx;
    value *base;

    memset(s, 0, sizeof *s);
    if (!vm.dx_arena.initialized) {
        dx_arena_init_locked();
    }
    if (!vm.dx_arena.base) {
        return;
    }
    if (vm.dx_arena.free_head >= 0) {
        idx = vm.dx_arena.free_head;
        vm.dx_arena.free_head = vm.dx_arena.slots[idx].next_free;
    } else if (vm.dx_arena.used < vm.dx_arena.nslots) {
        idx = (int)vm.dx_arena.used++;
    } else {
        return;
    }
    vm.dx_arena.slots[idx].thread = th;
    vm.dx_arena.slots[idx].fiber = f;
    vm.dx_arena.slots[idx].next_free = -1;
    base = (value *)(vm.dx_arena.base + ((size_t)idx << DX_SLOT_SHIFT));
    s->base = s->committed = base;
    s->end = s->limit = base + DX_SLOT_BYTES / WORD_BYTES;
    s->reserve = 0;
    s->step = step < page ? page : step;
    s->fast = s->committed;
}

void dx_stack_detach_locked(const struct stack *s)
{
    if (s->base && in_dx_arena(s->base)) {
        struct dx_slot *slot = dx_slot_of(s->base);

        slot->thread = 0;
        slot->fiber = 0;
    }
}

void dx_stack_free_locked(struct stack *s)
{
    if (s->base && in_dx_arena(s->base)) {
        size_t idx = ((uintptr_t)s->base - vm.dx_arena.base) >> DX_SLOT_SHIFT;
        struct dx_slot *slot = &vm.dx_arena.slots[idx];

        slot->thread = 0;
        slot->fiber = 0;
        if (s->committed > s->base) {
            os_decommit(s->base, (size_t)(s->committed - s->base) * WORD_BYTES);
        }
        slot->next_free = vm.dx_arena.retired_head;
        vm.dx_arena.retired_head = (int)idx;
    }
    memset(s, 0, sizeof *s);
}

void dx_stack_free(struct stack *s)
{
    value *base = s->base;
    size_t committed = s->committed > s->base ? (size_t)(s->committed - s->base) * WORD_BYTES : 0;

    if (!base) {
        return;
    }
    world_lock();
    dx_stack_detach_locked(s);
    world_unlock();
    if (committed) {
        os_decommit(base, committed);
    }
    world_lock();
    if (in_dx_arena(base)) {
        size_t idx = ((uintptr_t)base - vm.dx_arena.base) >> DX_SLOT_SHIFT;

        vm.dx_arena.slots[idx].next_free = vm.dx_arena.retired_head;
        vm.dx_arena.retired_head = (int)idx;
    }
    world_unlock();
    memset(s, 0, sizeof *s);
}

void dx_arena_recycle(void)
{
    int head = vm.dx_arena.retired_head;

    if (!vm.dx_arena.base || head < 0) {
        return;
    }
    while (head >= 0) {
        int next = vm.dx_arena.slots[head].next_free;

        vm.dx_arena.slots[head].next_free = vm.dx_arena.free_head;
        vm.dx_arena.free_head = head;
        head = next;
    }
    vm.dx_arena.retired_head = -1;
}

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
    vm.dx_arena.free_head = -1;
    vm.dx_arena.retired_head = -1;
#ifdef MISER_JIT
    {
        char *jit = os_getenv("MISER_JIT");

        vm.jit_enabled = !jit || strcmp(jit, "0") != 0;
        vm.jit_callee_threshold = JIT_CALLEE_THRESHOLD;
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
    fibers_free();
    image_unload();
    heap_free();
    threads_free();
    ffi_free();
    dx_arena_free();
    memset(&vm, 0, sizeof vm);
}

/* Exit status after a trap that has no handler. */
#define VM_TRAP_EXIT 70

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

/* The size of the binding and control stacks of a thread. Where reserving
 * memory uses it, as in WebAssembly, they are no larger than its register
 * stack. */
static size_t small_stack(size_t stack_bytes)
{
#ifdef __EMSCRIPTEN__
    return stack_bytes < SMALL_STACK ? stack_bytes : SMALL_STACK;
#else
    (void)stack_bytes;
    return SMALL_STACK;
#endif
}

static void stack_update(struct stack *s)
{
    s->fast = s->committed < s->limit ? s->committed : s->limit;
}

int stack_init_step(struct stack *s, size_t bytes, size_t reserve, size_t step)
{
    size_t page = os_page_size();
    size_t total;
    value *p;

    if (bytes > PTRDIFF_MAX - reserve || reserve > PTRDIFF_MAX - page ||
        bytes + reserve > PTRDIFF_MAX - (page - 1)) {
        return -1;
    }
    total = (bytes + reserve + page - 1) / page * page;
    p = total < bytes || total > PTRDIFF_MAX ? 0 : os_reserve(total, page);
    if (!p) {
        return -1;
    }
    s->base = s->committed = p;
    s->end = p + total / WORD_BYTES;
    s->reserve = reserve / WORD_BYTES;
    s->step = step < page ? page : step;
    s->limit = s->end - s->reserve;
    stack_update(s);
    return 0;
}

static int stack_init(struct stack *s, size_t bytes, size_t reserve)
{
    return stack_init_step(s, bytes, reserve, STACK_STEP);
}

void stack_free(struct stack *s)
{
    if (s->base) {
        os_release(s->base, (size_t)(s->end - s->base) * WORD_BYTES);
    }
    memset(s, 0, sizeof *s);
}

/* Make the count words of s from from usable, committing them. Return
 * STACK_OVERFLOW if they pass the limit, which opens the reserve
 * zone, STACK_EXHAUSTED if they cannot be reached at all, or
 * STACK_NO_MEMORY if the system has no memory for them. */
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
        size_t step = s->step;
        size_t bytes = (need * WORD_BYTES + step - 1) / step * step;
        value *to = bytes / WORD_BYTES < (size_t)(s->end - s->base)
                        ? s->base + bytes / WORD_BYTES : s->end;

        if (os_commit(s->committed, (size_t)(to - s->committed) * WORD_BYTES) != 0) {
            return STACK_NO_MEMORY;
        }
        s->committed = to;
    }
    stack_update(s);
    return status;
}

value *stack_high_water(const struct stack *regs, value *fp, value *sp)
{
    value *base = regs->base, *high = sp;

    if (high == base) {
        return base;
    }
    while (fp >= base + MISER_FRAME_HEADER_WORDS && fp <= sp) {
        value caller = fp[MISER_FRAME_CALLER_FUNCTION];
        value *end;

        if (caller == vm.nil) {
            caller = fp[MISER_FRAME_RETURN_PC];
            if (!is_function(caller)) {
                break;
            }
        }
        fp = base + fixnum_value(fp[MISER_FRAME_CALLER_FP]);
        end = fp + template_frame_size(template_of(caller));
        if (end > high) {
            high = end;
        }
    }
    return high;
}

/* The trap for a stack that could not be reached. */
static int stack_trap(struct thread *th, int status)
{
    if (status != STACK_NO_MEMORY) {
        return MISER_TRAP_CONTROL_STACK_EXHAUSTED;
    }
    th->trap_args[0] = make_fixnum((int64_t)STACK_STEP);
    return MISER_TRAP_HEAP_EXHAUSTED;
}

void stack_trim(struct stack *s, value *top)
{
    size_t step = s->step;
    size_t keep;

    if (!s->base || !step) {
        return;
    }
    keep = ((size_t)(top - s->base) * WORD_BYTES + 2 * step - 1) / step * step;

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

/* A return can expose slots above a smaller callee's sp. Nothing live
 * across a call is above its header, and a collection may have freed the
 * objects in these unscanned slots. */
static inline void raise_sp(struct thread *th, value *top, value nil)
{
    while (th->sp < top) {
        *th->sp++ = nil;
    }
    th->sp = top;
}

static inline void prune_read_deadlines(struct thread *th, int64_t max_fp)
{
    unsigned kept = 0, i;

    for (i = 0; i < th->nread_deadlines; i++) {
        if (th->read_deadlines[i].fp_offset <= max_fp) {
            th->read_deadlines[kept++] = th->read_deadlines[i];
        }
    }
    th->nread_deadlines = kept;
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

/* Give symbol a thread-local index if it has none. Return the index (> 0),
 * 0 if special variables are exhausted or memory ran out, or -1 if symbol
 * is a global variable (MISER_FLAG_GLOBAL) and cannot be dynamically bound.
 * The world stops, since other threads read the symbol's header. */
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
    int failed = 0;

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
#ifdef MISER_JIT
    th->sites = calloc(JIT_MIN_SETS, sizeof *th->sites);
    th->site_sets = th->sites ? JIT_MIN_SETS : 0;
    failed = !th->sites;
#endif
    if (failed || !th->mv_buf || !th->tls ||
        stack_init(&th->regs, stack_bytes, REGISTER_RESERVE) != 0 ||
        stack_init(&th->binds, small_stack(stack_bytes), SMALL_RESERVE) != 0 ||
        stack_init(&th->ctl, small_stack(stack_bytes), SMALL_RESERVE) != 0) {
        thread_release(th);
        return -1;
    }
    th->stack_bytes = stack_bytes;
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
        dx_stack_alloc_locked(&th->dx, STACK_STEP, th, 0);
        th->dxp = th->dx.base;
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
    vm.stack_bytes = stack_bytes;
    return thread_setup(th, stack_bytes, THREAD_RUNNING);
}

void thread_free(struct thread *th)
{
    struct thread **link = &vm.threads;
    struct context orphan;

    world_lock();
    fiber_thread_detach(th, &orphan);
    dx_stack_detach_locked(&th->dx);
    while (*link && *link != th) {
        link = &(*link)->next;
    }
    if (*link) {
        *link = th->next;
        vm.running -= th->state == THREAD_RUNNING;
    }
    world_unlock();
    context_free(&orphan);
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
    dx_stack_free(&th->dx);
    free(th->mv_buf);
    th->mv_buf = 0;
#ifdef MISER_JIT
    /* The thread can stay listed until it is joined. */
    free(th->sites);
    th->sites = 0;
    th->site_sets = 0;
#endif
}

static void bind_special(struct thread *th, value symbol, unsigned slot, value v)
{
    th->bsp[0] = symbol;
    th->bsp[1] = th->tls[slot];
    th->bsp += 2;
    th->tls[slot] = v;
}

void unbind_to(struct thread *th, value *to)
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
    jit_forget_returns(th);
    th->jit_inhibited = 0;
#endif
    th->sp = th->regs.base;
    th->csp = th->ctl.base;
    dx_restore(th, th->dx.base);
    th->nhandles = 0;
    th->mv_count = 0;
    th->cleanup_depth = 0;
    th->interrupt_hold = 0;
    th->raw_hold = 0;
    th->hold_lifted = 0;
    th->acc = vm.nil;
    atomic_store_explicit(&th->fn, vm.nil, memory_order_relaxed);
    atomic_store(&th->pending, 0);
    stack_rearm(&th->regs, th->sp);
    stack_rearm(&th->binds, th->bsp);
    stack_rearm(&th->ctl, th->csp);
    heap_reset_regions(th);
}

/* Diagnostics. */

static void print_value(value v)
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
        os_write(2, bytes, length);
        return;
    } else if (is_type(v, MISER_WIDETAG_STRING)) {
        bytes = string_bytes(v, &length);
        os_write(2, "\"", 1);
        os_write(2, bytes, length);
        os_write(2, "\"", 1);
        return;
    } else if (is_cons(v)) {
        snprintf(text, sizeof text, "#<cons %p>", (void *)obj(v));
    } else if (is_headered(v) && widetag_of(v) <= MISER_WIDETAG_COUNT) {
        snprintf(text, sizeof text, "#<%s %p>", widetag_names[widetag_of(v)], (void *)obj(v));
    } else {
        snprintf(text, sizeof text, "#<0x%llx>", (unsigned long long)v);
    }
    os_write(2, text, strlen(text));
}

/* Print a trap that has no handler. */
static void report_trap(int trap, const value *args)
{
    unsigned i;

    os_write(2, "miser: trap ", 12);
    os_write(2, trap_names[trap], strlen(trap_names[trap]));
    for (i = 0; i < trap_arg_counts[trap]; i++) {
        os_write(2, " ", 1);
        print_value(args[i]);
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

unsigned class_widetag(unsigned class)
{
    switch (class) {
    case MISER_CLASS_SYMBOL:        return MISER_WIDETAG_SYMBOL;
    case MISER_CLASS_SIMPLE_VECTOR: return MISER_WIDETAG_SIMPLE_VECTOR;
    case MISER_CLASS_SIMPLE_STRING: return MISER_WIDETAG_STRING;
    case MISER_CLASS_STRUCTURE:     return MISER_WIDETAG_STRUCTURE_INSTANCE;
    case MISER_CLASS_VALUE_CELL:    return MISER_WIDETAG_VALUE_CELL;
    case MISER_CLASS_EXIT_POINT:    return MISER_WIDETAG_EXIT_POINT;
    case MISER_CLASS_U8_VECTOR:     return MISER_WIDETAG_U8_VECTOR;
    default:                        return 0;
    }
}

static int typep_class(value v, unsigned class)
{
    switch (class) {
    case MISER_CLASS_T:
        return 1;
    case MISER_CLASS_FIXNUM:
        return is_fixnum(v);
    case MISER_CLASS_U8:
    case MISER_CLASS_U16:
    case MISER_CLASS_U32:
        return (v & ~unsigned_byte_mask(class)) == 0;
    case MISER_CLASS_U64:
    case MISER_CLASS_S64: {
        uint64_t bits;

        return integer_word(v, class == MISER_CLASS_S64, &bits);
    }
    case MISER_CLASS_CONS:
        return is_cons(v);
    case MISER_CLASS_LIST:
        return is_cons(v) || v == vm.nil;
    case MISER_CLASS_NULL:
        return v == vm.nil;
    case MISER_CLASS_FUNCTION:
        return is_function(v);
    case MISER_CLASS_CHARACTER:
        return is_character(v);
    case MISER_CLASS_SINGLE_FLOAT:
        return is_single_float(v);
    case MISER_CLASS_DOUBLE_FLOAT:
        return is_double_float(v);
    case MISER_CLASS_INTEGER:
        return is_fixnum(v) || is_type(v, MISER_WIDETAG_BIGNUM);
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
    default: {
        unsigned tag = class_widetag(class);

        return tag && is_type(v, tag);
    }
    }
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
    value f = word_load(&vm.roots[MISER_ROOT_UNDEFINED_FUNCTION]);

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

value defined_callable(value f)
{
    value name = vm.nil;
    value callee = callable(f, &name);

    return callee && template_of(callee) != undefined_template() ? callee : 0;
}

#ifdef MISER_JIT
/* Leave traps, including the name of an undefined function, to run(). */
value jit_callee(value f)
{
    return defined_callable(f);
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

/* A bignum operand or result would have gone through the trap vector.
 * Check the actual handler, including the integer arm of %BINARY and
 * its final tail call. A replacement must see the original operands. */
int word_handler(struct thread *th, unsigned op)
{
    value kinds = 0, operation = 0;
    const value *handler, *path, *kernel, *ops;
    unsigned trap = op == MISER_OP_ADD ? MISER_TRAP_GENERIC_ADD
                    : op == MISER_OP_SUB ? MISER_TRAP_GENERIC_SUB
                    : op == MISER_OP_MUL ? MISER_TRAP_GENERIC_MUL : MISER_TRAP_GENERIC_ARITHMETIC;
    int logical = trap == MISER_TRAP_GENERIC_ARITHMETIC;
    unsigned index;
    size_t available = 0;

    handler = trap_handler(th, trap, logical ? 3 : 2, &available);
    if (!handler) {
        return 0;
    }
    if (logical) {
        ops = specialization(handler, 3);
        index = op == MISER_OP_LOGAND ? 0 : op == MISER_OP_LOGIOR ? 1 : 2;
        return ops && word_load(&ops[index]) == make_fixnum(op);
    }
    path = arithmetic_path(handler, available, &operation, &kinds);
    if (!path || header_length(obj(kinds)[0]) <= MISER_TYPE_CODE_FIXNUM ||
        header_length(obj(kinds)[0]) <= MISER_WIDETAG_BIGNUM ||
        ((const int8_t *)(obj(kinds) + 1))[MISER_TYPE_CODE_FIXNUM] != 0 ||
        ((const int8_t *)(obj(kinds) + 1))[MISER_WIDETAG_BIGNUM] != 0) {
        return 0;
    }
    index = op == MISER_OP_ADD ? 2 : op == MISER_OP_SUB ? 3 : 4;
    kernel = arithmetic_target(word_load(&path[index]), 2, available);
    ops = kernel ? specialization(kernel, 2) : NULL;
    return ops && word_load(ops) == operation && word_load(&ops[1]) == make_fixnum(op);
}

/* Work in unsigned bits even for S64. On overflow the ordinary opcode
 * computes the exact integer, never the low word of a larger result. */
static int word_arithmetic(unsigned op, int sign, uint64_t a, uint64_t b, uint64_t *out)
{
    switch (op) {
    case MISER_OP_LOGAND: *out = a & b; return 1;
    case MISER_OP_LOGIOR: *out = a | b; return 1;
    case MISER_OP_LOGXOR: *out = a ^ b; return 1;
    case MISER_OP_ADD:
        *out = a + b;
        return sign ? !((a ^ *out) & (b ^ *out) & SIGN_BIT) : *out >= a;
    case MISER_OP_SUB:
        *out = a - b;
        return sign ? !((a ^ b) & (a ^ *out) & SIGN_BIT) : a >= b;
    case MISER_OP_MUL: {
        uint64_t x = sign && (a & SIGN_BIT) ? 0 - a : a;
        uint64_t y = sign && (b & SIGN_BIT) ? 0 - b : b;
        uint64_t limit = !sign ? UINT64_MAX : ((a ^ b) & SIGN_BIT ? SIGN_BIT : INT64_MAX);

        *out = a * b;
        return !y || x <= limit / y;
    }
    default:
        return 0;
    }
}

/* No collection: a refill or a miss runs the ordinary instruction. */
static int word_binary(struct thread *th, unsigned op, unsigned class, value a, value b, value *out)
{
    int sign = class == MISER_CLASS_S64;
    uint64_t x, y, z;

    if ((!sign && class != MISER_CLASS_U64) || !integer_word(a, sign, &x) ||
        !integer_word(b, sign, &y) || !word_arithmetic(op, sign, x, y, &z)) {
        return 0;
    }
    if (z <= MISER_MOST_POSITIVE_FIXNUM || (sign && z >= (uint64_t)MISER_MOST_NEGATIVE_FIXNUM)) {
        if (!is_fixnum(a | b)) {
            if (!word_handler(th, op)) {
                return 0;
            }
            th->mv_count = 1;
        }
        *out = make_fixnum(to_signed(z));
        return 1;
    }
    if (!room_to_box(th) || !word_handler(th, op)) {
        return 0;
    }
    th->mv_count = 1;
    return (sign ? integer_from_s64(th, to_signed(z), out) : integer_from_u64(th, z, out)) == PRIM_OK;
}

/* Keep both inputs and the result out of the tagged frame. No writes
 * until the last guard, even if the destination is one of the sources. */
static int map_words(struct thread *th, const unsigned char *pc, const value *fp,
                     unsigned tag, value left, value index)
{
    struct word_map map;
    uint64_t a, b, result;

    if (!decode_word_map(pc, &map) || tag != map.tag ||
        indexed_widetag(fp[map.right], fp[map.index]) != tag ||
        indexed_widetag(fp[map.dest], fp[map.dest_index]) != tag || !word_handler(th, map.op)) {
        return 0;
    }
    memcpy(&a, &obj(left)[1 + (index >> MISER_FIXNUM_TAG_BITS)], sizeof a);
    memcpy(&b, &obj(fp[map.right])[1 + (fp[map.index] >> MISER_FIXNUM_TAG_BITS)], sizeof b);
    if (!word_arithmetic(map.op, tag == MISER_WIDETAG_S64_VECTOR, a, b, &result)) {
        return 0;
    }
    memcpy(&obj(fp[map.dest])[1 + (fp[map.dest_index] >> MISER_FIXNUM_TAG_BITS)], &result, sizeof result);
    th->mv_count = 1;
    return 1;
}

/* The bytes of a u8-vector, of the UTF-8 encoding of a string, or of a
 * template's bytecode, and their number in *bytes, or 0 if v is none of
 * these. */
static const unsigned char *byte_data(value v, size_t *bytes, value *holder)
{
    *holder = v;
    if (is_type(v, MISER_WIDETAG_U8_VECTOR)) {
        *bytes = header_length(obj(v)[0]);
        return (const unsigned char *)(obj(v) + 1);
    }
    if (is_type(v, MISER_WIDETAG_STRING)) {
        return held_string_bytes(v, bytes, holder);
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

/* Make a list of the current values on the DX stack if it fits, else on
 * the heap. Return 0, or -1 if the heap is exhausted. */
static int values_to_dx_list(struct thread *th, value *slot)
{
    unsigned count = th->mv_count;
    size_t words;
    unsigned i;

    if (!count) {
        *slot = vm.nil;
        return 0;
    }
    words = 1 + (size_t)count * 2;
    if (words <= DX_MAX_OBJECT_WORDS &&
        ((size_t)(th->dx.fast - th->dxp) >= words ||
         stack_reach(&th->dx, th->dxp, words) == STACK_OK)) {
        value *p = th->dxp;
        value list = vm.nil;

        th->dxp = p + words;
        p[0] = (value)count << MISER_HEADER_INFO_SHIFT;
        p++;
        for (i = count; i > 0; i--) {
            list = init_cons(p + (size_t)(i - 1) * 2,
                             i == 1 ? th->acc : th->mv_buf[i - 2], list);
        }
        *slot = list;
        return 0;
    }
    return values_to_list(th, slot);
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

/* What follows as many elements of the list as can be the current
 * values: NIL if they all can, or a cons if there are too many. */
static value beyond_values(value list)
{
    unsigned n;

    for (n = 0; is_cons(list) && n < MISER_MULTIPLE_VALUES_LIMIT - 1; n++) {
        list = cdr(list);
    }
    return list;
}

/* Make count registers the current values, and return the first, or NIL. */
static inline value registers_to_values(struct thread *th, const value *r, size_t count)
{
    size_t i;

    for (i = 1; i < count; i++) {
        th->mv_buf[i - 1] = r[i];
    }
    th->mv_count = (unsigned)count;
    return count ? r[0] : vm.nil;
}

/* Store the current values, of which acc is the first, in count
 * registers, padding with NIL. */
static inline void values_to_registers(const struct thread *th, value acc, value *r, size_t count)
{
    size_t i;

    for (i = 0; i < count; i++) {
        r[i] = i >= th->mv_count ? vm.nil : i ? th->mv_buf[i - 1] : acc;
    }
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
 * went into the reserve zone, or a greater status if it was not pushed. */
static int push_entry(struct thread *th, int kind, value *fp, value fn, size_t landing,
                      value datum)
{
    value *e = th->csp;
    int status = STACK_OK;

    if ((size_t)(th->ctl.fast - e) < ENTRY_WORDS) {
        status = stack_reach(&th->ctl, e, ENTRY_WORDS);
        if (status >= STACK_EXHAUSTED) {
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
    e[ENTRY_DX] = make_fixnum(th->dxp - th->dx.base);
    th->csp = e + ENTRY_WORDS;
    return status;
}

static void end_exit_point(struct thread *th, value point)
{
    if (is_type(point, MISER_WIDETAG_EXIT_POINT) &&
        obj(point)[MISER_EXIT_POINT_STATE] != vm.nil) {
        store(obj(point), MISER_EXIT_POINT_STATE, vm.nil);
        th->csp = th->ctl.base + fixnum_value(obj(point)[MISER_EXIT_POINT_ENTRY]) * ENTRY_WORDS;
    }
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

/* Whether run() is to return to vm_call, which calls it again. V8 replaces
 * the code of a WebAssembly function that runs often with better code, but
 * only calls find it: a thread would stay in the slow code that it entered. */
#ifdef __EMSCRIPTEN__
#define REENTER() ((++th->polls & 0xffff) == 0)
#else
#define REENTER() 0
#endif

/* A safepoint: backward jumps and function entries. */
#define POLL()                                                            \
    do {                                                                  \
        if (atomic_load_explicit(&th->pending, memory_order_relaxed) || REENTER()) { \
            goto poll;                                                    \
        }                                                                 \
    } while (0)

#ifdef MISER_JIT
#define JIT_REUSE_BYTES 128

/* Count short loops across invocations, even when they call other loops.
 * A zero count with no code means compilation was declined. */
static inline int hot_site(struct thread *th, const unsigned char *pc)
{
    struct jit_site *site = jit_site(th, pc, 1);

    if (site->pc != pc) {
        *site = (struct jit_site){pc, NULL, JIT_THRESHOLD};
    }
    if (site->countdown > 1) {
        site->countdown--;
        return 0;
    }
    return site->countdown || site->compiled;
}

/* Without self recursion, only reuse a long body or finish compiling one
 * that a native caller counted down while the cache was full. */
static inline int hot_callee(struct thread *th, const unsigned char *pc, int recursive, int reuse)
{
    struct jit_site *site;

    if (recursive) {
        return hot_site(th, pc);
    }
    site = jit_site(th, pc, 0);
    return site->pc == pc && (site->compiled ? reuse : site->countdown == 1);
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
        dx_restore(th, th->dx.base + fixnum_value((e)[ENTRY_DX]));        \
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
            goto known_result;                                            \
        }                                                                 \
    }

/* Keep the accumulator at its actual precision, including the rounding
 * between steps. END advances only on a successful step; the interpreter
 * handles a miss with the last good value and the original operands. */
#define FLOAT_STEPS(width, type, tagged, unpack, fits)                    \
    while (op >= MISER_OP_ADD_##width && op <= MISER_OP_MUL_RIGHT_##width) { \
        value word = fp[*pc++];                                          \
        type x, d;                                                       \
                                                                         \
        if (!tagged(word)) {                                             \
            break;                                                       \
        }                                                                \
        x = unpack(word);                                                \
        switch (op) {                                                    \
        case MISER_OP_ADD_##width:       d = x + raw; break;             \
        case MISER_OP_SUB_##width:       d = x - raw; break;             \
        case MISER_OP_MUL_##width:       d = x * raw; break;             \
        case MISER_OP_ADD_RIGHT_##width: d = raw + x; break;             \
        case MISER_OP_SUB_RIGHT_##width: d = raw - x; break;             \
        default:                         d = raw * x; break;             \
        }                                                                \
        if (!fits(d)) {                                                  \
            break;                                                       \
        }                                                                \
        raw = d;                                                         \
        end = pc;                                                        \
        op = *pc++;                                                      \
    }

static const unsigned char *float_sequence(unsigned op, const unsigned char *pc, const value *fp,
                                           value acc, int single, value *result)
{
    const unsigned char *end = NULL, *element = NULL;

    if (op == MISER_OP_AREF1_F64 || op == MISER_OP_AREF1_F32) {
        value v = fp[*pc++];
        unsigned tag = single ? MISER_WIDETAG_SINGLE_FLOAT_VECTOR : MISER_WIDETAG_DOUBLE_FLOAT_VECTOR;

        if (indexed_widetag(v, acc) != tag) {
            return NULL;
        }
        element = (const unsigned char *)(obj(v) + 1) +
                  (size_t)(acc >> MISER_FIXNUM_TAG_BITS) * (single ? sizeof(float) : sizeof(double));
        end = pc;
        op = *pc++;
    }
    if (single) {
        float raw;

        if (element) {
            memcpy(&raw, element, sizeof raw);
        } else {
            if (!is_single_float(acc)) {
                return NULL;
            }
            raw = single_float_value(acc);
        }
        FLOAT_STEPS(F32, float, is_single_float, single_float_value, isfinite)
        if (end) {
            *result = make_single_float(raw);
        }
    } else {
        double raw;

        if (element) {
            memcpy(&raw, element, sizeof raw);
            /* A boxed element must go through the live arithmetic handler. */
            if (!flonum_fits(raw)) {
                return NULL;
            }
        } else {
            if (!is_flonum(acc)) {
                return NULL;
            }
            raw = flonum_value(acc);
        }
        FLOAT_STEPS(F64, double, is_flonum, flonum_value, flonum_fits)
        if (end) {
            *result = flonum_pack(raw);
        }
    }
    return end;
}

#undef FLOAT_STEPS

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

static unsigned switch_slot(const unsigned char *bytes, size_t i, size_t keys)
{
    return keys <= 255 ? bytes[i] : bytes[2 * i] | (unsigned)bytes[2 * i + 1] << 8;
}

/* The low 32 bits of a symbol's header info hold the hash of its name.
 * Different packages and uninterned symbols can give the same name. */
static unsigned symbol_arm(value key, const value *table, unsigned best)
{
    const value *slots = obj(table[2]);
    size_t keys = header_length(table[0]) - 2;
    size_t mask = header_length(slots[0]) - keys - 1;
    const unsigned char *bytes = (const unsigned char *)(slots + 1);
    size_t i = header_info(word_load(obj(key))) & mask;
    unsigned index;

    while ((index = switch_slot(bytes, i, keys)) != 0) {
        if (table[2 + index] == key) {
            unsigned arm = switch_slot(bytes, mask + index, keys);
            return arm < best ? arm : best;
        }
        i = (i + 1) & mask;
    }
    return best;
}

unsigned switch_index(value key, value selector, unsigned count)
{
    const value *table, *layout, *parents;
    value inherits;
    size_t i;

    if (is_fixnum(selector)) {
        uint64_t index = (key - selector) >> MISER_FIXNUM_TAG_BITS;
        return is_fixnum(key) && index < count ? (unsigned)index : count;
    }
    if (is_character(selector)) {
        uint32_t index = character_code(key) - character_code(selector);
        return is_character(key) && index < count ? index : count;
    }
    table = obj(selector);
    if (table[1] == vm.nil) {
        if (key == table[3]) {
            return 0;
        }
        return is_type(key, MISER_WIDETAG_SYMBOL) ? symbol_arm(key, table, count) : count;
    }
    if (!is_type(key, MISER_WIDETAG_STRUCTURE_INSTANCE) ||
        !(layout = layout_slots(word_load(&obj(key)[MISER_STRUCTURE_INSTANCE_LAYOUT])))) {
        return count;
    }
    if (layout[MISER_LAYOUT_NAME_SLOT] == table[3]) {
        return 0;
    }
    inherits = layout[MISER_LAYOUT_INHERITS_SLOT];
    if (!is_type(inherits, MISER_WIDETAG_SIMPLE_VECTOR)) {
        return count;
    }
    /* INHERITS contains the layout itself, last. A parent can precede
     * a more specific type in the source, so take the lowest arm number. */
    parents = obj(inherits);
    for (i = header_length(parents[0]); i && count; i--) {
        const value *parent = layout_slots(parents[i]);

        if (parent && is_type(parent[MISER_LAYOUT_NAME_SLOT], MISER_WIDETAG_SYMBOL)) {
            count = symbol_arm(parent[MISER_LAYOUT_NAME_SLOT], table, count);
        }
    }
    return count;
}

/* Where the structures that include the one with a name keep its layout among
 * those they inherit from, as last seen: a hint for native code, which checks
 * the name. */
static struct {
    _Atomic value name;
    _Atomic unsigned place;
} included[256];

static unsigned included_index(value name)
{
    return (unsigned)(name >> 4 ^ name >> 12) & 255;
}

int structure_place(value name)
{
    unsigned i = included_index(name);

    return atomic_load_explicit(&included[i].name, memory_order_relaxed) == name
           ? (int)atomic_load_explicit(&included[i].place, memory_order_relaxed) : -1;
}

/* A type test needs no slots, even for an obsolete layout. For an
 * access, both the instance and its current layout must allow it. */
value *structure_slots(value v, value name, size_t need)
{
    value *l, *e, inherits;
    size_t i, n;

    if (!is_type(v, MISER_WIDETAG_STRUCTURE_INSTANCE) ||
        !(l = layout_slots(word_load(&obj(v)[MISER_STRUCTURE_INSTANCE_LAYOUT])))) {
        return NULL;
    }
    if (l[MISER_LAYOUT_NAME_SLOT] != name) {
        inherits = l[MISER_LAYOUT_INHERITS_SLOT];
        if (!is_type(inherits, MISER_WIDETAG_SIMPLE_VECTOR)) {
            return NULL;
        }
        n = header_length(obj(inherits)[0]);
        for (i = 0; i < n; i++) {
            e = layout_slots(obj(inherits)[1 + i]);
            if (e && e[MISER_LAYOUT_NAME_SLOT] == name) {
                break;
            }
        }
        if (i == n) {
            return NULL;
        }
        if (structure_place(name) < 0) {
            unsigned at = included_index(name);

            atomic_store_explicit(&included[at].place, (unsigned)i, memory_order_relaxed);
            atomic_store_explicit(&included[at].name, name, memory_order_relaxed);
        }
    }
    if (need) {
        value length = word_load(&l[MISER_LAYOUT_LENGTH_SLOT]);

        if (header_length(obj(v)[0]) < need || !is_fixnum(length) ||
            fixnum_value(length) < (int64_t)need) {
            return NULL;
        }
    }
    return obj(v) + MISER_STRUCTURE_INSTANCE_FIXED_WORDS;
}

static inline int store_structure_slot(value object, value name, size_t index, value x)
{
    value *slots = structure_slots(object, name, index + 1);

    if (!slots) {
        return 0;
    }
    store(obj(object), (size_t)(slots - obj(object)) + index, x);
    return 1;
}

#ifdef MISER_JIT
/* EXIT_TO in native code. Return the address to go on at, with the frame of
 * the landing in th->fp, or 0, before anything has changed, if the
 * interpreter must do it: to signal an error, to run a cleanup, or because
 * the landing has no native code. */
uintptr_t jit_exit(struct thread *th, value point)
{
    value *entry, *e, *tp = template_of(atomic_load_explicit(&th->fn, memory_order_relaxed));
    size_t target;
    uintptr_t address;

    if (!is_type(point, MISER_WIDETAG_EXIT_POINT) ||
        obj(point)[MISER_EXIT_POINT_STATE] == vm.nil || th->nread_deadlines ||
        !jit_enabled(th) || atomic_load_explicit(&th->pending, memory_order_relaxed)) {
        return 0;
    }
    target = (size_t)fixnum_value(obj(point)[MISER_EXIT_POINT_ENTRY]);
    entry = th->ctl.base + target * ENTRY_WORDS;
    if (target >= (size_t)(th->csp - th->ctl.base) / ENTRY_WORDS || target < th->exit_floor ||
        entry[ENTRY_KIND] != make_fixnum(KIND_EXIT_POINT) || entry[ENTRY_DATUM] != point) {
        return 0;
    }
    for (e = entry + ENTRY_WORDS; e < th->csp; e += ENTRY_WORDS) {
        if (e[ENTRY_KIND] == make_fixnum(KIND_PROTECT)) {
            return 0;
        }
    }
    address = jit_landing(th, entry[ENTRY_FN], (size_t)fixnum_value(entry[ENTRY_PC]));
    if (!address) {
        return 0;
    }
    /* The entry stays; the code at the landing removes it. */
    for (e = entry + ENTRY_WORDS; e < th->csp; e += ENTRY_WORDS) {
        if (e[ENTRY_KIND] == make_fixnum(KIND_EXIT_POINT)) {
            store(obj(e[ENTRY_DATUM]), MISER_EXIT_POINT_STATE, vm.nil);
        }
    }
    th->csp = entry + ENTRY_WORDS;
    th->sp = th->fp + template_frame_size(tp);
    th->fp = th->regs.base + fixnum_value(entry[ENTRY_FP]);
    atomic_store_explicit(&th->fn, entry[ENTRY_FN], memory_order_relaxed);
    if (th->jit_resume.pc && th->jit_resume.fp >= th->fp) {
        th->jit_resume.pc = NULL;
    }
    jit_return_to(th, th->fp);
    unbind_to(th, th->binds.base + 2 * fixnum_value(entry[ENTRY_BINDINGS]));
    dx_restore(th, th->dx.base + fixnum_value(entry[ENTRY_DX]));
    th->cleanup_depth = (size_t)fixnum_value(entry[ENTRY_DEPTH]);
    raise_sp(th, th->fp + template_frame_size(template_of(entry[ENTRY_FN])), vm.nil);
    stack_rearm(&th->regs, th->sp);
    stack_rearm(&th->binds, th->bsp);
    stack_rearm(&th->ctl, th->csp);
    return address;
}

/* A miss must precede any store. Leave traps, assigning a TLS index and
 * growing a stack or allocation region to the interpreter at this PC. */
int jit_step(struct thread *th, const unsigned char *pc, value acc)
{
    value *tp = template_of(atomic_load_explicit(&th->fn, memory_order_relaxed));
    const value *k = template_constants(tp);
    value v = acc, name, object;
    unsigned slot;

    /* An arithmetic handler needs to know where the live stack ends. */
    th->sp = th->fp + template_frame_size(tp);
    switch (*pc) {
    case MISER_OP_BIND_W:
        name = k[U16(1)];
        goto bind;
    case MISER_OP_BIND:
        name = k[pc[1]];
    bind:
        if (!is_type(name, MISER_WIDETAG_SYMBOL) || !(slot = tls_index(name)) ||
            th->binds.fast - th->bsp < 2) {
            return 0;
        }
        bind_special(th, name, slot, acc);
        break;
    case MISER_OP_UNBIND:
        if (th->bsp - th->binds.base < 2 * pc[1]) {
            return 0;
        }
        unbind_to(th, th->bsp - 2 * pc[1]);
        break;
    case MISER_OP_CATCH:
    case MISER_OP_PROTECT:
    case MISER_OP_PROTECT_W:
    case MISER_OP_EXIT_POINT:
    case MISER_OP_DX_EXIT_POINT: {
        int wide = *pc == MISER_OP_PROTECT_W;
        size_t r = wide ? U16(1) : pc[1];
        const unsigned char *next = pc + (wide ? 7 : 6);
        size_t landing = (size_t)(next + (wide ? S32(3) : S32(2)) - template_code(tp));
        int kind = KIND_PROTECT;

        if ((size_t)(th->ctl.fast - th->csp) < ENTRY_WORDS) {
            return 0;
        }
        object = make_fixnum((int64_t)r);
        if (*pc == MISER_OP_CATCH) {
            kind = KIND_CATCH;
            object = th->fp[r];
        } else if (*pc == MISER_OP_EXIT_POINT || *pc == MISER_OP_DX_EXIT_POINT) {
            value *point;

            if (*pc == MISER_OP_DX_EXIT_POINT) {
                if ((size_t)(th->dx.fast - th->dxp) < MISER_EXIT_POINT_FIXED_WORDS) {
                    return 0;
                }
                point = th->dxp;
                th->dxp = point + MISER_EXIT_POINT_FIXED_WORDS;
                point[0] = make_header(MISER_WIDETAG_EXIT_POINT, 1u << MISER_FLAG_DX, 0);
            } else {
                if (!alloc_room(th, MISER_EXIT_POINT_FIXED_WORDS * WORD_BYTES)) {
                    return 0;
                }
                point = alloc_raw(th, MISER_EXIT_POINT_FIXED_WORDS,
                                  make_header(MISER_WIDETAG_EXIT_POINT, 0, 0));
            }
            point[MISER_EXIT_POINT_ENTRY] =
                make_fixnum((th->csp - th->ctl.base) / ENTRY_WORDS);
            point[MISER_EXIT_POINT_STATE] = vm.t;
            kind = KIND_EXIT_POINT;
            object = th->fp[r] = tag_pointer(point, MISER_OBJECT_LOWTAG);
        }
        push_entry(th, kind, th->fp, atomic_load_explicit(&th->fn, memory_order_relaxed),
                   landing, object);
        break;
    }
    case MISER_OP_UNCATCH:
        th->csp -= ENTRY_WORDS;
        break;
    case MISER_OP_UNPROTECT:
        th->csp -= ENTRY_WORDS;
        th->cleanup_depth = (size_t)fixnum_value(th->csp[ENTRY_DEPTH]) + 1;
        break;
    case MISER_OP_CLEANUP_END:
        object = th->fp[pc[1]];
        if (is_type(object, MISER_WIDETAG_SIMPLE_VECTOR) ||
            (th->cleanup_depth == 1 &&
             (atomic_load(&th->pending) & (PENDING_INTERRUPT | PENDING_FINALIZERS)))) {
            return 0;
        }
        if (th->cleanup_depth > 0) {
            th->cleanup_depth--;
        }
        break;
    case MISER_OP_EXIT_POINT_END:
        end_exit_point(th, th->fp[pc[1]]);
        break;
    case MISER_OP_ALLOCATE:
    case MISER_OP_ALLOCATE_VECTOR:
    case MISER_OP_DX_ALLOCATE:
    case MISER_OP_DX_ALLOCATE_VECTOR: {
        int dx = *pc == MISER_OP_DX_ALLOCATE || *pc == MISER_OP_DX_ALLOCATE_VECTOR;
        uint64_t info;
        size_t words;

        /* A collection is not safe with native returns. */
        if (!is_fixnum(acc) || word_less(acc, 0)) {
            return 0;
        }
        info = (uint64_t)fixnum_value(acc);
        words = layout_words(pc[1], info);
        if (!words) {
            return 0;
        }
        if (dx && dx_eligible_widetag(pc[1]) && words <= DX_MAX_OBJECT_WORDS) {
            if (words <= (size_t)(th->dx.fast - th->dxp)) {
                v = dx_alloc_object(th, pc[1], info);
                break;
            }
            if (words <= (size_t)(th->dx.end - th->dxp)) {
                return 0;
            }
        }
        if (words >= MISER_LARGE_OBJECT_BYTES / WORD_BYTES ||
            !alloc_room(th, words * WORD_BYTES)) {
            return 0;
        }
        v = alloc_object(th, pc[1], info);
        break;
    }
    case MISER_OP_OBJECT_REF:
    case MISER_OP_OBJECT_SET:
    case MISER_OP_OBJECT_REF_X:
    case MISER_OP_OBJECT_SET_X: {
        value raw = *pc == MISER_OP_OBJECT_REF_X ? acc
                    : *pc == MISER_OP_OBJECT_SET_X ? th->fp[pc[2]] : make_fixnum(pc[2]);

        object = th->fp[pc[1]];
        if (!is_fixnum(raw) || !object_word(object, fixnum_value(raw))) {
            return 0;
        }
        if (*pc == MISER_OP_OBJECT_SET || *pc == MISER_OP_OBJECT_SET_X) {
            store(obj(object), (size_t)fixnum_value(raw), acc);
        } else {
            v = word_load_acquire(&obj(object)[fixnum_value(raw)]);
        }
        break;
    }
    case MISER_OP_VALUES:
        v = registers_to_values(th, th->fp + pc[1], pc[2]);
        break;
    case MISER_OP_VALUES_W:
        v = registers_to_values(th, th->fp + U16(1), pc[3]);
        break;
    case MISER_OP_MV_BIND:
        values_to_registers(th, acc, th->fp + pc[1], pc[2]);
        break;
    case MISER_OP_MV_BIND_W:
        values_to_registers(th, acc, th->fp + U16(1), pc[3]);
        break;
    case MISER_OP_MV_LIST:
        /* With room for the whole list, make_cons cannot collect. */
        if (!region_room(&th->conses, (size_t)th->mv_count * 2 * WORD_BYTES)) {
            return 0;
        }
        th->acc = acc;
        values_to_list(th, &v);
        break;
    case MISER_OP_DX_MV_LIST: {
        size_t words = th->mv_count ? 1 + (size_t)th->mv_count * 2 : 0;

        if (words > DX_MAX_OBJECT_WORDS || words > (size_t)(th->dx.fast - th->dxp)) {
            return 0;
        }
        th->acc = acc;
        values_to_dx_list(th, &v);
        break;
    }
    case MISER_OP_DX_RESTORE:
        dx_restore(th, th->dx.base + fixnum_value(th->fp[pc[1]]));
        break;
    case MISER_OP_VALUES_LIST:
        if (beyond_values(acc) != vm.nil) {
            return 0;
        }
        v = list_to_values(th, acc);
        break;
    case MISER_OP_ADD_WORD: case MISER_OP_SUB_WORD: case MISER_OP_MUL_WORD:
    case MISER_OP_LOGAND_WORD: case MISER_OP_LOGIOR_WORD: case MISER_OP_LOGXOR_WORD:
        return word_binary(th, word_operation(*pc), pc[2], th->fp[pc[1]], acc, &th->acc);
    case MISER_OP_BYTE_REF:
    case MISER_OP_BYTE_LENGTH: {
        size_t length;
        value target = *pc == MISER_OP_BYTE_REF ? th->fp[pc[1]] : acc, holder;
        const unsigned char *bytes;
        unsigned char byte;

        do {
            bytes = byte_data(target, &length, &holder);
            if (!bytes) {
                return 0;
            }
            if (*pc == MISER_OP_BYTE_LENGTH) {
                v = make_fixnum((int64_t)length);
                break;
            }
            if (!is_fixnum(acc) || acc >= make_fixnum((int64_t)length)) {
                return 0;
            }
            byte = bytes[acc >> MISER_FIXNUM_TAG_BITS];
            v = make_fixnum(byte);
        } while (*pc == MISER_OP_BYTE_REF && inline_string_moved(target, holder));
        break;
    }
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
                         size_t *length, int *dx_list)
{
    size_t limit = MISER_CALL_ARGUMENTS_LIMIT - 1 - fixed;
    size_t n = 0;
    int has_dx = 0;
    value f;

    for (f = list; is_cons(f) && n <= limit; f = cdr(f)) {
        if (!has_dx && in_dx_arena(object_address(f))) {
            has_dx = 1;
        }
        n++;
    }
    if (f != vm.nil && !is_cons(f)) {
        th->trap_args[0] = f;
        th->trap_args[1] = make_fixnum(MISER_CLASS_LIST);
        return MISER_TRAP_TYPE_ERROR;
    }
    if (n > limit) {
        th->trap_args[0] = function;
        th->trap_args[1] = list;
        return MISER_TRAP_TOO_MANY_ARGUMENTS;
    }
    *length = n;
    *dx_list = has_dx;
    return -1;
}

/* A rest register number in the descriptor permits sharing when the
 * fixed arguments already supply every required and optional parameter.
 * Never forward a list containing DX conses to a heap &rest callee. */
static int can_forward_rest(value *tp, size_t fixed, int dx_list)
{
    const unsigned char *code = template_code(tp);
    value rest;
    int64_t threshold;

    if (code[0] != MISER_OP_ENTRY) {
        return 0;
    }
    rest = obj(template_constants(tp)[code[1]])[3];
    if (!is_fixnum(rest)) {
        return 0;
    }
    threshold = fixnum_value(rest);
    if (threshold < 0) {
        return threshold <= -2 && (uint64_t)(-threshold - 2) <= fixed;
    }
    return !dx_list && (uint64_t)threshold <= fixed;
}

size_t collect_keywords(const value *args, size_t count, const value *keys, size_t nkeys,
                        int allow, value *values)
{
    value allow_other_keys = word_load(&vm.roots[MISER_ROOT_ALLOW_OTHER_KEYS]);
    size_t i, j, unknown = count;
    int allow_argument = 0;

    for (j = 0; j < nkeys; j++) {
        values[j] = keys[2 * j + 1];
    }
    /* Right to left so the leftmost occurrence wins, including for
     * :allow-other-keys, which can itself be a declared parameter. */
    for (i = count; i > 0; i -= 2) {
        value key = args[i - 2];

        if (key == allow_other_keys) {
            allow_argument = args[i - 1] != vm.nil;
        }
        for (j = 0; j < nkeys && keys[2 * j] != key; j++) {
        }
        if (j < nkeys) {
            values[j] = args[i - 1];
        } else if (key != allow_other_keys) {
            unknown = i - 2;
        }
    }
    return allow || allow_argument ? count : unknown;
}

value vm_trap_handler(unsigned trapno)
{
    value vector = word_load(&vm.roots[MISER_ROOT_TRAP_VECTOR]);

    if (is_type(vector, MISER_WIDETAG_SIMPLE_VECTOR) && trapno < header_info(obj(vector)[0])) {
        return word_load(&obj(vector)[1 + trapno]);
    }
    return vm.nil;
}

#define VM_SWITCH (-4)

/* Pass fn rather than reloading it next to th->acc. Otherwise GCC can
 * keep the pair in a vector and repack it on every trip to dispatch. */
static int run(struct thread *th, value fn)
{
    value *const base = th->regs.base;
    value *const ctl_base = th->ctl.base;
    value *const undefined = undefined_template();
    const value nil = vm.nil;
    const value t = vm.t;
    value acc = th->acc;
    value *fp = th->fp;
    value *tp = template_of(fn);
    const value *k = template_constants(tp);
    const unsigned char *code = template_code(tp);
    const unsigned char *pc = th->pc;
    unsigned nargs = th->nargs;
    unsigned rest_tail = 0;
    /* What an instruction passes to the shared paths after the switch. */
    value f = nil, callee = nil, name = nil, a = nil, b = nil;
    /* Passing &acc to an arithmetic helper can make the compiler spill
     * the accumulator even in unrelated instructions. */
    value arithmetic_result;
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
            FOLLOW(CHECK_CLASS, check_class);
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
            FOLLOW(EQ, compare_words);
            FOLLOW(JUMP_IF_NOT_EQ, compare_jump);
            continue;
        case MISER_OP_LDA_FIXNUM:
        load_fixnum:
            acc = make_fixnum(S8(0));
            pc += 1;
            FOLLOW(JUMP_IF_NOT_EQ, compare_jump);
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
            FOLLOW(STLD4, stld4);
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
            set_special(th, k[pc[0]], acc);
            pc += 1;
            continue;
        case MISER_OP_STA_SPECIAL_W:
            set_special(th, k[U16(0)], acc);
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
            store(obj(k[pc[0]]), MISER_SYMBOL_VALUE, acc);
            pc += 1;
            continue;
        case MISER_OP_STA_GLOBAL_W:
            store(obj(k[U16(0)]), MISER_SYMBOL_VALUE, acc);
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
        case MISER_OP_MAKE_CELL:
        case MISER_OP_DX_MAKE_CELL: {
            int dx = pc[-1] == MISER_OP_DX_MAKE_CELL;
            value *p = 0;

            if (dx && (size_t)(th->dx.fast - th->dxp) >= MISER_VALUE_CELL_FIXED_WORDS) {
                p = th->dxp;
                th->dxp = p + MISER_VALUE_CELL_FIXED_WORDS;
                p[0] = make_header(MISER_WIDETAG_VALUE_CELL, 1u << MISER_FLAG_DX, 0);
            } else {
                SAVE();
                if (dx) {
                    p = dx_alloc_raw(th, MISER_VALUE_CELL_FIXED_WORDS,
                                     make_header(MISER_WIDETAG_VALUE_CELL, 0, 0));
                }
                if (!p) {
                    p = alloc_raw(th, MISER_VALUE_CELL_FIXED_WORDS,
                                  make_header(MISER_WIDETAG_VALUE_CELL, 0, 0));
                    if (!p) {
                        count = MISER_VALUE_CELL_FIXED_WORDS * WORD_BYTES;
                        goto exhausted;
                    }
                }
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
            store(obj(f), MISER_VALUE_CELL_VALUE, acc);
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

        case MISER_OP_SWITCH: {
            unsigned n = U16(2);
            unsigned index = switch_index(acc, k[U16(0)], n);
            int narrow = pc[4] == MISER_OP_JUMP;

            pc += 4 + index * (narrow ? 2 : 5);
            if (index == n) {
                continue;
            }
            pc++;
            if (narrow) {
                goto jump8;
            }
            goto jump32;
        }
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
                if (jit_enabled(th) && hot_site(th, pc)) {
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
        case MISER_OP_JUMP_IF_UNBOUND_W:
        compare_jump: {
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
            op = MISER_CLASS_T;
        return_checked:
            th->mv_count = 1;
            goto return_values;
        case MISER_OP_RETURN_MV:
            op = MISER_CLASS_T;
        return_values:
            f = fp[MISER_FRAME_CALLER_FUNCTION];
            if (f == nil) {
                /* A callback returns to C from a base frame above this one. */
                if (th->fiber && !th->fiber->main && fp == base + MISER_FRAME_HEADER_WORDS) {
                    vm_fatal("the function of a fiber returned");
                }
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
                prune_read_deadlines(th, (int64_t)(fp - base));
            }
            raise_sp(th, fp + template_frame_size(tp), nil);
            RESUME_NATIVE();
            FOLLOW(JUMP_IF_NIL, conditional_jump);
            goto known_result;

        case MISER_OP_ENTRY_EXACT:
        entry_exact: {
            unsigned want = pc[0];
            size_t size = template_frame_size(tp);
            size_t i;

            pc += 1;
            trapno = -1;
            if ((size_t)(th->regs.fast - fp) < size) {
                status = stack_reach(&th->regs, fp, size);
                if (status >= STACK_EXHAUSTED) {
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
                hot_callee(th, code, recursive,
                           tp[MISER_TEMPLATE_BYTECODE_LENGTH] >= make_fixnum(JIT_REUSE_BYTES))) {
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
        case MISER_OP_MAKE_CLOSURE_W:
        case MISER_OP_DX_MAKE_CLOSURE:
        case MISER_OP_DX_MAKE_CLOSURE_W: {
            int wide = pc[-1] == MISER_OP_MAKE_CLOSURE_W || pc[-1] == MISER_OP_DX_MAKE_CLOSURE_W;
            int dx = pc[-1] == MISER_OP_DX_MAKE_CLOSURE || pc[-1] == MISER_OP_DX_MAKE_CLOSURE_W;
            value proto = k[wide ? U16(0) : pc[0]];
            value *p = 0;
            size_t words, i;

            first = wide ? U16(2) : pc[1];
            count = wide ? U16(4) : pc[2];
            pc += wide ? 6 : 3;
            words = MISER_CLOSURE_FIXED_WORDS + count;
            if (dx && words <= DX_MAX_OBJECT_WORDS && (size_t)(th->dx.fast - th->dxp) >= words) {
                p = th->dxp;
                th->dxp = p + words;
                p[0] = make_header(MISER_WIDETAG_CLOSURE, 1u << MISER_FLAG_DX, count);
            } else {
                SAVE();
                if (dx) {
                    p = dx_alloc_raw(th, words, make_header(MISER_WIDETAG_CLOSURE, 0, count));
                }
                if (!p) {
                    p = alloc_raw(th, words, make_header(MISER_WIDETAG_CLOSURE, 0, count));
                    if (!p) {
                        count = words * WORD_BYTES;
                        goto exhausted;
                    }
                }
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

            first = wide ? U16(0) : pc[0];
            count = pc[wide ? 2 : 1];
            pc += wide ? 3 : 2;
            acc = registers_to_values(th, fp + first, count);
            continue;
        }
        case MISER_OP_MV_BIND:
        case MISER_OP_MV_BIND_W: {
            int wide = pc[-1] == MISER_OP_MV_BIND_W;

            first = wide ? U16(0) : pc[0];
            count = pc[wide ? 2 : 1];
            pc += wide ? 3 : 2;
            values_to_registers(th, acc, fp + first, count);
            continue;
        }
        case MISER_OP_MV_LIST:
        case MISER_OP_DX_MV_LIST: {
            int dx = pc[-1] == MISER_OP_DX_MV_LIST;

            SAVE();
            handle_push(th, nil);
            if ((dx ? values_to_dx_list : values_to_list)(th, &th->handles[th->nhandles - 1]) != 0) {
                handle_pop(th, 1);
                count = 2 * WORD_BYTES;
                goto exhausted;
            }
            acc = th->handles[th->nhandles - 1];
            handle_pop(th, 1);
            RESUME_NATIVE();
            continue;
        }
        case MISER_OP_VALUES_LIST:
            f = beyond_values(acc);
            if (is_cons(f)) {
                TRAP1(MISER_TRAP_TOO_MANY_VALUES, acc);
            }
            if (f != nil) {
                TYPE_ERROR(f, MISER_CLASS_LIST);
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
                if (status >= STACK_EXHAUSTED) {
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
            if (th->cleanup_depth > 0 && --th->cleanup_depth == 0 && !th->interrupt_hold &&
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
        case MISER_OP_EXIT_POINT:
        case MISER_OP_DX_EXIT_POINT: {
            int dx = pc[-1] == MISER_OP_DX_EXIT_POINT;
            size_t r = pc[0];
            size_t landing = (size_t)(pc + 5 + S32(1) - code);
            value *p = 0;

            pc += 5;
            if (dx && (size_t)(th->dx.fast - th->dxp) >= MISER_EXIT_POINT_FIXED_WORDS) {
                p = th->dxp;
                th->dxp = p + MISER_EXIT_POINT_FIXED_WORDS;
                p[0] = make_header(MISER_WIDETAG_EXIT_POINT, 1u << MISER_FLAG_DX, 0);
            } else {
                SAVE();
                if (dx) {
                    p = dx_alloc_raw(th, MISER_EXIT_POINT_FIXED_WORDS,
                                     make_header(MISER_WIDETAG_EXIT_POINT, 0, 0));
                }
                if (!p) {
                    p = alloc_raw(th, MISER_EXIT_POINT_FIXED_WORDS,
                                  make_header(MISER_WIDETAG_EXIT_POINT, 0, 0));
                    if (!p) {
                        count = MISER_EXIT_POINT_FIXED_WORDS * WORD_BYTES;
                        goto exhausted;
                    }
                }
            }
            p[MISER_EXIT_POINT_ENTRY] = make_fixnum((th->csp - ctl_base) / ENTRY_WORDS);
            p[MISER_EXIT_POINT_STATE] = t;
            fp[r] = tag_pointer(p, MISER_OBJECT_LOWTAG);
            status = push_entry(th, KIND_EXIT_POINT, fp, fn, landing, fp[r]);
            if (status != STACK_OK) {
                goto stack_problem;
            }
            RESUME_NATIVE();
            continue;
        }
        case MISER_OP_EXIT_POINT_END:
            end_exit_point(th, fp[pc[0]]);
            pc += 1;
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
        case MISER_OP_CONS: {
            value *cell = try_alloc_cons(th);

            f = fp[pc[0]];
            pc += 1;
            if (!cell) {
                /* SAVE roots both operands in the frame and acc. */
                SAVE();
                cell = alloc_cons_slow(th);
                if (!cell) {
                    count = 2 * WORD_BYTES;
                    goto exhausted;
                }
            }
            acc = init_cons(cell, f, acc);
            RESUME_NATIVE();
            continue;
        }
        case MISER_OP_DX_SAVE:
            fp[pc[0]] = make_fixnum(th->dxp - th->dx.base);
            pc += 1;
            continue;
        case MISER_OP_DX_RESTORE:
            dx_restore(th, th->dx.base + fixnum_value(fp[pc[0]]));
            pc += 1;
            continue;
        case MISER_OP_DX_CONS: {
            value *cell = th->dxp;

            f = fp[pc[0]];
            pc += 1;
            if ((size_t)(th->dx.fast - cell) >= 3) {
                th->dxp = cell + 3;
                acc = init_dx_cons(cell, f, acc);
            } else {
                SAVE();
                acc = dx_make_cons(th, f, acc);
                if (!acc) {
                    count = 2 * WORD_BYTES;
                    goto exhausted;
                }
            }
            RESUME_NATIVE();
            continue;
        }
        case MISER_OP_SET_CAR:
        case MISER_OP_SET_CDR:
            f = fp[pc[0]];
            pc += 1;
            if (!is_cons(f)) {
                TYPE_ERROR(f, MISER_CLASS_CONS);
            }
            store_cons(&obj(f)[pc[-2] == MISER_OP_SET_CDR], acc);
            continue;
        case MISER_OP_EQ:
        compare_words:
            acc = fp[pc[0]] == acc ? t : nil;
            pc += 1;
            goto test_result;
        case MISER_OP_EQL:
            acc = eql(fp[pc[0]], acc) ? t : nil;
            pc += 1;
            goto test_result;
        case MISER_OP_NOT:
            acc = acc == nil ? t : nil;
            goto test_result;

        case MISER_OP_LD_ADD_F64:
        case MISER_OP_LD_ADD_F32:
            op = pc[-1] == MISER_OP_LD_ADD_F32 ? MISER_OP_ADD_F32 : MISER_OP_ADD_F64;
            acc = fp[*pc++];
            goto typed_float;
        case MISER_OP_LD_AREF1_F64:
        case MISER_OP_LD_AREF1_F32:
            op = pc[-1] == MISER_OP_LD_AREF1_F32 ? MISER_OP_AREF1_F32 : MISER_OP_AREF1_F64;
            acc = fp[*pc++];
            goto typed_float;
        case MISER_OP_AREF1_F64: case MISER_OP_AREF1_F32:
        case MISER_OP_ADD_F64: case MISER_OP_ADD_F32:
        case MISER_OP_SUB_F64: case MISER_OP_SUB_F32:
        case MISER_OP_MUL_F64: case MISER_OP_MUL_F32:
        case MISER_OP_ADD_RIGHT_F64: case MISER_OP_ADD_RIGHT_F32:
        case MISER_OP_SUB_RIGHT_F64: case MISER_OP_SUB_RIGHT_F32:
        case MISER_OP_MUL_RIGHT_F64: case MISER_OP_MUL_RIGHT_F32:
            op = pc[-1];
        typed_float: {
            int single = op >= MISER_OP_ADD_F32;
            value result;
            const unsigned char *end;

            /* With no next step there is no intermediate to keep unboxed. */
            if (float_step(pc[1], single) &&
                (end = float_sequence(op, pc, fp, acc, single, &result)) != NULL) {
                pc = end;
                acc = result;
                op = single ? MISER_CLASS_SINGLE_FLOAT : MISER_CLASS_DOUBLE_FLOAT;
                goto known_result;
            }
            if (op == MISER_OP_AREF1_F32 || op == MISER_OP_AREF1_F64) {
                goto aref1;
            }
            a = register_on_right(op) ? acc : fp[pc[0]];
            b = register_on_right(op) ? fp[pc[0]] : acc;
            pc++;
            switch (float_operation(op)) {
            case MISER_OP_MUL: goto multiply;
            case MISER_OP_SUB: goto subtract;
            default: goto add;
            }
        }
        case MISER_OP_ADD_WORD: case MISER_OP_SUB_WORD: case MISER_OP_MUL_WORD:
        case MISER_OP_LOGAND_WORD: case MISER_OP_LOGIOR_WORD: case MISER_OP_LOGXOR_WORD:
            op = word_operation(pc[-1]);
            a = fp[pc[0]];
            b = acc;
            pc += 2;
            if (word_binary(th, op, pc[-1], a, b, &arithmetic_result)) {
                acc = arithmetic_result;
                continue;
            }
            switch (op) {
            case MISER_OP_ADD: goto add;
            case MISER_OP_SUB: goto subtract;
            case MISER_OP_MUL: goto multiply;
            default: goto integer_binary;
            }
        case MISER_OP_LD_ADD_FX:
        case MISER_OP_LD_ADD:
            acc = fp[*pc++];
            /* fall through */
        case MISER_OP_ADD_FX:
        case MISER_OP_ADD:
        add_register:
            a = fp[pc[0]];
            b = acc;
            pc += 1;
        add:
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
        case MISER_OP_SUB_FX:
        case MISER_OP_SUB:
            a = fp[pc[0]];
            b = acc;
            pc += 1;
        subtract:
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
                goto known_result;
            }
            if (is_single_float(acc)) {
                float s = single_float_value(acc);

                if (isfinite(s)) {
                    acc = make_single_float(unary ? -s : 0.0f - s);
                    op = MISER_CLASS_SINGLE_FLOAT;
                    goto known_result;
                }
            }
            if (unary) {
                TRAP1(MISER_TRAP_GENERIC_NEGATE, acc);
            }
            TRAP2(MISER_TRAP_GENERIC_SUB, make_fixnum(0), acc);
        }
        case MISER_OP_MUL_FX:
        case MISER_OP_MUL:
            a = fp[pc[0]];
            b = acc;
            pc += 1;
        multiply:
            if (((a | b) & 3) == 0) {
                if (fixnum_multiply(a, b, &arithmetic_result)) {
                    acc = arithmetic_result;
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
                    /* A loop step usually goes straight to the backedge. */
                    FOLLOW(STORE_JUMP, store_jump);
                    goto fixnum_result;
                }
            }
            TRAP2(MISER_TRAP_GENERIC_ADD, a, b);
        fixnum_result:
            op = MISER_CLASS_FIXNUM;
        known_result:
            /* Carry the class actually established by the callee through
             * an immediate return. An ordinary return promises only T. */
            if (*pc == MISER_OP_CHECK_CLASS && pc[1] == op) {
                pc += 2;
            }
            FOLLOW(RETURN, return_checked);
            FOLLOW(RETURN_MV, return_values);
            FOLLOW(STORE_JUMP, store_jump);
            FOLLOW(STLD4, stld4);
        store_result:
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
        simple_vector_ref:
            acc = word_load(&obj(f)[1 + (acc >> MISER_FIXNUM_TAG_BITS)]);
            FOLLOW(ADD, add_register);
            continue;
        case MISER_OP_SET_SVREF:
            f = fp[pc[0]];
            a = fp[pc[1]];
            pc += 2;
            CHECK_INDEX(f, a, MISER_WIDETAG_SIMPLE_VECTOR, MISER_CLASS_SIMPLE_VECTOR);
            store(obj(f), 1 + (size_t)(a >> MISER_FIXNUM_TAG_BITS), acc);
            continue;
        case MISER_OP_SCHAR:
            f = fp[pc[0]];
            pc += 1;
            CHECK_INDEX(f, acc, MISER_WIDETAG_STRING, MISER_CLASS_SIMPLE_STRING);
            acc = make_character(string_char(th, f, (size_t)(acc >> MISER_FIXNUM_TAG_BITS)));
            continue;
        case MISER_OP_VECTOR_LENGTH:
            if (!is_data_vector(acc)) {
                TYPE_ERROR(acc, MISER_CLASS_SIMPLE_VECTOR);
            }
            acc = make_fixnum((int64_t)header_info(obj(acc)[0]));
            continue;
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
        check_class:
            op = pc[0];
            pc += 1;
            if (!typep_class(acc, op)) {
                TYPE_ERROR(acc, op);
            }
            goto known_result;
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
                acc = word_load_acquire(&obj(a)[slot]);
                FOLLOW(JUMP_IF_NIL, conditional_jump);
                goto store_result;
            }
            store(obj(a), slot, acc);
            continue;
        case MISER_OP_OBJECT_REF_X:
            a = fp[pc[0]];
            pc += 1;
            if (!is_fixnum(acc) || !object_word(a, fixnum_value(acc))) {
                INDEX_ERROR(a, acc, object_limit(a));
            }
            acc = word_load_acquire(&obj(a)[fixnum_value(acc)]);
            continue;
        case MISER_OP_OBJECT_SET_X:
            a = fp[pc[0]];
            b = fp[pc[1]];
            pc += 2;
            if (!is_fixnum(b) || !object_word(a, fixnum_value(b))) {
                INDEX_ERROR(a, b, object_limit(a));
            }
            store(obj(a), (size_t)fixnum_value(b), acc);
            continue;
        case MISER_OP_HEADER_INFO:
            if (!is_headered(acc)) {
                TYPE_ERROR(acc, MISER_CLASS_HEADERED);
            }
            acc = make_fixnum((int64_t)header_info(word_load(obj(acc))));
            continue;
        case MISER_OP_ALLOCATE:
        case MISER_OP_ALLOCATE_VECTOR:
        case MISER_OP_DX_ALLOCATE:
        case MISER_OP_DX_ALLOCATE_VECTOR: {
            int dx = pc[-1] == MISER_OP_DX_ALLOCATE || pc[-1] == MISER_OP_DX_ALLOCATE_VECTOR;

            op = pc[0];
            pc += 1;
            if (!is_fixnum(acc) || word_less(acc, 0)) {
                TYPE_ERROR(acc, MISER_CLASS_FIXNUM);
            }
            SAVE();
            b = (dx ? dx_alloc_object : alloc_object)(th, op, (uint64_t)fixnum_value(acc));
            if (!b) {
                /* The bytes it would take, even if no header can say so. */
                uint64_t bytes = layout_bytes(op, (uint64_t)fixnum_value(acc));

                TRAP1(MISER_TRAP_HEAP_EXHAUSTED, make_fixnum((int64_t)bytes));
            }
            acc = b;
            RESUME_NATIVE();
            continue;
        }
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
            if (status != PRIM_OK) {
                if (status == PRIM_EXIT) {
                    return th->exit_code;
                }
                if (status == PRIM_SWITCH) {
                    return VM_SWITCH;
                }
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
        integer_binary:
            if (((a | b) & 3) == 0 && fixnum_arithmetic(op, a, b, &arithmetic_result)) {
                acc = arithmetic_result;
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
            value holder;
            unsigned char byte;

            f = fp[pc[0]];
            pc += 1;
            do {
                bytes = byte_data(f, &length, &holder);
                if (!bytes) {
                    TYPE_ERROR(f, MISER_CLASS_U8_VECTOR);
                }
                if (!is_fixnum(acc)) {
                    TYPE_ERROR(acc, MISER_CLASS_FIXNUM);
                }
                if (acc >= make_fixnum((int64_t)length)) {
                    INDEX_ERROR(f, acc, length);
                }
                byte = bytes[acc >> MISER_FIXNUM_TAG_BITS];
            } while (inline_string_moved(f, holder));
            acc = make_fixnum(byte);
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
            value holder;

            if (!byte_data(acc, &length, &holder)) {
                TYPE_ERROR(acc, MISER_CLASS_U8_VECTOR);
            }
            acc = make_fixnum((int64_t)length);
            continue;
        }
        case MISER_OP_LD_AREF1:
            acc = fp[*pc++];
            /* fall through */
        case MISER_OP_AREF1:
        aref1:
            f = fp[pc[0]];
            pc += 1;
            op = indexed_widetag(f, acc);
            if (op == MISER_WIDETAG_SIMPLE_VECTOR) {
                goto simple_vector_ref;
            }
            if (*pc == MISER_OP_STLD_ARG && map_words(th, pc, fp, op, f, acc)) {
                pc += WORD_MAP_BYTES;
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
        struct_ref: {
            value *slots = structure_slots(acc, b, count + 1);

            if (!slots) {
                TRAP2(MISER_TRAP_STRUCTURE_TYPE_ERROR, acc, b);
            }
            acc = word_load(&slots[count]);
            continue;
        }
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
            acc = structure_slots(acc, k[pc[0]], 0) ? t : nil;
            pc += 1;
            goto test_result;
        case MISER_OP_STRUCT_TYPEP_W:
            acc = structure_slots(acc, k[U16(0)], 0) ? t : nil;
            pc += 2;
            continue;
        case MISER_OP_INSTANCE_REF:
        case MISER_OP_INSTANCE_SET:
            a = fp[pc[0]];
            count = pc[1];
            pc += 2;
            if (!is_type(a, MISER_WIDETAG_STRUCTURE_INSTANCE)) {
                TYPE_ERROR(a, MISER_CLASS_STRUCTURE);
            }
            if (count >= header_length(obj(a)[0])) {
                INDEX_ERROR(a, make_fixnum(count), header_length(obj(a)[0]));
            }
            if (pc[-3] == MISER_OP_INSTANCE_REF) {
                acc = word_load(&obj(a)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + count]);
                continue;
            }
            store(obj(a), MISER_STRUCTURE_INSTANCE_FIXED_WORDS + count, acc);
            continue;
        case MISER_OP_STLD4:
        stld4:
            fp[*pc & 15] = acc;
            acc = fp[*pc >> 4];
            pc++;
            FOLLOW(ADD_FIXNUM, add_fixnum);
            FOLLOW(AREF1, aref1);
            continue;
        case MISER_OP_STLD_ARG:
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
        int dx_rest = is_fixnum(desc[3]) && fixnum_value(desc[3]) < 0;
        value dx_mark = dx_rest ? make_fixnum(th->dxp - th->dx.base) : nil;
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
            if (status >= STACK_EXHAUSTED) {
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
            size_t bad = collect_keywords(args, extra, defaults + opt, nkeys,
                                          desc[5] != nil, scratch + 1);

            if (bad < extra && trapno < 0) {
                th->trap_args[0] = fn;
                th->trap_args[1] = args[bad];
                trapno = MISER_TRAP_UNKNOWN_KEYWORD_ARGUMENT;
            }
        }
        if (rest && extra && trapno < 0) {
            /* APPLY left its validated tail in the last argument register.
             * Keep it rooted in scratch while consing the fixed arguments. */
            size_t run = prefix > req + opt ? prefix - (req + opt) : 0;

            if (prefix < nargs) {
                scratch[0] = fp[prefix];
            }
            if (dx_rest && run && 1 + run * 2 <= DX_MAX_OBJECT_WORDS &&
                ((size_t)(th->dx.fast - th->dxp) >= 1 + run * 2 ||
                 stack_reach(&th->dx, th->dxp, 1 + run * 2) == STACK_OK)) {
                value *p = th->dxp;
                value list = scratch[0];

                th->dxp = p + 1 + run * 2;
                p[0] = (value)run << MISER_HEADER_INFO_SHIFT;
                p++;
                for (i = run; i > 0; i--) {
                    list = init_cons(p + (i - 1) * 2, fp[req + opt + i - 1], list);
                }
                scratch[0] = list;
            } else {
                SAVE();
                for (i = prefix; i > req + opt; i--) {
                    b = dx_rest ? dx_make_cons(th, fp[i - 1], scratch[0])
                                : make_cons(th, fp[i - 1], scratch[0]);
                    if (!b) {
                        th->trap_args[0] = make_fixnum(2 * WORD_BYTES);
                        trapno = MISER_TRAP_HEAP_EXHAUSTED;
                        break;
                    }
                    scratch[0] = b;
                }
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
        if (dx_rest) {
            fp[req + opt + rest + nkeys] = dx_mark;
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
        if (code[0] == MISER_OP_ENTRY && jit_enabled(th) && hot_site(th, code)) {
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
            int dx_list;

            trapno = spread_length(th, callee, list, fixed, &length, &dx_list);
            if (trapno >= 0) {
                goto trap;
            }
            if (length && can_forward_rest(ctp, fixed, dx_list)) {
                rest_tail = 1;
            } else {
                status = stack_reach(&th->regs, at, length);
                if (status != STACK_OK) {
                    trapno = stack_trap(th, status);
                    goto trap;
                }
                for (f = list; is_cons(f); f = cdr(f)) {
                    *at++ = car(f);
                }
                count = (size_t)(at - (fp + first));
            }
        } else if (op == MISER_OP_MV_CALL || op == MISER_OP_TAIL_MV_CALL) {
            value *at = fp + first + count;
            size_t i;

            status = stack_reach(&th->regs, at, th->mv_count);
            if (status != STACK_OK) {
                trapno = stack_trap(th, status);
                goto trap;
            }
            for (i = 0; i < th->mv_count; i++) {
                at[i] = i ? th->mv_buf[i - 1] : acc;
            }
            count += th->mv_count;
        }
    frame:
        if (tail) {
            if (th->nread_deadlines != 0) {
                prune_read_deadlines(th, (int64_t)(fp - base) - 1);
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
        jit_forget_returns(th);
#endif
        /* Exit to control stack entry number target with the current
         * values, running the cleanups of unwind-protects on the way.
         * The target's own entry stays; the landing code removes it. */
        entry = ctl_base + target * ENTRY_WORDS;
        if (th->nread_deadlines != 0) {
            prune_read_deadlines(th, fixnum_value(entry[ENTRY_FP]));
        }
        while ((size_t)(th->csp - entry) > ENTRY_WORDS) {
            th->csp -= ENTRY_WORDS;
            if (th->csp[ENTRY_KIND] == make_fixnum(KIND_PROTECT)) {
                goto cleanup;
            }
            if (th->csp[ENTRY_KIND] == make_fixnum(KIND_EXIT_POINT)) {
                store(obj(th->csp[ENTRY_DATUM]), MISER_EXIT_POINT_STATE, nil);
            }
        }
        RESUME(entry);
        stack_rearm(&th->regs, th->sp);
        stack_rearm(&th->binds, th->bsp);
        stack_rearm(&th->ctl, th->csp);
#ifdef MISER_JIT
        SAVE();
        if (jit_land(th)) {
            goto native_exit;
        }
#endif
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
        trapno = stack_trap(th, status);
        if (status >= STACK_EXHAUSTED) {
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
            goto known_result;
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
        /* For the ENTRY of a callee that left its arguments unparsed. */
        nargs = th->nargs;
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
        if (interrupts_deferred(th) ||
            !(atomic_load(&th->pending) & (PENDING_INTERRUPT | PENDING_FINALIZERS))) {
#ifdef __EMSCRIPTEN__
            return VM_SWITCH;
#else
            continue;
#endif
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
        if (status >= STACK_EXHAUSTED) {
            trapno = stack_trap(th, status);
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
        value handler = vm_trap_handler((unsigned)trapno);
        value *frame = th->sp;
        size_t i, n = trap_arg_counts[trapno];

        /* The native and portable paths use the same checked chain of
         * live definitions. Never skip an entry poll or a debugger frame. */
        if (trapno >= MISER_TRAP_GENERIC_ADD && trapno <= MISER_TRAP_GENERIC_MUL) {
            value v = float_dispatch(th, (unsigned)trapno, th->trap_args[0], th->trap_args[1]);

            if (v) {
                acc = v;
                th->mv_count = 1;
                continue;
            }
        }
        if (handler == nil || !(callee = callable(handler, &name)) ||
            (ctp = template_of(callee)) == undefined) {
            goto unhandled;
        }
        status = stack_reach(&th->regs, frame, MISER_FRAME_HEADER_WORDS + n);
        if (status >= STACK_EXHAUSTED) {
            if (status == STACK_NO_MEMORY && trapno != MISER_TRAP_HEAP_EXHAUSTED) {
                trapno = stack_trap(th, status);
            }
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

void vm_set_current_thread(struct thread *th)
{
    current = th;
}

int vm_callback(struct thread *th, value f, unsigned nargs,
                int (*argument)(struct thread *th, unsigned i, value *x, void *data), void *data,
                value *result)
{
    value *saved = th->sp, *fp = th->fp, *dxp = th->dxp;
    const unsigned char *pc = th->pc;
    unsigned n = th->nargs, i;
    size_t floor = th->exit_floor;
    int status, trap;

    /* The caller's function and acc, to which no frame refers, and the
     * arguments go above the caller's frame, where collections find them. */
    *result = vm.nil;
    status = stack_reach(&th->regs, saved, 2 + (size_t)nargs);
    if (status != STACK_OK) {
        report_trap(stack_trap(th, status), th->trap_args);
        return VM_TRAP_EXIT;
    }
    status = VM_RETURNED;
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
    dx_restore(th, dxp);
    atomic_store_explicit(&th->fn, saved[0], memory_order_relaxed);
    th->acc = saved[1];
    th->sp = saved;
#ifdef MISER_JIT
    if (th->jit_resume.pc && th->jit_resume.fp >= saved) {
        th->jit_resume.pc = NULL;
    }
#endif
    th->fp = fp;
    th->pc = pc;
    th->nargs = n;
    return status;
}

int vm_call(struct thread *th, value f, unsigned nargs, const value *args)
{
    value name = vm.nil;
    value callee = callable(f, &name);
    value *frame = th->sp;
    int status;

    current = th;
    if (!callee || template_of(callee) == undefined_template()) {
        th->trap_args[0] = callee ? name : f;
        report_trap(callee ? MISER_TRAP_UNDEFINED_FUNCTION : MISER_TRAP_NOT_A_FUNCTION,
                    th->trap_args);
        return VM_TRAP_EXIT;
    }
    status = stack_reach(&th->regs, frame, MISER_FRAME_HEADER_WORDS + nargs);
    if (status != STACK_OK) {
        report_trap(stack_trap(th, status), th->trap_args);
        return VM_TRAP_EXIT;
    }
    frame[0] = vm.nil;
    if (th->callbacks && th->fp) {
        frame[1] = atomic_load_explicit(&th->fn, memory_order_relaxed);
        frame[2] = make_fixnum(th->fp - th->regs.base);
    } else {
        frame[1] = make_fixnum(0);
        frame[2] = make_fixnum(0);
    }
    if (nargs) {
        memcpy(frame + MISER_FRAME_HEADER_WORDS, args, nargs * sizeof *args);
    }
    th->fp = frame + MISER_FRAME_HEADER_WORDS;
    th->sp = th->fp + nargs;
    th->pc = template_code(template_of(callee));
    th->nargs = nargs;
    atomic_store_explicit(&th->fn, callee, memory_order_relaxed);
    for (;;) {
        status = run(th, callee);
        if (status != VM_SWITCH) {
            return status;
        }
        callee = atomic_load_explicit(&th->fn, memory_order_relaxed);
    }
}
