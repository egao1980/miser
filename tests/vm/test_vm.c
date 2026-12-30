/* test_vm.c -- The VM's correctness cases, and its benchmark.
 *
 * Code is hand-assembled with the small assembler below. The tests
 * cover the collector and weak objects, tail and non-tail calls,
 * multiple values, argument parsing, stack exhaustion, and an image
 * round trip. "miser-test bench" runs run_benchmarks instead.
 */

/* MSVC deprecates fopen in favor of its own extensions. */
#define _CRT_SECURE_NO_WARNINGS

#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>

#include "test.h"
#include "../../src/vm/miser.h"

#define FIX(n) make_fixnum(n)
/* Check that a call returned, with v in acc. */
#define CHECK_RESULT(status, v) CHECK((status) == VM_RETURNED && th->acc == (v))

/* The thread the tests run on. */
static struct thread the_thread;
static struct thread *th;

/* The assembler. Operands follow the opcode's format in
 * MISER_OPCODE_LIST, and a jump operand is a label. */

enum {
#define X(name, number, format, length) name = number,
    MISER_OPCODE_LIST(X)
#undef X
};

static const char *const formats[] = {
#define X(name, number, format, length) format,
    MISER_OPCODE_LIST(X)
#undef X
};

struct assembler {
    unsigned char code[8192];
    size_t length;
    value constants[320];
    unsigned nconstants;
    long labels[16];
    unsigned nlabels;
    struct fixup {
        size_t at, end;
        int label, bytes;
    } fixups[32];
    unsigned nfixups;
};

/* Assemble into the assembler a in scope. */
#define I(...) asm_op(&a, __VA_ARGS__)
#define K(v) asm_constant(&a, (v))
#define LABEL(l) (a.labels[l] = (long)a.length)

static void asm_begin(struct assembler *a)
{
    memset(a, 0, sizeof *a);
}

static int asm_label(struct assembler *a)
{
    return (int)a->nlabels++;
}

static int asm_constant(struct assembler *a, value v)
{
    a->constants[a->nconstants] = v;
    return (int)a->nconstants++;
}

static void asm_op(struct assembler *a, int opcode, ...)
{
    const char *format = formats[opcode];
    unsigned first = a->nfixups;
    va_list ap;

    va_start(ap, opcode);
    a->code[a->length++] = (unsigned char)opcode;
    for (; *format; format++) {
        int operand = va_arg(ap, int);
        int bytes = *format == 'J' ? 4 : strchr("RKpN", *format) ? 2 : 1;
        int i;

        if (*format == 'j' || *format == 'J') {
            struct fixup f = {a->length, 0, operand, bytes};

            a->fixups[a->nfixups++] = f;
        }
        for (i = 0; i < bytes; i++) {
            a->code[a->length++] = (unsigned char)(operand >> 8 * i);
        }
    }
    va_end(ap);
    while (first < a->nfixups) {
        a->fixups[first++].end = a->length;
    }
}

/* A handle holding NIL, which is a root until the VM is freed. */
static value *root(void)
{
    handle_push(th, vm.nil);
    return &th->handles[th->nhandles - 1];
}

/* A handle holding the list of values that keep keeps alive. */
static value *kept_list;

/* Keep v alive until the VM is freed. */
static value keep(value v)
{
    *kept_list = make_cons(th, v, *kept_list);
    return v;
}

/* Resolve the jumps, and make a template of the code with frame_size
 * registers. Its constants must be immediates or kept. */
static value asm_end(struct assembler *a, unsigned frame_size)
{
    size_t words = MISER_TEMPLATE_FIXED_WORDS + a->nconstants + (a->length + 7) / 8;
    value *p = alloc_raw(th, words, make_header(MISER_WIDETAG_TEMPLATE, 0, a->nconstants));
    unsigned i;
    int j;

    for (i = 0; i < a->nfixups; i++) {
        struct fixup *f = &a->fixups[i];
        long offset = a->labels[f->label] - (long)f->end;

        if (f->bytes == 1 && (offset < -128 || offset > 127)) {
            vm_fatal("short branch out of range in test assembler");
        }
        for (j = 0; j < f->bytes; j++) {
            a->code[f->at + (size_t)j] = (unsigned char)((unsigned long)offset >> 8 * j);
        }
    }
    p[MISER_TEMPLATE_NAME] = p[MISER_TEMPLATE_DEBUG_INFO] = vm.nil;
    p[MISER_TEMPLATE_FRAME_SIZE] = FIX(frame_size);
    p[MISER_TEMPLATE_BYTECODE_LENGTH] = FIX((int64_t)a->length);
    p[MISER_TEMPLATE_FLAGS] = FIX(0);
    memcpy(p + MISER_TEMPLATE_FIXED_WORDS, a->constants, a->nconstants * sizeof(value));
    p[words - 1] = 0;
    memcpy(p + MISER_TEMPLATE_FIXED_WORDS + a->nconstants, a->code, a->length);
    return keep(tag_pointer(p, MISER_FUNCTION_LOWTAG));
}

/* Setting up a VM. */

static void end(void)
{
    test_vm_free(th);
    th = 0;
}

/* Call primitive p on the arguments; return its result, or 0 if it
 * trapped. */
static value primitive(unsigned p, value a0, value a1, value a2, value a3)
{
    value args[4], result = 0;

    args[0] = a0;
    args[1] = a1;
    args[2] = a2;
    args[3] = a3;
    return prim_call(th, p, args, &result) == PRIM_OK ? result : 0;
}

/* A new symbol, with no name, value, or function. */
static value symbol(void)
{
    value s = keep(alloc_object(th, MISER_WIDETAG_SYMBOL, 0));

    obj(s)[MISER_SYMBOL_VALUE] = MISER_UNBOUND_MARKER;
    obj(s)[MISER_SYMBOL_FUNCTION] = vm.roots[MISER_ROOT_UNDEFINED_FUNCTION];
    return s;
}

/* Start a VM with no image, making NIL, T, and the other roots in the
 * heap, and a thread whose register stack has stack_bytes. */
static void boot(size_t stack_bytes)
{
    struct assembler a;

    end();
    test_vm_init(&the_thread, stack_bytes);
    th = &the_thread;
    kept_list = root();
    asm_begin(&a);
    I(ENTRY_EXACT, 0); I(RETURN);
    vm.roots[MISER_ROOT_UNDEFINED_FUNCTION] = asm_end(&a, 0);
    store(obj(vm.nil), MISER_SYMBOL_FUNCTION, vm.roots[MISER_ROOT_UNDEFINED_FUNCTION]);
    store(obj(vm.t), MISER_SYMBOL_FUNCTION, vm.roots[MISER_ROOT_UNDEFINED_FUNCTION]);
    vm.roots[MISER_ROOT_ALLOW_OTHER_KEYS] = symbol();
}

/* Call f on the n arguments; return VM_RETURNED or the exit status. */
static int call(value f, int n, ...)
{
    value args[48];
    va_list ap;
    int i;

    va_start(ap, n);
    for (i = 0; i < n; i++) {
        args[i] = va_arg(ap, value);
    }
    va_end(ap);
    return vm_call(th, f, (unsigned)n, args);
}

static void defun(value name, value f)
{
    store(obj(name), MISER_SYMBOL_FUNCTION, f);
}

static value nth(int n, value list)
{
    for (; n > 0; n--) {
        list = cdr(list);
    }
    return car(list);
}

/* Whether l is a list of the n items. */
static int list_equal(value l, int n, const value *items)
{
    int i;

    for (i = 0; i < n && is_cons(l) && car(l) == items[i]; i++) {
        l = cdr(l);
    }
    return i == n && l == vm.nil;
}

/* Check that the call returned a list of the items. */
#define CHECK_LIST(status, ...)                                                    \
    do {                                                                           \
        value items_[] = {__VA_ARGS__};                                            \
        CHECK((status) == VM_RETURNED);                                            \
        CHECK(list_equal(th->acc, (int)(sizeof items_ / sizeof items_[0]), items_)); \
    } while (0)

/* A lambda-list descriptor for ENTRY: #(required optional rest-p key-p
 * allow-other-keys-p defaults...). */
static value descriptor(int required, int optional, int rest, int key, int allow, int n, ...)
{
    value d = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 5 + (uint64_t)n));
    value *p = obj(d);
    va_list ap;
    int i;

    p[1] = FIX(required);
    p[2] = FIX(optional);
    p[3] = rest ? vm.t : vm.nil;
    p[4] = key ? vm.t : vm.nil;
    p[5] = allow ? vm.t : vm.nil;
    va_start(ap, n);
    for (i = 0; i < n; i++) {
        p[6 + i] = va_arg(ap, value);
    }
    va_end(ap);
    return d;
}

static void set_trap_handler(int trap, value f)
{
    if (vm.roots[MISER_ROOT_TRAP_VECTOR] == vm.nil) {
        vm.roots[MISER_ROOT_TRAP_VECTOR] =
            alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, MISER_TRAP_COUNT);
    }
    store(obj(vm.roots[MISER_ROOT_TRAP_VECTOR]), 1 + (size_t)trap, f);
}

/* Make every trap exit with status 100 plus its number. */
static void exit_on_traps(void)
{
    struct assembler a;
    int trap;

    for (trap = 0; trap < MISER_TRAP_COUNT; trap++) {
        asm_begin(&a);
        I(ENTRY, K(descriptor(0, 0, 1, 0, 0, 0)));
        I(LDA_FIXNUM, 100 + trap); I(STA, 1);
        I(CALL_PRIM, MISER_PRIM_EXIT, 1, 1);
        set_trap_handler(trap, asm_end(&a, 2));
    }
}

/* The collector. */

static size_t heap_bytes(void)
{
    struct chunk *c;
    size_t total = 0;

    for (c = vm.heap.chunks; c; c = c->next) {
        total += c->bytes;
    }
    return total;
}

/* Collecting at every allocation, with freed lines poisoned, finds an
 * object freed while still reachable: here small, medium, and large
 * vectors, boxed doubles, strings, and conses. */
int test_gc_stress(void)
{
    struct assembler a;
    value *chain, v, pair;
    int i, j;

    boot(1 << 20);
    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(LDA_NIL); I(CONS, 0); I(STA_0);
    I(LDA_NIL); I(CONS, 1); I(CONS, 0); I(RETURN);
    pair = asm_end(&a, 2);
    chain = root();
    vm.heap.stress = 1;
    heap_reset_regions(th);
    /* At the last refill only the frame holds the car and only the
     * accumulator holds the cdr. Both are freshly allocated lists. */
    CHECK(call(pair, 2, FIX(1), FIX(2)) == VM_RETURNED && is_cons(th->acc));
    CHECK(is_cons(car(th->acc)) && car(car(th->acc)) == FIX(1));
    CHECK(is_cons(cdr(th->acc)) && car(cdr(th->acc)) == FIX(2));
    for (i = 0; i < 400; i++) {
        v = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 5);
        handle_push(th, v);
        obj(v)[1] = FIX(i);
        store(obj(v), 2, make_double(th, 1e300 * (i + 1)));
        store(obj(v), 3, alloc_object(th, MISER_WIDETAG_STRING, (uint64_t)(i % 40)));
        memset(obj(obj(v)[3]) + 1, 'a', (size_t)(i % 40));
        store(obj(v), 4, make_cons(th, FIX(-i), *chain));
        store(obj(v), 5, alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, (uint64_t)(i * 7 % 1300)));
        *chain = v;
        handle_pop(th, 1);
    }
    vm.heap.stress = 0;
    CHECK(vm.heap.collections >= 2000);
    for (v = *chain, i = 399; i >= 0; i--, v = cdr(obj(v)[4])) {
        value *p = obj(v);

        CHECK(p[1] == FIX(i) && bits_double(obj(p[2])[MISER_DOUBLE_FLOAT_BITS]) == 1e300 * (i + 1));
        CHECK(header_info(obj(p[3])[0]) == (uint64_t)(i % 40));
        CHECK(i % 40 == 0 || ((unsigned char *)(obj(p[3]) + 1))[i % 40 - 1] == 'a');
        CHECK(car(p[4]) == FIX(-i) && header_info(obj(p[5])[0]) == (uint64_t)(i * 7 % 1300));
        for (j = 0; j < i * 7 % 1300; j++) {
            CHECK(obj(p[5])[1 + j] == vm.nil);
        }
    }
    CHECK(v == vm.nil);
    end();
    return 0;
}

/* Memory goes back to the system when the live data shrinks: empty
 * chunks, and the pages of partly used blocks whose lines are all free,
 * which are committed again when allocation reaches them. */
int test_gc_release(void)
{
    value *l, *kept, x;
    struct chunk *c;
    size_t small;
    unsigned i, released = 0;
    int64_t n;

    boot(1 << 20);
    l = root();
    kept = root();
    *l = make_cons(th, vm.nil, vm.nil);
    gc_collect_all(th, 0);
    if (os_page_size() < BLOCK_BYTES) {
        struct block *b = block_of(obj(*l));
        unsigned pages = b->released;

        /* Taking the hole commits its pages. An allocation collection
         * with the same survivors keeps them; an explicit GC trims them. */
        CHECK(pages && make_cons(th, vm.nil, vm.nil) && !b->released);
        gc_collect(th);
        CHECK(!b->released);
        gc_collect_all(th, 0);
        CHECK(b->released == pages);
    }
    small = heap_bytes();
    /* HEAP-STATISTICS counts the bytes allocated, the vector it returns
     * included, but not the space left in regions. */
    x = primitive(MISER_PRIM_HEAP_STATISTICS, 0, 0, 0, 0);
    CHECK(x && header_info(obj(x)[0]) == 6 && obj(x)[3] == FIX((int64_t)vm.heap.live));
    CHECK(obj(x)[4] == FIX((int64_t)vm.heap.collections) && fixnum_value(obj(x)[1]) < 256);
    CHECK(fixnum_value(obj(x)[5]) >= 0 && fixnum_value(obj(x)[6]) >= BLOCK_BYTES);
    n = fixnum_value(obj(x)[2]);
    for (i = 0; i < 100; i++) {
        *l = make_cons(th, FIX(i), *l);
    }
    x = primitive(MISER_PRIM_HEAP_STATISTICS, 0, 0, 0, 0);
    CHECK(x && fixnum_value(obj(x)[2]) - n >= 1600 && fixnum_value(obj(x)[2]) - n < 1600 + 256);
    *l = vm.nil;
    for (n = 0; n < 1000000; n++) {
        *l = make_cons(th, FIX(n), *l);
    }
    CHECK(heap_bytes() >= 16000000);
    *l = vm.nil;
    gc_collect(th);
    CHECK(heap_bytes() <= small + 512 * 1024);

    /* Survivors 16 KB apart among garbage. */
    *kept = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 200);
    for (n = 0; n < 200000; n++) {
        *l = make_cons(th, FIX(n), *l);
        if (n % 1000 == 0) {
            store(obj(*kept), 1 + (size_t)n / 1000, make_cons(th, FIX(n), vm.nil));
        }
    }
    *l = vm.nil;
    gc_collect(th);
    for (c = vm.heap.chunks; c; c = c->next) {
        for (i = 0; i < c->nblocks; i++) {
            if (!(c->free >> i & 1)) {
                for (x = ((struct block *)(c->base + (size_t)i * BLOCK_BYTES))->released; x;
                     x >>= 1) {
                    released += (unsigned)(x & 1);
                }
            }
        }
    }
    CHECK(released > 0 || os_page_size() >= BLOCK_BYTES);
    for (n = 0; n < 200000; n++) {
        *l = make_cons(th, FIX(n), *l);
    }
    for (n = 0; n < 200; n++) {
        CHECK(car(obj(*kept)[1 + n]) == FIX(n * 1000));
    }
    for (x = *l, n = 199999; is_cons(x); x = cdr(x), n--) {
        CHECK(car(x) == FIX(n));
    }
    CHECK(n == -1);
    *l = vm.nil;

    /* Medium objects (> LINE_BYTES) reuse large holes in partially used
     * blocks instead of taking fresh chunks on every pass. */
    *kept = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 200);
    for (n = 0; n < 3200; n++) {
        value v = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 24);

        obj(v)[1] = FIX(n);
        if (n % 16 == 0) {
            store(obj(*kept), 1 + (size_t)n / 16, v);
        }
    }
    gc_collect(th);
    small = heap_bytes();
    for (n = 0; n < 6400; n++) {
        value v = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 24);

        obj(v)[1] = FIX(-n);
    }
    gc_collect(th);
    CHECK(heap_bytes() <= small + 512 * 1024);
    for (n = 0; n < 200; n++) {
        CHECK(obj(obj(*kept)[1 + n])[1] == FIX(n * 16));
    }
    end();
    return 0;
}

/* A new object holding n, referenced only from where it is stored. */
static value fresh(int64_t n)
{
    value v = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 1);

    obj(v)[1] = FIX(n);
    return v;
}

static int intact(value v, int64_t n)
{
    return is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && obj(v)[1] == FIX(n);
}

/* A weak vector or weak pointer, which is a root until the VM is freed. */
static value weak_vector(unsigned kind, uint64_t n)
{
    value *v = root();

    *v = alloc_object(th, MISER_WIDETAG_WEAK_VECTOR, n);
    obj(*v)[0] |= (value)kind << (MISER_HEADER_FLAGS_SHIFT + MISER_WEAKNESS_SHIFT);
    return *v;
}

static value weak_pointer(value x)
{
    value *w = root();

    *w = alloc_object(th, MISER_WIDETAG_WEAK_POINTER, 0);
    obj(*w)[MISER_WEAK_POINTER_VALUE] = x;
    return *w;
}

/* Collect, poisoning the lines that it frees; the weak tests collect
 * only when they call this. */
static void collect(void)
{
    vm.heap.stress = 1;
    gc_collect(th);
    vm.heap.stress = 0;
    vm.heap.threshold = (size_t)-1;
}

/* Weak pointers, weak elements, and each kind of weak pair with every
 * combination of live and dead key and value, and a value that refers
 * to its own key. When a weak pointer's object dies, the collecting
 * thread takes FINALIZERS-PENDING once at its next safepoint if a
 * handler is installed. */
int test_weak(void)
{
    static const unsigned kinds[4] = {
        MISER_WEAKNESS_KEY, MISER_WEAKNESS_VALUE, MISER_WEAKNESS_KEY_AND_VALUE,
        MISER_WEAKNESS_KEY_OR_VALUE,
    };
    /* Whether pairs (live, live), (live, dead), (dead, live), (dead, dead) survive. */
    static const int survives[4][4] = {{1, 1, 0, 0}, {1, 0, 1, 0}, {1, 0, 0, 0}, {1, 1, 1, 0}};
    struct assembler a;
    value live, p_live, p_dead, p_fixnum, elements, tables[4], cycle, key, count, seven;
    value *e;
    unsigned t, p;

    boot(1 << 20);
    vm.heap.threshold = (size_t)-1;
    live = keep(fresh(1));
    p_live = weak_pointer(live);
    p_dead = weak_pointer(fresh(2));
    p_fixnum = weak_pointer(FIX(3));
    elements = weak_vector(MISER_WEAKNESS_ELEMENT, 3);
    e = obj(elements) + MISER_WEAK_VECTOR_FIXED_WORDS;
    e[0] = live;
    e[1] = fresh(4);
    e[2] = FIX(5);
    for (t = 0; t < 4; t++) {
        tables[t] = weak_vector(kinds[t], 8);
        e = obj(tables[t]) + MISER_WEAK_VECTOR_FIXED_WORDS;
        for (p = 0; p < 4; p++) {
            e[2 * p] = p < 2 ? keep(fresh(10 * t + 2 * p)) : fresh(10 * t + 2 * p);
            e[2 * p + 1] = p % 2 == 0 ? keep(fresh(10 * t + 2 * p + 1)) : fresh(10 * t + 2 * p + 1);
        }
    }
    cycle = weak_vector(MISER_WEAKNESS_KEY, 2);
    key = fresh(99);
    e = obj(cycle) + MISER_WEAK_VECTOR_FIXED_WORDS;
    e[0] = key;
    e[1] = fresh(0);
    obj(e[1])[1] = key;
    collect();
    CHECK(e[0] == MISER_TOMBSTONE_MARKER && e[1] == MISER_TOMBSTONE_MARKER);

    CHECK(obj(p_live)[MISER_WEAK_POINTER_VALUE] == live && intact(live, 1));
    CHECK(obj(p_dead)[MISER_WEAK_POINTER_VALUE] == MISER_UNBOUND_MARKER);
    CHECK(obj(p_fixnum)[MISER_WEAK_POINTER_VALUE] == FIX(3));
    CHECK(obj(p_live)[MISER_WEAK_POINTER_LINK] == 0 && obj(p_dead)[MISER_WEAK_POINTER_LINK] == 0);
    e = obj(elements) + MISER_WEAK_VECTOR_FIXED_WORDS;
    CHECK(e[0] == live && e[1] == vm.nil && e[2] == FIX(5));
    CHECK(obj(elements)[MISER_WEAK_VECTOR_DEAD_COUNT] == FIX(1));
    for (t = 0; t < 4; t++) {
        int dead = 0;

        e = obj(tables[t]) + MISER_WEAK_VECTOR_FIXED_WORDS;
        for (p = 0; p < 4; p++) {
            if (survives[t][p]) {
                CHECK(intact(e[2 * p], 10 * t + 2 * p) && intact(e[2 * p + 1], 10 * t + 2 * p + 1));
            } else {
                CHECK(e[2 * p] == MISER_TOMBSTONE_MARKER && e[2 * p + 1] == MISER_TOMBSTONE_MARKER);
                dead++;
            }
        }
        CHECK(obj(tables[t])[MISER_WEAK_VECTOR_DEAD_COUNT] == FIX(dead));
    }
    CHECK(!(atomic_load(&th->pending) & PENDING_FINALIZERS));

    count = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 1));
    obj(count)[1] = FIX(0);
    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CONST, K(count)); I(STA, 0); I(LDA_FIXNUM, 0); I(STA, 1);
    I(SVREF, 0); I(ADD_FIXNUM, 1); I(SET_SVREF, 0, 1); I(RETURN);
    set_trap_handler(MISER_TRAP_FINALIZERS_PENDING, keep(asm_end(&a, 2)));
    asm_begin(&a);
    I(ENTRY_EXACT, 0); I(LDA_FIXNUM, 7); I(RETURN);
    seven = keep(asm_end(&a, 0));
    weak_pointer(fresh(5));
    collect();
    CHECK(atomic_load(&th->pending) & PENDING_FINALIZERS);
    CHECK_RESULT(call(seven, 0), FIX(7));
    CHECK_RESULT(call(seven, 0), FIX(7));
    CHECK(obj(count)[1] == FIX(1) && !(atomic_load(&th->pending) & PENDING_FINALIZERS));
    collect();
    CHECK(!(atomic_load(&th->pending) & PENDING_FINALIZERS));
    end();
    return 0;
}

/* A chain of two key-weak tables, the first mapping k1 to k2 and the
 * second k2 to v, lives exactly as long as k1, whichever table the
 * collector finds first. */
int test_weak_chain(void)
{
    int order;

    for (order = 0; order < 2; order++) {
        value first, second, *k1, *e1, *e2;

        boot(1 << 20);
        vm.heap.threshold = (size_t)-1;
        k1 = root();
        *k1 = fresh(1);
        if (order) {
            second = weak_vector(MISER_WEAKNESS_KEY, 2);
            first = weak_vector(MISER_WEAKNESS_KEY, 2);
        } else {
            first = weak_vector(MISER_WEAKNESS_KEY, 2);
            second = weak_vector(MISER_WEAKNESS_KEY, 2);
        }
        e1 = obj(first) + MISER_WEAK_VECTOR_FIXED_WORDS;
        e2 = obj(second) + MISER_WEAK_VECTOR_FIXED_WORDS;
        e1[0] = *k1;
        e1[1] = e2[0] = fresh(2);
        e2[1] = fresh(3);
        collect();
        CHECK(e1[0] == *k1 && intact(e1[1], 2) && e2[0] == e1[1] && intact(e2[1], 3));
        *k1 = vm.nil;
        collect();
        CHECK(e1[0] == MISER_TOMBSTONE_MARKER && e1[1] == MISER_TOMBSTONE_MARKER);
        CHECK(e2[0] == MISER_TOMBSTONE_MARKER && e2[1] == MISER_TOMBSTONE_MARKER);
    }
    end();
    return 0;
}

/* Collect the young objects alone, as allocation does while the heap may
 * still grow, and then allocate over what that freed. Return whether the
 * collection was a minor one. */
static int collect_young(void)
{
    unsigned long minor = vm.heap.minor_collections;
    int i;

    vm.heap.growth = (size_t)-1;
    gc_collect_due(th);
    vm.heap.threshold = (size_t)-1;
    for (i = 0; i < 8000; i++) {
        fresh(-1);
        make_cons(th, FIX(-1), FIX(-1));
    }
    return vm.heap.minor_collections == minor + 1;
}

/* Whether the last collection kept the object that fresh made for n. One
 * that it did not mark can look intact for a while, if a survivor shares
 * its line. */
static int kept(value v, int64_t n)
{
    return intact(v, n) && gc_is_live(v);
}

/* Whether the large object v is still allocated. One that is not may be
 * unmapped. */
static int large_allocated(value v)
{
    const struct large *l;

    for (l = vm.heap.large; l && (const value *)(l + 1) != obj(v); l = l->next) {
    }
    return l != 0;
}

/* A minor collection keeps the young objects that old ones were made to
 * refer to, whether the old object is a cons, a vector, a large vector
 * far from its start, a large string that gets a buffer, a structure
 * instance, a symbol, a value cell, or a weak table whose key lives, and
 * whether C or native code stored them. It frees the others: old weak
 * objects, large ones too, lose their references to them. The survivors
 * are old afterward, and outlive another minor collection with no store
 * to show for them. */
int test_minor_collection(void)
{
    enum { LATE = 6000 };
    static char text[2 * MISER_LARGE_OBJECT_BYTES];
    value cons, vector, other, instance, large, string, sym, cell, wp, table, weak, *e, *w, x;

    boot(1 << 20);
    vm.heap.threshold = (size_t)-1;
    cons = keep(make_cons(th, vm.nil, vm.nil));
    vector = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 300));
    /* These two start on cards of their own, so that a recorded store
     * into a neighbor cannot stand in for one into them that was missed. */
    other = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 300));
    instance = keep(alloc_object(th, MISER_WIDETAG_STRUCTURE_INSTANCE, 2));
    keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 100));
    large = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 8000));
    memset(text, 'a', sizeof text);
    string = keep(make_string(th, text, sizeof text));
    sym = symbol();
    cell = keep(alloc_object(th, MISER_WIDETAG_VALUE_CELL, 0));
    wp = weak_pointer(vm.nil);
    table = weak_vector(MISER_WEAKNESS_KEY, 4);
    e = obj(table) + MISER_WEAK_VECTOR_FIXED_WORDS;
    weak = weak_vector(MISER_WEAKNESS_ELEMENT, 8000);
    w = obj(weak) + MISER_WEAK_VECTOR_FIXED_WORDS;
    collect();

    store_cons(&obj(cons)[0], fresh(1));
    store_cons(&obj(cons)[1], make_cons(th, fresh(2), vm.nil));
    store(obj(vector), 1, fresh(3));
    store(obj(vector), 300, fresh(4));
    store(obj(other), 300, fresh(19));
    store(obj(instance), MISER_STRUCTURE_INSTANCE_FIXED_WORDS, fresh(20));
    store(obj(large), 1, fresh(5));
    store(obj(large), LATE, fresh(6));
    CHECK(vector_set(th, string, FIX(1), make_character(0x3BB)) == PRIM_OK);
    store(obj(sym), MISER_SYMBOL_VALUE, fresh(7));
    store(obj(cell), MISER_VALUE_CELL_VALUE, fresh(18));
    store(obj(wp), MISER_WEAK_POINTER_VALUE, fresh(8));
    store(obj(table), MISER_WEAK_VECTOR_FIXED_WORDS, car(cons));
    store(obj(table), MISER_WEAK_VECTOR_FIXED_WORDS + 1, fresh(9));
    store(obj(table), MISER_WEAK_VECTOR_FIXED_WORDS + 2, fresh(10));
    store(obj(table), MISER_WEAK_VECTOR_FIXED_WORDS + 3, fresh(11));
    store(obj(weak), MISER_WEAK_VECTOR_FIXED_WORDS + LATE, car(cons));
    store(obj(weak), MISER_WEAK_VECTOR_FIXED_WORDS + LATE + 1, fresh(12));
    CHECK(collect_young());
    CHECK(kept(car(cons), 1) && is_cons(cdr(cons)) && kept(car(cdr(cons)), 2));
    CHECK(kept(obj(vector)[1], 3) && kept(obj(vector)[300], 4));
    CHECK(kept(obj(other)[300], 19));
    CHECK(kept(obj(instance)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS], 20));
    CHECK(kept(obj(large)[1], 5) && kept(obj(large)[LATE], 6));
    CHECK(large_allocated(obj(string)[1]) && gc_is_live(obj(string)[1]));
    CHECK(vector_ref(th, string, FIX(1), &x) == PRIM_OK && x == make_character(0x3BB));
    CHECK(kept(obj(sym)[MISER_SYMBOL_VALUE], 7) && kept(obj(cell)[MISER_VALUE_CELL_VALUE], 18));
    CHECK(obj(wp)[MISER_WEAK_POINTER_VALUE] == MISER_UNBOUND_MARKER);
    CHECK(e[0] == car(cons) && kept(e[1], 9));
    CHECK(e[2] == MISER_TOMBSTONE_MARKER && e[3] == MISER_TOMBSTONE_MARKER);
    CHECK(w[LATE] == car(cons) && w[LATE + 1] == vm.nil);
    CHECK(collect_young());
    CHECK(kept(car(cons), 1) && kept(obj(large)[LATE], 6) && kept(e[1], 9));

#ifdef MISER_JIT
    /* Only the last iteration, which is native, stores. */
    {
        struct assembler a;
        int loop, skip;
        value f;

        asm_begin(&a);
        loop = asm_label(&a);
        skip = asm_label(&a);
        I(ENTRY_EXACT, 15);
        LABEL(loop);
        I(LDA_FIXNUM, 1); I(JUMP_IF_NOT_EQ, 0, skip);
        I(LDA_FIXNUM, 2); I(STA, 15); I(LDA, 6); I(SET_SVREF, 1, 15);
        I(LDA, 7); I(SET_SVREF, 2, 4);
        I(LDA, 8); I(SET_CAR, 3);
        I(LDA, 9); I(CELL_SET, 5);
        I(LDA, 10); I(STA_SPECIAL, K(sym));
        /* Far enough into the vector for another card than its own. */
        I(LDA_FIXNUM, 120); I(STA, 15); I(LDA, 13); I(SET_AREF1, 12, 15);
        I(LDA, 14); I(INSTANCE_SET, 11, 1);
        LABEL(skip);
        I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
        I(LDA_NIL); I(RETURN);
        f = asm_end(&a, 16);
        CHECK_RESULT(call(f, 15, FIX(1024), vector, large, cons, FIX(LATE + 1), cell, fresh(13),
                          fresh(14), fresh(15), fresh(16), fresh(17), instance, other, fresh(21),
                          fresh(22)),
                     vm.nil);
        CHECK(collect_young());
        CHECK(kept(obj(vector)[3], 13) && kept(obj(large)[LATE + 2], 14) && kept(car(cons), 15));
        CHECK(kept(obj(cell)[MISER_VALUE_CELL_VALUE], 16));
        CHECK(kept(obj(sym)[MISER_SYMBOL_VALUE], 17));
        CHECK(kept(obj(other)[121], 21));
        CHECK(kept(obj(instance)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + 1], 22));
    }
#endif
    end();
    return 0;
}

/* SWITCH-STACK to the stack in register 0, with the value in register
 * value and the mode in the accumulator. */
#define SWITCH(value) \
    I(STA, 4); I(MOVE, 0, 2); I(MOVE, value, 3); I(CALL_PRIM, MISER_PRIM_SWITCH_STACK, 2, 3)

/* A minor collection traces the stacks of a fiber suspended since the
 * last collection, though its stack object is old, and leaves alone one
 * that has stayed suspended, whose stacks hold nothing young. */
int test_minor_fibers(void)
{
    struct assembler a;
    value body, start, resume, stack;

    boot(1 << 20);
    vm.heap.threshold = (size_t)-1;
    /* With the main stack in register 0 and NIL in register 5: yield,
     * make a list, yield, and finish with the list. */
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA_NIL); I(STA, 5);
    I(LDA_NIL); SWITCH(5);
    I(LDA_FIXNUM, 7); I(STA, 1); I(LDA_NIL); I(CONS, 1); I(STA, 1);
    I(LDA_NIL); SWITCH(5);
    I(LDA_T); SWITCH(1);
    I(LDA_NIL); I(RETURN);
    body = asm_end(&a, 6);
    /* Make a stack for the body, start it with the main stack, and return
     * it once it yields. */
    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CONST, K(body)); I(STA, 2); I(LDA_NIL); I(STA, 3);
    I(CALL_PRIM, MISER_PRIM_MAKE_STACK, 2, 2); I(STA, 0); I(STA, 5);
    I(LDA_NIL); I(STA, 2);
    I(CALL_PRIM, MISER_PRIM_MAKE_STACK, 2, 2); I(STA, 1);
    I(LDA_FIXNUM, 0); SWITCH(1);
    I(LD_RETURN, 5);
    start = asm_end(&a, 6);
    /* Resume the stack in register 0 and return what it passes back. */
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA_NIL); I(STA, 5);
    I(LDA_FIXNUM, 0); SWITCH(5);
    I(RETURN);
    resume = asm_end(&a, 6);

    CHECK(call(start, 0) == VM_RETURNED && is_type(th->acc, MISER_WIDETAG_STACK));
    stack = keep(th->acc);
    collect();
    CHECK_RESULT(call(resume, 1, stack), vm.nil);
    CHECK(collect_young());
    CHECK(collect_young());
    CHECK(call(resume, 1, stack) == VM_RETURNED);
    CHECK(is_cons(th->acc) && car(th->acc) == FIX(7) && cdr(th->acc) == vm.nil);
    end();
    return 0;
}

#undef SWITCH

/* A heap has minor collections while what it allocates dies young, the
 * smallest heap too, and grows no more for them: not even when a survivor
 * in each line, which soon dies, leaves allocation nothing to use again. */
int test_minor_pacing(void)
{
    const size_t megabyte = (size_t)1 << 20;
    unsigned long collections, minor;
    size_t most = 0;
    value *l, *some;
    int64_t n;

    boot(1 << 20);
    l = root();
    some = root();
    for (n = 0; n < 400000; n++) {
        make_cons(th, FIX(n), vm.nil);
    }
    CHECK(vm.heap.collections >= 5 && vm.heap.minor_collections >= vm.heap.collections - 1);
    CHECK(heap_bytes() <= vm.heap.live + GC_MIN_GROWTH + megabyte);
    vm.heap.threshold = (size_t)-1;
    for (n = 0; n < 1000000; n++) {
        *l = make_cons(th, FIX(n), *l);
    }
    gc_collect(th);
    collections = vm.heap.collections;
    minor = vm.heap.minor_collections;
    CHECK(vm.heap.live >= 15 * megabyte && vm.heap.growth >= 7 * megabyte);
    for (n = 0; n < 4000000; n++) {
        make_cons(th, FIX(n), vm.nil);
    }
    CHECK(vm.heap.collections - collections >= 8);
    CHECK(vm.heap.minor_collections - minor == vm.heap.collections - collections);
    CHECK(heap_bytes() <= vm.heap.live + vm.heap.growth + 4 * megabyte);
    /* Eight conses fill a line. */
    for (n = 0; n < 4000000; n++) {
        if (n % 8) {
            make_cons(th, FIX(n), vm.nil);
        } else {
            *some = make_cons(th, FIX(n), n % 200000 ? *some : vm.nil);
        }
        if (n % 1024 == 0 && heap_bytes() > most) {
            most = heap_bytes();
        }
    }
    CHECK(most <= 2 * vm.heap.live + 6 * megabyte);
    for (n = 999999; is_cons(*l); *l = cdr(*l), n--) {
        CHECK(car(*l) == FIX(n));
    }
    CHECK(n == -1);
    end();
    return 0;
}

/* ROOM-STATISTICS counts live objects, ephemerons, weak references,
 * finalizers, large objects, headroom, and holes without collecting or
 * mutating the heap. */
int test_room_statistics(void)
{
    uint64_t base[ROOM_DETAILED_WORDS], a[ROOM_DETAILED_WORDS], b[ROOM_DETAILED_WORDS];
    size_t u8_base = MISER_ROOM_CENSUS_OFFSET + 4 * MISER_WIDETAG_U8_VECTOR;
    size_t sv_base = MISER_ROOM_CENSUS_OFFSET + 4 * MISER_WIDETAG_SIMPLE_VECTOR;
    size_t cons_base = MISER_ROOM_CENSUS_OFFSET;
    value *k1, *live_large, *live_cons, first, second, wp_live, wp_dead, dead_target, fin;
    value *e1, *e2;
    int i;

    boot(1 << 20);
    vm.heap.threshold = (size_t)-1;
    fin = symbol();
    gc_room_statistics(th, vm.t, base);
    k1 = root();
    live_large = root();
    live_cons = root();
    *k1 = fresh(1);
    *live_large = alloc_object(th, MISER_WIDETAG_U8_VECTOR, MISER_LARGE_OBJECT_BYTES);
    (void)alloc_object(th, MISER_WIDETAG_U8_VECTOR, MISER_LARGE_OBJECT_BYTES);
    *live_cons = make_cons(th, FIX(10), vm.nil);
    (void)make_cons(th, FIX(20), vm.nil);
    obj(fin)[MISER_SYMBOL_VALUE] = make_cons(th, vm.t, make_cons(th, vm.t, vm.nil));
    dead_target = fresh(99);
    wp_live = weak_pointer(*k1);
    wp_dead = weak_pointer(dead_target);
    first = weak_vector(MISER_WEAKNESS_KEY, 2);
    second = weak_vector(MISER_WEAKNESS_KEY, 2);
    e1 = obj(first) + MISER_WEAK_VECTOR_FIXED_WORDS;
    e2 = obj(second) + MISER_WEAK_VECTOR_FIXED_WORDS;
    e1[0] = *k1;
    e1[1] = e2[0] = fresh(2);
    e2[1] = fresh(3);

    vm.heap.threshold = vm.heap.allocated + 128;
    gc_room_statistics(th, fin, a);
    CHECK(vm.heap.collections == base[6]);
    CHECK(a[3] == 128 && a[25] > 0);
    vm.heap.threshold = vm.heap.allocated;
    gc_room_statistics(th, vm.nil, b);
    CHECK(b[3] == 0);
    vm.heap.threshold = (size_t)-1;

    CHECK(a[51] == 2 && a[52] == 1);
    CHECK(a[23] == base[23] + 2 && a[56] == base[56] + 1);
    CHECK(a[u8_base] == base[u8_base] + 1);
    CHECK(a[cons_base] == base[cons_base] + 3 &&
          a[cons_base + 1] == base[cons_base + 1] + 6 * WORD_BYTES);
    CHECK(a[sv_base] == base[sv_base] + 3);
    /* wp_dead is pending clearance, not yet broken. */
    CHECK(a[59] == 1 && a[60] == 0 && a[61] == 1);
    CHECK(a[62] == 2 && a[63] == 0 && a[64] == 0);
    CHECK(a[54] * LINE_BYTES >= a[55]);
    /* Neither weak pointers nor weak vectors were cleared or linked. */
    CHECK(obj(wp_live)[MISER_WEAK_POINTER_VALUE] == *k1);
    CHECK(obj(wp_dead)[MISER_WEAK_POINTER_VALUE] == dead_target);
    CHECK(obj(first)[MISER_WEAK_VECTOR_LINK] == 0);
    CHECK(e1[0] == *k1 && intact(e2[1], 3));

    /* Dropping k1 makes k1, k2, and v3 unreachable before any GC runs. */
    *k1 = vm.nil;
    gc_room_statistics(th, fin, b);
    CHECK(vm.heap.collections == base[6]);
    CHECK(b[sv_base] + 3 == a[sv_base]);
    CHECK(b[59] == 0 && b[60] == 0 && b[61] == 2);
    CHECK(b[63] == 0 && b[64] == 2);
    CHECK(e1[0] != MISER_TOMBSTONE_MARKER && e2[0] != MISER_TOMBSTONE_MARKER);

    /* Alternate live and dead runs to produce holes on collection. */
    for (i = 0; i < 40; i++) {
        value v = alloc_object(th, MISER_WIDETAG_U8_VECTOR, 160);

        if (i % 2 == 0) {
            *live_cons = make_cons(th, v, *live_cons);
        }
    }
    collect();
    gc_room_statistics(th, fin, b);
    CHECK(b[6] == base[6] + 1);
    CHECK(b[23] == 1 && b[56] == 1);
    CHECK(b[59] == 0 && b[60] == 2 && b[61] == 0);
    CHECK(b[63] == 2 && b[64] == 0);
    CHECK(b[26] > 0 || b[27] > 0);
    end();
    return 0;
}

/* Calls. */

#define ITERATIONS 10000000

/* Run each loop n times to catch tail calls that grow the stack. */
static int tail_loops(long n)
{
    struct assembler a;
    value f, g, other, closure, args[21];
    value *p;
    int done, i;

    /* Self calls that permute their arguments:
     * (defun f (a b n) (if (= n 0) (values a b) (f b a (- n 1)))) */
    f = symbol();
    asm_begin(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 3);
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 2, done);
    I(MOVE, 1, 6); I(MOVE, 0, 7);
    I(LDA, 2); I(ADD_FIXNUM, -1); I(STA, 8);
    I(TAIL_CALL_GLOBAL, K(f), 6, 3);
    LABEL(done);
    I(VALUES, 0, 2); I(RETURN_MV);
    defun(f, asm_end(&a, 9));
    CHECK_RESULT(call(f, 3, FIX(1), vm.t, FIX(n + 1)), vm.t);
    CHECK(th->mv_count == 2 && th->mv_buf[0] == FIX(1));

    /* Mutual recursion into a larger frame: f, with 5 registers, calls
     * g, with 40, which calls f; f finally returns no values. */
    f = symbol();
    g = symbol();
    asm_begin(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, done);
    I(LDA, 0); I(ADD_FIXNUM, -1); I(STA, 4);
    I(TAIL_CALL_GLOBAL, K(g), 4, 1);
    LABEL(done);
    I(VALUES, 0, 0); I(RETURN_MV);
    defun(f, asm_end(&a, 5));
    asm_begin(&a);
    I(ENTRY_EXACT, 1);
    I(MOVE, 0, 39);
    I(TAIL_CALL_GLOBAL, K(f), 39, 1);
    defun(g, asm_end(&a, 40));
    CHECK_RESULT(call(f, 1, FIX(n)), vm.nil);
    CHECK(th->mv_count == 0);

    /* A closure over 2 that calls a global function that calls it:
     * (lambda (self n acc) (if (= n 0) acc (g self (- n 2) (+ acc 2)))),
     * and (defun g (self n acc) (funcall self self n acc)). */
    g = symbol();
    asm_begin(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 3);
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 1, done);
    I(MOVE, 0, 6);
    I(LDA_CLOSED, 0); I(SUB, 1); I(STA, 7);
    I(LDA_CLOSED, 0); I(ADD, 2); I(STA, 8);
    I(TAIL_CALL_GLOBAL, K(g), 6, 3);
    LABEL(done);
    I(LDA, 2); I(RETURN);
    f = asm_end(&a, 9);
    p = alloc_raw(th, 3, make_header(MISER_WIDETAG_CLOSURE, 0, 1));
    p[MISER_CLOSURE_TEMPLATE] = f;
    p[MISER_CLOSURE_FIXED_WORDS] = FIX(2);
    closure = keep(tag_pointer(p, MISER_FUNCTION_LOWTAG));
    asm_begin(&a);
    I(ENTRY_EXACT, 3);
    I(MOVE, 0, 6); I(MOVE, 1, 7); I(MOVE, 2, 8);
    I(TAIL_CALL, 0, 6, 3);
    defun(g, asm_end(&a, 9));
    CHECK_RESULT(call(closure, 3, closure, FIX(2 * n), FIX(0)), FIX(2 * n));

    /* APPLY: (defun f (n) (if (= n 0) t (apply #'f (list (- n 1))))) */
    f = symbol();
    asm_begin(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, done);
    I(LDA, 0); I(ADD_FIXNUM, -1); I(STA, 1);
    I(LDA_NIL); I(CONS, 1); I(STA, 5);
    I(LDA_FUNCTION, K(f)); I(STA, 1);
    I(TAIL_APPLY, 1, 5, 1);
    LABEL(done);
    I(LDA_T); I(RETURN);
    defun(f, asm_end(&a, 6));
    CHECK_RESULT(call(f, 1, FIX(n)), vm.t);

    /* APPLY into &rest, with twenty more arguments:
     * (defun g (n &rest r) (if (= n 0) r (apply #'g (- n 1) r))) */
    g = symbol();
    asm_begin(&a);
    done = asm_label(&a);
    I(ENTRY, K(descriptor(1, 0, 1, 0, 0, 0)));
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, done);
    I(LDA, 0); I(ADD_FIXNUM, -1); I(STA, 5);
    I(MOVE, 1, 6);
    I(LDA_FUNCTION, K(g)); I(STA, 0);
    I(TAIL_APPLY, 0, 5, 2);
    LABEL(done);
    I(LDA, 1); I(RETURN);
    defun(g, asm_end(&a, 7));
    for (i = 0; i < 21; i++) {
        args[i] = FIX(i - 1);
    }
    args[0] = FIX(n / 10);
    CHECK(vm_call(th, g, 21, args) == VM_RETURNED && list_equal(th->acc, 20, args + 1));

    /* &optional and &key:
     * (defun f (n &optional (step 1) &key (other 5))
     *   (if (= n 0) other (f (- n step) step :other n))) */
    f = symbol();
    other = symbol();
    asm_begin(&a);
    done = asm_label(&a);
    I(ENTRY, K(descriptor(1, 1, 0, 1, 0, 3, FIX(1), other, FIX(5))));
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, done);
    I(LDA, 1); I(SUB, 0); I(STA, 6);
    I(MOVE, 1, 7);
    I(LDA_CONST, K(other)); I(STA, 8);
    I(MOVE, 0, 9);
    I(TAIL_CALL_GLOBAL, K(f), 6, 4);
    LABEL(done);
    I(LDA, 2); I(RETURN);
    defun(f, asm_end(&a, 10));
    CHECK_RESULT(call(f, 1, FIX(n)), FIX(1));
    CHECK_RESULT(call(f, 2, FIX(n), FIX(2)), FIX(2));
    CHECK_RESULT(call(f, 1, FIX(0)), FIX(5));

    /* (defun f (n) (if (= n 0) t (multiple-value-call #'f (- n 1)))) */
    f = symbol();
    asm_begin(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, done);
    I(LDA_FUNCTION, K(f)); I(STA, 1);
    I(LDA, 0); I(ADD_FIXNUM, -1); I(STA, 2);
    I(VALUES, 2, 1);
    I(TAIL_MV_CALL, 1, 6, 0);
    LABEL(done);
    I(LDA_T); I(RETURN);
    defun(f, asm_end(&a, 7));
    CHECK_RESULT(call(f, 1, FIX(n)), vm.t);
    return 0;
}

/* Each loop runs ten million times on a 64 KB register stack, which a
 * tail call that did not reuse its frame would overflow. Then they run
 * again collecting at every allocation, including the &rest lists that
 * ENTRY conses right after a tail call moves the arguments. */
int test_tail_calls(void)
{
    boot(64 * 1024);
    CHECK(tail_loops(ITERATIONS) == 0);
    vm.heap.stress = 1;
    heap_reset_regions(th);
    CHECK(tail_loops(20000) == 0 && vm.heap.collections > 40000);
    end();
    return 0;
}

/* A template that, closed over an exit point, exits to it with n. */
static value exit_with(int n)
{
    struct assembler a;

    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CLOSED, 0); I(STA, 0);
    I(LDA_FIXNUM, n); I(STA, 1); I(VALUES, 1, 1);
    I(EXIT_TO, 0);
    return asm_end(&a, 2);
}

/* What must not be a tail call: a call inside a special binding, and
 * nonlocal exits through unwind-protect cleanups, which continue or
 * replace the pending exit, and through exit points captured by
 * closures. Registers of a frame above the end of a callee's frame, which
 * collections did not scan while the callee ran, are NIL once the callee
 * returns or an exit from it lands in the frame. */
int test_non_tail_calls(void)
{
    struct assembler a;
    value x, f, g, a_tag, b_tag, exit_42;
    int done, clean, land_a, land_b, tag, replace, land;

    boot(1 << 20);
    exit_on_traps();
    x = symbol();
    obj(x)[MISER_SYMBOL_VALUE] = FIX(-1);

    /* (defun f (n) (let ((*x* n)) (if (= n 0) 0 (+ (f (- n 1)) *x*)))) */
    f = symbol();
    asm_begin(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA, 0); I(BIND, K(x));
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, done);
    I(LDA, 0); I(ADD_FIXNUM, -1); I(STA, 4);
    I(CALL_GLOBAL, K(f), 4, 1);
    I(STA, 1); I(LDA_SPECIAL, K(x)); I(ADD, 1);
    LABEL(done);
    I(UNBIND, 1); I(RETURN);
    defun(f, asm_end(&a, 5));
    CHECK_RESULT(call(f, 1, FIX(1000)), FIX(500500));
    CHECK(obj(x)[MISER_SYMBOL_VALUE] == FIX(-1) && th->bsp == th->binds.base);

    /* (let ((*x* 7)) (set '*x* 8) (+ (symbol-value '*x*) *x*)): a binding
     * is the thread's, which SET and SYMBOL-VALUE reach, and the global
     * value stays. With no thread-local index left, BIND traps. */
    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CONST, K(x)); I(STA, 0); I(LDA_FIXNUM, 7); I(BIND, K(x));
    I(LDA_FIXNUM, 8); I(STA, 1); I(CALL_PRIM, MISER_PRIM_SET_SYMBOL_VALUE, 0, 2);
    I(CALL_PRIM, MISER_PRIM_SYMBOL_VALUE, 0, 1); I(STA, 2); I(LDA_SPECIAL, K(x)); I(ADD, 2);
    I(UNBIND, 1); I(RETURN);
    CHECK_RESULT(call(asm_end(&a, 3), 0), FIX(16));
    CHECK(obj(x)[MISER_SYMBOL_VALUE] == FIX(-1) && tls_index(x) != 0);
    {
        unsigned saved_tls = vm.tls_count;

        vm.tls_count = MISER_TLS_INDEX_LIMIT - 1;
        g = symbol();
        asm_begin(&a);
        I(ENTRY_EXACT, 0); I(LDA_NIL); I(BIND, K(g)); I(UNBIND, 1); I(RETURN);
        CHECK(call(asm_end(&a, 0), 0) == 100 + MISER_TRAP_SPECIAL_VARIABLES_EXHAUSTED);
        CHECK(tls_index(g) == 0);
        vm.tls_count = saved_tls;
    }
    thread_reset(th);

    /* (catch 'b (catch 'a (unwind-protect (throw 'a (values 1 2 3))
     *                       (setq *x* 9) [(throw 'b 2)])))
     * Each catch's landing code removes it, as the compiler emits it. */
    a_tag = symbol();
    b_tag = symbol();
    for (replace = 0; replace < 2; replace++) {
        asm_begin(&a);
        land_a = asm_label(&a);
        land_b = asm_label(&a);
        clean = asm_label(&a);
        I(ENTRY_EXACT, 0);
        I(LDA_CONST, K(b_tag)); I(STA, 0); I(CATCH, 0, land_b);
        I(LDA_CONST, K(a_tag)); I(STA, 1); I(CATCH, 1, land_a);
        I(PROTECT, 2, clean);
        I(LDA_FIXNUM, 1); I(STA, 3); I(LDA_FIXNUM, 2); I(STA, 4); I(LDA_FIXNUM, 3); I(STA, 5);
        I(VALUES, 3, 3); I(THROW, 1);
        LABEL(clean);
        I(LDA_FIXNUM, 9); I(STA_SPECIAL, K(x));
        if (replace) {
            I(LDA_FIXNUM, 2); I(STA, 3); I(VALUES, 3, 1); I(THROW, 0);
        }
        I(CLEANUP_END, 2);
        LABEL(land_a);
        I(UNCATCH);
        LABEL(land_b);
        I(UNCATCH); I(MV_LIST); I(RETURN);
        f = asm_end(&a, 6);
        if (replace) {
            CHECK_LIST(call(f, 0), FIX(2));
        } else {
            CHECK_LIST(call(f, 0), FIX(1), FIX(2), FIX(3));
        }
        CHECK(obj(x)[MISER_SYMBOL_VALUE] == FIX(9) && th->csp == th->ctl.base);
    }

    /* (block nil (let ((*x* 5)) (g (lambda () (return 42)))) 99), where
     * (defun g (f) (funcall f)): the closure exits from two frames down,
     * undoing the binding. */
    exit_42 = exit_with(42);
    g = symbol();
    asm_begin(&a);
    I(ENTRY_EXACT, 1);
    I(CALL, 0, 4, 0); I(RETURN);
    defun(g, asm_end(&a, 4));
    asm_begin(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(EXIT_POINT, 0, done);
    I(LDA_FIXNUM, 5); I(BIND, K(x));
    I(MAKE_CLOSURE, K(exit_42), 0, 1); I(STA, 4);
    I(CALL_GLOBAL, K(g), 4, 1);
    I(UNBIND, 1);
    I(LDA_FIXNUM, 99);
    LABEL(done);
    I(EXIT_POINT_END, 0); I(RETURN);
    CHECK_RESULT(call(asm_end(&a, 5), 0), FIX(42));
    CHECK(obj(x)[MISER_SYMBOL_VALUE] == FIX(9) && th->bsp == th->binds.base);
    CHECK(th->csp == th->ctl.base);

    /* (let ((n 0)) (tagbody a (incf n) (when (< n 3) (funcall (lambda () (go a))))) n):
     * the exit point stays established after a GO lands, so the next GO
     * through it works. */
    f = exit_with(0);
    asm_begin(&a);
    tag = asm_label(&a);
    land_a = asm_label(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_FIXNUM, 0); I(STA, 1); I(STA, 3);
    I(EXIT_POINT, 0, land_a);
    LABEL(tag);
    I(LDA, 1); I(ADD_FIXNUM, 1); I(STA, 1);
    I(LDA_FIXNUM, 3); I(LESS, 1); I(JUMP_IF_NIL, done);
    I(MAKE_CLOSURE, K(f), 0, 1); I(STA, 2);
    I(CALL, 2, 7, 0);
    LABEL(land_a);
    /* A GO lands with its tag's index, 0 for tag a, in acc. */
    I(JUMP_IF_EQ, 3, tag);
    LABEL(done);
    I(EXIT_POINT_END, 0);
    I(LDA, 1); I(RETURN);
    CHECK_RESULT(call(asm_end(&a, 7), 0), FIX(3));
    CHECK(th->csp == th->ctl.base);

    /* A closure that escapes its block cannot exit to it. */
    asm_begin(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(EXIT_POINT, 0, done);
    I(MAKE_CLOSURE, K(exit_42), 0, 1);
    LABEL(done);
    I(EXIT_POINT_END, 0); I(RETURN);
    CHECK(call(asm_end(&a, 1), 0) == VM_RETURNED && is_function(th->acc));
    CHECK(call(th->acc, 0) == 100 + MISER_TRAP_INVALID_EXIT);

    /* (lambda () (f)) and (lambda (tag) (throw tag 2)), in frames of 1
     * register, called at register 6 of a frame of 10 whose register 8
     * holds 1, and returned from or thrown out of. */
    asm_begin(&a);
    I(ENTRY_EXACT, 0); I(LDA_NIL); I(RETURN);
    f = asm_end(&a, 1);
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA_FIXNUM, 2); I(THROW, 0); I(RETURN);
    g = asm_end(&a, 1);
    a_tag = symbol();
    asm_begin(&a);
    land = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_FIXNUM, 1); I(STA, 8);
    I(LDA_CONST, K(f)); I(STA, 0); I(CALL, 0, 6, 0);
    I(LDA, 8); I(STA, 9);
    I(LDA_FIXNUM, 1); I(STA, 8);
    I(LDA_CONST, K(a_tag)); I(STA, 1); I(CATCH, 1, land);
    I(LDA_CONST, K(g)); I(STA, 0); I(LDA, 1); I(STA, 6); I(CALL, 0, 6, 1);
    LABEL(land);
    I(UNCATCH); I(LDA, 8); I(STA, 2); I(LDA, 9); I(CONS, 2); I(RETURN);
    CHECK_RESULT(call(asm_end(&a, 10), 0), th->acc);
    CHECK(is_cons(th->acc) && car(th->acc) == vm.nil && cdr(th->acc) == vm.nil);

    /* A caller frame spanning > 2 * STACK_STEP above a small callee's sp
     * keeps its committed stack across a trimming GC, on return and throw. */
    asm_begin(&a);
    I(ENTRY_EXACT, 0); I(LDA_T); I(STA_0); I(CALL_PRIM, MISER_PRIM_GC, 0, 1); I(RETURN);
    f = asm_end(&a, 1);
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA_T); I(STA_1); I(CALL_PRIM, MISER_PRIM_GC, 1, 1);
    I(LDA_FIXNUM, 7); I(STA_1); I(VALUES, 1, 1); I(THROW, 0); I(RETURN);
    g = asm_end(&a, 2);
    asm_begin(&a);
    land = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_FIXNUM, 42); I(STA_W, 19999);
    I(LDA_CONST, K(f)); I(STA_0); I(CALL, 0, 4, 0);
    I(LDA_W, 19999); I(STA_2);
    I(LDA_FIXNUM, 99); I(STA_W, 19999);
    I(LDA_CONST, K(a_tag)); I(STA_1); I(CATCH, 1, land);
    I(LDA_CONST, K(g)); I(STA_0); I(LDA, 1); I(STA, 7); I(CALL, 0, 7, 1);
    LABEL(land);
    I(UNCATCH); I(STA_3); I(LDA_W, 19999); I(CONS, 3); I(CONS, 2); I(RETURN);
    CHECK(call(asm_end(&a, 20000), 0) == VM_RETURNED && is_cons(th->acc));
    CHECK(car(th->acc) == vm.nil && car(cdr(th->acc)) == FIX(7) && cdr(cdr(th->acc)) == vm.nil);
    end();
    return 0;
}

/* A function of no arguments that returns n values, 10, 11, .... */
static value returner(int n)
{
    struct assembler a;
    int i;

    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    for (i = 0; i < n; i++) {
        I(LDA_FIXNUM, 10 + i); I(STA, i);
    }
    if (n == 1) {
        I(RETURN);
    } else {
        I(VALUES, 0, n); I(RETURN_MV);
    }
    return asm_end(&a, 3);
}

/* Zero, one, and several values through calls, tail calls, throws,
 * MULTIPLE-VALUE-CALL, VALUES-LIST, and MULTIPLE-VALUE-BIND. Only
 * RETURN, RETURN-MV, VALUES, VALUES-LIST, and landing from a nonlocal
 * exit set the values, so they survive other instructions and the
 * traps at safepoints. */
int test_values(void)
{
    struct assembler a;
    value via_call, via_tail, via_throw, g, tag, x, count, ctrl_c, handler, list;
    int n, land, forward, back, done, unused;

    boot(1 << 20);
    exit_on_traps();
    tag = symbol();
    /* (multiple-value-list (funcall f)) */
    asm_begin(&a);
    I(ENTRY_EXACT, 1);
    I(CALL, 0, 4, 0); I(MV_LIST); I(RETURN);
    via_call = asm_end(&a, 4);
    /* (multiple-value-list (g f)), where (defun g (f) (funcall f)) */
    g = symbol();
    asm_begin(&a);
    I(ENTRY_EXACT, 1);
    I(TAIL_CALL, 0, 3, 0);
    defun(g, asm_end(&a, 3));
    asm_begin(&a);
    I(ENTRY_EXACT, 1);
    I(MOVE, 0, 4); I(CALL_GLOBAL, K(g), 4, 1);
    I(MV_LIST); I(RETURN);
    via_tail = asm_end(&a, 5);
    /* (multiple-value-list (catch 'tag (throw 'tag (funcall f)))) */
    asm_begin(&a);
    land = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_CONST, K(tag)); I(STA, 1); I(CATCH, 1, land);
    I(CALL, 0, 5, 0); I(THROW, 1);
    LABEL(land);
    I(UNCATCH); I(MV_LIST); I(RETURN);
    via_throw = asm_end(&a, 5);
    for (n = 0; n <= 3; n += n ? 2 : 1) {
        value f = returner(n), v[3] = {FIX(10), FIX(11), FIX(12)};

        CHECK(call(via_call, 1, f) == VM_RETURNED && list_equal(th->acc, n, v));
        CHECK(call(via_tail, 1, f) == VM_RETURNED && list_equal(th->acc, n, v));
        CHECK(call(via_throw, 1, f) == VM_RETURNED && list_equal(th->acc, n, v));
        CHECK(call(f, 0) == VM_RETURNED && th->mv_count == (unsigned)n);
        CHECK(th->csp == th->ctl.base);
    }

    /* (multiple-value-bind (a b c d e)
     *     (values-list (multiple-value-call #'list 1 (values 10 11 12)))
     *   (list a d e)) */
    asm_begin(&a);
    I(ENTRY, K(descriptor(0, 0, 1, 0, 0, 0)));
    I(LDA, 0); I(RETURN);
    list = asm_end(&a, 1);
    g = returner(3);
    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CONST, K(list)); I(STA, 0);
    I(LDA_FIXNUM, 1); I(STA, 4);
    I(LDA_CONST, K(g)); I(STA, 1); I(CALL, 1, 8, 0);
    I(MV_CALL, 0, 4, 1);
    I(VALUES_LIST);
    I(MV_BIND, 0, 5);
    I(LDA_NIL); I(CONS, 4); I(CONS, 3); I(CONS, 0); I(RETURN);
    CHECK_LIST(call(asm_end(&a, 8), 0), FIX(1), FIX(12), vm.nil);

    /* VALUES-LIST makes the elements of a list one shorter than
     * MULTIPLE-VALUES-LIMIT the values, and traps TOO-MANY-VALUES, whose
     * handler here returns TAG, for a list as long as the limit. */
    {
        value *l = root();
        int i;

        asm_begin(&a);
        I(ENTRY_EXACT, 1); I(LDA_CONST, K(tag)); I(RETURN);
        set_trap_handler(MISER_TRAP_TOO_MANY_VALUES, asm_end(&a, 1));
        asm_begin(&a);
        I(ENTRY_EXACT, 1); I(LDA, 0); I(VALUES_LIST); I(RETURN_MV);
        g = asm_end(&a, 1);
        *l = vm.nil;
        for (i = MISER_MULTIPLE_VALUES_LIMIT - 2; i >= 0; i--) {
            *l = make_cons(th, FIX(i), *l);
        }
        CHECK(call(g, 1, *l) == VM_RETURNED && th->acc == FIX(0) &&
              th->mv_count == MISER_MULTIPLE_VALUES_LIMIT - 1 &&
              th->mv_buf[MISER_MULTIPLE_VALUES_LIMIT - 3] == FIX(MISER_MULTIPLE_VALUES_LIMIT - 2));
        *l = make_cons(th, FIX(-1), *l);
        CHECK_RESULT(call(g, 1, *l), tag);
    }

    /* The values of (values 1 2 3) survive STA, MOVE, jumps, the ends of
     * a binding, catch, unwind-protect with an empty cleanup, and block,
     * and the traps for an interrupt, taken at entry, and for finalizers,
     * taken at the backward jump, whose handlers count how often they
     * run. The interrupt's handler keeps its argument in CTRL-C. */
    x = symbol();
    count = symbol();
    ctrl_c = symbol();
    obj(count)[MISER_SYMBOL_VALUE] = FIX(0);
    obj(ctrl_c)[MISER_SYMBOL_VALUE] = FIX(0);
    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_SPECIAL, K(count)); I(ADD_FIXNUM, 1); I(STA_SPECIAL, K(count));
    I(RETURN);
    handler = asm_end(&a, 0);
    set_trap_handler(MISER_TRAP_FINALIZERS_PENDING, handler);
    asm_begin(&a);
    I(ENTRY_EXACT, 1);
    I(LDA, 0); I(STA_SPECIAL, K(ctrl_c));
    I(LDA_SPECIAL, K(count)); I(ADD_FIXNUM, 1); I(STA_SPECIAL, K(count));
    I(RETURN);
    set_trap_handler(MISER_TRAP_INTERRUPT, asm_end(&a, 1));
    asm_begin(&a);
    forward = asm_label(&a);
    back = asm_label(&a);
    done = asm_label(&a);
    unused = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_FIXNUM, 5); I(BIND, K(x));
    I(LDA_CONST, K(tag)); I(STA, 6); I(CATCH, 6, unused);
    I(PROTECT, 7, unused);
    I(EXIT_POINT, 8, unused);
    I(LDA_FIXNUM, 1); I(STA, 0); I(LDA_FIXNUM, 2); I(STA, 1); I(LDA_FIXNUM, 3); I(STA, 2);
    I(VALUES, 0, 3);
    I(STA, 9); I(MOVE, 0, 10);
    I(JUMP, forward);
    LABEL(back);
    I(JUMP, done);
    LABEL(forward);
    I(JUMP_W, back);
    LABEL(done);
    I(EXIT_POINT_END, 8); I(UNPROTECT); I(CLEANUP_END, 7); I(UNCATCH); I(UNBIND, 1);
    I(MV_LIST); I(RETURN);
    LABEL(unused);
    I(RETURN);
    atomic_store(&th->pending, PENDING_INTERRUPT | PENDING_FINALIZERS);
    CHECK_LIST(call(asm_end(&a, 11), 0), FIX(1), FIX(2), FIX(3));
    CHECK(obj(count)[MISER_SYMBOL_VALUE] == FIX(2) && atomic_load(&th->pending) == 0);
    CHECK(obj(ctrl_c)[MISER_SYMBOL_VALUE] == vm.nil);
    CHECK(th->csp == th->ctl.base && th->bsp == th->binds.base);
    /* With no values, a safepoint keeps acc, here 42 from before the call
     * to a function that returns acc unchanged. The interrupt comes from
     * Ctrl-C. */
    asm_begin(&a);
    I(ENTRY_EXACT, 0); I(RETURN);
    g = asm_end(&a, 0);
    th->acc = FIX(42);
    th->mv_count = 0;
    atomic_store(&th->pending, PENDING_INTERRUPT | PENDING_CTRL_C);
    CHECK_RESULT(call(g, 0), FIX(42));
    CHECK(obj(count)[MISER_SYMBOL_VALUE] == FIX(3) && atomic_load(&th->pending) == 0);
    CHECK(obj(ctrl_c)[MISER_SYMBOL_VALUE] == vm.t);
    /* With room for the safepoint's frame but not the handler's, the
     * interrupt waits behind CONTROL-STACK-EXHAUSTED, whose trap opens
     * the reserve zone, until the next safepoint, at the entry of that
     * trap's handler; both handlers run. */
    set_trap_handler(MISER_TRAP_CONTROL_STACK_EXHAUSTED, handler);
    th->regs.limit = th->regs.fast = th->sp + MISER_FRAME_HEADER_WORDS + 6;
    atomic_store(&th->pending, PENDING_INTERRUPT);
    CHECK_RESULT(call(g, 0), FIX(42));
    CHECK(obj(count)[MISER_SYMBOL_VALUE] == FIX(5) && atomic_load(&th->pending) == 0);
    CHECK(obj(ctrl_c)[MISER_SYMBOL_VALUE] == vm.nil);
    end();
    return 0;
}

/* Assemble a push of acc onto the list in register 0, through register 1. */
static void push_acc(struct assembler *a)
{
    asm_op(a, STA, 1);
    asm_op(a, LDA, 0);
    asm_op(a, CONS, 1);
    asm_op(a, STA, 0);
}

/* Assemble a backward jump, which is a safepoint. */
static void backward_jump(struct assembler *a)
{
    int forward = asm_label(a), back = asm_label(a), done = asm_label(a);

    asm_op(a, JUMP, forward);
    a->labels[back] = (long)a->length;
    asm_op(a, JUMP, done);
    a->labels[forward] = (long)a->length;
    asm_op(a, JUMP, back);
    a->labels[done] = (long)a->length;
}

/* The cleanup depth counts the cleanups running, whether entered
 * normally or by an exit, and nested; an exit restores it, also out of a
 * cleanup. An interrupt that a cleanup raises waits through its
 * safepoints and a PARK, until the CLEANUP-END that makes the depth 0,
 * which takes it before it continues a pending exit, or until
 * SET-CLEANUP-DEPTH makes the depth 0. The interrupt's handler counts
 * how often it runs, and register 0 logs depths and counts, most recent
 * first. */
int test_cleanup_depth(void)
{
    struct assembler a;
    value count, tag, tag2, word;
    int kc, clean, inner, land, land2;

    boot(1 << 20);
    exit_on_traps();
    count = symbol();
    obj(count)[MISER_SYMBOL_VALUE] = FIX(0);
    asm_begin(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_SPECIAL, K(count)); I(ADD_FIXNUM, 1); I(STA_SPECIAL, K(count));
    I(RETURN);
    set_trap_handler(MISER_TRAP_INTERRUPT, asm_end(&a, 1));

    /* (unwind-protect (log depth)
     *   (interrupt-thread self) safepoint (log count)
     *   (unwind-protect nil (log depth))
     *   (log depth))
     * (log count) (log depth) */
    asm_begin(&a);
    kc = K(count);
    clean = asm_label(&a);
    inner = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_NIL); I(STA, 0);
    I(PROTECT, 2, clean);
    I(CALL_PRIM, MISER_PRIM_CLEANUP_DEPTH, 0, 0); push_acc(&a);
    I(UNPROTECT); I(LDA_NIL); I(STA, 2);
    LABEL(clean);
    I(CALL_PRIM, MISER_PRIM_CURRENT_THREAD, 0, 0); I(STA, 4);
    I(CALL_PRIM, MISER_PRIM_INTERRUPT_THREAD, 4, 1);
    backward_jump(&a);
    I(LDA_SPECIAL, kc); push_acc(&a);
    I(PROTECT, 3, inner);
    I(UNPROTECT); I(LDA_NIL); I(STA, 3);
    LABEL(inner);
    I(CALL_PRIM, MISER_PRIM_CLEANUP_DEPTH, 0, 0); push_acc(&a);
    I(CLEANUP_END, 3);
    I(CALL_PRIM, MISER_PRIM_CLEANUP_DEPTH, 0, 0); push_acc(&a);
    I(CLEANUP_END, 2);
    I(LDA_SPECIAL, kc); push_acc(&a);
    I(CALL_PRIM, MISER_PRIM_CLEANUP_DEPTH, 0, 0); push_acc(&a);
    I(LDA, 0); I(RETURN);
    CHECK_LIST(call(asm_end(&a, 5), 0), FIX(0), FIX(1), FIX(1), FIX(2), FIX(0), FIX(0));

    /* (catch 'tag (unwind-protect (throw 'tag (values 1 2))
     *               (interrupt-thread self) safepoint (log count) (log depth)))
     * (log count) (log depth) (log the values) */
    tag = symbol();
    asm_begin(&a);
    kc = K(count);
    land = asm_label(&a);
    clean = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_NIL); I(STA, 0);
    I(LDA_CONST, K(tag)); I(STA, 5); I(CATCH, 5, land);
    I(PROTECT, 2, clean);
    I(LDA_FIXNUM, 1); I(STA, 6); I(LDA_FIXNUM, 2); I(STA, 7); I(VALUES, 6, 2); I(THROW, 5);
    LABEL(clean);
    I(CALL_PRIM, MISER_PRIM_CURRENT_THREAD, 0, 0); I(STA, 4);
    I(CALL_PRIM, MISER_PRIM_INTERRUPT_THREAD, 4, 1);
    backward_jump(&a);
    I(LDA_SPECIAL, kc); push_acc(&a);
    I(CALL_PRIM, MISER_PRIM_CLEANUP_DEPTH, 0, 0); push_acc(&a);
    I(CLEANUP_END, 2);
    LABEL(land);
    I(UNCATCH); I(MV_BIND, 6, 2);
    I(LDA_SPECIAL, kc); push_acc(&a);
    I(CALL_PRIM, MISER_PRIM_CLEANUP_DEPTH, 0, 0); push_acc(&a);
    I(LDA, 6); push_acc(&a);
    I(LDA, 7); push_acc(&a);
    I(LDA, 0); I(RETURN);
    CHECK_LIST(call(asm_end(&a, 8), 0), FIX(2), FIX(1), FIX(0), FIX(2), FIX(1), FIX(1));

    /* (catch 'tag (unwind-protect nil
     *               (catch 'tag2 (unwind-protect nil (throw 'tag2 nil)))
     *               (log depth)
     *               (throw 'tag nil)))
     * (log depth) */
    tag2 = symbol();
    asm_begin(&a);
    land = asm_label(&a);
    land2 = asm_label(&a);
    clean = asm_label(&a);
    inner = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_NIL); I(STA, 0);
    I(LDA_CONST, K(tag)); I(STA, 5); I(CATCH, 5, land);
    I(PROTECT, 2, clean);
    I(UNPROTECT); I(LDA_NIL); I(STA, 2);
    LABEL(clean);
    I(LDA_CONST, K(tag2)); I(STA, 6); I(CATCH, 6, land2);
    I(PROTECT, 3, inner);
    I(UNPROTECT); I(LDA_NIL); I(STA, 3);
    LABEL(inner);
    I(VALUES, 0, 0); I(THROW, 6);
    LABEL(land2);
    I(UNCATCH);
    I(CALL_PRIM, MISER_PRIM_CLEANUP_DEPTH, 0, 0); push_acc(&a);
    I(VALUES, 0, 0); I(THROW, 5);
    LABEL(land);
    I(UNCATCH);
    I(CALL_PRIM, MISER_PRIM_CLEANUP_DEPTH, 0, 0); push_acc(&a);
    I(LDA, 0); I(RETURN);
    CHECK_LIST(call(asm_end(&a, 7), 0), FIX(0), FIX(1));

    /* (unwind-protect nil
     *   (interrupt-thread self) (set-cleanup-depth 0) safepoint (log count)
     *   (set-cleanup-depth 1))
     * (log count) */
    asm_begin(&a);
    kc = K(count);
    clean = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_NIL); I(STA, 0);
    I(PROTECT, 2, clean);
    I(UNPROTECT); I(LDA_NIL); I(STA, 2);
    LABEL(clean);
    I(CALL_PRIM, MISER_PRIM_CURRENT_THREAD, 0, 0); I(STA, 4);
    I(CALL_PRIM, MISER_PRIM_INTERRUPT_THREAD, 4, 1);
    I(LDA_FIXNUM, 0); I(STA, 4); I(CALL_PRIM, MISER_PRIM_SET_CLEANUP_DEPTH, 4, 1);
    backward_jump(&a);
    I(LDA_SPECIAL, kc); push_acc(&a);
    I(LDA_FIXNUM, 1); I(STA, 4); I(CALL_PRIM, MISER_PRIM_SET_CLEANUP_DEPTH, 4, 1);
    I(CLEANUP_END, 2);
    I(LDA_SPECIAL, kc); push_acc(&a);
    I(LDA, 0); I(RETURN);
    CHECK_LIST(call(asm_end(&a, 5), 0), FIX(3), FIX(3));
    CHECK(th->cleanup_depth == 0 && th->csp == th->ctl.base && atomic_load(&th->pending) == 0);

    /* In a cleanup, an interrupt does not end a PARK, which times out. */
    word = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 1));
    atomic_store(&th->pending, PENDING_INTERRUPT);
    th->cleanup_depth = 1;
    CHECK(primitive(MISER_PRIM_PARK, word, FIX(1), vm.nil, FIX(1000)) == vm.nil);
    th->cleanup_depth = 0;
    CHECK(primitive(MISER_PRIM_PARK, word, FIX(1), vm.nil, FIX(1000)) == vm.t);
    atomic_store(&th->pending, 0);
    CHECK(primitive(MISER_PRIM_SET_CLEANUP_DEPTH, FIX(-1), 0, 0, 0) == 0);
    CHECK(primitive(MISER_PRIM_CLEANUP_DEPTH, 0, 0, 0, 0) == FIX(0));
    end();
    return 0;
}

/* With no Lisp numeric handlers, only comparisons the VM can do exactly
 * return a boolean. In particular, don't round the integer to a single. */
int test_mixed_comparisons(void)
{
    struct assembler a;
    const int64_t limit = INT64_C(1) << 53;
    value less, equal;

    boot(1 << 20);
    exit_on_traps();
    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(LD_LESS, 1, 0); I(RETURN);
    less = asm_end(&a, 2);
    CHECK_RESULT(call(less, 2, make_single_float(-1.0f), FIX(0)), vm.t);
    CHECK_RESULT(call(less, 2, FIX(0), make_double(th, 0x1p-300)), vm.t);
    CHECK_RESULT(call(less, 2, make_single_float(0x1p24f), FIX(16777217)), vm.t);
    CHECK_RESULT(call(less, 2, flonum_encode(1.5), make_single_float(1.5f)), vm.nil);

    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(LDA, 1); I(NUM_EQ, 0); I(RETURN);
    equal = asm_end(&a, 2);
    CHECK_RESULT(call(equal, 2, FIX(limit), flonum_encode(0x1p53)), vm.t);
    CHECK_RESULT(call(equal, 2, flonum_encode(-0x1p53), FIX(-limit)), vm.t);
    CHECK(call(equal, 2, FIX(limit + 1), flonum_encode(0x1p53)) == 100 + MISER_TRAP_GENERIC_NUM_EQ);
    end();
    return 0;
}

int test_compact_transfers(void)
{
    struct assembler a;

    boot(1 << 20);
    exit_on_traps();
    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_FIXNUM, 12); I(STA_0);
    I(ADD_FIXNUM, 1); I(STA_15);
    I(MOVE4, 0x20);             /* Copy R0 to R2, leaving 13 in acc. */
    I(STLD4, 0x21);             /* R1 := 13, acc := R2. */
    I(ADD, 1); I(STLD4, 0xf0);  /* R0 := 25, acc := R15. */
    I(ADD, 0); I(STLD4, 0x11);  /* Store before reading the same register. */
    I(RETURN);
    CHECK_RESULT(call(asm_end(&a, 16), 0), FIX(38));
    end();
    return 0;
}

/* The right-hand multiply must accept both an unboxed sum and a
 * tagged value from the other predecessor. A boxed sum calls the live
 * multiply handler exactly once, with that sum on the left. */
int test_typed_arithmetic(void)
{
    struct assembler a;
    value f, calls, big;
    int multiply, i;

    boot(1 << 20);
    exit_on_traps();
    calls = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 1));
    obj(calls)[1] = FIX(0);
    asm_begin(&a);
    I(ENTRY_EXACT, 2);
    I(LDA_CONST, K(calls)); I(STA_2); I(LDA_FIXNUM, 0); I(STA_3);
    I(SVREF, 2); I(ADD_FIXNUM, 1); I(SET_SVREF, 2, 3);
    I(CALL_PRIM, MISER_PRIM_GC, 0, 1); I(LDA, 1); I(CONS, 0); I(RETURN);
    set_trap_handler(MISER_TRAP_GENERIC_MUL, asm_end(&a, 4));
    asm_begin(&a);
    multiply = asm_label(&a);
    I(ENTRY, K(descriptor(3, 0, 0, 0, 0, 0)));
    I(LDA, 2); I(JUMP_IF_NOT_NIL, multiply);
    I(LD_ADD_F64, 1, 0);
    LABEL(multiply);
    I(MUL_RIGHT_F64, 1); I(RETURN);
    f = asm_end(&a, 3);
    for (i = 0; i < 512; i++) {
        CHECK_RESULT(call(f, 3, flonum_encode(1.5), flonum_encode(2.0), vm.nil), flonum_encode(7.0));
    }
    CHECK_RESULT(call(f, 3, vm.nil, flonum_encode(2.0), flonum_encode(4.0)), flonum_encode(8.0));
#ifdef MISER_JIT
    CHECK(th->jit_entries > 1);
#endif
    big = flonum_encode(0x1p200);
    CHECK(call(f, 3, big, big, vm.nil) == VM_RETURNED);
    CHECK(is_type(th->acc, MISER_WIDETAG_DOUBLE_FLOAT));
    CHECK(bits_double(obj(th->acc)[MISER_DOUBLE_FLOAT_BITS]) == 0x1p401);
    big = flonum_encode(0x1p256);
    CHECK(call(f, 3, big, big, vm.nil) == VM_RETURNED && is_cons(th->acc));
    CHECK(is_type(car(th->acc), MISER_WIDETAG_DOUBLE_FLOAT));
    CHECK(bits_double(obj(car(th->acc))[MISER_DOUBLE_FLOAT_BITS]) == 0x1p257);
    CHECK(cdr(th->acc) == big && obj(calls)[1] == FIX(1));
    CHECK_RESULT(call(f, 3, FIX(2), FIX(3), vm.nil), FIX(15));
    end();
    return 0;
}

enum { PLUS, MINUS, TIMES, NOPERATIONS };

static const int arithmetic_traps[NOPERATIONS] = {
    MISER_TRAP_GENERIC_ADD, MISER_TRAP_GENERIC_SUB, MISER_TRAP_GENERIC_MUL
};

/* (lambda (a b n) (dotimes (i n x) (setq x (op a b)))), for positive N.
 * The first iteration is interpreted. A thousand suffice to compile the
 * loop, and from then on the second one is native. */
static value arithmetic_loop(int op)
{
    static const int opcodes[NOPERATIONS] = {ADD, SUB, MUL};
    struct assembler a;
    int loop;

    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 3);
    LABEL(loop);
    I(LDA, 1); I(opcodes[op], 0); I(STA_3);
    I(LD_ADDI, 2, -1); I(STA_2); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 2, loop);
    I(LD_RETURN, 3);
    return asm_end(&a, 4);
}

static value make_complex(value real, value imag)
{
    return keep(primitive(MISER_PRIM_FLOAT_COMPLEX, real, imag, 0, 0));
}

/* No shortcut may assume what a handler does. This one conses its
 * operands, so it must get every pair with a float just as it was. */
int test_float_handlers(void)
{
    struct assembler a;
    value handler, f, x[6];
    int op, i, j, n;

    boot(1 << 20);
    exit_on_traps();
    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(LDA, 1); I(CONS, 0); I(RETURN);
    handler = symbol();
    defun(handler, asm_end(&a, 2));
    x[0] = FIX(3);
    x[1] = flonum_encode(-0.0);
    x[2] = make_single_float(1.5f);
    x[3] = keep(make_double(th, 1e300));
    x[4] = make_complex(x[1], x[1]);
    x[5] = make_complex(x[2], x[2]);
    for (op = 0; op < NOPERATIONS; op++) {
        set_trap_handler(arithmetic_traps[op], handler);
        f = arithmetic_loop(op);
        for (i = 0; i < 6; i++) {
            /* The first three have immediate arithmetic with themselves. */
            for (j = 0; j < 6; j++) {
                for (n = 1; n <= 1024 && (i != j || i > 2); n += 1023) {
                    CHECK(call(f, 3, x[i], x[j], FIX(n)) == VM_RETURNED && is_cons(th->acc));
                    CHECK(car(th->acc) == x[i] && cdr(th->acc) == x[j]);
                }
            }
        }
    }
    end();
    return 0;
}

/* Describe the function f to the VM by a vector of the n values. */
static value specialize(value f, int n, ...)
{
    value v = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, (uint64_t)n));
    va_list ap;
    int i;

    va_start(ap, n);
    for (i = 1; i <= n; i++) {
        obj(v)[i] = va_arg(ap, value);
    }
    va_end(ap);
    obj(f)[MISER_TEMPLATE_FLAGS] = v;
    return f;
}

/* A function of n arguments that returns NIL. */
static value nil_function(int n)
{
    struct assembler a;

    asm_begin(&a);
    I(ENTRY_EXACT, n); I(LDA_NIL); I(RETURN);
    return asm_end(&a, (unsigned)n);
}

static int complex_equal(value v, double real, double imag)
{
    return is_type(v, MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT) &&
           obj(v)[MISER_COMPLEX_DOUBLE_FLOAT_REAL] == double_bits(real) &&
           obj(v)[MISER_COMPLEX_DOUBLE_FLOAT_IMAG] == double_bits(imag);
}

/* Link the handlers as numbers/arithmetic.lisp does. They return NIL, so
 * any other result is the VM's own. Changing one link must run them. */
int test_float_shortcuts(void)
{
#define D(x) flonum_encode(x)
#define S(x) make_single_float(x)
#define CHECK_FLOAT(op, a, b, v)                                          \
    do {                                                                  \
        CHECK_RESULT(call(f[op], 3, a, b, FIX(1)), v);                    \
        CHECK_RESULT(call(f[op], 3, a, b, FIX(2)), v);                    \
    } while (0)
#define CHECK_COMPLEX(op, a, b, real, imag)                               \
    do {                                                                  \
        CHECK(call(f[op], 3, a, b, FIX(1)) == VM_RETURNED);               \
        CHECK(complex_equal(th->acc, real, imag));                        \
        CHECK(call(f[op], 3, a, b, FIX(2)) == VM_RETURNED);               \
        CHECK(complex_equal(th->acc, real, imag));                        \
    } while (0)
    const int64_t limit = INT64_C(1) << 53;
    value names[NOPERATIONS], handlers[NOPERATIONS], f[NOPERATIONS];
    value binary, real, complex, kinds, table, z, big, tiny;
    signed char *kind;
    int i;

    boot(1 << 20);
    exit_on_traps();
    binary = symbol();
    real = symbol();
    complex = symbol();
    kinds = symbol();
    table = keep(alloc_object(th, MISER_WIDETAG_S8_VECTOR, 256));
    obj(kinds)[MISER_SYMBOL_VALUE] = table;
    kind = (signed char *)(obj(table) + 1);
    memset(kind, -1, 256);
    kind[MISER_TYPE_CODE_FIXNUM] = 0;
    kind[MISER_TYPE_CODE_SINGLE_FLOAT] = 2;
    kind[MISER_TYPE_CODE_FLONUM] = kind[MISER_WIDETAG_DOUBLE_FLOAT] = 3;
    kind[MISER_WIDETAG_COMPLEX_SINGLE_FLOAT] = 5;
    kind[MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT] = 6;
    for (i = 0; i < NOPERATIONS; i++) {
        names[i] = symbol();
        handlers[i] = symbol();
        defun(handlers[i], specialize(nil_function(2), 2, names[i], binary));
        set_trap_handler(arithmetic_traps[i], handlers[i]);
        f[i] = arithmetic_loop(i);
    }
    defun(binary, specialize(nil_function(3), 6, kinds, complex, vm.nil, vm.nil, vm.nil, real));
    defun(real, specialize(nil_function(4), 5, names[0], names[1], names[2], FIX(2), FIX(3)));
    defun(complex, specialize(nil_function(5), 5, names[0], names[1], names[2], FIX(5), FIX(6)));

    for (i = 0; i < 2; i++) {
#ifdef MISER_JIT
        uint64_t entries = th->jit_entries;
#endif

        CHECK_RESULT(call(f[PLUS], 3, S(0.5f), FIX(1), FIX(1024)), S(1.5f));
        CHECK_RESULT(call(f[MINUS], 3, FIX(1), D(0.25), FIX(1024)), D(0.75));
        CHECK_RESULT(call(f[MINUS], 3, S(0.5f), D(2.0), FIX(1024)), D(-1.5));
        CHECK_RESULT(call(f[TIMES], 3, D(0.5), FIX(-3), FIX(1024)), D(-1.5));
        CHECK_RESULT(call(f[TIMES], 3, S(1.0f), FIX(limit + 1), FIX(1024)), vm.nil);
#ifdef MISER_JIT
        /* Mixed operands do not leave native code, even for a handler. */
        CHECK(th->jit_entries == entries + 5);
#endif
    }
    /* Round once, with ties to even. Leave to Lisp whatever might round
     * twice or signal. */
    CHECK_FLOAT(TIMES, FIX(16777217), S(1.0f), S(0x1p24f));
    CHECK_FLOAT(TIMES, S(1.0f), FIX(16777219), S(0x1.000004p24f));
    CHECK_FLOAT(TIMES, FIX(-limit), D(1.0), D(-0x1p53));
    CHECK_FLOAT(TIMES, S(0x1p127f), FIX(2), vm.nil);
    CHECK_FLOAT(PLUS, S(1.0f), vm.t, vm.nil);
    big = keep(make_double(th, 0x1p600));
    CHECK(call(f[TIMES], 3, big, FIX(4), FIX(2)) == VM_RETURNED);
    CHECK(is_type(th->acc, MISER_WIDETAG_DOUBLE_FLOAT));
    CHECK(bits_double(obj(th->acc)[MISER_DOUBLE_FLOAT_BITS]) == 0x1p602);
    CHECK_FLOAT(MINUS, big, big, D(0.0));
    CHECK_FLOAT(TIMES, big, big, vm.nil);

    /* The imaginary part of a real float is a zero with the float's sign.
     * That of an integer is positive. */
    z = make_complex(D(1.0), D(-0.0));
    CHECK_COMPLEX(PLUS, z, D(-2.0), -1.0, -0.0);
    CHECK_COMPLEX(PLUS, FIX(-2), z, -1.0, 0.0);
    CHECK_COMPLEX(MINUS, S(2.0f), z, 1.0, 0.0);
    CHECK_COMPLEX(TIMES, z, D(-0.0), -0.0, 0.0);
    CHECK_COMPLEX(TIMES, z, z, 1.0, -0.0);
    /* A product that is not immediate goes to the handler of subtraction
     * or addition, even if it is too small to affect the result. */
    CHECK_FLOAT(TIMES, z, big, vm.nil);
    tiny = make_complex(D(1.0), D(0x1p-200));
    CHECK_FLOAT(TIMES, tiny, tiny, vm.nil);

    kind[MISER_TYPE_CODE_FIXNUM] = 1;
    CHECK_FLOAT(TIMES, D(0.5), FIX(2), vm.nil);
    CHECK_FLOAT(TIMES, FIX(2), z, vm.nil);
    kind[MISER_TYPE_CODE_FIXNUM] = 0;
    CHECK_FLOAT(TIMES, D(0.5), FIX(2), D(1.0));
    set_trap_handler(MISER_TRAP_GENERIC_MUL, handlers[PLUS]);
    CHECK_FLOAT(TIMES, D(0.5), FIX(2), vm.nil);
    set_trap_handler(MISER_TRAP_GENERIC_MUL, handlers[TIMES]);
    defun(real, nil_function(4));
    CHECK_FLOAT(TIMES, D(0.5), FIX(2), vm.nil);
    CHECK_FLOAT(TIMES, z, FIX(2), vm.nil);
    /* Only parts that are not immediate need the kernel for floats here. */
    CHECK_COMPLEX(PLUS, z, z, 2.0, -0.0);
    tiny = make_complex(make_double(th, 0x1p-300), D(1.0));
    CHECK(is_type(tiny, MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT));
    CHECK_FLOAT(PLUS, z, tiny, vm.nil);
    defun(complex, nil_function(5));
    CHECK_FLOAT(PLUS, z, z, vm.nil);
    end();
    return 0;
#undef D
#undef S
#undef CHECK_FLOAT
#undef CHECK_COMPLEX
}

/* Neither source nor result fits in a fixnum. A replacement handler
 * must still receive the original left operand, rooted across a GC. */
int test_word_map(void)
{
    struct assembler a;
    value left, right, f, name, handler, ops;
    uintptr_t before;
    int i, loop, done;

    boot(1 << 20);
    name = symbol();
    asm_begin(&a);
    I(ENTRY_EXACT, 3); I(CALL_PRIM, MISER_PRIM_INTEGER_LOGXOR, 1, 2); I(RETURN);
    handler = asm_end(&a, 3);
    ops = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 3));
    obj(ops)[3] = FIX(MISER_OP_LOGXOR);
    obj(handler)[MISER_TEMPLATE_FLAGS] = ops;
    defun(name, handler);
    set_trap_handler(MISER_TRAP_GENERIC_ARITHMETIC, name);

    left = keep(alloc_object(th, MISER_WIDETAG_U64_VECTOR, 1024));
    right = keep(alloc_object(th, MISER_WIDETAG_U64_VECTOR, 1024));
    for (i = 1; i <= 1024; i++) {
        obj(left)[i] = UINT64_MAX - (unsigned)i;
        obj(right)[i] = UINT64_C(1) << 62;
    }
    asm_begin(&a);
    loop = asm_label(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 3); I(LDA_FIXNUM, 0); I(STA_3);
    LABEL(loop);
    I(LD_LESS, 2, 3); I(JUMP_IF_NIL, done);
    I(LD_AREF1, 3, 0); I(STLD_ARG, 4, 3); I(AREF1, 1);
    I(LOGXOR_WORD, 4, MISER_CLASS_U64); I(SET_AREF1, 0, 3);
    I(LD_ADDI, 3, 1); I(STORE_JUMP, 3, loop);
    LABEL(done);
    I(LD_RETURN, 0);
    f = asm_end(&a, 5);
    before = th->small.ptr;
    CHECK_RESULT(call(f, 3, left, right, FIX(1024)), left);
    CHECK(th->small.ptr == before && obj(left)[1024] == UINT64_C(0xbffffffffffffbff));
#ifdef MISER_JIT
    CHECK(th->jit_entries == 1);
#endif
    asm_begin(&a);
    I(ENTRY_EXACT, 3); I(CALL_PRIM, MISER_PRIM_GC, 0, 1); I(LD_RETURN, 1);
    defun(name, asm_end(&a, 3));
    CHECK_RESULT(call(f, 3, left, right, FIX(2)), left);
    CHECK(obj(left)[2] == UINT64_C(0xbffffffffffffffd));
    end();
    return 0;
}

#ifdef MISER_JIT
/* Enter in the middle of a reduction. On a failed element guard the
 * previous sum is live; at the backedge poll the new sum is live, but
 * the STORE-JUMP of the new index hasn't happened yet. */
int test_jit_reduction(void)
{
    struct assembler a;
    int loop, done, i;
    size_t load, back, span;
    value f, v, boxed;
    const unsigned char *code;

    boot(1 << 20);
    exit_on_traps();
    v = keep(alloc_object(th, MISER_WIDETAG_DOUBLE_FLOAT_VECTOR, 1024));
    for (i = 0; i < 1024; i++) {
        CHECK(vector_set(th, v, FIX(i), flonum_encode(1.0)) == PRIM_OK);
    }
    asm_begin(&a);
    loop = asm_label(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 4);
    LABEL(loop);
    I(LD_LESS, 1, 3); I(JUMP_IF_NIL, done);
    load = a.length;
    I(LD_AREF1_F64, 3, 0); I(ADD_F64, 2); I(CHECK_CLASS, MISER_CLASS_DOUBLE_FLOAT);
    I(STLD4, 0x32); I(ADD_FIXNUM, 1);
    back = a.length;
    I(STORE_JUMP, 3, loop);
    LABEL(done);
    span = a.length - (size_t)a.labels[loop];
    I(LD_RETURN, 2);
    f = asm_end(&a, 4);
    CHECK_RESULT(call(f, 4, v, FIX(1024), flonum_encode(0.5), FIX(0)), flonum_encode(1024.5));
    CHECK(th->jit_entries == 1);
    boxed = keep(make_double(th, 1e300));
    CHECK(vector_set(th, v, FIX(5), boxed) == PRIM_OK);
    code = template_code(template_of(f));
    th->fp = th->regs.base;
    th->sp = th->fp + 4;
    th->fp[0] = v;
    th->fp[1] = FIX(10);
    th->fp[2] = flonum_encode(1.5);
    th->fp[3] = FIX(2);
    th->pc = code + a.labels[loop];
    jit_run(th, template_of(f), span);
    CHECK(th->pc == code + load && th->acc == vm.t);
    CHECK(th->fp[2] == flonum_encode(4.5) && th->fp[3] == FIX(5));
    th->pc = code + a.labels[loop];
    th->fp[2] = boxed;
    jit_run(th, template_of(f), span);
    CHECK(th->pc == code + a.labels[loop] && th->fp[2] == boxed);
    th->fp[2] = flonum_encode(-1.0);
    th->fp[3] = FIX(0);
    atomic_store(&th->pending, PENDING_STOP);
    jit_run(th, template_of(f), span);
    CHECK(th->pc == code + back && th->acc == FIX(1));
    CHECK(th->fp[2] == MISER_FLONUM_POSITIVE_ZERO && th->fp[3] == FIX(0));
    end();
    return 0;
}

/* A phase that stops just short of filling the cache must not prevent
 * the next phase from compiling new loops, and active code must keep
 * its site entries across collections and clock evictions. */
int test_jit_cache(void)
{
    struct assembler a;
    int loop, again, i, span;
    size_t unit, before;
    value seen[JIT_MIN_SETS][2] = {{0}}, f, g, h, name, caller;
    uint64_t entries, evictions;

    boot(1 << 20);
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 1);
    LABEL(loop);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 0);
    /* Alternate three loops with the same primary slot but distinct
     * secondary slots for the two displaced loops. Each call takes
     * just one backward jump, so all three counters must survive. */
    for (i = 0; i < 4 * JIT_MIN_SETS; i++) {
        const unsigned char *pc;
        size_t index;

        h = asm_end(&a, 1);
        pc = template_code(template_of(h)) + a.labels[loop];
        index = jit_set_index(th, pc);
        f = seen[index][0];
        g = seen[index][1];
        if (g) {
            break;
        }
        if (!f) {
            seen[index][0] = h;
        } else if (jit_secondary_index(th, pc) !=
                   jit_secondary_index(th, template_code(template_of(f)) + a.labels[loop])) {
            seen[index][1] = h;
        }
    }
    CHECK(i < 4 * JIT_MIN_SETS);
    for (i = 0; i < JIT_THRESHOLD; i++) {
        CHECK_RESULT(call(f, 1, FIX(2)), FIX(0));
        CHECK_RESULT(call(g, 1, FIX(2)), FIX(0));
        CHECK_RESULT(call(h, 1, FIX(2)), FIX(0));
    }
    CHECK(th->jit_entries == 3 && vm.njit == 3);
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 1); I(LDA, 0);
    LABEL(loop);
    for (i = 0; i < 24; i++) {
        I(ADD_FIXNUM, 0);
    }
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 0);
    CHECK_RESULT(call(asm_end(&a, 1), 1, FIX(2 * JIT_THRESHOLD)), FIX(0));
    unit = vm.jit_code_bytes;
    CHECK_RESULT(call(asm_end(&a, 1), 1, FIX(2 * JIT_THRESHOLD)), FIX(0));
    unit = vm.jit_code_bytes - unit;
    {
        size_t min_bytes = JIT_MIN_BYTES * (unit > 4096 ? unit / 4096 : 1);

        while (vm.jit_code_bytes + 3 * unit <
               min_bytes + (vm.heap.live + vm.heap.allocated) / 16) {
            CHECK_RESULT(call(asm_end(&a, 1), 1, FIX(2 * JIT_THRESHOLD)), FIX(0));
        }
    }
    /* The hot loop merits a block. A few calls on the way out should
     * not consume the remaining space when the cache is crowded. */
    before = vm.njit;
    name = symbol();
    asm_begin(&a);
    I(ENTRY_EXACT, 0); I(LDA_T); I(RETURN);
    defun(name, asm_end(&a, 0));
    asm_begin(&a);
    loop = asm_label(&a);
    again = asm_label(&a);
    I(ENTRY_EXACT, 1);
    LABEL(loop);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, again);
    I(TAIL_CALL_GLOBAL, K(name), 0, 0);
    LABEL(again);
    I(JUMP, loop);
    caller = asm_end(&a, 1);
    for (i = 0; i < 8; i++) {
        CHECK_RESULT(call(caller, 1, FIX(2 * JIT_THRESHOLD)), vm.t);
    }
    CHECK(vm.njit == before + 1);
    CHECK_RESULT(call(h, 1, FIX(2 * JIT_THRESHOLD)), FIX(0));
    collect();
    /* Site cache survives a collection, and using h marks it hot so
     * the second collection evicts cold blocks while sparing h. */
    entries = th->jit_entries;
    CHECK_RESULT(call(h, 1, FIX(2)), FIX(0));
    CHECK(th->jit_entries == entries + 1);
    evictions = vm.jit_evictions;
    collect();
    CHECK(vm.jit_evictions > evictions);
    entries = th->jit_entries;
    CHECK_RESULT(call(h, 1, FIX(2)), FIX(0));
    CHECK(th->jit_entries == entries + 1);
    entries = th->jit_entries;
    for (i = 0; i < 2; i++) {
        CHECK_RESULT(call(asm_end(&a, 1), 1, FIX(2 * JIT_THRESHOLD)), vm.t);
    }
    CHECK(th->jit_entries == entries + 2);
    /* New loops must still go native when a phase fills the cache
     * without allocating enough Lisp data for another collection,
     * while an actively used loop survives clock eviction. */
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 1); I(LDA, 0);
    LABEL(loop);
    for (i = 0; i < 24; i++) {
        I(ADD_FIXNUM, 0);
    }
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 0);
    span = (int)((JIT_MIN_BYTES * (unit > 4096 ? unit / 4096 : 1)) / unit) + 32;
    evictions = vm.jit_evictions;
    entries = vm.jit_compilations;
    for (i = 0; i < span; i++) {
        CHECK_RESULT(call(asm_end(&a, 1), 1, FIX(2 * JIT_THRESHOLD)), FIX(0));
        CHECK_RESULT(call(h, 1, FIX(2 * JIT_THRESHOLD)), FIX(0));
    }
    CHECK(vm.jit_evictions > evictions);
    CHECK(vm.jit_compilations == entries + (uint64_t)span);
    CHECK(primitive(MISER_PRIM_JIT_COMPILED_P, h, 0, 0, 0) == vm.t);
    /* A callee that warms up while the cache is full must still compile
     * once it reaches its entry safepoint. */
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LD_ADDI, 0, 1); I(RETURN);
    g = asm_end(&a, 1);
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 2);
    LABEL(loop);
    I(MOVE, 0, 5); I(CALL, 1, 5, 1); I(STA_2);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 2);
    caller = asm_end(&a, 6);
    CHECK_RESULT(call(caller, 2, FIX(2 * JIT_THRESHOLD), g), FIX(2));
    CHECK(primitive(MISER_PRIM_JIT_COMPILED_P, g, 0, 0, 0) == vm.t);
    entries = th->jit_entries;
    CHECK_RESULT(call(caller, 2, FIX(16), g), FIX(2));
    CHECK(th->jit_entries == entries + 1);
    end();
    return 0;
}

/* A thread that visits more loops than its first table of sites holds
 * must not keep losing the sites of those it compiled: each would then
 * run interpreted until it had counted down again. And loops that take
 * turns must each get to count far enough to be compiled. */
int test_jit_sites(void)
{
    enum { HOT = 96, COLD = 6 * JIT_MIN_SETS, ROUNDS = 12 };
    struct assembler a;
    value hot[HOT], cold[COLD];
    uint64_t entries;
    int loop, i, round;

    boot(1 << 22);
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 1);
    LABEL(loop);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 0);
    for (i = 0; i < HOT; i++) {
        hot[i] = keep(asm_end(&a, 1));
    }
    for (i = 0; i < COLD; i++) {
        cold[i] = keep(asm_end(&a, 1));
    }
    for (round = 0; round < ROUNDS; round++) {
        /* Long enough to find the code again after losing a site. */
        for (i = 0; i < HOT; i++) {
            CHECK_RESULT(call(hot[i], 1, FIX(2 * JIT_THRESHOLD)), FIX(0));
        }
        for (i = 0; i < COLD; i++) {
            CHECK_RESULT(call(cold[i], 1, FIX(2)), FIX(0));
        }
    }
    CHECK(vm.njit == HOT);
    entries = th->jit_entries;
    for (i = 0; i < HOT; i++) {
        CHECK_RESULT(call(hot[i], 1, FIX(2)), FIX(0));
    }
    CHECK(th->jit_entries - entries >= HOT * 3 / 4);
    for (round = 0; round < JIT_THRESHOLD + ROUNDS; round++) {
        for (i = 0; i < COLD; i++) {
            CHECK_RESULT(call(cold[i], 1, FIX(2)), FIX(0));
        }
    }
    /* Where a block takes whole pages, the cache holds only some. */
    entries = th->jit_entries;
    for (i = 0; i < COLD; i++) {
        CHECK_RESULT(call(cold[i], 1, FIX(2)), FIX(0));
    }
    CHECK(th->jit_entries - entries >= COLD / 16);
    end();
    return 0;
}

/* Sum a simple vector with the same fused instructions DOTIMES emits.
 * On the last addition, a trap handler collects and returns the original
 * operands. Neither the addition nor the following store may be skipped. */
int test_jit_exits(void)
{
    struct assembler a;
    value f, v;
    int loop, done, i;

    boot(1 << 20);
    exit_on_traps();
    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(CALL_PRIM, MISER_PRIM_GC, 0, 1);
    I(LDA, 1); I(CONS, 0); I(RETURN);
    set_trap_handler(MISER_TRAP_GENERIC_ADD, asm_end(&a, 2));
    v = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 1024));
    for (i = 1; i <= 1024; i++) {
        obj(v)[i] = FIX(1);
    }
    asm_begin(&a);
    loop = asm_label(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 2); I(LDA_FIXNUM, 0); I(STA_2); I(STA_3);
    LABEL(loop);
    I(LD_LESS, 1, 3); I(JUMP_IF_NIL, done);
    I(LD_AREF1, 3, 0); I(ADD, 2);
    I(STLD4, 0x32); I(ADD_FIXNUM, 1); I(STORE_JUMP, 3, loop);
    LABEL(done);
    I(LD_RETURN, 2);
    f = asm_end(&a, 4);
    CHECK_RESULT(call(f, 2, v, FIX(1024)), FIX(1024));
    CHECK(th->jit_entries == 1 && vm.njit == 1);
    obj(v)[1024] = FIX(MISER_MOST_POSITIVE_FIXNUM);
    CHECK(call(f, 2, v, FIX(1024)) == VM_RETURNED && is_cons(th->acc));
    CHECK(car(th->acc) == FIX(1023) && cdr(th->acc) == FIX(MISER_MOST_POSITIVE_FIXNUM));
    obj(v)[1024] = vm.t;
    CHECK(call(f, 2, v, FIX(1024)) == VM_RETURNED && is_cons(th->acc));
    CHECK(car(th->acc) == FIX(1023) && cdr(th->acc) == vm.t);
    CHECK(th->jit_entries == 3 && vm.njit == 1);
    obj(v)[1024] = FIX(1);
    CHECK(call(f, 2, v, FIX(1025)) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
    thread_reset(th);
    collect();
    CHECK(vm.njit == 0);
    end();
    return 0;
}

/* Two closures share native code but not their stopping values. One
 * takes a forward branch around CONS until the conditional back edge
 * falls through. The other leaves native code at a CONS refill. */
int test_jit_back_edge(void)
{
    struct assembler a;
    int loop, skip;
    size_t jump, after;
    value f, first, second;
    const unsigned char *code;

    boot(1 << 20);
    asm_begin(&a);
    loop = asm_label(&a);
    skip = asm_label(&a);
    I(ENTRY_EXACT, 1); I(LDA_FIXNUM, 0); I(STA_1);
    LABEL(loop);
    I(LD_ADDI, 0, -1); I(STA_0);
    I(LDA_CLOSED, 0); I(JUMP_IF_NOT_EQ, 0, skip);
    I(LDA_T); I(CONS, 0); I(RETURN);
    LABEL(skip);
    I(LDA, 0);
    jump = a.length;
    I(JUMP_IF_NOT_EQ, 1, loop);
    after = a.length;
    I(RETURN);
    f = asm_end(&a, 2);
    first = keep(alloc_object(th, MISER_WIDETAG_CLOSURE, 1));
    second = keep(alloc_object(th, MISER_WIDETAG_CLOSURE, 1));
    obj(first)[MISER_CLOSURE_TEMPLATE] = obj(second)[MISER_CLOSURE_TEMPLATE] = f;
    obj(first)[MISER_CLOSURE_FIXED_WORDS] = FIX(-1);
    obj(second)[MISER_CLOSURE_FIXED_WORDS] = FIX(123);
    CHECK_RESULT(call(first, 1, FIX(1000)), FIX(0));
    heap_reset_regions(th);
    CHECK(call(second, 1, FIX(1000)) == VM_RETURNED && is_cons(th->acc));
    CHECK(car(th->acc) == FIX(123) && cdr(th->acc) == vm.t);
    CHECK(th->jit_entries == 2 && vm.njit == 1);

    /* A stop requested just after the interpreter's poll must get
     * control back on the first native iteration, before the jump. */
    code = template_code(template_of(f));
    th->pc = code + a.labels[loop];
    th->fp = th->regs.base;
    th->sp = th->fp + 2;
    th->fp[0] = FIX(5);
    th->fp[1] = FIX(0);
    atomic_store(&th->pending, PENDING_STOP);
    jit_run(th, template_of(f), after - (size_t)a.labels[loop]);
    CHECK(th->pc == code + jump && th->acc == FIX(4) && th->fp[0] == FIX(4));
    CHECK(atomic_load(&th->pending) == PENDING_STOP);
    end();
    return 0;
}

/* Call a global function which tail-calls its first argument. Accumulate
 * the secondary return values. A redefinition changes those values and
 * exits native code inside the new callee to collect on its last call. */
int test_jit_calls(void)
{
    struct assembler a;
    value name, inc, sum;
    int loop, done;
    unsigned long collections;

    boot(1 << 20);
    exit_on_traps();
    name = symbol();
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LD_ADDI, 0, 1); I(STA_1); I(VALUES, 0, 2); I(RETURN_MV);
    inc = asm_end(&a, 2);
    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(TAIL_CALL, 0, 1, 1);
    defun(name, asm_end(&a, 2));
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 2); I(LDA_FIXNUM, 0); I(STA_2);
    LABEL(loop);
    I(MOVE4, 0x61); I(MOVE4, 0x70); I(CALL_GLOBAL, K(name), 6, 2);
    I(MV_BIND, 3, 2); I(LD_ADD, 4, 2); I(STA_2);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 2);
    sum = asm_end(&a, 8);
    CHECK_RESULT(call(sum, 2, FIX(1024), inc), FIX(525824));
    CHECK(th->jit_entries == 1 && vm.njit == 3);

    asm_begin(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 2); I(LDA_FIXNUM, 1); I(JUMP_IF_NOT_EQ, 1, done);
    I(CALL_PRIM, MISER_PRIM_GC, 1, 1);
    LABEL(done);
    I(VALUES, 0, 2); I(RETURN_MV);
    defun(name, asm_end(&a, 2));
    collections = vm.heap.collections;
    CHECK_RESULT(call(sum, 2, FIX(1024), inc), FIX(524800));
    CHECK(vm.heap.collections == collections + 1 && th->sp == th->regs.base);
    CHECK(th->jit_entries == 3 && vm.njit == 4);

    defun(name, inc);
    CHECK(call(sum, 2, FIX(1024), inc) == 100 + MISER_TRAP_WRONG_ARGUMENT_COUNT);
    thread_reset(th);

    /* Rebind a recursive call after the body is hot. The replacement
     * returns two values and the original caller must still resume. */
    asm_begin(&a);
    done = asm_label(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 1); I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, done);
    I(LDA_FIXNUM, 10); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LDA_CONST, K(name)); I(STA_1); I(LDA_CONST, K(inc));
    I(OBJECT_SET, 1, MISER_SYMBOL_FUNCTION);
    LABEL(loop);
    I(LD_ADDI, 0, -1); I(STA_4); I(CALL_GLOBAL, K(name), 4, 1); I(ADD_FIXNUM, 2);
    LABEL(done);
    I(RETURN);
    defun(name, asm_end(&a, 5));
    CHECK_RESULT(call(name, 1, FIX(300)), FIX(9 + 291 * 2));
    CHECK(th->mv_count == 1 && th->sp == th->regs.base);
    end();
    return 0;
}

/* The callee's entire frame is one rest parameter, smaller than the
 * incoming arguments. A refill must not expose a partially built list. */
int test_jit_rest(void)
{
    struct assembler a;
    value name, caller, previous;
    uint64_t entries;
    int loop;

    boot(1 << 20);
    name = symbol();
    asm_begin(&a);
    I(ENTRY, K(descriptor(0, 0, 1, 0, 0, 0))); I(LD_RETURN, 0);
    defun(name, asm_end(&a, 1));
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 1);
    LABEL(loop);
    I(MOVE, 0, 5); I(LDA_FIXNUM, 17); I(STA_6);
    I(CALL_GLOBAL, K(name), 5, 2); I(STA_1);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 1);
    caller = asm_end(&a, 7);
    CHECK_LIST(call(caller, 1, FIX(512)), FIX(1), FIX(17));
    previous = keep(th->acc);
    entries = th->jit_entries;
    CHECK_LIST(call(caller, 1, FIX(100)), FIX(1), FIX(17));
    CHECK(th->acc != previous && th->jit_entries == entries + 2);
    vm.heap.stress = 1;
    heap_reset_regions(th);
    CHECK_LIST(call(caller, 1, FIX(5)), FIX(1), FIX(17));
    end();
    return 0;
}

/* Argument parsing must still supply the defaults and check the keys
 * when the body goes native. The large callee compiled by that body
 * can then be entered directly by an interpreted caller. */
int test_jit_entries(void)
{
    struct assembler a;
    value key, name, add, caller, keyed;
    uint64_t entries;
    int i, loop;

    boot(1 << 20);
    exit_on_traps();
    key = symbol();
    name = symbol();
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA, 0);
    for (i = 0; i < 64; i++) {
        I(ADD_FIXNUM, 1);
    }
    I(RETURN);
    add = asm_end(&a, 1);
    defun(name, add);
    asm_begin(&a);
    I(ENTRY, K(descriptor(1, 1, 0, 1, 0, 3, FIX(3), key, FIX(4))));
    I(LD_ADD, 1, 0); I(ADD, 2); I(STA_6);
    I(CALL_GLOBAL, K(name), 6, 1); I(RETURN);
    caller = asm_end(&a, 7);
    for (i = 0; i < 512; i++) {
        CHECK_RESULT(call(caller, 1, FIX(1)), FIX(72));
    }
    entries = th->jit_entries;
    CHECK(entries > 0);
    CHECK_RESULT(call(add, 1, FIX(-10)), FIX(54));
    CHECK(th->jit_entries == entries + 1);
    CHECK_RESULT(call(caller, 4, FIX(10), FIX(20), key, FIX(30)), FIX(124));
    CHECK(call(caller, 3, FIX(1), FIX(2), key) == 100 + MISER_TRAP_ODD_KEYWORD_ARGUMENTS);
    thread_reset(th);

    /* Pass the same key twice. Change it after the first iteration so
     * an unknown key reaches a hot call site, not just the interpreter. */
    name = symbol();
    defun(name, caller);
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 2); I(LDA_CONST, K(key)); I(STA_2);
    LABEL(loop);
    I(LDA_FIXNUM, 1); I(STA_7); I(LDA_FIXNUM, 2); I(STA_8);
    I(MOVE, 2, 9); I(LDA_FIXNUM, 5); I(STA_10);
    I(LDA_CONST, K(key)); I(STA_11); I(LDA_FIXNUM, 23); I(STA_12);
    I(CALL_GLOBAL, K(name), 7, 6); I(STA_3);
    I(MOVE, 1, 2); I(LD_ADDI, 0, -1); I(STA_0);
    I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop); I(LD_RETURN, 3);
    keyed = asm_end(&a, 13);
    CHECK_RESULT(call(keyed, 2, FIX(1024), key), FIX(72));
    entries = th->jit_entries;
    CHECK_RESULT(call(keyed, 2, FIX(100), key), FIX(72));
    CHECK(th->jit_entries == entries + 2);
    CHECK(call(keyed, 2, FIX(2), symbol()) == 100 + MISER_TRAP_UNKNOWN_KEYWORD_ARGUMENT);
    end();
    return 0;
}

/* A native caller enters a callee that parses its own arguments without
 * leaving native code, whether it passes some of the optional ones or
 * none, also from a tail call. A wrong number of them still reaches
 * ENTRY's trap. SUM takes (a &optional (b 2) (c 5) &key (k 7)). */
int test_jit_defaults(void)
{
    static const int sums[] = {0, 10 + 2 + 5 + 7, 10 + 20 + 5 + 7, 10 + 20 + 30 + 7};
    struct assembler a;
    value name, tail, key, caller;
    uint64_t entries;
    int loop, skip, n;

    boot(1 << 20);
    exit_on_traps();
    name = symbol();
    tail = symbol();
    key = symbol();
    asm_begin(&a);
    I(ENTRY, K(descriptor(1, 2, 0, 1, 0, 4, FIX(2), FIX(5), key, FIX(7))));
    I(LD_ADD, 0, 1); I(ADD, 2); I(ADD, 3); I(RETURN);
    defun(name, asm_end(&a, 5));
    for (n = 1; n <= 3; n++) {
        asm_begin(&a);
        loop = asm_label(&a);
        I(ENTRY_EXACT, 1);
        LABEL(loop);
        I(LDA_FIXNUM, 10); I(STA_5); I(LDA_FIXNUM, 20); I(STA_6); I(LDA_FIXNUM, 30); I(STA_7);
        I(CALL_GLOBAL, K(name), 5, n); I(STA_1);
        I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
        I(LD_RETURN, 1);
        caller = asm_end(&a, 8);
        CHECK_RESULT(call(caller, 1, FIX(2 * JIT_THRESHOLD)), FIX(sums[n]));
        /* The first call enters SUM from the interpreter. The loop then
         * goes native, and so do the other 99. */
        entries = th->jit_entries;
        CHECK_RESULT(call(caller, 1, FIX(100)), FIX(sums[n]));
        CHECK(th->jit_entries == entries + 2);
    }
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(MOVE, 0, 1); I(TAIL_CALL_GLOBAL, K(name), 1, 1);
    defun(tail, asm_end(&a, 2));
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 1);
    LABEL(loop);
    I(MOVE, 0, 5); I(CALL_GLOBAL, K(tail), 5, 1); I(STA_1);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 1);
    caller = asm_end(&a, 6);
    CHECK_RESULT(call(caller, 1, FIX(2 * JIT_THRESHOLD)), FIX(1 + 2 + 5 + 7));
    entries = th->jit_entries;
    CHECK_RESULT(call(caller, 1, FIX(100)), FIX(1 + 2 + 5 + 7));
    CHECK(th->jit_entries == entries + 2);
    /* Only native code makes this call, on the loop's last iterations. */
    asm_begin(&a);
    loop = asm_label(&a);
    skip = asm_label(&a);
    I(ENTRY_EXACT, 1);
    LABEL(loop);
    I(LDA_FIXNUM, 2); I(JUMP_IF_NOT_EQ, 0, skip);
    I(CALL_GLOBAL, K(name), 5, 0);
    LABEL(skip);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 0);
    caller = asm_end(&a, 6);
    CHECK(call(caller, 1, FIX(2 * JIT_THRESHOLD)) == 100 + MISER_TRAP_WRONG_ARGUMENT_COUNT);
    CHECK(th->trap_args[1] == FIX(0));
    thread_reset(th);
    CHECK_RESULT(call(name, 2, FIX(1), FIX(1)), FIX(1 + 1 + 5 + 7));
    end();
    return 0;
}

/* Entry skips the step block. Only the backward jump reaches it, and
 * the step then falls through to a test we have already emitted.
 * SUM takes (end &optional (step 2) (sum 5) &key (start 1)). */
int test_jit_loop_step(void)
{
    struct assembler a;
    value name, start, sum, caller;
    int step, test, done, loop, i;
    uint64_t entries;

    boot(1 << 20);
    name = symbol();
    start = symbol();
    asm_begin(&a);
    step = asm_label(&a);
    test = asm_label(&a);
    done = asm_label(&a);
    I(ENTRY, K(descriptor(1, 2, 0, 1, 0, 4, FIX(2), FIX(5), start, FIX(1))));
    I(LDA, 3); I(STORE_JUMP_W, 4, test);
    LABEL(step);
    I(LD_ADDI, 4, 1); I(STA_4);
    LABEL(test);
    I(LD_LESS, 0, 4); I(JUMP_IF_NIL_W, done);
    I(LD_ADD, 1, 2); I(STA_2); I(JUMP, step);
    LABEL(done);
    I(LD_RETURN, 2);
    sum = asm_end(&a, 5);
    defun(name, sum);

    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 1); I(LDA_FIXNUM, 0); I(STA_1);
    LABEL(loop);
    I(LDA_FIXNUM, 3); I(STA_5); I(LDA_FIXNUM, 7); I(STA_6);
    I(CALL_GLOBAL, K(name), 5, 2);
    /* Make the caller's loop long enough to require a wide back edge. */
    for (i = 0; i < 64; i++) {
        I(ADD_FIXNUM, 1);
    }
    I(ADD, 1); I(STA_1);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ_W, 0, loop);
    I(LD_RETURN, 1);
    caller = asm_end(&a, 7);
    CHECK_RESULT(call(caller, 1, FIX(1024)), FIX(1024 * (19 + 64)));
    entries = th->jit_entries;
    /* The first iteration enters SUM from the interpreter. At the back
     * edge we stay native for all 99 calls, including both defaults. */
    CHECK_RESULT(call(caller, 1, FIX(100)), FIX(100 * (19 + 64)));
    CHECK(th->jit_entries == entries + 2);
    CHECK_RESULT(call(sum, 1, FIX(4)), FIX(11));
    CHECK_RESULT(call(sum, 5, FIX(4), FIX(1), FIX(7), start, FIX(2)), FIX(9));
    end();
    return 0;
}

/* After the interpreted ROOT, resume the callee and return natively
 * to the caller. Its BIND-X may itself need to assign a TLS index. */
int test_jit_resume(void)
{
    struct assembler a;
    value x, y, name, f;
    int skip, loop, i;
    uint64_t entries;
    unsigned long collections;

    boot(1 << 20);
    x = symbol();
    y = symbol();
    name = symbol();
    asm_begin(&a);
    skip = asm_label(&a);
    I(ENTRY_EXACT, 1); I(LDA_FIXNUM, -1); I(JUMP_IF_NOT_EQ, 0, skip);
    I(LDA_CONST, K(x)); I(STA_0); I(VALUES, 0, 1); I(THROW, 0);
    LABEL(skip);
    I(CALL_PRIM, MISER_PRIM_ROOT, 0, 1); I(NOT); I(RETURN);
    defun(name, asm_end(&a, 1));
    asm_begin(&a);
    skip = asm_label(&a);
    I(ENTRY, K(descriptor(1, 1, 0, 0, 0, 1, FIX(MISER_ROOT_NIL))));
    I(LDA_FIXNUM, 7); I(BIND, K(x));
    I(MOVE, 1, 6); I(CALL_GLOBAL, K(name), 6, 1); I(JUMP_IF_NOT_NIL, skip);
    I(CALL_PRIM, MISER_PRIM_GC, 1, 1);
    LABEL(skip);
    I(LDA_FIXNUM, 17); I(BIND_X, 0);
    I(CALL_PRIM, MISER_PRIM_SYMBOL_VALUE, 0, 1); I(ADD_FIXNUM, 1);
    I(STA_SPECIAL, K(x)); I(LDA_SPECIAL, K(x)); I(STA_2);
    I(UNBIND, 1); I(LDA_SPECIAL, K(x)); I(UNBIND, 1); I(ADD, 2); I(RETURN);
    f = asm_end(&a, 7);
    for (i = 0; i < 512; i++) {
        CHECK_RESULT(call(f, 1, x), FIX(25));
    }
    entries = th->jit_entries;
    CHECK_RESULT(call(f, 1, y), FIX(36));
    CHECK(th->jit_entries == entries + 3 && th->bsp == th->binds.base);
    CHECK(*special_cell(th, x) == MISER_UNBOUND_MARKER);
    CHECK(*special_cell(th, y) == MISER_UNBOUND_MARKER);
    /* A throw past the native caller must not leave a return address
     * for a later activation; a collection with no retired code keeps
     * the continuation, while retiring dead code drops it. */
    asm_begin(&a);
    skip = asm_label(&a);
    I(ENTRY_EXACT, 1); I(CATCH, 0, skip);
    I(LDA_CONST, K(f)); I(STA_1); I(MOVE, 0, 5); I(LDA_FIXNUM, -1); I(STA_6);
    I(CALL, 1, 5, 2);
    LABEL(skip);
    I(UNCATCH); I(RETURN);
    entries = th->jit_entries;
    CHECK_RESULT(call(asm_end(&a, 7), 1, x), x);
    CHECK(th->jit_entries == entries + 1 && !th->jit_resume.pc && !newest_return(th)->fp &&
          th->bsp == th->binds.base);
    entries = th->jit_entries;
    collections = vm.heap.collections;
    CHECK_RESULT(call(f, 2, x, FIX(MISER_ROOT_T)), FIX(25));
    CHECK(vm.heap.collections == collections + 1 && th->jit_entries == entries + 3);
    CHECK(th->bsp == th->binds.base && !th->jit_resume.pc);
    {
        value saved = *kept_list;

        asm_begin(&a);
        loop = asm_label(&a);
        I(ENTRY_EXACT, 1);
        LABEL(loop);
        I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
        I(LD_RETURN, 0);
        CHECK_RESULT(call(asm_end(&a, 1), 1, FIX(2 * JIT_THRESHOLD)), FIX(0));
        *kept_list = saved;
        thread_reset(th);
        entries = th->jit_entries;
        collections = vm.heap.collections;
        CHECK_RESULT(call(f, 2, x, FIX(MISER_ROOT_T)), FIX(25));
        CHECK(vm.heap.collections == collections + 1 && th->jit_entries == entries + 2);
        CHECK(th->bsp == th->binds.base && !th->jit_resume.pc);
    }

    /* Disable from inside a native loop. The primitive must not jump
     * straight back into the code it just disabled. */
    asm_begin(&a);
    loop = asm_label(&a);
    skip = asm_label(&a);
    I(ENTRY_EXACT, 1); I(LDA_NIL); I(STA_1);
    LABEL(loop);
    I(LDA_FIXNUM, 1); I(JUMP_IF_NOT_EQ, 0, skip);
    I(CALL_PRIM, MISER_PRIM_SET_JIT_ENABLED, 1, 1);
    LABEL(skip);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 0);
    entries = th->jit_entries;
    CHECK_RESULT(call(asm_end(&a, 2), 1, FIX(1024)), FIX(0));
    CHECK(th->jit_entries == entries + 1 && !jit_enabled(th));
    end();
    return 0;
}

/* Exercise both uses of the tagged unsigned masks in native code.
 * Swap in the final check operand only after entering the hot loop. */
int test_jit_unsigned_checks(void)
{
    static const struct {
        int type;
        int64_t max;
    } cases[] = {{MISER_CLASS_U8, UINT8_MAX}, {MISER_CLASS_U16, UINT16_MAX},
                 {MISER_CLASS_U32, UINT32_MAX}};
    struct assembler a;
    size_t i;

    boot(1 << 20);
    exit_on_traps();
    for (i = 0; i < sizeof cases / sizeof cases[0]; i++) {
        value f, max = FIX(cases[i].max), over = FIX(cases[i].max + 1);
        uint64_t entries = th->jit_entries;
        int loop, check;

        asm_begin(&a);
        loop = asm_label(&a);
        check = asm_label(&a);
        I(ENTRY_EXACT, 4);
        LABEL(loop);
        I(LDA_FIXNUM, 1); I(JUMP_IF_NOT_EQ, 0, check); I(MOVE, 3, 1);
        LABEL(check);
        I(LDA, 1); I(CHECK_CLASS, cases[i].type); I(LD_TYPE, 2, cases[i].type); I(STA_4);
        I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
        I(LD_RETURN, 4);
        f = asm_end(&a, 5);
        CHECK_RESULT(call(f, 4, FIX(1024), max, max, max), vm.t);
        CHECK_RESULT(call(f, 4, FIX(4), max, over, max), vm.nil);
        CHECK_RESULT(call(f, 4, FIX(4), max, FIX(-1), max), vm.nil);
        CHECK_RESULT(call(f, 4, FIX(4), max, make_character(0), max), vm.nil);
        CHECK(call(f, 4, FIX(4), max, max, over) == 100 + MISER_TRAP_TYPE_ERROR);
        CHECK(th->jit_entries == entries + 5);
        thread_reset(th);
    }
    end();
    return 0;
}

/* Start with a zero shift. Only the native loop sees the second count.
 * An overflowing left shift must deliver both operands to the handler. */
int test_jit_shift(void)
{
    struct assembler a;
    value f;
    int loop;

    boot(1 << 20);
    asm_begin(&a);
    I(ENTRY_EXACT, 3); I(LDA, 2); I(CONS, 1); I(RETURN);
    set_trap_handler(MISER_TRAP_GENERIC_ARITHMETIC, asm_end(&a, 3));
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 3); I(LDA_FIXNUM, 0); I(STA_3);
    LABEL(loop);
    I(LDA, 3); I(ASH, 0); I(STA_4); I(MOVE, 1, 3);
    I(LD_ADDI, 2, -1); I(STA_2); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 2, loop);
    I(LD_RETURN, 4);
    f = asm_end(&a, 5);
    CHECK_RESULT(call(f, 3, FIX(-3), FIX(-1), FIX(1024)), FIX(-2));
    CHECK_RESULT(call(f, 3, FIX(-1), FIX(61), FIX(2)), FIX(MISER_MOST_NEGATIVE_FIXNUM));
    CHECK_RESULT(call(f, 3, FIX(-7), FIX(MISER_MOST_NEGATIVE_FIXNUM), FIX(2)), FIX(-1));
    CHECK_RESULT(call(f, 3, FIX(1), FIX(-64), FIX(2)), FIX(0));
    CHECK(call(f, 3, FIX(1), FIX(61), FIX(2)) == VM_RETURNED);
    CHECK(is_cons(th->acc) && car(th->acc) == FIX(1) && cdr(th->acc) == FIX(61));
    CHECK(th->jit_entries == 5);
    end();
    return 0;
}

/* Divide in native code. What it can't divide reaches the handler with both
 * operands as they were. */
int test_jit_division(void)
{
    const value least = FIX(MISER_MOST_NEGATIVE_FIXNUM);
    const value cases[][2] = {
        {FIX(7), FIX(0)}, {least, FIX(0)}, {FIX(7), make_character('a')},
        {make_character('a'), FIX(7)}, {least, FIX(-1)},
    };
    struct assembler a;
    value f, handler;
    int loop, remainder, i;

    for (remainder = 0; remainder < 2; remainder++) {
        boot(1 << 20);
        asm_begin(&a);
        I(ENTRY_EXACT, 3); I(LDA, 2); I(CONS, 1); I(RETURN);
        handler = asm_end(&a, 3);
        set_trap_handler(MISER_TRAP_GENERIC_ARITHMETIC, handler);
        set_trap_handler(MISER_TRAP_DIVISION_BY_ZERO, handler);
        asm_begin(&a);
        loop = asm_label(&a);
        I(ENTRY_EXACT, 3);
        LABEL(loop);
        I(LDA, 1);
        if (remainder) {
            I(REMAINDER, 0);
        } else {
            I(QUOTIENT, 0);
        }
        I(STA_3);
        I(LD_ADDI, 2, -1); I(STA_2); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 2, loop);
        I(LD_RETURN, 3);
        f = asm_end(&a, 4);
        CHECK_RESULT(call(f, 3, FIX(-7), FIX(2), FIX(1024)), remainder ? FIX(-1) : FIX(-3));
        CHECK_RESULT(call(f, 3, FIX(7), FIX(-1), FIX(2)), remainder ? FIX(0) : FIX(-7));
        CHECK_RESULT(call(f, 3, FIX(7), least, FIX(2)), remainder ? FIX(7) : FIX(0));
        if (remainder) {
            CHECK_RESULT(call(f, 3, least, FIX(-1), FIX(2)), FIX(0));
        }
        CHECK(th->jit_entries == 3u + remainder);
        for (i = 0; i < 5 - remainder; i++) {
            uint64_t entries;

            /* Leaving native code early stops its use for a while. */
            CHECK(call(f, 3, FIX(7), FIX(2), FIX(1024)) == VM_RETURNED);
            entries = th->jit_entries;
            CHECK(call(f, 3, cases[i][0], cases[i][1], FIX(2)) == VM_RETURNED);
            CHECK(is_cons(th->acc) && car(th->acc) == cases[i][0] && cdr(th->acc) == cases[i][1]);
            CHECK(th->jit_entries == entries + 1);
        }
        end();
    }
    return 0;
}

/* Convert octets through character codes. The last code fits a character
 * but not a byte when the divisor changes. Don't truncate it on a miss. */
int test_jit_bytes(void)
{
    struct assembler a;
    value f, input, output;
    unsigned char *src, *dst;
    int loop, i;

    boot(1 << 20);
    exit_on_traps();
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 3); I(LDA_FIXNUM, 0); I(STA_3);
    LABEL(loop);
    I(LDA, 3); I(BYTE_REF, 0); I(STA_4); I(LDA_CONST, K(FIX(200))); I(REMAINDER, 4);
    I(STA_4); I(LDA_FIXNUM, 1); I(ASH, 4); I(STLD4, 0x24); I(NEGATE); I(QUOTIENT, 4);
    I(CODE_CHAR); I(CHAR_CODE); I(BYTE_SET, 1, 3);
    I(LD_ADDI, 3, 1); I(STLD4, 0x03); I(BYTE_LENGTH); I(JUMP_IF_NOT_EQ, 3, loop);
    I(LD_RETURN, 1);
    f = asm_end(&a, 5);
    input = keep(alloc_object(th, MISER_WIDETAG_U8_VECTOR, 1024));
    output = keep(alloc_object(th, MISER_WIDETAG_U8_VECTOR, 1024));
    src = (unsigned char *)(obj(input) + 1);
    dst = (unsigned char *)(obj(output) + 1);
    memset(src, 201, 1023);
    src[1023] = 199;
    CHECK_RESULT(call(f, 3, input, output, FIX(-2)), output);
    CHECK(th->jit_entries == 1 && dst[1023] == 199);
    CHECK(call(f, 3, input, output, FIX(-1)) == 100 + MISER_TRAP_TYPE_ERROR);
    for (i = 0; i < 1023; i++) {
        CHECK(dst[i] == 2);
    }
    CHECK(dst[1023] == 199);
    end();
    return 0;
}

/* Switch from inline ASCII to an indirect UTF-8 buffer after warm-up.
 * The alternate entry to CHAR-CODE still takes a tagged character. */
int test_jit_characters(void)
{
    struct assembler a;
    int loop, read_string, code;
    size_t span;
    const unsigned char *header;
    value f, s, unicode;

    boot(1 << 20);
    exit_on_traps();
    s = keep(make_string(th, "az", 2));
    unicode = keep(make_string(th, "a\xce\xbb", 3));
    asm_begin(&a);
    loop = asm_label(&a);
    read_string = asm_label(&a);
    code = asm_label(&a);
    I(ENTRY_EXACT, 4);
    LABEL(loop);
    I(LDA, 1); I(SCHAR, 0); I(CHECK_CLASS, MISER_CLASS_CHARACTER);
    I(LD_TYPE, 2, MISER_CLASS_CHARACTER); I(JUMP_IF_NIL, read_string);
    I(LDA, 2); I(JUMP, code);
    LABEL(read_string);
    I(LDA, 1); I(SCHAR, 0);
    LABEL(code);
    I(CHAR_CODE); I(STA_4);
    I(LD_ADDI, 3, -1); I(STA_3); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 3, loop);
    span = a.length - (size_t)a.labels[loop];
    I(LD_RETURN, 4);
    f = asm_end(&a, 5);
    CHECK_RESULT(call(f, 4, s, FIX(1), vm.nil, FIX(1024)), FIX('z'));
    CHECK(th->jit_entries == 1);
    CHECK_RESULT(call(f, 4, unicode, FIX(1), FIX(0), FIX(8)), FIX(0x3bb));
    CHECK(vector_set(th, s, FIX(1), make_character(0x10000)) == PRIM_OK);
    CHECK(obj(s)[0] & HEADER_FLAG(MISER_FLAG_INDIRECT));
    CHECK_RESULT(call(f, 4, s, FIX(1), vm.nil, FIX(8)), FIX(0x10000));
    CHECK_RESULT(call(f, 4, s, FIX(1), make_character('!'), FIX(8)), FIX('!'));
    CHECK(th->jit_entries == 4);
    header = template_code(template_of(f)) + a.labels[loop];
    th->pc = header;
    th->fp = th->regs.base;
    th->sp = th->fp + 5;
    th->fp[0] = s;
    th->fp[1] = FIX(-1);
    th->fp[2] = vm.nil;
    th->fp[3] = FIX(8);
    th->fp[4] = vm.nil;
    jit_run(th, template_of(f), span);
    CHECK(th->pc == header + 2 && *th->pc == MISER_OP_SCHAR && th->acc == FIX(-1));
    end();
    return 0;
}

/* Copy into a fresh string. The last allocation can require the large
 * object path, and a change of encoding can require a string buffer. */
int test_jit_vector_copy(void)
{
    struct assembler a;
    value f, source;
    int loop, copy;

    boot(1 << 20);
    exit_on_traps();
    source = keep(make_string(th, "abcdefgh", 8));
    asm_begin(&a);
    loop = asm_label(&a);
    copy = asm_label(&a);
    I(ENTRY_EXACT, 3); I(LDA_FIXNUM, 0); I(STA_4); I(STA_6); I(MOVE, 1, 5);
    I(LDA_FIXNUM, 8); I(STA_7); I(STA_8);
    LABEL(loop);
    I(LDA_FIXNUM, 1); I(JUMP_IF_NOT_EQ, 0, copy); I(MOVE, 2, 8);
    LABEL(copy);
    I(LDA, 8); I(ALLOCATE_VECTOR, MISER_WIDETAG_STRING); I(STA_3);
    I(CALL_PRIM, MISER_PRIM_REPLACE_VECTOR, 3, 5); I(STA_3);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 3);
    f = asm_end(&a, 9);
    CHECK(call(f, 3, FIX(512), source, FIX(8)) == VM_RETURNED);
    CHECK(th->jit_entries == 1 && th->acc != source && string_char(th, th->acc, 7) == 'h');
    CHECK(call(f, 3, FIX(2), source, FIX(MISER_LARGE_OBJECT_BYTES)) == VM_RETURNED);
    CHECK(th->jit_entries == 3 && (obj(th->acc)[0] & HEADER_FLAG(MISER_FLAG_LARGE)));
    CHECK(call(f, 3, FIX(2), source, FIX(7)) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
    thread_reset(th);
    CHECK(vector_set(th, source, FIX(7), make_character(0x3BB)) == PRIM_OK);
    CHECK(call(f, 3, FIX(2), source, FIX(8)) == VM_RETURNED);
    CHECK(string_char(th, th->acc, 7) == 0x3BB);
    end();
    return 0;
}

/* A sampled 64-bit vector can hold a fixnum at warm-up and a bignum on
 * the next read. In particular, a high unsigned bit is never a sign. */
int test_jit_wide_elements(void)
{
    struct assembler a;
    int signedp, i;

    boot(1 << 20);
    exit_on_traps();
    for (signedp = 0; signedp <= 1; signedp++) {
        unsigned tag = signedp ? MISER_WIDETAG_S64_VECTOR : MISER_WIDETAG_U64_VECTOR;
        value v = keep(alloc_object(th, tag, 2)), f;
        int64_t small = signedp ? MISER_MOST_NEGATIVE_FIXNUM : (int64_t)MISER_MOST_POSITIVE_FIXNUM;
        uint64_t large = signedp ? (uint64_t)(small - 1) : UINT64_MAX;
        uint64_t entries = th->jit_entries;

        obj(v)[1] = (uint64_t)small;
        obj(v)[2] = large;
        asm_begin(&a);
        I(ENTRY, K(descriptor(2, 0, 0, 0, 0, 0)));
        I(LDA, 1); I(AREF1, 0); I(RETURN);
        f = asm_end(&a, 2);
        for (i = 0; i < JIT_THRESHOLD; i++) {
            CHECK_RESULT(call(f, 2, v, FIX(0)), FIX(small));
        }
        CHECK(call(f, 2, v, FIX(1)) == VM_RETURNED && is_type(th->acc, MISER_WIDETAG_BIGNUM));
        CHECK(th->jit_entries == entries + 2 && obj(th->acc)[1] == large);
        CHECK(signedp || (header_info(obj(th->acc)[0]) == 2 && obj(th->acc)[2] == 0));
    }
    end();
    return 0;
}

/* Scale in place, including both zero signs and a last product outside
 * the flonum range. A failed store must leave the destination intact. */
int test_jit_vectors(void)
{
    struct assembler a;
    value f, v, x, plane, view;
    uintptr_t before;
    int loop;
    uint64_t entries;

    boot(1 << 20);
    exit_on_traps();
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 3); I(LDA_FIXNUM, 0); I(STA_3);
    LABEL(loop);
    I(LD_AREF1, 3, 1); I(MUL, 2); I(SET_AREF1, 1, 3);
    I(LD_ADDI, 3, 1); I(STA_3); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 1);
    f = asm_end(&a, 4);
    v = keep(alloc_object(th, MISER_WIDETAG_DOUBLE_FLOAT_VECTOR, 1024));
    CHECK(vector_set(th, v, FIX(1020), flonum_encode(1.5)) == PRIM_OK);
    CHECK(vector_set(th, v, FIX(1021), flonum_encode(-0.0)) == PRIM_OK);
    CHECK(vector_set(th, v, FIX(1023), flonum_encode(0x1p-254)) == PRIM_OK);
    before = th->small.ptr;
    CHECK_RESULT(call(f, 3, FIX(1024), v, flonum_encode(-0.5)), v);
    /* Only reading the stored result as a Lisp value needs a box. */
    CHECK(th->jit_entries == 1 && th->small.ptr == before);
    CHECK(vector_ref(th, v, FIX(1020), &x) == PRIM_OK && x == flonum_encode(-0.75));
    CHECK(vector_ref(th, v, FIX(1021), &x) == PRIM_OK && x == MISER_FLONUM_POSITIVE_ZERO);
    CHECK(vector_ref(th, v, FIX(1022), &x) == PRIM_OK && x == MISER_FLONUM_NEGATIVE_ZERO);
    CHECK(vector_ref(th, v, FIX(1023), &x) == PRIM_OK && is_type(x, MISER_WIDETAG_DOUBLE_FLOAT));
    CHECK(bits_double(obj(x)[MISER_DOUBLE_FLOAT_BITS]) == -0x1p-255);

    v = keep(alloc_object(th, MISER_WIDETAG_SINGLE_FLOAT_VECTOR, 1024));
    CHECK(vector_set(th, v, FIX(1023), make_single_float(1.25f)) == PRIM_OK);
    CHECK_RESULT(call(f, 3, FIX(1024), v, make_single_float(-2.0f)), v);
    CHECK(th->jit_entries == 2);
    CHECK(vector_ref(th, v, FIX(1022), &x) == PRIM_OK && x == make_single_float(-0.0f));
    CHECK(vector_ref(th, v, FIX(1023), &x) == PRIM_OK && x == make_single_float(-2.5f));

    /* Follow both displacements, ignore the fill pointer, and recheck
     * the inner array's extent when it changes between calls. */
    plane = keep(alloc_object(th, MISER_WIDETAG_ARRAY_HEADER, 2));
    obj(plane)[MISER_ARRAY_HEADER_DATA] = v;
    obj(plane)[MISER_ARRAY_HEADER_DISPLACEMENT] = FIX(4);
    obj(plane)[MISER_ARRAY_HEADER_FIXED_WORDS] = FIX(2);
    obj(plane)[MISER_ARRAY_HEADER_FIXED_WORDS + 1] = FIX(510);
    view = keep(alloc_object(th, MISER_WIDETAG_ARRAY_HEADER, 1));
    obj(view)[MISER_ARRAY_HEADER_DATA] = plane;
    obj(view)[MISER_ARRAY_HEADER_DISPLACEMENT] = FIX(20);
    obj(view)[MISER_ARRAY_HEADER_FILL_POINTER] = FIX(1);
    obj(view)[MISER_ARRAY_HEADER_FIXED_WORDS] = FIX(1000);
    entries = th->jit_entries;
    CHECK_RESULT(call(f, 3, FIX(1000), view, make_single_float(-2.0f)), view);
    CHECK(th->jit_entries == entries + 1);
    CHECK(vector_ref(th, v, FIX(1023), &x) == PRIM_OK && x == make_single_float(5.0f));
    obj(plane)[MISER_ARRAY_HEADER_FIXED_WORDS + 1] = FIX(509);
    CHECK(call(f, 3, FIX(1000), view, make_single_float(2.0f)) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
    CHECK(vector_ref(th, v, FIX(1023), &x) == PRIM_OK && x == make_single_float(5.0f));
    thread_reset(th);

    /* The complex path must run the installed handler, not assume
     * multiplication. Return the left operand and the right imaginary
     * part as a new complex, allocating through the native caller. */
    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(LDA_FIXNUM, 1); I(STA_2);
    I(CALL_PRIM, MISER_PRIM_COMPLEX_PART, 1, 2); I(STA_1);
    I(CALL_PRIM, MISER_PRIM_FLOAT_COMPLEX, 0, 2); I(RETURN);
    set_trap_handler(MISER_TRAP_GENERIC_MUL, asm_end(&a, 3));
    v = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 1024));
    x = primitive(MISER_PRIM_FLOAT_COMPLEX, flonum_encode(5.0), flonum_encode(-3.0), 0, 0);
    for (int i = 1; i <= 1024; i++) {
        obj(v)[i] = x;
    }
    CHECK_RESULT(call(f, 3, FIX(1024), v, flonum_encode(2.0)), v);
    x = obj(v)[1024];
    CHECK(is_type(x, MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT));
    CHECK(bits_double(obj(x)[MISER_COMPLEX_DOUBLE_FLOAT_REAL]) == 2.0);
    CHECK(bits_double(obj(x)[MISER_COMPLEX_DOUBLE_FLOAT_IMAG]) == -3.0);

    v = keep(alloc_object(th, MISER_WIDETAG_U8_VECTOR, 1024));
    CHECK(vector_set(th, v, FIX(1023), FIX(200)) == PRIM_OK);
    CHECK(call(f, 3, FIX(1024), v, FIX(2)) == 100 + MISER_TRAP_ELEMENT_TYPE_ERROR);
    CHECK(vector_ref(th, v, FIX(1023), &x) == PRIM_OK && x == FIX(200));
    end();
    return 0;
}

/* Element i of v, or 0. */
static value element(value v, int i)
{
    value x;

    return vector_ref(th, v, FIX(i), &x) == PRIM_OK ? x : 0;
}

/* Store first as element 0 of v and rest as elements 1 to n - 1, those
 * in native code that has only filled the vector warm with zero. The
 * status is that of the call, or 0 if native code did not run. */
static int fill_natively(value warm, value zero, value v, int n, value first, value rest)
{
    struct assembler a;
    uint64_t entries = th->jit_entries;
    value f;
    int loop, status;

    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 4); I(LDA_FIXNUM, 0); I(STA_4);
    LABEL(loop);
    I(LDA, 2); I(SET_AREF1, 1, 4); I(MOVE, 3, 2);
    I(LD_ADDI, 4, 1); I(STA_4); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 1);
    f = asm_end(&a, 5);
    if (call(f, 4, FIX(1024), warm, zero, zero) != VM_RETURNED) {
        return 0;
    }
    status = call(f, 4, FIX(n), v, first, rest);
    return th->jit_entries == entries + 2 ? status : 0;
}

/* A vector of integers takes both ends of its range from native code
 * and refuses what lies just outside them, leaving the element as it
 * was. A vector of floats takes floats of its format, boxed or not.
 * Code that first met another kind of vector does the same. */
int test_jit_stores(void)
{
    static const struct {
        unsigned tag;
        int64_t low, high;
    } kinds[] = {
        {MISER_WIDETAG_U8_VECTOR, 0, UINT8_MAX},
        {MISER_WIDETAG_S8_VECTOR, INT8_MIN, INT8_MAX},
        {MISER_WIDETAG_U16_VECTOR, 0, UINT16_MAX},
        {MISER_WIDETAG_S16_VECTOR, INT16_MIN, INT16_MAX},
        {MISER_WIDETAG_U32_VECTOR, 0, UINT32_MAX},
        {MISER_WIDETAG_S32_VECTOR, INT32_MIN, INT32_MAX},
        {MISER_WIDETAG_U64_VECTOR, 0, MISER_MOST_POSITIVE_FIXNUM},
        {MISER_WIDETAG_S64_VECTOR, MISER_MOST_NEGATIVE_FIXNUM, MISER_MOST_POSITIVE_FIXNUM},
    };
    enum { KINDS = sizeof kinds / sizeof *kinds, SIMPLE = KINDS };
    value warm[KINDS + 1], vectors[KINDS + 1], pair, doubles, singles, boxed, v, x;
    value zero = flonum_encode(0.0), zero32 = make_single_float(0.0f);
    int k;

    boot(1 << 20);
    exit_on_traps();
    pair = keep(make_cons(th, vm.nil, vm.nil));
    for (k = 0; k <= KINDS; k++) {
        unsigned tag = k == SIMPLE ? MISER_WIDETAG_SIMPLE_VECTOR : kinds[k].tag;

        warm[k] = keep(alloc_object(th, tag, 1024));
        vectors[k] = keep(alloc_object(th, tag, 8));
    }
    for (k = 0; k < KINDS; k++) {
        value w = warm[k], low = FIX(kinds[k].low), high = FIX(kinds[k].high);
        int narrow = k < KINDS - 2;

        v = vectors[k];
        CHECK_RESULT(fill_natively(w, FIX(0), v, 4, low, high), v);
        CHECK(element(v, 0) == low && element(v, 3) == high && element(v, 4) == FIX(0));
        CHECK_RESULT(fill_natively(w, FIX(0), v, 8, high, low), v);
        CHECK(element(v, 0) == high && element(v, 1) == low && element(v, 7) == low);
        if (narrow || kinds[k].low == 0) {
            CHECK(fill_natively(w, FIX(0), v, 4, high, FIX(kinds[k].low - 1)) ==
                  100 + MISER_TRAP_ELEMENT_TYPE_ERROR);
        }
        if (narrow) {
            CHECK(fill_natively(w, FIX(0), v, 4, high, FIX(kinds[k].high + 1)) ==
                  100 + MISER_TRAP_ELEMENT_TYPE_ERROR);
        }
        CHECK(fill_natively(w, FIX(0), v, 4, high, pair) == 100 + MISER_TRAP_ELEMENT_TYPE_ERROR);
        CHECK(element(v, 1) == low);
        CHECK(fill_natively(w, FIX(0), v, 9, high, high) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
        CHECK(element(v, 7) == high);
    }
    CHECK_RESULT(fill_natively(warm[SIMPLE], FIX(0), vectors[SIMPLE], 4, FIX(1), pair),
                 vectors[SIMPLE]);
    CHECK(element(vectors[SIMPLE], 0) == FIX(1) && element(vectors[SIMPLE], 3) == pair &&
          element(vectors[SIMPLE], 4) == vm.nil);
    CHECK(fill_natively(warm[SIMPLE], FIX(0), vectors[SIMPLE], 9, vm.t, vm.t) ==
          100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
    CHECK(element(vectors[SIMPLE], 7) == vm.t);

    doubles = keep(alloc_object(th, MISER_WIDETAG_DOUBLE_FLOAT_VECTOR, 1024));
    v = keep(alloc_object(th, MISER_WIDETAG_DOUBLE_FLOAT_VECTOR, 8));
    boxed = keep(make_double(th, 0x1p-255));
    CHECK(is_type(boxed, MISER_WIDETAG_DOUBLE_FLOAT));
    CHECK_RESULT(fill_natively(doubles, zero, v, 4, flonum_encode(1.5), flonum_encode(-0.0)), v);
    CHECK(element(v, 0) == flonum_encode(1.5) && element(v, 3) == flonum_encode(-0.0) &&
          element(v, 4) == zero);
    CHECK_RESULT(fill_natively(doubles, zero, v, 4, flonum_encode(1.5), boxed), v);
    x = element(v, 3);
    CHECK(is_type(x, MISER_WIDETAG_DOUBLE_FLOAT) &&
          bits_double(obj(x)[MISER_DOUBLE_FLOAT_BITS]) == 0x1p-255);
    CHECK(fill_natively(doubles, zero, v, 4, flonum_encode(2.5), FIX(1)) ==
          100 + MISER_TRAP_ELEMENT_TYPE_ERROR);
    CHECK(fill_natively(doubles, zero, v, 4, flonum_encode(2.5), make_single_float(1.0f)) ==
          100 + MISER_TRAP_ELEMENT_TYPE_ERROR);
    x = element(v, 1);
    CHECK(element(v, 0) == flonum_encode(2.5) && is_type(x, MISER_WIDETAG_DOUBLE_FLOAT));
    singles = keep(alloc_object(th, MISER_WIDETAG_SINGLE_FLOAT_VECTOR, 1024));
    v = keep(alloc_object(th, MISER_WIDETAG_SINGLE_FLOAT_VECTOR, 8));
    CHECK_RESULT(fill_natively(singles, zero32, v, 4, make_single_float(1.25f),
                               make_single_float(-2.5f)), v);
    CHECK(element(v, 0) == make_single_float(1.25f) && element(v, 3) == make_single_float(-2.5f) &&
          element(v, 4) == zero32);
    CHECK(fill_natively(singles, zero32, v, 4, make_single_float(1.0f), flonum_encode(1.0)) ==
          100 + MISER_TRAP_ELEMENT_TYPE_ERROR);
    CHECK(element(v, 0) == make_single_float(1.0f) && element(v, 1) == make_single_float(-2.5f));

    /* Code that expects one kind of vector still serves the next. */
    for (k = 0; k <= KINDS; k++) {
        v = vectors[(k + 1) % (KINDS + 1)];
        CHECK_RESULT(fill_natively(warm[k], FIX(0), v, 8, FIX(1), FIX(2)), v);
        CHECK(element(v, 0) == FIX(1) && element(v, 7) == FIX(2));
    }
    CHECK(fill_natively(warm[SIMPLE], FIX(0), vectors[0], 4, FIX(1), FIX(256)) ==
          100 + MISER_TRAP_ELEMENT_TYPE_ERROR);
    CHECK(element(vectors[0], 1) == FIX(2));
    end();
    return 0;
}
#endif

int test_branch_widths(void)
{
    struct assembler a;
    int wide, i, hit, test;
    value list, f, unbound = MISER_UNBOUND_MARKER;

    boot(1 << 20);
    exit_on_traps();
    list = keep(make_cons(th, FIX(1), vm.nil));
    for (wide = 0; wide <= 1; wide++) {
        int loop, done;

        /* The short branches span exactly +127 and -128 bytes. */
        asm_begin(&a);
        loop = asm_label(&a);
        done = asm_label(&a);
        I(ENTRY_EXACT, 1);
        LABEL(loop);
        I(LDA, 0); I(wide ? JUMP_IF_NIL_W : JUMP_IF_NIL, done);
        for (i = 0; i < (wide ? 256 : 120); i++) {
            I(NOP);
        }
        I(CDR); I(wide ? STORE_JUMP_W : STORE_JUMP, 0, loop);
        I(LDA_FIXNUM, -1); I(RETURN);
        LABEL(done);
        I(LD_RETURN, 0);
        CHECK_RESULT(call(asm_end(&a, 1), 1, list), vm.nil);
    }

    /* Fall through all four tests, then take each wide back edge alone
     * by changing one argument or omitting the optional one. */
    asm_begin(&a);
    hit = asm_label(&a);
    test = asm_label(&a);
    I(ENTRY, K(descriptor(3, 1, 0, 0, 0, 1, unbound)));
    I(JUMP_W, test);
    LABEL(hit);
    I(LDA_T); I(RETURN);
    for (i = 0; i < 256; i++) {
        I(NOP);
    }
    LABEL(test);
    I(LDA, 0); I(JUMP_IF_NOT_NIL_W, hit);
    I(LDA_T); I(JUMP_IF_EQ_W, 1, hit);
    I(JUMP_IF_NOT_EQ_W, 2, hit);
    I(JUMP_IF_UNBOUND_W, 3, hit);
    I(LDA_NIL); I(RETURN);
    f = asm_end(&a, 4);
#ifdef MISER_JIT
    /* Exercise each wide conditional in the same compiled body. */
    for (i = 0; i < JIT_THRESHOLD; i++) {
        CHECK_RESULT(call(f, 4, vm.nil, vm.nil, vm.t, vm.nil), vm.nil);
    }
    CHECK(th->jit_entries > 0);
#endif
    CHECK_RESULT(call(f, 4, vm.nil, vm.nil, vm.t, vm.nil), vm.nil);
    CHECK_RESULT(call(f, 4, vm.t, vm.nil, vm.t, vm.nil), vm.t);
    CHECK_RESULT(call(f, 4, vm.nil, vm.t, vm.t, vm.nil), vm.t);
    CHECK_RESULT(call(f, 4, vm.nil, vm.nil, vm.nil, vm.nil), vm.t);
    CHECK_RESULT(call(f, 3, vm.nil, vm.nil, vm.t), vm.t);
    end();
    return 0;
}

/* Jump to a shared arm, fall through, or take an exit past the end of
 * the hot loop. A non-fixnum with the same payload must miss. */
int test_switch(void)
{
    struct assembler a;
    int loop, step, done, wide, i;
    value f;

    boot(1 << 20);
    for (wide = 0; wide <= 1; wide++) {
        asm_begin(&a);
        loop = asm_label(&a);
        step = asm_label(&a);
        done = asm_label(&a);
        for (i = 0; i < 256; i++) {
            K(FIX(10));
        }
        I(ENTRY_EXACT, 2);
        LABEL(loop);
        I(LDA, 0); I(SWITCH, K(FIX(-2)), 4);
        I(wide ? JUMP_W : JUMP, step);
        I(wide ? JUMP_W : JUMP, step);
        I(wide ? JUMP_W : JUMP, done);
        I(wide ? JUMP_W : JUMP, step);
        I(LDA_NIL); I(RETURN);
        LABEL(step);
        I(LD_ADDI, 1, -1); I(STA_1);
        I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 1, loop);
        LABEL(done);
        I(LD_RETURN, 1);
        f = asm_end(&a, 2);
        CHECK_RESULT(call(f, 2, FIX(-2), FIX(1024)), FIX(0));
        CHECK_RESULT(call(f, 2, FIX(1), FIX(1024)), FIX(0));
#ifdef MISER_JIT
        for (i = 0; i < JIT_THRESHOLD; i++) {
            CHECK_RESULT(call(f, 2, FIX(0), FIX(42)), FIX(42));
        }
#endif
        CHECK_RESULT(call(f, 2, FIX(0), FIX(42)), FIX(42));
        CHECK_RESULT(call(f, 2, FIX(-3), FIX(42)), vm.nil);
        CHECK_RESULT(call(f, 2, FIX(2), FIX(42)), vm.nil);
        CHECK_RESULT(call(f, 2, make_character(0), FIX(42)), vm.nil);
    }
#ifdef MISER_JIT
    CHECK(th->jit_entries > 0);
#endif
    end();
    return 0;
}

/* The handler returns the undefined name. Both calls must resume just
 * past their operands; defining the cell makes the tail call skip CONS. */
int test_global_call_frames(void)
{
    struct assembler a;
    value f, cell, name, caller;
    int kcell;

    boot(1 << 20);
    exit_on_traps();
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LD_RETURN, 0);
    set_trap_handler(MISER_TRAP_UNDEFINED_FUNCTION, asm_end(&a, 1));
    f = symbol();
    name = keep(make_cons(th, f, vm.nil));
    name = keep(make_cons(th, symbol(), name));
    cell = keep(alloc_object(th, MISER_WIDETAG_FUNCTION_CELL, 0));
    obj(cell)[MISER_FUNCTION_CELL_NAME] = name;
    obj(cell)[MISER_FUNCTION_CELL_FUNCTION] = vm.roots[MISER_ROOT_UNDEFINED_FUNCTION];
    asm_begin(&a);
    kcell = K(cell);
    I(ENTRY_EXACT, 0);
    I(LDA_T); I(STA_4);
    I(CALL_GLOBAL, K(f), 4, 1);
    I(STA_0);
    I(TAIL_CALL_GLOBAL, kcell, 0, 0);
    I(CONS, 0); I(RETURN);
    caller = asm_end(&a, 11);
    CHECK(call(caller, 0) == VM_RETURNED && is_cons(th->acc));
    CHECK(car(th->acc) == f && cdr(th->acc) == name);
    obj(cell)[MISER_FUNCTION_CELL_FUNCTION] = returner(2);
    CHECK_RESULT(call(caller, 0), FIX(10));
    CHECK(th->mv_count == 2 && th->mv_buf[0] == FIX(11));
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LD_RETURN, 0);
    defun(f, asm_end(&a, 1));
    asm_begin(&a);
    I(ENTRY_EXACT, 1);
    I(TAIL_CALL_GLOBAL, K(f), 0, 1); /* Forward R0 in place. */
    I(RETURN_MV);
    CHECK_RESULT(call(asm_end(&a, 1), 1, FIX(42)), FIX(42));
    end();
    return 0;
}

/* The wide forms of VALUES, MV-BIND, APPLY, MV-CALL, their tail forms,
 * CALL-PRIM, and PROTECT reach registers above 255. The function g
 * returns its arguments as the digits of a decimal number. Register 0
 * collects results, most recent first. */
int test_wide_forms(void)
{
    struct assembler a;
    value g, list3, tag;
    int loop, done, clean, land;

    boot(1 << 20);
    exit_on_traps();
    asm_begin(&a);
    loop = asm_label(&a);
    done = asm_label(&a);
    I(ENTRY, K(descriptor(0, 0, 1, 0, 0, 0)));
    I(LDA_FIXNUM, 0); I(STA, 1);
    LABEL(loop);
    I(LDA, 0); I(JUMP_IF_NIL, done);
    I(LDA_FIXNUM, 10); I(MUL, 1); I(STA, 1);
    I(LDA, 0); I(CAR); I(ADD, 1); I(STA, 1);
    I(LDA, 0); I(CDR); I(STA, 0);
    I(JUMP, loop);
    LABEL(done);
    I(LDA, 1); I(RETURN);
    g = asm_end(&a, 2);
    list3 = keep(make_cons(th, FIX(1), make_cons(th, FIX(2), make_cons(th, FIX(3), vm.nil))));
    tag = symbol();

    /* Registers 280 to 282 hold 1, 2, and 3, and calls pass their
     * arguments from register 400. */
    asm_begin(&a);
    clean = asm_label(&a);
    land = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_NIL); I(STA, 0);
    I(LDA_CONST, K(g)); I(STA_W, 260);
    I(LDA_FIXNUM, 1); I(STA_W, 280); I(LDA_FIXNUM, 2); I(STA_W, 281); I(LDA_FIXNUM, 3); I(STA_W, 282);
    I(LDA_FIXNUM, 0); I(STA_W, 400);
    I(VALUES_W, 280, 3); I(MV_BIND_W, 270, 3); I(MV_CALL_W, 260, 400, 1); push_acc(&a);
    I(LDA_W, 270); push_acc(&a); I(LDA_W, 271); push_acc(&a); I(LDA_W, 272); push_acc(&a);
    I(LDA_FIXNUM, 9); I(STA_W, 400); I(LDA_CONST, K(list3)); I(STA_W, 401);
    I(APPLY_W, 260, 400, 2); push_acc(&a);
    I(LDA_FIXNUM, 20); I(STA_W, 400); I(LDA_FIXNUM, 22); I(STA_W, 401);
    I(CALL_PRIM_W, MISER_PRIM_INTEGER_ADD, 400, 2); push_acc(&a);
    /* (catch 'tag (unwind-protect (throw 'tag 7))), whose cleanup finds
     * the pending exit in register 290. */
    I(LDA_CONST, K(tag)); I(STA, 6); I(CATCH, 6, land);
    I(PROTECT_W, 290, clean);
    I(LDA_FIXNUM, 7); I(STA, 7); I(VALUES, 7, 1); I(THROW, 6);
    LABEL(clean);
    I(MOVE_W, 290, 5); I(CLEANUP_END, 5);
    I(LDA_FIXNUM, 99); push_acc(&a);
    LABEL(land);
    I(UNCATCH); push_acc(&a);
    I(LDA, 0); I(RETURN);
    CHECK_LIST(call(asm_end(&a, 420), 0), FIX(7), FIX(42), FIX(9123), FIX(3), FIX(2), FIX(1),
               FIX(123));

    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CONST, K(g)); I(STA_W, 260);
    I(LDA_FIXNUM, 9); I(STA_W, 400); I(LDA_CONST, K(list3)); I(STA_W, 401);
    I(TAIL_APPLY_W, 260, 400, 2); I(RETURN_MV);
    CHECK_RESULT(call(asm_end(&a, 420), 0), FIX(9123));

    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CONST, K(g)); I(STA_W, 260);
    I(LDA_FIXNUM, 0); I(STA_W, 400);
    I(LDA_FIXNUM, 1); I(STA_W, 280); I(LDA_FIXNUM, 2); I(STA_W, 281); I(LDA_FIXNUM, 3); I(STA_W, 282);
    I(VALUES_W, 280, 3); I(TAIL_MV_CALL_W, 260, 400, 1); I(RETURN_MV);
    CHECK_RESULT(call(asm_end(&a, 420), 0), FIX(123));

    /* LDA-GLOBAL, STA-GLOBAL, and their wide forms access the symbol's
     * value slot directly, and trap UNBOUND-VARIABLE if unbound. */
    {
        value sym = symbol(), unb = symbol();
        int i;

        asm_begin(&a);
        I(ENTRY_EXACT, 0);
        I(LDA_FIXNUM, 31); I(STA_GLOBAL, K(sym));
        I(LDA_GLOBAL, K(sym)); I(ADD_FIXNUM, 11); I(STA_GLOBAL, K(sym));
        I(LDA_GLOBAL, K(sym)); I(RETURN);
        CHECK_RESULT(call(asm_end(&a, 0), 0), FIX(42));
        CHECK(obj(sym)[MISER_SYMBOL_VALUE] == FIX(42));

        asm_begin(&a);
        for (i = 0; i < 260; i++) {
            K(FIX(i));
        }
        I(ENTRY_EXACT, 0);
        I(LDA_FIXNUM, 99); I(STA_GLOBAL_W, K(sym));
        I(LDA_GLOBAL_W, K(sym)); I(RETURN);
        CHECK_RESULT(call(asm_end(&a, 0), 0), FIX(99));
        CHECK(obj(sym)[MISER_SYMBOL_VALUE] == FIX(99));

        asm_begin(&a);
        I(ENTRY_EXACT, 0);
        I(LDA_GLOBAL, K(unb)); I(RETURN);
        CHECK(call(asm_end(&a, 0), 0) == 100 + MISER_TRAP_UNBOUND_VARIABLE);
        thread_reset(th);

        /* SET-SYMBOL-GLOBAL / SYMBOL-GLOBAL-P and BIND enforcement. */
        {
            value gsym = symbol(), bsym = symbol();
            value *bsp_before = th->bsp;

            CHECK(primitive(MISER_PRIM_SYMBOL_GLOBAL_P, gsym, 0, 0, 0) == vm.nil);
            CHECK(primitive(MISER_PRIM_SET_SYMBOL_GLOBAL, gsym, vm.t, 0, 0) == vm.t);
            CHECK(primitive(MISER_PRIM_SYMBOL_GLOBAL_P, gsym, 0, 0, 0) == vm.t);

            /* BIND, BIND-W, and BIND-X on a global symbol trap before touching bsp. */
            asm_begin(&a);
            I(ENTRY_EXACT, 0);
            I(LDA_FIXNUM, 7); I(BIND, K(gsym)); I(UNBIND, 1); I(RETURN);
            CHECK(call(asm_end(&a, 0), 0) == 100 + MISER_TRAP_BIND_GLOBAL_VARIABLE);
            CHECK(th->bsp == bsp_before && tls_index(gsym) == 0);
            thread_reset(th);

            asm_begin(&a);
            for (i = 0; i < 260; i++) {
                K(FIX(i));
            }
            I(ENTRY_EXACT, 0);
            I(LDA_FIXNUM, 7); I(BIND_W, K(gsym)); I(UNBIND, 1); I(RETURN);
            CHECK(call(asm_end(&a, 0), 0) == 100 + MISER_TRAP_BIND_GLOBAL_VARIABLE);
            CHECK(th->bsp == bsp_before && tls_index(gsym) == 0);
            thread_reset(th);

            asm_begin(&a);
            I(ENTRY_EXACT, 0);
            I(LDA_CONST, K(gsym)); I(STA, 0);
            I(LDA_FIXNUM, 7); I(BIND_X, 0); I(UNBIND, 1); I(RETURN);
            CHECK(call(asm_end(&a, 1), 0) == 100 + MISER_TRAP_BIND_GLOBAL_VARIABLE);
            CHECK(th->bsp == bsp_before && tls_index(gsym) == 0);
            thread_reset(th);

            /* A symbol that already has a TLS index cannot be marked global. */
            asm_begin(&a);
            I(ENTRY_EXACT, 0);
            I(LDA_FIXNUM, 1); I(BIND, K(bsym)); I(UNBIND, 1); I(RETURN);
            CHECK_RESULT(call(asm_end(&a, 0), 0), FIX(1));
            CHECK(tls_index(bsym) != 0);
            CHECK(primitive(MISER_PRIM_SET_SYMBOL_GLOBAL, bsym, vm.t, 0, 0) == vm.nil);
            CHECK(primitive(MISER_PRIM_SYMBOL_GLOBAL_P, bsym, 0, 0, 0) == vm.nil);

            /* Clearing the global flag permits binding again. */
            CHECK(primitive(MISER_PRIM_SET_SYMBOL_GLOBAL, gsym, vm.nil, 0, 0) == vm.nil);
            CHECK(primitive(MISER_PRIM_SYMBOL_GLOBAL_P, gsym, 0, 0, 0) == vm.nil);
            asm_begin(&a);
            I(ENTRY_EXACT, 0);
            I(LDA_FIXNUM, 5); I(BIND, K(gsym)); I(LDA_SPECIAL, K(gsym)); I(UNBIND, 1); I(RETURN);
            CHECK_RESULT(call(asm_end(&a, 0), 0), FIX(5));
        }
    }
    end();
    return 0;
}

/* A structure layout named name whose instances have length slots, and
 * that includes the structure of the layout parent, unless it is 0. */
static value make_layout(value name, int64_t length, value parent)
{
    value l = keep(alloc_object(th, MISER_WIDETAG_STRUCTURE_INSTANCE, 9));
    value *slots = obj(l) + MISER_STRUCTURE_INSTANCE_FIXED_WORDS;
    value from = parent ? obj(parent)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS +
                                      MISER_LAYOUT_INHERITS_SLOT]
                        : 0;
    uint64_t n = from ? header_info(obj(from)[0]) : 0, i;
    value inherits = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, n + 1));

    for (i = 0; i < n; i++) {
        obj(inherits)[1 + i] = obj(from)[1 + i];
    }
    obj(inherits)[1 + n] = l;
    slots[MISER_LAYOUT_NAME_SLOT] = name;
    slots[MISER_LAYOUT_INHERITS_SLOT] = inherits;
    slots[MISER_LAYOUT_LENGTH_SLOT] = FIX(length);
    return l;
}

/* An instance of the layout with n slots, holding 10, 11, and so on. */
static value make_instance(value layout, uint64_t n)
{
    value s = keep(alloc_object(th, MISER_WIDETAG_STRUCTURE_INSTANCE, n));
    uint64_t i;

    obj(s)[MISER_STRUCTURE_INSTANCE_LAYOUT] = layout;
    for (i = 0; i < n; i++) {
        obj(s)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + i] = FIX(10 + (int64_t)i);
    }
    return s;
}

#ifdef MISER_JIT
/* Use the wrapper itself as the cached result. A hit and a cleared
 * cache must give different type tests without leaving the loop. */
int test_jit_dispatch(void)
{
    struct assembler a;
    value type, wrapper, arg, keys;
    int arity;

    boot(1 << 20);
    type = symbol();
    wrapper = make_instance(make_layout(type, MISER_WRAPPER_HASH_SLOT + 1, 0),
                            MISER_WRAPPER_HASH_SLOT + 1);
    obj(wrapper)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_WRAPPER_SUCCESSOR_SLOT] = vm.nil;
    arg = keep(alloc_object(th, MISER_WIDETAG_STANDARD_INSTANCE, 0));
    obj(arg)[MISER_STANDARD_INSTANCE_WRAPPER] = wrapper;
    keys = vm.nil;
    for (arity = 1; arity <= 2; arity++) {
        uint64_t entries = th->jit_entries;
        value cell, f;
        int loop;

        keys = keep(make_cons(th, wrapper, keys));
        cell = keep(make_cons(th, make_cons(th, keys, wrapper), vm.nil));
        asm_begin(&a);
        loop = asm_label(&a);
        I(ENTRY_EXACT, 5);
        LABEL(loop);
        I(CALL_PRIM, arity == 1 ? MISER_PRIM_CLOS_LOOKUP_1 : MISER_PRIM_CLOS_LOOKUP_2, 0, 2 + arity);
        I(STA_5); I(CALL_PRIM, MISER_PRIM_MEMORY_BARRIER, 0, 0);
        I(LDA, 5); I(STRUCT_TYPEP, K(type)); I(STA_5);
        I(LD_ADDI, 4, -1); I(STA_4); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 4, loop);
        I(LD_RETURN, 5);
        f = asm_end(&a, 6);
        CHECK_RESULT(call(f, 5, cell, vm.nil, arg, arg, FIX(1024)), vm.t);
        store_cons(&obj(cell)[0], vm.nil);
        CHECK_RESULT(call(f, 5, cell, vm.nil, arg, arg, FIX(16)), vm.nil);
        CHECK(th->jit_entries == entries + 2);
    }
    end();
    return 0;
}

/* Build a list across cons-region refills. Each element depends on a
 * dynamically bound structure and the currently installed template. */
int test_jit_loads(void)
{
    struct assembler a;
    value name, var, type, point, f, list;
    int loop, i;

    boot(1 << 20);
    exit_on_traps();
    name = symbol();
    var = symbol();
    type = symbol();
    point = make_instance(make_layout(type, 1, 0), 1);
    asm_begin(&a);
    I(ENTRY_EXACT, 0); I(RETURN);
    defun(name, asm_end(&a, 2));
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 2); I(LDA, 0); I(BIND, K(var));
    I(LDA_NIL); I(STA_2);
    LABEL(loop);
    I(LDA, 1); I(STRUCT_SET, 0, K(type), 0);
    I(LDA_SPECIAL, K(var)); I(STRUCT_REF, K(type), 0); I(STA_3);
    I(LDA_FUNCTION, K(name)); I(STA_4); I(OBJECT_REF, 4, MISER_TEMPLATE_FRAME_SIZE);
    I(ADD, 3); I(STLD4, 0x23); I(CONS, 3); I(STA_2);
    I(LD_ADDI, 1, -1); I(STA_1); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 1, loop);
    I(UNBIND, 1); I(LD_RETURN, 2);
    f = asm_end(&a, 5);
    CHECK(call(f, 2, point, FIX(5000)) == VM_RETURNED);
    CHECK(th->jit_entries > 1 && th->bsp == th->binds.base);
    collect();
    list = th->acc;
    for (i = 0; i < 5000; i++) {
        CHECK(is_cons(list) && car(list) == FIX(i + 3));
        list = cdr(list);
    }
    CHECK(list == vm.nil);

    /* NIL is both a list and a symbol. A cons should fail the predicate
     * without leaving native code; a fixnum must fail the list check. */
    {
        uint64_t entries = th->jit_entries;
        value pair = keep(make_cons(th, vm.nil, vm.nil));

        asm_begin(&a);
        loop = asm_label(&a);
        I(ENTRY_EXACT, 3);
        LABEL(loop);
        I(LDA, 0); I(CHECK_CLASS, MISER_CLASS_LIST); I(TYPEP_CLASS, MISER_CLASS_SYMBOL);
        I(STA_3); I(MOVE, 1, 0); I(LD_ADDI, 2, -1); I(STA_2);
        I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 2, loop); I(LD_RETURN, 3);
        f = asm_end(&a, 4);
        CHECK_RESULT(call(f, 3, pair, vm.nil, FIX(1024)), vm.t);
        CHECK_RESULT(call(f, 3, vm.nil, pair, FIX(20)), vm.nil);
        CHECK(call(f, 3, pair, FIX(7), FIX(2)) == 100 + MISER_TRAP_TYPE_ERROR);
        CHECK(th->jit_entries == entries + 3);
    }
    end();
    return 0;
}

/* A stack that the system has no memory for is told from one that is full. */
int test_stack_without_memory(void)
{
#ifndef __EMSCRIPTEN__
    size_t bytes = (size_t)1 << 20, words = bytes / sizeof(value);
    struct stack s;

    CHECK(stack_init_step(&s, bytes, 0, os_page_size()) == 0);
    CHECK(stack_reach(&s, s.base, 1) == STACK_OK && s.committed > s.base);
    CHECK(stack_reach(&s, s.base, words + 1) == STACK_EXHAUSTED);
    /* Nothing can be committed in a range that is not reserved. */
    os_release(s.base, bytes);
    CHECK(stack_reach(&s, s.base, words) == STACK_NO_MEMORY);
#endif
    return 0;
}

/* Direct and mutual recursion well past JIT_DEPTH must stay native all
 * the way to the base case, then unwind recent frames natively and
 * older frames through their Lisp return headers. */
int test_jit_deep_recursion(void)
{
    struct assembler a;
    value sum_name, even_name, odd_name, leaf_name, leaf, driver, tag, catcher;
    int done, base, loop, skip;
    uint64_t entries;

    boot(1 << 20);
    exit_on_traps();

    /* Direct recursion to depth 300: one native entry descends all 300
     * frames, unwinds JIT_DEPTH frames natively, and finishes cleanly. */
    sum_name = symbol();
    asm_begin(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, done);
    I(LD_ADDI, 0, -1); I(STA_4);
    I(CALL_GLOBAL, K(sum_name), 4, 1);
    I(ADD, 0);
    LABEL(done);
    I(RETURN);
    defun(sum_name, asm_end(&a, 5));
    CHECK_RESULT(call(sum_name, 1, FIX(300)), FIX(45150));
    entries = th->jit_entries;
    CHECK_RESULT(call(sum_name, 1, FIX(300)), FIX(45150));
    CHECK(th->jit_entries == entries + 1 && th->sp == th->regs.base && th->mv_count == 1);

    /* Mutual recursion to depth 320 reaches and compiles LEAF natively
     * at the bottom, where a hard JIT_DEPTH cap would have bailed out. */
    even_name = symbol();
    odd_name = symbol();
    leaf_name = symbol();
    asm_begin(&a);
    I(ENTRY_EXACT, 0); I(LDA_FIXNUM, 7); I(RETURN);
    leaf = asm_end(&a, 0);
    defun(leaf_name, leaf);

    asm_begin(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, done);
    I(LD_ADDI, 0, -1); I(STA_4);
    I(CALL_GLOBAL, K(even_name), 4, 1);
    I(ADD_FIXNUM, 2);
    LABEL(done);
    I(RETURN);
    defun(odd_name, asm_end(&a, 5));

    asm_begin(&a);
    base = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, base);
    I(LD_ADDI, 0, -1); I(STA_4);
    I(CALL_GLOBAL, K(odd_name), 4, 1);
    I(ADD_FIXNUM, 1); I(RETURN);
    LABEL(base);
    I(TAIL_CALL_GLOBAL, K(leaf_name), 0, 0);
    defun(even_name, asm_end(&a, 5));

    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 2);
    LABEL(loop);
    I(MOVE, 1, 5); I(CALL_GLOBAL, K(even_name), 5, 1); I(STA_2);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 2);
    driver = asm_end(&a, 6);
    CHECK_RESULT(call(driver, 2, FIX(JIT_THRESHOLD + 4), FIX(320)), FIX(487));
    CHECK(primitive(MISER_PRIM_JIT_COMPILED_P, leaf, 0, 0, 0) == vm.t);
    CHECK(th->sp == th->regs.base);

    /* Side exit + resume at the bottom of a 200-deep native call chain,
     * and nonlocal THROW from native depth 200 past overwritten entries. */
    tag = symbol();
    obj(tag)[MISER_SYMBOL_VALUE] = FIX(0);
    asm_begin(&a);
    skip = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_SPECIAL, K(tag)); I(ADD_FIXNUM, -1); I(STA_SPECIAL, K(tag)); I(STA_0);
    I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, skip);
    I(LDA_CONST, K(tag)); I(STA_0);
    I(LDA_FIXNUM, 99); I(STA_1); I(VALUES, 1, 1); I(THROW, 0);
    LABEL(skip);
    I(LDA_FIXNUM, MISER_ROOT_NIL); I(STA_0);
    I(CALL_PRIM, MISER_PRIM_ROOT, 0, 1); I(NOT);
    I(JUMP_IF_NIL, skip);
    I(LDA_FIXNUM, 11); I(RETURN);
    defun(leaf_name, asm_end(&a, 2));
    CHECK_RESULT(call(driver, 2, FIX(4), FIX(200)), FIX(311));
    CHECK(th->sp == th->regs.base && !th->jit_resume.pc);

    /* Throw on the second iteration, once DRIVER's back edge is native. */
    obj(tag)[MISER_SYMBOL_VALUE] = FIX(2);
    asm_begin(&a);
    skip = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CONST, K(tag)); I(STA_0); I(CATCH, 0, skip);
    I(LDA_FIXNUM, 4); I(STA_4); I(LDA_CONST, K(FIX(200))); I(STA_5);
    I(LDA_CONST, K(driver)); I(STA_1); I(CALL, 1, 4, 2);
    LABEL(skip);
    I(UNCATCH); I(RETURN);
    catcher = asm_end(&a, 6);
    CHECK_RESULT(call(catcher, 0), FIX(99));
    CHECK(th->sp == th->regs.base && th->csp == th->ctl.base && !th->jit_resume.pc);

    obj(tag)[MISER_SYMBOL_VALUE] = FIX(0);
    CHECK_RESULT(call(driver, 2, FIX(4), FIX(320)), FIX(491));
    CHECK(th->sp == th->regs.base);
    end();
    return 0;
}

/* Reset stacks after a trap exit while keeping kept_list rooted. */
static void reset_preserving_kept(void)
{
    value saved = *kept_list;

    thread_reset(th);
    kept_list = root();
    *kept_list = saved;
}

/* (lambda (x i) (+ x n)), or a closure over n. Return NIL unless the other
 * registers start out clear, and leave them so that the next frame here
 * can tell too. */
static value adder(int n, int closed, unsigned frame)
{
    struct assembler a;
    int bad;
    unsigned r;
    value f, closure;

    asm_begin(&a);
    bad = asm_label(&a);
    I(ENTRY_EXACT, 2);
    for (r = 2; r < frame; r++) {
        I(LDA, r); I(JUMP_IF_NOT_NIL, bad);
    }
    I(LDA_T);
    for (r = 2; r < frame; r++) {
        I(STA, r);
    }
    if (closed) {
        I(LDA_CLOSED, 0);
    } else {
        I(LDA_FIXNUM, n);
    }
    I(ADD, 0); I(RETURN);
    LABEL(bad);
    I(LDA_NIL); I(RETURN);
    f = asm_end(&a, frame);
    if (!closed) {
        return f;
    }
    closure = keep(alloc_object(th, MISER_WIDETAG_CLOSURE, 1));
    obj(closure)[MISER_CLOSURE_TEMPLATE] = f;
    obj(closure)[MISER_CLOSURE_FIXED_WORDS] = FIX(n);
    return closure;
}

/* (lambda (n v k) ...) that calls each of the k functions in v in turn,
 * both as a local function and after making it the definition of NAME. */
static value rotation(value name)
{
    struct assembler a;
    int loop, next;

    asm_begin(&a);
    loop = asm_label(&a);
    next = asm_label(&a);
    I(ENTRY_EXACT, 3); I(LDA_FIXNUM, 0); I(STA_3); I(STA_4); I(LDA_CONST, K(name)); I(STA_5);
    LABEL(loop);
    I(LDA, 4); I(SVREF, 1); I(STA_6); I(OBJECT_SET, 5, MISER_SYMBOL_FUNCTION);
    I(MOVE, 3, 10); I(MOVE, 4, 11); I(CALL, 6, 10, 2); I(STA_3);
    I(MOVE, 3, 10); I(MOVE, 4, 11); I(CALL_GLOBAL, K(name), 10, 2); I(STA_3);
    I(LD_ADDI, 4, 1); I(STA_4); I(JUMP_IF_NOT_EQ, 2, next); I(LDA_FIXNUM, 0); I(STA_4);
    LABEL(next);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 3);
    return asm_end(&a, 12);
}

/* (lambda (n f) ...) that calls f on n, n - 1, and so on to 1, and
 * returns its last value. */
static value countdown(void)
{
    struct assembler a;
    int loop;

    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 2);
    LABEL(loop);
    I(MOVE, 0, 6); I(CALL, 1, 6, 1); I(STA_2);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 2);
    return asm_end(&a, 7);
}

/* No call may go by what its site called before. Closures over the same
 * code still differ, and a generic function, a symbol, or a global
 * definition can change at any time. */
int test_jit_call_sites(void)
{
    struct assembler a;
    value v, name, caller, closure, instance, sym, f, cycle;
    uint64_t entries;
    int i, pc;

    boot(1 << 20);
    exit_on_traps();
    name = symbol();
    caller = rotation(name);
    v = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 8));
    closure = adder(10, 1, 16);
    f = keep(alloc_object(th, MISER_WIDETAG_CLOSURE, 1));
    obj(f)[MISER_CLOSURE_TEMPLATE] = obj(closure)[MISER_CLOSURE_TEMPLATE];
    obj(f)[MISER_CLOSURE_FIXED_WORDS] = FIX(1000);
    instance = keep(alloc_object(th, MISER_WIDETAG_FUNCALLABLE_INSTANCE, 0));
    obj(instance)[MISER_FUNCALLABLE_INSTANCE_FUNCTION] = f;
    sym = symbol();
    defun(sym, adder(3, 0, 5));
    obj(v)[1] = adder(1, 0, 5);
    obj(v)[2] = closure;
    obj(v)[3] = f;
    obj(v)[4] = instance;
    obj(v)[5] = sym;
    /* (lambda (x i &optional (j 7)) (+ x j)) */
    asm_begin(&a);
    I(ENTRY, K(descriptor(2, 1, 0, 0, 0, 1, FIX(7)))); I(LDA, 2); I(ADD, 0); I(RETURN);
    obj(v)[6] = asm_end(&a, 3);
    for (i = 0; i < 2; i++) {
        entries = th->jit_entries;
        CHECK_RESULT(call(caller, 3, FIX(600), v, FIX(6)), FIX(2 * 100 * (1 + 10 + 1000 + 1000 + 3 + 7)));
    }
    /* The first iteration is interpreted and all others are native. */
    CHECK(th->jit_entries == entries + 1);
    /* The first calls with these values are native, and find a warm site. */
    obj(instance)[MISER_FUNCALLABLE_INSTANCE_FUNCTION] = closure;
    defun(sym, closure);
    CHECK_RESULT(call(caller, 3, FIX(6), v, FIX(6)), FIX(2 * (1 + 10 + 1000 + 10 + 10 + 7)));
    CHECK(th->jit_entries == entries + 2);

    /* Chained symbol -> funcallable-instance -> closure still hits directly. */
    defun(sym, instance);
    CHECK_RESULT(call(caller, 3, FIX(6), v, FIX(6)), FIX(2 * (1 + 10 + 1000 + 10 + 10 + 7)));
    CHECK(th->jit_entries == entries + 3);
    cycle = keep(alloc_object(th, MISER_WIDETAG_FUNCALLABLE_INSTANCE, 0));
    obj(cycle)[MISER_FUNCALLABLE_INSTANCE_FUNCTION] = instance;
    obj(v)[4] = cycle;
    CHECK_RESULT(call(caller, 3, FIX(6), v, FIX(6)), FIX(2 * (1 + 10 + 1000 + 10 + 10 + 7)));

    /* This has native code too, but not for two arguments. */
    obj(v)[2] = nil_function(1);
    CHECK_RESULT(call(countdown(), 2, FIX(512), obj(v)[2]), vm.nil);
    CHECK(call(caller, 3, FIX(2), v, FIX(2)) == 100 + MISER_TRAP_WRONG_ARGUMENT_COUNT);
    reset_preserving_kept();
    obj(v)[2] = symbol();
    CHECK(call(caller, 3, FIX(2), v, FIX(2)) == 100 + MISER_TRAP_UNDEFINED_FUNCTION);
    reset_preserving_kept();
    obj(v)[2] = FIX(0);
    CHECK(call(caller, 3, FIX(2), v, FIX(2)) == 100 + MISER_TRAP_NOT_A_FUNCTION);
    reset_preserving_kept();

    /* A thread that must stop does so before the next call, with the
     * instruction still to be done and its whole frame below sp. */
    defun(name, obj(v)[1]);
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(MOVE, 0, 6); I(LDA_FIXNUM, 0);
    pc = (int)a.length;
    I(CALL_GLOBAL, K(name), 6, 2); I(ADD, 0); I(RETURN);
    f = asm_end(&a, 9);
    obj(v)[2] = f;
    CHECK_RESULT(call(rotation(name), 3, FIX(1), v, FIX(1)), FIX(2));
    th->fp = th->regs.base;
    th->fp[0] = FIX(20);
    atomic_store(&th->fn, f);
    jit_run(th, obj(f), 0);
    CHECK(th->acc == FIX(41) && th->fp == th->regs.base);
    th->fp[6] = vm.nil;
    th->sp = NULL;
    atomic_store(&th->pending, PENDING_STOP);
    jit_run(th, obj(f), 0);
    CHECK(th->pc == template_code(obj(f)) + pc && th->acc == FIX(0) && th->fn == f);
    CHECK(th->fp == th->regs.base && th->sp == th->fp + 9 && th->fp[6] == FIX(20));
    end();
    return 0;
}

/* A function of n arguments that returns NIL or T and fills a line of
 * the heap, so that only another like it can take its place. */
static value line_function(int n, int opcode)
{
    struct assembler a;

    asm_begin(&a);
    I(ENTRY_EXACT, n); I(opcode); I(RETURN);
    while (a.length < MISER_LINE_BYTES - MISER_TEMPLATE_FIXED_WORDS * WORD_BYTES) {
        I(NOP);
    }
    return asm_end(&a, (unsigned)n);
}

/* Outside these tests, native code calls a function a few times before
 * that is compiled too. */
int test_jit_callee_threshold(void)
{
    value caller, first, f;

    boot(1 << 20);
    vm.jit_callee_threshold = JIT_CALLEE_THRESHOLD;
    caller = countdown();
    first = line_function(1, LDA_T);
    CHECK_RESULT(call(caller, 2, FIX(4 * JIT_THRESHOLD), first), vm.t);
    CHECK(primitive(MISER_PRIM_JIT_COMPILED_P, caller, 0, 0, 0) == vm.t);
    f = line_function(1, LDA_T);
    CHECK_RESULT(call(caller, 2, FIX(JIT_CALLEE_THRESHOLD / 2), f), vm.t);
    CHECK(primitive(MISER_PRIM_JIT_COMPILED_P, f, 0, 0, 0) == vm.nil);
    CHECK_RESULT(call(caller, 2, FIX(4 * JIT_CALLEE_THRESHOLD), f), vm.t);
    CHECK(primitive(MISER_PRIM_JIT_COMPILED_P, f, 0, 0, 0) == vm.t);
    end();
    return 0;
}

/* A new function can have the address of a dead one that a site called.
 * It must run its own code, and count its own arguments. */
int test_jit_dead_callee(void)
{
    value caller, saved, dead, f = 0;
    int arity, i;

    boot(1 << 20);
    exit_on_traps();
    caller = countdown();
    for (arity = 1; arity <= 2; arity++) {
        saved = *kept_list;
        heap_reset_regions(th);
        dead = line_function(1, LDA_NIL);
        CHECK_RESULT(call(caller, 2, FIX(512), dead), vm.nil);
        *kept_list = saved;
        thread_reset(th);
        kept_list = root();
        *kept_list = saved;
        collect();
        heap_reset_regions(th);
        for (i = 0; i < 4096 && f != dead; i++) {
            f = line_function(arity, LDA_T);
        }
        CHECK(f == dead);
        if (arity == 1) {
            CHECK_RESULT(call(caller, 2, FIX(2), f), vm.t);
        } else {
            CHECK(call(caller, 2, FIX(2), f) == 100 + MISER_TRAP_WRONG_ARGUMENT_COUNT);
        }
        f = 0;
    }
    /* Evict two live callees (one in site->target and one in jit_callees)
     * via clock pressure and call each once before it recompiles; stale
     * pointers into unmapped code would jump into freed pages. */
    {
        value c1 = nil_function(1), c2 = line_function(1, LDA_T);

        CHECK_RESULT(call(caller, 2, FIX(512), c1), vm.nil);
        CHECK_RESULT(call(caller, 2, FIX(512), c2), vm.t);
        collect();
        collect();
        CHECK(primitive(MISER_PRIM_JIT_COMPILED_P, c1, 0, 0, 0) == vm.t);
        for (i = 0; i < 4 * JIT_MAX_BLOCKS &&
                    (primitive(MISER_PRIM_JIT_COMPILED_P, c1, 0, 0, 0) != vm.nil ||
                     primitive(MISER_PRIM_JIT_COMPILED_P, c2, 0, 0, 0) != vm.nil);
             i++) {
            struct assembler a;
            int loop;

            asm_begin(&a);
            loop = asm_label(&a);
            I(ENTRY_EXACT, 1);
            LABEL(loop);
            I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
            I(LD_RETURN, 0);
            CHECK_RESULT(call(asm_end(&a, 1), 1, FIX(2 * JIT_THRESHOLD)), FIX(0));
            if (i % 16 == 15) {
                collect();
            }
        }
        CHECK(primitive(MISER_PRIM_JIT_COMPILED_P, c1, 0, 0, 0) == vm.nil);
        CHECK(primitive(MISER_PRIM_JIT_COMPILED_P, c2, 0, 0, 0) == vm.nil);
        CHECK_RESULT(call(caller, 2, FIX(2), c1), vm.nil);
        CHECK_RESULT(call(caller, 2, FIX(2), c2), vm.t);
    }
    end();
    return 0;
}

/* Call a function with a smaller frame, which collects on its last call.
 * The caller's high registers are not live, and the collector doesn't see
 * them, so they must not still refer to what it freed. */
int test_jit_exposed_registers(void)
{
    struct assembler a;
    value name, caller, next;
    int loop, skip, i, r;
    unsigned long collections;
    uint64_t entries;

    boot(1 << 20);
    exit_on_traps();
    name = symbol();
    asm_begin(&a);
    skip = asm_label(&a);
    I(ENTRY_EXACT, 1); I(LDA_FIXNUM, 1); I(JUMP_IF_NOT_EQ, 0, skip);
    I(CALL_PRIM, MISER_PRIM_GC, 1, 1);
    LABEL(skip);
    I(LDA_FIXNUM, 5); I(ADD, 0); I(RETURN);
    defun(name, asm_end(&a, 2));
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 1);
    LABEL(loop);
    I(LDA, 0); I(CONS, 0); I(STA, 30);
    I(MOVE, 0, 5); I(CALL_GLOBAL, K(name), 5, 1); I(STA_1);
    I(LDA, 30); I(STA_2);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LDA, 2); I(CONS, 1); I(RETURN);
    caller = asm_end(&a, 31);
    /* Compile both, and then don't leave native code but to collect. */
    CHECK(call(caller, 1, FIX(512)) == VM_RETURNED);
    entries = th->jit_entries;
    collections = vm.heap.collections;
    CHECK(call(caller, 1, FIX(20)) == VM_RETURNED && is_cons(th->acc));
    CHECK(car(th->acc) == FIX(6) && cdr(th->acc) == vm.nil);
    CHECK(vm.heap.collections == collections + 1 && th->jit_entries == entries + 2);

    /* (defun f (n a b ... i) (if (= n 0) (list a b) (g (- n 1) b ... i a))),
     * where G is the same except for the size of its frame. */
    next = symbol();
    for (i = 0; i < 2; i++) {
        unsigned frame = i ? 57 : 24;
        int bad, done;

        asm_begin(&a);
        bad = asm_label(&a);
        done = asm_label(&a);
        I(ENTRY_EXACT, 10);
        for (r = 10; r < 24; r += 13) {
            I(LDA, r); I(JUMP_IF_NOT_NIL, bad); I(LDA_T); I(STA, r);
        }
        I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, done);
        I(LD_ADDI, 0, -1); I(STA, 12); I(MOVE, 1, 21);
        for (r = 2; r < 10; r++) {
            I(MOVE, r, 11 + r);
        }
        I(TAIL_CALL_GLOBAL, K(i ? name : next), 12, 10);
        LABEL(done);
        I(LDA_NIL); I(CONS, 2); I(CONS, 1); I(RETURN);
        LABEL(bad);
        I(LDA_NIL); I(RETURN);
        defun(i ? next : name, asm_end(&a, frame));
    }
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 1);
    LABEL(loop);
    I(LDA_FIXNUM, 100); I(STA_5);
    for (r = 1; r < 10; r++) {
        I(LDA_FIXNUM, r); I(STA, 5 + r);
    }
    I(CALL_GLOBAL, K(name), 5, 10); I(STA_1);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 1);
    caller = asm_end(&a, 15);
    CHECK_LIST(call(caller, 1, FIX(512)), FIX(2), FIX(3));
    entries = th->jit_entries;
    CHECK_LIST(call(caller, 1, FIX(10)), FIX(2), FIX(3));
    CHECK(th->jit_entries == entries + 1 && th->sp == th->regs.base);

#ifndef MISER_NO_FFI
    /* A collection inside a foreign callback must still clear exposed high
     * registers of an outer native caller before native execution resumes. */
    {
        value sig = keep(alloc_object(th, MISER_WIDETAG_U8_VECTOR, 1));
        value empty = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 0));
        value cb_fn, cb_ptr;

        ((unsigned char *)(obj(sig) + 1))[0] = MISER_FOREIGN_TYPE_S32;
        asm_begin(&a);
        I(ENTRY_EXACT, 0); I(LDA_T); I(STA_0);
        I(CALL_PRIM, MISER_PRIM_GC, 0, 1);
        I(LDA_FIXNUM, 6); I(RETURN);
        cb_fn = asm_end(&a, 1);
        cb_ptr = keep(primitive(MISER_PRIM_FOREIGN_CALLBACK, cb_fn, sig, 0, 0));
        CHECK(is_type(cb_ptr, MISER_WIDETAG_FOREIGN_POINTER));

        asm_begin(&a);
        skip = asm_label(&a);
        I(ENTRY_EXACT, 1); I(LDA_FIXNUM, 1); I(JUMP_IF_NOT_EQ, 0, skip);
        I(LDA_CONST, K(cb_ptr)); I(STA_1);
        I(LDA_CONST, K(sig)); I(STA_2);
        I(LDA_CONST, K(empty)); I(STA_3);
        I(CALL_PRIM, MISER_PRIM_FOREIGN_CALL, 1, 3); I(RETURN);
        LABEL(skip);
        I(LDA_FIXNUM, 5); I(ADD, 0); I(RETURN);
        defun(name, asm_end(&a, 4));

        asm_begin(&a);
        loop = asm_label(&a);
        I(ENTRY_EXACT, 1);
        LABEL(loop);
        I(LDA, 0); I(MAKE_CELL); I(STA, 30);
        I(MOVE, 0, 5); I(CALL_GLOBAL, K(name), 5, 1); I(STA_1);
        I(LDA, 30); I(STA_2);
        I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
        I(LDA, 2); I(CONS, 1); I(RETURN);
        caller = asm_end(&a, 31);
        vm.heap.fixed_threshold = (size_t)-1;
        CHECK(call(caller, 1, FIX(512)) == VM_RETURNED && is_cons(th->acc));
        CHECK(car(th->acc) == FIX(6) && cdr(th->acc) == vm.nil);
        collect();
        vm.heap.fixed_threshold = 0;
    }
#endif
    end();
    return 0;
}

/* Code that is called directly must still look used when collections
 * evict code that is not. Here only one function and the loop that calls
 * it are used again. */
int test_jit_direct_callee_stays(void)
{
    struct assembler a;
    value caller, callee;
    int loop, i;

    boot(1 << 20);
    caller = countdown();
    callee = nil_function(1);
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 1);
    LABEL(loop);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 0);
    CHECK_RESULT(call(caller, 2, FIX(2 * JIT_THRESHOLD), callee), vm.nil);
    for (i = 0; i < 4 * JIT_MAX_BLOCKS && vm.jit_evictions < 500; i++) {
        CHECK_RESULT(call(asm_end(&a, 1), 1, FIX(2 * JIT_THRESHOLD)), FIX(0));
        CHECK_RESULT(call(caller, 2, FIX(JIT_THRESHOLD), callee), vm.nil);
        if (i % 2) {
            collect();
        }
    }
    CHECK(vm.jit_evictions >= 500 && vm.jit_compilations == (uint64_t)i + 2);
    end();
    return 0;
}

/* Threads share the call sites of one caller but not their callees. Free
 * all the code now and then, in the middle of their calls. */
int test_jit_call_threads(void)
{
    struct assembler a;
    value shared, results, id[4];
    int i, loop;

    boot(1 << 20);
    exit_on_traps();
    results = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 4));
    asm_begin(&a);
    I(ENTRY_EXACT, 3); I(MOVE, 1, 6); I(MOVE, 2, 7); I(CALL, 0, 6, 2); I(STA_1);
    I(TAIL_CALL, 0, 1, 2);
    shared = asm_end(&a, 8);
    for (i = 0; i < 4; i++) {
        value f = adder(i + 1, i & 1, 5 + (unsigned)i);

        asm_begin(&a);
        loop = asm_label(&a);
        I(ENTRY_EXACT, 0); I(LDA_CONST, K(FIX(100000))); I(STA_0); I(LDA_FIXNUM, 0); I(STA_1);
        I(LDA_CONST, K(shared)); I(STA_2); I(LDA_CONST, K(results)); I(STA_3);
        LABEL(loop);
        I(LDA_CONST, K(f)); I(STA_7); I(MOVE, 1, 8); I(CALL, 2, 7, 3); I(STA_1);
        I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
        I(LDA, 1); I(OBJECT_SET, 3, 1 + i); I(RETURN);
        id[i] = primitive(MISER_PRIM_MAKE_THREAD, asm_end(&a, 10), 0, 0, 0);
        CHECK(is_fixnum(id[i]));
    }
    for (i = 0; i < 40; i++) {
        os_sleep(200);
        CHECK(primitive(i % 4 ? MISER_PRIM_GC : MISER_PRIM_JIT_CLEAR_CACHE, vm.nil, 0, 0, 0) == vm.nil);
    }
    for (i = 0; i < 4; i++) {
        CHECK(primitive(MISER_PRIM_JOIN_THREAD, id[i], 0, 0, 0) == vm.t);
        CHECK(obj(results)[1 + i] == FIX(200000 * (i + 1)));
    }
    end();
    return 0;
}

/* Inline MAKE-CELL, CELL-SET, and MAKE-CLOSURE (both <= 8 unrolled and
 * > 8 looped captures), across region refills and closure tail calls. */
int test_jit_closures(void)
{
    struct assembler a;
    value adder10, adder2, loop_fn, out, step_tpl, other_tpl, step_cell, step_fn, other_fn;
    int loop, skip, done, c;
    uint64_t entries;

    boot(1 << 20);
    exit_on_traps();

    /* 10-capture closure: arg0 + sum(closed[0..9]). */
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA, 0);
    for (c = 0; c < 10; c++) {
        I(STA_1); I(LDA_CLOSED, c); I(ADD, 1);
    }
    I(RETURN);
    adder10 = asm_end(&a, 2);

    /* 2-capture closure: arg0 + closed[0] + closed[1]. */
    asm_begin(&a);
    I(ENTRY_EXACT, 1);
    I(LDA, 0); I(STA_1); I(LDA_CLOSED, 0); I(ADD, 1);
    I(STA_1); I(LDA_CLOSED, 1); I(ADD, 1); I(RETURN);
    adder2 = asm_end(&a, 2);

    asm_begin(&a);
    loop = asm_label(&a);
    skip = asm_label(&a);
    I(ENTRY_EXACT, 2);
    I(LDA_FIXNUM, 0); I(MAKE_CELL); I(STA_2);
    for (c = 0; c < 10; c++) {
        I(LDA_FIXNUM, c + 1); I(STA, 4 + c);
    }
    LABEL(loop);
    I(MAKE_CLOSURE, K(adder10), 4, 10); I(STA_3);
    I(MOVE, 0, 17); I(CALL, 3, 17, 1); I(STA, 17);
    I(MAKE_CLOSURE, K(adder2), 4, 2); I(STA_3);
    I(CALL, 3, 17, 1); I(STA, 14);
    I(LDA, 2); I(CELL_REF); I(ADD, 14); I(CELL_SET, 2);
    I(LDA_FIXNUM, 1); I(JUMP_IF_NOT_EQ, 0, skip);
    I(LDA, 2); I(CELL_REF); I(CELL_SET, 1);
    LABEL(skip);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LDA, 2); I(CELL_REF); I(RETURN);
    loop_fn = asm_end(&a, 18);

    out = keep(alloc_object(th, MISER_WIDETAG_VALUE_CELL, 0));
    /* 2000 iterations: sum(1..2000) + 2000 * (55 + 3) = 2001000 + 116000 = 2117000. */
    CHECK_RESULT(call(loop_fn, 2, FIX(2000), out), FIX(2117000));
    CHECK(obj(out)[MISER_VALUE_CELL_VALUE] == FIX(2117000) && th->jit_entries > 0);

    /* With room for them all, calls of new closures stay in native code. */
    collect();
    while (th->small.limit - th->small.ptr < MISER_BLOCK_BYTES / 2) {
        heap_reset_regions(th);
        symbol();
    }
    entries = th->jit_entries;
    CHECK_RESULT(call(loop_fn, 2, FIX(50), out), FIX(1275 + 50 * 58));
    CHECK(th->jit_entries == entries + 1);

    /* Refill fallback under GC stress. */
    vm.heap.stress = 1;
    heap_reset_regions(th);
    CHECK_RESULT(call(loop_fn, 2, FIX(5), out), FIX(15 + 5 * 58));
    CHECK(obj(out)[MISER_VALUE_CELL_VALUE] == FIX(305));
    vm.heap.stress = 0;

    /* CELL-SET guard on non-cell must trap TYPE-ERROR without corrupting out. */
    CHECK(call(loop_fn, 2, FIX(4), FIX(9)) == 100 + MISER_TRAP_TYPE_ERROR);
    CHECK(obj(out)[MISER_VALUE_CELL_VALUE] == FIX(305));
    reset_preserving_kept();

    /* Self-tail-recursive closure via CELL-REF, plus base tail call to a
     * distinct 1-arg closure in another cell. */
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA_CLOSED, 0); I(ADD, 0); I(RETURN);
    other_tpl = asm_end(&a, 1);

    asm_begin(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, done);
    I(LDA_CLOSED, 0); I(CELL_REF); I(STA_1);
    I(LD_ADDI, 0, -1); I(STA_2);
    I(TAIL_CALL, 1, 2, 1);
    LABEL(done);
    I(LDA_CLOSED, 1); I(CELL_REF); I(STA_1);
    I(LDA_FIXNUM, 42); I(STA_2);
    I(TAIL_CALL, 1, 2, 1);
    step_tpl = asm_end(&a, 3);

    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_FIXNUM, 8); I(STA_0); I(MAKE_CLOSURE, K(other_tpl), 0, 1);
    I(MAKE_CELL); I(STA_1);
    I(LDA_NIL); I(MAKE_CELL); I(STA_0);
    I(MAKE_CLOSURE, K(step_tpl), 0, 2); I(CELL_SET, 0);
    I(CONS, 0); I(RETURN);
    CHECK(call(asm_end(&a, 2), 0) == VM_RETURNED);
    step_cell = keep(car(th->acc));
    step_fn = keep(cdr(th->acc));
    other_fn = obj(step_cell)[MISER_VALUE_CELL_VALUE];
    CHECK(step_fn == other_fn);
    CHECK_RESULT(call(step_fn, 1, FIX(600)), FIX(50));
    entries = th->jit_entries;
    CHECK_RESULT(call(step_fn, 1, FIX(600)), FIX(50));
    CHECK(th->jit_entries == entries + 1);
    end();
    return 0;
}

/* Inline LDA-SPECIAL (both with tls_index == 0 at compile time and
 * after dynamic BIND assigns an index), plus inline BIND and UNBIND. */
int test_jit_specials(void)
{
    struct assembler a;
    value s_zero, s_tls, reader, binder, deep;
    int loop, done;
    uint64_t entries;

    boot(1 << 20);
    exit_on_traps();

    s_zero = symbol();
    obj(s_zero)[MISER_SYMBOL_VALUE] = FIX(10);
    s_tls = symbol();
    obj(s_tls)[MISER_SYMBOL_VALUE] = FIX(20);

    /* Pre-assign a TLS index to s_tls, leaving s_zero with tls_index == 0. */
    asm_begin(&a);
    I(ENTRY_EXACT, 0); I(LDA_FIXNUM, 1); I(BIND, K(s_tls)); I(UNBIND, 1); I(RETURN);
    CHECK_RESULT(call(asm_end(&a, 0), 0), FIX(1));
    CHECK(tls_index(s_zero) == 0 && tls_index(s_tls) != 0);

    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 1); I(LDA_FIXNUM, 0); I(STA_1);
    LABEL(loop);
    I(LDA_SPECIAL, K(s_zero)); I(ADD, 1); I(STA_1);
    I(LDA_SPECIAL, K(s_tls)); I(ADD, 1); I(STA_1);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 1);
    reader = asm_end(&a, 2);

    CHECK_RESULT(call(reader, 1, FIX(512)), FIX(512 * 30));
    entries = th->jit_entries;
    CHECK_RESULT(call(reader, 1, FIX(10)), FIX(300));
    CHECK(th->jit_entries == entries + 1 && tls_index(s_zero) == 0);

    /* Dynamically bind s_zero (assigning tls_index) and call already-compiled reader. */
    asm_begin(&a);
    I(ENTRY_EXACT, 2);
    I(LDA, 1); I(BIND, K(s_zero));
    I(LDA_CONST, K(reader)); I(STA_2);
    I(MOVE, 0, 6); I(CALL, 2, 6, 1);
    I(UNBIND, 1); I(RETURN);
    binder = asm_end(&a, 7);
    CHECK_RESULT(call(binder, 2, FIX(10), FIX(100)), FIX(1200));
    CHECK(tls_index(s_zero) != 0 && th->bsp == th->binds.base);
    entries = th->jit_entries;
    CHECK_RESULT(call(reader, 1, FIX(10)), FIX(300));
    CHECK(th->jit_entries == entries + 1);

    /* Unbound special must trap UNBOUND-VARIABLE. */
    obj(s_zero)[MISER_SYMBOL_VALUE] = MISER_UNBOUND_MARKER;
    CHECK(call(reader, 1, FIX(4)) == 100 + MISER_TRAP_UNBOUND_VARIABLE);
    reset_preserving_kept();
    obj(s_zero)[MISER_SYMBOL_VALUE] = FIX(5);

    /* Deep recursive BIND / UNBIND across binds.fast commitment boundary. */
    deep = symbol();
    asm_begin(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, done);
    I(LDA, 0); I(BIND, K(s_tls));
    I(LD_ADDI, 0, -1); I(STA_4);
    I(CALL_GLOBAL, K(deep), 4, 1);
    I(STA_1); I(LDA_SPECIAL, K(s_tls)); I(ADD, 1);
    I(UNBIND, 1); I(RETURN);
    LABEL(done);
    I(LDA_SPECIAL, K(s_tls)); I(RETURN);
    defun(deep, asm_end(&a, 5));
    CHECK_RESULT(call(deep, 1, FIX(4500)), FIX(4500 * 4501 / 2 + 1));
    CHECK(th->bsp == th->binds.base && *special_cell(th, s_tls) == FIX(20));

    /* Inline STA-SPECIAL (both global and TLS-bound) and BIND-X. */
    {
        value s_fresh = symbol(), s_glob = symbol(), dyn_fn;

        obj(s_fresh)[MISER_SYMBOL_VALUE] = FIX(3);
        obj(s_glob)[MISER_SYMBOL_VALUE] = FIX(4);
        CHECK(tls_index(s_fresh) == 0 && tls_index(s_glob) == 0);
        asm_begin(&a);
        loop = asm_label(&a);
        I(ENTRY_EXACT, 2);
        LABEL(loop);
        I(LDA_FIXNUM, 10); I(BIND_X, 1);
        I(LDA_SPECIAL, K(s_fresh)); I(ADD_FIXNUM, 5); I(STA_SPECIAL, K(s_fresh));
        I(UNBIND, 1);
        I(LDA_SPECIAL, K(s_glob)); I(ADD_FIXNUM, 1); I(STA_SPECIAL, K(s_glob));
        I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
        I(LDA_SPECIAL, K(s_fresh)); I(ADD_FIXNUM, 0); I(STA_2);
        I(LDA_SPECIAL, K(s_glob)); I(ADD, 2); I(RETURN);
        dyn_fn = asm_end(&a, 3);

        CHECK_RESULT(call(dyn_fn, 2, FIX(512), s_fresh), FIX(3 + (4 + 512)));
        CHECK(tls_index(s_fresh) != 0 && tls_index(s_glob) == 0);
        entries = th->jit_entries;
        CHECK_RESULT(call(dyn_fn, 2, FIX(10), s_fresh), FIX(3 + (516 + 10)));
        CHECK(th->jit_entries == entries + 1 && th->bsp == th->binds.base);
        CHECK(obj(s_fresh)[MISER_SYMBOL_VALUE] == FIX(3) && obj(s_glob)[MISER_SYMBOL_VALUE] == FIX(526));
        CHECK(call(dyn_fn, 2, FIX(2), FIX(7)) == 100 + MISER_TRAP_TYPE_ERROR);
        reset_preserving_kept();
    }
    end();
    return 0;
}

/* Inline VECTOR-LENGTH, BYTE-REF, BYTE-SET, BYTE-LENGTH, MV-BIND padding,
 * and TYPE-CODE / NUMBER / INTEGER predicates. */
int test_jit_byte_ops(void)
{
    struct assembler a;
    value vlen, bref, bset, blen, mv_fn, pred_fn;
    value sv, str_ascii, str_utf8, u8, u8_large, bitv, f64v, sbuf, arr, sym;
    int loop, zero_arm, one_arm, join;
    uint64_t entries;

    boot(1 << 20);
    exit_on_traps();

    sv = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 5));
    str_ascii = keep(make_string(th, "abcd", 4));
    str_utf8 = keep(make_string(th, "a\xc3\xa9", 3));
    u8 = keep(alloc_object(th, MISER_WIDETAG_U8_VECTOR, 8));
    u8_large = keep(alloc_object(th, MISER_WIDETAG_U8_VECTOR, 9000));
    bitv = keep(alloc_object(th, MISER_WIDETAG_BIT_VECTOR, 19));
    f64v = keep(alloc_object(th, MISER_WIDETAG_DOUBLE_FLOAT_VECTOR, 3));
    sbuf = keep(alloc_object(th, MISER_WIDETAG_STRING_BUFFER, 16));
    arr = keep(alloc_object(th, MISER_WIDETAG_ARRAY_HEADER, 1));
    sym = symbol();
    ((unsigned char *)(obj(u8) + 1))[3] = 200;
    ((unsigned char *)(obj(u8_large) + 1))[8999] = 173;

    /* VECTOR-LENGTH */
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 2);
    LABEL(loop);
    I(LDA, 1); I(VECTOR_LENGTH); I(STA_2);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 2);
    vlen = asm_end(&a, 3);
    CHECK_RESULT(call(vlen, 2, FIX(512), sv), FIX(5));
    entries = th->jit_entries;
    CHECK_RESULT(call(vlen, 2, FIX(8), str_ascii), FIX(4));
    CHECK_RESULT(call(vlen, 2, FIX(8), bitv), FIX(19));
    CHECK_RESULT(call(vlen, 2, FIX(8), u8), FIX(8));
    CHECK_RESULT(call(vlen, 2, FIX(8), f64v), FIX(3));
    CHECK(th->jit_entries == entries + 4);
    CHECK(call(vlen, 2, FIX(2), sbuf) == 100 + MISER_TRAP_TYPE_ERROR);
    reset_preserving_kept();
    CHECK(call(vlen, 2, FIX(2), arr) == 100 + MISER_TRAP_TYPE_ERROR);
    reset_preserving_kept();
    CHECK(call(vlen, 2, FIX(2), sym) == 100 + MISER_TRAP_TYPE_ERROR);
    reset_preserving_kept();
    CHECK(call(vlen, 2, FIX(2), FIX(7)) == 100 + MISER_TRAP_TYPE_ERROR);
    reset_preserving_kept();

    /* BYTE-LENGTH and BYTE-REF across U8_VECTOR, large U8, ASCII/UTF8/indirect STRING, TEMPLATE. */
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 2);
    LABEL(loop);
    I(LDA, 1); I(BYTE_LENGTH); I(STA_2);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 2);
    blen = asm_end(&a, 3);

    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 3);
    LABEL(loop);
    I(LDA, 2); I(BYTE_REF, 1); I(STA_3);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 3);
    bref = asm_end(&a, 4);

    CHECK_RESULT(call(blen, 2, FIX(512), u8), FIX(8));
    CHECK_RESULT(call(bref, 3, FIX(512), u8, FIX(3)), FIX(200));
    entries = th->jit_entries;
    CHECK_RESULT(call(blen, 2, FIX(8), u8_large), FIX(9000));
    CHECK_RESULT(call(bref, 3, FIX(8), u8_large, FIX(8999)), FIX(173));
    CHECK_RESULT(call(blen, 2, FIX(8), str_ascii), FIX(4));
    CHECK_RESULT(call(bref, 3, FIX(8), str_ascii, FIX(2)), FIX('c'));
    CHECK_RESULT(call(blen, 2, FIX(8), str_utf8), FIX(3));
    CHECK_RESULT(call(bref, 3, FIX(8), str_utf8, FIX(2)), FIX(0xA9));
    CHECK_RESULT(call(blen, 2, FIX(8), bref), obj(bref)[MISER_TEMPLATE_BYTECODE_LENGTH]);
    CHECK_RESULT(call(bref, 3, FIX(8), bref, FIX(0)), FIX(MISER_OP_ENTRY_EXACT));
    /* Mutate str_ascii to indirect UTF-8 after compilation and re-read natively. */
    CHECK(vector_set(th, str_ascii, FIX(1), make_character(0x3BB)) == PRIM_OK);
    CHECK_RESULT(call(blen, 2, FIX(8), str_ascii), FIX(5));
    CHECK_RESULT(call(bref, 3, FIX(8), str_ascii, FIX(2)), FIX(0xBB));
    CHECK(th->jit_entries == entries + 10);
    CHECK(call(bref, 3, FIX(2), u8, FIX(-1)) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
    reset_preserving_kept();
    CHECK(call(bref, 3, FIX(2), u8, FIX(8)) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
    reset_preserving_kept();
    CHECK(call(bref, 3, FIX(2), sv, vm.nil) == 100 + MISER_TRAP_TYPE_ERROR);
    reset_preserving_kept();
    CHECK(call(blen, 2, FIX(2), FIX(0)) == 100 + MISER_TRAP_TYPE_ERROR);
    reset_preserving_kept();

    /* BYTE-SET */
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 4);
    LABEL(loop);
    I(LDA, 3); I(BYTE_SET, 1, 2); I(STA_4);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 4);
    bset = asm_end(&a, 5);
    CHECK_RESULT(call(bset, 4, FIX(512), u8, FIX(5), FIX(255)), FIX(255));
    CHECK(((unsigned char *)(obj(u8) + 1))[5] == 255);
    CHECK(call(bset, 4, FIX(2), u8, FIX(5), FIX(256)) == 100 + MISER_TRAP_TYPE_ERROR);
    reset_preserving_kept();
    CHECK(call(bset, 4, FIX(2), u8, FIX(5), FIX(-1)) == 100 + MISER_TRAP_TYPE_ERROR);
    reset_preserving_kept();
    CHECK(call(bset, 4, FIX(2), u8, FIX(8), FIX(1)) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
    reset_preserving_kept();
    CHECK(call(bset, 4, FIX(2), str_utf8, FIX(0), FIX(1)) == 100 + MISER_TRAP_TYPE_ERROR);
    reset_preserving_kept();
    CHECK(((unsigned char *)(obj(u8) + 1))[5] == 255);

    /* MV-BIND padding with NIL when mv_count == 0 or 1 < 3, staying native. */
    asm_begin(&a);
    loop = asm_label(&a);
    zero_arm = asm_label(&a);
    one_arm = asm_label(&a);
    join = asm_label(&a);
    I(ENTRY_EXACT, 2);
    LABEL(loop);
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 1, zero_arm);
    I(LDA_FIXNUM, 1); I(JUMP_IF_EQ, 1, one_arm);
    I(LDA_FIXNUM, 7); I(STA_2); I(LDA_FIXNUM, 8); I(STA_3); I(VALUES, 2, 2); I(JUMP, join);
    LABEL(zero_arm);
    I(VALUES, 0, 0); I(JUMP, join);
    LABEL(one_arm);
    I(LDA_FIXNUM, 9); I(STA_2); I(VALUES, 2, 1);
    LABEL(join);
    I(MV_BIND, 4, 3);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LDA_NIL); I(CONS, 6); I(CONS, 5); I(CONS, 4); I(RETURN);
    mv_fn = asm_end(&a, 7);
    CHECK_LIST(call(mv_fn, 2, FIX(512), FIX(2)), FIX(7), FIX(8), vm.nil);
    entries = th->jit_entries;
    CHECK_LIST(call(mv_fn, 2, FIX(10), FIX(1)), FIX(9), vm.nil, vm.nil);
    CHECK_LIST(call(mv_fn, 2, FIX(10), FIX(0)), vm.nil, vm.nil, vm.nil);
    CHECK(th->jit_entries == entries + 2);

    /* TYPE-CODE, NUMBER, and INTEGER predicates in native code. */
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 2);
    LABEL(loop);
    I(LDA, 1); I(TYPE_CODE); I(STA_2);
    I(LD_TYPE, 1, MISER_CLASS_NUMBER); I(STA_3);
    I(LD_TYPE, 1, MISER_CLASS_INTEGER); I(STA_4);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LDA_NIL); I(CONS, 4); I(CONS, 3); I(CONS, 2); I(RETURN);
    pred_fn = asm_end(&a, 5);
    CHECK_LIST(call(pred_fn, 2, FIX(512), FIX(-3)), FIX(MISER_TYPE_CODE_FIXNUM), vm.t, vm.t);
    entries = th->jit_entries;
    CHECK_LIST(call(pred_fn, 2, FIX(8), flonum_encode(2.5)), FIX(MISER_TYPE_CODE_FLONUM), vm.t, vm.nil);
    CHECK_LIST(call(pred_fn, 2, FIX(8), make_single_float(1.0f)), FIX(MISER_TYPE_CODE_SINGLE_FLOAT), vm.t, vm.nil);
    CHECK_LIST(call(pred_fn, 2, FIX(8), make_double(th, 1e300)), FIX(MISER_WIDETAG_DOUBLE_FLOAT), vm.t, vm.nil);
    CHECK_LIST(call(pred_fn, 2, FIX(8), sv), FIX(MISER_WIDETAG_SIMPLE_VECTOR), vm.nil, vm.nil);
    CHECK_LIST(call(pred_fn, 2, FIX(8), make_character('x')), FIX(MISER_TYPE_CODE_CHARACTER), vm.nil, vm.nil);
    CHECK(th->jit_entries == entries + 5);
    end();
    return 0;
}

/* Native APPLY and TAIL-APPLY: exact arity, optional + keyword spreading
 * past caller sp, shared vs copied &rest lists, resume after long lists,
 * and intact frames on argument/list errors. */
int test_jit_apply(void)
{
    struct assembler a;
    value key, exact3, keyed, shared_rest, copied_rest, sum_rest;
    value apply_loop, tail_caller, small_caller, long_caller, d_shared, suffix, list;
    int loop, i;
    uint64_t entries;

    boot(1 << 20);
    exit_on_traps();
    key = symbol();

    /* (lambda (a b c) (+ (* 100 a) (* 10 b) c)) */
    asm_begin(&a);
    I(ENTRY_EXACT, 3);
    I(LDA_FIXNUM, 100); I(MUL, 0); I(STA_3);
    I(LDA_FIXNUM, 10); I(MUL, 1); I(ADD, 3); I(ADD, 2); I(RETURN);
    exact3 = asm_end(&a, 4);

    /* (lambda (a &optional (b 2) &key (k 3)) (+ a (* 10 b) (* 100 k))) */
    asm_begin(&a);
    I(ENTRY, K(descriptor(1, 1, 0, 1, 0, 3, FIX(2), key, FIX(3))));
    I(LDA_FIXNUM, 100); I(MUL, 2); I(STA_3);
    I(LDA_FIXNUM, 10); I(MUL, 1); I(ADD, 3); I(ADD, 0); I(RETURN);
    keyed = asm_end(&a, 4);

    /* Shared &rest: (lambda (a &rest r) (cons a r)), d[3] = FIX(1). */
    d_shared = descriptor(1, 0, 1, 0, 0, 0);
    obj(d_shared)[3] = FIX(1);
    asm_begin(&a);
    I(ENTRY, K(d_shared)); I(LDA, 1); I(CONS, 0); I(RETURN);
    shared_rest = asm_end(&a, 2);

    /* Non-shared &rest (like LIST): d[3] = T. */
    asm_begin(&a);
    I(ENTRY, K(descriptor(1, 0, 1, 0, 0, 0))); I(LDA, 1); I(CONS, 0); I(RETURN);
    copied_rest = asm_end(&a, 2);

    /* Sum &rest list, used to test >64-arg fallback + native resume. */
    asm_begin(&a);
    loop = asm_label(&a);
    i = asm_label(&a);
    I(ENTRY, K(d_shared)); I(LDA, 0); I(STA_2);
    LABEL(loop);
    I(LDA, 1); I(JUMP_IF_NIL, i);
    I(CAR); I(ADD, 2); I(STA_2);
    I(LDA, 1); I(CDR); I(STA_1); I(JUMP, loop);
    LABEL(i);
    I(LD_RETURN, 2);
    sum_rest = asm_end(&a, 3);

    /* Hot loop calling APPLY then TAIL-APPLY. */
    asm_begin(&a);
    I(ENTRY_EXACT, 3);
    I(MOVE, 1, 4); I(MOVE, 2, 5);
    I(TAIL_APPLY, 0, 4, 2);
    tail_caller = asm_end(&a, 6);

    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 4);
    LABEL(loop);
    I(LDA_CONST, K(tail_caller)); I(STA_4);
    I(MOVE, 1, 9); I(MOVE, 2, 10); I(MOVE, 3, 11);
    I(CALL, 4, 9, 3); I(STA_5);
    I(MOVE, 2, 9); I(MOVE, 3, 10);
    I(APPLY, 1, 9, 2); I(ADD, 5); I(STA_5);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 5);
    apply_loop = asm_end(&a, 12);

    list = keep(make_cons(th, FIX(2), make_cons(th, FIX(3), vm.nil)));
    for (i = 0; i < JIT_THRESHOLD + 4; i++) {
        CHECK_RESULT(call(exact3, 3, FIX(1), FIX(2), FIX(3)), FIX(123));
    }
    CHECK_RESULT(call(apply_loop, 4, FIX(512), exact3, FIX(1), list), FIX(246));
    entries = th->jit_entries;
    CHECK_RESULT(call(apply_loop, 4, FIX(20), exact3, FIX(4), list), FIX(846));
    CHECK(th->jit_entries == entries + 1);
    CHECK(call(apply_loop, 4, FIX(2), exact3, FIX(1), make_cons(th, FIX(2), FIX(3))) ==
          100 + MISER_TRAP_TYPE_ERROR);
    reset_preserving_kept();
    CHECK(call(apply_loop, 4, FIX(2), exact3, FIX(1), vm.nil) ==
          100 + MISER_TRAP_WRONG_ARGUMENT_COUNT);
    reset_preserving_kept();

    /* Keyword spreading from a 7-slot caller frame (dest + size > th->sp). */
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 3);
    LABEL(loop);
    I(MOVE, 2, 6); I(APPLY, 1, 6, 1); I(STA_3);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 3);
    small_caller = asm_end(&a, 7);
    for (i = 0; i < JIT_THRESHOLD + 4; i++) {
        CHECK_RESULT(call(keyed, 1, FIX(1)), FIX(321));
    }
    list = keep(make_cons(th, FIX(1),
                          make_cons(th, FIX(4),
                                    make_cons(th, key, make_cons(th, FIX(7), vm.nil)))));
    CHECK_RESULT(call(small_caller, 3, FIX(512), keyed, list), FIX(741));
    entries = th->jit_entries;
    CHECK_RESULT(call(small_caller, 3, FIX(100), keyed, list), FIX(741));
    CHECK(th->jit_entries == entries + 2);

    /* Shared &rest preserves tail identity; copied &rest allocates fresh conses. */
    for (i = 0; i < JIT_THRESHOLD + 4; i++) {
        CHECK(call(shared_rest, 1, FIX(1)) == VM_RETURNED);
        CHECK(call(copied_rest, 1, FIX(1)) == VM_RETURNED);
    }
    suffix = keep(make_cons(th, FIX(30), vm.nil));
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 3);
    LABEL(loop);
    I(LDA_FIXNUM, 10); I(STA_6); I(LDA_FIXNUM, 20); I(STA_7); I(MOVE, 2, 8);
    I(APPLY, 1, 6, 3); I(STA_3);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
    I(LD_RETURN, 3);
    long_caller = asm_end(&a, 9);
    CHECK_LIST(call(long_caller, 3, FIX(512), shared_rest, suffix), FIX(10), FIX(20), FIX(30));
    entries = th->jit_entries;
    CHECK_LIST(call(long_caller, 3, FIX(100), shared_rest, suffix), FIX(10), FIX(20), FIX(30));
    CHECK(th->jit_entries == entries + 2 && cdr(cdr(th->acc)) == suffix);
    CHECK_LIST(call(long_caller, 3, FIX(10), copied_rest, suffix), FIX(10), FIX(20), FIX(30));
    CHECK(cdr(cdr(th->acc)) != suffix);

    vm.heap.stress = 1;
    heap_reset_regions(th);
    CHECK_LIST(call(long_caller, 3, FIX(4), shared_rest, suffix), FIX(10), FIX(20), FIX(30));
    CHECK(cdr(cdr(th->acc)) == suffix);
    vm.heap.stress = 0;

    /* >64 spread arguments fall back to interpreter and resume native caller. */
    list = vm.nil;
    for (i = 0; i < 70; i++) {
        list = make_cons(th, FIX(1), list);
    }
    keep(list);
    CHECK_RESULT(call(small_caller, 3, FIX(4), copied_rest, list), th->acc);
    CHECK(car(th->acc) == FIX(1));
    CHECK_RESULT(call(small_caller, 3, FIX(4), sum_rest, list), FIX(70));
    end();
    return 0;
}

/* Fill the constants that a narrow operand can name. */
static void asm_begin_wide(struct assembler *a)
{
    int i;

    asm_begin(a);
    for (i = 0; i < 300; i++) {
        asm_constant(a, FIX(-1 - i));
    }
}

/* Name registers, constants, and closed-over values beyond 255, none of
 * which has the same contents as the one 256 below it. The interpreter
 * makes the first trip around each loop. After that, only a refill or an
 * instruction left to the interpreter may leave native code. */
int test_jit_wide_ops(void)
{
    struct assembler a;
    value add, var, late, global, type, point, ten, tail[3], seven, many, f, g, l;
    int loop, skip, again, kind, count, i, kadd, kvar, ktype;
    uint64_t entries;

    boot(1 << 20);
    exit_on_traps();
    add = symbol();
    var = symbol();
    late = symbol();
    global = symbol();
    type = symbol();
    obj(global)[MISER_SYMBOL_VALUE] = FIX(100);
    point = make_instance(make_layout(type, 3, 0), 3);
    ten = keep(make_cons(th, FIX(10), vm.nil));
    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(LDA, 1); I(ADD, 0); I(RETURN);
    defun(add, asm_end(&a, 2));

    /* (lambda (f x y) (f x y)), or the same with ADD or APPLY. */
    for (kind = 0; kind < 3; kind++) {
        asm_begin_wide(&a);
        I(ENTRY_EXACT, 3); I(MOVE_W, 0, 300); I(MOVE_W, 1, 400); I(MOVE_W, 2, 401);
        if (kind == 0) {
            I(TAIL_CALL_GLOBAL_W, K(add), 400, 2);
        } else {
            I(kind == 1 ? TAIL_CALL_W : TAIL_APPLY_W, 300, 400, 2);
        }
        tail[kind] = asm_end(&a, 402);
    }

    asm_begin_wide(&a);
    loop = asm_label(&a);
    skip = asm_label(&a);
    again = asm_label(&a);
    kadd = K(add);
    kvar = K(var);
    ktype = K(type);
    I(ENTRY_EXACT, 2); I(MOVE_W, 1, 300);
    LABEL(loop);
    I(LDA_CONST_W, K(FIX(5))); I(STA_W, 301); I(MOVE_W, 301, 302);
    I(LDA_W, 302); I(BIND_W, kvar); I(LDA_SPECIAL_W, kvar); I(ADD_FIXNUM, 1);
    I(STA_SPECIAL_W, kvar); I(LDA_SPECIAL_W, kvar); I(UNBIND, 1); I(STA_W, 303);
    I(LDA_GLOBAL_W, K(global)); I(ADD, 0); I(STRUCT_SET_W, 300, ktype, 2);
    I(LDA_W, 300); I(STRUCT_TYPEP_W, ktype); I(STA_W, 304);
    I(LDA_W, 300); I(STRUCT_REF_W, ktype, 2); I(STA_W, 305);
    I(VALUES_W, 302, 4); I(MV_BIND, 254, 4); I(VALUES_W, 254, 3); I(MV_BIND_W, 310, 4);
    /* Add 1 and 2, double it, add 10, double it, and add 1, 2, and 10. */
    I(LDA_FUNCTION_W, kadd); I(STA_W, 306);
    I(LDA_FIXNUM, 1); I(STA_W, 400); I(LDA_FIXNUM, 2); I(STA_W, 401);
    I(CALL_GLOBAL_W, kadd, 400, 2); I(STA_W, 400); I(STA_W, 401);
    I(CALL_W, 306, 400, 2); I(STA_W, 400); I(LDA_CONST_W, K(ten)); I(STA_W, 401);
    I(APPLY_W, 306, 400, 2); I(STA_W, 400); I(STA_W, 401);
    I(CALL_PRIM_W, MISER_PRIM_INTEGER_ADD, 400, 2);
    for (kind = 0; kind < 3; kind++) {
        I(STA_W, 401); I(LDA_CONST_W, K(tail[kind])); I(STA_W, 307); I(MOVE_W, 306, 400);
        I(LDA_CONST_W, K(kind == 2 ? ten : FIX(kind + 1))); I(STA_W, 402);
        I(CALL_W, 307, 400, 3);
    }
    I(STA_W, 308);
    /* A call that is not translated, whose empty area starts at the end
     * of the frame, is no reason to interpret the rest. */
    I(LDA_NIL); I(JUMP_IF_NIL, skip); I(MV_CALL_W, 306, 403, 0);
    LABEL(skip);
    /* The first binding must leave native code to be given an index. */
    I(LDA_FIXNUM, 1); I(JUMP_IF_NOT_EQ, 0, again); I(BIND_W, K(late)); I(UNBIND, 1);
    LABEL(again);
    I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ_W, 0, loop);
    I(LDA_NIL); I(STA_0);
    for (i = 313; i >= 310; i--) {
        I(LDA_W, i); push_acc(&a);
    }
    I(LDA_W, 257); push_acc(&a); I(LDA_W, 308); push_acc(&a); I(RETURN);
    f = asm_end(&a, 403);
    for (i = 0; i < 2; i++) {
        entries = th->jit_entries;
        CHECK_LIST(call(f, 2, FIX(512), point), FIX(45), FIX(101), FIX(5), FIX(6), vm.t, vm.nil);
        CHECK(th->jit_entries == entries + (i ? 1 : 2) && th->bsp == th->binds.base);
    }

    /* Bind six registers to seven values from a list, then eight to those
     * six, and list the eight, after adding 8 to the first in acc. The region
     * has room for one such list but is a cons short of a second. After that
     * refill native code resumes at STA-0. If only a return is left it need
     * not, but the next call must still be native. */
    seven = vm.nil;
    for (i = 7; i > 0; i--) {
        seven = keep(make_cons(th, FIX(i), seven));
    }
    many = seven;
    for (i = 7; i < MISER_MULTIPLE_VALUES_LIMIT; i++) {
        many = make_cons(th, FIX(i), many);
    }
    keep(many);
    for (kind = 0; kind < 2; kind++) {
        asm_begin(&a);
        I(ENTRY, K(descriptor(1, 0, 0, 0, 0, 0)));
        I(LDA, 0); I(VALUES_LIST); I(MV_BIND, 1, 6); I(VALUES, 1, 6); I(MV_BIND_W, 300, 8);
        I(VALUES_W, 300, 8); I(LDA_W, 300); I(ADD_FIXNUM, 8); I(MV_LIST);
        if (!kind) {
            I(STA_0);
        }
        I(RETURN);
        f = asm_end(&a, 308);
        for (i = 0; i < JIT_THRESHOLD + 3; i++) {
            if (i == JIT_THRESHOLD) {
                while (th->conses.limit - th->conses.ptr < (8 + 7) * 2 * WORD_BYTES) {
                    make_cons(th, vm.nil, vm.nil);
                }
                th->conses.limit = th->conses.ptr + (8 + 7) * 2 * WORD_BYTES;
                entries = th->jit_entries;
            }
            CHECK_LIST(call(f, 1, seven), FIX(9), FIX(2), FIX(3), FIX(4), FIX(5), FIX(6),
                       vm.nil, vm.nil);
        }
        CHECK(th->jit_entries == entries + (kind ? 3 : 4));
        CHECK(call(f, 1, cdr(many)) == VM_RETURNED && nth(1, th->acc) == nth(2, many));
        CHECK(call(f, 1, many) == 100 + MISER_TRAP_TOO_MANY_VALUES);
        reset_preserving_kept();
        CHECK(call(f, 1, make_cons(th, FIX(1), FIX(2))) == 100 + MISER_TRAP_TYPE_ERROR);
        reset_preserving_kept();
    }

    /* (defun f (n x) (if (= n 0) x (+ (f (- n 1) x) n))), its tail recursive
     * form, and the first again with ENTRY, whose calls take the general
     * path. The interpreter returns from the frames deeper than JIT_DEPTH. */
    for (kind = 0; kind < 3; kind++) {
        value name = symbol();

        asm_begin_wide(&a);
        skip = asm_label(&a);
        if (kind == 2) {
            a.constants[0] = descriptor(2, 0, 0, 0, 0, 0);
            I(ENTRY, 0);
        } else {
            I(ENTRY_EXACT, 2);
        }
        I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, skip); I(LD_ADDI, 0, -1); I(STA_W, 300);
        if (kind == 1) {
            I(LD_ADD, 0, 1); I(STA_W, 301); I(TAIL_CALL_GLOBAL_W, K(name), 300, 2);
        } else {
            I(MOVE_W, 1, 301); I(CALL_GLOBAL_W, K(name), 300, 2); I(ADD, 0); I(RETURN);
        }
        LABEL(skip);
        I(LD_RETURN, 1);
        defun(name, asm_end(&a, 302));
        for (i = 0; i < 4; i++) {
            entries = th->jit_entries;
            CHECK_RESULT(call(name, 2, FIX(100), FIX(7)), FIX(5057));
        }
        CHECK(th->jit_entries == entries + 1 && th->sp == th->regs.base);
    }

    /* The number of a closed-over value is not a register of the closure's
     * small frame. The larger closure must be allocated as a large object. */
    for (count = 300; count <= 1100; count += 800) {
        asm_begin(&a);
        I(ENTRY_EXACT, 1); I(LDA_CLOSED_W, count - 1); I(ADD, 0); I(STA_0);
        I(LDA_CLOSED_W, 256); I(ADD, 0); I(RETURN);
        g = asm_end(&a, 1);
        asm_begin_wide(&a);
        loop = asm_label(&a);
        I(ENTRY_EXACT, 1); I(LDA_NIL); I(STA_1);
        I(LDA_FIXNUM, 20); I(STA_W, 4 + 256); I(LDA_FIXNUM, 3); I(STA_W, 3 + count);
        LABEL(loop);
        I(MAKE_CLOSURE_W, K(g), 4, count); I(STA_2); I(LDA, 1); I(CONS, 2); I(STA_1);
        I(LDA_FIXNUM, 1); I(STA_W, 7 + count); I(CALL_W, 2, 7 + count, 1); I(STA_3);
        I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
        I(LDA, 1); I(CONS, 3); I(RETURN);
        f = asm_end(&a, (unsigned)count + 8);
        CHECK(call(f, 1, FIX(2 * JIT_THRESHOLD)) == VM_RETURNED);
        /* Leave room for all six of the smaller closures. */
        collect();
        while (th->small.limit - th->small.ptr < MISER_BLOCK_BYTES / 2) {
            heap_reset_regions(th);
            symbol();
        }
        entries = th->jit_entries;
        CHECK(call(f, 1, FIX(6)) == VM_RETURNED && car(th->acc) == FIX(24));
        CHECK(th->jit_entries == entries + (count == 300 ? 1 : 6));
        for (l = cdr(th->acc); l != vm.nil; l = cdr(l)) {
            value header = obj(car(l))[0];

            CHECK(header_info(header) == (uint64_t)count);
            CHECK(!(header & HEADER_FLAG(MISER_FLAG_LARGE)) == (count == 300));
        }
    }

    /* A wide move changes the register that this loop would otherwise keep
     * in a native one: (dotimes (i n x) (setq x (+ (aref v i) y))). */
    f = keep(alloc_object(th, MISER_WIDETAG_DOUBLE_FLOAT_VECTOR, 512));
    CHECK(vector_set(th, f, FIX(510), flonum_encode(1.0)) == PRIM_OK);
    CHECK(vector_set(th, f, FIX(511), flonum_encode(2.0)) == PRIM_OK);
    asm_begin(&a);
    loop = asm_label(&a);
    skip = asm_label(&a);
    I(ENTRY_EXACT, 4); I(MOVE_W, 2, 300);
    LABEL(loop);
    I(LD_LESS, 1, 3); I(JUMP_IF_NIL, skip); I(MOVE_W, 300, 2);
    I(LD_AREF1_F64, 3, 0); I(ADD_F64, 2); I(STLD4, 0x32); I(ADD_FIXNUM, 1); I(STORE_JUMP, 3, loop);
    LABEL(skip);
    I(LD_RETURN, 2);
    g = asm_end(&a, 301);
    entries = th->jit_entries;
    CHECK_RESULT(call(g, 4, f, FIX(512), flonum_encode(0.5), FIX(0)), flonum_encode(2.5));
    CHECK(th->jit_entries == entries + 1);

    /* Call almost 4000 bytes of code from a loop of over 2000. The first
     * call of an already compiled body is also native. */
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA, 0);
    for (i = 0; i < 1990; i++) {
        I(ADD_FIXNUM, 1);
    }
    I(RETURN);
    g = asm_end(&a, 1);
    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 2);
    LABEL(loop);
    I(LDA_FIXNUM, 7); I(STA_6); I(CALL, 1, 6, 1);
    for (i = 0; i < 1000; i++) {
        I(ADD_FIXNUM, 1);
    }
    I(STA_2); I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ_W, 0, loop);
    I(LD_RETURN, 2);
    f = asm_end(&a, 7);
    CHECK_RESULT(call(f, 2, FIX(512), g), FIX(7 + 1990 + 1000));
    entries = th->jit_entries;
    CHECK_RESULT(call(f, 2, FIX(100), g), FIX(7 + 1990 + 1000));
    CHECK(th->jit_entries == entries + 2);
    end();
    return 0;
}
#endif

/* A function that returns STRUCT-REF of its argument. */
static value struct_ref(value name, int slot)
{
    struct assembler a;

    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA, 0); I(STRUCT_REF, K(name), slot); I(RETURN);
    return asm_end(&a, 1);
}

/* A function that stores its second argument with STRUCT-SET into its
 * first, and returns acc after it. */
static value struct_set(value name, int slot)
{
    struct assembler a;

    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(LDA, 1); I(STRUCT_SET, 0, K(name), slot); I(RETURN);
    return asm_end(&a, 2);
}

/* A function that returns STRUCT-TYPEP of its argument. */
static value struct_typep(value name)
{
    struct assembler a;

    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA, 0); I(STRUCT_TYPEP, K(name)); I(RETURN);
    return asm_end(&a, 1);
}

/* A function that returns INSTANCE-REF of its argument. */
static value instance_ref(int slot)
{
    struct assembler a;

    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(INSTANCE_REF, 0, slot); I(RETURN);
    return asm_end(&a, 1);
}

/* A function that stores its second argument with INSTANCE-SET into its
 * first, and returns acc after it. */
static value instance_set(int slot)
{
    struct assembler a;

    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(LDA, 1); I(INSTANCE_SET, 0, slot); I(RETURN);
    return asm_end(&a, 2);
}

/* Whether the call returned what the handler of STRUCTURE-TYPE-ERROR
 * returns, (datum . name). */
static int structure_trap(int status, value datum, value name)
{
    return status == VM_RETURNED && is_cons(th->acc) && car(th->acc) == datum &&
           cdr(th->acc) == name;
}

#ifdef MISER_JIT
/* Apply a structure instruction to x in native code that has only met
 * the instance hot, which it accepts. A store is of 42, and only the
 * STRUCT instructions use the name. The status is that of the call,
 * whose result is acc after the instruction, or 0 if native code did
 * not run. */
static int natively(unsigned op, value name, int slot, value hot, value x)
{
    struct assembler a;
    uint64_t entries = th->jit_entries;
    value f;
    int loop, status;

    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 3);
    LABEL(loop);
    if (op == MISER_OP_STRUCT_REF) {
        I(LDA, 0); I(STRUCT_REF, K(name), slot);
    } else if (op == MISER_OP_STRUCT_SET) {
        I(LDA_FIXNUM, 42); I(STRUCT_SET, 0, K(name), slot);
    } else if (op == MISER_OP_INSTANCE_REF) {
        I(INSTANCE_REF, 0, slot);
    } else if (op == MISER_OP_INSTANCE_SET) {
        I(LDA_FIXNUM, 42); I(INSTANCE_SET, 0, slot);
    } else {
        I(LDA, 0); I(STRUCT_TYPEP, K(name));
    }
    I(STA_3); I(MOVE, 1, 0); I(LD_ADDI, 2, -1); I(STA_2);
    I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 2, loop); I(LD_RETURN, 3);
    f = asm_end(&a, 4);
    if (call(f, 3, hot, hot, FIX(1024)) != VM_RETURNED) {
        return 0;
    }
    status = call(f, 3, hot, x, FIX(2));
    return th->jit_entries == entries + 2 ? status : 0;
}
#endif

/* STRUCT-REF, STRUCT-SET, and STRUCT-TYPEP accept an instance of the
 * named structure or of one that includes it, and the slots below the
 * length of its layout and its own number of slots; anything else traps
 * STRUCTURE-TYPE-ERROR, or is not of the type. POINT3 includes POINT. */
int test_structures(void)
{
    struct assembler a;
    value point, point3, empty, big, l2, l3, l0, lbig, p2, p3, e, small, odd;

    boot(1 << 20);
    exit_on_traps();
    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(LDA, 1); I(CONS, 0); I(RETURN);
    set_trap_handler(MISER_TRAP_STRUCTURE_TYPE_ERROR, asm_end(&a, 2));
    point = symbol();
    point3 = symbol();
    empty = symbol();
    big = symbol();
    l2 = make_layout(point, 2, 0);
    l3 = make_layout(point3, 3, l2);
    l0 = make_layout(empty, 0, 0);
    lbig = make_layout(big, 5, 0);
    p2 = make_instance(l2, 2);
    p3 = make_instance(l3, 3);
    e = make_instance(l0, 0);
    small = make_instance(lbig, 2);
    odd = make_instance(make_instance(vm.nil, 2), 2);

    CHECK_RESULT(call(struct_ref(point, 1), 1, p3), FIX(11));
    CHECK_RESULT(call(struct_ref(point3, 2), 1, p3), FIX(12));
    CHECK_RESULT(call(struct_ref(point, 2), 1, p3), FIX(12));
    CHECK(structure_trap(call(struct_ref(point, 2), 1, p2), p2, point));
    CHECK(structure_trap(call(struct_ref(point3, 0), 1, p2), p2, point3));
    CHECK(structure_trap(call(struct_ref(point, 0), 1, FIX(5)), FIX(5), point));
    CHECK(structure_trap(call(struct_ref(point, 0), 1, l2), l2, point));
    CHECK(structure_trap(call(struct_ref(empty, 0), 1, e), e, empty));
    /* The instance, not its layout, bounds what can be read. */
    CHECK_RESULT(call(struct_ref(big, 1), 1, small), FIX(11));
    CHECK(structure_trap(call(struct_ref(big, 2), 1, small), small, big));

    CHECK_RESULT(call(struct_set(point, 0), 2, p3, FIX(42)), FIX(42));
    CHECK(obj(p3)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS] == FIX(42));
    CHECK(structure_trap(call(struct_set(point3, 0), 2, p2, FIX(1)), p2, point3));
    CHECK(structure_trap(call(struct_set(big, 4), 2, small, FIX(1)), small, big));
    CHECK(obj(p2)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS] == FIX(10));

    CHECK_RESULT(call(struct_typep(point), 1, p3), vm.t);
    CHECK_RESULT(call(struct_typep(point3), 1, p3), vm.t);
    CHECK_RESULT(call(struct_typep(point3), 1, p2), vm.nil);
    CHECK_RESULT(call(struct_typep(empty), 1, e), vm.t);
    CHECK_RESULT(call(struct_typep(point), 1, vm.nil), vm.nil);
    CHECK_RESULT(call(struct_typep(point), 1, odd), vm.nil);

    /* INSTANCE-REF and INSTANCE-SET take an instance of any structure,
     * whatever its layout, and only the slots that it has. */
    CHECK_RESULT(call(instance_ref(1), 1, p2), FIX(11));
    CHECK_RESULT(call(instance_ref(2), 1, p3), FIX(12));
    CHECK_RESULT(call(instance_ref(1), 1, odd), FIX(11));
    CHECK(call(instance_ref(2), 1, p2) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
    CHECK(call(instance_ref(0), 1, e) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
    CHECK(call(instance_ref(0), 1, FIX(5)) == 100 + MISER_TRAP_TYPE_ERROR);
    CHECK(call(instance_ref(0), 1, vm.nil) == 100 + MISER_TRAP_TYPE_ERROR);
    CHECK_RESULT(call(instance_set(1), 2, odd, FIX(7)), FIX(7));
    CHECK(obj(odd)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + 1] == FIX(7));
    CHECK(call(instance_set(2), 2, odd, FIX(8)) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
    CHECK(call(instance_set(0), 2, FIX(5), FIX(8)) == 100 + MISER_TRAP_TYPE_ERROR);

#ifdef MISER_JIT
    /* Native code agrees, whichever instance it met first. A trap still
     * sees the instance and the name, and nothing is stored before it. */
    {
        value s2 = make_instance(l2, 2), s3 = make_instance(l3, 3), t2 = make_instance(l2, 2);
        value full = make_instance(lbig, 5), pair = keep(make_cons(th, vm.nil, vm.nil));

        CHECK_RESULT(natively(MISER_OP_STRUCT_REF, point, 1, s2, p2), FIX(11));
        CHECK_RESULT(natively(MISER_OP_STRUCT_REF, point, 1, s2, p3), FIX(11));
        CHECK_RESULT(natively(MISER_OP_STRUCT_REF, point, 1, s3, p2), FIX(11));
        CHECK_RESULT(natively(MISER_OP_STRUCT_REF, point3, 2, s3, p3), FIX(12));
        CHECK_RESULT(natively(MISER_OP_STRUCT_REF, big, 1, full, small), FIX(11));
        CHECK(structure_trap(natively(MISER_OP_STRUCT_REF, big, 2, full, small), small, big));
        CHECK(structure_trap(natively(MISER_OP_STRUCT_REF, point3, 1, s3, p2), p2, point3));
        CHECK(structure_trap(natively(MISER_OP_STRUCT_REF, point, 1, s2, e), e, point));
        CHECK(structure_trap(natively(MISER_OP_STRUCT_REF, point, 1, s2, FIX(5)), FIX(5), point));
        CHECK(structure_trap(natively(MISER_OP_STRUCT_REF, point, 1, s2, pair), pair, point));
        CHECK(structure_trap(natively(MISER_OP_STRUCT_REF, point, 1, s2, vm.nil), vm.nil, point));
        CHECK(structure_trap(natively(MISER_OP_STRUCT_REF, point, 1, s2, l2), l2, point));
        CHECK(structure_trap(natively(MISER_OP_STRUCT_REF, point, 1, s2, odd), odd, point));

        CHECK_RESULT(natively(MISER_OP_STRUCT_SET, point, 1, s2, t2), FIX(42));
        CHECK(obj(t2)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + 1] == FIX(42));
        CHECK_RESULT(natively(MISER_OP_STRUCT_SET, point, 0, s2, s3), FIX(42));
        CHECK(obj(s3)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS] == FIX(42));
        CHECK(structure_trap(natively(MISER_OP_STRUCT_SET, point3, 0, s3, t2), t2, point3));
        CHECK(structure_trap(natively(MISER_OP_STRUCT_SET, big, 0, full, t2), t2, big));
        CHECK(obj(t2)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS] == FIX(10));

        CHECK_RESULT(natively(MISER_OP_STRUCT_TYPEP, point, 0, s2, p2), vm.t);
        CHECK_RESULT(natively(MISER_OP_STRUCT_TYPEP, point, 0, s2, p3), vm.t);
        CHECK_RESULT(natively(MISER_OP_STRUCT_TYPEP, point3, 0, s3, p2), vm.nil);
        CHECK_RESULT(natively(MISER_OP_STRUCT_TYPEP, point, 0, s2, e), vm.nil);
        CHECK_RESULT(natively(MISER_OP_STRUCT_TYPEP, point, 0, s2, FIX(5)), vm.nil);
        CHECK_RESULT(natively(MISER_OP_STRUCT_TYPEP, point, 0, s2, pair), vm.nil);
        CHECK_RESULT(natively(MISER_OP_STRUCT_TYPEP, point, 0, s2, vm.nil), vm.nil);
        CHECK_RESULT(natively(MISER_OP_STRUCT_TYPEP, point, 0, s2, l2), vm.nil);
        CHECK_RESULT(natively(MISER_OP_STRUCT_TYPEP, point, 0, s2, odd), vm.nil);

        CHECK_RESULT(natively(MISER_OP_INSTANCE_REF, vm.nil, 1, s2, p3), FIX(11));
        CHECK_RESULT(natively(MISER_OP_INSTANCE_REF, vm.nil, 0, s2, odd), FIX(10));
        CHECK(natively(MISER_OP_INSTANCE_REF, vm.nil, 2, s3, p2) ==
              100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
        CHECK(natively(MISER_OP_INSTANCE_REF, vm.nil, 1, s2, FIX(5)) == 100 + MISER_TRAP_TYPE_ERROR);
        CHECK(natively(MISER_OP_INSTANCE_REF, vm.nil, 1, s2, pair) == 100 + MISER_TRAP_TYPE_ERROR);
        CHECK(natively(MISER_OP_INSTANCE_REF, vm.nil, 1, s2, vm.nil) == 100 + MISER_TRAP_TYPE_ERROR);
        CHECK_RESULT(natively(MISER_OP_INSTANCE_SET, vm.nil, 0, s2, odd), FIX(42));
        CHECK(obj(odd)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS] == FIX(42));
        CHECK(natively(MISER_OP_INSTANCE_SET, vm.nil, 2, s3, t2) ==
              100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
        CHECK(natively(MISER_OP_INSTANCE_SET, vm.nil, 0, s2, pair) == 100 + MISER_TRAP_TYPE_ERROR);
    }
#endif

    /* A layout made obsolete by a length of 0 allows no slot, nor does
     * one whose length is no fixnum. */
    obj(l2)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_LAYOUT_LENGTH_SLOT] = FIX(0);
    CHECK(structure_trap(call(struct_ref(point, 0), 1, p2), p2, point));
    CHECK_RESULT(call(struct_typep(point), 1, p2), vm.t);
#ifdef MISER_JIT
    CHECK(structure_trap(natively(MISER_OP_STRUCT_REF, point, 1, p3, p2), p2, point));
    CHECK_RESULT(natively(MISER_OP_STRUCT_TYPEP, point, 0, p3, p2), vm.t);
#endif
    obj(l2)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_LAYOUT_LENGTH_SLOT] = vm.t;
    CHECK(structure_trap(call(struct_ref(point, 0), 1, p2), p2, point));
#ifdef MISER_JIT
    CHECK(structure_trap(natively(MISER_OP_STRUCT_REF, point, 0, p3, p2), p2, point));
#endif
    end();
    return 0;
}

/* A function with the lambda-list descriptor d that returns its n
 * parameters as a list. */
static value parameters(value d, int n)
{
    struct assembler a;
    int i;

    asm_begin(&a);
    I(ENTRY, K(d));
    I(LDA_NIL);
    for (i = n - 1; i >= 0; i--) {
        I(CONS, i);
    }
    I(RETURN);
    return asm_end(&a, (unsigned)n);
}

/* Argument parsing: defaults, the leftmost of repeated keywords,
 * :allow-other-keys, and the errors. A trap exits with 100 plus its
 * number, and thread_reset clears what the exit left on the stacks. */
int test_entry(void)
{
    value f, kx, ky, kz, aok, unbound = MISER_UNBOUND_MARKER, args[40];
    int i;

    boot(1 << 20);
    exit_on_traps();
    kx = symbol();
    ky = symbol();
    kz = symbol();
    aok = vm.roots[MISER_ROOT_ALLOW_OTHER_KEYS];
    /* (a &optional (b 10) &rest r &key (x 1) y) */
    f = parameters(descriptor(1, 1, 1, 1, 0, 5, FIX(10), kx, FIX(1), ky, unbound), 5);
    CHECK_LIST(call(f, 1, FIX(1)), FIX(1), FIX(10), vm.nil, FIX(1), unbound);
    CHECK(call(f, 4, FIX(1), FIX(2), kx, FIX(5)) == VM_RETURNED);
    CHECK(nth(1, th->acc) == FIX(2) && nth(3, th->acc) == FIX(5) && nth(0, nth(2, th->acc)) == kx);
    CHECK(call(f, 8, FIX(1), FIX(2), ky, FIX(7), kx, FIX(5), kx, FIX(6)) == VM_RETURNED);
    CHECK(nth(3, th->acc) == FIX(5) && nth(4, th->acc) == FIX(7));
    CHECK(call(f, 4, FIX(1), FIX(2), kz, FIX(1)) == 100 + MISER_TRAP_UNKNOWN_KEYWORD_ARGUMENT);
    thread_reset(th);
    CHECK(call(f, 6, FIX(1), FIX(2), kz, FIX(1), aok, vm.t) == VM_RETURNED);
    CHECK(call(f, 8, FIX(1), FIX(2), aok, vm.nil, aok, vm.t, kz, FIX(1)) ==
          100 + MISER_TRAP_UNKNOWN_KEYWORD_ARGUMENT);
    thread_reset(th);
    CHECK(call(f, 3, FIX(1), FIX(2), kx) == 100 + MISER_TRAP_ODD_KEYWORD_ARGUMENTS);
    thread_reset(th);
    CHECK(call(f, 0) == 100 + MISER_TRAP_WRONG_ARGUMENT_COUNT);
    thread_reset(th);
    /* (&key (x 3) &allow-other-keys) */
    f = parameters(descriptor(0, 0, 0, 1, 1, 2, kx, FIX(3)), 1);
    CHECK_LIST(call(f, 4, kz, FIX(1), kx, FIX(2)), FIX(2));
    CHECK_LIST(call(f, 0), FIX(3));
    /* (a &optional b), where the prologue would compute b's default. */
    f = parameters(descriptor(1, 1, 0, 0, 0, 1, unbound), 2);
    CHECK_LIST(call(f, 1, FIX(1)), FIX(1), unbound);
    CHECK(call(f, 3, FIX(1), FIX(2), FIX(3)) == 100 + MISER_TRAP_WRONG_ARGUMENT_COUNT);
    thread_reset(th);
    /* (&rest r), with 40 arguments. */
    for (i = 0; i < 40; i++) {
        args[i] = FIX(i);
    }
    f = parameters(descriptor(0, 0, 1, 0, 0, 0), 1);
    CHECK(vm_call(th, f, 40, args) == VM_RETURNED && list_equal(car(th->acc), 40, args));
    end();
    return 0;
}

/* (apply #'rest-list 1 2 (apply #'rest-list suffix)). Both calls
 * forward the tail, even when each prefix cons triggers collection. */
int test_apply_rest(void)
{
    struct assembler a;
    value d, f, g, suffix;

    boot(64 * 1024);
    exit_on_traps();
    d = descriptor(0, 0, 1, 0, 0, 0);
    obj(d)[3] = FIX(0);
    asm_begin(&a);
    I(ENTRY, K(d));
    I(LDA, 0); I(RETURN);
    f = asm_end(&a, 1);
    asm_begin(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_CONST, K(f)); I(STA, 1);
    I(MOVE, 0, 5); I(APPLY, 1, 5, 1); I(STA, 7);
    I(LDA_FIXNUM, 1); I(STA, 5); I(LDA_FIXNUM, 2); I(STA, 6);
    I(TAIL_APPLY, 1, 5, 3); I(RETURN_MV);
    g = asm_end(&a, 8);
    vm.heap.stress = 1;
    heap_reset_regions(th);
    suffix = make_cons(th, FIX(3), vm.nil);
    CHECK_LIST(call(g, 1, suffix), FIX(1), FIX(2), FIX(3));
    CHECK(cdr(cdr(th->acc)) == suffix);
    CHECK_LIST(call(g, 1, vm.nil), FIX(1), FIX(2));
    CHECK(call(g, 1, make_cons(th, FIX(3), FIX(4))) == 100 + MISER_TRAP_TYPE_ERROR);
    end();
    return 0;
}

/* The handler of stack exhaustion throws out of a deep recursion,
 * twice, since the reserve zone closes again after the exit: once when
 * a function's frame reaches the zone, and once when the frame of a
 * trap's handler does. */
int test_stack_exhausted(void)
{
    struct assembler a;
    value tag, deep, top, plain, trapping, result, id;
    int land, round;

    boot(64 * 1024);
    tag = symbol();
    deep = symbol();
    /* (defun deep () (1+ (deep))) */
    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(CALL_GLOBAL, K(deep), 3, 0); I(ADD_FIXNUM, 1); I(RETURN);
    plain = asm_end(&a, 3);
    /* (defun deep () (+ t t) (deep)), whose addition traps GENERIC-ADD,
     * and the handler returns T. */
    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_T); I(STA, 0); I(ADD, 0);
    I(CALL_GLOBAL, K(deep), 3, 0); I(RETURN);
    trapping = asm_end(&a, 3);
    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(LDA_T); I(RETURN);
    set_trap_handler(MISER_TRAP_GENERIC_ADD, asm_end(&a, 2));
    /* (throw 'tag 'tag) */
    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CONST, K(tag)); I(STA, 0); I(STA, 1); I(VALUES, 1, 1); I(THROW, 0);
    set_trap_handler(MISER_TRAP_CONTROL_STACK_EXHAUSTED, asm_end(&a, 2));
    /* (catch 'tag (deep)) */
    asm_begin(&a);
    land = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CONST, K(tag)); I(STA, 0); I(CATCH, 0, land);
    I(CALL_GLOBAL, K(deep), 4, 0);
    LABEL(land);
    I(UNCATCH); I(RETURN_MV);
    top = asm_end(&a, 4);
    for (round = 0; round < 2; round++) {
        defun(deep, round ? trapping : plain);
        CHECK_RESULT(call(top, 0), tag);
        CHECK(th->regs.limit < th->regs.end && th->sp == th->regs.base);
        CHECK(th->csp == th->ctl.base);
    }
    /* A 96 KB frame crosses the same 64 KB limit on a new thread. */
    asm_begin(&a);
    I(ENTRY_EXACT, 0); I(LDA_NIL); I(RETURN);
    defun(deep, asm_end(&a, 96 * 1024 / WORD_BYTES));
    result = symbol();
    asm_begin(&a);
    I(ENTRY_EXACT, 0); I(LDA_CONST, K(top)); I(STA, 0); I(CALL, 0, 4, 0);
    I(STA_SPECIAL, K(result)); I(RETURN);
    id = primitive(MISER_PRIM_MAKE_THREAD, asm_end(&a, 4), 0, 0, 0);
    CHECK(primitive(MISER_PRIM_JOIN_THREAD, id, 0, 0, 0) == vm.t);
    CHECK(obj(result)[MISER_SYMBOL_VALUE] == tag);
    end();
    return 0;
}

/* Code made at run time by MAKE-TEMPLATE: (lambda (s) (progv (list s)
 * '(7) *x*)), whose BIND-X needs a symbol, called by
 * (lambda (s) (funcall (make-template x 1 constants bytecode) s)). */
int test_make_template(void)
{
    struct assembler a;
    value x, constants, bytecode, f;

    boot(1 << 20);
    exit_on_traps();
    x = symbol();
    obj(x)[MISER_SYMBOL_VALUE] = FIX(-1);
    asm_begin(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 7); I(BIND_X, 0);
    I(LDA_SPECIAL, K(x)); I(UNBIND, 1); I(RETURN);
    constants = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, a.nconstants));
    memcpy(obj(constants) + 1, a.constants, a.nconstants * sizeof(value));
    bytecode = keep(alloc_object(th, MISER_WIDETAG_U8_VECTOR, a.length));
    memcpy(obj(bytecode) + 1, a.code, a.length);
    asm_begin(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_CONST, K(x)); I(STA, 1); I(LDA_FIXNUM, 1); I(STA, 2);
    I(LDA_CONST, K(constants)); I(STA, 3); I(LDA_CONST, K(bytecode)); I(STA, 4);
    I(CALL_PRIM, MISER_PRIM_MAKE_TEMPLATE, 1, 4);
    I(STA, 1); I(MOVE, 0, 8);
    I(CALL, 1, 8, 1); I(RETURN);
    f = asm_end(&a, 9);
    CHECK_RESULT(call(f, 1, x), FIX(7));
    CHECK(obj(x)[MISER_SYMBOL_VALUE] == FIX(-1) && th->bsp == th->binds.base);
    CHECK(call(f, 1, FIX(3)) == 100 + MISER_TRAP_TYPE_ERROR);
    end();
    return 0;
}

/* INDEX-OUT-OF-BOUNDS passes the limit, which counts what the index
 * counts: a handler that returns it makes SVREF of a vector of 3, and
 * BYTE-REF of a string of 2 characters in 3 bytes, return 3. BYTE-REF
 * also reads a template's bytecode. OBJECT-REF traps with limit 0 on an
 * object without a header, and with MISER_GC_VERIFY, OBJECT-REF-X past
 * the 6 words of a symbol traps with limit 6. HEADER-INFO traps
 * TYPE-ERROR with class HEADERED on an object without a header, which
 * TYPEP-CLASS tells. */
int test_index_limits(void)
{
    struct assembler a;
    value svref, byte_ref, plist, ref_x, info, headered, s;
    size_t length;

    boot(1 << 20);
    asm_begin(&a);
    I(ENTRY_EXACT, 3); I(LDA, 2); I(RETURN);
    set_trap_handler(MISER_TRAP_INDEX_OUT_OF_BOUNDS, asm_end(&a, 3));
    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(LDA, 1); I(RETURN);
    set_trap_handler(MISER_TRAP_TYPE_ERROR, asm_end(&a, 2));
    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(LDA, 1); I(SVREF, 0); I(RETURN);
    svref = asm_end(&a, 2);
    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(LDA, 1); I(BYTE_REF, 0); I(RETURN);
    byte_ref = asm_end(&a, 2);
    length = a.length;
    CHECK_RESULT(call(svref, 2, keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 3)), FIX(7)),
                 FIX(3));
    s = keep(make_string(th, "a\xc3\xa9", 3));
    CHECK_RESULT(call(byte_ref, 2, s, FIX(2)), FIX(0xA9));
    CHECK_RESULT(call(byte_ref, 2, s, FIX(3)), FIX(3));
    CHECK_RESULT(call(byte_ref, 2, byte_ref, FIX(0)), FIX(MISER_OP_ENTRY_EXACT));
    CHECK_RESULT(call(byte_ref, 2, byte_ref, FIX(100)), FIX((int64_t)length));

    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(OBJECT_REF, 0, MISER_SYMBOL_PLIST); I(RETURN);
    plist = asm_end(&a, 1);
    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(LDA, 1); I(OBJECT_REF_X, 0); I(RETURN);
    ref_x = asm_end(&a, 2);
    CHECK_RESULT(call(plist, 1, keep(make_cons(th, FIX(1), FIX(2)))), FIX(0));
    s = symbol();
    vm.heap.verify = 1;
    CHECK_RESULT(call(ref_x, 2, s, FIX(MISER_SYMBOL_PLIST)), obj(s)[MISER_SYMBOL_PLIST]);
    CHECK_RESULT(call(ref_x, 2, s, FIX(6)), FIX(6));
    vm.heap.verify = 0;

    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA, 0); I(HEADER_INFO); I(RETURN);
    info = keep(asm_end(&a, 1));
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA, 0); I(TYPEP_CLASS, MISER_CLASS_HEADERED); I(RETURN);
    headered = keep(asm_end(&a, 1));
    CHECK_RESULT(call(info, 1, keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 3))), FIX(3));
    CHECK_RESULT(call(info, 1, FIX(0)), FIX(MISER_CLASS_HEADERED));
    CHECK_RESULT(call(info, 1, keep(make_cons(th, FIX(1), FIX(2)))), FIX(MISER_CLASS_HEADERED));
    CHECK_RESULT(call(headered, 1, s), vm.t);
    CHECK_RESULT(call(headered, 1, make_character('a')), vm.nil);
#if SIZE_MAX == UINT32_MAX
    /* The length fits, but the byte count doesn't. Report it without wrapping. */
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA, 0); I(RETURN);
    set_trap_handler(MISER_TRAP_HEAP_EXHAUSTED, asm_end(&a, 1));
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA, 0); I(ALLOCATE_VECTOR, MISER_WIDETAG_SIMPLE_VECTOR); I(RETURN);
    CHECK_RESULT(call(asm_end(&a, 1), 1, FIX(INT64_C(1) << 29)), FIX((INT64_C(1) << 32) + 8));
#endif
    end();
    return 0;
}

/* A u8-vector of the n foreign types, the result's first. */
static value foreign_types(int n, ...)
{
    value v = keep(alloc_object(th, MISER_WIDETAG_U8_VECTOR, (uint64_t)n));
    va_list ap;
    int i;

    va_start(ap, n);
    for (i = 0; i < n; i++) {
        ((unsigned char *)(obj(v) + 1))[i] = (unsigned char)va_arg(ap, int);
    }
    va_end(ap);
    return v;
}

#ifndef MISER_NO_FFI
/* Call the callback cb, of signature two, from Lisp through FOREIGN-CALL:
 * cb is the callback itself. Recurse through a callback 400 deep, as
 * (defun r (n) (if (= n 0) 0 (1+ (foreign-call *r* sig (vector (1- n)))))),
 * where *r* is r's callback. Then check that an exit cannot leave a
 * callback: a throw to a catch outside it traps INVALID-EXIT, whose
 * handler here returns 5 as the throw's value. */
static int check_callbacks(value cb, value two)
{
    struct assembler a;
    value args, tag, thrower, none, one, deep, r;
    int land, zero;

    args = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 2));
    obj(args)[1] = FIX(7);
    obj(args)[2] = FIX(-3);
    asm_begin(&a);
    I(ENTRY_EXACT, 3); I(CALL_PRIM, MISER_PRIM_FOREIGN_CALL, 0, 3); I(RETURN);
    CHECK_RESULT(call(asm_end(&a, 3), 3, cb, two, args), FIX(10));

    deep = symbol();
    one = foreign_types(2, MISER_FOREIGN_TYPE_S32, MISER_FOREIGN_TYPE_S32);
    args = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 1));
    asm_begin(&a);
    zero = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, zero);
    I(LDA_FIXNUM, 1); I(SUB, 0); I(STA, 5);
    I(LDA_CONST, K(args)); I(STA, 3); I(LDA_FIXNUM, 0); I(STA, 4);
    I(LDA, 5); I(SET_SVREF, 3, 4);
    I(LDA_SPECIAL, K(deep)); I(STA, 1); I(LDA_CONST, K(one)); I(STA, 2);
    I(CALL_PRIM, MISER_PRIM_FOREIGN_CALL, 1, 3);
    I(STA, 5); I(LDA_FIXNUM, 1); I(ADD, 5); I(RETURN);
    LABEL(zero);
    I(LDA_FIXNUM, 0); I(RETURN);
    r = asm_end(&a, 6);
    obj(deep)[MISER_SYMBOL_VALUE] = keep(primitive(MISER_PRIM_FOREIGN_CALLBACK, r, one, 0, 0));
    CHECK_RESULT(call(r, 1, FIX(400)), FIX(400));

    tag = symbol();
    asm_begin(&a);
    I(ENTRY_EXACT, 0); I(LDA_CONST, K(tag)); I(STA, 0); I(LDA_FIXNUM, 1); I(THROW, 0); I(RETURN);
    thrower = asm_end(&a, 1);
    none = foreign_types(1, MISER_FOREIGN_TYPE_S32);
    cb = keep(primitive(MISER_PRIM_FOREIGN_CALLBACK, thrower, none, 0, 0));
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA_FIXNUM, 5); I(RETURN);
    set_trap_handler(MISER_TRAP_INVALID_EXIT, asm_end(&a, 1));
    asm_begin(&a);
    land = asm_label(&a);
    I(ENTRY_EXACT, 3);
    I(LDA_CONST, K(tag)); I(STA, 3); I(CATCH, 3, land);
    I(CALL_PRIM, MISER_PRIM_FOREIGN_CALL, 0, 3);
    LABEL(land);
    I(UNCATCH); I(RETURN);
    args = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 0));
    CHECK_RESULT(call(asm_end(&a, 4), 3, cb, none, args), FIX(5));
    CHECK(th->csp == th->ctl.base && th->exit_floor == 0);
    return 0;
}
#endif

/* A function calls one with a smaller frame that collects, directly or in
 * a callback from C, first interpreted and then as native code. The upper
 * registers of the caller stay usable, and what its registers hold lives. */
int test_collection_below_larger_frame(void)
{
    static const unsigned sizes[] = {60, 40000};
    int m, i;

    for (m = 0; m < 4; m++) {
        struct assembler a;
        value name, cold, collector, f;

        boot(1 << 20);
        exit_on_traps();
        name = symbol();
        asm_begin(&a);
        I(ENTRY_EXACT, 0); I(LDA_FIXNUM, 3); I(RETURN);
        cold = keep(asm_end(&a, 1));
        asm_begin(&a);
        I(ENTRY_EXACT, 0);
        I(LDA_T); I(STA, 0); I(CALL_PRIM, MISER_PRIM_GC, 0, 1); I(LDA_FIXNUM, 1); I(RETURN);
        collector = keep(asm_end(&a, 1));
        if (m >= 2) {
#ifdef MISER_NO_FFI
            end();
            break;
#else
            value types = foreign_types(1, MISER_FOREIGN_TYPE_S32);
            value none = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 0));
            value cb = keep(primitive(MISER_PRIM_FOREIGN_CALLBACK, collector, types, 0, 0));

            asm_begin(&a);
            I(ENTRY_EXACT, 0);
            I(LDA_CONST, K(cb)); I(STA, 0); I(LDA_CONST, K(types)); I(STA, 1);
            I(LDA_CONST, K(none)); I(STA, 2);
            I(CALL_PRIM, MISER_PRIM_FOREIGN_CALL, 0, 3); I(RETURN);
            collector = keep(asm_end(&a, 3));
#endif
        }
        asm_begin(&a);
        I(ENTRY, K(descriptor(0, 0, 0, 0, 0, 0)));
        I(LDA_FIXNUM, 9); I(STA, 1); I(LDA_NIL); I(CONS, 1); I(STA, 1);
        I(CALL_GLOBAL, K(name), 8, 0); I(STA, 0);
        I(CALL_GLOBAL, K(name), 8, 0); I(LDA, 1); I(CAR); I(ADD, 0); I(RETURN);
        f = keep(asm_end(&a, sizes[m % 2]));
        defun(name, collector);
        CHECK_RESULT(call(f, 0), FIX(10));
        defun(name, cold);
        for (i = 0; i < 300; i++) {
            CHECK_RESULT(call(f, 0), FIX(12));
        }
#ifdef MISER_JIT
        CHECK(th->jit_entries > 1);
#endif
        defun(name, collector);
        CHECK_RESULT(call(f, 0), FIX(10));
        end();
    }
    return 0;
}

/* A foreign callback runs a Lisp function, here one that subtracts, when
 * a foreign function calls it. A VM without libffi makes no callbacks. */
int test_foreign_callbacks(void)
{
    struct assembler a;
    value sub, two, cb;

    boot(1 << 20);
    asm_begin(&a);
    I(ENTRY_EXACT, 2); I(LDA, 1); I(SUB, 0); I(RETURN);
    sub = asm_end(&a, 2);
    two = foreign_types(3, MISER_FOREIGN_TYPE_S32, MISER_FOREIGN_TYPE_S32, MISER_FOREIGN_TYPE_S32);
    cb = primitive(MISER_PRIM_FOREIGN_CALLBACK, sub, two, 0, 0);
#ifdef MISER_NO_FFI
    CHECK(cb == vm.nil);
#else
    CHECK(is_type(cb, MISER_WIDETAG_FOREIGN_POINTER) && check_callbacks(keep(cb), two) == 0);
#endif
    end();
    return 0;
}

#ifndef MISER_NO_FFI
struct caller {
    int32_t (*callback)(int32_t);
    int32_t from, sum;
};

static void call_back(void *arg)
{
    struct caller *c = arg;
    int32_t i;

    for (i = 0; i < 200; i++) {
        c->sum += c->callback(c->from + i);
    }
}

/* Have n system threads, which Lisp does not know, call the callback. */
static int call_from_threads(struct caller *callers, int n)
{
    void *threads[4];
    int i, started = 0;

    enter_safe(th);
    for (i = 0; i < n; i++) {
        started += os_thread_start(call_back, &callers[i], &threads[i]) == 0;
    }
    for (i = 0; i < started; i++) {
        os_thread_join(threads[i]);
    }
    leave_safe(th);
    return started == n;
}

/* The function of a callback gets its arguments through the trap handler,
 * which also hears of the end of each thread. */
static int check_foreign_threads(void)
{
    struct assembler a;
    struct caller callers[4];
    value counts, handler, one, f, cb;
    int i, ends;

    counts = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 2));
    obj(counts)[1] = obj(counts)[2] = FIX(0);
    asm_begin(&a);
    ends = asm_label(&a);
    I(ENTRY, K(descriptor(1, 1, 0, 0, 0, 1, vm.nil)));
    I(LDA_CONST, K(counts)); I(STA, 2); I(LDA_FIXNUM, 1); I(STA, 4);
    I(LDA, 0); I(JUMP_IF_NIL, ends);
    I(LDA_FIXNUM, 1); I(STA, 3); I(CALL_PRIM, MISER_PRIM_ATOMIC_ADD, 2, 3);
    I(MOVE, 1, 9); I(TAIL_CALL, 0, 9, 1);
    LABEL(ends);
    I(LDA_FIXNUM, 2); I(STA, 3); I(CALL_PRIM, MISER_PRIM_ATOMIC_ADD, 2, 3); I(RETURN);
    handler = keep(asm_end(&a, 10));
    set_trap_handler(MISER_TRAP_FOREIGN_THREAD, handler);
    /* (lambda (x) (car (cons (+ x 1) nil))) */
    asm_begin(&a);
    I(ENTRY_EXACT, 1);
    I(LDA, 0); I(ADD_FIXNUM, 1); I(STA, 1); I(LDA_NIL); I(CONS, 1); I(CAR); I(RETURN);
    f = keep(asm_end(&a, 2));
    one = foreign_types(2, MISER_FOREIGN_TYPE_S32, MISER_FOREIGN_TYPE_S32);
    cb = keep(primitive(MISER_PRIM_FOREIGN_CALLBACK, f, one, 0, 0));
    CHECK(is_type(cb, MISER_WIDETAG_FOREIGN_POINTER));
    for (i = 0; i < 4; i++) {
        callers[i].callback = (int32_t (*)(int32_t))(uintptr_t)obj(cb)[MISER_FOREIGN_POINTER_ADDRESS];
        callers[i].from = 1000 * i;
        callers[i].sum = 0;
    }
    vm.heap.stress = 1;
    CHECK(call_from_threads(callers, 4));
    vm.heap.stress = 0;
    for (i = 0; i < 4; i++) {
        CHECK(callers[i].sum == 200 * 1000 * i + 200 * 201 / 2);
        callers[i].sum = 0;
    }
    CHECK(obj(counts)[1] == FIX(800) && obj(counts)[2] == FIX(4));
    CHECK(vm.threads == th && !th->next && vm.running == 1);
    /* Without a handler, C gets zero. */
    set_trap_handler(MISER_TRAP_FOREIGN_THREAD, vm.nil);
    CHECK(call_from_threads(callers, 1) && callers[0].sum == 0);
    return 0;
}
#endif

/* Threads that C made can call back too, while others collect. */
int test_foreign_threads(void)
{
    boot(1 << 20);
#ifndef MISER_NO_FFI
    CHECK(check_foreign_threads() == 0);
#endif
    end();
    return 0;
}

/* Images. */

#define IMAGE_FILE "miser-test.mir"
#define RESAVED_FILE "miser-test-2.mir"
#define PROGRAM_FILE "miser-test-program"
#define MOVED_FILE "miser-test-moved"

/* A Lisp string of the C string. */
static value text(const char *s)
{
    value v = keep(alloc_object(th, MISER_WIDETAG_STRING, strlen(s)));

    memcpy(obj(v) + 1, s, strlen(s));
    return v;
}

/* Start a VM whose heap holds, after garbage objects, a program whose
 * initial function returns (* (sum-list '(1 2 3 4 5)) *scale*) and has a
 * debug-info record made at run time, and lisp-roots #(vector
 * weak-vector weak-pointer) for check_cards. Return
 * (lambda (path) (let ((*scale* 99)) (write-image path #'main 0 0))), which
 * saves *scale* with its global value, 10. Saving moves the record to
 * the cold section, keeps the weak vector's first pair, whose key T
 * lives, and clears its second pair and the weak pointer, whose objects
 * nothing else refers to. */
static value build(int garbage)
{
    struct assembler a;
    value sum, scale, list, main, *r, *e;
    int loop, done, i;

    boot(1 << 20);
    vm.heap.threshold = (size_t)-1;
    for (i = 0; i < garbage; i++) {
        alloc_object(th, MISER_WIDETAG_U8_VECTOR, (uint64_t)i);
    }
    sum = symbol();
    scale = symbol();
    obj(scale)[MISER_SYMBOL_VALUE] = FIX(10);
    /* (defun sum-list (l) (let ((s 0)) (dolist (x l s) (incf s x)))) */
    asm_begin(&a);
    loop = asm_label(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 0); I(STA, 1);
    LABEL(loop);
    I(LDA, 0); I(JUMP_IF_NIL, done);
    I(CAR); I(ADD, 1); I(STA, 1);
    I(LDA, 0); I(CDR); I(STA, 0);
    I(JUMP, loop);
    LABEL(done);
    I(LDA, 1); I(RETURN);
    defun(sum, asm_end(&a, 2));
    for (list = vm.nil, i = 5; i >= 1; i--) {
        list = make_cons(th, FIX(i), list);
    }
    keep(list);
    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CONST, K(list)); I(STA, 4);
    I(CALL_GLOBAL, K(sum), 4, 1);
    I(STA, 0); I(LDA_SPECIAL, K(scale)); I(MUL, 0);
    I(RETURN);
    main = asm_end(&a, 5);
    obj(main)[MISER_TEMPLATE_DEBUG_INFO] = alloc_object(th, MISER_WIDETAG_U8_VECTOR, 5);
    memcpy(obj(obj(main)[MISER_TEMPLATE_DEBUG_INFO]) + 1, "debug", 5);
    vm.roots[MISER_ROOT_LISP_ROOTS] = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 3);
    r = obj(vm.roots[MISER_ROOT_LISP_ROOTS]);
    r[1] = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 79);
    r[2] = weak_vector(MISER_WEAKNESS_KEY, 4);
    e = obj(r[2]) + MISER_WEAK_VECTOR_FIXED_WORDS;
    e[0] = vm.t;
    e[1] = fresh(8);
    e[2] = fresh(9);
    e[3] = fresh(10);
    r[3] = weak_pointer(fresh(11));
    asm_begin(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 99); I(BIND, K(scale));
    I(LDA_CONST, K(main)); I(STA, 1);
    I(LDA_FIXNUM, 0); I(STA, 2); I(STA, 3);
    I(CALL_PRIM, MISER_PRIM_WRITE_IMAGE, 0, 4);
    I(UNBIND, 1); I(RETURN);
    return asm_end(&a, 4);
}

/* The bytes of the file, and their number in *size, or 0. */
static char *slurp(const char *path, size_t *size)
{
    FILE *f = fopen(path, "rb");
    long n = f && fseek(f, 0, SEEK_END) == 0 ? ftell(f) : -1;
    char *bytes = 0;

    if (n > 0 && fseek(f, 0, SEEK_SET) == 0) {
        *size = (size_t)n;
        bytes = malloc(*size);
        if (bytes && fread(bytes, 1, *size, f) != *size) {
            free(bytes);
            bytes = 0;
        }
    }
    if (f) {
        fclose(f);
    }
    return bytes;
}

static void put_le(unsigned char *p, uint64_t word, int bytes)
{
    int i;

    for (i = 0; i < bytes; i++) {
        p[i] = (unsigned char)(word >> (8 * i));
    }
}

/* Write a program file: a stand-in for the VM in the first segment,
 * the image file's bytes, and the trailer.
 * Format p makes a plain program; w, e, and m the headers that say where
 * the image is in a PE, ELF, or Mach-O file, which then go on with bytes
 * that stand for a signature, so that the trailer is not at the end.
 * W and E use PE32 and ELF32 instead of PE32+ and ELF64. */
static int embed(const char *program, const char *image, char format)
{
    size_t n = 0;
    char *bytes = slurp(image, &n);
    unsigned char *h = calloc(1, MISER_SEGMENT_ALIGNMENT), trailer[16];
    uint64_t segment = MISER_SEGMENT_ALIGNMENT, section = n + sizeof trailer;
    FILE *f = fopen(program, "wb");
    int ok = bytes && h && f;

    put_le(trailer, MISER_PROGRAM_MAGIC, 8);
    put_le(trailer + 8, n, 8);
    if (ok && format == 'p') {
        memcpy(h, "not a VM", 8);
    } else if (ok && (format == 'w' || format == 'W')) {
        unsigned char *optional = h + 64 + 24;
        unsigned char *directories = optional + (format == 'W' ? 96 : 112);

        memcpy(h, "MZ", 2);
        put_le(h + 0x3C, 64, 4);
        memcpy(h + 64, "PE\0\0", 4);
        put_le(optional, format == 'W' ? 0x10B : 0x20B, 2);
        put_le(directories - 4, 16, 4);
        put_le(directories + 32, segment + section, 4);
        put_le(directories + 36, 8, 4);
    } else if (ok && (format == 'e' || format == 'E')) {
        int narrow = format == 'E';
        int width = narrow ? 4 : 8;
        unsigned stride = narrow ? 40 : 64;
        unsigned offset = narrow ? 0x10 : 0x18;
        unsigned char *names = h + 1024 + stride, *note = names + stride;

        memcpy(h, narrow ? "\177ELF\1\1" : "\177ELF\2\1", 6);
        put_le(h + (narrow ? 0x20 : 0x28), 1024, width);
        put_le(h + (narrow ? 0x2E : 0x3A), stride, 2);
        put_le(h + (narrow ? 0x30 : 0x3C), 3, 2);
        put_le(h + (narrow ? 0x32 : 0x3E), 1, 2);
        memcpy(h + 512, "\0.shstrtab\0.note.miser", 23);
        put_le(names, 1, 4);
        put_le(names + 4, 3, 4);
        put_le(names + offset, 512, width);
        put_le(names + offset + width, 23, width);
        put_le(note, 11, 4);
        put_le(note + 4, 7, 4);
        put_le(note + offset, segment, width);
        put_le(note + offset + width, section, width);
    } else if (ok && format == 'm') {
        put_le(h, 0xFEEDFACF, 4);
        put_le(h + 16, 1, 4);
        put_le(h + 20, 152, 4);
        put_le(h + 32, 0x19, 4);
        put_le(h + 36, 152, 4);
        memcpy(h + 40, "__MISER", 7);
        put_le(h + 32 + 64, 1, 4);
        memcpy(h + 32 + 72, "__miser", 7);
        put_le(h + 32 + 72 + 40, section, 8);
        put_le(h + 32 + 72 + 48, segment, 4);
    }
    if (ok) {
        ok = fwrite(h, 1, MISER_SEGMENT_ALIGNMENT, f) == MISER_SEGMENT_ALIGNMENT &&
             fwrite(bytes, 1, n, f) == n && fwrite(trailer, 1, sizeof trailer, f) == sizeof trailer &&
             (format == 'p' || fwrite("SIGNATUR", 1, 8, f) == 8);
    }
    if (f) {
        ok = fclose(f) == 0 && ok;
    }
    free(bytes);
    free(h);
    return ok;
}

/* Whether the program written by embed in format holds the image at its
 * first segment boundary. */
static int finds(const char *program, const char *image, char format)
{
    uint64_t start = 0;
    int ok;
    long fd;

    if (!embed(program, image, format)) {
        return 0;
    }
    fd = os_open(program, MISER_OPEN_INPUT);
    ok = fd >= 0 && image_embedded(fd, &start) && start == MISER_SEGMENT_ALIGNMENT;
    if (fd >= 0) {
        os_close(fd);
    }
    return remove(program) == 0 && ok;
}

static int card_dirty(value *slot)
{
    return atomic_load(&vm.image.cards[((char *)slot - vm.image.base) >> CARD_SHIFT]) != 0;
}

#define BAD_FILE "miser-test-bad.mir"

/* Load the image at offset start of the file at path, as main does. */
static int load(const char *path, uint64_t start)
{
    return image_load(os_open(path, MISER_OPEN_INPUT), path, start);
}

/* Whether loading fails, rather than crashing, for the image of n bytes
 * with its bytes at offset, if below n, replaced by the first size bytes
 * of word, and cut to its first keep bytes. */
static int rejected(const char *image, size_t n, size_t keep, size_t offset, uint64_t word,
                    size_t size)
{
    char *copy = malloc(n);
    FILE *f = fopen(BAD_FILE, "wb");
    int ok = copy && f;

    if (ok) {
        memcpy(copy, image, n);
        if (offset < n) {
            memcpy(copy + offset, &word, size);
        }
        ok = fwrite(copy, 1, keep, f) == keep;
    }
    if (f) {
        ok = fclose(f) == 0 && ok;
    }
    free(copy);
    return ok && load(BAD_FILE, 0) == -1;
}

/* Malformed images, loaded where they must be relocated, fail to load:
 * one cut short, extents that overflow or pass the end of the file, a
 * NIL outside the image, an invalid header, a wrong entry of the
 * object-start table, a root that points into the middle of an object,
 * and a template whose bytecode length is negative. */
static int check_malformed(const char *image, size_t n)
{
    uint64_t h[MISER_IMAGE_HEADER_WORDS], last, cold, function, header;
    uint32_t start1;

    memcpy(h, image, sizeof h);
    last = h[MISER_IMAGE_HEADER_OBJECTS_FILE_OFFSET] +
           (h[MISER_IMAGE_HEADER_CONSES_BYTES]
                ? h[MISER_IMAGE_HEADER_CONSES_OFFSET] + h[MISER_IMAGE_HEADER_CONSES_BYTES]
                : h[MISER_IMAGE_HEADER_OBJECTS_BYTES]);
    cold = h[MISER_IMAGE_HEADER_COLD_FILE_OFFSET] + h[MISER_IMAGE_HEADER_COLD_BYTES];
    last = cold > last ? cold : last;
    memcpy(&start1, image + h[MISER_IMAGE_HEADER_CARDS_FILE_OFFSET] + 4, 4);
    function = h[MISER_IMAGE_HEADER_OBJECTS_FILE_OFFSET] +
               ((h[MISER_IMAGE_HEADER_ROOTS + MISER_ROOT_INITIAL_FUNCTION] &
                 ~(uint64_t)MISER_LOWTAG_MASK) - h[MISER_IMAGE_HEADER_PREFERRED_BASE]);
    memcpy(&header, image + function, 8);
    CHECK(header_widetag(header) == MISER_WIDETAG_TEMPLATE);
    CHECK(rejected(image, n, (size_t)last - 1, n, 0, 0));
    CHECK(rejected(image, n, (size_t)h[MISER_IMAGE_HEADER_OBJECTS_FILE_OFFSET] + 8, n, 0, 0));
    CHECK(rejected(image, n, n, WORD_BYTES * MISER_IMAGE_HEADER_CARDS_COUNT, UINT64_MAX / 2, 8));
    CHECK(rejected(image, n, n, WORD_BYTES * MISER_IMAGE_HEADER_OBJECTS_FILE_OFFSET,
                   (uint64_t)0 - MISER_SEGMENT_ALIGNMENT, 8));
    CHECK(rejected(image, n, n, WORD_BYTES * MISER_IMAGE_HEADER_COLD_BYTES, UINT64_MAX, 8));
    CHECK(rejected(image, n, n, WORD_BYTES * MISER_IMAGE_HEADER_COLD_BYTES,
                   h[MISER_IMAGE_HEADER_COLD_BYTES] + (UINT64_C(1) << 32), 8));
#if PTRDIFF_MAX == INT32_MAX
    CHECK(rejected(image, n, n, WORD_BYTES * MISER_IMAGE_HEADER_CONTROL_STACK_SIZE, 2048, 8));
#endif
    CHECK(rejected(image, n, n, WORD_BYTES * (MISER_IMAGE_HEADER_ROOTS + MISER_ROOT_NIL),
                   h[MISER_IMAGE_HEADER_PREFERRED_BASE] + h[MISER_IMAGE_HEADER_OBJECTS_BYTES] + 3,
                   8));
    CHECK(rejected(image, n, n, (size_t)h[MISER_IMAGE_HEADER_OBJECTS_FILE_OFFSET], 0xFF, 1));
    CHECK(rejected(image, n, n, (size_t)h[MISER_IMAGE_HEADER_CARDS_FILE_OFFSET] + 4, start1 + 1,
                   4));
    CHECK(rejected(image, n, n, WORD_BYTES * MISER_IMAGE_HEADER_ABI, MISER_ABI_FINGERPRINT + 1, 8));
    CHECK(rejected(image, n, n, WORD_BYTES * (MISER_IMAGE_HEADER_ROOTS + MISER_ROOT_INITIAL_FUNCTION),
                   h[MISER_IMAGE_HEADER_ROOTS + MISER_ROOT_INITIAL_FUNCTION] + WORD_BYTES, 8));
    CHECK(rejected(image, n, n, (size_t)function + WORD_BYTES * MISER_TEMPLATE_BYTECODE_LENGTH,
                   FIX(-3), 8));
    CHECK(rejected(image, n, n, (size_t)function,
                   header + (UINT64_C(1) << (32 + MISER_HEADER_INFO_SHIFT)), 8));
    CHECK(rejected(image, n, n, WORD_BYTES * MISER_IMAGE_HEADER_PREFERRED_BASE, 0, 8));
    return 0;
}

/* Rebasing an image in memory to another preferred base and back
 * restores every byte, while unaligned buffers, truncated images, and
 * invalid bases are rejected without crashing. */
static int check_rebase(const char *image, size_t n, uint64_t place)
{
    unsigned char *buf = malloc(n + 8);
    uint64_t base = 0;
    char why[128];

    CHECK(buf);
    memcpy(buf, image, n);
    CHECK(!image_rebase(buf + 1, n, MISER_IMAGE_BASE, why, sizeof why));
    CHECK(!image_rebase(buf, 16, MISER_IMAGE_BASE, why, sizeof why));
    CHECK(!image_rebase(buf, n, 0, why, sizeof why));
    CHECK(!image_rebase(buf, n, MISER_IMAGE_BASE + WORD_BYTES, why, sizeof why));
    CHECK(!image_rebase(buf, n, (uint64_t)0 - MISER_SEGMENT_ALIGNMENT + 1, why, sizeof why));
    CHECK(!image_rebase(buf, n, (uint64_t)0 - MISER_SEGMENT_ALIGNMENT, why, sizeof why));
    CHECK(image_rebase(buf, n, MISER_MACOS_IMAGE_BASE, why, sizeof why));
    memcpy(&base, buf + WORD_BYTES * MISER_IMAGE_HEADER_PREFERRED_BASE, WORD_BYTES);
    CHECK(base == MISER_MACOS_IMAGE_BASE && memcmp(buf, image, n) != 0);
    CHECK(image_rebase(buf, n, MISER_MACOS_IMAGE_BASE, why, sizeof why));
    CHECK(image_rebase(buf, n, place, why, sizeof why));
    CHECK(memcmp(buf, image, n) == 0);
    free(buf);
    return 0;
}

/* Heap objects that only image objects refer to survive through dirty
 * cards, which stay dirty while they refer to the heap. Weak image
 * objects work with heap objects: the image's key-weak table, whose key
 * T lives, holds a heap object that is a key in a heap table. */
static int check_cards(void)
{
    value *r = obj(vm.roots[MISER_ROOT_LISP_ROOTS]);
    value *slot = &obj(r[1])[70], *held = &obj(r[2])[MISER_WEAK_VECTOR_FIXED_WORDS + 1];
    value *wp = &obj(r[3])[MISER_WEAK_POINTER_VALUE];
    value *e = obj(weak_vector(MISER_WEAKNESS_KEY, 2)) + MISER_WEAK_VECTOR_FIXED_WORDS;

#ifdef MISER_JIT
    /* The only write to the card happens in the last (native) iteration. */
    {
        struct assembler a;
        int loop, skip;
        value f;

        asm_begin(&a);
        loop = asm_label(&a);
        skip = asm_label(&a);
        I(ENTRY_EXACT, 3); I(LDA_FIXNUM, 69); I(STA_3);
        LABEL(loop);
        I(LDA_FIXNUM, 1); I(JUMP_IF_NOT_EQ, 0, skip);
        I(LDA, 2); I(SET_SVREF, 1, 3);
        LABEL(skip);
        I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
        I(LDA_NIL); I(RETURN);
        f = asm_end(&a, 4);
        CHECK(!card_dirty(slot));
        CHECK_RESULT(call(f, 3, FIX(1024), r[1], fresh(1)), vm.nil);
        CHECK(th->jit_entries && card_dirty(slot));
    }
#else
    store(obj(r[1]), 70, fresh(1));
#endif
    store(obj(r[2]), MISER_WEAK_VECTOR_FIXED_WORDS + 1, fresh(2));
    store(obj(r[3]), MISER_WEAK_POINTER_VALUE, fresh(3));
    e[0] = *held;
    e[1] = fresh(4);
    CHECK(card_dirty(slot));
    collect();
    CHECK(intact(*slot, 1) && intact(*held, 2) && *wp == MISER_UNBOUND_MARKER);
    CHECK(e[0] == *held && intact(e[1], 4) && card_dirty(slot));
    store(obj(r[1]), 70, vm.nil);
    store(obj(r[2]), MISER_WEAK_VECTOR_FIXED_WORDS + 1, vm.nil);
    collect();
    CHECK(!card_dirty(slot));
    CHECK(e[0] == MISER_TOMBSTONE_MARKER && e[1] == MISER_TOMBSTONE_MARKER);
    return 0;
}

/* A minor collection finds the young object that an image object was made
 * to refer to through its dirty card. The object is old afterward, and a
 * later minor collection keeps it though the card has no new store. */
static int check_young_cards(void)
{
    value *r = obj(vm.roots[MISER_ROOT_LISP_ROOTS]);
    value *slot = &obj(r[1])[70];

    store(obj(r[1]), 70, fresh(1));
    CHECK(collect_young() && kept(*slot, 1) && card_dirty(slot));
    CHECK(collect_young() && kept(*slot, 1) && card_dirty(slot));
    store(obj(r[1]), 70, vm.nil);
    collect();
    CHECK(!card_dirty(slot));
    return 0;
}

/* A full collection traces the image. An image object that only weak
 * objects refer to dies, and so does an ephemeron whose key it is; the
 * heap objects that only it refers to die, and its words that referred
 * to them are cleared, so that its card is clean. A heap object that a
 * live image object refers to lives, and keeps its card dirty. */
static int check_full_collection(void)
{
    value *r = obj(vm.roots[MISER_ROOT_LISP_ROOTS]);
    value dead = r[1], *e = obj(r[2]) + MISER_WEAK_VECTOR_FIXED_WORDS;
    value wp = weak_pointer(dead);

    store(obj(dead), 70, fresh(1));
    store(obj(r[2]), MISER_WEAK_VECTOR_FIXED_WORDS + 2, dead);
    store(obj(r[2]), MISER_WEAK_VECTOR_FIXED_WORDS + 3, fresh(2));
    store(r, 1, fresh(3));
    collect();
    CHECK(obj(wp)[MISER_WEAK_POINTER_VALUE] == dead && intact(obj(dead)[70], 1));
    CHECK(e[2] == dead && intact(e[3], 2));
    CHECK(primitive(MISER_PRIM_GC, vm.t, 0, 0, 0) == vm.nil);
    CHECK(obj(wp)[MISER_WEAK_POINTER_VALUE] == MISER_UNBOUND_MARKER);
    CHECK(e[0] == vm.t && e[2] == MISER_TOMBSTONE_MARKER && e[3] == MISER_TOMBSTONE_MARKER);
    CHECK(obj(r[2])[MISER_WEAK_VECTOR_DEAD_COUNT] == FIX(2));
    CHECK(obj(dead)[70] == vm.nil && !card_dirty(&obj(dead)[70]));
    CHECK(intact(r[1], 3) && card_dirty(&r[1]));
    collect();
    CHECK(intact(r[1], 3));
    return 0;
}

/* Whether COLD-BYTES of offset and count gives the bytes of text, or NIL
 * if text is 0. */
static int cold_bytes(int offset, int count, const char *text)
{
    value args[2], v = 0;

    args[0] = FIX(offset);
    args[1] = FIX(count);
    if (prim_call(th, MISER_PRIM_COLD_BYTES, args, &v) != PRIM_OK) {
        return 0;
    }
    return !text ? v == vm.nil
                 : is_type(v, MISER_WIDETAG_U8_VECTOR) && header_info(obj(v)[0]) == strlen(text) &&
                       memcmp(obj(v) + 1, text, strlen(text)) == 0;
}

/* Remove the files that the image checks write, which a failed run
 * leaves. */
static void remove_image_files(void)
{
    remove(IMAGE_FILE);
    remove(RESAVED_FILE);
    remove(PROGRAM_FILE);
    remove(MOVED_FILE);
    remove(BAD_FILE);
}

/* Save the program from two heaps that hold it at different addresses,
 * which gives the same file. Load it relocated and at its preferred
 * base: it runs, and its weak entries for unsaved objects are cleared.
 * Writing it again gives the same file, but for the relocation counter,
 * which is 2 more. Written without its cold section and put in a
 * program file, it runs from there, loaded through a descriptor opened
 * before another image replaced the program file. Collections check its
 * cards, and a full collection traces it. Malformed images fail to
 * load. */
static int image_checks(void)
{
    void *place = os_reserve(4 * MISER_SEGMENT_ALIGNMENT, MISER_SEGMENT_ALIGNMENT);
    size_t counter = WORD_BYTES * (MISER_IMAGE_HEADER_ROOTS + MISER_ROOT_RELOCATION_COUNTER);
    size_t n = 0, m = 0;
    char *saved, *again;
    value save, word, *r, *e;
    uint64_t start = 0;
    long fd;
    int relocate;

    CHECK(place);
    save = build(0);
    vm.image.preferred_base = (uint64_t)(uintptr_t)place;
    CHECK(call(save, 1, text("no-such-directory/" IMAGE_FILE)) == VM_RETURNED &&
          is_fixnum(th->acc) && fixnum_value(th->acc) < 0 &&
          os_error_kind((long)fixnum_value(th->acc)) == OS_ERROR_MISSING);
    CHECK_RESULT(call(save, 1, text(IMAGE_FILE)), FIX(0));
    saved = slurp(IMAGE_FILE, &n);
    save = build(100);
    vm.image.preferred_base = (uint64_t)(uintptr_t)place;
    CHECK_RESULT(call(save, 1, text(IMAGE_FILE)), FIX(0));
    again = slurp(IMAGE_FILE, &m);
    CHECK(saved && again && m == n && memcmp(saved, again, n) == 0);
    free(again);
    /* Loading takes the descriptor. A Windows delete-on-close file
     * must stay open through the last use of the mapped cold section. */
    end();
    vm_init();
    fd = os_open_temporary_file();
    CHECK(fd > 2 && os_write(fd, saved, n) == (long)n);
    CHECK(image_load(fd, "<file stream>", 0) == 0);
#ifdef _WIN32
    CHECK(os_file_size(fd) == (int64_t)n);
#else
    CHECK(os_file_size(fd) < 0);
#endif
    CHECK(vm.image.cold_bytes == 5 && memcmp(vm.image.cold, "debug", 5) == 0);
    image_unload();
    CHECK(os_file_size(fd) < 0);
    for (relocate = 1; relocate >= 0; relocate--) {
        struct assembler a;

        end();
        if (!relocate) {
            os_release(place, 4 * MISER_SEGMENT_ALIGNMENT);
        }
        vm_init();
        vm.heap.stress = 0;
        if (relocate) {
            CHECK(check_malformed(saved, n) == 0);
            CHECK(check_rebase(saved, n, (uint64_t)(uintptr_t)place) == 0);
        }
        CHECK(load(IMAGE_FILE, 0) == 0 && thread_init(&the_thread, 1 << 20) == 0);
        CHECK(vm.image.conses_offset == vm.image.starts_count * MISER_CARD_BYTES);
        th = &the_thread;
        kept_list = root();
        CHECK((vm.image.base == (char *)place) == !relocate);
        CHECK_RESULT(call(vm.roots[MISER_ROOT_INITIAL_FUNCTION], 0), FIX(150));
        CHECK(obj(vm.roots[MISER_ROOT_INITIAL_FUNCTION])[MISER_TEMPLATE_DEBUG_INFO] == FIX(0));
        /* SCALE, bound when the image was saved, has no thread-local index. */
        CHECK(tls_index(template_constants(template_of(vm.roots[MISER_ROOT_INITIAL_FUNCTION]))[2]) == 0);
        CHECK(vm.image.cold_bytes == 5 && memcmp(vm.image.cold, "debug", 5) == 0);
        CHECK(cold_bytes(1, 3, "ebu") && cold_bytes(3, 9, "ug") && cold_bytes(5, 1, 0));
        asm_begin(&a);
        I(ENTRY_EXACT, 0); I(CALL_PRIM, MISER_PRIM_RELOCATION_COUNTER, 0, 0); I(RETURN);
        CHECK_RESULT(call(asm_end(&a, 0), 0), FIX(2 + relocate));
        r = obj(vm.roots[MISER_ROOT_LISP_ROOTS]);
        e = obj(r[2]) + MISER_WEAK_VECTOR_FIXED_WORDS;
        CHECK(e[0] == vm.t && intact(e[1], 8) && obj(r[2])[MISER_WEAK_VECTOR_DEAD_COUNT] == FIX(1));
        CHECK(e[2] == MISER_TOMBSTONE_MARKER && e[3] == MISER_TOMBSTONE_MARKER);
        CHECK(obj(r[3])[MISER_WEAK_POINTER_VALUE] == MISER_UNBOUND_MARKER);
        CHECK(primitive(MISER_PRIM_WRITE_IMAGE, text(RESAVED_FILE),
                        vm.roots[MISER_ROOT_INITIAL_FUNCTION], FIX(0), 0) == FIX(0));
        again = slurp(RESAVED_FILE, &m);
        CHECK(again && m == n);
        memcpy(&word, again + counter, WORD_BYTES);
        memcpy(again + counter, saved + counter, WORD_BYTES);
        CHECK(word == FIX(4) && memcmp(saved, again, n) == 0);
        free(again);
        CHECK(check_cards() == 0);
        CHECK(check_young_cards() == 0);
        CHECK_RESULT(call(vm.roots[MISER_ROOT_INITIAL_FUNCTION], 0), FIX(150));
    }
    CHECK(check_full_collection() == 0);
    word = primitive(MISER_PRIM_WRITE_IMAGE, text("no-such-directory/" IMAGE_FILE),
                     vm.roots[MISER_ROOT_INITIAL_FUNCTION], FIX(0), 0);
    CHECK(word && fixnum_value(word) < 0 && os_error_kind((long)fixnum_value(word)) == OS_ERROR_MISSING);
    CHECK(primitive(MISER_PRIM_WRITE_IMAGE, text(RESAVED_FILE), vm.roots[MISER_ROOT_INITIAL_FUNCTION],
                    FIX(MISER_IMAGE_OMIT_COLD), FIX(12)) == FIX(0));
    end();
    free(saved);
    CHECK(embed(PROGRAM_FILE, RESAVED_FILE, 'p'));
    vm_init();
    vm.heap.stress = 0;
    fd = os_open(IMAGE_FILE, MISER_OPEN_INPUT);
    CHECK(fd >= 0 && !image_embedded(fd, &start) && os_close(fd) == 0);
    CHECK(!image_embedded(os_open("no-such-file", MISER_OPEN_INPUT), &start));
    CHECK(finds(MOVED_FILE, RESAVED_FILE, 'p'));
    CHECK(finds(MOVED_FILE, RESAVED_FILE, 'w'));
    CHECK(finds(MOVED_FILE, RESAVED_FILE, 'W'));
    CHECK(finds(MOVED_FILE, RESAVED_FILE, 'e'));
    CHECK(finds(MOVED_FILE, RESAVED_FILE, 'E'));
    CHECK(finds(MOVED_FILE, RESAVED_FILE, 'm'));
    fd = os_open(PROGRAM_FILE, MISER_OPEN_INPUT);
    CHECK(image_embedded(fd, &start) && start == MISER_SEGMENT_ALIGNMENT);
    CHECK(os_rename_file(PROGRAM_FILE, MOVED_FILE) == 0 &&
          os_rename_file(IMAGE_FILE, PROGRAM_FILE) == 0);
    if (!image_embedded(fd, &start)) {
        /* The file system, such as WSL's DrvFS, shows the replacement
         * through fd, so this check cannot be made there. */
        CHECK(os_close(fd) == 0);
        fd = os_open(MOVED_FILE, MISER_OPEN_INPUT);
        CHECK(image_embedded(fd, &start));
    }
    CHECK(image_load(fd, PROGRAM_FILE, start) == 0);
    CHECK(vm.image.control_stack_bytes == (size_t)12 << 20);
    CHECK(thread_init(&the_thread, 1 << 20) == 0);
    th = &the_thread;
    kept_list = root();
    CHECK_RESULT(call(vm.roots[MISER_ROOT_INITIAL_FUNCTION], 0), FIX(150));
    CHECK(obj(vm.roots[MISER_ROOT_INITIAL_FUNCTION])[MISER_TEMPLATE_DEBUG_INFO] == vm.nil);
    CHECK(vm.image.cold_bytes == 0 && cold_bytes(0, 1, 0));
    end();
    CHECK(remove(RESAVED_FILE) == 0 && remove(PROGRAM_FILE) == 0 && remove(MOVED_FILE) == 0 &&
          remove(BAD_FILE) == 0);
    return 0;
}

static int bytes_contain(const char *haystack, size_t n, const char *needle)
{
    size_t len = strlen(needle), i;

    if (len == 0 || len > n) {
        return 0;
    }
    for (i = 0; i <= n - len; i++) {
        if (memcmp(haystack + i, needle, len) == 0) {
            return 1;
        }
    }
    return 0;
}

static value make_u8(const unsigned char *data, size_t len)
{
    value v = keep(alloc_object(th, MISER_WIDETAG_U8_VECTOR, len));

    memcpy(obj(v) + 1, data, len);
    return v;
}

static value make_noop_template(value debug_info)
{
    struct assembler a;
    value fn;

    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_FIXNUM, 0);
    I(RETURN);
    fn = asm_end(&a, 1);
    obj(fn)[MISER_TEMPLATE_DEBUG_INFO] = debug_info;
    return fn;
}

/* Build a version-1 debug-info u8-vector from pre-encoded datum slices. */
static value make_debug_record(const unsigned char *d0, size_t n0,
                               const unsigned char *d1, size_t n1,
                               const unsigned char *d2, size_t n2,
                               const unsigned char *d3, size_t n3,
                               const unsigned char *d4, size_t n4)
{
    unsigned char buf[512];
    size_t body = 1 + n0 + n1 + n2 + n3 + n4;
    size_t pos = 0;
    size_t rem = body;

    do {
        unsigned char b = (unsigned char)(rem & 0x7F);

        rem >>= 7;
        if (rem) {
            b |= 0x80;
        }
        buf[pos++] = b;
    } while (rem);
    buf[pos++] = 1;
    memcpy(buf + pos, d0, n0); pos += n0;
    memcpy(buf + pos, d1, n1); pos += n1;
    memcpy(buf + pos, d2, n2); pos += n2;
    memcpy(buf + pos, d3, n3); pos += n3;
    memcpy(buf + pos, d4, n4); pos += n4;
    return make_u8(buf, pos);
}

/* Selective cold-section rebuilding and scrubbing: heap u8-vectors and
 * loaded cold-section fixnums, 0-arg and unavailable lambda lists,
 * bignum/cons datums, and empty-record elision. */
static int cold_rebuild_checks(void)
{
    static const unsigned char nil_d[] = {0};
    static const unsigned char name0[] = {3, 2, 'F', '0'};
    static const unsigned char name1[] = {3, 2, 'F', '1'};
    static const unsigned char name2[] = {3, 2, 'F', '2'};
    static const unsigned char name3[] = {3, 2, 'F', '3'};
    static const unsigned char file0[] = {5, 14, 's','e','c','r','e','t','/','f','0','.','l','i','s','p'};
    static const unsigned char file1[] = {5, 14, 's','e','c','r','e','t','/','f','1','.','l','i','s','p'};
    static const unsigned char file2[] = {5, 14, 's','e','c','r','e','t','/','f','2','.','l','i','s','p'};
    static const unsigned char file3[] = {5, 14, 's','e','c','r','e','t','/','f','3','.','l','i','s','p'};
    static const unsigned char pos0[] = {4, 42};
    static const unsigned char pos1[] = {4, 7};
    static const unsigned char pos2[] = {4, 1};
    static const unsigned char pos3[] = {4, 2};
    /* Lambda list: ((X . <128-bit bignum>) . NIL), exercising cons + >64-bit signed varint. */
    static const unsigned char ll0[] = {
        1, 1, 3, 1, 'X',
        4, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80,
           0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x01,
        0
    };
    static const unsigned char unavail[] = {
        2, 7, 'K','E','Y','W','O','R','D', 11, 'U','N','A','V','A','I','L','A','B','L','E'
    };
    static const unsigned char doc0[] = {5, 13, 's','e','c','r','e','t',' ','d','o','c',' ','f','0'};
    static const unsigned char doc3[] = {5, 13, 's','e','c','r','e','t',' ','d','o','c',' ','f','3'};
    value vec, *r, main;
    char *raw;
    size_t n = 0;

    boot(1 << 20);
    vm.heap.threshold = (size_t)-1;
    vec = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 4));
    r = obj(vec);
    r[1] = make_noop_template(make_debug_record(name0, sizeof name0, file0, sizeof file0,
                                                pos0, sizeof pos0, ll0, sizeof ll0,
                                                doc0, sizeof doc0));
    r[2] = make_noop_template(make_debug_record(name1, sizeof name1, file1, sizeof file1,
                                                pos1, sizeof pos1, nil_d, sizeof nil_d,
                                                nil_d, sizeof nil_d));
    r[3] = make_noop_template(make_debug_record(name2, sizeof name2, file2, sizeof file2,
                                                pos2, sizeof pos2, unavail, sizeof unavail,
                                                nil_d, sizeof nil_d));
    r[4] = make_noop_template(make_debug_record(name3, sizeof name3, file3, sizeof file3,
                                                pos3, sizeof pos3, unavail, sizeof unavail,
                                                doc3, sizeof doc3));
    vm.roots[MISER_ROOT_LISP_ROOTS] = vec;
    main = make_noop_template(vm.nil);

    /* Level-1 style rebuild from heap u8-vectors: strip docstrings and sources. */
    CHECK(primitive(MISER_PRIM_WRITE_IMAGE, text(IMAGE_FILE), main,
                    FIX(MISER_IMAGE_OMIT_DOCSTRINGS | MISER_IMAGE_OMIT_SOURCES), FIX(0)) == FIX(0));
    raw = slurp(IMAGE_FILE, &n);
    CHECK(raw && !bytes_contain(raw, n, "secret/f0.lisp") && !bytes_contain(raw, n, "secret/f1.lisp") &&
          !bytes_contain(raw, n, "secret/f2.lisp") && !bytes_contain(raw, n, "secret/f3.lisp") &&
          !bytes_contain(raw, n, "secret doc f0") && !bytes_contain(raw, n, "secret doc f3"));
    free(raw);

    /* Save a level-0 baseline with all 4 records in the cold section. */
    CHECK(primitive(MISER_PRIM_WRITE_IMAGE, text(RESAVED_FILE), main, FIX(0), FIX(0)) == FIX(0));
    end();

    /* Load the Level-1 image: T0 and T1 keep lambda-list records; T2 and T3 become NIL. */
    vm_init();
    vm.heap.stress = 0;
    CHECK(load(IMAGE_FILE, 0) == 0 && thread_init(&the_thread, 1 << 20) == 0);
    th = &the_thread;
    kept_list = root();
    r = obj(vm.roots[MISER_ROOT_LISP_ROOTS]);
    CHECK(is_fixnum(obj(r[1])[MISER_TEMPLATE_DEBUG_INFO]));
    CHECK(is_fixnum(obj(r[2])[MISER_TEMPLATE_DEBUG_INFO]));
    CHECK(obj(r[3])[MISER_TEMPLATE_DEBUG_INFO] == vm.nil);
    CHECK(obj(r[4])[MISER_TEMPLATE_DEBUG_INFO] == vm.nil);
    CHECK(vm.image.cold_bytes > 0);

    /* Re-save from loaded cold-section fixnums omitting lambda lists -> 0-byte cold section. */
    CHECK(primitive(MISER_PRIM_WRITE_IMAGE, text(MOVED_FILE),
                    vm.roots[MISER_ROOT_INITIAL_FUNCTION],
                    FIX(MISER_IMAGE_OMIT_LAMBDA_LISTS), FIX(0)) == FIX(0));
    end();
    vm_init();
    vm.heap.stress = 0;
    CHECK(load(MOVED_FILE, 0) == 0 && thread_init(&the_thread, 1 << 20) == 0);
    th = &the_thread;
    kept_list = root();
    r = obj(vm.roots[MISER_ROOT_LISP_ROOTS]);
    CHECK(vm.image.cold_bytes == 0);
    CHECK(obj(r[1])[MISER_TEMPLATE_DEBUG_INFO] == vm.nil);
    CHECK(obj(r[2])[MISER_TEMPLATE_DEBUG_INFO] == vm.nil);
    end();

    /* Load the Level-0 image (fixnum offsets into vm.image.cold) and test selective flags. */
    vm_init();
    vm.heap.stress = 0;
    CHECK(load(RESAVED_FILE, 0) == 0 && thread_init(&the_thread, 1 << 20) == 0);
    th = &the_thread;
    kept_list = root();

    /* Omit sources only: keep docstrings and lambda lists, drop T2 (only had file + :UNAVAILABLE). */
    CHECK(primitive(MISER_PRIM_WRITE_IMAGE, text(IMAGE_FILE),
                    vm.roots[MISER_ROOT_INITIAL_FUNCTION],
                    FIX(MISER_IMAGE_OMIT_SOURCES), FIX(0)) == FIX(0));
    raw = slurp(IMAGE_FILE, &n);
    CHECK(raw && !bytes_contain(raw, n, "secret/f0.lisp") && !bytes_contain(raw, n, "secret/f3.lisp") &&
          bytes_contain(raw, n, "secret doc f0") && bytes_contain(raw, n, "secret doc f3"));
    free(raw);

    /* Omit docstrings and lambda lists: keep sources only, zero docstrings. */
    CHECK(primitive(MISER_PRIM_WRITE_IMAGE, text(MOVED_FILE),
                    vm.roots[MISER_ROOT_INITIAL_FUNCTION],
                    FIX(MISER_IMAGE_OMIT_DOCSTRINGS | MISER_IMAGE_OMIT_LAMBDA_LISTS),
                    FIX(0)) == FIX(0));
    raw = slurp(MOVED_FILE, &n);
    CHECK(raw && !bytes_contain(raw, n, "secret doc f0") && !bytes_contain(raw, n, "secret doc f3") &&
          bytes_contain(raw, n, "secret/f0.lisp") && bytes_contain(raw, n, "secret/f2.lisp"));
    free(raw);

    /* All three omit bits together act like MISER_IMAGE_OMIT_COLD. */
    CHECK(primitive(MISER_PRIM_WRITE_IMAGE, text(PROGRAM_FILE),
                    vm.roots[MISER_ROOT_INITIAL_FUNCTION],
                    FIX(MISER_IMAGE_OMIT_DOCSTRINGS | MISER_IMAGE_OMIT_SOURCES |
                        MISER_IMAGE_OMIT_LAMBDA_LISTS),
                    FIX(0)) == FIX(0));
    end();

    vm_init();
    vm.heap.stress = 0;
    CHECK(load(IMAGE_FILE, 0) == 0 && thread_init(&the_thread, 1 << 20) == 0);
    th = &the_thread;
    kept_list = root();
    r = obj(vm.roots[MISER_ROOT_LISP_ROOTS]);
    CHECK(is_fixnum(obj(r[1])[MISER_TEMPLATE_DEBUG_INFO]));
    CHECK(is_fixnum(obj(r[2])[MISER_TEMPLATE_DEBUG_INFO]));
    CHECK(obj(r[3])[MISER_TEMPLATE_DEBUG_INFO] == vm.nil);
    CHECK(is_fixnum(obj(r[4])[MISER_TEMPLATE_DEBUG_INFO]));
    end();

    vm_init();
    vm.heap.stress = 0;
    CHECK(load(PROGRAM_FILE, 0) == 0 && thread_init(&the_thread, 1 << 20) == 0);
    th = &the_thread;
    kept_list = root();
    r = obj(vm.roots[MISER_ROOT_LISP_ROOTS]);
    CHECK(vm.image.cold_bytes == 0);
    CHECK(obj(r[1])[MISER_TEMPLATE_DEBUG_INFO] == vm.nil);
    CHECK(obj(r[2])[MISER_TEMPLATE_DEBUG_INFO] == vm.nil);
    CHECK(obj(r[3])[MISER_TEMPLATE_DEBUG_INFO] == vm.nil);
    CHECK(obj(r[4])[MISER_TEMPLATE_DEBUG_INFO] == vm.nil);
    end();
    return 0;
}

/* The image checks, without the files that an earlier run left, and
 * leaving none, even when they fail. */
int test_image(void)
{
    int failed;

    remove_image_files();
    failed = image_checks();
    end();
    if (!failed) {
        remove_image_files();
        failed = cold_rebuild_checks();
        end();
    }
    remove_image_files();
    return failed;
}

/* Profiles and --relayout. */

#define PROFILE_FILE "miser-test.profile"
#define RELAYOUT_FILE "miser-test-relayout.mir"

/* Write a profile of the loaded image in which the session read the
 * object at offset read and wrote the word at offset written, unless
 * they are negative. */
static int write_profile(const char *path, long read, long written)
{
    size_t words = vm.image.span / WORD_BYTES, n = (words + 63) / 64, i;
    const value *p = (const value *)vm.image.base;
    uint64_t *bits = calloc(2 * n, sizeof *bits);
    uint64_t h[3];
    FILE *f = fopen(path, "wb");
    int ok;

    h[0] = UINT64_C(0x465250524553494D);
    h[1] = vm.image.span;
    h[2] = UINT64_C(0xCBF29CE484222325);
    for (i = 0; i < words; i++) {
        h[2] = (h[2] ^ p[i]) * UINT64_C(0x100000001B3);
    }
    if (bits && read >= 0) {
        bits[read / WORD_BYTES / 64] |= (uint64_t)1 << (read / WORD_BYTES % 64);
    }
    if (bits && written >= 0) {
        bits[n + written / WORD_BYTES / 64] |= (uint64_t)1 << (written / WORD_BYTES % 64);
    }
    ok = f && bits && fwrite(h, sizeof h, 1, f) == 1 && fwrite(bits, sizeof *bits, 2 * n, f) == 2 * n;
    ok = (!f || fclose(f) == 0) && ok;
    free(bits);
    return ok;
}

/* Lay the program out by a profile in which it read its initial function
 * and wrote the value of *scale*: the symbol comes first, then the
 * function, and the program runs from the new image. Laying that out
 * with a profile in which it used nothing gives the breadth-first image
 * again, but for the relocation counter, which is 4 more. A profile of
 * another image is refused. */
static int relayout_checks(void)
{
    size_t counter = WORD_BYTES * (MISER_IMAGE_HEADER_ROOTS + MISER_ROOT_RELOCATION_COUNTER);
    size_t n = 0, m = 0;
    char *saved, *again;
    value save, function, scale, word, first;
    uint64_t h[MISER_IMAGE_HEADER_WORDS];

    save = build(0);
    CHECK_RESULT(call(save, 1, text(IMAGE_FILE)), FIX(0));
    saved = slurp(IMAGE_FILE, &n);
    end();
    vm_init();
    CHECK(saved && load(IMAGE_FILE, 0) == 0);
    function = vm.roots[MISER_ROOT_INITIAL_FUNCTION];
    scale = template_constants(template_of(function))[2];
    CHECK(write_profile(PROFILE_FILE, (long)((char *)obj(function) - vm.image.base),
                        (long)((char *)&obj(scale)[MISER_SYMBOL_VALUE] - vm.image.base)));
    CHECK(image_read_profile(PROFILE_FILE) == 0 && image_save(RELAYOUT_FILE, function, 0, 0) == 0);
    end();
    again = slurp(RELAYOUT_FILE, &m);
    CHECK(again && m == n);
    memcpy(h, again, sizeof h);
    memcpy(&word, again + h[MISER_IMAGE_HEADER_OBJECTS_FILE_OFFSET] + WORD_BYTES * MISER_SYMBOL_VALUE,
           WORD_BYTES);
    CHECK(word == FIX(10));
    CHECK((h[MISER_IMAGE_HEADER_ROOTS + MISER_ROOT_INITIAL_FUNCTION] & ~(value)MISER_LOWTAG_MASK) -
              h[MISER_IMAGE_HEADER_PREFERRED_BASE] == MISER_SYMBOL_FIXED_WORDS * WORD_BYTES);
    free(again);
    vm_init();
    vm.heap.stress = 0;
    CHECK(load(RELAYOUT_FILE, 0) == 0 && thread_init(&the_thread, 1 << 20) == 0);
    th = &the_thread;
    kept_list = root();
    CHECK(image_read_profile(PROFILE_FILE) != 0);
    CHECK(write_profile(PROFILE_FILE, -1, -1) && image_read_profile(PROFILE_FILE) == 0);
    CHECK(image_save(RESAVED_FILE, vm.roots[MISER_ROOT_INITIAL_FUNCTION], 0, 0) == 0);
    CHECK_RESULT(call(vm.roots[MISER_ROOT_INITIAL_FUNCTION], 0), FIX(150));
    end();
    again = slurp(RESAVED_FILE, &m);
    CHECK(again && m == n);
    memcpy(&word, again + counter, WORD_BYTES);
    memcpy(&first, saved + counter, WORD_BYTES);
    memcpy(again + counter, saved + counter, WORD_BYTES);
    CHECK(word == first + FIX(4) && memcmp(saved, again, n) == 0);
    free(again);
    free(saved);
    return 0;
}

int test_relayout(void)
{
    int failed;

    remove_image_files();
    failed = relayout_checks();
    end();
    remove_image_files();
    remove(PROFILE_FILE);
    remove(RELAYOUT_FILE);
    return failed;
}

#ifdef MISER_JIT
static int jit_image_barrier_checks(void)
{
    struct assembler a;
    value vec, main_fn, save_fn, *r, mut, ref_x, set_x;
    int loop, skip, verify_mode;

    /* Build and save an image holding a cons, a value cell, and an
     * 80-element simple vector whose high slots live on a second card. */
    boot(1 << 20);
    vm.heap.threshold = (size_t)-1;
    vec = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 4));
    r = obj(vec);
    r[1] = make_cons(th, vm.nil, vm.nil);
    r[2] = alloc_object(th, MISER_WIDETAG_VALUE_CELL, 0);
    r[3] = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 80);
    r[4] = symbol();
    obj(r[4])[MISER_SYMBOL_VALUE] = FIX(0);
    vm.roots[MISER_ROOT_LISP_ROOTS] = vec;
    asm_begin(&a);
    I(ENTRY_EXACT, 0); I(LDA_FIXNUM, 0); I(RETURN);
    main_fn = asm_end(&a, 1);
    asm_begin(&a);
    I(ENTRY_EXACT, 1); I(LDA_CONST, K(main_fn)); I(STA_1);
    I(LDA_FIXNUM, 0); I(STA_2); I(STA_3);
    I(CALL_PRIM, MISER_PRIM_WRITE_IMAGE, 0, 4); I(RETURN);
    save_fn = asm_end(&a, 4);
    CHECK_RESULT(call(save_fn, 1, text(IMAGE_FILE)), FIX(0));
    end();

    for (verify_mode = 0; verify_mode <= 1; verify_mode++) {
        vm_init();
        vm.heap.stress = 0;
        vm.heap.verify = verify_mode;
        CHECK(load(IMAGE_FILE, 0) == 0 && thread_init(&the_thread, 1 << 20) == 0);
        th = &the_thread;
        kept_list = root();
        exit_on_traps();
        r = obj(vm.roots[MISER_ROOT_LISP_ROOTS]);

        /* Mutate every image object kind only on the final (native) iteration. */
        asm_begin(&a);
        loop = asm_label(&a);
        skip = asm_label(&a);
        I(ENTRY_EXACT, 11);
        I(LDA_FIXNUM, 72); I(STA, 11);
        I(LDA_FIXNUM, 73); I(STA, 12);
        LABEL(loop);
        I(LDA_FIXNUM, 1); I(JUMP_IF_NOT_EQ, 0, skip);
        I(LDA, 4); I(SET_CAR, 1);
        I(LDA, 5); I(SET_CDR, 1);
        I(LDA, 6); I(CELL_SET, 2);
        I(LDA, 7); I(OBJECT_SET, 3, 71);
        I(LDA, 8); I(OBJECT_SET_X, 3, 11);
        I(LDA, 9); I(SET_SVREF, 3, 12);
        I(LDA, 10); I(STA_SPECIAL, K(r[4]));
        LABEL(skip);
        I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
        I(LDA_NIL); I(RETURN);
        mut = asm_end(&a, 13);

        CHECK(!card_dirty(&obj(r[1])[0]) && !card_dirty(&obj(r[2])[MISER_VALUE_CELL_VALUE]));
        CHECK(!card_dirty(&obj(r[3])[71]) && !card_dirty(&obj(r[4])[MISER_SYMBOL_VALUE]));
        CHECK_RESULT(call(mut, 11, FIX(1024), r[1], r[2], r[3],
                          fresh(101), fresh(102), fresh(103),
                          fresh(104), fresh(105), fresh(106), fresh(107)),
                     vm.nil);
        CHECK(th->jit_entries > 0);
        CHECK(card_dirty(&obj(r[1])[0]) && card_dirty(&obj(r[1])[1]));
        CHECK(card_dirty(&obj(r[2])[MISER_VALUE_CELL_VALUE]));
        CHECK(card_dirty(&obj(r[3])[71]) && card_dirty(&obj(r[3])[72]) && card_dirty(&obj(r[3])[74]));
        CHECK(card_dirty(&obj(r[4])[MISER_SYMBOL_VALUE]));

        /* verify_cards() runs inside collect() when vm.heap.verify is set. */
        vm.heap.verify = 1;
        collect();
        vm.heap.verify = verify_mode;
        r = obj(vm.roots[MISER_ROOT_LISP_ROOTS]);
        CHECK(intact(car(r[1]), 101) && intact(cdr(r[1]), 102));
        CHECK(intact(obj(r[2])[MISER_VALUE_CELL_VALUE], 103));
        CHECK(intact(obj(r[3])[71], 104) && intact(obj(r[3])[72], 105) && intact(obj(r[3])[74], 106));
        CHECK(intact(obj(r[4])[MISER_SYMBOL_VALUE], 107));

        /* Native OBJECT-REF-X reads back the slots; check bounds traps too. */
        asm_begin(&a);
        loop = asm_label(&a);
        I(ENTRY_EXACT, 3);
        LABEL(loop);
        I(LDA, 2); I(OBJECT_REF_X, 1); I(STA_3);
        I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
        I(LD_RETURN, 3);
        ref_x = asm_end(&a, 4);
        CHECK(call(ref_x, 3, FIX(512), r[3], FIX(72)) == VM_RETURNED && intact(th->acc, 105));
        CHECK(call(ref_x, 3, FIX(4), FIX(5), FIX(1)) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
        reset_preserving_kept();
        CHECK(call(ref_x, 3, FIX(4), r[3], vm.nil) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
        reset_preserving_kept();

        asm_begin(&a);
        loop = asm_label(&a);
        I(ENTRY_EXACT, 4);
        LABEL(loop);
        I(LDA, 3); I(OBJECT_SET_X, 1, 2); I(STA_4);
        I(LD_ADDI, 0, -1); I(STA_0); I(LDA_FIXNUM, 0); I(JUMP_IF_NOT_EQ, 0, loop);
        I(LD_RETURN, 4);
        set_x = asm_end(&a, 5);
        CHECK_RESULT(call(set_x, 4, FIX(512), r[3], FIX(75), FIX(99)), FIX(99));
        CHECK(obj(r[3])[75] == FIX(99));
        if (verify_mode) {
            CHECK(call(ref_x, 3, FIX(4), r[3], FIX(0)) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
            reset_preserving_kept();
            CHECK(call(ref_x, 3, FIX(4), r[3], FIX(81)) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
            reset_preserving_kept();
            CHECK(call(set_x, 4, FIX(4), r[3], FIX(81), FIX(7)) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
            reset_preserving_kept();
            CHECK(call(set_x, 4, FIX(4), r[3], FIX(0), FIX(7)) == 100 + MISER_TRAP_INDEX_OUT_OF_BOUNDS);
            reset_preserving_kept();
        }
        end();
    }
    return 0;
}

int test_jit_image_barriers(void)
{
    int failed;

    remove_image_files();
    failed = jit_image_barrier_checks();
    end();
    remove_image_files();
    return failed;
}
#endif

/* The names of worlds that the VM loads. */

#define BARE_WORLD "miser-test-world"
#define WORLD_FILE "miser-test-world.mir"
#define WORLD_DIRECTORY "miser-test-world.d"
#define DIRECTORY_WORLD WORLD_DIRECTORY "/w.mir"
#define HIDDEN_WORLD WORLD_DIRECTORY "/.w.mir"

static void remove_world_files(void)
{
    remove(BARE_WORLD);
    remove(WORLD_FILE);
    remove(DIRECTORY_WORLD);
    remove(HIDDEN_WORLD);
    os_delete_directory(WORLD_DIRECTORY);
}

/* Whether making an empty file at path succeeds. */
static int touch(const char *path)
{
    FILE *f = fopen(path, "wb");

    return f && fclose(f) == 0;
}

/* Whether the VM loads the world expected for the name. */
static int names(const char *name, const char *expected)
{
    char *world = image_world_name(name);
    int same = world && strcmp(world, expected) == 0;

    free(world);
    return same;
}

/* A name without an extension stands for the world with .mir added, if
 * no file has the name and the world exists. A dot in a directory, or at
 * the start of the last component, starts no extension. */
static int world_name_checks(void)
{
    CHECK(touch(WORLD_FILE) && os_make_directory(WORLD_DIRECTORY) == 0 &&
          touch(DIRECTORY_WORLD) && touch(HIDDEN_WORLD));
    CHECK(names(BARE_WORLD, WORLD_FILE));
    CHECK(names(WORLD_FILE, WORLD_FILE));
    CHECK(names("miser-test-none", "miser-test-none"));
    CHECK(names("miser-test-world.x", "miser-test-world.x"));
    CHECK(names(WORLD_DIRECTORY "/w", DIRECTORY_WORLD));
    CHECK(names(WORLD_DIRECTORY "/.w", HIDDEN_WORLD));
    CHECK(touch(BARE_WORLD));
    CHECK(names(BARE_WORLD, BARE_WORLD));
    return 0;
}

int test_world_names(void)
{
    int failed;

    remove_world_files();
    failed = world_name_checks();
    remove_world_files();
    return failed;
}

/* Whether the SHA-256 digest of bytes of data is the hexadecimal hex. */
static int digests(const char *data, size_t bytes, const char *hex)
{
    unsigned char digest[32];
    char text[65];
    int i;

    sha256((const unsigned char *)data, bytes, digest);
    for (i = 0; i < 32; i++) {
        snprintf(text + 2 * i, 3, "%02x", digest[i]);
    }
    return strcmp(text, hex) == 0;
}

/* The test vectors of FIPS 180-4's examples, which pad into one block,
 * two blocks, and none past whole blocks. */
int test_sha256(void)
{
    char *million = malloc(1000000);
    int ok;

    CHECK(digests("", 0, "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"));
    CHECK(digests("abc", 3, "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"));
    CHECK(digests("abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq", 56,
                  "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"));
    CHECK(million);
    memset(million, 'a', 1000000);
    ok = digests(million, 1000000,
                 "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0");
    free(million);
    CHECK(ok);
    return 0;
}

/* A thread that parks on word flag of results until it is not NIL, then
 * sets word flag + 1 to T. */
static value parker(value results, int flag)
{
    struct assembler a;
    int loop;

    asm_begin(&a);
    loop = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CONST, K(results)); I(STA, 0); I(LDA_FIXNUM, flag); I(STA, 1);
    I(LDA_NIL); I(STA, 2); I(STA, 3);
    LABEL(loop);
    I(CALL_PRIM, MISER_PRIM_PARK, 0, 4);
    I(OBJECT_REF, 0, flag); I(JUMP_IF_NIL, loop);
    I(LDA_T); I(OBJECT_SET, 0, flag + 1); I(RETURN);
    return keep(asm_end(&a, 4));
}

/* Lisp in several threads: four build lists while every allocation
 * collects, each with its own bindings, one of a symbol it is the first
 * to bind; a thread parks until another unparks it, and one until it is
 * interrupted, whose handler sets the word it waits for; and a park with
 * a timeout ends. */
int test_threads(void)
{
    struct assembler a;
    value x, results, id[6], v;
    int i, j, loop;

    boot(1 << 20);
    exit_on_traps();
    x = symbol();
    obj(x)[MISER_SYMBOL_VALUE] = FIX(-1);
    results = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 14));
    asm_begin(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_CONST, K(results)); I(STA, 0); I(LDA_T); I(OBJECT_SET, 0, 11); I(RETURN);
    set_trap_handler(MISER_TRAP_INTERRUPT, asm_end(&a, 1));
    vm.heap.stress = 1;
    for (i = 0; i < 4; i++) {
        asm_begin(&a);
        loop = asm_label(&a);
        I(ENTRY_EXACT, 0);
        I(LDA_FIXNUM, i); I(BIND, K(x)); I(BIND, K(symbol()));
        I(LDA_FIXNUM, 0); I(STA, 0); I(LDA_NIL); I(STA, 1); I(LDA_CONST, K(FIX(1000))); I(STA, 2);
        LABEL(loop);
        I(LDA, 1); I(CONS, 0); I(STA, 1);
        I(LDA, 0); I(ADD_FIXNUM, 1); I(STA, 0); I(JUMP_IF_NOT_EQ, 2, loop);
        I(LDA_CONST, K(results)); I(STA, 3);
        I(LDA, 1); I(OBJECT_SET, 3, 1 + i);
        I(LDA_SPECIAL, K(x)); I(OBJECT_SET, 3, 5 + i);
        I(UNBIND, 2); I(RETURN);
        id[i] = primitive(MISER_PRIM_MAKE_THREAD, keep(asm_end(&a, 4)), 0, 0, 0);
    }
    id[4] = primitive(MISER_PRIM_MAKE_THREAD, parker(results, 9), 0, 0, 0);
    id[5] = primitive(MISER_PRIM_MAKE_THREAD, parker(results, 11), 0, 0, 0);
    for (i = 0; i < 6; i++) {
        CHECK(is_fixnum(id[i]) && id[i] != primitive(MISER_PRIM_CURRENT_THREAD, 0, 0, 0, 0));
    }
    store(obj(results), 9, vm.t);
    CHECK(primitive(MISER_PRIM_UNPARK, results, FIX(9), 0, 0) == vm.nil);
    CHECK(primitive(MISER_PRIM_INTERRUPT_THREAD, id[5], 0, 0, 0) == vm.t);
    for (i = 0; i < 6; i++) {
        CHECK(primitive(MISER_PRIM_JOIN_THREAD, id[i], 0, 0, 0) == vm.t);
    }
    CHECK(primitive(MISER_PRIM_JOIN_THREAD, id[0], 0, 0, 0) == vm.nil);
    vm.heap.stress = 0;
    for (i = 0; i < 4; i++) {
        for (v = obj(results)[1 + i], j = 999; j >= 0; j--, v = cdr(v)) {
            CHECK(car(v) == FIX(j));
        }
        CHECK(v == vm.nil && obj(results)[5 + i] == FIX(i));
    }
    CHECK(obj(results)[10] == vm.t && obj(results)[12] == vm.t);
    CHECK(obj(x)[MISER_SYMBOL_VALUE] == FIX(-1));
    CHECK(primitive(MISER_PRIM_PARK, results, FIX(13), vm.nil, FIX(1000)) == vm.nil);
    end();
    return 0;
}
/* Whether COMPARE-AND-SWAP of word i of x, with its value as the old
 * value, traps INDEX-OUT-OF-BOUNDS with limit 0, as for a word that it
 * must not change. */
static int unchangeable(value x, int i)
{
    value args[4], result;

    args[0] = x;
    args[1] = FIX(i);
    args[2] = obj(x)[i];
    args[3] = FIX(0);
    return prim_call(th, MISER_PRIM_COMPARE_AND_SWAP, args, &result) ==
               MISER_TRAP_INDEX_OUT_OF_BOUNDS &&
           th->trap_args[2] == FIX(0) && obj(x)[i] == args[2];
}

/* Four threads count to 8000 in two words, one with ATOMIC-ADD and one
 * with a loop of COMPARE-AND-SWAP, which reads the word with ATOMIC-ADD
 * of 0; CAS-SYMBOL-VALUE swaps the thread's binding, or else the global
 * value, and fails on another value. COMPARE-AND-SWAP changes no word
 * that the collector does not trace or that the VM relies on: the link
 * and value of a weak pointer, a string's byte length, a bignum's digit,
 * a template's frame size, or a closure's template. */
int test_atomics(void)
{
    struct assembler a;
    value counts, count, x, id[4], closure;
    int i, loop, retry;

    boot(1 << 20);
    exit_on_traps();
    counts = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 2));
    obj(counts)[1] = obj(counts)[2] = FIX(0);
    asm_begin(&a);
    loop = asm_label(&a);
    retry = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CONST, K(counts)); I(STA, 0); I(STA, 3); I(STA, 9);
    I(LDA_FIXNUM, 1); I(STA, 1); I(STA, 2); I(LDA_FIXNUM, 2); I(STA, 4); I(STA, 10);
    I(LDA_CONST, K(FIX(2000))); I(STA, 7); I(LDA_FIXNUM, 0); I(STA, 8); I(STA, 11);
    LABEL(loop);
    I(CALL_PRIM, MISER_PRIM_ATOMIC_ADD, 0, 3);
    LABEL(retry);
    I(CALL_PRIM, MISER_PRIM_ATOMIC_ADD, 9, 3); I(STA, 5); I(ADD_FIXNUM, 1); I(STA, 6);
    I(CALL_PRIM, MISER_PRIM_COMPARE_AND_SWAP, 3, 4); I(JUMP_IF_NOT_EQ, 5, retry);
    I(LDA, 8); I(ADD_FIXNUM, 1); I(STA, 8); I(JUMP_IF_NOT_EQ, 7, loop);
    I(RETURN);
    count = keep(asm_end(&a, 12));
    for (i = 0; i < 4; i++) {
        id[i] = primitive(MISER_PRIM_MAKE_THREAD, count, 0, 0, 0);
    }
    for (i = 0; i < 4; i++) {
        CHECK(primitive(MISER_PRIM_JOIN_THREAD, id[i], 0, 0, 0) == vm.t);
    }
    CHECK(obj(counts)[1] == FIX(8000) && obj(counts)[2] == FIX(8000));

    x = symbol();
    obj(x)[MISER_SYMBOL_VALUE] = FIX(-1);
    CHECK(primitive(MISER_PRIM_CAS_SYMBOL_VALUE, x, FIX(-1), FIX(3), 0) == FIX(-1));
    CHECK(primitive(MISER_PRIM_CAS_SYMBOL_VALUE, x, FIX(-1), FIX(4), 0) == FIX(3));
    /* (let ((x 7)) (+ (cas-symbol-value 'x 7 9) x)) */
    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CONST, K(x)); I(STA, 0); I(LDA_FIXNUM, 7); I(STA, 1); I(BIND, K(x));
    I(LDA_FIXNUM, 9); I(STA, 2); I(CALL_PRIM, MISER_PRIM_CAS_SYMBOL_VALUE, 0, 3);
    I(STA, 3); I(LDA_SPECIAL, K(x)); I(ADD, 3); I(UNBIND, 1); I(RETURN);
    CHECK_RESULT(call(asm_end(&a, 4), 0), FIX(16));
    CHECK(obj(x)[MISER_SYMBOL_VALUE] == FIX(3));
    CHECK(primitive(MISER_PRIM_MEMORY_BARRIER, 0, 0, 0, 0) == vm.nil);

    x = weak_pointer(keep(fresh(1)));
    CHECK(unchangeable(x, MISER_WEAK_POINTER_LINK) && unchangeable(x, MISER_WEAK_POINTER_VALUE));
    CHECK(unchangeable(keep(make_string(th, "\xc3\xa9t\xc3\xa9", 5)), 1));
    CHECK(unchangeable(keep(primitive(MISER_PRIM_INTEGER_ASH, FIX(1), FIX(100), 0, 0)), 1));
    CHECK(unchangeable(count, MISER_TEMPLATE_FRAME_SIZE));
    closure = keep(alloc_object(th, MISER_WIDETAG_CLOSURE, 1));
    obj(closure)[MISER_CLOSURE_TEMPLATE] = count;
    obj(closure)[2] = FIX(1);
    CHECK(unchangeable(closure, MISER_CLOSURE_TEMPLATE));
    CHECK(primitive(MISER_PRIM_COMPARE_AND_SWAP, closure, FIX(2), FIX(1), FIX(2)) == FIX(1));
    CHECK(obj(closure)[2] == FIX(2));

    /* Plain stores publish initialized objects: one thread stores fresh
     * conses (i . i) with i increasing, while another reads them without a
     * lock and checks that car and cdr are fixnums, equal, and monotonic. */
    {
        value shared = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 3));
        value reader, writer;
        int done, bad;

        obj(shared)[1] = keep(make_cons(th, FIX(0), FIX(0)));
        asm_begin(&a);
        loop = asm_label(&a);
        done = asm_label(&a);
        bad = asm_label(&a);
        I(ENTRY_EXACT, 0);
        I(LDA_CONST, K(shared)); I(STA, 0);
        I(LDA_FIXNUM, 0); I(STA, 1);
        LABEL(loop);
        I(OBJECT_REF, 0, 1); I(STA, 2);
        I(CAR); I(CHECK_CLASS, MISER_CLASS_FIXNUM); I(STA, 3);
        I(GREATER, 1); I(JUMP_IF_NOT_NIL, bad);
        I(LD_CDR, 2); I(CHECK_CLASS, MISER_CLASS_FIXNUM);
        I(JUMP_IF_NOT_EQ, 3, bad);
        I(LDA, 3); I(STA, 1);
        I(OBJECT_REF, 0, 2); I(JUMP_IF_NIL, loop);
        I(JUMP, done);
        LABEL(bad);
        I(LDA_T); I(OBJECT_SET, 0, 3);
        LABEL(done);
        I(RETURN);
        reader = keep(asm_end(&a, 4));

        asm_begin(&a);
        loop = asm_label(&a);
        I(ENTRY_EXACT, 0);
        I(LDA_CONST, K(shared)); I(STA, 0);
        I(LDA_FIXNUM, 0); I(STA, 1);
        I(LDA_CONST, K(FIX(100000))); I(STA, 2);
        LABEL(loop);
        I(LDA, 1); I(ADD_FIXNUM, 1); I(STA, 1);
        I(CONS, 1); I(OBJECT_SET, 0, 1);
        I(LDA, 1); I(JUMP_IF_NOT_EQ, 2, loop);
        I(LDA_T); I(OBJECT_SET, 0, 2);
        I(RETURN);
        writer = keep(asm_end(&a, 3));

        id[0] = primitive(MISER_PRIM_MAKE_THREAD, reader, 0, 0, 0);
        CHECK(call(writer, 0) == VM_RETURNED);
        CHECK(primitive(MISER_PRIM_JOIN_THREAD, id[0], 0, 0, 0) == vm.t);
        CHECK(obj(shared)[3] == vm.nil);
    }

    /* Sibling-slot ordering: OBJECT_SET releases slot 1 before slot 2, and
     * OBJECT_REF acquires slot 2 before reading slot 1, so slot 1 >= slot 2. */
    {
        value pair = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 4));
        value reader, writer;
        int done, bad;

        obj(pair)[1] = obj(pair)[2] = FIX(0);
        asm_begin(&a);
        loop = asm_label(&a);
        done = asm_label(&a);
        bad = asm_label(&a);
        I(ENTRY_EXACT, 0);
        I(LDA_CONST, K(pair)); I(STA, 0);
        LABEL(loop);
        I(OBJECT_REF, 0, 2); I(STA, 1);
        I(OBJECT_REF, 0, 1);
        I(GREATER, 1); I(JUMP_IF_NOT_NIL, bad);
        I(OBJECT_REF, 0, 3); I(JUMP_IF_NIL, loop);
        I(JUMP, done);
        LABEL(bad);
        I(LDA_T); I(OBJECT_SET, 0, 4);
        LABEL(done);
        I(RETURN);
        reader = keep(asm_end(&a, 2));

        asm_begin(&a);
        loop = asm_label(&a);
        I(ENTRY_EXACT, 0);
        I(LDA_CONST, K(pair)); I(STA, 0);
        I(LDA_FIXNUM, 0); I(STA, 1);
        I(LDA_CONST, K(FIX(100000))); I(STA, 2);
        LABEL(loop);
        I(LDA, 1); I(ADD_FIXNUM, 1); I(STA, 1);
        I(OBJECT_SET, 0, 1);
        I(LDA, 1); I(OBJECT_SET, 0, 2);
        I(LDA, 1); I(JUMP_IF_NOT_EQ, 2, loop);
        I(LDA_T); I(OBJECT_SET, 0, 3);
        I(RETURN);
        writer = keep(asm_end(&a, 3));

        id[0] = primitive(MISER_PRIM_MAKE_THREAD, reader, 0, 0, 0);
        CHECK(call(writer, 0) == VM_RETURNED);
        CHECK(primitive(MISER_PRIM_JOIN_THREAD, id[0], 0, 0, 0) == vm.t);
        CHECK(obj(pair)[4] == vm.nil);
    }
    end();
    return 0;
}

/* Whether every thread but this one is safe, as in a blocking system
 * call, or has exited. */
static int others_wait(void)
{
    struct thread *t;
    int wait = 1;

    world_lock();
    for (t = vm.threads; t; t = t->next) {
        wait &= t == th || t->state == THREAD_SAFE || t->state == THREAD_EXITED;
    }
    world_unlock();
    return wait;
}

/* A thread blocked writing a string (either inline ASCII or already in a
 * buffer) to a socket that nothing reads yet delivers the original bytes,
 * though meanwhile stores change them, and move or replace the string's
 * storage, and a full collection runs. */
int test_blocked_write(void)
{
    const size_t n = (size_t)1 << 22;
    char *text = malloc(n);
    unsigned char *got = malloc(n + 2);
    int buffered;

    CHECK(text && got);
    test_start_sockets();
    for (buffered = 0; buffered <= 1; buffered++) {
        struct assembler a;
        size_t expected = n + (size_t)buffered, total = 0, i;
        value here, server, client, peer, s, id, fds, v;
        int ok, tries;
        long r;

        boot(1 << 20);
        exit_on_traps();
        memset(text, 'a', n);
        s = keep(make_string(th, text, n));
        if (buffered) {
            /* An e with an acute accent gives the string a buffer. */
            CHECK(primitive(MISER_PRIM_FILL_VECTOR, s, make_character(0xE9), FIX(0), FIX(1)) == s);
        }
        here = keep(alloc_object(th, MISER_WIDETAG_U8_VECTOR, 4));
        memcpy(obj(here) + 1, "\x7f\0\0\x01", 4);
        server = primitive(MISER_PRIM_OS_SOCKET, FIX(4), vm.nil, 0, 0);
        CHECK(primitive(MISER_PRIM_OS_BIND, server, here, FIX(0), 0) == FIX(0));
        CHECK(primitive(MISER_PRIM_OS_LISTEN, server, FIX(1), 0, 0) == FIX(0));
        client = primitive(MISER_PRIM_OS_SOCKET, FIX(4), vm.nil, 0, 0);
        id = primitive(MISER_PRIM_OS_SOCKET_ADDRESS, server, vm.nil, 0, 0);
        CHECK(is_type(id, MISER_WIDETAG_SIMPLE_VECTOR));
        CHECK(primitive(MISER_PRIM_OS_CONNECT_TIMEOUT, client, here, obj(id)[2], vm.nil) == FIX(0));
        fds = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 1));
        obj(fds)[1] = server;
        v = primitive(MISER_PRIM_OS_POLL, fds, FIX(5000000), 0, 0);
        CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && obj(v)[1] == vm.t);
        peer = primitive(MISER_PRIM_OS_ACCEPT_NONBLOCKING, server, 0, 0, 0);
        CHECK(is_fixnum(peer) && fixnum_value(peer) >= 0);
        asm_begin(&a);
        I(ENTRY_EXACT, 0);
        I(LDA_CONST, K(client)); I(STA, 0); I(LDA_CONST, K(s)); I(STA, 1);
        I(LDA_FIXNUM, 0); I(STA, 2); I(LDA_CONST, K(FIX((int64_t)expected))); I(STA, 3);
        I(CALL_PRIM, MISER_PRIM_WRITE_BYTES, 0, 4); I(STA, 4);
        I(LDA_FIXNUM, 1); I(STA, 1); I(CALL_PRIM, MISER_PRIM_OS_SHUTDOWN, 0, 2);
        I(LDA, 4); I(RETURN);
        id = primitive(MISER_PRIM_MAKE_THREAD, keep(asm_end(&a, 5)), 0, 0, 0);
        for (tries = 0; tries < 5000 && !others_wait(); tries++) {
            os_sleep(1000);
        }
        os_sleep(50000);
        /* Characters of as many bytes as before go into the same storage. */
        CHECK(primitive(MISER_PRIM_FILL_VECTOR, s, make_character('b'), FIX(1),
                        FIX((int64_t)n)) == s);
        /* Characters of four bytes move inline bytes or replace the buffer. */
        CHECK(primitive(MISER_PRIM_FILL_VECTOR, s, make_character(0x10000), FIX(0),
                        FIX((int64_t)n / 4)) == s);
        CHECK(primitive(MISER_PRIM_GC, vm.t, 0, 0, 0) == vm.nil);
        while ((r = os_read((long)fixnum_value(peer), got + total, expected + 1 - total)) > 0) {
            total += (size_t)r;
        }
        CHECK(primitive(MISER_PRIM_JOIN_THREAD, id, 0, 0, 0) == vm.t);
        ok = total == expected &&
             (!buffered || (got[0] == 0xC3 && got[1] == 0xA9));
        for (i = buffered ? 2 : 0; ok && i < total; i++) {
            ok = got[i] == 'a';
        }
        CHECK(ok);
        CHECK(primitive(MISER_PRIM_OS_CLOSE, peer, 0, 0, 0) == FIX(0));
        CHECK(primitive(MISER_PRIM_OS_CLOSE, client, 0, 0, 0) == FIX(0));
        CHECK(primitive(MISER_PRIM_OS_CLOSE, server, 0, 0, 0) == FIX(0));
        end();
    }
    /* Concurrent inline-string fills under string_mutex never tear a
     * WRITE_BYTES snapshot between two characters. */
    {
        const size_t chunk = 32768;
        struct assembler a;
        unsigned loop, done;
        value here, server, client, peer, s, stop, id, fds, v;
        int round;

        boot(1 << 20);
        exit_on_traps();
        memset(text, 'A', chunk);
        s = keep(make_string(th, text, chunk));
        stop = keep(alloc_object(th, MISER_WIDETAG_VALUE_CELL, 0));
        obj(stop)[MISER_VALUE_CELL_VALUE] = vm.nil;
        here = keep(alloc_object(th, MISER_WIDETAG_U8_VECTOR, 4));
        memcpy(obj(here) + 1, "\x7f\0\0\x01", 4);
        server = primitive(MISER_PRIM_OS_SOCKET, FIX(4), vm.nil, 0, 0);
        CHECK(primitive(MISER_PRIM_OS_BIND, server, here, FIX(0), 0) == FIX(0));
        CHECK(primitive(MISER_PRIM_OS_LISTEN, server, FIX(1), 0, 0) == FIX(0));
        client = primitive(MISER_PRIM_OS_SOCKET, FIX(4), vm.nil, 0, 0);
        id = primitive(MISER_PRIM_OS_SOCKET_ADDRESS, server, vm.nil, 0, 0);
        CHECK(primitive(MISER_PRIM_OS_CONNECT_TIMEOUT, client, here, obj(id)[2], vm.nil) == FIX(0));
        fds = keep(alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 1));
        obj(fds)[1] = server;
        v = primitive(MISER_PRIM_OS_POLL, fds, FIX(5000000), 0, 0);
        CHECK(is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) && obj(v)[1] == vm.t);
        peer = primitive(MISER_PRIM_OS_ACCEPT_NONBLOCKING, server, 0, 0, 0);
        asm_begin(&a);
        loop = asm_label(&a);
        done = asm_label(&a);
        I(ENTRY_EXACT, 0);
        LABEL(loop);
        I(LDA_CONST, K(stop)); I(CELL_REF); I(JUMP_IF_NOT_NIL, done);
        I(LDA_CONST, K(s)); I(STA, 0);
        I(LDA_CONST, K(make_character('B'))); I(STA, 1);
        I(LDA_FIXNUM, 0); I(STA, 2);
        I(LDA_CONST, K(FIX((int64_t)chunk))); I(STA, 3);
        I(CALL_PRIM, MISER_PRIM_FILL_VECTOR, 0, 4);
        I(LDA_CONST, K(s)); I(STA, 0);
        I(LDA_CONST, K(make_character('A'))); I(STA, 1);
        I(LDA_FIXNUM, 0); I(STA, 2);
        I(LDA_CONST, K(FIX((int64_t)chunk))); I(STA, 3);
        I(CALL_PRIM, MISER_PRIM_FILL_VECTOR, 0, 4);
        I(JUMP, loop);
        LABEL(done);
        I(LDA_NIL); I(RETURN);
        id = primitive(MISER_PRIM_MAKE_THREAD, keep(asm_end(&a, 4)), 0, 0, 0);
        for (round = 0; round < 32; round++) {
            size_t total = 0, i;

            CHECK(primitive(MISER_PRIM_WRITE_BYTES, client, s, FIX(0),
                            FIX((int64_t)chunk)) == FIX((int64_t)chunk));
            while (total < chunk) {
                long r = os_read((long)fixnum_value(peer), got + total, chunk - total);

                CHECK(r > 0);
                total += (size_t)r;
            }
            CHECK(got[0] == 'A' || got[0] == 'B');
            for (i = 1; i < chunk; i++) {
                CHECK(got[i] == got[0]);
            }
        }
        word_store(&obj(stop)[MISER_VALUE_CELL_VALUE], vm.t);
        CHECK(primitive(MISER_PRIM_JOIN_THREAD, id, 0, 0, 0) == vm.t);
        CHECK(primitive(MISER_PRIM_OS_CLOSE, peer, 0, 0, 0) == FIX(0));
        CHECK(primitive(MISER_PRIM_OS_CLOSE, client, 0, 0, 0) == FIX(0));
        CHECK(primitive(MISER_PRIM_OS_CLOSE, server, 0, 0, 0) == FIX(0));
        end();
    }
    free(text);
    free(got);
    return 0;
}

/* A thread's last positions in strings are not used once another thread
 * moves their characters. The main thread reads character 10 of
 * "é123456789X" and character 1 of "éaX". Then another thread replaces
 * the é of the first with a character of four bytes, which moves the
 * bytes to a new buffer, and characters 0 and 1 of the second with "aé",
 * which keeps its length. The same reads find X and é. */
int test_string_layouts(void)
{
    struct assembler a;
    value s, t, id;

    boot(1 << 20);
    exit_on_traps();
    s = keep(make_string(th, "\xc3\xa9" "123456789X", 12));
    t = keep(make_string(th, "\xc3\xa9" "aX", 4));
    CHECK(string_char(th, s, 10) == 'X' && string_char(th, t, 1) == 'a');
    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CONST, K(s)); I(STA, 0); I(LDA_CONST, K(make_character(0x10000))); I(STA, 1);
    I(LDA_FIXNUM, 0); I(STA, 2); I(LDA_FIXNUM, 1); I(STA, 3);
    I(CALL_PRIM, MISER_PRIM_FILL_VECTOR, 0, 4);
    I(LDA_CONST, K(t)); I(STA, 0); I(LDA_FIXNUM, 0); I(STA, 1);
    I(LDA_CONST, K(keep(make_string(th, "a\xc3\xa9", 3)))); I(STA, 2);
    I(LDA_FIXNUM, 0); I(STA, 3); I(LDA_FIXNUM, 2); I(STA, 4);
    I(CALL_PRIM, MISER_PRIM_REPLACE_VECTOR, 0, 5); I(RETURN);
    id = primitive(MISER_PRIM_MAKE_THREAD, keep(asm_end(&a, 5)), 0, 0, 0);
    CHECK(primitive(MISER_PRIM_JOIN_THREAD, id, 0, 0, 0) == vm.t);
    CHECK(string_char(th, s, 10) == 'X' && string_char(th, t, 1) == 0xE9);
    CHECK(th->string_cache[0].string == t &&
          th->string_cache[0].layout == string_layout_key(string_layout(t)));
    CHECK(th->string_cache[1].string == s &&
          th->string_cache[1].layout == string_layout_key(string_layout(s)));
    CHECK(string_char(th, s, 0) == 0x10000 && string_char(th, t, 0) == 'a');
    end();
    return 0;
}
/* Benchmark switch dispatch on a fixnum loop and a recursive fib. */

static double now(void)
{
    struct timespec t;

    timespec_get(&t, TIME_UTC);
    return (double)t.tv_sec + (double)t.tv_nsec * 1e-9;
}

/* Report the fastest of three runs of f on n, which runs instructions
 * instructions and makes calls calls. */
static int time_runs(const char *name, value f, int64_t n, value expected, double instructions,
                     double calls)
{
    double best = 1e30;
    int i;

    for (i = 0; i < 3; i++) {
        double start = now();
        int status = call(f, 1, FIX(n));
        double elapsed = now() - start;

        if (status != VM_RETURNED || th->acc != expected) {
            fprintf(stderr, "%s: wrong result\n", name);
            return 1;
        }
        best = elapsed < best ? elapsed : best;
    }
    printf("%-12s %6.3f s  %5.2f ns/instruction", name, best, best * 1e9 / instructions);
    if (calls > 0) {
        printf("  %5.1f ns/call", best * 1e9 / calls);
    }
    printf("\n");
    return 0;
}

/* Dynamic-extent stack allocation: opcodes, GC marking (including cycles
 * and heap references), nonlocal exits, DX &rest entry, large-object heap
 * fallback, and image-save rejection. */
int test_dx(void)
{
    struct assembler a;
    value inner, fn, tag, desc, dx_rest_fn, caller, cell;
    int loop, done, land, exit_land;

    boot(1 << 20);
    exit_on_traps();

    /* Basic loop allocating DX cons, cell, closure, vector, and mv-list
     * in each iteration must not grow the DX stack, and must survive a
     * GC triggered with cyclic DX objects pointing to heap objects. */
    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CLOSED, 0); I(CELL_REF); I(RETURN);
    inner = asm_end(&a, 0);

    asm_begin(&a);
    loop = asm_label(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 0); I(STA, 1); /* sum */
    I(LDA_FIXNUM, 0); I(STA, 12); /* index 0 */
    LABEL(loop);
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, done);
    I(DX_SAVE, 2);
    /* DX value cell holding a heap cons, captured by a DX closure. */
    I(LDA, 0); I(CONS, 0);
    I(DX_MAKE_CELL); I(STA, 3);
    I(DX_MAKE_CLOSURE, K(inner), 3, 1); I(STA, 4);
    /* Cyclic DX cons pointing to the DX cell. */
    I(LDA_NIL); I(DX_CONS, 3); I(STA, 5);
    I(LDA, 5); I(SET_CDR, 5);
    /* DX simple vector holding the DX closure at index 0. */
    I(LDA_FIXNUM, 2); I(DX_ALLOCATE_VECTOR, MISER_WIDETAG_SIMPLE_VECTOR); I(STA, 6);
    I(LDA, 4); I(SET_SVREF, 6, 12);
    /* Trigger GC while DX objects are live. */
    I(LDA_NIL); I(STA, 10);
    I(CALL_PRIM, MISER_PRIM_GC, 10, 1);
    /* Read the DX closure back from the DX vector, call it, and check the heap cons. */
    I(LDA, 12); I(SVREF, 6); I(STA, 7);
    I(CALL, 7, 16, 0);
    I(CAR); I(ADD, 1); I(STA, 1);
    /* DX-MV-LIST with 2 values. */
    I(LDA_FIXNUM, 1); I(STA, 8);
    I(LDA_FIXNUM, 2); I(STA, 9);
    I(VALUES, 8, 2);
    I(DX_MV_LIST);
    I(CDR); I(CAR); I(ADD, 1); I(STA, 1);
    I(DX_RESTORE, 2);
    I(LDA, 0); I(ADD_FIXNUM, -1); I(STA, 0);
    I(JUMP, loop);
    LABEL(done);
    I(LDA, 1); I(RETURN);
    fn = asm_end(&a, 16);
    CHECK_RESULT(call(fn, 1, FIX(5)), FIX(15 + 10));
    CHECK(th->dxp == th->dx.base);

    /* Nonlocal THROW and DX-EXIT-POINT unwind and restore dxp. */
    tag = symbol();
    asm_begin(&a);
    land = asm_label(&a);
    exit_land = asm_label(&a);
    I(ENTRY_EXACT, 0);
    I(LDA_CONST, K(tag)); I(STA, 0);
    I(CATCH, 0, land);
    I(DX_SAVE, 1);
    I(DX_EXIT_POINT, 2, exit_land);
    I(LDA_FIXNUM, 7); I(DX_CONS, 0); I(STA, 3);
    I(LDA_FIXNUM, 99); I(STA, 4);
    I(VALUES, 4, 1);
    I(THROW, 0);
    LABEL(exit_land);
    I(EXIT_POINT_END, 2);
    I(DX_RESTORE, 1);
    LABEL(land);
    I(UNCATCH);
    I(RETURN);
    CHECK_RESULT(call(asm_end(&a, 6), 0), FIX(99));
    CHECK(th->dxp == th->dx.base);

    /* DX &rest entry (negative rest-p = -2, allowing APPLY tail sharing). */
    desc = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 5);
    obj(desc)[1] = FIX(0);
    obj(desc)[2] = FIX(0);
    obj(desc)[3] = FIX(-2);
    obj(desc)[4] = vm.nil;
    obj(desc)[5] = vm.nil;
    desc = keep(desc);

    asm_begin(&a);
    loop = asm_label(&a);
    done = asm_label(&a);
    /* Register 0: &rest, register 1: saved dx_mark, register 2: sum. */
    I(ENTRY, K(desc));
    I(LDA_FIXNUM, 0); I(STA, 2);
    LABEL(loop);
    I(LDA, 0); I(JUMP_IF_NIL, done);
    I(CAR); I(ADD, 2); I(STA, 2);
    I(LDA, 0); I(CDR); I(STA, 0);
    I(JUMP, loop);
    LABEL(done);
    I(LDA, 2);
    I(DX_RESTORE, 1);
    I(RETURN);
    dx_rest_fn = asm_end(&a, 3);

    /* Run enough times to exercise JIT native_call + supply_arguments too. */
    asm_begin(&a);
    loop = asm_label(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 0); I(STA, 1);
    I(LDA_CONST, K(dx_rest_fn)); I(STA, 2);
    LABEL(loop);
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, done);
    I(LDA_FIXNUM, 1); I(STA, 6);
    I(LDA_FIXNUM, 2); I(STA, 7);
    I(LDA_FIXNUM, 3); I(STA, 8);
    I(CALL, 2, 6, 3);
    I(ADD, 1); I(STA, 1);
    I(LDA, 0); I(ADD_FIXNUM, -1); I(STA, 0);
    I(JUMP, loop);
    LABEL(done);
    I(LDA, 1); I(RETURN);
    caller = asm_end(&a, 10);
    CHECK_RESULT(call(caller, 1, FIX(300)), FIX(1800));
    CHECK(th->dxp == th->dx.base);

    /* Large DX allocation (> 64 KB) falls back to the heap cleanly. */
    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(DX_SAVE, 0);
    I(LDA_CONST, K(FIX(16384)));
    I(DX_ALLOCATE_VECTOR, MISER_WIDETAG_SIMPLE_VECTOR);
    I(VECTOR_LENGTH);
    I(DX_RESTORE, 0);
    I(RETURN);
    CHECK_RESULT(call(asm_end(&a, 2), 0), FIX(16384));
    CHECK(th->dxp == th->dx.base);

    /* Stale DX cons pointer left in a register while the same DX address
     * is reused by a raw u8-vector containing pointer-like bytes, plus a
     * DX ASCII string promoted to indirect, must survive GC cleanly. */
    asm_begin(&a);
    I(ENTRY_EXACT, 0);
    I(DX_SAVE, 0);
    I(LDA_NIL); I(DX_CONS, 0); I(STA, 1); /* stale cons ptr kept in r1 */
    I(DX_RESTORE, 0);
    I(DX_SAVE, 0);
    I(LDA_FIXNUM, 24); I(DX_ALLOCATE_VECTOR, MISER_WIDETAG_U8_VECTOR); I(STA, 2);
    I(LDA_FIXNUM, 0); I(STA, 3);
    I(LDA_FIXNUM, 3); I(BYTE_SET, 2, 3); /* lowtag 3 inside raw bytes */
    I(LDA_FIXNUM, 16); I(DX_ALLOCATE_VECTOR, MISER_WIDETAG_STRING); I(STA, 4);
    I(LDA_CONST, K(make_character(0x03BB))); I(SET_AREF1, 4, 3); /* promote to indirect */
    I(LDA_NIL); I(STA, 5);
    I(CALL_PRIM, MISER_PRIM_GC, 5, 1);
    I(LDA, 3); I(SCHAR, 4);
    I(DX_RESTORE, 0);
    I(RETURN);
    CHECK_RESULT(call(asm_end(&a, 8), 0), make_character(0x03BB));
    CHECK(th->dxp == th->dx.base);

    /* image_save refuses to save a root pointing into a DX stack. */
    cell = dx_make_cons(th, FIX(1), vm.nil);
    CHECK(in_dx_active(&th->dx, th->dxp, object_address(cell)));
    CHECK(image_save("miser-test-dx.mir", cell, 0, 0) < 0);
    dx_restore(th, th->dx.base);
    CHECK(th->dxp == th->dx.base);

    /* APPLY with a DX list must not forward it to a heap &rest callee,
     * while forwarding into a DX &rest callee allocates no heap memory. */
    {
        value d_heap, d_dx, heap_rest, dx_rest, caller_heap, caller_dx;
        size_t before;

        d_heap = descriptor(0, 0, 1, 0, 0, 0);
        obj(d_heap)[3] = FIX(0);
        asm_begin(&a);
        I(ENTRY, K(d_heap));
        I(LD_RETURN, 0);
        heap_rest = keep(asm_end(&a, 1));

        d_dx = descriptor(0, 0, 1, 0, 0, 0);
        obj(d_dx)[3] = FIX(-2);
        asm_begin(&a);
        I(ENTRY, K(d_dx));
        I(LD_CAR, 0); I(DX_RESTORE, 1); I(RETURN);
        dx_rest = keep(asm_end(&a, 2));

        asm_begin(&a);
        I(ENTRY_EXACT, 0);
        I(DX_SAVE, 0);
        I(LDA_FIXNUM, 77); I(STA, 1);
        I(LDA_NIL); I(DX_CONS, 1); I(STA, 5);
        I(LDA_CONST, K(heap_rest)); I(STA, 2);
        I(APPLY, 2, 5, 1);
        I(DX_RESTORE, 0);
        I(RETURN);
        caller_heap = asm_end(&a, 6);

        CHECK(call(caller_heap, 0) == VM_RETURNED && is_cons(th->acc));
        CHECK(!in_dx_arena(object_address(th->acc)));
        CHECK(car(th->acc) == FIX(77) && cdr(th->acc) == vm.nil);
        CHECK(th->dxp == th->dx.base);

        asm_begin(&a);
        I(ENTRY_EXACT, 0);
        I(DX_SAVE, 0);
        I(LDA_FIXNUM, 88); I(STA, 1);
        I(LDA_NIL); I(DX_CONS, 1); I(STA, 5);
        I(LDA_CONST, K(dx_rest)); I(STA, 2);
        I(APPLY, 2, 5, 1);
        I(DX_RESTORE, 0);
        I(RETURN);
        caller_dx = asm_end(&a, 6);

        before = vm.heap.allocated;
        CHECK_RESULT(call(caller_dx, 0), FIX(88));
        CHECK(vm.heap.allocated == before && th->dxp == th->dx.base);
    }

    /* Empty (exhausted-arena) DX stack falls back to heap and trims safely. */
    {
        struct stack saved_dx = th->dx;
        value *saved_dxp = th->dxp;

        memset(&th->dx, 0, sizeof th->dx);
        th->dxp = 0;
        asm_begin(&a);
        I(ENTRY_EXACT, 0);
        I(DX_SAVE, 0);
        I(LDA_FIXNUM, 91); I(STA, 1);
        I(LDA_NIL); I(DX_CONS, 1); I(STA, 2);
        I(LDA, 2); I(CAR);
        I(DX_RESTORE, 0);
        I(RETURN);
        fn = asm_end(&a, 3);
        CHECK_RESULT(call(fn, 0), FIX(91));
        stack_trim(&th->dx, th->dxp);
        gc_collect_all(th, 1);
        th->dx = saved_dx;
        th->dxp = saved_dxp;
    }

    end();
    return 0;
}

int run_benchmarks(void)
{
    struct assembler a;
    value fib;
    int loop, done, recurse;
    int64_t n = 100000000, leaves = 3524578;

    boot((size_t)16 << 20);
    /* (defun sum (n) (let ((s 0)) (loop (if (= n 0) (return s)) (incf s n) (decf n))))
     * runs 9 instructions per iteration. */
    asm_begin(&a);
    loop = asm_label(&a);
    done = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 0); I(STA, 1);
    LABEL(loop);
    I(LDA_FIXNUM, 0); I(JUMP_IF_EQ, 0, done);
    I(LDA, 1); I(ADD, 0); I(STA, 1);
    I(LDA, 0); I(ADD_FIXNUM, -1); I(STA, 0);
    I(JUMP, loop);
    LABEL(done);
    I(LDA, 1); I(RETURN);
    if (time_runs("fixnum loop", asm_end(&a, 2), n, FIX(n * (n + 1) / 2), 9.0 * (double)n, 0)) {
        return 1;
    }
    /* (defun fib (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))) runs
     * 6 instructions in a leaf and 15 in another call; fib(32) makes
     * fib(33) leaves and one fewer other calls. */
    fib = symbol();
    asm_begin(&a);
    recurse = asm_label(&a);
    I(ENTRY_EXACT, 1);
    I(LDA_FIXNUM, 2); I(LESS, 0); I(JUMP_IF_NIL, recurse);
    I(LDA, 0); I(RETURN);
    LABEL(recurse);
    I(LDA, 0); I(ADD_FIXNUM, -1); I(STA, 5);
    I(CALL_GLOBAL, K(fib), 5, 1); I(STA, 1);
    I(LDA, 0); I(ADD_FIXNUM, -2); I(STA, 5);
    I(CALL_GLOBAL, K(fib), 5, 1); I(ADD, 1);
    I(RETURN);
    defun(fib, asm_end(&a, 6));
    if (time_runs("fib(32)", fib, 32, FIX(2178309), 6.0 * (double)leaves + 15.0 * (double)(leaves - 1),
                  (double)(2 * leaves - 1))) {
        return 1;
    }
    end();
    return 0;
}
