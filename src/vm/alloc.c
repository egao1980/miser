/* alloc.c -- The allocator: chunks, blocks, holes, and large objects.
 *
 * The heap is a set of 32 KB blocks of 128-byte lines, obtained from
 * the system in chunks. A thread allocates by bumping a pointer
 * through a hole, a run of free lines.
 * Conses live in cons blocks. An object too big for its hole goes to
 * the medium region, which uses empty blocks, so that holes are not
 * skipped. Objects of LARGE-OBJECT-BYTES and up get their own
 * reservation.
 */

#include <stdlib.h>

#include "miser.h"

#define MIN_CHUNK_BYTES ((size_t)256 * 1024)
#define MAX_CHUNK_BYTES ((size_t)2 * 1024 * 1024)

void heap_init(void)
{
    memset(&vm.heap, 0, sizeof vm.heap);
    vm.heap.threshold = vm.heap.minimum = GC_MIN_THRESHOLD;
    vm.heap.memory = os_memory();
}

void heap_free(void)
{
    struct chunk *c = vm.heap.chunks;
    struct large *l = vm.heap.large;

    while (c) {
        struct chunk *next = c->next;

        os_release(c->base, c->bytes);
        free(c);
        c = next;
    }
    while (l) {
        struct large *next = l->next;

        os_release(l, l->bytes);
        l = next;
    }
    heap_init();
}

/* The bytes of the blocks in use or kept committed, and of the large
 * objects: the memory that the heap holds, less the pages that sweeping
 * released inside partly used blocks. */
size_t heap_committed(void)
{
    struct chunk *c;
    struct large *l;
    size_t page = os_page_size();
    size_t bytes = vm.heap.warm_blocks * BLOCK_BYTES;

    for (c = vm.heap.chunks; c; c = c->next) {
        uint64_t used = ~c->free;
        unsigned i, released, p;

        for (i = 0; i < c->nblocks; i++) {
            if (used >> i & 1) {
                /* Less the pages that a trim gave back. */
                released = ((struct block *)(c->base + (size_t)i * BLOCK_BYTES))->released;
                bytes += BLOCK_BYTES;
                for (p = 0; p < 8; p++) {
                    bytes -= (released >> p & 1) * page;
                }
            }
        }
    }
    for (l = vm.heap.large; l; l = l->next) {
        bytes += l->bytes;
    }
    return bytes;
}

void heap_reset_regions(struct thread *th)
{
    memset(&th->small, 0, sizeof th->small);
    memset(&th->medium, 0, sizeof th->medium);
    memset(&th->conses, 0, sizeof th->conses);
}

/* Reserve a chunk as large as the heap, between 256 KB and 2 MB, so
 * that a small heap grows in small steps. */
static struct chunk *new_chunk(void)
{
    struct chunk *c = malloc(sizeof *c);
    size_t bytes = MIN_CHUNK_BYTES;
    size_t heap = 0;
    struct chunk *other;

    for (other = vm.heap.chunks; other; other = other->next) {
        heap += other->bytes;
    }
    while (bytes < heap && bytes < MAX_CHUNK_BYTES) {
        bytes *= 2;
    }
    if (!c) {
        return 0;
    }
    c->base = os_reserve(bytes, BLOCK_BYTES);
    if (!c->base) {
        free(c);
        return 0;
    }
    c->bytes = bytes;
    c->nblocks = (unsigned)(bytes / BLOCK_BYTES);
    c->free = c->nblocks == 64 ? ~(uint64_t)0 : ((uint64_t)1 << c->nblocks) - 1;
    c->warm = 0;
    c->next = vm.heap.chunks;
    vm.heap.chunks = c;
    return c;
}

/* Take an unused block for kind, committing it; 0 if there is none. */
static struct block *new_block(int kind)
{
    size_t page = os_page_size();
    struct chunk *c;
    struct block *b;
    unsigned i = 0;

    for (c = vm.heap.chunks; c && !c->free; c = c->next) {
    }
    if (!c && !(c = new_chunk())) {
        return 0;
    }
    while (!(c->free >> i & 1)) {
        i++;
    }
    b = (struct block *)(c->base + (size_t)i * BLOCK_BYTES);
    if (c->warm >> i & 1) {
        c->warm &= ~((uint64_t)1 << i);
        vm.heap.warm_blocks--;
    } else {
        /* A page larger than a block, such as a 64 KB page, holds the
         * whole block, so commit the page; blocks are then never
         * decommitted (gc.c). */
        char *at = page > BLOCK_BYTES ? (char *)b - (uintptr_t)b % page : (char *)b;

        if (os_commit(at, page > BLOCK_BYTES ? page : BLOCK_BYTES) != 0) {
            return 0;
        }
    }
    c->free &= ~((uint64_t)1 << i);
    memset(b, 0, sizeof *b);
    b->kind = (unsigned char)kind;
    return b;
}

/* Commit the pages that the hole [from, to) overlaps in one call.
 * Committing its already committed end pages preserves their contents. */
static int commit_lines(struct block *b, unsigned from, unsigned to)
{
    size_t page = os_page_size();
    size_t first = from * LINE_BYTES / page;
    size_t last = (to * LINE_BYTES - 1) / page;
    unsigned mask = (2u << last) - (1u << first);

    if (b->released & mask) {
        if (os_commit((char *)b + first * page, (last - first + 1) * page) != 0) {
            return -1;
        }
        b->released = (unsigned char)(b->released & ~mask);
    }
    return 0;
}

/* Collect if it is time; the caller holds the world lock. */
static void collect_if_due(struct thread *th)
{
    if (vm.heap.stress || vm.heap.allocated >= vm.heap.threshold) {
        stop_world(th);
        gc_collect(th);
        start_world();
    }
}

/* Point r at the next hole in its block. Return 1, or 0 if there is none,
 * or -1 if the system has no memory. The block belongs to r's thread until
 * the next collection, so this needs no lock. */
static int hole_in_block(struct region *r)
{
    struct block *b = r->block;
    unsigned from = r->line;
    unsigned to;

    if (!b) {
        return 0;
    }
    while (from < LINES_PER_BLOCK && b->lines[from]) {
        from++;
    }
    for (to = from; to < LINES_PER_BLOCK && !b->lines[to]; to++) {
    }
    r->line = to;
    if (from == to) {
        return 0;
    }
    if (b->released && commit_lines(b, from, to) != 0) {
        r->line = from;
        return -1;
    }
    r->ptr = (uintptr_t)b + from * LINE_BYTES;
    r->limit = (uintptr_t)b + to * LINE_BYTES;
    return 1;
}

static size_t free_bytes(const struct block *b, unsigned line)
{
    size_t n = 0;

    for (; line < LINES_PER_BLOCK; line++) {
        n += !b->lines[line];
    }
    return n * LINE_BYTES;
}

size_t region_unused(const struct region *r)
{
    return r->limit - r->ptr + (r->block ? free_bytes(r->block, r->line) : 0);
}

/* Point r at the next hole in its block, or in another block of kind
 * with free lines, or in a new block. All of a block's free lines count as
 * allocated when a region takes it. Return 0, or -1 if the system
 * has no memory. */
static int next_hole(struct region *r, int kind)
{
    for (;;) {
        struct block *b;
        int found = hole_in_block(r);

        if (found) {
            return found > 0 ? 0 : -1;
        }
        b = vm.heap.partial[kind];
        if (b) {
            vm.heap.partial[kind] = b->next;
        } else if (!(b = new_block(kind))) {
            return -1;
        }
        r->block = b;
        r->line = FIRST_LINE;
        vm.heap.allocated += free_bytes(b, FIRST_LINE);
    }
}

/* Point r at the whole of a new block. */
static int fresh_block(struct region *r)
{
    struct block *b = new_block(BLOCK_OBJECTS);

    if (!b) {
        return -1;
    }
    r->block = b;
    r->ptr = (uintptr_t)b + FIRST_LINE * LINE_BYTES;
    r->limit = (uintptr_t)b + BLOCK_BYTES;
    r->line = LINES_PER_BLOCK;
    vm.heap.allocated += BLOCK_BYTES - FIRST_LINE * LINE_BYTES;
    return 0;
}

static value *alloc_large(struct thread *th, size_t bytes)
{
    size_t page = os_page_size();
    size_t total = (sizeof(struct large) + bytes + page - 1) / page * page;
    struct large *l;

    collect_if_due(th);
    if (total < bytes || total > PTRDIFF_MAX || !(l = os_reserve(total, page))) {
        return 0;
    }
    if (os_commit(l, total) != 0) {
        os_release(l, total);
        return 0;
    }
    l->next = vm.heap.large;
    l->bytes = total;
    l->mark = 0;
    vm.heap.large = l;
    vm.heap.allocated += total;
    return (value *)(l + 1);
}

/* The slow paths take the world lock, since the heap's blocks are
 * shared, and so stop if another thread is stopping the world. */
static value *take(struct thread *th, size_t bytes)
{
    struct region *r = &th->small;
    uintptr_t p;

    if (bytes >= MISER_LARGE_OBJECT_BYTES) {
        return alloc_large(th, bytes);
    }
    collect_if_due(th);
    if (bytes > LINE_BYTES && r->limit - r->ptr < bytes) {
        r = &th->medium;
        if (r->limit - r->ptr < bytes && fresh_block(r) != 0) {
            return 0;
        }
    } else if (r->limit - r->ptr < bytes && next_hole(r, BLOCK_OBJECTS) != 0) {
        return 0;
    }
    p = r->ptr;
    r->ptr = p + bytes;
    if (vm.heap.stress) {
        r->limit = r->ptr;
    }
    return (value *)p;
}

/* Take bytes from what the thread has to itself, or return 0. */
static value *take_own(struct region *r, size_t bytes, int search)
{
    uintptr_t p;

    if (vm.heap.stress || (r->limit - r->ptr < bytes &&
                           (!search || hole_in_block(r) <= 0 || r->limit - r->ptr < bytes))) {
        return 0;
    }
    p = r->ptr;
    r->ptr = p + bytes;
    return (value *)p;
}

value *alloc_slow(struct thread *th, size_t bytes)
{
    value *p = 0;

    if (bytes <= LINE_BYTES) {
        p = take_own(&th->small, bytes, 1);
    } else if (bytes < MISER_LARGE_OBJECT_BYTES) {
        p = take_own(&th->medium, bytes, 0);
    }
    if (p) {
        return p;
    }
    world_lock();
    world_yield(th);
    p = take(th, bytes);
    world_unlock();
    return p;
}

/* No collection: the frames of native code are not ready for one. A
 * stop that another thread has asked for comes first too. */
int alloc_room(struct thread *th, struct region *r, size_t bytes)
{
    if (r->limit - r->ptr >= bytes) {
        return 1;
    }
    if (bytes > LINE_BYTES || vm.heap.stress) {
        return 0;
    }
    if (hole_in_block(r) > 0) {
        return 1;
    }
    world_lock();
    if (!vm.stopping && vm.heap.allocated < vm.heap.threshold) {
        next_hole(r, r == &th->conses ? BLOCK_CONSES : BLOCK_OBJECTS);
    }
    world_unlock();
    return r->limit - r->ptr >= bytes;
}

static value *take_cons(struct thread *th)
{
    struct region *r = &th->conses;
    uintptr_t p;

    collect_if_due(th);
    if (r->limit - r->ptr < 2 * WORD_BYTES && next_hole(r, BLOCK_CONSES) != 0) {
        return 0;
    }
    p = r->ptr;
    r->ptr = p + 2 * WORD_BYTES;
    if (vm.heap.stress) {
        r->limit = r->ptr;
    }
    return (value *)p;
}

value *alloc_cons_slow(struct thread *th)
{
    value *p = take_own(&th->conses, 2 * WORD_BYTES, 1);

    if (p) {
        return p;
    }
    world_lock();
    world_yield(th);
    p = take_cons(th);
    world_unlock();
    return p;
}

value make_cons(struct thread *th, value a, value d)
{
    value *c = try_alloc_cons(th);

    if (!c) {
        handle_push(th, a);
        handle_push(th, d);
        c = alloc_cons_slow(th);
        handle_pop(th, 2);
        if (!c) {
            return 0;
        }
    }
    return init_cons(c, a, d);
}

value alloc_object(struct thread *th, unsigned widetag, uint64_t info)
{
    unsigned flags = widetag == MISER_WIDETAG_STRING ? 1u << MISER_FLAG_ASCII : 0;
    value header = make_header(widetag, flags, info);
    size_t words = layout_words(widetag, info);
    struct shape s;
    value *p;
    size_t i;

    if (!words || !(p = alloc_raw(th, words, header))) {
        return 0;
    }
    memset(p + 1, 0, (words - 1) * WORD_BYTES);
    object_shape(p, &s);
    for (i = 1; i < s.words && i < 32; i++) {
        if ((s.tagged | s.weak) >> i & 1) {
            p[i] = vm.nil;
        }
    }
    for (i = s.tail_start; i < s.tail_end; i++) {
        p[i] = vm.nil;
    }
    switch (widetag) {
    case MISER_WIDETAG_WEAK_VECTOR:
        p[MISER_WEAK_VECTOR_DEAD_COUNT] = make_fixnum(0);
        break;
    case MISER_WIDETAG_TEMPLATE:
        p[MISER_TEMPLATE_FRAME_SIZE] = make_fixnum(0);
        p[MISER_TEMPLATE_BYTECODE_LENGTH] = make_fixnum(0);
        p[MISER_TEMPLATE_FLAGS] = make_fixnum(0);
        break;
    }
    return tag_pointer(p, widetag == MISER_WIDETAG_TEMPLATE ||
                              widetag == MISER_WIDETAG_CLOSURE ||
                              widetag == MISER_WIDETAG_FUNCALLABLE_INSTANCE
                          ? MISER_FUNCTION_LOWTAG : MISER_OBJECT_LOWTAG);
}

value make_double(struct thread *th, double d)
{
    value v = flonum_encode(d);
    value *p;

    if (v) {
        return v;
    }
    p = alloc_raw(th, 2, make_header(MISER_WIDETAG_DOUBLE_FLOAT, 0, 0));
    if (!p) {
        return 0;
    }
    p[MISER_DOUBLE_FLOAT_BITS] = double_bits(d);
    return tag_pointer(p, MISER_OBJECT_LOWTAG);
}
