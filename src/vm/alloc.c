/* alloc.c -- The allocator: chunks, blocks, holes, and large objects.
 *
 * The heap is a set of 32 KB blocks of 128-byte lines, obtained from
 * the system in chunks. A thread allocates by bumping a pointer
 * through a hole, a run of free lines.
 * Conses live in cons blocks. An object too big for its small region's
 * current hole goes to the medium region, which reuses large enough
 * holes in partially used blocks before taking empty blocks, leaving
 * skipped smaller-hole blocks for small allocations. Objects of
 * LARGE-OBJECT-BYTES and up get their own reservation.
 */

#include <stdlib.h>

#include "miser.h"

#define MIN_CHUNK_BYTES ((size_t)256 * 1024)
#define MAX_CHUNK_BYTES ((size_t)2 * 1024 * 1024)

void heap_init(void)
{
    memset(&vm.heap, 0, sizeof vm.heap);
    vm.heap.threshold = GC_MIN_THRESHOLD;
    vm.heap.parked_stack_threshold = GC_MIN_THRESHOLD;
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
    gc_free();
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

void count_taken(struct thread *th)
{
    vm.heap.allocated += th->small.taken + th->medium.taken + th->conses.taken;
    th->small.taken = th->medium.taken = th->conses.taken = 0;
}

void heap_reset_regions(struct thread *th)
{
    memset(&th->small, 0, sizeof th->small);
    memset(&th->medium, 0, sizeof th->medium);
    memset(&th->conses, 0, sizeof th->conses);
}

/* Reserve a chunk as large as the heap, between 256 KB and 2 MB, so
 * that a small heap grows in small steps. Fall back to smaller chunks
 * if address space is fragmented or tight. */
static struct chunk *new_chunk(void)
{
    struct chunk *c = malloc(sizeof *c);
    size_t align = os_page_size();
    size_t bytes = MIN_CHUNK_BYTES;
    size_t heap = 0;
    struct chunk *other;

    if (!c) {
        return 0;
    }
    if (align < BLOCK_BYTES) {
        align = BLOCK_BYTES;
    }
    for (other = vm.heap.chunks; other; other = other->next) {
        heap += other->bytes;
    }
    while (bytes < heap && bytes < MAX_CHUNK_BYTES) {
        bytes *= 2;
    }
    for (;; bytes /= 2) {
        c->base = os_reserve(bytes, align);
        if (c->base && add_cards(c->base, bytes) == 0) {
            break;
        }
        if (c->base) {
            os_release(c->base, bytes);
        }
        if (bytes == MIN_CHUNK_BYTES) {
            free(c);
            return 0;
        }
    }
    c->bytes = bytes;
    c->nblocks = (unsigned)(bytes / BLOCK_BYTES);
    c->free = c->nblocks == 64 ? ~(uint64_t)0 : ((uint64_t)1 << c->nblocks) - 1;
    c->warm = 0;
    c->next = vm.heap.chunks;
    vm.heap.chunks = c;
    return c;
}

/* Take an unused block for kind, preferring already committed warm
 * blocks; 0 if there is none. */
static struct block *new_block(int kind)
{
    size_t page = os_page_size();
    struct chunk *c = 0;
    struct block *b;
    uint64_t avail;
    unsigned i = 0;

    if (vm.heap.warm_blocks) {
        for (c = vm.heap.chunks; c && !c->warm; c = c->next) {
        }
    }
    if (!c) {
        for (c = vm.heap.chunks; c && !c->free; c = c->next) {
        }
    }
    if (!c && !(c = new_chunk())) {
        return 0;
    }
    avail = c->warm ? c->warm : c->free;
    while (!(avail >> i & 1)) {
        i++;
    }
    b = (struct block *)(c->base + (size_t)i * BLOCK_BYTES);
    if (c->warm >> i & 1) {
        c->warm &= ~((uint64_t)1 << i);
        vm.heap.warm_blocks--;
    } else if (page <= BLOCK_BYTES) {
        if (os_commit(b, BLOCK_BYTES) != 0) {
            return 0;
        }
    } else {
        /* A page larger than a block, such as a 64 KB page, commits
         * neighboring blocks in the same page; mark free ones warm. */
        unsigned span = (unsigned)(page / BLOCK_BYTES);
        unsigned first = i - i % span, k;

        if (os_commit(c->base + (size_t)first * BLOCK_BYTES, page) != 0) {
            return 0;
        }
        for (k = first; k < first + span && k < c->nblocks; k++) {
            uint64_t bit = (uint64_t)1 << k;

            if (k != i && (c->free & bit) && !(c->warm & bit)) {
                c->warm |= bit;
                vm.heap.warm_blocks++;
            }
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
    count_taken(th);
    if (vm.heap.stress || vm.heap.allocated >= vm.heap.threshold) {
        stop_world(th);
        gc_collect(th);
        start_world();
    }
}

/* Point r at the next hole of at least min_bytes in its block, which its
 * thread has to itself until the next collection, so this needs no lock.
 * Return 1, 0 if there is none, or -1 if the system has no memory. */
static int next_hole_in_block(struct region *r, size_t min_bytes)
{
    struct block *b = r->block;
    unsigned from = r->line;

    while (b && from < LINES_PER_BLOCK) {
        unsigned to;

        while (from < LINES_PER_BLOCK && b->lines[from]) {
            from++;
        }
        for (to = from; to < LINES_PER_BLOCK && !b->lines[to]; to++) {
        }
        if ((size_t)(to - from) * LINE_BYTES >= min_bytes) {
            if (b->released && commit_lines(b, from, to) != 0) {
                return -1;
            }
            r->ptr = (uintptr_t)b + from * LINE_BYTES;
            r->limit = (uintptr_t)b + to * LINE_BYTES;
            r->line = to;
            r->taken += (size_t)(to - from) * LINE_BYTES;
            return 1;
        }
        from = to;
    }
    return 0;
}

/* Point r at the next hole of at least min_bytes in its block, in
 * another partial block of kind, or in a new block. Untouched partial
 * blocks whose holes are all smaller than a medium request stay on
 * small_partial for small allocations. Return 0, or -1 on OOM. */
static int next_hole(struct region *r, int kind, size_t min_bytes)
{
    for (;;) {
        struct block *b = r->block;
        int found = next_hole_in_block(r, min_bytes);

        if (found) {
            if (found < 0) {
                r->block = 0;
                return -1;
            }
            return 0;
        }
        if (b && r->line == FIRST_LINE && min_bytes > LINE_BYTES) {
            b->next = vm.heap.small_partial;
            vm.heap.small_partial = b;
        }
        if (kind == BLOCK_OBJECTS && min_bytes <= LINE_BYTES && vm.heap.small_partial) {
            b = vm.heap.small_partial;
            vm.heap.small_partial = b->next;
        } else if (vm.heap.partial[kind]) {
            b = vm.heap.partial[kind];
            vm.heap.partial[kind] = b->next;
        } else if (!(b = new_block(kind))) {
            r->block = 0;
            return -1;
        }
        r->block = b;
        r->line = FIRST_LINE;
    }
}

static value *alloc_large(size_t bytes)
{
    size_t page = os_page_size();
    size_t total;
    struct large *l;

    if (bytes > (size_t)PTRDIFF_MAX - sizeof(struct large) - page) {
        return 0;
    }
    total = (sizeof(struct large) + bytes + page - 1) / page * page;
    l = os_reserve(total, page);
    if (!l) {
        return 0;
    }
    if (os_commit(l, total) != 0 || add_cards(l, total) != 0) {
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
 * shared, and so stop if another thread is stopping the world. If the
 * OS refuses memory before the GC threshold, collect with trimming and
 * retry once before reporting exhaustion. */
static value *take(struct thread *th, size_t bytes, int cons)
{
    int retried = 0;

    collect_if_due(th);
    for (;;) {
        if (!cons && bytes >= MISER_LARGE_OBJECT_BYTES) {
            value *p = alloc_large(bytes);

            if (p || bytes > (size_t)PTRDIFF_MAX - sizeof(struct large) - os_page_size()) {
                return p;
            }
        } else {
            struct region *r = cons ? &th->conses
                               : bytes > LINE_BYTES && th->small.limit - th->small.ptr < bytes
                                   ? &th->medium : &th->small;
            int kind = cons ? BLOCK_CONSES : BLOCK_OBJECTS;

            if (r->limit - r->ptr >= bytes || next_hole(r, kind, bytes) == 0) {
                uintptr_t p = r->ptr;

                r->ptr = p + bytes;
                if (vm.heap.stress) {
                    r->limit = r->ptr;
                }
                return (value *)p;
            }
        }
        if (retried) {
            return 0;
        }
        retried = 1;
        stop_world(th);
        gc_collect_trim(th);
        start_world();
    }
}

int region_room(struct region *r, size_t bytes)
{
    return r->limit - r->ptr >= bytes || (!vm.heap.stress && next_hole_in_block(r, bytes) > 0);
}

int alloc_room(struct thread *th, size_t bytes)
{
    return th->small.limit - th->small.ptr >= bytes ||
           (bytes < MISER_LARGE_OBJECT_BYTES &&
            region_room(bytes <= LINE_BYTES ? &th->small : &th->medium, bytes));
}

/* Take bytes from the block that r's thread has to itself, or return 0. */
static value *take_own(struct region *r, size_t bytes)
{
    uintptr_t p;

    if (!region_room(r, bytes)) {
        return 0;
    }
    p = r->ptr;
    r->ptr = p + bytes;
    return (value *)p;
}

value *alloc_slow(struct thread *th, size_t bytes)
{
    value *p = bytes >= MISER_LARGE_OBJECT_BYTES
                   ? 0 : take_own(bytes <= LINE_BYTES ? &th->small : &th->medium, bytes);

    if (p) {
        return p;
    }
    world_lock();
    world_yield(th);
    p = take(th, bytes, 0);
    world_unlock();
    return p;
}

value *alloc_cons_slow(struct thread *th)
{
    value *p = take_own(&th->conses, 2 * WORD_BYTES);

    if (p) {
        return p;
    }
    world_lock();
    world_yield(th);
    p = take(th, 2 * WORD_BYTES, 1);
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

value *dx_alloc_raw(struct thread *th, size_t words, value header)
{
    value *p = th->dxp;

    if (words > DX_MAX_OBJECT_WORDS) {
        return 0;
    }
    if ((size_t)(th->dx.fast - p) < words &&
        stack_reach(&th->dx, p, words) != STACK_OK) {
        return 0;
    }
    th->dxp = p + words;
    p[0] = header | HEADER_FLAG(MISER_FLAG_DX);
    return p;
}

value dx_make_cons(struct thread *th, value a, value d)
{
    value *p = th->dxp;

    if ((size_t)(th->dx.fast - p) < 3 &&
        stack_reach(&th->dx, p, 3) != STACK_OK) {
        return make_cons(th, a, d);
    }
    th->dxp = p + 3;
    return init_dx_cons(p, a, d);
}

static value finish_object(value *p, unsigned widetag, size_t words)
{
    struct shape s;
    size_t i;

    if (widetag == MISER_WIDETAG_TEMPLATE) {
        p[MISER_TEMPLATE_BYTECODE_LENGTH] = make_fixnum(0);
    }
    object_shape(p, &s);
    for (i = 1; i < s.tail_start; i++) {
        p[i] = i < 32 && ((s.tagged | s.weak) >> i & 1) ? vm.nil : 0;
    }
    for (i = s.tail_start; i < s.tail_end; i++) {
        p[i] = vm.nil;
    }
    if (s.tail_end < words && !(p[0] & HEADER_FLAG(MISER_FLAG_LARGE))) {
        memset(p + s.tail_end, 0, (words - s.tail_end) * WORD_BYTES);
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

value alloc_object(struct thread *th, unsigned widetag, uint64_t info)
{
    unsigned flags = widetag == MISER_WIDETAG_STRING ? 1u << MISER_FLAG_ASCII : 0;
    value header = make_header(widetag, flags, info);
    size_t words = layout_words(widetag, info);
    value *p;

    if (!words || !(p = alloc_raw(th, words, header))) {
        return 0;
    }
    return finish_object(p, widetag, words);
}

value dx_alloc_object(struct thread *th, unsigned widetag, uint64_t info)
{
    unsigned flags = widetag == MISER_WIDETAG_STRING ? 1u << MISER_FLAG_ASCII : 0;
    value header = make_header(widetag, flags, info);
    size_t words = layout_words(widetag, info);
    value *p;

    if (!words) {
        return 0;
    }
    if (dx_eligible_widetag(widetag) && (p = dx_alloc_raw(th, words, header)) != 0) {
        return finish_object(p, widetag, words);
    }
    if (!(p = alloc_raw(th, words, header))) {
        return 0;
    }
    return finish_object(p, widetag, words);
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
