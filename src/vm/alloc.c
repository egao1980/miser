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

static void clear_block(struct block *b)
{
    if (!b->cleared) {
        memset(b->lines, 0, sizeof b->lines);
        memset(b->marks, 0, sizeof b->marks);
        b->cleared = 1;
    }
}

/* Give up th's regions. Blocks that it has not begun to use become valid. */
void heap_reset_regions(struct thread *th)
{
    struct region *regions[3] = {&th->small, &th->medium, &th->conses};
    struct block *b;
    int i;

    for (i = 0; i < 3; i++) {
        for (b = regions[i]->more; b; b = b->next) {
            clear_block(b);
        }
        memset(regions[i], 0, sizeof *regions[i]);
    }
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
    if (!c->base || add_cards(c->base, bytes) != 0) {
        if (c->base) {
            os_release(c->base, bytes);
        }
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

/* Take an unused block for kind, committing it; 0 if there is none. The
 * thread clears the rest of its header without the lock. */
static struct block *new_block(int kind)
{
    size_t page = os_page_size();
    struct chunk *c;
    struct block *b;
    unsigned i;

    for (c = vm.heap.chunks; c && !c->free; c = c->next) {
    }
    if (!c && !(c = new_chunk())) {
        return 0;
    }
    i = lowest_bit(c->free);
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
    b->next = 0;
    b->kind = (unsigned char)kind;
    b->released = 0;
    b->free_lines = LINES_PER_BLOCK - FIRST_LINE;
    b->cleared = 0;
    vm.heap.allocated += (size_t)b->free_lines * LINE_BYTES;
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

/* Point r at the next hole in its blocks. Return 1, or 0 if there is none,
 * or -1 if the system has no memory. The blocks belong to r's thread until
 * the next collection, so this needs no lock. */
static int next_hole(struct region *r)
{
    for (;;) {
        struct block *b = r->block;
        unsigned from = r->line;
        unsigned to;

        while (b && from < LINES_PER_BLOCK && b->lines[from]) {
            from++;
        }
        for (to = from; b && to < LINES_PER_BLOCK && !b->lines[to]; to++) {
        }
        if (b && from < to) {
            if (b->released && commit_lines(b, from, to) != 0) {
                r->line = from;
                return -1;
            }
            r->line = to;
            r->ptr = (uintptr_t)b + from * LINE_BYTES;
            r->limit = (uintptr_t)b + to * LINE_BYTES;
            return 1;
        }
        if (!r->more) {
            r->line = LINES_PER_BLOCK;
            return 0;
        }
        r->block = b = r->more;
        r->more = b->next;
        r->line = FIRST_LINE;
        clear_block(b);
    }
}

size_t region_unused(const struct region *r)
{
    size_t n = r->limit - r->ptr;
    const struct block *b;
    unsigned line;

    for (line = r->line; r->block && line < LINES_PER_BLOCK; line++) {
        n += r->block->lines[line] ? 0 : LINE_BYTES;
    }
    for (b = r->more; b; b = b->next) {
        n += (size_t)b->free_lines * LINE_BYTES;
    }
    return n;
}

#define BATCH 8

/* Give r blocks of kind that have free lines, or if there are none or if
 * empty is true, new ones, and point it at the first hole. Take several
 * at once when threads would wait for each other here. All of a block's
 * free lines count as allocated now. Return 0, or -1 if the system has no
 * memory. The caller holds the world lock. */
static int more_blocks(struct region *r, int kind, int empty)
{
    unsigned n = vm.running > 1 ? BATCH : 1;
    struct block **link = &r->more, *b;

    /* The system had no memory for a hole of these. Try it again. */
    if (r->more) {
        return next_hole(r) > 0 ? 0 : -1;
    }
    while (n-- > 0) {
        if (!empty && (b = vm.heap.partial[kind])) {
            vm.heap.partial[kind] = b->next;
            vm.heap.allocated += (size_t)b->free_lines * LINE_BYTES;
        } else if (!(b = new_block(kind))) {
            break;
        } else {
            n /= 2;
        }
        *link = b;
        link = &b->next;
        *link = 0;
    }
    return r->more && next_hole(r) > 0 ? 0 : -1;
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
        r->line = LINES_PER_BLOCK;
        if (r->limit - r->ptr < bytes && next_hole(r) <= 0 &&
            more_blocks(r, BLOCK_OBJECTS, 1) != 0) {
            return 0;
        }
    } else if (r->limit - r->ptr < bytes && more_blocks(r, BLOCK_OBJECTS, 0) != 0) {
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
                           (!search || next_hole(r) <= 0 || r->limit - r->ptr < bytes))) {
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
        p = take_own(&th->medium, bytes, 1);
    }
    if (p) {
        return p;
    }
    NOT_NATIVE(th, "allocation beyond the room");
    world_lock();
    world_yield(th);
    p = take(th, bytes);
    world_unlock();
    return p;
}

/* No collection: the frames of native code are not ready for one. A
 * stop that another thread has asked for comes first too. */
static int region_room(struct thread *th, struct region *r, size_t bytes)
{
    if (r->limit - r->ptr >= bytes) {
        return 1;
    }
    if (bytes > LINE_BYTES || vm.heap.stress) {
        return 0;
    }
    if (next_hole(r) > 0) {
        return 1;
    }
    world_lock();
    if (!vm.stopping && vm.heap.allocated < vm.heap.threshold) {
        more_blocks(r, r == &th->conses ? BLOCK_CONSES : BLOCK_OBJECTS, 0);
    }
    world_unlock();
    return r->limit - r->ptr >= bytes;
}

int alloc_room(struct thread *th, struct region *r, size_t bytes)
{
    return FOUND_ROOM(th, r == &th->conses ? ROOM_CONS : ROOM_SHORT, bytes,
                      region_room(th, r, bytes));
}

/* The same for an object that alloc_raw makes, which goes where alloc_slow
 * puts it if it is longer than a line and doesn't fit here. */
static int find_object_room(struct thread *th, size_t bytes)
{
    struct region *r = &th->medium;

    if (bytes <= LINE_BYTES || th->small.limit - th->small.ptr >= bytes) {
        return region_room(th, &th->small, bytes);
    }
    if (bytes >= MISER_LARGE_OBJECT_BYTES || vm.heap.stress) {
        return 0;
    }
    if (r->limit - r->ptr >= bytes || (next_hole(r) > 0 && r->limit - r->ptr >= bytes)) {
        return 1;
    }
    world_lock();
    if (!vm.stopping && vm.heap.allocated < vm.heap.threshold) {
        r->line = LINES_PER_BLOCK;
        if (next_hole(r) <= 0) {
            more_blocks(r, BLOCK_OBJECTS, 1);
        }
    }
    world_unlock();
    return r->limit - r->ptr >= bytes;
}

int object_room(struct thread *th, size_t bytes)
{
    return FOUND_ROOM(th, bytes > LINE_BYTES ? ROOM_LONG : ROOM_SHORT, bytes,
                      find_object_room(th, bytes));
}

#ifdef MISER_JIT_ROOM
#include <stdio.h>

_Noreturn void no_room(struct thread *th, const char *what, size_t bytes)
{
    fprintf(stderr, "%s of %lu bytes from native code: room for %lu short, %lu long, %lu conses\n",
            what, (unsigned long)bytes, (unsigned long)th->room[ROOM_SHORT],
            (unsigned long)th->room[ROOM_LONG], (unsigned long)th->room[ROOM_CONS]);
    abort(); /* The debugger or the crash report names the caller. */
}

void use_room(struct thread *th, int kind, size_t bytes)
{
    if (th->native) {
        if (th->room[kind] < bytes) {
            no_room(th, "allocation", bytes);
        }
        th->room[kind] -= bytes;
    }
}

int find_room(struct thread *th, int kind, size_t bytes, int found)
{
    static atomic_int every = -1;
    static atomic_uint asked;

    if (!th->native) {
        return found;
    }
    if (every < 0) {
        char *text = os_getenv("MISER_JIT_ROOM");

        every = text ? atoi(text) : 0;
        free(text);
    }
    if (every > 0 && ++asked % (unsigned)every == 0) {
        found = 0;
    }
    th->room[kind] = found ? bytes : 0;
    return found;
}
#endif

static value *take_cons(struct thread *th)
{
    struct region *r = &th->conses;
    uintptr_t p;

    collect_if_due(th);
    if (r->limit - r->ptr < 2 * WORD_BYTES && more_blocks(r, BLOCK_CONSES, 0) != 0) {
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
    NOT_NATIVE(th, "cons beyond the room");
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
    if (widetag == MISER_WIDETAG_SIMPLE_VECTOR) {
        value nil = vm.nil;

        for (i = 1; i < words; i++) {
            p[i] = nil;
        }
        return tag_pointer(p, MISER_OBJECT_LOWTAG);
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
