/* gc.c -- The collector: precise, non-moving, mark-region.
 *
 * A collection marks every object reachable from the roots and the
 * dirty cards of the image, marking each object's bit and the lines it
 * covers. It then processes ephemerons and sweeps. Unmarked lines
 * become holes, empty blocks and pages go back to the system, and
 * unmarked large objects are freed. Mark state lives in the block
 * headers. Only a full collection traces image objects, marking them in
 * a separate bitmap. Other collections treat all image objects as live.
 */

#include <stdio.h>
#include <stdlib.h>

#include "miser.h"

#define WARM_BLOCKS 4     /* unused blocks that a trim keeps committed: 128 KB */
#define MAX_FLOOR (8 * GC_MIN_THRESHOLD)    /* for many threads */
#define MAX_WARM_BLOCKS 1024    /* and that any collection does: 32 MB */
#define POISON 0xA5       /* fills free lines when MISER_GC_STRESS or _THRESHOLD is set */

static const struct layout {
    unsigned char fixed;
    unsigned char tail_kind;
    unsigned char tail_bits;
    uint32_t tagged;
    uint32_t weak;
} layouts[MISER_WIDETAG_COUNT + 1] = {
    {0, 0, 0, 0, 0},
#define X(name, fixed, tagged, weak, kind, bits) {fixed, kind, bits, tagged, weak},
    MISER_OBJECT_LIST(X)
#undef X
};

void object_shape(const value *p, struct shape *s)
{
    value h = p[0];
    unsigned w = header_widetag(h);
    uint64_t info = header_info(h);
    const struct layout *l;

    if (w == 0 || w > MISER_WIDETAG_COUNT) {
        vm_fatal("heap corruption: invalid header");
    }
    l = &layouts[w];
    s->tagged = l->tagged;
    s->weak = l->weak;
    s->tail_start = s->tail_end = l->fixed;
    s->tail_weak = l->tail_kind == MISER_SLOT_WEAK;
    if (w == MISER_WIDETAG_STRING) {
        if (h & HEADER_FLAG(MISER_FLAG_INDIRECT)) {
            s->tagged = 1u << 1;
            s->words = 2;
        } else if (h & HEADER_FLAG(MISER_FLAG_ASCII)) {
            s->words = 2 + (size_t)info / 8;
        } else {
            s->tagged = 3u << 1;
            s->words = 4 + (size_t)fixnum_value(p[1]) / 8;
        }
    } else if (l->tail_kind == MISER_SLOT_RAW) {
        s->words = l->fixed + (size_t)((info * l->tail_bits + 63) / 64);
    } else {
        s->words = l->fixed + (l->tail_kind ? (size_t)info : 0);
        if (l->tail_kind == MISER_SLOT_TAGGED || l->tail_kind == MISER_SLOT_WEAK) {
            s->tail_end = s->words;
        }
        if (w == MISER_WIDETAG_TEMPLATE) {
            value length = p[MISER_TEMPLATE_BYTECODE_LENGTH];

            s->words += is_fixnum(length) ? (size_t)(((uint64_t)fixnum_value(length) + 7) / 8) : 0;
        }
    }
}

size_t object_words(const value *p)
{
    struct shape s;

    object_shape(p, &s);
    return s.words;
}

int object_shape_within(const value *p, const value *end, struct shape *s)
{
    uint64_t room;
    unsigned w;

    if (p >= end) {
        return 0;
    }
    /* object_shape reads a string's byte length and a template's
     * bytecode length from the words after the header, and trusts them,
     * so they are checked to be lengths that fit first. */
    room = (uint64_t)(end - p) * WORD_BYTES;
    w = header_widetag(p[0]);
    if (w == 0 || w > MISER_WIDETAG_COUNT ||
        (sizeof(size_t) < WORD_BYTES && !layout_words(w, header_info(p[0]))) ||
        (w == MISER_WIDETAG_STRING && end - p < 2) ||
        (w == MISER_WIDETAG_TEMPLATE && end - p <= MISER_TEMPLATE_BYTECODE_LENGTH)) {
        return 0;
    }
    if (w == MISER_WIDETAG_STRING &&
        !(p[0] & (HEADER_FLAG(MISER_FLAG_INDIRECT) | HEADER_FLAG(MISER_FLAG_ASCII))) &&
        (!is_fixnum(p[1]) || fixnum_value(p[1]) < 0 || (uint64_t)fixnum_value(p[1]) >= room)) {
        return 0;
    }
    if (w == MISER_WIDETAG_TEMPLATE &&
        (!is_fixnum(p[MISER_TEMPLATE_FRAME_SIZE]) ||
         (uint64_t)fixnum_value(p[MISER_TEMPLATE_FRAME_SIZE]) > SIZE_MAX / WORD_BYTES ||
         !is_fixnum(p[MISER_TEMPLATE_BYTECODE_LENGTH]) ||
         fixnum_value(p[MISER_TEMPLATE_BYTECODE_LENGTH]) < 0 ||
         (uint64_t)fixnum_value(p[MISER_TEMPLATE_BYTECODE_LENGTH]) >= room)) {
        return 0;
    }
    object_shape(p, s);
    if (s->words < 1 || s->words > (size_t)(end - p)) {
        return 0;
    }
    /* A string buffer's byte length is within its bytes, which end with
     * a 0. */
    return w != MISER_WIDETAG_STRING_BUFFER ||
           (is_fixnum(p[MISER_STRING_BUFFER_BYTE_LENGTH]) &&
            fixnum_value(p[MISER_STRING_BUFFER_BYTE_LENGTH]) >= 0 &&
            (uint64_t)fixnum_value(p[MISER_STRING_BUFFER_BYTE_LENGTH]) < header_info(p[0]));
}

size_t layout_words(unsigned widetag, uint64_t info)
{
    uint64_t bytes;

    /* Lengths and byte counts must both fit in size_t. A bit vector
     * can exceed the index range even when its storage would fit. */
    if (info >> MISER_HEADER_INFO_BITS || (widetag == MISER_WIDETAG_BIT_VECTOR && info > SIZE_MAX)) {
        return 0;
    }
    bytes = layout_bytes(widetag, info);
    return bytes > SIZE_MAX ? 0 : (size_t)(bytes / WORD_BYTES);
}

uint64_t layout_bytes(unsigned widetag, uint64_t info)
{
    const uint64_t most = UINT64_C(1) << 60;
    const struct layout *l;
    uint64_t words;

    if (widetag == 0 || widetag > MISER_WIDETAG_COUNT) {
        return 0;
    }
    l = &layouts[widetag];
    words = widetag == MISER_WIDETAG_STRING ? 2 + info / 8
            : l->tail_kind == MISER_SLOT_RAW
                ? l->fixed + info / 64 * l->tail_bits + (info % 64 * l->tail_bits + 63) / 64
                : l->fixed + (l->tail_kind ? info : 0);
    return words >= most / WORD_BYTES ? most : words * WORD_BYTES;
}

/* The state of one collection. Weak pointers and weak vectors found
 * by marking are chained through their link words: 0 means not
 * chained, and 1 ends a chain. */
static struct {
    value *stack;
    size_t depth;
    size_t capacity;
    value *weak_pointers;
    value *weak_vectors;
    size_t live;
    uint64_t *image_marks;    /* a bit per word of the image, in a full collection */
    int young;                /* what is marked is old and stays */
    size_t dirty;             /* lines scanned */
    int64_t times[3];         /* after the roots, marking and sweeping */
} gc;

static struct block *block_of(const void *p)
{
    return (struct block *)((uintptr_t)p & ~(uintptr_t)(BLOCK_BYTES - 1));
}

static size_t granule(const struct block *b, const void *p)
{
    return ((uintptr_t)p - (uintptr_t)b) / WORD_BYTES;
}

static int heap_pointer(value v)
{
    return is_pointer(v) && !in_image(object_address(v));
}

/* In a full collection, the bit of the image's word at p. */
static int image_marked(const value *p)
{
    size_t i = image_offset(p) / WORD_BYTES;

    return gc.image_marks[i / 64] >> (i % 64) & 1;
}

int gc_is_live(value v)
{
    value *p = object_address(v);
    struct block *b;
    size_t g;

    if (!heap_pointer(v)) {
        return !gc.image_marks || !is_pointer(v) || image_marked(p);
    }
    if (!is_cons(v) && (p[0] & HEADER_FLAG(MISER_FLAG_LARGE))) {
        return ((struct large *)p - 1)->mark != 0;
    }
    b = block_of(p);
    g = granule(b, p);
    return b->marks[g / 64] >> (g % 64) & 1;
}

static void push(value v)
{
    if (gc.depth == gc.capacity) {
        size_t n = gc.capacity ? 2 * gc.capacity : 1024;
        value *s = realloc(gc.stack, n * sizeof *s);

        if (!s) {
            vm_fatal("out of memory for the mark stack");
        }
        gc.stack = s;
        gc.capacity = n;
    }
    gc.stack[gc.depth++] = v;
}

/* Mark the object v refers to, if it is in the heap, or in the image in
 * a full collection, and unmarked, and push it to be scanned. Return 1
 * if this marked it. */
static int mark(value v)
{
    value *p = object_address(v);
    struct block *b;
    size_t g, words, line, last;

    if (!heap_pointer(v)) {
        if (!gc.image_marks || !is_pointer(v) || image_marked(p)) {
            return 0;
        }
        g = image_offset(p) / WORD_BYTES;
        gc.image_marks[g / 64] |= (uint64_t)1 << (g % 64);
        push(v);
        return 1;
    }
    if (!is_cons(v) && (p[0] & HEADER_FLAG(MISER_FLAG_LARGE))) {
        struct large *l = (struct large *)p - 1;

        if (l->mark) {
            return 0;
        }
        l->mark = 1;
        gc.live += l->bytes;
        push(v);
        return 1;
    }
    b = block_of(p);
    g = granule(b, p);
    if (b->marks[g / 64] >> (g % 64) & 1) {
        return 0;
    }
    b->marks[g / 64] |= (uint64_t)1 << (g % 64);
    words = is_cons(v) ? 2 : object_words(p);
    last = (g + words) * WORD_BYTES - 1;
    for (line = g * WORD_BYTES / LINE_BYTES; line <= last / LINE_BYTES; line++) {
        b->lines[line] = 1;
    }
    gc.live += words * WORD_BYTES;
    push(v);
    return 1;
}

static void mark_range(const value *p, size_t n)
{
    size_t i;

    for (i = 0; i < n; i++) {
        mark(p[i]);
    }
}

static void chain(value *p, value **list)
{
    if (!p[1]) {
        p[1] = *list ? (value)(uintptr_t)*list | 1 : 1;
        *list = p;
    }
}

static value *chained_next(const value *p)
{
    return p[1] == 1 ? 0 : (value *)(uintptr_t)(p[1] & ~(value)1);
}

/* The weakness of a weak vector, or 0 if its kind is not a weak one. */
static unsigned weakness(const value *p)
{
    unsigned kind = header_weakness(p[0]);

    return kind >= MISER_WEAKNESS_ELEMENT && kind <= MISER_WEAKNESS_KEY_OR_VALUE ? kind : 0;
}

/* Whether word i of the object at p, of shape s, is weak; a pair
 * kind's unpaired last element is strong. */
static int weak_word(const value *p, const struct shape *s, size_t i)
{
    unsigned kind;

    if (i < 32 && (s->weak >> i & 1)) {
        return 1;
    }
    if (!s->tail_weak || i < s->tail_start || i >= s->tail_end) {
        return 0;
    }
    kind = weakness(p);
    return kind == MISER_WEAKNESS_ELEMENT ||
           (kind && !((s->tail_end - s->tail_start) % 2 && i == s->tail_end - 1));
}

int strong_word(const value *p, const struct shape *s, size_t i)
{
    return (i < 32 && (s->tagged >> i & 1)) ||
           (i >= s->tail_start && i < s->tail_end && !weak_word(p, s, i));
}

/* Chain a weak pointer or weak vector so the weak phases see it. */
static void defer_weak(value *p)
{
    unsigned w = header_widetag(p[0]);

    if (w == MISER_WIDETAG_WEAK_POINTER) {
        chain(p, &gc.weak_pointers);
    } else if (w == MISER_WIDETAG_WEAK_VECTOR && weakness(p)) {
        chain(p, &gc.weak_vectors);
    }
}

static void scan(value v)
{
    value *p = obj(v);
    struct shape s;
    size_t i;

    if (is_cons(v)) {
        mark(p[1]);
        mark(p[0]);
        return;
    }
    object_shape(p, &s);
    defer_weak(p);
    for (i = 1; i < s.words && (i < 32 || i < s.tail_end); i++) {
        if (strong_word(p, &s, i)) {
            mark(p[i]);
        }
    }
}

static void drain(void)
{
    while (gc.depth > 0) {
        scan(gc.stack[--gc.depth]);
    }
}

/* Word w of an image object in a dirty card refers to the heap, and is
 * strong if strong. An ordinary collection marks what a strong word
 * refers to. A full one has traced the live objects, and clears the
 * word if its object is dead, since the sweep may free what it refers
 * to. Return 1 if the word still refers to the heap. */
static int card_word(value *w, int strong, int dead)
{
    if (dead) {
        *w = vm.nil;
        return 0;
    }
    if (strong && !gc.image_marks) {
        mark(*w);
    }
    return 1;
}

/* Go through the words of a dirty card as card_word does; return 1 if
 * any of them refers to the heap, so that the card must stay dirty. */
static int scan_card(size_t card)
{
    struct image *im = &vm.image;
    size_t offset = card << CARD_SHIFT;
    value *lo = (value *)(im->base + offset);
    value *hi = lo + MISER_CARD_BYTES / WORD_BYTES;
    int refs = 0;

    if (offset < im->objects_bytes) {
        value *end = (value *)(im->base + im->objects_bytes);
        value *p;

        /* The loader checks the table only when it relocates the image,
         * which reads all of it, so this checks the entry it uses. */
        if (im->starts[card] > offset / WORD_BYTES) {
            vm_fatal("malformed image: an object-start entry is out of range");
        }
        p = lo - im->starts[card];
        if (hi > end) {
            hi = end;
        }
        while (p < hi) {
            struct shape s;
            size_t i = p < lo ? (size_t)(lo - p) : 1;
            size_t to;
            int dead = gc.image_marks && !image_marked(p);

            if (!object_shape_within(p, end, &s)) {
                vm_fatal("malformed image: an object does not fit in the image");
            }
            to = p + s.words > hi ? (size_t)(hi - p) : s.words;
            if (!gc.image_marks) {
                defer_weak(p);
            }
            for (; i < to; i++) {
                int strong = strong_word(p, &s, i);

                if ((strong || weak_word(p, &s, i)) && heap_pointer(p[i])) {
                    refs |= card_word(&p[i], strong, dead);
                }
            }
            p += s.words;
        }
    } else if (offset >= im->conses_offset && offset < im->conses_offset + im->conses_bytes) {
        value *end = (value *)(im->base + im->conses_offset + im->conses_bytes);

        for (; lo < hi && lo < end; lo++) {
            /* A cons starts at an even word of the image. */
            value *cons = lo - (image_offset(lo) / WORD_BYTES & 1);

            if (heap_pointer(*lo)) {
                refs |= card_word(lo, 1, gc.image_marks && !image_marked(cons));
            }
        }
    }
    return refs;
}

atomic_uchar *card_table;

#define CARD_PART ((size_t)64 * 1024)    /* cards committed at once: 8 MB of memory */
_Static_assert(CARD_PART % 8 == 0, "scan_old reads 8 cards at once");

int add_cards(const void *base, size_t bytes)
{
    static atomic_uchar committed[((size_t)1 << 25) / CARD_PART];
    size_t size = (size_t)1 << CARD_TABLE_BITS;
    size_t i = card_index(base) / CARD_PART;
    size_t n = (card_index(base) % CARD_PART + (bytes >> LINE_SHIFT)) / CARD_PART + 1;

    if (!card_table && !(card_table = os_reserve(size, os_page_size()))) {
        return -1;
    }
    n = n < size / CARD_PART ? n : size / CARD_PART;
    for (; n > 0; n--, i = (i + 1) % (size / CARD_PART)) {
        if (!atomic_load(&committed[i])) {
            if (os_commit((void *)(card_table + i * CARD_PART), CARD_PART) != 0) {
                return -1;
            }
            atomic_store(&committed[i], 1);
        }
    }
    return 0;
}

static int stored(const void *p)
{
    return atomic_load_explicit(&card_table[card_index(p)], memory_order_relaxed);
}

/* The image's cards hold whether they refer to the heap; those that no
 * store has touched since refer to old objects only. */
static void scan_cards(void)
{
    size_t i;

    for (i = 0; i < vm.image.cards_count; i++) {
        const char *card = vm.image.base + (i << CARD_SHIFT);
        int fresh = stored(card) | stored(card + LINE_BYTES) | stored(card + 2 * LINE_BYTES) |
                    stored(card + 3 * LINE_BYTES);

        if (fresh || (vm.image.cards[i] && !gc.young)) {
            vm.image.cards[i] = (unsigned char)scan_card(i);
        }
    }
}

/* Mark what the words of the old object at p in [lo, hi) refer to. */
static void scan_part(value *p, const value *lo, const value *hi)
{
    struct shape s;
    size_t i, to;

    object_shape(p, &s);
    to = p + s.words > hi ? (size_t)(hi - p) : s.words;
    i = p < lo ? (size_t)(lo - p) : 1;
    if (i < to) {
        defer_weak(p);
    }
    for (; i < to && (i < 32 || i < s.tail_end); i++) {
        if (strong_word(p, &s, i)) {
            mark(p[i]);
        }
    }
}

#define LINE_WORDS (LINE_BYTES / WORD_BYTES)
_Static_assert(LINE_WORDS == 16, "a line has 16 mark bits");

/* Scan the old objects on line j of the block, which has some. */
static void scan_line(struct block *b, unsigned j)
{
    value *lo = (value *)b + j * LINE_WORDS;
    unsigned shift = j % 4 * 16, i = j / 4;
    uint64_t bits = b->marks[i] >> shift & 0xffff;
    uint64_t before = b->marks[i] & (((uint64_t)1 << shift) - 1);

    if (b->kind == BLOCK_CONSES) {
        for (; bits; bits &= bits - 1) {
            value *p = lo + lowest_bit(bits);

            mark(p[1]);
            mark(p[0]);
        }
        return;
    }
    /* An object may start on an earlier line. */
    if (b->lines[j - 1] && !(bits & 1)) {
        while (!before && i > 0) {
            before = b->marks[--i];
        }
        if (before) {
            value *p = (value *)b + i * 64 + highest_bit(before);

            if (p + object_words(p) > lo) {
                scan_part(p, lo, lo + LINE_WORDS);
            }
        }
    }
    for (; bits; bits &= bits - 1) {
        scan_part(lo + lowest_bit(bits), lo, lo + LINE_WORDS);
    }
}

/* Mark what the old objects refer to that were stored into since the last
 * collection. */
static void scan_old(void)
{
    struct chunk *c;
    struct large *l;
    unsigned i, k;

    for (c = vm.heap.chunks; c; c = c->next) {
        for (i = 0; i < c->nblocks; i++) {
            struct block *b = (struct block *)(c->base + (size_t)i * BLOCK_BYTES);
            const atomic_uchar *cards = &card_table[card_index(b)];

            if (c->free >> i & 1) {
                continue;
            }
            for (k = 0; k < LINES_PER_BLOCK; k += 8) {
                uint64_t dirty, lines;

                memcpy(&dirty, (const void *)(cards + k), 8);
                if (!dirty) {
                    continue;
                }
                memcpy(&lines, b->lines + k, 8);
                for (dirty &= lines; dirty; dirty &= dirty - 1) {
                    gc.dirty++;
                    scan_line(b, k + lowest_bit(dirty) / 8);
                }
            }
        }
    }
    for (l = vm.heap.large; l; l = l->next) {
        value *p = (value *)(l + 1), *end = (value *)((char *)l + l->bytes);
        value *lo = (value *)l;

        for (; l->mark && lo < end; lo += LINE_WORDS) {
            if (stored(lo)) {
                gc.dirty++;
                scan_part(p, lo, lo + LINE_WORDS);
            }
        }
    }
}

void clear_cards(const char *base, size_t bytes)
{
    size_t i;

    for (i = 0; i < bytes; i += 8 * LINE_BYTES) {
        atomic_uchar *cards = &card_table[card_index(base + i) & ~(size_t)7];
        uint64_t eight;

        memcpy(&eight, (const void *)cards, 8);
        if (eight) {
            memset((void *)cards, 0, 8);
        }
    }
}

/* What a collection leaves is old, so no store is of interest now. */
static void clear_card_table(void)
{
    struct chunk *c;
    struct large *l;
    unsigned i;

    clear_cards(vm.image.base, vm.image.span);
    for (c = vm.heap.chunks; c; c = c->next) {
        for (i = 0; i < c->nblocks; i++) {
            if (!(c->free >> i & 1)) {
                clear_cards(c->base + (size_t)i * BLOCK_BYTES, BLOCK_BYTES);
            }
        }
    }
    for (l = vm.heap.large; l; l = l->next) {
        clear_cards((char *)l, l->bytes);
    }
}

static int pair_survives(unsigned kind, int key, int val)
{
    switch (kind) {
    case MISER_WEAKNESS_KEY:
        return key;
    case MISER_WEAKNESS_VALUE:
        return val;
    case MISER_WEAKNESS_KEY_AND_VALUE:
        return key && val;
    default:
        return key || val;
    }
}

int weak_trace(value *p, int (*live)(value), int (*keep)(value))
{
    unsigned kind = weakness(p);
    size_t n = header_length(p[0]);
    value *e = p + MISER_WEAK_VECTOR_FIXED_WORDS;
    size_t i;
    int again = 0;

    for (i = 0; kind > MISER_WEAKNESS_ELEMENT && i + 1 < n; i += 2) {
        int key = live(e[i]);
        int val = live(e[i + 1]);

        if (key != val && pair_survives(kind, key, val)) {
            again |= keep(key ? e[i + 1] : e[i]);
        }
    }
    return again;
}

/* Phase 2: mark the other half of each pair that is known to survive.
 * A pair that waits for a half to be marked waits in a table by that
 * half's address, and the drain wakes it when it scans that object, so
 * that the phase takes time in proportion to the pairs and the objects
 * marked, even for a chain of pairs whose keys the values of others hold.
 * The weak vectors that the phase finds are added to it as it goes. */
static struct {
    struct waiter {
        value *half;          /* the object that the pair waits for */
        value *other;         /* the word of the half to mark then */
        size_t next;          /* the next waiter in its bucket, plus 1 */
    } *waiters;
    size_t count, capacity;
    size_t *buckets;          /* the first waiter of each, plus 1 */
    unsigned bits;            /* the number of buckets is 2^bits */
} waiting;

static size_t wait_bucket(const value *half)
{
    return (size_t)(((uint64_t)(uintptr_t)half >> 3) * UINT64_C(0x9E3779B97F4A7C15) >>
                    (64 - waiting.bits));
}

static void wait_rehash(unsigned bits)
{
    size_t i;

    free(waiting.buckets);
    waiting.bits = bits;
    waiting.buckets = calloc((size_t)1 << bits, sizeof *waiting.buckets);
    if (!waiting.buckets) {
        vm_fatal("out of memory for the pairs of weak vectors");
    }
    for (i = 0; i < waiting.count; i++) {
        size_t b = wait_bucket(waiting.waiters[i].half);

        waiting.waiters[i].next = waiting.buckets[b];
        waiting.buckets[b] = i + 1;
    }
}

/* Make the pair whose half is the word other wait for the object that
 * the word half refers to. */
static void wait_for(value half, value *other)
{
    size_t b;

    if (waiting.count == waiting.capacity) {
        size_t n = waiting.capacity ? 2 * waiting.capacity : 256;
        struct waiter *w = realloc(waiting.waiters, n * sizeof *w);

        if (!w) {
            vm_fatal("out of memory for the pairs of weak vectors");
        }
        waiting.waiters = w;
        waiting.capacity = n;
    }
    if (!waiting.buckets || waiting.count >= (size_t)1 << (waiting.bits - 1)) {
        wait_rehash(waiting.buckets ? waiting.bits + 1 : 9);
    }
    b = wait_bucket(object_address(half));
    waiting.waiters[waiting.count].half = object_address(half);
    waiting.waiters[waiting.count].other = other;
    waiting.waiters[waiting.count].next = waiting.buckets[b];
    waiting.buckets[b] = ++waiting.count;
}

/* Mark the other halves of the pairs that wait for the object at p. */
static void wake(const value *p)
{
    size_t i;

    for (i = waiting.buckets[wait_bucket(p)]; i; i = waiting.waiters[i - 1].next) {
        if (waiting.waiters[i - 1].half == p) {
            mark(*waiting.waiters[i - 1].other);
        }
    }
}

/* Mark the other half of each pair of the weak vector at p that is known
 * to survive, and make each pair that may yet survive waiting. */
static void trace_pairs(value *p)
{
    unsigned kind = weakness(p);
    size_t n = header_length(p[0]);
    value *e = p + MISER_WEAK_VECTOR_FIXED_WORDS;
    size_t i;

    for (i = 0; kind > MISER_WEAKNESS_ELEMENT && kind != MISER_WEAKNESS_KEY_AND_VALUE && i + 1 < n;
         i += 2) {
        int key = gc_is_live(e[i]);
        int val = gc_is_live(e[i + 1]);

        if (key != val) {
            if (pair_survives(kind, key, val)) {
                mark(key ? e[i + 1] : e[i]);
            }
        } else if (!key) {
            if (kind != MISER_WEAKNESS_VALUE) {
                wait_for(e[i], &e[i + 1]);
            }
            if (kind != MISER_WEAKNESS_KEY) {
                wait_for(e[i + 1], &e[i]);
            }
        }
    }
}

static void process_ephemerons(void)
{
    value *done = 0;

    for (;;) {
        value *first = gc.weak_vectors, *p;

        for (p = first; p != done; p = chained_next(p)) {
            trace_pairs(p);
        }
        done = first;
        while (gc.depth > 0) {
            value v = gc.stack[--gc.depth];

            if (waiting.count) {
                wake(object_address(v));
            }
            scan(v);
        }
        if (gc.weak_vectors == done) {
            break;
        }
    }
    free(waiting.waiters);
    free(waiting.buckets);
    memset(&waiting, 0, sizeof waiting);
}

int weak_clear(value *p, int (*live)(value))
{
    unsigned kind;
    size_t n, i, dead = 0;
    value *e, count;

    if (header_widetag(p[0]) == MISER_WIDETAG_WEAK_POINTER) {
        int died = !live(p[MISER_WEAK_POINTER_VALUE]);

        if (died) {
            p[MISER_WEAK_POINTER_VALUE] = MISER_UNBOUND_MARKER;
        }
        p[MISER_WEAK_POINTER_LINK] = 0;
        return died;
    }
    kind = weakness(p);
    n = header_length(p[0]);
    e = p + MISER_WEAK_VECTOR_FIXED_WORDS;
    count = p[MISER_WEAK_VECTOR_DEAD_COUNT];
    for (i = 0; kind == MISER_WEAKNESS_ELEMENT && i < n; i++) {
        if (!live(e[i])) {
            e[i] = vm.nil;
            dead++;
        }
    }
    for (i = 0; kind > MISER_WEAKNESS_ELEMENT && i + 1 < n; i += 2) {
        if (!pair_survives(kind, live(e[i]), live(e[i + 1]))) {
            e[i] = e[i + 1] = MISER_TOMBSTONE_MARKER;
            dead++;
        }
    }
    if (dead) {
        p[MISER_WEAK_VECTOR_DEAD_COUNT] =
            make_fixnum((is_fixnum(count) ? fixnum_value(count) : 0) + (int64_t)dead);
    }
    p[MISER_WEAK_VECTOR_LINK] = 0;
    return 0;
}

/* Phase 4: clear what died, and return 1 if a weak pointer's object
 * died. */
static int clear_weak(void)
{
    value *lists[2];
    value *p, *next;
    int k, died = 0;

    lists[0] = gc.weak_pointers;
    lists[1] = gc.weak_vectors;
    for (k = 0; k < 2; k++) {
        for (p = lists[k]; p; p = next) {
            next = chained_next(p);
            died |= weak_clear(p, gc_is_live);
        }
    }
    gc.weak_pointers = gc.weak_vectors = 0;
    return died;
}

/* Whether Lisp has a handler for FINALIZERS-PENDING, which runs the
 * finalizers of dead objects. */
static int finalizers_handled(void)
{
    value v = vm.roots[MISER_ROOT_TRAP_VECTOR];

    return is_type(v, MISER_WIDETAG_SIMPLE_VECTOR) &&
           header_info(obj(v)[0]) > MISER_TRAP_FINALIZERS_PENDING &&
           obj(v)[1 + MISER_TRAP_FINALIZERS_PENDING] != vm.nil;
}

static struct block *chunk_block(const struct chunk *c, unsigned i)
{
    return (struct block *)(c->base + (size_t)i * BLOCK_BYTES);
}

static void clear_marks(void)
{
    struct chunk *c;
    struct large *l;
    unsigned i;

    for (l = vm.heap.large; l; l = l->next) {
        l->mark = 0;
    }
    for (c = vm.heap.chunks; c; c = c->next) {
        for (i = 0; i < c->nblocks; i++) {
            if (!(c->free >> i & 1)) {
                struct block *b = chunk_block(c, i);

                memset(b->lines, 0, sizeof b->lines);
                memset(b->marks, 0, sizeof b->marks);
                b->cleared = 1;
            }
        }
    }
}

/* Make block i of c unused. Keep warm of them committed; the sweep releases
 * the others together once it knows whether the chunk itself survives. */
static void release_block(struct chunk *c, unsigned i, size_t page, size_t warm, int poison)
{
    struct block *b = chunk_block(c, i);
    uint64_t bit = (uint64_t)1 << i;

    c->free |= bit;
    if (page > BLOCK_BYTES || (vm.heap.warm_blocks < warm && !b->released)) {
        if (poison) {
            memset((char *)b + sizeof *b, POISON, BLOCK_BYTES - sizeof *b);
        }
        c->warm |= bit;
        vm.heap.warm_blocks++;
    }
}

/* Each set bit names a unit of memory to give back. Decommit adjacent
 * units in one call, whether they are pages in a block or blocks in a chunk. */
static void decommit_runs(char *base, size_t unit, uint64_t bits)
{
    while (bits) {
        size_t bytes = 0;

        while (!(bits & 1)) {
            base += unit;
            bits >>= 1;
        }
        do {
            bytes += unit;
            bits >>= 1;
        } while (bits & 1);
        os_decommit(base, bytes);
        base += bytes;
    }
}

/* Poison free committed lines in debug mode. On a trim, give back whole
 * free pages except the first, which holds the block header. */
static void release_pages(struct block *b, size_t page, int trim, int poison)
{
    size_t per_page = page / LINE_BYTES;
    size_t p, j;
    unsigned pages = 0;

    for (j = FIRST_LINE; poison && j < LINES_PER_BLOCK; j++) {
        if (!b->lines[j] && !(b->released >> (j / per_page) & 1)) {
            memset((char *)b + j * LINE_BYTES, POISON, LINE_BYTES);
        }
    }
    for (p = 1; trim && p < BLOCK_BYTES / page; p++) {
        for (j = p * per_page; j < (p + 1) * per_page && !b->lines[j]; j++) {
        }
        if (j == (p + 1) * per_page) {
            pages |= 1u << p;
        }
    }
    decommit_runs((char *)b, page, pages & ~b->released);
    b->released = (unsigned char)(b->released | pages);
}

static void sweep(size_t warm, int trim)
{
    struct chunk **link = &vm.heap.chunks;
    struct large **next = &vm.heap.large;
    size_t page = os_page_size();
    int poison = vm.heap.stress || vm.heap.fixed_threshold;

    struct block *last[2] = {0, 0};

    vm.heap.partial[BLOCK_OBJECTS] = vm.heap.partial[BLOCK_CONSES] = 0;
    vm.heap.warm_blocks = 0;
    while (*link) {
        struct chunk *c = *link;
        uint64_t all = c->nblocks == 64 ? ~(uint64_t)0 : ((uint64_t)1 << c->nblocks) - 1;
        uint64_t committed = ~c->free | c->warm;
        uint64_t was_warm = c->warm;
        unsigned i, j;

        c->warm = 0;

        for (i = 0; i < c->nblocks; i++) {
            struct block *b = chunk_block(c, i);
            unsigned free_lines = 0;

            if (c->free >> i & 1) {
                if ((was_warm >> i & 1) && (page > BLOCK_BYTES || vm.heap.warm_blocks < warm)) {
                    c->warm |= (uint64_t)1 << i;
                    vm.heap.warm_blocks++;
                }
                continue;
            }
            for (j = FIRST_LINE; j < LINES_PER_BLOCK; j++) {
                free_lines += !b->lines[j];
            }
            b->free_lines = (unsigned short)free_lines;
            if (free_lines == LINES_PER_BLOCK - FIRST_LINE) {
                release_block(c, i, page, warm, poison);
                continue;
            }
            /* The emptiest blocks come first, and those with hardly any
             * room are not worth a visit. */
            if (free_lines) {
                if (free_lines >= LINES_PER_BLOCK / 4 || !vm.heap.partial[b->kind]) {
                    b->next = vm.heap.partial[b->kind];
                    vm.heap.partial[b->kind] = b;
                    if (!b->next) {
                        last[b->kind] = b;
                    }
                } else if (free_lines >= LINES_PER_BLOCK / 8) {
                    b->next = 0;
                    last[b->kind]->next = b;
                    last[b->kind] = b;
                }
                if (trim || poison) {
                    release_pages(b, page, trim, poison);
                }
            }
        }
        if (c->free == all) {
            for (i = 0; i < c->nblocks; i++) {
                vm.heap.warm_blocks -= c->warm >> i & 1;
            }
            *link = c->next;
            os_release(c->base, c->bytes);
            free(c);
        } else {
            decommit_runs(c->base, BLOCK_BYTES, committed & all & c->free & ~c->warm);
            link = &c->next;
        }
    }
    while (*next) {
        struct large *l = *next;

        if (l->mark) {
            next = &l->next;
        } else {
            *next = l->next;
            os_release(l, l->bytes);
        }
    }
}

/* Mark the roots of thread t, and make it start its allocation regions
 * and its string cache afresh. */
static void mark_thread(struct thread *t)
{
    heap_reset_regions(t);
    /* A string that dies could leave its address to another. */
    t->string_cache[0].string = t->string_cache[1].string = 0;
    mark_range(t->regs.base, (size_t)(t->sp - t->regs.base));
    mark_range(t->binds.base, (size_t)(t->bsp - t->binds.base));
    mark_range(t->ctl.base, (size_t)(t->csp - t->ctl.base));
    mark(t->acc);
    mark(t->fn);
    if (t->mv_count > 1) {
        mark_range(t->mv_buf, t->mv_count - 1);
    }
    mark_range(t->handles, t->nhandles);
    if (vm.tls_count) {
        mark_range(t->tls + 1, vm.tls_count);
    }
}

/* MISER_GC_VERIFY: stop the program if a word of the image that refers
 * to the heap is on a clean card, which the write barrier never allows. */
static void verify_cards(void)
{
    struct image *im = &vm.image;
    value *p = (value *)im->base, *end = (value *)(im->base + im->objects_bytes);
    value *q = (value *)(im->base + im->conses_offset);
    value *bad = 0;
    struct shape s;
    size_t i;

    for (; p < end && !bad; p += s.words) {
        if (!object_shape_within(p, end, &s)) {
            vm_fatal("malformed image: an object does not fit in the image");
        }
        for (i = 1; i < s.words && (i < 32 || i < s.tail_end) && !bad; i++) {
            if ((strong_word(p, &s, i) || weak_word(p, &s, i)) && heap_pointer(p[i]) &&
                !atomic_load(&im->cards[image_offset(&p[i]) >> CARD_SHIFT]) && !stored(&p[i])) {
                bad = &p[i];
                fprintf(stderr, "miser: word %zu of an object of widetag %u at image offset "
                                "%#zx refers to the heap from a clean card\n",
                        i, header_widetag(p[0]), image_offset(p));
            }
        }
    }
    for (end = (value *)((char *)q + im->conses_bytes); q < end && !bad; q++) {
        if (heap_pointer(*q) && !atomic_load(&im->cards[image_offset(q) >> CARD_SHIFT]) && !stored(q)) {
            bad = q;
            fprintf(stderr, "miser: the cons word at image offset %#zx refers to the heap "
                            "from a clean card\n", image_offset(q));
        }
    }
    if (bad) {
        vm_fatal("the write barrier missed a store into the image");
    }
}

/* MISER_GC_VERIFY: stop the program if an old object refers to a young one
 * from a clean card. */
static void verify_words(value *p)
{
    struct shape s;
    size_t i;

    object_shape(p, &s);
    for (i = 1; i < s.words && (i < 32 || i < s.tail_end); i++) {
        if ((strong_word(p, &s, i) || weak_word(p, &s, i)) && heap_pointer(p[i]) &&
            !gc_is_live(p[i]) && !stored(&p[i])) {
            fprintf(stderr, "miser: word %zu of an old object of widetag %u refers to a young "
                            "object of widetag %u from a clean card\n", i, header_widetag(p[0]),
                    is_cons(p[i]) ? 0 : header_widetag(object_address(p[i])[0]));
            vm_fatal("the write barrier missed a store into the heap");
        }
    }
}

/* What a collection of all objects would mark, block by block. */
static struct {
    uint64_t *marks;
    size_t blocks, larges;
} full_marks;

static void verify_old(void)
{
    struct chunk *c;
    struct large *l;
    struct thread *t;
    size_t n = 0, m = 0, i, live = gc.live;
    int64_t *old;
    value *p, *next;
    int k;

    for (c = vm.heap.chunks; c; c = c->next) {
        for (i = 0; i < c->nblocks; i++) {
            struct block *b = chunk_block(c, (unsigned)i);
            size_t g;

            n++;
            if (c->free >> i & 1) {
                continue;
            }
            for (g = 0; g < GRANULES_PER_BLOCK; g++) {
                if (!(b->marks[g / 64] >> (g % 64) & 1)) {
                    continue;
                }
                p = (value *)b + g;
                if (b->kind != BLOCK_CONSES) {
                    verify_words(p);
                } else if ((heap_pointer(p[0]) && !gc_is_live(p[0]) && !stored(p)) ||
                           (heap_pointer(p[1]) && !gc_is_live(p[1]) && !stored(p + 1))) {
                    vm_fatal("the write barrier missed a store into a cons of the heap");
                }
            }
        }
    }
    for (l = vm.heap.large; l; l = l->next) {
        m++;
        if (l->mark) {
            verify_words((value *)(l + 1));
        }
    }
    /* Mark all as a full collection does, keep that, and go back. */
    full_marks.marks = calloc(n + 1, 2 * (GRANULES_PER_BLOCK / 8) + LINES_PER_BLOCK);
    old = calloc(m + 1, sizeof *old);
    if (!full_marks.marks || !old) {
        vm_fatal("out of memory for MISER_GC_VERIFY");
    }
    full_marks.blocks = n;
    full_marks.larges = m;
    n = 0;
    for (c = vm.heap.chunks; c; c = c->next) {
        for (i = 0; i < c->nblocks; i++, n++) {
            if (!(c->free >> i & 1)) {
                char *to = (char *)(full_marks.marks + full_marks.blocks * (GRANULES_PER_BLOCK / 64)) +
                           n * (GRANULES_PER_BLOCK / 8 + LINES_PER_BLOCK);

                memcpy(to, chunk_block(c, (unsigned)i)->marks, GRANULES_PER_BLOCK / 8);
                memcpy(to + GRANULES_PER_BLOCK / 8, chunk_block(c, (unsigned)i)->lines, LINES_PER_BLOCK);
            }
        }
    }
    for (l = vm.heap.large, m = 0; l; l = l->next) {
        old[m++] = (int64_t)l->mark;
    }
    clear_marks();
    gc.young = 0;
    mark_range(vm.roots, MISER_ROOT_COUNT);
    mark(vm.safepoint);
    mark_range(vm.callbacks, vm.callback_count);
    for (t = vm.threads; t; t = t->next) {
        if (t->state != THREAD_EXITED) {
            mark_thread(t);
        }
    }
    for (i = 0; i < vm.image.cards_count; i++) {
        const char *card = vm.image.base + (i << CARD_SHIFT);

        if (vm.image.cards[i] || stored(card) || stored(card + 128) || stored(card + 256) ||
            stored(card + 384)) {
            scan_card(i);
        }
    }
    drain();
    process_ephemerons();
    for (k = 0; k < 2; k++) {
        for (p = k ? gc.weak_vectors : gc.weak_pointers; p; p = next) {
            next = chained_next(p);
            p[1] = 0;
        }
    }
    gc.weak_pointers = gc.weak_vectors = 0;
    n = 0;
    for (c = vm.heap.chunks; c; c = c->next) {
        for (i = 0; i < c->nblocks; i++, n++) {
            if (!(c->free >> i & 1)) {
                struct block *b = chunk_block(c, (unsigned)i);
                char *from = (char *)(full_marks.marks + full_marks.blocks * (GRANULES_PER_BLOCK / 64)) +
                             n * (GRANULES_PER_BLOCK / 8 + LINES_PER_BLOCK);

                memcpy(full_marks.marks + n * (GRANULES_PER_BLOCK / 64), b->marks, GRANULES_PER_BLOCK / 8);
                memcpy(b->marks, from, GRANULES_PER_BLOCK / 8);
                memcpy(b->lines, from + GRANULES_PER_BLOCK / 8, LINES_PER_BLOCK);
            }
        }
    }
    for (l = vm.heap.large, m = 0; l; l = l->next, m++) {
        l->pad = l->mark;
        l->mark = (uint64_t)old[m];
    }
    free(old);
    gc.young = 1;
    gc.live = live;
}

/* All that a full collection marks must be marked now. */
static void verify_young(void)
{
    struct chunk *c;
    struct large *l;
    size_t n = 0, i, k;

    for (c = vm.heap.chunks; c; c = c->next) {
        for (i = 0; i < c->nblocks; i++, n++) {
            for (k = 0; !(c->free >> i & 1) && k < GRANULES_PER_BLOCK / 64; k++) {
                if (full_marks.marks[n * (GRANULES_PER_BLOCK / 64) + k] & ~chunk_block(c, (unsigned)i)->marks[k]) {
                    vm_fatal("a young collection missed a live object");
                }
            }
        }
    }
    for (l = vm.heap.large; l; l = l->next) {
        if (l->pad && !l->mark) {
            vm_fatal("a young collection missed a live large object");
        }
    }
    free(full_marks.marks);
    full_marks.marks = 0;
}

/* Settings that ask for more than the automatic threshold are ignored
 * where the heap could then fill more than half of the machine's memory. */
static void set_threshold(void)
{
    size_t live = vm.heap.live, room = vm.heap.memory / 2, floor = 0;
    size_t automatic = live / 2 * (vm.heap.scale ? vm.heap.scale : 1), target;
    struct thread *t;

    /* Threads that run at once share the time between two collections. */
    for (t = vm.threads; t; t = t->next) {
        floor += t->state == THREAD_RUNNING || t->state == THREAD_STOPPED ? GC_MIN_THRESHOLD : 0;
    }
    if (floor < GC_MIN_THRESHOLD) {
        floor = GC_MIN_THRESHOLD;
    } else if (floor > MAX_FLOOR) {
        floor = MAX_FLOOR;
    }
    if (automatic < floor) {
        automatic = floor;
    }
    target = vm.heap.percent ? live / 100 * vm.heap.percent : automatic;
    if (target < vm.heap.minimum) {
        target = vm.heap.minimum;
    }
    if (target > automatic) {
        room = room > live ? room - live : 0;
        if (target > room) {
            target = room > automatic ? room : automatic;
        }
    }
    /* The heap may grow as far as without young collections. When less
     * than one's allocation is left of that, all objects are due. */
    vm.heap.young = 0;
    if (vm.heap.fixed_threshold || vm.heap.stress) {
        vm.heap.young = vm.heap.young_divisor && vm.heap.collections % 8;
        target = vm.heap.fixed_threshold ? vm.heap.fixed_threshold : target;
    } else if (vm.heap.young_divisor) {
        size_t old = vm.heap.old_live, share, left;

        target = target / (live ? live : 1) > 1000 ? target
                 : (size_t)((double)target / (double)(live ? live : 1) * (double)old);
        target = target < floor ? floor : target;
        share = target / vm.heap.young_divisor;
        share = share < floor ? floor : share;
        share = share < vm.heap.minimum ? vm.heap.minimum : share;
        left = old + target > live ? old + target - live : 0;
        if (left >= share + share / 2) {
            vm.heap.young = 1;
            target = share;
        } else {
            target = left < floor ? floor : left;
        }
    }
    vm.heap.threshold = target;
}

/* The caller holds the world lock, or there is no other thread yet. */
void gc_set_policy(size_t minimum, unsigned percent)
{
    vm.heap.minimum = minimum > GC_MIN_THRESHOLD ? minimum : GC_MIN_THRESHOLD;
    vm.heap.percent = percent;
    set_threshold();
}

static void collect(struct thread *th, int trim)
{
    struct thread *t;
    int64_t start = os_real_time(), now, cycle, elapsed;
    size_t allocated = vm.heap.allocated, before = vm.heap.live + vm.heap.allocated;
    size_t threshold = vm.heap.threshold, warm;
    int died, trim_pages;

    for (t = vm.threads; t; t = t->next) {
        heap_reset_regions(t);
    }
    if (vm.heap.verify) {
        verify_cards();
    }
    gc.young = vm.heap.young && !gc.image_marks && !trim;
    gc.dirty = 0;
    gc.live = gc.young ? vm.heap.live : 0;
    if (gc.young) {
        if (vm.heap.verify) {
            verify_old();
        }
        scan_old();
    } else {
        clear_marks();
    }

    /* Mark from the roots and, unless tracing the image, its dirty cards. */
    mark_range(vm.roots, MISER_ROOT_COUNT);
    mark(vm.safepoint);
    mark_range(vm.callbacks, vm.callback_count);
    for (t = vm.threads; t; t = t->next) {
        if (t->state != THREAD_EXITED) {
            mark_thread(t);
        }
    }
    if (!gc.image_marks) {
        scan_cards();
    }
    gc.times[0] = os_real_time();
    drain();

    /* An ephemeron can keep another weak entry's key alive. Finish
     * tracing all such chains before clearing any weak references. */
    process_ephemerons();
    died = clear_weak();
#ifdef MISER_JIT
    jit_sweep(0, gc.live);
#endif
    if (gc.image_marks) {
        scan_cards();
    }
    if (gc.young && vm.heap.verify) {
        verify_young();
    }
    clear_card_table();
    gc.times[1] = os_real_time();
    /* The thread that collects runs Lisp, so it soon reaches a safepoint,
     * where it runs the finalizers of the objects that died. */
    if (died && finalizers_handled()) {
        atomic_fetch_or(&th->pending, PENDING_FINALIZERS);
    }

    /* A steady heap can reuse its holes, and the blocks that it fills before
     * the next collection. Explicit collections, including the idle REPL's,
     * still give unused pages back immediately. */
    trim_pages = trim || gc.live < vm.heap.live - vm.heap.live / 4;
    vm.heap.live = gc.live;
    if (gc.young) {
        vm.heap.young_collections++;
    } else {
        vm.heap.old_live = gc.live;
    }
    set_threshold();
    warm = trim ? 0 : vm.heap.threshold / BLOCK_BYTES;
    warm = warm < WARM_BLOCKS ? WARM_BLOCKS : warm > MAX_WARM_BLOCKS ? MAX_WARM_BLOCKS : warm;
    sweep(warm, trim_pages);
    gc.times[2] = os_real_time();
    vm.heap.total_allocated += vm.heap.allocated;
    vm.heap.allocated = 0;
    vm.heap.collections++;
    if (gc.capacity > 4096) {
        free(gc.stack);
        gc.stack = 0;
        gc.capacity = 0;
    }
    for (t = vm.threads; t; t = t->next) {
        if (t->state != THREAD_EXITED) {
            stack_trim(&t->regs, t->sp);
            stack_trim(&t->binds, t->bsp);
            stack_trim(&t->ctl, t->csp);
#ifdef MISER_JIT
            jit_clear_stack(t);
#endif
        }
    }
    now = os_real_time();
    elapsed = now - start;
    cycle = now - vm.heap.last_gc;
    vm.heap.gc_time += elapsed;
    if (allocated < threshold || gc.live <= GC_MIN_THRESHOLD || vm.heap.scale == 0) {
        vm.heap.scale = 1;
    } else if (vm.heap.last_gc && elapsed * 12 > cycle && vm.heap.scale < 2) {
        vm.heap.scale++;
    } else if (vm.heap.last_gc && elapsed * 25 < cycle && vm.heap.scale > 1) {
        vm.heap.scale--;
    }
    vm.heap.last_gc = now;
    set_threshold();
    if (vm.heap.verbose) {
        fprintf(stderr, "; GC %lu: %.3f ms, %zu KB allocated, %zu KB freed, %zu KB live, heap %zu KB\n",
                vm.heap.collections, (double)elapsed / 1000.0, allocated / 1024,
                (before > gc.live ? before - gc.live : 0) / 1024, gc.live / 1024,
                heap_committed() / 1024);
        fprintf(stderr, ";   %s: roots %lld, mark %lld, sweep %lld us, %zu dirty cards\n",
                gc.young ? "young" : "all", (long long)(gc.times[0] - start),
                (long long)(gc.times[1] - gc.times[0]), (long long)(gc.times[2] - gc.times[1]),
                gc.dirty);
    }
}

void gc_collect(struct thread *th)
{
    NOT_NATIVE(th, "collection");
    collect(th, 0);
}

void gc_collect_all(struct thread *th, int full)
{
    size_t words = vm.image.span / WORD_BYTES;

    NOT_NATIVE(th, "collection");
    world_lock();
    stop_world(th);
    /* Without memory for the bitmap, the collection is an ordinary one. */
    gc.image_marks = full && words ? calloc((words + 63) / 64, sizeof *gc.image_marks) : 0;
    collect(th, 1);
    free(gc.image_marks);
    gc.image_marks = 0;
    start_world();
    world_unlock();
}

int gc_weaken_from_roots(struct thread *th, value initial)
{
    size_t words = vm.image.span / WORD_BYTES;
    size_t bytes = (words + 63) / 64 * sizeof *gc.image_marks;
    struct large *l;
    value *p, *next;
    size_t i;

    world_lock();
    stop_world(th);
    gc.image_marks = words ? calloc(1, bytes) : 0;
    if (words && !gc.image_marks) {
        start_world();
        world_unlock();
        return -1;
    }
    /* Mark as a full collection does, from the roots alone, and clear
     * what weak vectors hold of the rest. Sweeping after that would free
     * what only the threads refer to, so the marks, those of large
     * objects too, which only a sweep clears otherwise, start again for
     * an ordinary full collection. */
    clear_marks();
    for (i = 0; i < MISER_ROOT_COUNT; i++) {
        if (i != MISER_ROOT_INITIAL_FUNCTION) {
            mark(vm.roots[i]);
        }
    }
    mark(initial);
    drain();
    process_ephemerons();
    for (p = gc.weak_vectors; p; p = next) {
        next = chained_next(p);
        weak_clear(p, gc_is_live);
    }
    for (p = gc.weak_pointers; p; p = next) {
        next = chained_next(p);
        p[MISER_WEAK_POINTER_LINK] = 0;
    }
    gc.weak_pointers = gc.weak_vectors = 0;
    for (l = vm.heap.large; l; l = l->next) {
        l->mark = 0;
    }
    if (gc.image_marks) {
        memset(gc.image_marks, 0, bytes);
    }
    collect(th, 1);
    free(gc.image_marks);
    gc.image_marks = 0;
    start_world();
    world_unlock();
    return 0;
}
