/* gc.c -- The collector: precise, non-moving, mark-region.
 *
 * A collection marks every object reachable from the roots and the
 * dirty cards of the image, marking each object's bit and the lines it
 * covers. It then processes ephemerons and sweeps. Unmarked lines
 * become holes, excess empty blocks and trimmed pages go back to the
 * system, and unmarked large objects are freed. Mark state lives in the
 * block headers. Only a full collection traces image objects, marking
 * them in a separate bitmap. Other collections treat all image objects
 * as live.
 */

#include <stdio.h>
#include <stdlib.h>

#include "miser.h"

#define WARM_BLOCKS 4         /* unused blocks kept committed on a trim: 128 KB */
#define MAX_WARM_BLOCKS 64    /* unused blocks kept committed between cycles: 2 MB */
#define POISON 0x5A           /* fills free lines in debug modes; leaves MISER_FLAG_LARGE clear */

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

/* The weakness of a weak vector header, or 0 if its kind is not a weak one. */
static unsigned weakness(value h)
{
    unsigned kind = header_weakness(h);

    return kind >= MISER_WEAKNESS_ELEMENT && kind <= MISER_WEAKNESS_KEY_OR_VALUE ? kind : 0;
}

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
    s->tail_start = s->weak_end = s->tail_end = l->fixed;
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
            if (l->tail_kind == MISER_SLOT_WEAK) {
                unsigned kind = weakness(h);

                if (kind == MISER_WEAKNESS_ELEMENT) {
                    s->weak_end = s->tail_end;
                } else if (kind) {
                    s->weak_end = s->tail_end - (s->tail_end - s->tail_start) % 2;
                }
            }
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
    int weakening;            /* true during gc_weaken_from_roots pass */
    int young;                /* what is marked is old and stays */
    int weak_dx;              /* a weak object refers to a DX stack */
} gc;

/* Ephemeron pairs waiting for an unmarked key or value to become live. */
static struct {
    struct waiter {
        value *half;          /* the object that the pair waits for */
        const value *other;   /* the word of the half to mark then */
        size_t next;          /* the next waiter in its bucket, plus 1 */
    } *waiters;
    size_t count, capacity;
    size_t *buckets;          /* the first waiter of each, plus 1 */
    unsigned bits;            /* the number of buckets is 2^bits */
    int overflow;             /* fall back to weak_trace if allocation fails */
} waiting;

void gc_free(void)
{
    free(gc.stack);
    free(gc.image_marks);
    free(waiting.waiters);
    free(waiting.buckets);
    memset(&gc, 0, sizeof gc);
    memset(&waiting, 0, sizeof waiting);
}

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

static int marked(const struct block *b, const void *p)
{
    size_t g = granule(b, p);

    return b->marks[g / 64] >> (g % 64) & 1;
}

int gc_is_live(value v)
{
    value *p;

    if (!is_pointer(v)) {
        return 1;
    }
    p = object_address(v);
    if (in_image(p)) {
        return !gc.image_marks || image_marked(p);
    }
    if (in_dx_arena(p)) {
        const struct dx_slot *slot = dx_slot_of(p);

        if (gc.weakening) {
            return 0;
        }
        if (slot->thread) {
            return (uintptr_t)p < (uintptr_t)slot->thread->dxp;
        }
        if (slot->fiber) {
            return (uintptr_t)p < (uintptr_t)slot->fiber->context.dxp &&
                   gc_is_live(slot->fiber->object);
        }
        return 0;
    }
    if (!is_cons(v) && (p[0] & HEADER_FLAG(MISER_FLAG_LARGE))) {
        return ((struct large *)p - 1)->mark != 0;
    }
    return marked(block_of(p), p);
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

static int needs_scan(const value *p, const struct shape *s)
{
    return s->tagged || s->weak || s->tail_start < s->tail_end ||
           header_widetag(p[0]) == MISER_WIDETAG_STACK || waiting.count;
}

/* Mark the object v refers to, if it is in the heap, or in the image in
 * a full collection, and unmarked, and push it if it needs scanning. DX
 * stack objects are scanned by trace_dx; a live pointer into a suspended
 * fiber's DX stack marks that fiber so its stacks stay alive. Stale popped
 * or retired DX pointers are ignored. Return 1 if this marked an object. */
static int mark(value v)
{
    value *p;
    struct block *b;
    struct shape s;
    size_t g, line, last_line;

    if (!is_pointer(v)) {
        return 0;
    }
    p = object_address(v);
    if (in_image(p)) {
        if (!gc.image_marks || image_marked(p)) {
            return 0;
        }
        g = image_offset(p) / WORD_BYTES;
        gc.image_marks[g / 64] |= (uint64_t)1 << (g % 64);
        if (is_cons(v)) {
            push(v);
        } else {
            object_shape(p, &s);
            if (needs_scan(p, &s)) {
                push(v);
            }
        }
        return 1;
    }
    if (in_dx_arena(p)) {
        if (!gc.weakening) {
            const struct dx_slot *slot = dx_slot_of(p);

            if (slot->fiber && (uintptr_t)p < (uintptr_t)slot->fiber->context.dxp) {
                return mark(slot->fiber->object);
            }
        }
        return 0;
    }
    if (is_cons(v)) {
        b = block_of(p);
        g = granule(b, p);
        if (b->marks[g / 64] >> (g % 64) & 1) {
            return 0;
        }
        b->marks[g / 64] |= (uint64_t)1 << (g % 64);
        b->lines[g / (LINE_BYTES / WORD_BYTES)] = 1;
        gc.live += 2 * WORD_BYTES;
        push(v);
        return 1;
    }
    if (p[0] & HEADER_FLAG(MISER_FLAG_LARGE)) {
        struct large *l = (struct large *)p - 1;

        if (l->mark) {
            return 0;
        }
        l->mark = 1;
        gc.live += l->bytes;
        object_shape(p, &s);
        if (needs_scan(p, &s)) {
            push(v);
        }
        return 1;
    }
    b = block_of(p);
    g = granule(b, p);
    if (b->marks[g / 64] >> (g % 64) & 1) {
        return 0;
    }
    b->marks[g / 64] |= (uint64_t)1 << (g % 64);
    object_shape(p, &s);
    line = g / (LINE_BYTES / WORD_BYTES);
    last_line = (g + s.words - 1) / (LINE_BYTES / WORD_BYTES);
    memset(b->lines + line, 1, last_line - line + 1);
    gc.live += s.words * WORD_BYTES;
    if (needs_scan(p, &s)) {
        push(v);
    }
    return 1;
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

/* Whether word i of an object of shape s is weak. */
static int weak_word(const struct shape *s, size_t i)
{
    return (i < 32 && (s->weak >> i & 1)) || (i >= s->tail_start && i < s->weak_end);
}

int strong_word(const struct shape *s, size_t i)
{
    return (i < 32 && (s->tagged >> i & 1)) || (i >= s->weak_end && i < s->tail_end);
}

static void trace_range(const value *p, size_t n, int (*keep)(value))
{
    size_t i;

    for (i = 0; i < n; i++) {
        keep(p[i]);
    }
}

/* Walk an active DX stack object by object. A word with widetag 0
 * introduces a cons (info == 0 -> 1 cons) or a run of info conses; any
 * other word is an ordinary object header. Strings promoted to indirect
 * keep their original ASCII-sized slot on the DX stack. */
static void trace_dx(const struct stack *dx, const value *dxp, int (*keep)(value))
{
    const value *p = dx->base;

    while (p < dxp) {
        value h = p[0];
        unsigned w = header_widetag(h);

        if (w == 0) {
            size_t n = (size_t)header_info(h);
            size_t words = (n ? n : 1) * 2;

            trace_range(p + 1, words, keep);
            p += 1 + words;
        } else {
            struct shape s;
            uint32_t mask;
            size_t i, step;

            object_shape(p, &s);
            for (mask = s.tagged >> 1, i = 1; mask; i++, mask >>= 1) {
                if (mask & 1) {
                    keep(p[i]);
                }
            }
            for (i = s.weak_end; i < s.tail_end; i++) {
                keep(p[i]);
            }
            step = w == MISER_WIDETAG_STRING && (h & HEADER_FLAG(MISER_FLAG_INDIRECT))
                       ? layout_words(MISER_WIDETAG_STRING, header_info(h))
                       : s.words;
            p += step;
        }
    }
}

/* Trace a MISER_WIDETAG_STACK object's entry function and parked stacks. */
static void trace_stack(const value *p, int (*keep)(value))
{
    const struct fiber *f = (const struct fiber *)(uintptr_t)p[MISER_STACK_CONTEXT];

    if (f) {
        int st = fiber_meta_state(atomic_load_explicit(&f->meta, memory_order_relaxed));

        if (st == MISER_STACK_STATE_NEW) {
            keep(f->fn);
        } else if (st == MISER_STACK_STATE_SUSPENDED) {
            trace_range(f->context.regs.base,
                        (size_t)(f->context.sp - f->context.regs.base), keep);
            trace_range(f->context.binds.base,
                        (size_t)(f->context.bsp - f->context.binds.base), keep);
            trace_range(f->context.ctl.base,
                        (size_t)(f->context.csp - f->context.ctl.base), keep);
            trace_dx(&f->context.dx, f->context.dxp, keep);
            keep(f->fn);
        }
    }
}

/* Chain weak objects for the weak phases and trace parked fiber stacks. */
static void scan_special(value *p)
{
    unsigned w = header_widetag(p[0]);

    if (w < MISER_WIDETAG_WEAK_POINTER) {
        return;
    }
    if (w == MISER_WIDETAG_WEAK_POINTER) {
        chain(p, &gc.weak_pointers);
    } else if (w == MISER_WIDETAG_WEAK_VECTOR && weakness(p[0])) {
        chain(p, &gc.weak_vectors);
    } else if (w == MISER_WIDETAG_STACK && !gc.weakening) {
        trace_stack(p, mark);
    }
}

static void scan(value v)
{
    value *p = object_address(v);
    struct shape s;
    uint32_t mask;
    size_t i;

    if (is_cons(v)) {
        mark(p[1]);
        mark(p[0]);
        return;
    }
    object_shape(p, &s);
    scan_special(p);
    for (mask = s.tagged >> 1, i = 1; mask; i++, mask >>= 1) {
        if (mask & 1) {
            mark(p[i]);
        }
    }
    for (i = s.weak_end; i < s.tail_end; i++) {
        mark(p[i]);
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
            size_t from = p < lo ? (size_t)(lo - p) : 1;
            size_t to, i;
            int dead = gc.image_marks && !image_marked(p);
            int obj_refs = 0;

            if (!object_shape_within(p, end, &s)) {
                vm_fatal("malformed image: an object does not fit in the image");
            }
            to = p + s.words > hi ? (size_t)(hi - p) : s.words;
            if (from < 32) {
                uint32_t mask = (s.tagged | s.weak) >> from;

                for (i = from; mask && i < to; i++, mask >>= 1) {
                    if ((mask & 1) && heap_pointer(p[i])) {
                        obj_refs |= card_word(&p[i], (s.tagged >> i) & 1, dead);
                    }
                }
            }
            i = from > s.tail_start ? from : s.tail_start;
            for (; i < to && i < s.weak_end; i++) {
                if (heap_pointer(p[i])) {
                    obj_refs |= card_word(&p[i], 0, dead);
                }
            }
            for (; i < to && i < s.tail_end; i++) {
                if (heap_pointer(p[i])) {
                    obj_refs |= card_word(&p[i], 1, dead);
                }
            }
            if (obj_refs && !gc.image_marks) {
                scan_special(p);
            }
            refs |= obj_refs;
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
        scan_special(p);
    }
    for (; i < to && (i < 32 || i < s.tail_end); i++) {
        if (strong_word(&s, i)) {
            mark(p[i]);
        }
    }
}

#define LINE_WORDS (LINE_BYTES / WORD_BYTES)

/* Scan the old objects on line j of the block, which has some. */
static void scan_line(struct block *b, unsigned j)
{
    value *lo = (value *)b + j * LINE_WORDS, *p = lo;

    /* An object may start on an earlier line. */
    if (b->kind == BLOCK_OBJECTS && b->lines[j - 1] && !marked(b, p)) {
        while (!marked(b, p)) {
            p--;
        }
        if (p + object_words(p) > lo) {
            scan_part(p, lo, lo + LINE_WORDS);
        }
    }
    for (p = lo; p < lo + LINE_WORDS; p++) {
        if (!marked(b, p)) {
            continue;
        }
        if (b->kind == BLOCK_CONSES) {
            mark(p[1]);
            mark(p[0]);
        } else {
            scan_part(p, lo, lo + LINE_WORDS);
        }
    }
}

/* Mark what the old objects refer to that were stored into since the last
 * collection. */
static void scan_old(void)
{
    struct chunk *c;
    struct large *l;
    unsigned i, j, k;

    for (c = vm.heap.chunks; c; c = c->next) {
        for (i = 0; i < c->nblocks; i++) {
            struct block *b = (struct block *)(c->base + (size_t)i * BLOCK_BYTES);
            const atomic_uchar *cards = &card_table[card_index(b)];

            for (j = 0; !(c->free >> i & 1) && j < LINES_PER_BLOCK; j += 8) {
                uint64_t eight;

                memcpy(&eight, (const void *)(cards + j), 8);
                for (k = j; eight && k < j + 8; k++) {
                    if (b->lines[k] && stored((value *)b + k * LINE_WORDS)) {
                        scan_line(b, k);
                    }
                }
            }
        }
    }
    for (l = vm.heap.large; l; l = l->next) {
        value *p = (value *)(l + 1), *end = (value *)((char *)l + l->bytes);
        value *lo = (value *)l;

        for (; l->mark && lo < end; lo += LINE_WORDS) {
            if (stored(lo)) {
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
    const struct fiber *f;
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
    for (f = vm.fibers; f; f = f->next) {
        clear_cards((char *)f->context.dx.base,
                    (size_t)(f->context.dxp - f->context.dx.base) * WORD_BYTES);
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
    unsigned kind = weakness(p[0]);
    size_t n = header_length(p[0]);
    value *e = p + MISER_WEAK_VECTOR_FIXED_WORDS;
    size_t i;
    int again = 0;

    for (i = 0; kind > MISER_WEAKNESS_ELEMENT && kind != MISER_WEAKNESS_KEY_AND_VALUE && i + 1 < n;
         i += 2) {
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
static size_t wait_bucket(const value *half)
{
    return (size_t)(((uint64_t)(uintptr_t)half >> 3) * UINT64_C(0x9E3779B97F4A7C15) >>
                    (64 - waiting.bits));
}

static int wait_rehash(unsigned bits)
{
    size_t *buckets;
    size_t i;

    if (bits >= sizeof(size_t) * 8 || !(buckets = calloc((size_t)1 << bits, sizeof *buckets))) {
        waiting.overflow = 1;
        return -1;
    }
    free(waiting.buckets);
    waiting.bits = bits;
    waiting.buckets = buckets;
    for (i = 0; i < waiting.count; i++) {
        size_t b = wait_bucket(waiting.waiters[i].half);

        waiting.waiters[i].next = waiting.buckets[b];
        waiting.buckets[b] = i + 1;
    }
    return 0;
}

/* Make the pair whose half is the word other wait for the object that
 * the word half refers to. */
static int wait_for(value half, const value *other)
{
    value *target;
    size_t b;

    if (waiting.overflow) {
        return -1;
    }
    target = object_address(half);
    if (in_dx_arena(target)) {
        const struct dx_slot *slot = dx_slot_of(target);

        if (gc.weakening || !slot->fiber ||
            (uintptr_t)target >= (uintptr_t)slot->fiber->context.dxp) {
            return 0;
        }
        target = object_address(slot->fiber->object);
    }
    if (waiting.count == waiting.capacity) {
        size_t n = waiting.capacity ? 2 * waiting.capacity : 256;
        struct waiter *w = n > waiting.capacity ? realloc(waiting.waiters, n * sizeof *w) : 0;

        if (!w) {
            waiting.overflow = 1;
            return -1;
        }
        waiting.waiters = w;
        waiting.capacity = n;
    }
    if ((!waiting.buckets || waiting.count >= (size_t)1 << (waiting.bits - 1)) &&
        wait_rehash(waiting.buckets ? waiting.bits + 1 : 9) != 0) {
        return -1;
    }
    b = wait_bucket(target);
    waiting.waiters[waiting.count].half = target;
    waiting.waiters[waiting.count].other = other;
    waiting.waiters[waiting.count].next = waiting.buckets[b];
    waiting.buckets[b] = ++waiting.count;
    return 0;
}

/* Mark the other halves of the pairs that wait for the object at p. */
static void wake(const value *p, int (*keep)(value))
{
    size_t i;

    for (i = waiting.buckets[wait_bucket(p)]; i; i = waiting.waiters[i - 1].next) {
        if (waiting.waiters[i - 1].half == p) {
            keep(*waiting.waiters[i - 1].other);
        }
    }
}

static void waiting_free(void)
{
    free(waiting.waiters);
    free(waiting.buckets);
    memset(&waiting, 0, sizeof waiting);
}

/* Mark the other half of each pair of the weak vector at p that is known
 * to survive, and make each pair that may yet survive waiting. */
static int trace_pairs(const value *p, int (*live)(value), int (*keep)(value))
{
    unsigned kind = weakness(p[0]);
    size_t n = header_length(p[0]);
    const value *e = p + MISER_WEAK_VECTOR_FIXED_WORDS;
    size_t i;

    for (i = 0; kind > MISER_WEAKNESS_ELEMENT && kind != MISER_WEAKNESS_KEY_AND_VALUE && i + 1 < n;
         i += 2) {
        int key = live(e[i]);
        int val = live(e[i + 1]);

        if (key != val) {
            if (pair_survives(kind, key, val)) {
                keep(key ? e[i + 1] : e[i]);
            }
        } else if (!key) {
            if ((kind != MISER_WEAKNESS_VALUE && wait_for(e[i], &e[i + 1]) != 0) ||
                (kind != MISER_WEAKNESS_KEY && wait_for(e[i + 1], &e[i]) != 0)) {
                return -1;
            }
        }
    }
    return 0;
}

static void process_ephemerons(void)
{
    value *done = 0;
    int overflow;

    for (;;) {
        value *first = gc.weak_vectors, *p;

        for (p = first; p != done; p = chained_next(p)) {
            trace_pairs(p, gc_is_live, mark);
        }
        done = first;
        while (gc.depth > 0) {
            value v = gc.stack[--gc.depth];

            if (waiting.count) {
                wake(object_address(v), mark);
            }
            scan(v);
        }
        if (gc.weak_vectors == done) {
            break;
        }
    }
    overflow = waiting.overflow;
    waiting_free();
    while (overflow) {
        value *p;
        int again = 0;

        for (p = gc.weak_vectors; p; p = chained_next(p)) {
            again |= weak_trace(p, gc_is_live, mark);
        }
        drain();
        if (!again) {
            break;
        }
    }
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
    kind = weakness(p[0]);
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

/* gc_is_live for what a weak object refers to. An object on a DX stack can
 * die without a store into the weak object, so only a full collection, which
 * looks at all of them, may follow. */
static int weak_is_live(value v)
{
    gc.weak_dx |= is_pointer(v) && in_dx_arena(object_address(v));
    return gc_is_live(v);
}

/* Phase 4: clear what died, and return 1 if a weak pointer's object
 * died. */
static int clear_weak(void)
{
    value *lists[2];
    value *p, *next;
    int k, died = 0;

    gc.weak_dx = 0;
    lists[0] = gc.weak_pointers;
    lists[1] = gc.weak_vectors;
    for (k = 0; k < 2; k++) {
        for (p = lists[k]; p; p = next) {
            next = chained_next(p);
            died |= weak_clear(p, weak_is_live);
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
    const value *p = object_address(v);

    return is_headered(v) && header_widetag(p[0]) == MISER_WIDETAG_SIMPLE_VECTOR &&
           header_info(p[0]) > MISER_TRAP_FINALIZERS_PENDING &&
           p[1 + MISER_TRAP_FINALIZERS_PENDING] != vm.nil;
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
            }
        }
    }
}

/* Make block i of c unused. Keep up to warm_limit blocks committed; the
 * sweep releases the others together once it knows whether the chunk
 * itself survives. Return bit i if the block should be decommitted. */
static uint64_t release_block(struct chunk *c, unsigned i, size_t page, size_t warm_limit,
                              int poison)
{
    struct block *b = chunk_block(c, i);
    uint64_t bit = (uint64_t)1 << i;

    c->free |= bit;
    if (page > BLOCK_BYTES || (vm.heap.warm_blocks < warm_limit && !b->released)) {
        if (poison) {
            memset((char *)b + sizeof *b, POISON, BLOCK_BYTES - sizeof *b);
        }
        c->warm |= bit;
        vm.heap.warm_blocks++;
        return 0;
    }
    return bit;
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

static void sweep(int trim)
{
    struct chunk **link = &vm.heap.chunks;
    struct large **next = &vm.heap.large;
    size_t page = os_page_size();
    size_t next_target = gc.live / 2 > GC_MIN_THRESHOLD ? gc.live / 2 : GC_MIN_THRESHOLD;
    size_t warm_limit = trim ? WARM_BLOCKS : next_target / BLOCK_BYTES;
    int poison = vm.heap.stress || vm.heap.fixed_threshold;

    if (warm_limit > MAX_WARM_BLOCKS) {
        warm_limit = MAX_WARM_BLOCKS;
    }
    vm.heap.partial[BLOCK_OBJECTS] = vm.heap.partial[BLOCK_CONSES] = 0;
    vm.heap.small_partial = 0;
    while (*link) {
        struct chunk *c = *link;
        uint64_t all = c->nblocks == 64 ? ~(uint64_t)0 : ((uint64_t)1 << c->nblocks) - 1;
        uint64_t decommit = 0;
        unsigned i, j;

        for (i = 0; i < c->nblocks; i++) {
            struct block *b = chunk_block(c, i);
            uint64_t bit = (uint64_t)1 << i;
            unsigned free_lines = 0;

            if (c->free & bit) {
                if ((c->warm & bit) && page <= BLOCK_BYTES && vm.heap.warm_blocks > warm_limit) {
                    c->warm &= ~bit;
                    vm.heap.warm_blocks--;
                    decommit |= bit;
                }
                continue;
            }
            for (j = FIRST_LINE; j < LINES_PER_BLOCK; j++) {
                free_lines += !b->lines[j];
            }
            if (free_lines == LINES_PER_BLOCK - FIRST_LINE) {
                decommit |= release_block(c, i, page, warm_limit, poison);
                continue;
            }
            if (free_lines) {
                b->next = vm.heap.partial[b->kind];
                vm.heap.partial[b->kind] = b;
                if (trim || poison) {
                    release_pages(b, page, trim, poison);
                }
            }
        }
        if (page > BLOCK_BYTES) {
            unsigned span = (unsigned)(page / BLOCK_BYTES);
            uint64_t mask = span >= 64 ? ~(uint64_t)0 : ((uint64_t)1 << span) - 1;

            for (i = 0; i + span <= c->nblocks && vm.heap.warm_blocks > warm_limit; i += span) {
                uint64_t group = mask << i;

                if ((c->warm & group) == group) {
                    c->warm &= ~group;
                    vm.heap.warm_blocks -= span;
                    decommit |= group;
                }
            }
        }
        if (c->free == all &&
            (trim || !c->warm || (page > BLOCK_BYTES && vm.heap.warm_blocks > warm_limit))) {
            for (i = 0; i < c->nblocks; i++) {
                vm.heap.warm_blocks -= c->warm >> i & 1;
            }
            *link = c->next;
            os_release(c->base, c->bytes);
            free(c);
        } else {
            decommit_runs(c->base, BLOCK_BYTES, decommit);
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

static void trace_thread_roots(const struct thread *t, int (*keep)(value))
{
    trace_range(t->regs.base, (size_t)(t->sp - t->regs.base), keep);
    trace_range(t->binds.base, (size_t)(t->bsp - t->binds.base), keep);
    trace_range(t->ctl.base, (size_t)(t->csp - t->ctl.base), keep);
    trace_dx(&t->dx, t->dxp, keep);
    keep(t->acc);
    keep(atomic_load_explicit(&t->fn, memory_order_relaxed));
    if (t->mv_count > 1) {
        trace_range(t->mv_buf, t->mv_count - 1, keep);
    }
    trace_range(t->handles, t->nhandles, keep);
    if (t->fiber) {
        keep(t->fiber->object);
    }
    if (t->main_fiber && t->main_fiber != t->fiber) {
        keep(t->main_fiber->object);
    }
    if (vm.tls_count) {
        trace_range(t->tls + 1, vm.tls_count, keep);
    }
}

static void trace_vm_roots(int (*keep)(value))
{
    const struct thread *t;

    trace_range(vm.roots, MISER_ROOT_COUNT, keep);
    keep(vm.safepoint);
    trace_range(vm.callbacks, vm.callback_count, keep);
    for (t = vm.threads; t; t = t->next) {
        if (t->state != THREAD_EXITED) {
            trace_thread_roots(t, keep);
        }
    }
}

/* Whether a thread has stored into the DX stack of the parked fiber f since
 * the last collection. */
static int stored_dx(const struct fiber *f)
{
    const value *p = f->context.dx.base;

    for (; p < f->context.dxp; p += LINE_WORDS) {
        if (stored(p)) {
            return 1;
        }
    }
    return 0;
}

/* A switch stores into a parked stack without marking a card, so a young
 * collection traces those of the old fibers that have parked since the last
 * collection. The others hold nothing young, unless another fiber has
 * stored it into an object on their DX stack. */
static void trace_fibers(int (*keep)(value))
{
    const struct fiber *f;

    for (f = vm.fibers; f; f = f->next) {
        if ((!f->settled || stored_dx(f)) && gc_is_live(f->object)) {
            trace_stack(obj(f->object), keep);
        }
    }
}

/* Reclaim dead and unreachable parked fibers under stop-the-world, and trim
 * and clear live parked stacks. Runs after weak clearing and before sweep(). */
static void sweep_fibers(void)
{
    struct fiber *f = vm.fibers, *next;
    struct thread *t;

    while (f) {
        int st = fiber_meta_state(atomic_load_explicit(&f->meta, memory_order_relaxed));
        int live = gc_is_live(f->object);

        next = f->next;
        if (st == MISER_STACK_STATE_DEAD || (!live && st != MISER_STACK_STATE_RUNNING)) {
            for (t = vm.threads; t; t = t->next) {
                struct fiber *u;

                for (u = t->fiber; u && !u->main; u = u->caller) {
                    if (u->caller == f) {
                        u->caller = f->caller;
                        fiber_recompute_holds(t);
                        break;
                    }
                }
            }
            if (st == MISER_STACK_STATE_DEAD && live) {
                word_store(&obj(f->object)[MISER_STACK_CONTEXT], 0);
            }
            if (st == MISER_STACK_STATE_SUSPENDED) {
                context_free_locked(&f->context);
            } else {
                free(f->context.read_deadlines);
            }
            fiber_update_charge_locked(f, 0);
            if (f->prev) {
                f->prev->next = f->next;
            } else {
                vm.fibers = f->next;
            }
            if (f->next) {
                f->next->prev = f->prev;
            }
            free(f);
        } else if (st == MISER_STACK_STATE_SUSPENDED && !f->settled) {
            value *high = stack_high_water(&f->context.regs, f->context.fp, f->context.sp);

            stack_trim(&f->context.regs, high);
            stack_trim(&f->context.binds, f->context.bsp);
            stack_trim(&f->context.ctl, f->context.csp);
            stack_trim(&f->context.dx, f->context.dxp);
            if (!f->main) {
                fiber_update_charge_locked(f, fiber_charge_bytes(f));
            }
#ifdef MISER_JIT
            jit_clear_context(&f->context, high);
#endif
            f->settled = 1;
        }
        f = next;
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
            if ((strong_word(&s, i) || weak_word(&s, i)) && heap_pointer(p[i]) &&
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

/* MISER_GC_VERIFY: before a young collection, a store must have noted each
 * reference from an old object, or from a fiber parked since the last
 * collection, to a young one. References into DX stacks, which each
 * collection traces, may be stale. */
static int verify_old(value v)
{
    if (heap_pointer(v) && !in_dx_arena(object_address(v)) && !gc_is_live(v)) {
        vm_fatal("the write barrier missed a store into the heap");
    }
    return 0;
}

static void verify_word(const value *p)
{
    if (!stored(p)) {
        verify_old(*p);
    }
}

static void verify_object(const value *p)
{
    struct shape s;
    size_t i;

    object_shape(p, &s);
    for (i = 1; i < s.words && (i < 32 || i < s.tail_end); i++) {
        if (strong_word(&s, i) || weak_word(&s, i)) {
            verify_word(&p[i]);
        }
    }
}

static void verify_heap(void)
{
    const struct fiber *f;
    struct chunk *c;
    struct large *l;
    unsigned i, g;

    for (c = vm.heap.chunks; c; c = c->next) {
        for (i = 0; i < c->nblocks; i++) {
            const struct block *b = chunk_block(c, i);

            for (g = 0; !(c->free >> i & 1) && g < GRANULES_PER_BLOCK; g++) {
                const value *p = (const value *)b + g;

                if (!marked(b, p)) {
                    continue;
                }
                if (b->kind == BLOCK_CONSES) {
                    verify_word(p);
                    verify_word(p + 1);
                } else {
                    verify_object(p);
                }
            }
        }
    }
    for (l = vm.heap.large; l; l = l->next) {
        if (l->mark) {
            verify_object((value *)(l + 1));
        }
    }
    for (f = vm.fibers; f; f = f->next) {
        if (f->settled && !stored_dx(f) && gc_is_live(f->object)) {
            trace_stack(obj(f->object), verify_old);
        }
    }
}

/* Choose when the next collection is due, and whether it is a young one. The
 * heap may grow by half or all of what the last full one left; two young ones
 * share that, and when less than one's allocation is left, all objects are
 * due. Debugging has seven young ones for each full one. */
static void set_threshold(void)
{
    size_t target = vm.heap.old_live / 2 * vm.heap.scale, share, left;

    if (vm.heap.fixed_threshold || vm.heap.stress) {
        vm.heap.young = vm.heap.collections % 8 != 0 && !gc.weak_dx;
        vm.heap.threshold = vm.heap.fixed_threshold;
        return;
    }
    target = target < GC_MIN_THRESHOLD ? GC_MIN_THRESHOLD : target;
    share = target / 2 < GC_MIN_THRESHOLD ? GC_MIN_THRESHOLD : target / 2;
    left = vm.heap.old_live + target > vm.heap.live ? vm.heap.old_live + target - vm.heap.live : 0;
    vm.heap.young = left >= share + share / 2 && !gc.weak_dx;
    vm.heap.threshold = vm.heap.young ? share : left < GC_MIN_THRESHOLD ? GC_MIN_THRESHOLD : left;
}

static void collect(struct thread *th, int trim)
{
    struct thread *t;
    int64_t start = os_real_time(), now, cycle, elapsed;
    size_t allocated, before;
    int died;

    for (t = vm.threads; t; t = t->next) {
        count_taken(t);
    }
    allocated = vm.heap.allocated;
    before = vm.heap.live + allocated;
    if (vm.heap.verify) {
        verify_cards();
    }
    gc.young = vm.heap.young && !gc.image_marks && !trim;
    gc.live = gc.young ? vm.heap.live : 0;
    if (gc.young) {
        if (vm.heap.verify) {
            verify_heap();
        }
        scan_old();
    } else {
        clear_marks();
    }

    /* Mark from the roots and, unless tracing the image, its dirty cards. */
    for (t = vm.threads; t; t = t->next) {
        if (t->state != THREAD_EXITED) {
            heap_reset_regions(t);
            /* A string that dies could leave its address to another. */
            t->string_cache[0].string = t->string_cache[1].string = 0;
        }
    }
    trace_vm_roots(mark);
    if (gc.young) {
        trace_fibers(mark);
    }
    if (!gc.image_marks) {
        scan_cards();
    }
    drain();

    /* An ephemeron can keep another weak entry's key alive. Finish
     * tracing all such chains before clearing any weak references. */
    process_ephemerons();
    died = clear_weak();
#ifdef MISER_JIT
    jit_sweep(0, gc.live);
#endif
    if (vm.fibers) {
        sweep_fibers();
    }
    if (gc.image_marks) {
        scan_cards();
    }
    clear_card_table();
    /* The thread that collects runs Lisp, so it soon reaches a safepoint,
     * where it runs the finalizers of the objects that died. */
    if (died && finalizers_handled()) {
        atomic_fetch_or(&th->pending, PENDING_FINALIZERS);
    }

    /* A steady heap can reuse its holes. Explicit collections, including
     * the idle REPL's, still give unused pages back immediately. */
    sweep(trim || gc.live < vm.heap.old_live);
    dx_arena_recycle();
    vm.heap.live = gc.live;
    if (!gc.young) {
        vm.heap.old_live = gc.live;
    }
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
            value *high = stack_high_water(&t->regs, t->fp, t->sp);

            stack_trim(&t->regs, high);
            stack_trim(&t->binds, t->bsp);
            stack_trim(&t->ctl, t->csp);
            stack_trim(&t->dx, t->dxp);
#ifdef MISER_JIT
            jit_clear_stack(t, high);
#endif
        }
    }
    now = os_real_time();
    elapsed = now - start;
    cycle = now - vm.heap.last_gc;
    vm.heap.gc_time += elapsed;
    if (allocated < vm.heap.threshold || gc.live <= GC_MIN_THRESHOLD || vm.heap.scale == 0) {
        vm.heap.scale = 1;
    } else if (vm.heap.last_gc && elapsed * 12 > cycle && vm.heap.scale < 2) {
        vm.heap.scale++;
    } else if (vm.heap.last_gc && elapsed * 25 < cycle && vm.heap.scale > 1) {
        vm.heap.scale--;
    }
    vm.heap.last_gc = now;
    set_threshold();
    if (!gc.young) {
        size_t parked = vm.heap.parked_stack_bytes;
        size_t growth = parked / 2 > GC_MIN_THRESHOLD ? parked / 2 : GC_MIN_THRESHOLD;

        vm.heap.parked_stack_threshold = vm.heap.fixed_threshold
                                             ? parked + vm.heap.fixed_threshold
                                             : parked + growth;
    }
    if (vm.heap.verbose) {
        fprintf(stderr, "; GC %lu%s: %.3f ms, %zu KB allocated, %zu KB freed, %zu KB live, heap %zu KB\n",
                vm.heap.collections, gc.young ? " (young)" : "", (double)elapsed / 1000.0,
                allocated / 1024,
                (before > gc.live ? before - gc.live : 0) / 1024, gc.live / 1024,
                heap_committed() / 1024);
    }
}

void gc_collect(struct thread *th)
{
    collect(th, 0);
}

void gc_collect_trim(struct thread *th)
{
    collect(th, 1);
}

void gc_collect_all(struct thread *th, int full)
{
    size_t words = vm.image.span / WORD_BYTES;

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
     * what only the threads refer to, so the marks start again for an
     * ordinary full collection. */
    clear_marks();
    gc.weakening = 1;
    for (i = 0; i < MISER_ROOT_COUNT; i++) {
        if (i != MISER_ROOT_INITIAL_FUNCTION) {
            mark(vm.roots[i]);
        }
    }
    mark(initial);
    drain();
    process_ephemerons();
    gc.weakening = 0;
    for (p = gc.weak_vectors; p; p = next) {
        next = chained_next(p);
        weak_clear(p, gc_is_live);
    }
    for (p = gc.weak_pointers; p; p = next) {
        next = chained_next(p);
        p[MISER_WEAK_POINTER_LINK] = 0;
    }
    gc.weak_pointers = gc.weak_vectors = 0;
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

/* Read-only heap and image inspection for ROOM. Marks live in temporary C
 * tables so neither heap blocks, weak links, nor image pages are written. */

struct ptr_map {
    const void **keys;
    size_t *indices;
    size_t mask;
};

struct ptr_list {
    const value **items;
    size_t count, capacity;
};

static struct {
    struct ptr_map block_map, large_map;
    uint64_t *block_marks;
    unsigned char *block_lines;
    unsigned char *large_marks;
    uint64_t *image_marks;
    value *stack;
    size_t depth, capacity;
    struct ptr_list weak_pointers, weak_vectors;
    uint64_t live_block_object_bytes;
    uint64_t live_large_count, live_large_object_bytes, live_large_committed_bytes;
    uint64_t heap_count[MISER_WIDETAG_COUNT + 1];
    uint64_t heap_bytes[MISER_WIDETAG_COUNT + 1];
    uint64_t image_count[MISER_WIDETAG_COUNT + 1];
    uint64_t image_bytes[MISER_WIDETAG_COUNT + 1];
    int oom;
} cs;

static size_t ptr_hash(const void *p, unsigned shift)
{
    uint64_t h = ((uint64_t)(uintptr_t)p >> shift) * UINT64_C(0x9E3779B97F4A7C15);

    return (size_t)(h ^ (h >> 32));
}

static int ptr_map_init(struct ptr_map *m, size_t count)
{
    size_t cap = 16;

    memset(m, 0, sizeof *m);
    if (!count) {
        return 0;
    }
    while (cap < 2 * count) {
        if (cap > SIZE_MAX / 2) {
            return -1;
        }
        cap *= 2;
    }
    m->keys = calloc(cap, sizeof *m->keys);
    m->indices = calloc(cap, sizeof *m->indices);
    if (!m->keys || !m->indices) {
        free(m->keys);
        free(m->indices);
        memset(m, 0, sizeof *m);
        return -1;
    }
    m->mask = cap - 1;
    return 0;
}

static void ptr_map_put(struct ptr_map *m, const void *key, size_t index, unsigned shift)
{
    size_t slot = ptr_hash(key, shift) & m->mask;

    while (m->keys[slot]) {
        slot = (slot + 1) & m->mask;
    }
    m->keys[slot] = key;
    m->indices[slot] = index + 1;
}

static size_t ptr_map_get(const struct ptr_map *m, const void *key, unsigned shift)
{
    size_t slot;

    if (!m->keys) {
        return 0;
    }
    slot = ptr_hash(key, shift) & m->mask;
    while (m->keys[slot]) {
        if (m->keys[slot] == key) {
            return m->indices[slot];
        }
        slot = (slot + 1) & m->mask;
    }
    return 0;
}

static void ptr_list_push(struct ptr_list *l, const value *p)
{
    if (l->count == l->capacity) {
        size_t n = l->capacity ? 2 * l->capacity : 64;
        const value **items = realloc(l->items, n * sizeof *items);

        if (!items) {
            cs.oom = 1;
            return;
        }
        l->items = items;
        l->capacity = n;
    }
    l->items[l->count++] = p;
}

static void census_push(value v)
{
    if (cs.depth == cs.capacity) {
        size_t n = cs.capacity ? 2 * cs.capacity : 1024;
        value *s = realloc(cs.stack, n * sizeof *s);

        if (!s) {
            cs.oom = 1;
            return;
        }
        cs.stack = s;
        cs.capacity = n;
    }
    cs.stack[cs.depth++] = v;
}

static int census_is_live(value v)
{
    const value *p;
    size_t id, g;

    if (!is_pointer(v)) {
        return 1;
    }
    p = object_address(v);
    if (in_image(p)) {
        g = image_offset(p) / WORD_BYTES;
        return cs.image_marks != 0 && (cs.image_marks[g / 64] >> (g % 64) & 1) != 0;
    }
    if (in_dx_arena(p)) {
        const struct dx_slot *slot = dx_slot_of(p);

        if (slot->thread) {
            return (uintptr_t)p < (uintptr_t)slot->thread->dxp;
        }
        if (slot->fiber) {
            return (uintptr_t)p < (uintptr_t)slot->fiber->context.dxp &&
                   census_is_live(slot->fiber->object);
        }
        return 0;
    }
    if (!is_cons(v) && (p[0] & HEADER_FLAG(MISER_FLAG_LARGE))) {
        id = ptr_map_get(&cs.large_map, (const struct large *)p - 1, 3);
        return id != 0 && cs.large_marks[id - 1] != 0;
    }
    id = ptr_map_get(&cs.block_map, block_of(p), 15);
    if (!id) {
        return 0;
    }
    g = granule(block_of(p), p);
    return (cs.block_marks[(id - 1) * (GRANULES_PER_BLOCK / 64) + g / 64] >> (g % 64) & 1) != 0;
}

static int census_mark(value v)
{
    const value *p;
    const struct block *b;
    uint64_t *marks;
    unsigned char *lines;
    size_t id, g, words, line, last;
    unsigned type;

    if (cs.oom || !is_pointer(v)) {
        return 0;
    }
    p = object_address(v);
    if (in_image(p)) {
        if (!cs.image_marks) {
            return 0;
        }
        g = image_offset(p) / WORD_BYTES;
        if (cs.image_marks[g / 64] >> (g % 64) & 1) {
            return 0;
        }
        cs.image_marks[g / 64] |= (uint64_t)1 << (g % 64);
        words = is_cons(v) ? 2 : object_words(p);
        type = is_cons(v) ? 0 : header_widetag(p[0]);
        cs.image_count[type]++;
        cs.image_bytes[type] += (uint64_t)words * WORD_BYTES;
        census_push(v);
        return 1;
    }
    if (in_dx_arena(p)) {
        const struct dx_slot *slot = dx_slot_of(p);

        if (slot->fiber && (uintptr_t)p < (uintptr_t)slot->fiber->context.dxp) {
            return census_mark(slot->fiber->object);
        }
        return 0;
    }
    if (!is_cons(v) && (p[0] & HEADER_FLAG(MISER_FLAG_LARGE))) {
        const struct large *l = (const struct large *)p - 1;

        id = ptr_map_get(&cs.large_map, l, 3);
        if (!id || cs.large_marks[id - 1]) {
            return 0;
        }
        cs.large_marks[id - 1] = 1;
        words = object_words(p);
        type = header_widetag(p[0]);
        cs.heap_count[type]++;
        cs.heap_bytes[type] += (uint64_t)words * WORD_BYTES;
        cs.live_large_count++;
        cs.live_large_object_bytes += (uint64_t)words * WORD_BYTES;
        cs.live_large_committed_bytes += l->bytes;
        census_push(v);
        return 1;
    }
    b = block_of(p);
    id = ptr_map_get(&cs.block_map, b, 15);
    if (!id) {
        return 0;
    }
    marks = cs.block_marks + (id - 1) * (GRANULES_PER_BLOCK / 64);
    lines = cs.block_lines + (id - 1) * LINES_PER_BLOCK;
    g = granule(b, p);
    if (marks[g / 64] >> (g % 64) & 1) {
        return 0;
    }
    marks[g / 64] |= (uint64_t)1 << (g % 64);
    words = is_cons(v) ? 2 : object_words(p);
    type = is_cons(v) ? 0 : header_widetag(p[0]);
    last = (g + words) * WORD_BYTES - 1;
    for (line = g * WORD_BYTES / LINE_BYTES; line <= last / LINE_BYTES; line++) {
        lines[line] = 1;
    }
    cs.heap_count[type]++;
    cs.heap_bytes[type] += (uint64_t)words * WORD_BYTES;
    cs.live_block_object_bytes += (uint64_t)words * WORD_BYTES;
    census_push(v);
    return 1;
}

static void census_scan(value v)
{
    const value *p = object_address(v);
    struct shape s;
    uint32_t mask;
    unsigned w;
    size_t i;

    if (is_cons(v)) {
        census_mark(p[1]);
        census_mark(p[0]);
        return;
    }
    object_shape(p, &s);
    w = header_widetag(p[0]);
    if (w == MISER_WIDETAG_WEAK_POINTER) {
        ptr_list_push(&cs.weak_pointers, p);
    } else if (w == MISER_WIDETAG_WEAK_VECTOR && weakness(p[0])) {
        ptr_list_push(&cs.weak_vectors, p);
    } else if (w == MISER_WIDETAG_STACK) {
        trace_stack(p, census_mark);
    }
    for (mask = s.tagged >> 1, i = 1; mask; i++, mask >>= 1) {
        if (mask & 1) {
            census_mark(p[i]);
        }
    }
    for (i = s.weak_end; i < s.tail_end; i++) {
        census_mark(p[i]);
    }
}

static void census_free(void)
{
    waiting_free();
    free(cs.block_map.keys);
    free(cs.block_map.indices);
    free(cs.large_map.keys);
    free(cs.large_map.indices);
    free(cs.block_marks);
    free(cs.block_lines);
    free(cs.large_marks);
    free(cs.image_marks);
    free(cs.stack);
    free(cs.weak_pointers.items);
    free(cs.weak_vectors.items);
    memset(&cs, 0, sizeof cs);
}

static void run_census(size_t used_blocks, size_t large_count, uint64_t *out)
{
    const struct chunk *c;
    const struct large *l;
    size_t image_words = vm.image.span / WORD_BYTES;
    size_t idx = 0, scanned_weak = 0, i, j;
    uint64_t live_blocks = 0, live_lines = 0;
    uint64_t wp_live = 0, wp_broken = 0, wp_dead = 0, wv_tombstones = 0, wv_dead = 0;

    memset(&cs, 0, sizeof cs);
    if (ptr_map_init(&cs.block_map, used_blocks) != 0 ||
        ptr_map_init(&cs.large_map, large_count) != 0) {
        census_free();
        return;
    }
    if (used_blocks) {
        if (used_blocks > SIZE_MAX / (GRANULES_PER_BLOCK / 64) ||
            used_blocks > SIZE_MAX / LINES_PER_BLOCK) {
            census_free();
            return;
        }
        cs.block_marks = calloc(used_blocks * (GRANULES_PER_BLOCK / 64), sizeof *cs.block_marks);
        cs.block_lines = calloc(used_blocks * LINES_PER_BLOCK, sizeof *cs.block_lines);
        if (!cs.block_marks || !cs.block_lines) {
            census_free();
            return;
        }
        for (c = vm.heap.chunks; c; c = c->next) {
            for (i = 0; i < c->nblocks; i++) {
                if (!(c->free >> i & 1)) {
                    ptr_map_put(&cs.block_map, chunk_block(c, (unsigned)i), idx++, 15);
                }
            }
        }
    }
    if (large_count) {
        cs.large_marks = calloc(large_count, sizeof *cs.large_marks);
        if (!cs.large_marks) {
            census_free();
            return;
        }
        for (idx = 0, l = vm.heap.large; l; l = l->next) {
            ptr_map_put(&cs.large_map, l, idx++, 3);
        }
    }
    if (image_words) {
        cs.image_marks = calloc((image_words + 63) / 64, sizeof *cs.image_marks);
        if (!cs.image_marks) {
            census_free();
            return;
        }
    }
    trace_vm_roots(census_mark);
    while (cs.depth > 0 && !cs.oom) {
        census_scan(cs.stack[--cs.depth]);
    }
    while (!cs.oom && scanned_weak < cs.weak_vectors.count) {
        size_t upto = cs.weak_vectors.count;

        for (i = scanned_weak; i < upto && !cs.oom; i++) {
            if (trace_pairs(cs.weak_vectors.items[i], census_is_live, census_mark) != 0) {
                cs.oom = 1;
            }
        }
        scanned_weak = upto;
        while (cs.depth > 0 && !cs.oom) {
            value v = cs.stack[--cs.depth];

            if (waiting.count) {
                wake(object_address(v), census_mark);
            }
            census_scan(v);
        }
    }
    if (cs.oom) {
        census_free();
        return;
    }
    for (i = 0; i < used_blocks; i++) {
        const unsigned char *lines = cs.block_lines + i * LINES_PER_BLOCK;
        uint64_t marked = 0;

        for (j = FIRST_LINE; j < LINES_PER_BLOCK; j++) {
            marked += lines[j] != 0;
        }
        if (marked) {
            live_blocks++;
            live_lines += marked;
        }
    }
    for (i = 0; i < cs.weak_pointers.count; i++) {
        value target = cs.weak_pointers.items[i][MISER_WEAK_POINTER_VALUE];

        if (target == MISER_UNBOUND_MARKER) {
            wp_broken++;
        } else if (!census_is_live(target)) {
            wp_dead++;
        } else {
            wp_live++;
        }
    }
    for (i = 0; i < cs.weak_vectors.count; i++) {
        const value *p = cs.weak_vectors.items[i];
        unsigned kind = weakness(p[0]);
        size_t n = header_length(p[0]);
        const value *e = p + MISER_WEAK_VECTOR_FIXED_WORDS;

        for (j = 0; kind == MISER_WEAKNESS_ELEMENT && j < n; j++) {
            wv_dead += !census_is_live(e[j]);
        }
        for (j = 0; kind > MISER_WEAKNESS_ELEMENT && j + 1 < n; j += 2) {
            if (e[j] == MISER_TOMBSTONE_MARKER) {
                wv_tombstones++;
            } else if (!pair_survives(kind, census_is_live(e[j]), census_is_live(e[j + 1]))) {
                wv_dead++;
            }
        }
    }
    out[52] = 1;
    out[53] = live_blocks;
    out[54] = live_lines;
    out[55] = cs.live_block_object_bytes;
    out[56] = cs.live_large_count;
    out[57] = cs.live_large_object_bytes;
    out[58] = cs.live_large_committed_bytes;
    out[59] = wp_live;
    out[60] = wp_broken;
    out[61] = wp_dead;
    out[62] = cs.weak_vectors.count;
    out[63] = wv_tombstones;
    out[64] = wv_dead;
    for (i = 0; i <= MISER_WIDETAG_COUNT; i++) {
        size_t base = MISER_ROOM_CENSUS_OFFSET + 4 * i;

        out[base + 0] = cs.heap_count[i];
        out[base + 1] = cs.heap_bytes[i];
        out[base + 2] = cs.image_count[i];
        out[base + 3] = cs.image_bytes[i];
    }
    census_free();
}

static void count_holes(const struct block *b, unsigned from, uint64_t *single_holes,
                        uint64_t *multi_holes, uint64_t *multi_lines)
{
    unsigned to;

    while (from < LINES_PER_BLOCK) {
        while (from < LINES_PER_BLOCK && b->lines[from]) {
            from++;
        }
        for (to = from; to < LINES_PER_BLOCK && !b->lines[to]; to++) {
        }
        if (from < to) {
            if (to - from == 1) {
                (*single_holes)++;
            } else {
                (*multi_holes)++;
                *multi_lines += to - from;
            }
        }
        from = to;
    }
}

static uint64_t page_align(size_t bytes, size_t page)
{
    return bytes ? ((uint64_t)bytes + page - 1) / page * page : 0;
}

static uint64_t add_stack(const struct stack *s, const value *top, uint64_t *triple)
{
    uint64_t committed = (uint64_t)(size_t)(s->committed - s->base) * WORD_BYTES;

    if (triple) {
        triple[0] += (uint64_t)(size_t)(top - s->base) * WORD_BYTES;
        triple[1] += committed;
        triple[2] += (uint64_t)(size_t)(s->end - s->base) * WORD_BYTES;
    }
    return committed;
}

void gc_room_statistics(struct thread *th, value detailed, uint64_t *out)
{
    const struct thread *t;
    const struct fiber *f;
    size_t page = os_page_size();
    int full = detailed != vm.nil;
    uint64_t threads = 0, bump_bytes = 0, stacks_committed = 0, tls_committed = 0;
    uint64_t single_holes = 0, multi_holes = 0, multi_lines = 0;
    uint64_t allocated, headroom;

    memset(out, 0, (full ? ROOM_DETAILED_WORDS : ROOM_SUMMARY_WORDS) * sizeof *out);
    world_lock();
    stop_world(th);
    for (t = vm.threads; t; t = t->next) {
        const struct region *regions[3] = {&t->small, &t->medium, &t->conses};
        unsigned r;

        if (t->state == THREAD_EXITED) {
            continue;
        }
        threads++;
        for (r = 0; r < 3; r++) {
            bump_bytes += regions[r]->limit - regions[r]->ptr;
            if (full && regions[r]->block) {
                count_holes(regions[r]->block, regions[r]->line, &single_holes, &multi_holes,
                            &multi_lines);
            }
        }
        stacks_committed += add_stack(&t->regs, t->sp, full ? out + 36 : 0) +
                            add_stack(&t->binds, t->bsp, full ? out + 39 : 0) +
                            add_stack(&t->ctl, t->csp, full ? out + 42 : 0) +
                            add_stack(&t->dx, t->dxp, 0);
        tls_committed += (uint64_t)t->tls_words * WORD_BYTES;
    }
    for (f = vm.fibers; f; f = f->next) {
        if (fiber_meta_state(atomic_load_explicit(&f->meta, memory_order_relaxed)) ==
            MISER_STACK_STATE_SUSPENDED) {
            stacks_committed += add_stack(&f->context.regs, f->context.sp, full ? out + 36 : 0) +
                                add_stack(&f->context.binds, f->context.bsp, full ? out + 39 : 0) +
                                add_stack(&f->context.ctl, f->context.csp, full ? out + 42 : 0) +
                                add_stack(&f->context.dx, f->context.dxp, 0);
        }
    }
    allocated = vm.heap.allocated > bump_bytes ? vm.heap.allocated - bump_bytes : 0;
    headroom = vm.heap.stress || vm.heap.allocated >= vm.heap.threshold
                   ? 0 : vm.heap.threshold - vm.heap.allocated;
    out[0] = vm.heap.live;
    out[1] = allocated;
    out[2] = vm.heap.threshold;
    out[3] = headroom;
    out[4] = heap_committed();
    out[5] = vm.heap.total_allocated + allocated;
    out[6] = vm.heap.collections;
    out[7] = vm.heap.gc_time > 0 ? (uint64_t)vm.heap.gc_time : 0;
    out[8] = page_align(vm.image.span, page);
    out[9] = page_align(vm.image.cold_map_bytes, page);
    out[10] = page_align(vm.image.starts_map_bytes, page) + vm.image.cards_bytes;
    out[11] = threads;
    out[12] = stacks_committed + tls_committed;
#ifdef MISER_JIT
    out[13] = 1;
    out[14] = vm.njit;
    out[15] = vm.jit_code_bytes;
#endif
    if (full) {
        const struct chunk *c;
        const struct large *l;
        const struct block *b;
        size_t i;
        unsigned k, p;
        uint64_t chunk_count = 0, chunks_reserved = 0;
        uint64_t object_blocks = 0, cons_blocks = 0, free_blocks = 0, trimmed_bytes = 0;
        uint64_t large_count = 0, large_committed = 0;
        uint64_t dirty_cards = 0, finalizers = 0;

        for (c = vm.heap.chunks; c; c = c->next) {
            chunk_count++;
            chunks_reserved += c->bytes;
            for (k = 0; k < c->nblocks; k++) {
                if (c->free >> k & 1) {
                    if (!(c->warm >> k & 1)) {
                        free_blocks++;
                    }
                } else {
                    b = chunk_block(c, k);
                    if (b->kind == BLOCK_CONSES) {
                        cons_blocks++;
                    } else {
                        object_blocks++;
                    }
                    for (p = 0; p < 8; p++) {
                        trimmed_bytes += (uint64_t)(b->released >> p & 1) * page;
                    }
                }
            }
        }
        for (l = vm.heap.large; l; l = l->next) {
            large_count++;
            large_committed += l->bytes;
        }
        for (k = 0; k < 2; k++) {
            for (b = vm.heap.partial[k]; b; b = b->next) {
                count_holes(b, FIRST_LINE, &single_holes, &multi_holes, &multi_lines);
            }
        }
        for (b = vm.heap.small_partial; b; b = b->next) {
            count_holes(b, FIRST_LINE, &single_holes, &multi_holes, &multi_lines);
        }
        for (i = 0; i < vm.image.cards_count; i++) {
            dirty_cards += atomic_load_explicit(&vm.image.cards[i], memory_order_relaxed) != 0;
        }
        if (is_type(detailed, MISER_WIDETAG_SYMBOL)) {
            value list = *special_cell(th, detailed);

            for (; is_cons(list); list = object_address(list)[1]) {
                finalizers++;
            }
        }
        out[16] = chunk_count;
        out[17] = chunks_reserved;
        out[18] = object_blocks;
        out[19] = cons_blocks;
        out[20] = vm.heap.warm_blocks;
        out[21] = free_blocks;
        out[22] = trimmed_bytes;
        out[23] = large_count;
        out[24] = large_committed;
        out[25] = bump_bytes;
        out[26] = single_holes;
        out[27] = multi_holes;
        out[28] = multi_lines * LINE_BYTES;
        out[29] = vm.image.objects_bytes;
        out[30] = vm.image.conses_bytes;
        out[31] = vm.image.cold_bytes;
        out[32] = vm.image.cards_count;
        out[33] = dirty_cards;
        out[34] = !vm.image.span ? 0
                  : vm.image.copied ? 3
                  : (uint64_t)(uintptr_t)vm.image.base != vm.image.preferred_base ? 2
                                                                                  : 1;
        out[35] = vm.image.relocations;
        out[45] = vm.tls_count;
        out[46] = tls_committed;
#ifdef MISER_JIT
        out[47] = vm.jit_enabled != 0;
        out[48] = vm.jit_compilations;
        out[49] = vm.jit_evictions;
#endif
        out[50] = (object_blocks + cons_blocks) * FIRST_LINE * LINE_BYTES;
        out[51] = finalizers;
        run_census((size_t)(object_blocks + cons_blocks), (size_t)large_count, out);
    }
    start_world();
    world_unlock();
}
