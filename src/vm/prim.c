/* prim.c -- Primitives called by CALL-PRIM, and access to strings.
 *
 * A primitive may allocate. It reports a problem by returning a trap
 * for the interpreter to raise rather than calling Lisp directly.
 */

#include <stdlib.h>

#include "miser.h"

/* Read a consistent snapshot of s. An inline-to-indirect transition sets
 * ASCII | INDIRECT in p[0] while it writes p[1] and p[2], then clears ASCII;
 * readers wait out that window on string_mutex(s) and recheck INDIRECT after
 * reading inline words. Load INDEX with acquire before BYTE_LENGTH so cached
 * positions never pair an old byte length with a new layout. */
void string_snapshot(value s, struct string_view *view)
{
    value *p = obj(s);
    value mask = HEADER_FLAG(MISER_FLAG_ASCII) | HEADER_FLAG(MISER_FLAG_INDIRECT);

    for (;;) {
        value h = word_load_acquire(&p[0]);
        value flags = h & mask, w1;

        if (flags == mask) {
            void *mutex = string_mutex(s);

            os_mutex_lock(mutex);
            os_mutex_unlock(mutex);
            continue;
        }
        if (flags == HEADER_FLAG(MISER_FLAG_INDIRECT)) {
            value b = word_load(&p[1]);
            value *buffer = obj(b);

            view->holder = b;
            view->index_slot = &buffer[MISER_STRING_BUFFER_INDEX];
            view->layout = word_load_acquire(view->index_slot);
            if (view->layout == make_fixnum(-1)) {
                void *mutex = string_mutex(s);

                os_mutex_lock(mutex);
                os_mutex_unlock(mutex);
                continue;
            }
            view->length =
                (size_t)fixnum_value(word_load_acquire(&buffer[MISER_STRING_BUFFER_BYTE_LENGTH]));
            view->bytes = (const unsigned char *)(buffer + MISER_STRING_BUFFER_FIXED_WORDS);
            view->ascii = 0;
            return;
        }
        if (flags == HEADER_FLAG(MISER_FLAG_ASCII)) {
            view->holder = s;
            view->index_slot = 0;
            view->layout = vm.nil;
            view->length = header_length(h);
            view->bytes = (const unsigned char *)(p + 1);
            view->ascii = 1;
            return;
        }
        view->index_slot = &p[2];
        view->layout = word_load_acquire(&p[2]);
        if (view->layout == make_fixnum(-1)) {
            void *mutex = string_mutex(s);

            os_mutex_lock(mutex);
            os_mutex_unlock(mutex);
            continue;
        }
        w1 = word_load_acquire(&p[1]);
        atomic_thread_fence(memory_order_acquire);
        if (word_load(&p[0]) & HEADER_FLAG(MISER_FLAG_INDIRECT)) {
            continue;
        }
        view->holder = s;
        view->length = (size_t)fixnum_value(w1);
        view->bytes = (const unsigned char *)(p + 3);
        view->ascii = 0;
        return;
    }
}

/* The bytes of the string s and their number, and in *holder the object
 * they are in: s, or the string buffer of s, which a store into s can
 * replace with another. */
const unsigned char *held_string_bytes(value s, size_t *bytes, value *holder)
{
    struct string_view view;

    string_snapshot(s, &view);
    *bytes = view.length;
    *holder = view.holder;
    return view.bytes;
}

const unsigned char *string_bytes(value s, size_t *bytes)
{
    value holder;

    return held_string_bytes(s, bytes, &holder);
}

/* Strings are UTF-8 extended to surrogates (WTF-8), and valid by
 * construction. */
size_t utf8_length(unsigned byte)
{
    return byte < 0x80 ? 1 : byte < 0xE0 ? 2 : byte < 0xF0 ? 3 : 4;
}

static uint32_t utf8_decode(const unsigned char *s)
{
    uint32_t c = s[0];

    switch (utf8_length(c)) {
    case 1:
        return c;
    case 2:
        return (c & 0x1F) << 6 | (s[1] & 0x3Fu);
    case 3:
        return (c & 0x0F) << 12 | (s[1] & 0x3Fu) << 6 | (s[2] & 0x3Fu);
    default:
        return (c & 0x07) << 18 | (s[1] & 0x3Fu) << 12 | (s[2] & 0x3Fu) << 6 | (s[3] & 0x3Fu);
    }
}

uint32_t utf8_decode_bounded(const unsigned char *s, size_t avail)
{
    uint32_t c, code;
    size_t n;

    if (avail == 0) {
        return 0;
    }
    c = s[0];
    n = utf8_length(c);
    if (n > avail) {
        return c & 0x7Fu;
    }
    code = utf8_decode(s);
    return code < MISER_CHAR_CODE_LIMIT ? code : 0xFFFDu;
}

/* Find character i of a non-ASCII string, walking from whichever is
 * nearest: the string's start, or the thread's last position in the same
 * string, if its layout has not changed since, forward or back; and
 * remember it. */
size_t string_view_offset(struct thread *th, value s, const struct string_view *view, size_t i)
{
    const struct string_position *cache = th->string_cache, *last;
    size_t length = view->length, at = 0, from = 0;
    const unsigned char *bytes = view->bytes;
    value index = view->layout, key = string_layout_key(index);

    if (view->ascii) {
        return i < length ? i : length;
    }
    last = index == make_fixnum(-1)                                ? 0
           : cache[0].string == s && cache[0].layout == key        ? &cache[0]
           : cache[1].string == s && cache[1].layout == key        ? &cache[1]
                                                                   : 0;
    if (last && last->offset <= length &&
        (last->character > i ? last->character - i : i - last->character) < i) {
        at = last->offset;
        from = last->character;
    }
    for (; from < i && at < length; from++) {
        size_t step = utf8_length(bytes[at]);

        at = step <= length - at ? at + step : length;
    }
    for (; from > i && at > 0; from--) {
        do {
            at--;
        } while (at > 0 && (bytes[at] & 0xC0) == 0x80);
    }
    if (view->index_slot && index != make_fixnum(-1)) {
        atomic_thread_fence(memory_order_acquire);
        if (string_layout_key(word_load(view->index_slot)) == key &&
            !(view->holder == s && (word_load(obj(s)) & HEADER_FLAG(MISER_FLAG_INDIRECT)))) {
            string_remember_layout(th, s, index, i, at);
        }
    }
    return at;
}

void string_remember_layout(struct thread *th, value s, value layout, size_t i, size_t offset)
{
    struct string_position *cache = th->string_cache;
    value key = string_layout_key(layout);

    if (cache[1].string == s) {
        cache[1].string = 0;
    }
    if (cache[0].string != s) {
        cache[1] = cache[0];
    }
    cache[0].string = s;
    cache[0].layout = key;
    cache[0].character = i;
    cache[0].offset = offset;
}

value string_layout(value s)
{
    struct string_view view;

    string_snapshot(s, &view);
    return view.layout;
}

uint32_t string_char(struct thread *th, value s, size_t i)
{
    struct string_view view;
    void *mutex;
    size_t at;
    uint32_t code;
    int tries;

    for (tries = 0; tries < 2; tries++) {
        string_snapshot(s, &view);
        if (view.ascii) {
            unsigned char c = i < view.length ? view.bytes[i] : 0;

            atomic_thread_fence(memory_order_acquire);
            if (!(word_load(obj(s)) & HEADER_FLAG(MISER_FLAG_INDIRECT))) {
                return c;
            }
            continue;
        }
        at = string_view_offset(th, s, &view, i);
        code = utf8_decode_bounded(view.bytes + at, at < view.length ? view.length - at : 0);
        atomic_thread_fence(memory_order_acquire);
        if (word_load(view.index_slot) == view.layout &&
            !(view.holder == s && (word_load(obj(s)) & HEADER_FLAG(MISER_FLAG_INDIRECT)))) {
            return code;
        }
    }
    mutex = string_mutex(s);
    os_mutex_lock(mutex);
    string_snapshot(s, &view);
    if (view.ascii) {
        code = i < view.length ? view.bytes[i] : 0;
    } else {
        at = string_view_offset(th, s, &view, i);
        code = utf8_decode_bounded(view.bytes + at, at < view.length ? view.length - at : 0);
    }
    os_mutex_unlock(mutex);
    return code;
}

/* The length of the valid UTF-8 sequence at s, of at most n bytes, or 0
 * if there is none there; surrogates controls whether a lone surrogate
 * (WTF-8) is accepted. */
static size_t utf8_valid(const unsigned char *s, size_t n, int surrogates)
{
    unsigned b = s[0];
    size_t k = b < 0x80 ? 1 : b >= 0xC2 && b <= 0xDF ? 2 : b >= 0xE0 && b <= 0xEF ? 3
               : b >= 0xF0 && b <= 0xF4 ? 4 : 0;
    size_t i;

    if (!k || k > n) {
        return 0;
    }
    for (i = 1; i < k; i++) {
        if ((s[i] & 0xC0) != 0x80) {
            return 0;
        }
    }
    if ((b == 0xE0 && s[1] < 0xA0) || (b == 0xED && s[1] >= 0xA0 && !surrogates) ||
        (b == 0xF0 && s[1] < 0x90) || (b == 0xF4 && s[1] >= 0x90)) {
        return 0;
    }
    return k;
}

value make_string(struct thread *th, const char *text, size_t n)
{
    const unsigned char *s = (const unsigned char *)text;
    size_t i, k, chars = 0;
    uint64_t bytes = 0;
    unsigned char *out;
    value *p;

    for (i = 0; i < n; i += k ? k : 1, chars++) {
        k = utf8_valid(s + i, n - i, OS_UTF16);
        bytes += k ? k : 3;
    }
    if (bytes == chars) {
        value v = alloc_object(th, MISER_WIDETAG_STRING, n);

        if (v) {
            memcpy(obj(v) + 1, s, n);
        }
        return v;
    }
    if (bytes > SIZE_MAX - 4 * WORD_BYTES) {
        return 0;
    }
    p = alloc_raw(th, 4 + (size_t)bytes / 8, make_header(MISER_WIDETAG_STRING, 0, chars));
    if (!p) {
        return 0;
    }
    p[1] = make_fixnum((int64_t)bytes);
    p[2] = vm.nil;
    p[2 + (bytes + 8) / 8] = 0;
    out = (unsigned char *)(p + 3);
    for (i = 0; i < n; i += k ? k : 1) {
        k = utf8_valid(s + i, n - i, OS_UTF16);
        if (k) {
            memcpy(out, s + i, k);
            out += k;
        } else {
            /* The lone surrogate U+DC00 + b escapes the byte b. */
            out = utf8_encode(0xDC00 + s[i], out);
        }
    }
    return tag_pointer(p, MISER_OBJECT_LOWTAG);
}

char *c_string(value s)
{
    void *mutex = string_mutex(s);
    struct string_view view;
    size_t n, i, j = 0;
    unsigned char *b;
    char *out;

    os_mutex_lock(mutex);
    string_snapshot(s, &view);
    n = view.length;
    out = malloc(n + 1);
    if (out && n) {
        memcpy(out, view.bytes, n);
    }
    os_mutex_unlock(mutex);
    if (!out) {
        return 0;
    }
    b = (unsigned char *)out;
    for (i = 0; i < n; i++) {
        if (b[i] == 0) {
            free(out);
            return 0;
        }
        if (!OS_UTF16 && b[i] == 0xED && i + 2 < n && (b[i + 1] == 0xB2 || b[i + 1] == 0xB3)) {
            out[j++] = (char)(((b[i + 1] & 0x3Fu) << 6 | (b[i + 2] & 0x3Fu)) - 0xC00);
            i += 2;
        } else {
            out[j++] = (char)b[i];
        }
    }
    out[j] = 0;
    return out;
}

int prim_type_error(struct thread *th, value datum, unsigned class)
{
    th->trap_args[0] = datum;
    th->trap_args[1] = make_fixnum(class);
    return MISER_TRAP_TYPE_ERROR;
}

static value clamped_fixnum(uint64_t u)
{
    return make_fixnum((int64_t)(u > MISER_MOST_POSITIVE_FIXNUM ? MISER_MOST_POSITIVE_FIXNUM : u));
}

int prim_heap_error(struct thread *th, uint64_t bytes)
{
    th->trap_args[0] = clamped_fixnum(bytes);
    return MISER_TRAP_HEAP_EXHAUSTED;
}

int prim_index_error(struct thread *th, value object, value index, uint64_t limit)
{
    th->trap_args[0] = object;
    th->trap_args[1] = index;
    th->trap_args[2] = make_fixnum((int64_t)limit);
    return MISER_TRAP_INDEX_OUT_OF_BOUNDS;
}

int prim_check_range(struct thread *th, value object, value start, value end, size_t n)
{
    /* A negative fixnum's word is greater than any nonnegative one's. */
    value limit = make_fixnum((int64_t)n + 1);

    if (!is_fixnum(start) || start >= limit) {
        return prim_index_error(th, object, start, (uint64_t)n + 1);
    }
    if (!is_fixnum(end) || end >= limit) {
        return prim_index_error(th, object, end, (uint64_t)n + 1);
    }
    /* Both are indices from 0 to n, and start can be at most end. */
    if (end < start) {
        return prim_index_error(th, object, start, (uint64_t)fixnum_value(end) + 1);
    }
    return PRIM_OK;
}

int prim_numeric_error(struct thread *th, int trap, unsigned prim, value a, value b)
{
    th->trap_args[0] = make_fixnum(-(int64_t)prim - 1);
    th->trap_args[1] = a;
    th->trap_args[2] = b;
    return trap;
}

static int heap_exhausted(struct thread *th, size_t words)
{
    return prim_heap_error(th, (uint64_t)words * WORD_BYTES);
}

/* STRING-FROM-BYTES: (object start end). The bytes must be WTF-8 in its
 * canonical form, so that equal strings have equal bytes. Copy the slice
 * before validating and allocating: another thread can mutate object, and
 * allocating can collect an old string buffer. */
static int string_from_bytes(struct thread *th, value *args, value *result)
{
    value object = args[0], start = args[1], end = args[2], s;
    unsigned char *copy = 0;
    size_t length, from, n, i, k, chars = 0;
    value *p;

    if (is_type(object, MISER_WIDETAG_U8_VECTOR)) {
        length = header_length(obj(object)[0]);
        if (prim_check_range(th, object, start, end, length) != PRIM_OK) {
            return MISER_TRAP_INDEX_OUT_OF_BOUNDS;
        }
        from = (size_t)fixnum_value(start);
        n = (size_t)fixnum_value(end) - from;
        copy = malloc(n + 1);
        if (!copy) {
            return prim_heap_error(th, n);
        }
        if (n) {
            memcpy(copy, (const unsigned char *)(obj(object) + 1) + from, n);
        }
    } else if (is_type(object, MISER_WIDETAG_STRING)) {
        void *mutex = string_mutex(object);
        struct string_view view;

        os_mutex_lock(mutex);
        string_snapshot(object, &view);
        if (prim_check_range(th, object, start, end, view.length) != PRIM_OK) {
            os_mutex_unlock(mutex);
            return MISER_TRAP_INDEX_OUT_OF_BOUNDS;
        }
        from = (size_t)fixnum_value(start);
        n = (size_t)fixnum_value(end) - from;
        copy = malloc(n + 1);
        if (copy && n) {
            memcpy(copy, view.bytes + from, n);
        }
        os_mutex_unlock(mutex);
        if (!copy) {
            return prim_heap_error(th, n);
        }
    } else {
        return prim_type_error(th, object, MISER_CLASS_U8_VECTOR);
    }
    for (i = 0; i < n; i += k, chars++) {
        k = utf8_valid(copy + i, n - i, 1);
        if (!k) {
            free(copy);
            return prim_type_error(th, object, MISER_CLASS_SIMPLE_STRING);
        }
    }
    if (chars == n) {
        s = alloc_object(th, MISER_WIDETAG_STRING, n);
        if (!s) {
            free(copy);
            return heap_exhausted(th, layout_words(MISER_WIDETAG_STRING, n));
        }
        if (n) {
            memcpy(obj(s) + 1, copy, n);
        }
    } else {
        p = alloc_raw(th, 3 + (n + 8) / 8, make_header(MISER_WIDETAG_STRING, 0, chars));
        if (!p) {
            free(copy);
            return heap_exhausted(th, 3 + (n + 8) / 8);
        }
        p[1] = make_fixnum((int64_t)n);
        p[2] = vm.nil;
        p[2 + (n + 8) / 8] = 0;
        memcpy(p + 3, copy, n);
        s = tag_pointer(p, MISER_OBJECT_LOWTAG);
    }
    free(copy);
    *result = s;
    return PRIM_OK;
}

/* WRITE-BYTES and READ-BYTES: (fd object start end). The bytes are in
 * *holder: object, or the buffer of the string object. */
int byte_range(struct thread *th, value object, value start, value end, int into,
               unsigned char **bytes, size_t *length, value *holder)
{
    size_t n;

    *holder = object;
    if (is_type(object, MISER_WIDETAG_U8_VECTOR)) {
        *bytes = (unsigned char *)(obj(object) + 1);
        n = header_length(obj(object)[0]);
    } else if (!into && is_type(object, MISER_WIDETAG_STRING)) {
        *bytes = (unsigned char *)held_string_bytes(object, &n, holder);
    } else {
        return prim_type_error(th, object, into ? MISER_CLASS_U8_VECTOR
                                                : MISER_CLASS_SIMPLE_STRING);
    }
    if (prim_check_range(th, object, start, end, n) != PRIM_OK) {
        return MISER_TRAP_INDEX_OUT_OF_BOUNDS;
    }
    *bytes += fixnum_value(start);
    *length = (size_t)(fixnum_value(end) - fixnum_value(start));
    return PRIM_OK;
}

/* REPLACE-BYTES: (target target-start source source-start source-end). */
static int replace_bytes(struct thread *th, value *args, value *result)
{
    value start = args[1], src_holder, dst_holder;
    unsigned char *from, *to;
    size_t count;
    int status;

    do {
        status = byte_range(th, args[2], args[3], args[4], 0, &from, &count, &src_holder);
        if (status != PRIM_OK) {
            return status;
        }
        if (!is_fixnum(start)) {
            return prim_type_error(th, start, MISER_CLASS_FIXNUM);
        }
        status = byte_range(th, args[0], start, start + make_fixnum((int64_t)count), 1, &to,
                            &count, &dst_holder);
        if (status != PRIM_OK) {
            return status;
        }
        memmove(to, from, count);
    } while (inline_string_moved(args[2], src_holder));
    *result = args[0];
    return PRIM_OK;
}

/* COMPARE-BYTES: (a a-start a-end b b-start b-end). */
static int compare_bytes(struct thread *th, value *args, value *result)
{
    value holder_a, holder_b, cmp;
    unsigned char *a, *b;
    size_t len_a, len_b, common;
    int status;

    do {
        status = byte_range(th, args[0], args[1], args[2], 0, &a, &len_a, &holder_a);
        if (status != PRIM_OK) {
            return status;
        }
        status = byte_range(th, args[3], args[4], args[5], 0, &b, &len_b, &holder_b);
        if (status != PRIM_OK) {
            return status;
        }
        common = len_a < len_b ? len_a : len_b;
        cmp = make_fixnum(0);
        if (common > 0 && memcmp(a, b, common) != 0) {
            size_t i;

            for (i = 0; i < common; i++) {
                if (a[i] != b[i]) {
                    int64_t k = (int64_t)i + 1;

                    cmp = make_fixnum(a[i] < b[i] ? -k : k);
                    break;
                }
            }
        } else if (len_a != len_b) {
            int64_t k = (int64_t)common + 1;

            cmp = make_fixnum(len_a < len_b ? -k : k);
        }
    } while (inline_string_moved(args[0], holder_a) || inline_string_moved(args[3], holder_b));
    *result = cmp;
    return PRIM_OK;
}

/* FNV1A-BYTES: (object start end). */
static int fnv1a_bytes(struct thread *th, value *args, value *result)
{
    value holder;
    unsigned char *bytes;
    size_t length, i;
    uint32_t hash;
    int status;

    do {
        status = byte_range(th, args[0], args[1], args[2], 0, &bytes, &length, &holder);
        if (status != PRIM_OK) {
            return status;
        }
        hash = 2166136261u;
        for (i = 0; i < length; i++) {
            hash = (hash ^ bytes[i]) * 16777619u;
        }
    } while (inline_string_moved(args[0], holder));
    *result = make_fixnum((int64_t)hash);
    return PRIM_OK;
}

#define HASH_BITS UINT64_C(0xFFFFFFF)

/* %MIX, %HOME and %ADDRESS-HASH in src/kernel/hash-tables.lisp. */
static inline uint64_t scramble(uint64_t hash)
{
    return hash * UINT64_C(0x9E3779B1) >> 28;
}

static inline int is_boxed_number(value v)
{
    return widetag_of(v) >= MISER_WIDETAG_DOUBLE_FLOAT &&
           widetag_of(v) <= MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT;
}

/* PROBE-TABLE: (table vector key). For the tables and keys that are compared
 * by address and need nothing else. */
static int probe_table(value *args, value *result)
{
    const value *table = obj(args[0]) + MISER_STRUCTURE_INSTANCE_FIXED_WORDS;
    value vector = args[1], key = args[2];
    value kind = word_load(&table[MISER_HASH_TABLE_PROBE_SLOT]);
    value index = word_load_acquire(&table[MISER_HASH_TABLE_INDEX_SLOT]);
    size_t mask = (size_t)fixnum_value(word_load(&table[MISER_HASH_TABLE_SIZE_SLOT])) - 1;
    size_t length, slot, tries;
    const void *entries;
    uint64_t hash;
    unsigned w;

    *result = vm.nil;
    if (kind == make_fixnum(0)) {
        return PRIM_OK;
    }
    if (is_type(key, MISER_WIDETAG_SYMBOL)) {
        hash = header_info(word_load(obj(key))) & HASH_BITS;
    } else if (is_fixnum(key)) {
        hash = (uint64_t)fixnum_value(key) & HASH_BITS;
    } else if ((key & MISER_IMMEDIATE_SUBTAG_MASK) == MISER_CHARACTER_SUBTAG) {
        hash = key >> MISER_IMMEDIATE_PAYLOAD_SHIFT;
    } else if (kind != make_fixnum(3) &&
               (is_cons(key) ||
                (is_headered(key) && (kind == make_fixnum(1) || !is_boxed_number(key))))) {
        hash = scramble((key >> 3) & HASH_BITS) & HASH_BITS;
    } else {
        return PRIM_OK;
    }
    /* Another thread can be changing the table. Stay inside both vectors. */
    w = widetag_of(index);
    if ((w != MISER_WIDETAG_U8_VECTOR && w != MISER_WIDETAG_U16_VECTOR &&
         w != MISER_WIDETAG_U32_VECTOR) || mask >= header_length(obj(index)[0])) {
        return PRIM_OK;
    }
    entries = obj(index) + 1;
    length = header_length(obj(vector)[0]);
    slot = scramble(hash) & mask;
    for (tries = 0; tries <= mask; tries++, slot = (slot + 1) & mask) {
        size_t entry = w == MISER_WIDETAG_U8_VECTOR ? ((const uint8_t *)entries)[slot]
                       : w == MISER_WIDETAG_U16_VECTOR ? ((const uint16_t *)entries)[slot]
                       : ((const uint32_t *)entries)[slot];

        if (!entry) {
            *result = make_fixnum(-1 - (int64_t)slot);
            return PRIM_OK;
        }
        if (2 * entry > length) {
            return PRIM_OK;
        }
        if (word_load_acquire(&obj(vector)[2 * entry - 1]) == key) {
            *result = make_fixnum((int64_t)(2 * entry - 1));
            return PRIM_OK;
        }
    }
    return PRIM_OK;
}

/* Return the current (non-obsolete) CLOS wrapper of V, or vm.nil if V needs
 * the Lisp slow path (array header, condition, obsolete instance, unfinalized
 * class). Acquire loads synchronize with release stores of wrappers. */
static value clos_current_wrapper(value v, value builtins)
{
    unsigned code = type_code(v);
    value w;

    switch (code) {
    case MISER_WIDETAG_STANDARD_INSTANCE:
        w = word_load_acquire(&obj(v)[MISER_STANDARD_INSTANCE_WRAPPER]);
        break;
    case MISER_WIDETAG_STRUCTURE_INSTANCE: {
        value layout = word_load_acquire(&obj(v)[MISER_STRUCTURE_INSTANCE_LAYOUT]);

        if (!is_type(layout, MISER_WIDETAG_STRUCTURE_INSTANCE) ||
            header_info(word_load(obj(layout))) <= MISER_LAYOUT_WRAPPER_SLOT) {
            return vm.nil;
        }
        w = word_load_acquire(
            &obj(layout)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_LAYOUT_WRAPPER_SLOT]);
        break;
    }
    case MISER_WIDETAG_FUNCALLABLE_INSTANCE:
        w = word_load_acquire(&obj(v)[MISER_FUNCALLABLE_INSTANCE_WRAPPER]);
        break;
    case MISER_WIDETAG_ARRAY_HEADER:
    case MISER_TYPE_CODE_UNBOUND_MARKER:
    case MISER_TYPE_CODE_TOMBSTONE_MARKER:
        return vm.nil;
    default: {
        size_t idx = v == vm.nil ? 0u : (size_t)code;

        if (!is_type(builtins, MISER_WIDETAG_SIMPLE_VECTOR) ||
            idx >= header_info(word_load(obj(builtins)))) {
            return vm.nil;
        }
        w = word_load_acquire(&obj(builtins)[1 + idx]);
        break;
    }
    }
    if (!is_type(w, MISER_WIDETAG_STRUCTURE_INSTANCE) ||
        header_info(word_load(obj(w))) <= MISER_WRAPPER_HASH_SLOT ||
        word_load_acquire(
            &obj(w)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_WRAPPER_SUCCESSOR_SLOT]) !=
            vm.nil) {
        return vm.nil;
    }
    return w;
}

static inline int clos_entry_matches(value entry, value k1, value k2, unsigned arity)
{
    value keys;

    if (!is_cons(entry)) {
        return 0;
    }
    keys = car(entry);
    if (!is_cons(keys) || car(keys) != k1) {
        return 0;
    }
    if (arity == 1) {
        return 1;
    }
    keys = cdr(keys);
    return is_cons(keys) && car(keys) == k2;
}

/* CLOS-LOOKUP-1: (cell builtins arg) and CLOS-LOOKUP-2: (cell builtins arg1 arg2).
 * Return the cached target on a hit, vm.t when the cache is populated but an
 * argument needs the Lisp wrapper path (array header, condition, obsolete
 * instance, uncached built-in), or vm.nil on a miss or empty/invalidated cache. */
static inline int clos_lookup(value *args, unsigned arity, value *result)
{
    value cell = args[0];
    value builtins = args[1];
    value cache = is_cons(cell) ? word_load_acquire(&obj(cell)[0]) : vm.nil;
    value k1, k2 = vm.nil;

    if (!is_cons(cache) && !is_type(cache, MISER_WIDETAG_SIMPLE_VECTOR)) {
        *result = vm.nil;
        return PRIM_OK;
    }
    k1 = clos_current_wrapper(args[2], builtins);
    if (k1 == vm.nil) {
        *result = vm.t;
        return PRIM_OK;
    }
    if (arity == 2) {
        k2 = clos_current_wrapper(args[3], builtins);
        if (k2 == vm.nil) {
            *result = vm.t;
            return PRIM_OK;
        }
    }
    if (is_cons(cache)) {
        *result = clos_entry_matches(cache, k1, k2, arity) ? cdr(cache) : vm.nil;
        return PRIM_OK;
    }
    {
        size_t len = header_length(word_load(obj(cache)));

        if (len != 0 && (len & (len - 1)) == 0) {
            value hv1 = word_load(
                &obj(k1)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_WRAPPER_HASH_SLOT]);
            value hv2 = arity == 2
                            ? word_load(&obj(k2)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS +
                                                 MISER_WRAPPER_HASH_SLOT])
                            : make_fixnum(0);

            if (is_fixnum(hv1) && is_fixnum(hv2)) {
                uint64_t h = (uint64_t)fixnum_value(hv1);
                size_t mask = len - 1;
                size_t start, i;
                value *slots = obj(cache) + 1;

                if (arity == 2) {
                    h ^= 7u * (uint64_t)fixnum_value(hv2);
                }
                start = (size_t)h & mask;
                i = start;
                for (;;) {
                    value entry = word_load(&slots[i]);

                    if (entry == vm.nil) {
                        break;
                    }
                    if (clos_entry_matches(entry, k1, k2, arity)) {
                        *result = cdr(entry);
                        return PRIM_OK;
                    }
                    i = (i + 1) & mask;
                    if (i == start) {
                        break;
                    }
                }
            }
        }
    }
    *result = vm.nil;
    return PRIM_OK;
}

/* SHA256: (object start end). The digest is computed before the vector
 * for it is allocated, which can collect. */
static int sha256_prim(struct thread *th, value *args, value *result)
{
    unsigned char *bytes, digest[32];
    size_t count;
    value holder, v;
    int status;

    do {
        status = byte_range(th, args[0], args[1], args[2], 0, &bytes, &count, &holder);
        if (status != PRIM_OK) {
            return status;
        }
        sha256(bytes, count, digest);
    } while (inline_string_moved(args[0], holder));
    v = alloc_object(th, MISER_WIDETAG_U8_VECTOR, sizeof digest);
    if (!v) {
        return prim_heap_error(th, sizeof digest + 2 * WORD_BYTES);
    }
    memcpy(obj(v) + 1, digest, sizeof digest);
    *result = v;
    return PRIM_OK;
}

/* REBASE-IMAGE: (bytes base). */
static int rebase_image_prim(struct thread *th, value *args, value *result)
{
    char why[256];
    unsigned char *data;
    size_t size;

    if (!is_type(args[0], MISER_WIDETAG_U8_VECTOR)) {
        return prim_type_error(th, args[0], MISER_CLASS_U8_VECTOR);
    }
    if (!is_fixnum(args[1]) || fixnum_value(args[1]) < 0) {
        return prim_type_error(th, args[1], MISER_CLASS_FIXNUM);
    }
    data = (unsigned char *)(obj(args[0]) + 1);
    size = header_length(obj(args[0])[0]);
    if (image_rebase(data, size, (uint64_t)fixnum_value(args[1]), why, sizeof why)) {
        *result = vm.nil;
        return PRIM_OK;
    }
    *result = make_string(th, why, strlen(why));
    return *result ? PRIM_OK : prim_heap_error(th, 3 * strlen(why) + 32);
}

int prepare_safe_bytes(struct thread *th, value object, value start, value end, int into,
                       size_t max_length, unsigned char local[SAFE_BYTES_LOCAL],
                       unsigned char **bytes, size_t *length, value *holder,
                       unsigned char **copied)
{
    size_t n;
    int status;

    *copied = 0;
    if (!into && is_type(object, MISER_WIDETAG_STRING)) {
        void *mutex = string_mutex(object);
        struct string_view view;
        unsigned char *buf;

        os_mutex_lock(mutex);
        string_snapshot(object, &view);
        if (prim_check_range(th, object, start, end, view.length) != PRIM_OK) {
            os_mutex_unlock(mutex);
            return MISER_TRAP_INDEX_OUT_OF_BOUNDS;
        }
        n = (size_t)(fixnum_value(end) - fixnum_value(start));
        if (n > max_length) {
            n = max_length;
        }
        if (view.holder != object) {
            os_mutex_unlock(mutex);
            *bytes = (unsigned char *)view.bytes + fixnum_value(start);
            *length = n;
            *holder = view.holder;
            return PRIM_OK;
        }
        if (n <= SAFE_BYTES_LOCAL) {
            buf = local;
        } else {
            *copied = malloc(n);
            if (!*copied) {
                os_mutex_unlock(mutex);
                return prim_heap_error(th, n);
            }
            buf = *copied;
        }
        if (n) {
            memcpy(buf, view.bytes + fixnum_value(start), n);
        }
        os_mutex_unlock(mutex);
        *bytes = buf;
        *length = n;
        *holder = make_fixnum(0);
        return PRIM_OK;
    }
    status = byte_range(th, object, start, end, into, bytes, &n, holder);
    if (status != PRIM_OK) {
        return status;
    }
    *length = n > max_length ? max_length : n;
    return PRIM_OK;
}

int enter_safe_holding(struct thread *th, value holder)
{
    if (th->nhandles == THREAD_HANDLES) {
        return MISER_TRAP_CONTROL_STACK_EXHAUSTED;
    }
    handle_push(th, holder);
    enter_safe(th);
    return PRIM_OK;
}

void leave_safe_holding(struct thread *th)
{
    leave_safe(th);
    handle_pop(th, 1);
}

static int find_read_deadline(struct thread *th, int64_t fp_offset, const unsigned char *pc,
                              long fd, int64_t rcvtimeo, int64_t *deadline)
{
    unsigned i;

    for (i = th->nread_deadlines; i > 0; i--) {
        struct read_deadline *d = &th->read_deadlines[i - 1];

        if (d->fp_offset == fp_offset && d->pc == pc && d->fd == fd && d->rcvtimeo == rcvtimeo) {
            *deadline = d->deadline;
            return 1;
        }
    }
    return 0;
}

static void save_read_deadline(struct thread *th, int64_t fp_offset, const unsigned char *pc,
                               long fd, int64_t rcvtimeo, int64_t deadline)
{
    unsigned i;

    for (i = th->nread_deadlines; i > 0; i--) {
        struct read_deadline *d = &th->read_deadlines[i - 1];

        if (d->fp_offset == fp_offset && d->pc == pc && d->fd == fd) {
            d->rcvtimeo = rcvtimeo;
            d->deadline = deadline;
            return;
        }
    }
    if (th->nread_deadlines == THREAD_READ_DEADLINES) {
        memmove(&th->read_deadlines[0], &th->read_deadlines[1],
                (THREAD_READ_DEADLINES - 1) * sizeof th->read_deadlines[0]);
        th->nread_deadlines--;
    }
    th->read_deadlines[th->nread_deadlines].fp_offset = fp_offset;
    th->read_deadlines[th->nread_deadlines].pc = pc;
    th->read_deadlines[th->nread_deadlines].fd = fd;
    th->read_deadlines[th->nread_deadlines].rcvtimeo = rcvtimeo;
    th->read_deadlines[th->nread_deadlines].deadline = deadline;
    th->nread_deadlines++;
}

static void clear_read_deadline(struct thread *th, int64_t fp_offset, const unsigned char *pc,
                                long fd)
{
    unsigned kept = 0, i;

    for (i = 0; i < th->nread_deadlines; i++) {
        struct read_deadline *d = &th->read_deadlines[i];

        if (!(d->fp_offset == fp_offset && d->pc == pc && d->fd == fd)) {
            th->read_deadlines[kept++] = *d;
        }
    }
    th->nread_deadlines = kept;
}

static void ensure_read_deadline(struct thread *th, int64_t fp_offset, const unsigned char *pc,
                                 long fd, int *have_timeout, int64_t *rcvtimeo, int64_t *deadline)
{
    if (*have_timeout) {
        return;
    }
    *have_timeout = 1;
    if (os_get_socket_option(fd, MISER_SOCKET_RECEIVE_TIMEOUT, rcvtimeo) == 0 && *rcvtimeo > 0) {
        if (!find_read_deadline(th, fp_offset, pc, fd, *rcvtimeo, deadline)) {
            *deadline = os_real_time() + *rcvtimeo;
        }
    }
}

/* Wait until descriptor fd (with expected generation gen) may be readable,
 * polling in 20 ms slices so thread interrupts and fd reuse end the wait.
 * Returns 0 when ready to retry reading, or a negative OS error code. */
static long wait_fd_readable(struct thread *th, long fd, uint64_t gen, int has_deadline,
                             int64_t deadline, int is_pipe)
{
    for (;;) {
        int64_t slice = interruptible_slice(th, has_deadline, deadline);
        unsigned char ready = 0;
        long p;

        if (slice < 0) {
            return (long)slice;
        }
        if (os_fd_generation(fd) != gen) {
            return os_bad_fd_error();
        }
        if (slice == 0) {
            return os_timeout_error();
        }
#ifdef _WIN32
        if (is_pipe) {
            p = os_poll(0, 0, 5000, 0);
            return p < 0 ? p : 0;
        }
#else
        (void)is_pipe;
#endif
        p = os_poll(&fd, 1, slice, &ready);
        if (os_fd_generation(fd) != gen) {
            return os_bad_fd_error();
        }
        if (p < 0) {
            if (os_error_kind(p) == OS_ERROR_INTERRUPTED && !thread_interrupted(th)) {
                continue;
            }
            return p;
        }
        if (p > 0 && ready) {
            return 0;
        }
    }
}

/* Read from a socket descriptor without blocking indefinitely across Lisp
 * thread interrupts or timeouts, while honoring SO_RCVTIMEO across resumes and
 * preventing fd-reuse races across concurrent close. */
static long read_socket_interruptible(struct thread *th, long fd, unsigned char *bytes,
                                      size_t length)
{
    int64_t fp_offset = (int64_t)(th->fp - th->regs.base);
    const unsigned char *pc = th->pc;
    uint64_t gen = os_fd_generation(fd);
    int64_t rcvtimeo = 0, deadline = 0;
    int have_timeout = 0;

    if (gen == 0) {
        clear_read_deadline(th, fp_offset, pc, fd);
        return os_bad_fd_error();
    }
    for (;;) {
        int would_block = 0;
        long n, wait;

        if (thread_interrupted(th)) {
            ensure_read_deadline(th, fp_offset, pc, fd, &have_timeout, &rcvtimeo, &deadline);
            if (rcvtimeo > 0) {
                save_read_deadline(th, fp_offset, pc, fd, rcvtimeo, deadline);
            }
            return os_interrupted_error();
        }
        n = os_socket_read_nonblocking(fd, gen, bytes, length, &would_block);
        if (!would_block) {
            if (n < 0 && os_error_kind(n) == OS_ERROR_INTERRUPTED) {
                if (thread_interrupted(th)) {
                    if (rcvtimeo > 0) {
                        save_read_deadline(th, fp_offset, pc, fd, rcvtimeo, deadline);
                    }
                    return n;
                }
                continue;
            }
            clear_read_deadline(th, fp_offset, pc, fd);
            return n;
        }
        if (!have_timeout) {
            ensure_read_deadline(th, fp_offset, pc, fd, &have_timeout, &rcvtimeo, &deadline);
            clear_read_deadline(th, fp_offset, pc, fd);
        }
        wait = wait_fd_readable(th, fd, gen, rcvtimeo > 0, deadline, 0);
        if (wait < 0) {
            if (os_error_kind(wait) == OS_ERROR_INTERRUPTED) {
                if (rcvtimeo > 0) {
                    save_read_deadline(th, fp_offset, pc, fd, rcvtimeo, deadline);
                }
            } else {
                clear_read_deadline(th, fp_offset, pc, fd);
            }
            return wait;
        }
    }
}

/* Read from a pipe or FIFO descriptor without blocking indefinitely across
 * Lisp thread interrupts or timeouts, while preventing fd-reuse races across
 * concurrent close. */
static long read_pipe_interruptible(struct thread *th, long fd, unsigned char *bytes,
                                    size_t length)
{
    uint64_t gen = os_fd_generation(fd);

    if (gen == 0) {
        return os_bad_fd_error();
    }
    for (;;) {
        int would_block = 0;
        long n, wait;

        if (thread_interrupted(th)) {
            return os_interrupted_error();
        }
        n = os_pipe_read_nonblocking(fd, gen, bytes, length, &would_block);
        if (!would_block) {
            if (n < 0 && os_error_kind(n) == OS_ERROR_INTERRUPTED && !thread_interrupted(th)) {
                continue;
            }
            return n;
        }
        wait = wait_fd_readable(th, fd, gen, 0, 0, 1);
        if (wait < 0) {
            return wait;
        }
    }
}

/* WRITE-BYTES and READ-BYTES: (fd object start end). */
static int transfer(struct thread *th, int reading, value *args, value *result)
{
    value fd = args[0], holder;
    unsigned char local[SAFE_BYTES_LOCAL], *bytes, *copied = 0;
    size_t length;
    int status;
    long n;

    if (!is_fixnum(fd) || fd < make_fixnum(0) || fd > make_fixnum(INT32_MAX)) {
        return prim_type_error(th, fd, MISER_CLASS_FIXNUM);
    }
    /* The OS reports the number of bytes transferred as a signed long. */
    status = prepare_safe_bytes(th, args[1], args[2], args[3], reading, LONG_MAX, local, &bytes,
                                &length, &holder, &copied);
    if (status == PRIM_OK) {
        status = enter_safe_holding(th, holder);
    }
    if (status != PRIM_OK) {
        free(copied);
        return status;
    }
    if (reading) {
        long fd_num = (long)fixnum_value(fd);
        int kind = length > 0 ? os_fd_kind(fd_num) : OS_FD_OTHER;

        if (kind == OS_FD_SOCKET) {
            n = read_socket_interruptible(th, fd_num, bytes, length);
        } else if (kind == OS_FD_PIPE) {
            n = read_pipe_interruptible(th, fd_num, bytes, length);
        } else {
            n = os_read(fd_num, bytes, length);
        }
    } else {
        n = os_write((long)fixnum_value(fd), bytes, length);
    }
    leave_safe_holding(th);
    free(copied);
    *result = n < 0 && os_error_kind(n) == OS_ERROR_INTERRUPTED ? vm.nil : make_fixnum(n);
    return PRIM_OK;
}

/* COLD-BYTES: (offset count). */
static int cold_bytes(struct thread *th, value *args, value *result)
{
    size_t offset, count;
    value v;

    if (!is_fixnum(args[0]) || fixnum_value(args[0]) < 0) {
        return prim_type_error(th, args[0], MISER_CLASS_FIXNUM);
    }
    if (!is_fixnum(args[1]) || fixnum_value(args[1]) < 0) {
        return prim_type_error(th, args[1], MISER_CLASS_FIXNUM);
    }
    if ((uint64_t)fixnum_value(args[0]) >= vm.image.cold_bytes) {
        *result = vm.nil;
        return PRIM_OK;
    }
    offset = (size_t)fixnum_value(args[0]);
    count = vm.image.cold_bytes - offset;
    if ((uint64_t)fixnum_value(args[1]) < count) {
        count = (size_t)fixnum_value(args[1]);
    }
    v = alloc_object(th, MISER_WIDETAG_U8_VECTOR, count);
    if (!v) {
        return prim_heap_error(th, count + 2 * WORD_BYTES);
    }
    memcpy(obj(v) + 1, vm.image.cold + offset, count);
    *result = v;
    return PRIM_OK;
}

/* MAKE-TEMPLATE: (name frame-size constants bytecode). */
static int make_template(struct thread *th, value *args, value *result)
{
    size_t n, length, words;
    value *p;

    if (!is_fixnum(args[1]) || (uint64_t)fixnum_value(args[1]) > SIZE_MAX / WORD_BYTES) {
        return prim_type_error(th, args[1], MISER_CLASS_FIXNUM);
    }
    if (!is_type(args[2], MISER_WIDETAG_SIMPLE_VECTOR)) {
        return prim_type_error(th, args[2], MISER_CLASS_SIMPLE_VECTOR);
    }
    if (!is_type(args[3], MISER_WIDETAG_U8_VECTOR)) {
        return prim_type_error(th, args[3], MISER_CLASS_U8_VECTOR);
    }
    n = header_length(obj(args[2])[0]);
    length = header_length(obj(args[3])[0]);
    words = MISER_TEMPLATE_FIXED_WORDS + n + (length + 7) / 8;
    p = alloc_raw(th, words, make_header(MISER_WIDETAG_TEMPLATE, 0, n));
    if (!p) {
        return heap_exhausted(th, words);
    }
    p[MISER_TEMPLATE_NAME] = args[0];
    p[MISER_TEMPLATE_FRAME_SIZE] = args[1];
    p[MISER_TEMPLATE_BYTECODE_LENGTH] = make_fixnum((int64_t)length);
    p[MISER_TEMPLATE_DEBUG_INFO] = vm.nil;
    p[MISER_TEMPLATE_FLAGS] = make_fixnum(0);
    memcpy(p + MISER_TEMPLATE_FIXED_WORDS, obj(args[2]) + 1, n * WORD_BYTES);
    if (length) {
        p[words - 1] = 0;
        memcpy(p + MISER_TEMPLATE_FIXED_WORDS + n, obj(args[3]) + 1, length);
    }
    *result = tag_pointer(p, MISER_FUNCTION_LOWTAG);
    return PRIM_OK;
}

/* HEAP-STATISTICS. A region of the heap counts as allocated when a
 * thread takes it, so the space left in this thread's regions does not. */
static int heap_statistics(struct thread *th, value *result)
{
    value v = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 6);
    size_t unused = (th->small.limit - th->small.ptr) + (th->medium.limit - th->medium.ptr) +
                    (th->conses.limit - th->conses.ptr);
    size_t allocated;

    if (!v) {
        return heap_exhausted(th, 7);
    }
    world_lock();
    allocated = vm.heap.allocated > unused ? vm.heap.allocated - unused : 0;
    obj(v)[1] = make_fixnum((int64_t)allocated);
    obj(v)[2] = make_fixnum((int64_t)(vm.heap.total_allocated + allocated));
    obj(v)[3] = make_fixnum((int64_t)vm.heap.live);
    obj(v)[4] = make_fixnum((int64_t)vm.heap.collections);
    obj(v)[5] = make_fixnum(vm.heap.gc_time);
    obj(v)[6] = make_fixnum((int64_t)heap_committed());
    world_unlock();
    *result = v;
    return PRIM_OK;
}

static int room_statistics(struct thread *th, value detailed_arg, value *result)
{
    uint64_t out[ROOM_DETAILED_WORDS];
    size_t n = detailed_arg != vm.nil ? ROOM_DETAILED_WORDS : ROOM_SUMMARY_WORDS;
    size_t i;
    value v;

    gc_room_statistics(th, detailed_arg, out);
    v = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, n);
    if (!v) {
        return heap_exhausted(th, n + 1);
    }
    for (i = 0; i < n; i++) {
        obj(v)[1 + i] = clamped_fixnum(out[i]);
    }
    *result = v;
    return PRIM_OK;
}

/* WRITE-IMAGE (path function flags control-stack-size). */
static int write_image(struct thread *th, value *args, value *result)
{
    value path = args[0], function = args[1];
    unsigned flags;
    uint64_t stack_mb;
    char *name;
    long code;

    if (!is_type(path, MISER_WIDETAG_STRING)) {
        return prim_type_error(th, path, MISER_CLASS_SIMPLE_STRING);
    }
    if (!is_function(function)) {
        return prim_type_error(th, function, MISER_CLASS_FUNCTION);
    }
    if (!is_fixnum(args[2])) {
        return prim_type_error(th, args[2], MISER_CLASS_FIXNUM);
    }
    flags = (unsigned)(fixnum_value(args[2]) &
                       (MISER_IMAGE_OMIT_COLD | MISER_IMAGE_OMIT_DOCSTRINGS |
                        MISER_IMAGE_OMIT_SOURCES | MISER_IMAGE_OMIT_LAMBDA_LISTS));
    if (!is_fixnum(args[3]) || !valid_stack_size((uint64_t)fixnum_value(args[3]))) {
        return prim_type_error(th, args[3], MISER_CLASS_FIXNUM);
    }
    stack_mb = (uint64_t)fixnum_value(args[3]);
    name = c_string(path);
    code = os_invalid();
    if (name) {
        world_lock();
        stop_world(th);
        code = image_save(name, function, flags, stack_mb);
        start_world();
        world_unlock();
        free(name);
    }
    *result = make_fixnum(code);
    return PRIM_OK;
}

/* The function, return pc, and frame of the caller of the frame at fp. */
static value *caller(struct thread *th, value *fp, value *fn, int64_t *pc)
{
    *fn = fp[MISER_FRAME_CALLER_FUNCTION];
    *pc = fixnum_value(fp[MISER_FRAME_RETURN_PC]);
    return th->regs.base + fixnum_value(fp[MISER_FRAME_CALLER_FP]);
}

/* FRAMES: (start count), for backtraces. Frame 0 is the one running
 * CALL-PRIM, whose state SAVE() stored; the base frame's caller is NIL. */
static int frames(struct thread *th, value *args, value *result)
{
    value fn = th->fn, f, *fp = th->fp, *p, v;
    int64_t pc = th->pc - template_code(template_of(fn)), q;
    uint64_t skip, want;
    size_t n, i;

    if (!is_fixnum(args[0]) || word_less(args[0], 0)) {
        return prim_type_error(th, args[0], MISER_CLASS_FIXNUM);
    }
    if (!is_fixnum(args[1]) || word_less(args[1], 0)) {
        return prim_type_error(th, args[1], MISER_CLASS_FIXNUM);
    }
    for (skip = (uint64_t)fixnum_value(args[0]); skip > 0 && fn != vm.nil; skip--) {
        fp = caller(th, fp, &fn, &pc);
    }
    want = (uint64_t)fixnum_value(args[1]);
    for (n = 0, f = fn, p = fp; n < want && f != vm.nil; n++) {
        p = caller(th, p, &f, &q);
    }
    v = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 2 * n);
    if (!v) {
        return heap_exhausted(th, layout_words(MISER_WIDETAG_SIMPLE_VECTOR, 2 * n));
    }
    for (i = 0; i < n; i++) {
        obj(v)[1 + 2 * i] = fn;
        obj(v)[2 + 2 * i] = make_fixnum(pc);
        fp = caller(th, fp, &fn, &pc);
    }
    *result = v;
    return PRIM_OK;
}

/* THREAD-FRAMES: (buffer depth). As for a collection, stopped and safe
 * threads have saved their registers. Don't allocate until they resume. */
static int thread_frames(struct thread *th, value *args, value *result)
{
    struct thread *t;
    value *buffer;
    size_t capacity, used = 0;
    uint64_t depth;

    if (!is_type(args[0], MISER_WIDETAG_SIMPLE_VECTOR)) {
        return prim_type_error(th, args[0], MISER_CLASS_SIMPLE_VECTOR);
    }
    if (!is_fixnum(args[1]) || fixnum_value(args[1]) <= 0) {
        return prim_type_error(th, args[1], MISER_CLASS_FIXNUM);
    }
    buffer = obj(args[0]) + 1;
    capacity = header_length(obj(args[0])[0]);
    depth = (uint64_t)fixnum_value(args[1]);
    world_lock();
    sample_world(th);
    for (t = vm.threads; t; t = t->next) {
        value fn, *fp;
        int64_t pc;
        size_t count, n;

        if (t == th || t->state == THREAD_EXITED || t->sp == t->regs.base) {
            continue;
        }
        if (capacity - used < 5) {
            break;
        }
        buffer[used++] = make_fixnum(t->id);
        store(&buffer[used++], t->state == THREAD_SAFE ? vm.t : vm.nil);
        count = used++;
        fn = t->sampled_fn;
        if (fn && fn != vm.nil) {
            store(&buffer[used++], tag_pointer(template_of(fn), MISER_FUNCTION_LOWTAG));
            buffer[used++] = make_fixnum(t->sample_us);
        } else {
            store(&buffer[used++], vm.nil);
            buffer[used++] = make_fixnum(0);
        }
        fn = t->fn;
        fp = t->fp;
        pc = t->pc - template_code(template_of(fn));
        for (n = 0; n < depth && fn != vm.nil; n++) {
            if (capacity - used < 2) {
                goto done;
            }
            store(&buffer[used++], tag_pointer(template_of(fn), MISER_FUNCTION_LOWTAG));
            buffer[used++] = make_fixnum(pc);
            fp = caller(t, fp, &fn, &pc);
        }
        buffer[count] = make_fixnum(fn == vm.nil ? (int64_t)n : -(int64_t)n);
    }
done:
    *result = t ? vm.nil : make_fixnum((int64_t)used);
    for (t = vm.threads; t; t = t->next) {
        t->sampled_fn = 0;
    }
    start_world();
    world_unlock();
    return PRIM_OK;
}

/* Walk the two stacks in lockstep. The caller of the primitive's frame
 * is frame zero, as in (FRAMES 1 ...). Only export reachable tags. */
static int frame_catches(struct thread *th, value *result)
{
    value *floor = th->ctl.base + th->exit_floor * ENTRY_WORDS;
    value *entry, *fp = th->fp, v;
    size_t n = 0, depth = 0, i = 1;

    for (entry = th->csp; entry > floor;) {
        entry -= ENTRY_WORDS;
        if (entry[ENTRY_KIND] == make_fixnum(KIND_CATCH) &&
            fixnum_value(entry[ENTRY_FP]) < fp - th->regs.base) {
            n++;
        }
    }
    v = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 2 * n);
    if (!v) {
        return heap_exhausted(th, layout_words(MISER_WIDETAG_SIMPLE_VECTOR, 2 * n));
    }
    for (entry = th->csp; entry > floor;) {
        entry -= ENTRY_WORDS;
        if (entry[ENTRY_KIND] != make_fixnum(KIND_CATCH)) {
            continue;
        }
        while (fp - th->regs.base > fixnum_value(entry[ENTRY_FP])) {
            fp = th->regs.base + fixnum_value(fp[MISER_FRAME_CALLER_FP]);
            depth++;
        }
        if (depth) {
            obj(v)[i++] = make_fixnum((int64_t)depth - 1);
            obj(v)[i++] = entry[ENTRY_DATUM];
        }
    }
    *result = v;
    return PRIM_OK;
}

int prim_call(struct thread *th, unsigned prim, value *args, value *result)
{
    int integer = (prim >= MISER_PRIM_INTEGER_ADD && prim <= MISER_PRIM_FLOAT_DECODE) ||
                  prim == MISER_PRIM_INTEGER_GCD;

    if (prim >= MISER_PRIM_JIT_AVAILABLE_P && prim <= MISER_PRIM_JIT_DEBUG_INFO) {
#ifdef MISER_JIT
        return jit_prim(th, prim, args, result);
#else
        *result = vm.nil;
        return PRIM_OK;
#endif
    }
    if ((prim >= MISER_PRIM_FOREIGN_LIBRARY_OPEN && prim <= MISER_PRIM_FOREIGN_CALLBACK) ||
        prim == MISER_PRIM_FFI_INFO || prim == MISER_PRIM_FOREIGN_CALL_VAR ||
        prim == MISER_PRIM_FOREIGN_LAST_ERROR || prim == MISER_PRIM_FOREIGN_CALL_STRUCT) {
        return ffi_prim(th, prim, args, result);
    }
    if (integer || (prim >= MISER_PRIM_FLOAT_ADD && prim <= MISER_PRIM_FLOAT_CLASSIFY) ||
        prim == MISER_PRIM_FLOAT_COMPLEX || prim == MISER_PRIM_COMPLEX_PART) {
        unsigned i, n = prim_arg_counts[prim];
        int status;

        if (th->nhandles > THREAD_HANDLES - n) {
            return MISER_TRAP_CONTROL_STACK_EXHAUSTED;
        }
        for (i = 0; i < n; i++) {
            handle_push(th, args[i]);
        }
        status = integer ? integer_prim(th, prim, args, result) : float_prim(th, prim, args, result);
        handle_pop(th, n);
        return status;
    }
    switch (prim) {
    case MISER_PRIM_WRITE_BYTES:
    case MISER_PRIM_READ_BYTES:
        return transfer(th, prim == MISER_PRIM_READ_BYTES, args, result);
    case MISER_PRIM_REPLACE_BYTES:
        return replace_bytes(th, args, result);
    case MISER_PRIM_COMPARE_BYTES:
        return compare_bytes(th, args, result);
    case MISER_PRIM_FNV1A_BYTES:
        return fnv1a_bytes(th, args, result);
    case MISER_PRIM_CLOS_LOOKUP_1:
        return clos_lookup(args, 1, result);
    case MISER_PRIM_CLOS_LOOKUP_2:
        return clos_lookup(args, 2, result);
    case MISER_PRIM_PROBE_TABLE:
        return probe_table(args, result);
    case MISER_PRIM_SHA256:
        return sha256_prim(th, args, result);
    case MISER_PRIM_REBASE_IMAGE:
        return rebase_image_prim(th, args, result);
    case MISER_PRIM_EXIT:
        if (!is_fixnum(args[0])) {
            return prim_type_error(th, args[0], MISER_CLASS_FIXNUM);
        }
        th->exit_code = (int)(fixnum_value(args[0]) & 0xFF);
        return PRIM_EXIT;
    case MISER_PRIM_GC:
        gc_collect_all(th, args[0] != vm.nil);
        *result = vm.nil;
        return PRIM_OK;
    case MISER_PRIM_WEAKEN_FROM_ROOTS:
        *result = gc_weaken_from_roots(th, args[0]) == 0 ? vm.t : vm.nil;
        return PRIM_OK;
    case MISER_PRIM_WRITE_IMAGE:
        return write_image(th, args, result);
    case MISER_PRIM_HEAP_STATISTICS:
        return heap_statistics(th, result);
    case MISER_PRIM_ROOM_STATISTICS:
        return room_statistics(th, args[0], result);
    case MISER_PRIM_RELOCATION_COUNTER:
        *result = make_fixnum(relocation_counter());
        return PRIM_OK;
    case MISER_PRIM_COLD_BYTES:
        return cold_bytes(th, args, result);
    case MISER_PRIM_FLOAT_TRAPS:
        if (args[0] != vm.nil &&
            (!is_fixnum(args[0]) ||
             args[0] > make_fixnum(MISER_FLOAT_TRAP_OVERFLOW | MISER_FLOAT_TRAP_INVALID |
                                   MISER_FLOAT_TRAP_DIVISION_BY_ZERO))) {
            return prim_type_error(th, args[0], MISER_CLASS_FIXNUM);
        }
        *result = make_fixnum(th->float_traps);
        if (args[0] != vm.nil) {
            th->float_traps = (unsigned)fixnum_value(args[0]);
        }
        return PRIM_OK;
    case MISER_PRIM_CLEANUP_DEPTH:
        *result = make_fixnum((int64_t)th->cleanup_depth);
        return PRIM_OK;
    case MISER_PRIM_SET_CLEANUP_DEPTH:
        if (!is_fixnum(args[0]) || fixnum_value(args[0]) < 0 ||
            (uint64_t)fixnum_value(args[0]) > SIZE_MAX) {
            return prim_type_error(th, args[0], MISER_CLASS_FIXNUM);
        }
        th->cleanup_depth = (size_t)fixnum_value(args[0]);
        *result = args[0];
        return PRIM_OK;
    case MISER_PRIM_MAKE_STACK:
    case MISER_PRIM_SWITCH_STACK:
    case MISER_PRIM_RELEASE_STACK:
    case MISER_PRIM_STACK_STATE:
    case MISER_PRIM_MIGRATE_STACK:
    case MISER_PRIM_FIBER_CLEANUP_HOLD:
        return fiber_prim(th, prim, args, result);
    case MISER_PRIM_MAKE_THREAD:
    case MISER_PRIM_JOIN_THREAD:
    case MISER_PRIM_CURRENT_THREAD:
    case MISER_PRIM_THREAD_YIELD:
    case MISER_PRIM_INTERRUPT_THREAD:
    case MISER_PRIM_PARK:
    case MISER_PRIM_PARK_PRECISE:
    case MISER_PRIM_UNPARK:
    case MISER_PRIM_COMPARE_AND_SWAP:
    case MISER_PRIM_CAS_SYMBOL_VALUE:
    case MISER_PRIM_ATOMIC_ADD:
    case MISER_PRIM_MEMORY_BARRIER:
        return thread_prim(th, prim, args, result);
    case MISER_PRIM_SYMBOL_VALUE:
    case MISER_PRIM_SET_SYMBOL_VALUE:
        if (!is_type(args[0], MISER_WIDETAG_SYMBOL)) {
            return prim_type_error(th, args[0], MISER_CLASS_SYMBOL);
        }
        if (prim == MISER_PRIM_SET_SYMBOL_VALUE) {
            store(special_cell(th, args[0]), args[1]);
            *result = args[1];
        } else {
            *result = word_load(special_cell(th, args[0]));
        }
        return PRIM_OK;
    case MISER_PRIM_SYMBOL_GLOBAL_P:
        if (!is_type(args[0], MISER_WIDETAG_SYMBOL)) {
            return prim_type_error(th, args[0], MISER_CLASS_SYMBOL);
        }
        *result = (word_load(obj(args[0])) & HEADER_FLAG(MISER_FLAG_GLOBAL)) ? vm.t : vm.nil;
        return PRIM_OK;
    case MISER_PRIM_SET_SYMBOL_GLOBAL:
        if (!is_type(args[0], MISER_WIDETAG_SYMBOL)) {
            return prim_type_error(th, args[0], MISER_CLASS_SYMBOL);
        }
        world_lock();
        world_yield(th);
        if (args[1] != vm.nil) {
            if (tls_index(args[0]) != 0) {
                *result = vm.nil;
            } else {
                word_fetch_or(obj(args[0]), HEADER_FLAG(MISER_FLAG_GLOBAL));
                *result = vm.t;
            }
        } else {
            word_fetch_and(obj(args[0]), ~HEADER_FLAG(MISER_FLAG_GLOBAL));
            *result = vm.nil;
        }
        world_unlock();
        return PRIM_OK;
    case MISER_PRIM_MAKE_TEMPLATE:
        return make_template(th, args, result);
    case MISER_PRIM_ROOT:
    case MISER_PRIM_SET_ROOT:
        if (!is_fixnum(args[0]) || args[0] >= make_fixnum(MISER_ROOT_COUNT)) {
            return prim_type_error(th, args[0], MISER_CLASS_FIXNUM);
        }
        if (prim == MISER_PRIM_SET_ROOT) {
            word_store(&vm.roots[fixnum_value(args[0])], args[1]);
        }
        *result = word_load(&vm.roots[fixnum_value(args[0])]);
        return PRIM_OK;
    case MISER_PRIM_ADDRESS:
        *result = make_fixnum((int64_t)(args[0] >> 3));
        return PRIM_OK;
    case MISER_PRIM_STRING_FROM_BYTES:
        return string_from_bytes(th, args, result);
    case MISER_PRIM_MAKE_WEAK_VECTOR:
        if (!is_fixnum(args[0]) || word_less(args[0], 0)) {
            return prim_type_error(th, args[0], MISER_CLASS_FIXNUM);
        }
        if (!is_fixnum(args[1]) || args[1] < make_fixnum(MISER_WEAKNESS_ELEMENT) ||
            args[1] > make_fixnum(MISER_WEAKNESS_KEY_OR_VALUE)) {
            return prim_type_error(th, args[1], MISER_CLASS_FIXNUM);
        }
        *result = alloc_object(th, MISER_WIDETAG_WEAK_VECTOR, (uint64_t)fixnum_value(args[0]));
        if (!*result) {
            return prim_heap_error(th, layout_bytes(MISER_WIDETAG_WEAK_VECTOR,
                                                    (uint64_t)fixnum_value(args[0])));
        }
        obj(*result)[0] |= (value)fixnum_value(args[1])
                           << (MISER_HEADER_FLAGS_SHIFT + MISER_WEAKNESS_SHIFT);
        return PRIM_OK;
    case MISER_PRIM_FILL_VECTOR:
        return fill_vector(th, args, result);
    case MISER_PRIM_REPLACE_VECTOR:
        return replace_vector(th, args, result);
    case MISER_PRIM_BIT_BOOLE:
        return bit_boole(th, args, result);
    case MISER_PRIM_FRAMES:
        return frames(th, args, result);
    case MISER_PRIM_THREAD_FRAMES:
        return thread_frames(th, args, result);
    case MISER_PRIM_FRAME_CATCHES:
        return frame_catches(th, result);
    default:
        return sys_prim(th, prim, args, result);
    }
}
