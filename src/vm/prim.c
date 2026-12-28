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
            view->version = string_version(s);
            if (view->version & 1) {
                void *mutex = string_mutex(s);

                os_mutex_lock(mutex);
                os_mutex_unlock(mutex);
                continue;
            }
            if ((word_load(&p[0]) & mask) != flags) {
                continue;
            }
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

/* Whether the bytes of the string s that were read after string_snapshot
 * returned view are all of one moment. A writer changes the version of an ASCII
 * string, and the layout of another one, before and after its stores. */
int string_unchanged(value s, const struct string_view *view)
{
    atomic_thread_fence(memory_order_acquire);
    if (view->ascii) {
        return word_load(&vm.string_versions[string_lock_index(s)].number) == view->version;
    }
    if (view->holder == s && (word_load(obj(s)) & HEADER_FLAG(MISER_FLAG_INDIRECT))) {
        return 0;
    }
    return word_load(view->index_slot) == view->layout;
}

/* Reading a string that other threads may change: between read_string and
 * read_done, view describes its bytes; if read_done returns 0, the string has
 * changed, and the caller reads it again. After some tries it gets a copy, so
 * that writers cannot keep it from finishing, and a thread that reads several
 * strings never holds the mutex of one. end_read releases the copy. */
struct string_read {
    value string;
    unsigned tries;
    unsigned char *copy;
    struct string_view view;
};

#define STRING_READS 4

static void begin_read(struct string_read *r, value s)
{
    r->string = s;
    r->tries = 0;
    r->copy = 0;
}

static void read_string(struct string_read *r)
{
    void *mutex;

    if (r->copy) {
        return;
    }
    if (r->tries >= STRING_READS) {
        mutex = string_mutex(r->string);
        os_mutex_lock(mutex);
        string_snapshot(r->string, &r->view);
        r->copy = malloc(r->view.length + 1);
        if (r->copy) {
            memcpy(r->copy, r->view.bytes, r->view.length);
            r->view.bytes = r->copy;
            r->view.index_slot = 0;
        }
        os_mutex_unlock(mutex);
        if (r->copy) {
            return;
        }
    }
    string_snapshot(r->string, &r->view);
}

static int read_done(struct string_read *r)
{
    if (r->copy || string_unchanged(r->string, &r->view)) {
        return 1;
    }
    r->tries++;
    return 0;
}

static void end_read(struct string_read *r)
{
    free(r->copy);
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

uint32_t utf8_decode(const unsigned char *s)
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
 * remember it. An index in the layout word would give another start,
 * but nothing builds one yet. */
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
    if (is_type(index, MISER_WIDETAG_U64_VECTOR)) {
        size_t idx_off = (size_t)obj(index)[1 + i / MISER_STRING_INDEX_STRIDE];

        if (idx_off <= length) {
            at = idx_off;
            from = i - i % MISER_STRING_INDEX_STRIDE;
        }
    }
    if (last && last->offset <= length &&
        (last->character > i ? last->character - i : i - last->character) < i - from) {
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

void string_remember(struct thread *th, value s, size_t i, size_t offset)
{
    string_remember_layout(th, s, string_layout(s), i, offset);
}

value string_layout(value s)
{
    struct string_view view;

    string_snapshot(s, &view);
    return view.layout;
}

value string_new_layout(value s)
{
    value old = string_layout(s);
    int64_t epoch = is_fixnum(old) && fixnum_value(old) >= 0
                        ? (fixnum_value(old) >> STRING_WRITE_BITS) + 1
                        : 1;

    return make_fixnum(epoch << STRING_WRITE_BITS);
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

int prim_heap_error(struct thread *th, uint64_t bytes)
{
    th->trap_args[0] = make_fixnum((int64_t)(bytes > MISER_MOST_POSITIVE_FIXNUM
                                              ? MISER_MOST_POSITIVE_FIXNUM : bytes));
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

/* What a string primitive does to the characters it copies. */
enum { MAP_COPY, MAP_UPCASE, MAP_DOWNCASE, MAP_REVERSE };
/* Copies of at most this many bytes need no memory from malloc. */
enum { SHORT_STRING = 256 };

#define EACH_BYTE(b) (UINT64_C(0x0101010101010101) * (b))

static inline uint64_t load_word(const unsigned char *p)
{
    uint64_t w;

    memcpy(&w, p, sizeof w);
    return w;
}

/* Byte b, which follows byte before of a string, in the other case if it is a
 * letter that CHAR-UPCASE (or CHAR-DOWNCASE if down) changes: an ASCII letter,
 * or one of U+00C0 to U+00FE, whose encodings differ in the second byte. */
static inline unsigned change_case(unsigned before, unsigned b, int down)
{
    unsigned from = down ? 0 : 0x20;

    if (b < 0x80) {
        return b - ('A' + from) < 26 ? b ^ 0x20 : b;
    }
    return before == 0xC3 && b - (0x80 + from) < 31 && b != 0x97 + from ? b ^ 0x20 : b;
}

/* The same for eight ASCII characters at once. */
static inline uint64_t change_word_case(uint64_t w, int down)
{
    unsigned first = down ? 'A' : 'a';
    uint64_t letters = (w + EACH_BYTE(0x80 - first)) & ~(w + EACH_BYTE(0x80 - first - 26));

    return w ^ ((letters & EACH_BYTE(0x80)) >> 2);
}

static void map_case(unsigned char *s, size_t n, int down)
{
    size_t i = 0;
    unsigned before = 0;

    while (i < n) {
        if (n - i >= sizeof(uint64_t)) {
            uint64_t w = load_word(s + i);

            if (!(w & EACH_BYTE(0x80))) {
                w = change_word_case(w, down);
                memcpy(s + i, &w, sizeof w);
                i += sizeof w;
                before = 0;
                continue;
            }
        }
        {
            unsigned b = s[i];

            s[i++] = (unsigned char)change_case(before, b, down);
            before = b;
        }
    }
}

/* Reverse the characters of the n bytes at s: all bytes, then those of each
 * encoding, whose first byte is now the last. */
static void reverse_characters(unsigned char *s, size_t n)
{
    size_t i, j, start = 0;

    for (i = 0, j = n; i + 1 < j; i++) {
        unsigned char b = s[i];

        s[i] = s[--j];
        s[j] = b;
    }
    for (i = 0; i < n; i++) {
        if ((s[i] & 0xC0) == 0x80) {
            continue;
        }
        for (j = i + 1; start + 1 < j; start++) {
            unsigned char b = s[start];

            s[start] = s[--j];
            s[j] = b;
        }
        start = i + 1;
    }
}

static int ascii_bytes(const unsigned char *s, size_t n)
{
    uint64_t bits = 0;
    size_t i;

    if (n < sizeof bits) {
        for (i = 0; i < n; i++) {
            bits |= s[i];
        }
    } else {
        for (i = 0; i + sizeof bits <= n; i += sizeof bits) {
            bits |= load_word(s + i);
        }
        bits |= load_word(s + n - sizeof bits);
    }
    return !(bits & EACH_BYTE(0x80));
}

static size_t count_encodings(const unsigned char *s, size_t n)
{
    size_t i, count = 0;

    for (i = 0; i < n; i++) {
        count += (s[i] & 0xC0) != 0x80;
    }
    return count;
}

/* Return a new string of the n bytes at s, which no other thread sees. They
 * come from object, and are whole encodings if valid. */
static int new_string(struct thread *th, value object, const unsigned char *s, size_t n,
                      int valid, value *result)
{
    size_t i, k, chars;
    value *p;

    if (ascii_bytes(s, n)) {
        *result = alloc_object(th, MISER_WIDETAG_STRING, n);
        if (!*result) {
            return heap_exhausted(th, layout_words(MISER_WIDETAG_STRING, n));
        }
        if (n) {
            memcpy(obj(*result) + 1, s, n);
        }
        return PRIM_OK;
    }
    for (i = 0; !valid && i < n; i += k) {
        /* Most are ASCII characters or encodings of two bytes. */
        k = s[i] < 0x80 ? 1
            : s[i] >= 0xC2 && s[i] < 0xE0 && i + 1 < n && (s[i + 1] & 0xC0) == 0x80
                ? 2 : utf8_valid(s + i, n - i, 1);
        if (!k) {
            return prim_type_error(th, object, MISER_CLASS_SIMPLE_STRING);
        }
    }
    chars = count_encodings(s, n);
    p = alloc_raw(th, 3 + (n + 8) / 8, make_header(MISER_WIDETAG_STRING, 0, chars));
    if (!p) {
        return heap_exhausted(th, 3 + (n + 8) / 8);
    }
    p[1] = make_fixnum((int64_t)n);
    p[2] = vm.nil;
    p[2 + (n + 8) / 8] = 0;
    memcpy(p + 3, s, n);
    *result = tag_pointer(p, MISER_OBJECT_LOWTAG);
    return PRIM_OK;
}

/* STRING-FROM-BYTES: (object start end). The bytes must be WTF-8 in its
 * canonical form, so that equal strings have equal bytes. Copy the slice
 * before validating and allocating: another thread can mutate object, and
 * allocating can collect an old string buffer. */
static int string_from_bytes(struct thread *th, value *args, value *result)
{
    unsigned char short_copy[SHORT_STRING], *copy = short_copy, *bytes;
    value object = args[0], holder;
    size_t n;
    int status;

    do {
        status = byte_range(th, object, args[1], args[2], 0, &bytes, &n, &holder);
        if (status != PRIM_OK) {
            return status;
        }
        if (n > sizeof short_copy) {
            if (copy != short_copy) {
                free(copy);
            }
            copy = malloc(n);
            if (!copy) {
                return prim_heap_error(th, n);
            }
        }
        if (n) {
            memcpy(copy, bytes, n);
        }
    } while (inline_string_moved(object, holder));
    status = new_string(th, object, copy, n, 0, result);
    if (copy != short_copy) {
        free(copy);
    }
    return status;
}

/* SUBSTRING: (string start end), or the whole STRING with characters start to
 * end mapped. The offsets of the characters are found with the bytes, since
 * another thread can store a character with a longer encoding. */
static int substring(struct thread *th, value string, value start, value end, int map,
                     value *result)
{
    unsigned char short_copy[SHORT_STRING], *copy = short_copy;
    struct string_view view;
    void *mutex = 0;
    size_t length, from, to, n;
    int status, tries;

    if (!is_type(string, MISER_WIDETAG_STRING)) {
        return prim_type_error(th, string, MISER_CLASS_SIMPLE_STRING);
    }
    length = header_length(word_load(obj(string)));
    if (end == vm.nil) {
        end = make_fixnum((int64_t)length);
    }
    status = prim_check_range(th, string, start, end, length);
    if (status != PRIM_OK) {
        return status;
    }
    from = (size_t)fixnum_value(start);
    to = (size_t)fixnum_value(end);
    for (tries = 0;; tries++) {
        string_snapshot(string, &view);
        if (!view.ascii || tries == STRING_READS) {
            mutex = string_mutex(string);
            os_mutex_lock(mutex);
            string_snapshot(string, &view);
        }
        if (!view.ascii) {
            from = from ? string_view_offset(th, string, &view, from) : 0;
            to = to == length ? view.length : string_view_offset(th, string, &view, to);
        }
        n = map == MAP_COPY ? to - from : view.length;
        if (n > sizeof short_copy && copy == short_copy) {
            copy = malloc(n);
            if (!copy) {
                copy = short_copy;
                status = prim_heap_error(th, n);
            }
        }
        if (status == PRIM_OK && n) {
            memcpy(copy, view.bytes + (map == MAP_COPY ? from : 0), n);
        }
        if (mutex) {
            os_mutex_unlock(mutex);
        } else if (status == PRIM_OK && !string_unchanged(string, &view)) {
            /* It may not be ASCII by now, and longer. */
            if (copy != short_copy) {
                free(copy);
                copy = short_copy;
            }
            continue;
        }
        break;
    }
    if (status == PRIM_OK) {
        if (map == MAP_REVERSE) {
            reverse_characters(copy + from, to - from);
        } else if (map != MAP_COPY) {
            map_case(copy + from, to - from, map == MAP_DOWNCASE);
        }
        status = new_string(th, string, copy, n, 1, result);
    }
    if (copy != short_copy) {
        free(copy);
    }
    return status;
}

/* CONCATENATED-STRING: (strings). */
static int concatenated_string(struct thread *th, value strings, value *result)
{
    unsigned char short_copy[SHORT_STRING], *copy = short_copy;
    struct string_view view;
    size_t n, k, done;
    value tail;
    int status, tries, good;

    *result = vm.nil;
    for (tries = 0;; tries++) {
        int locked = tries == STRING_READS;

        /* Another thread can store wider characters. In the end leave room for
         * the widest ones, and lock each string. */
        n = done = 0;
        for (tail = strings; is_cons(tail); tail = word_load(&obj(tail)[1])) {
            value string = word_load(&obj(tail)[0]);

            if (!is_type(string, MISER_WIDETAG_STRING)) {
                return PRIM_OK;
            }
            if (locked) {
                k = 4 * header_length(word_load(obj(string)));
            } else {
                string_bytes(string, &k);
            }
            n += k;
        }
        if (n > sizeof short_copy && !(copy = malloc(n))) {
            return prim_heap_error(th, n);
        }
        good = 1;
        for (tail = strings; is_cons(tail) && good; tail = word_load(&obj(tail)[1])) {
            value string = word_load(&obj(tail)[0]);

            if (!is_type(string, MISER_WIDETAG_STRING)) {
                good = 0;
                break;
            }
            if (locked) {
                os_mutex_lock(string_mutex(string));
            }
            string_snapshot(string, &view);
            k = view.length;
            good = k <= n - done;
            if (good) {
                memcpy(copy + done, view.bytes, k);
                done += k;
                good = string_unchanged(string, &view);
            }
            if (locked) {
                os_mutex_unlock(string_mutex(string));
            }
        }
        if (good || locked) {
            break;
        }
        if (copy != short_copy) {
            free(copy);
            copy = short_copy;
        }
    }
    /* Not good after all if another thread changed the list. */
    status = good ? new_string(th, strings, copy, done, 1, result) : PRIM_OK;
    if (copy != short_copy) {
        free(copy);
    }
    return status;
}

/* STRING-FROM-ELEMENTS: (vector count). */
static int string_from_elements(struct thread *th, value vector, value count, value *result)
{
    unsigned char short_copy[SHORT_STRING], *copy = short_copy, *out;
    size_t n, i;
    int status = PRIM_OK;

    if (!is_type(vector, MISER_WIDETAG_SIMPLE_VECTOR)) {
        return prim_type_error(th, vector, MISER_CLASS_SIMPLE_VECTOR);
    }
    status = prim_check_range(th, vector, make_fixnum(0), count, header_length(obj(vector)[0]));
    if (status != PRIM_OK) {
        return status;
    }
    n = (size_t)fixnum_value(count);
    if (4 * n > sizeof short_copy && !(copy = malloc(4 * n))) {
        return prim_heap_error(th, 4 * n);
    }
    *result = vm.nil;
    for (i = 0, out = copy; i < n; i++) {
        value x = word_load(&obj(vector)[1 + i]);

        if (!is_character(x)) {
            break;
        }
        out = utf8_encode(character_code(x), out);
    }
    if (i == n) {
        status = new_string(th, vector, copy, (size_t)(out - copy), 1, result);
    }
    if (copy != short_copy) {
        free(copy);
    }
    return status;
}

/* FILLED-STRING: (length character). */
static int filled_string(struct thread *th, value length, value character, value *result)
{
    unsigned char encoding[4];
    unsigned char *bytes;
    size_t n, k, done;
    value *p;

    if (!is_fixnum(length) || word_less(length, 0)) {
        return prim_type_error(th, length, MISER_CLASS_FIXNUM);
    }
    if (!is_character(character)) {
        return prim_type_error(th, character, MISER_CLASS_CHARACTER);
    }
    if ((uint64_t)fixnum_value(length) > SIZE_MAX / 8) {
        return prim_heap_error(th, SIZE_MAX);
    }
    n = (size_t)fixnum_value(length);
    k = (size_t)(utf8_encode(character_code(character), encoding) - encoding);
    if (k == 1 || !n) {
        *result = alloc_object(th, MISER_WIDETAG_STRING, n);
        if (!*result) {
            return prim_heap_error(th, layout_bytes(MISER_WIDETAG_STRING, n));
        }
        if (n && encoding[0]) {
            memset(obj(*result) + 1, encoding[0], n);
        }
        return PRIM_OK;
    }
    p = alloc_raw(th, 3 + (n * k + 8) / 8, make_header(MISER_WIDETAG_STRING, 0, n));
    if (!p) {
        return heap_exhausted(th, 3 + (n * k + 8) / 8);
    }
    p[1] = make_fixnum((int64_t)(n * k));
    p[2] = vm.nil;
    p[2 + (n * k + 8) / 8] = 0;
    bytes = (unsigned char *)(p + 3);
    memcpy(bytes, encoding, k);
    for (done = k; done < n * k; done *= 2) {
        memcpy(bytes + done, bytes, done < n * k - done ? done : n * k - done);
    }
    *result = tag_pointer(p, MISER_OBJECT_LOWTAG);
    return PRIM_OK;
}

/* WRITE-BYTES and READ-BYTES: (fd object start end). The bytes are in
 * *holder: object, or the buffer of the string object. NIL as end stands for
 * all bytes from start, whose number another thread can change if it stores
 * characters. */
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
    if (end == vm.nil && !into) {
        end = make_fixnum((int64_t)n);
    }
    if (prim_check_range(th, object, start, end, n) != PRIM_OK) {
        return MISER_TRAP_INDEX_OUT_OF_BOUNDS;
    }
    *bytes += fixnum_value(start);
    *length = (size_t)(fixnum_value(end) - fixnum_value(start));
    return PRIM_OK;
}

/* REPLACE-BYTES: (target target-start source source-start source-end). */
int replace_bytes(struct thread *th, value *args, value *result)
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
int compare_bytes(struct thread *th, value *args, value *result)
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

/* As byte_range, but start and end are indexes of characters if object is a
 * string. They are looked up in the bytes that this returns, so a character
 * that another thread stores with a longer encoding cannot come between.
 * range_done(object, r) tells whether what was read is good. */
static int character_range(struct thread *th, value object, value start, value end,
                           const unsigned char **bytes, size_t *length, struct string_read *r)
{
    size_t characters, from, to;

    if (!is_type(object, MISER_WIDETAG_STRING)) {
        r->view.ascii = 1;
        return byte_range(th, object, start, end, 0, (unsigned char **)bytes, length,
                          &r->view.holder);
    }
    characters = header_length(word_load(obj(object)));
    if (end == vm.nil) {
        end = make_fixnum((int64_t)characters);
    }
    if (prim_check_range(th, object, start, end, characters) != PRIM_OK) {
        return MISER_TRAP_INDEX_OUT_OF_BOUNDS;
    }
    from = (size_t)fixnum_value(start);
    to = (size_t)fixnum_value(end);
    read_string(r);
    if (!r->view.ascii) {
        from = from ? string_view_offset(th, object, &r->view, from) : 0;
        to = to == characters ? r->view.length : string_view_offset(th, object, &r->view, to);
        to = to < from ? from : to;
    }
    *bytes = r->view.bytes + from;
    *length = to - from;
    return PRIM_OK;
}

static int range_done(value object, struct string_read *r)
{
    return !is_type(object, MISER_WIDETAG_STRING) || read_done(r);
}

/* ENCODE-STRING: (target target-start string start end). */
int encode_string(struct thread *th, value *args, value *result)
{
    struct string_read r;
    const unsigned char *from;
    size_t fill, room, n;
    int status;

    if (!is_type(args[0], MISER_WIDETAG_U8_VECTOR)) {
        return prim_type_error(th, args[0], MISER_CLASS_U8_VECTOR);
    }
    room = header_length(obj(args[0])[0]);
    status = prim_check_range(th, args[0], args[1], make_fixnum((int64_t)room), room);
    if (status != PRIM_OK) {
        return status;
    }
    if (!is_type(args[2], MISER_WIDETAG_STRING)) {
        return prim_type_error(th, args[2], MISER_CLASS_SIMPLE_STRING);
    }
    fill = (size_t)fixnum_value(args[1]);
    begin_read(&r, args[2]);
    do {
        status = character_range(th, args[2], args[3], args[4], &from, &n, &r);
        if (status != PRIM_OK) {
            return status;
        }
        if (n <= room - fill) {
            memcpy((unsigned char *)(obj(args[0]) + 1) + fill, from, n);
        }
    } while (!read_done(&r));
    end_read(&r);
    *result = make_fixnum(n <= room - fill ? (int64_t)(fill + n) : -(int64_t)n);
    return PRIM_OK;
}

/* COMPARE-STRINGS: (a a-start a-end b b-start b-end folded). */
int compare_strings(struct thread *th, value *args, value *result)
{
    int folded = args[6] != vm.nil, order;
    struct string_read view_a, view_b;
    const unsigned char *a, *b;
    size_t len_a, len_b, common, i;
    int status;

    begin_read(&view_a, args[0]);
    begin_read(&view_b, args[3]);
    do {
        status = character_range(th, args[0], args[1], args[2], &a, &len_a, &view_a);
        if (status != PRIM_OK) {
            return status;
        }
        status = character_range(th, args[3], args[4], args[5], &b, &len_b, &view_b);
        if (status != PRIM_OK) {
            return status;
        }
        common = len_a < len_b ? len_a : len_b;
        order = len_a < len_b ? -1 : len_a > len_b;
        for (i = 0; i < common; i++) {
            unsigned x, y;

            while (common - i >= sizeof(uint64_t)) {
                uint64_t v = load_word(a + i), w = load_word(b + i);

                if (v != w && (!folded || ((v | w) & EACH_BYTE(0x80)) ||
                               change_word_case(v, 0) != change_word_case(w, 0))) {
                    break;
                }
                i += sizeof v;
            }
            if (i == common) {
                break;
            }
            x = a[i];
            y = b[i];
            if (folded && x != y) {
                /* Only letters have differed, so 0xC3 is before both or neither. */
                x = change_case(i ? a[i - 1] : 0, x, 0);
                y = change_case(i ? b[i - 1] : 0, y, 0);
            }
            if (x != y) {
                order = x < y ? -1 : 1;
                break;
            }
        }
        /* The index of the character that byte i of a is part of. */
        if (!view_a.view.ascii) {
            i = i < len_a ? count_encodings(a, i + 1) - 1 : count_encodings(a, len_a);
        }
    } while (!range_done(args[0], &view_a) || !range_done(args[3], &view_b));
    end_read(&view_a);
    end_read(&view_b);
    *result = make_fixnum(order * ((int64_t)i + 1));
    return PRIM_OK;
}

/* FOLDED-HASH: (string), the hash for EQUALP, which hashes a vector of the
 * same characters alike: src/kernel/hash-tables.lisp mixes them so. */
static int folded_hash(struct thread *th, value string, value *result)
{
    struct string_read r;
    const unsigned char *s;
    size_t n, i;
    uint32_t hash;

    if (!is_type(string, MISER_WIDETAG_STRING)) {
        return prim_type_error(th, string, MISER_CLASS_SIMPLE_STRING);
    }
    begin_read(&r, string);
    do {
        read_string(&r);
        s = r.view.bytes;
        n = r.view.length;
        hash = 0;
        for (i = 0; i < n;) {
            uint32_t code = s[i];

            if (code < 0x80) {
                code = change_case(0, code, 0);
                i++;
            } else {
                code = utf8_decode_bounded(s + i, n - i);
                code -= code - 0xE0 < 31 && code != 0xF7 ? 32 : 0;
                i += utf8_length(s[i]);
            }
            hash = hash * 31 + code;
        }
    } while (!read_done(&r));
    end_read(&r);
    *result = make_fixnum((int64_t)(hash & 0xFFFFFFF));
    return PRIM_OK;
}

/* Whether the simple strings a and b have the same characters. */
int same_string(value a, value b)
{
    const value mask = HEADER_FLAG(MISER_FLAG_ASCII) | HEADER_FLAG(MISER_FLAG_INDIRECT);
    struct string_read ra, rb;
    value va, vb;
    const unsigned char *s, *t;
    size_t n, m;
    int same, ascii;

    if (a == b) {
        return 1;
    }
    begin_read(&ra, a);
    begin_read(&rb, b);
    do {
        value h, g;

        va = string_version(a);
        vb = string_version(b);
        h = word_load_acquire(obj(a));
        g = word_load_acquire(obj(b));

        ascii = !((va | vb) & 1) && !ra.tries && !rb.tries &&
                (h & mask) == HEADER_FLAG(MISER_FLAG_ASCII) &&
                (g & mask) == HEADER_FLAG(MISER_FLAG_ASCII);
        if (ascii) {
            n = header_length(h);
            m = header_length(g);
            s = (const unsigned char *)(obj(a) + 1);
            t = (const unsigned char *)(obj(b) + 1);
        } else {
            read_string(&ra);
            read_string(&rb);
            s = ra.view.bytes;
            t = rb.view.bytes;
            n = ra.view.length;
            m = rb.view.length;
        }
        if (n != m) {
            same = 0;
        } else if (n - sizeof(uint64_t) <= 24) {
            /* 8 to 32 bytes; the last word can overlap the one before. */
            uint64_t difference = load_word(s + n - 8) ^ load_word(t + n - 8);
            size_t i;

            for (i = 0; i + 8 < n; i += 8) {
                difference |= load_word(s + i) ^ load_word(t + i);
            }
            same = !difference;
        } else if (n < sizeof(uint64_t)) {
            size_t i = 0;

            while (i < n && s[i] == t[i]) {
                i++;
            }
            same = i == n;
        } else {
            same = !memcmp(s, t, n);
        }
        if (ascii) {
            atomic_thread_fence(memory_order_acquire);
            if (word_load(&vm.string_versions[string_lock_index(a)].number) == va &&
                word_load(&vm.string_versions[string_lock_index(b)].number) == vb) {
                return same;
            }
            ra.tries = rb.tries = 1;
            continue;
        }
    } while (ascii || !read_done(&ra) || !read_done(&rb));
    end_read(&ra);
    end_read(&rb);
    return same;
}

/* COUNT-CHARACTERS: (object start end). */
int count_characters(struct thread *th, value *args, value *result)
{
    value holder;
    unsigned char *bytes;
    size_t length, count;
    int status;

    do {
        status = byte_range(th, args[0], args[1], args[2], 0, &bytes, &length, &holder);
        if (status != PRIM_OK) {
            return status;
        }
        count = count_encodings(bytes, length);
    } while (inline_string_moved(args[0], holder));
    *result = make_fixnum((int64_t)count);
    return PRIM_OK;
}

/* READS-AS-WRITTEN: (string quoted). */
static int reads_as_written(struct thread *th, value *args, value *result)
{
    struct string_read r;
    const unsigned char *bytes;
    size_t length, i;
    int plain;

    begin_read(&r, args[0]);
    do {
        int status = character_range(th, args[0], make_fixnum(0), vm.nil, &bytes, &length, &r);

        if (status != PRIM_OK) {
            return status;
        }
        if (args[1] != vm.nil) {
            plain = !memchr(bytes, '"', length) && !memchr(bytes, '\\', length);
        } else {
            plain = length > 0 && bytes[0] >= 'A' && bytes[0] <= 'Z';
            for (i = 1; plain && i < length; i++) {
                unsigned char c = bytes[i];

                plain = (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '-' ||
                        (c && strchr("+*/%&=<>!?$_.^~@{}[]", c));
            }
        }
    } while (!read_done(&r));
    end_read(&r);
    *result = plain ? vm.t : vm.nil;
    return PRIM_OK;
}

/* SEARCH-STRING: (a a-start a-end b b-start b-end folded from-end). */
int search_string(struct thread *th, value *args, value *result)
{
    int folded = args[6] != vm.nil, from_end = args[7] != vm.nil;
    struct string_read view_a, view_b;
    const unsigned char *a, *b;
    size_t n, m, i, k;
    int status;

    begin_read(&view_a, args[0]);
    begin_read(&view_b, args[3]);
    do {
        status = character_range(th, args[0], args[1], args[2], &a, &n, &view_a);
        if (status != PRIM_OK) {
            return status;
        }
        status = character_range(th, args[3], args[4], args[5], &b, &m, &view_b);
        if (status != PRIM_OK) {
            return status;
        }
        *result = vm.nil;
        for (k = 0; n <= m && k <= m - n; k++) {
            size_t j = 0;
            unsigned before = 0;

            i = from_end ? m - n - k : k;
            if (folded) {
                while (j < n && change_case(before, a[j], 0) == change_case(before, b[i + j], 0)) {
                    before = a[j++];
                }
            } else if (!n || (a[0] == b[i] && a[n - 1] == b[i + n - 1] && !memcmp(a, b + i, n))) {
                j = n;
            }
            if (j == n) {
                i = is_type(args[3], MISER_WIDETAG_STRING) ? count_encodings(b, i) : i;
                *result = make_fixnum((int64_t)i);
                break;
            }
        }
    } while (!range_done(args[0], &view_a) || !range_done(args[3], &view_b));
    end_read(&view_a);
    end_read(&view_b);
    return PRIM_OK;
}

/* The 32-bit FNV-1a hash. tape.lisp has the same for the build host. */
uint32_t name_hash(const unsigned char *bytes, size_t length)
{
    uint32_t hash = 2166136261u;
    size_t i;

    for (i = 0; i < length; i++) {
        hash = (hash ^ bytes[i]) * 16777619u;
    }
    return hash;
}

/* Whether length bytes are the encoding of the simple string s. */
static int has_bytes(value s, const unsigned char *bytes, size_t length)
{
    struct string_read r;
    int same;

    begin_read(&r, s);
    do {
        read_string(&r);
        same = r.view.length == length && !memcmp(r.view.bytes, bytes, length);
    } while (!read_done(&r));
    end_read(&r);
    return same;
}

/* The symbol whose name has these bytes, with that hash, in a symbol table, or
 * the fixnum 0. src/kernel/packages.lisp describes both kinds of tables; other
 * threads can add symbols to one that is read. */
static value table_symbol(value table, const unsigned char *bytes, size_t n, uint32_t hash)
{
    size_t length;
    int packed;
    uint32_t size, i, probes;

    if (!is_type(table, MISER_WIDETAG_SIMPLE_VECTOR)) {
        return make_fixnum(0);
    }
    length = header_length(obj(table)[0]);
    packed = !(length & 1);
    size = (uint32_t)(packed ? length : length - 1);
    if (!size) {
        return make_fixnum(0);
    }
    i = packed ? hash % size : hash & (size - 1);
    for (probes = 0; probes < size; probes++) {
        value symbol = word_load_acquire(&obj(table)[1 + !packed + i]);

        if (symbol == make_fixnum(0)) {
            break;
        }
        if (is_type(symbol, MISER_WIDETAG_SYMBOL) &&
            (uint32_t)header_info(word_load(obj(symbol))) == hash) {
            value name = word_load(&obj(symbol)[MISER_SYMBOL_NAME]);

            if (is_type(name, MISER_WIDETAG_STRING) && has_bytes(name, bytes, n)) {
                return symbol;
            }
        }
        i = i + 1 == size ? 0 : i + 1;
    }
    return make_fixnum(0);
}

/* Bytes start to end of a name, to the last if end is NIL. The caller tests
 * range_done(object, r) when it is done with them. */
static int name_range(struct thread *th, value object, value start, value end,
                      const unsigned char **bytes, size_t *length, struct string_read *r)
{
    unsigned char *from;
    int status;

    if (is_type(object, MISER_WIDETAG_STRING)) {
        read_string(r);
        if (end == vm.nil) {
            end = make_fixnum((int64_t)r->view.length);
        }
        if (prim_check_range(th, object, start, end, r->view.length) != PRIM_OK) {
            end_read(r);
            return MISER_TRAP_INDEX_OUT_OF_BOUNDS;
        }
        *bytes = r->view.bytes + fixnum_value(start);
        *length = (size_t)(fixnum_value(end) - fixnum_value(start));
        return PRIM_OK;
    }
    status = byte_range(th, object, start, end, 0, &from, length, &r->view.holder);
    *bytes = from;
    return status;
}

/* FIND-IN-TABLE: (table name hash). */
int find_in_table(struct thread *th, value *args, value *result)
{
    struct string_read r;

    if (!is_type(args[0], MISER_WIDETAG_SIMPLE_VECTOR)) {
        return prim_type_error(th, args[0], MISER_CLASS_SIMPLE_VECTOR);
    }
    if (!is_type(args[1], MISER_WIDETAG_STRING)) {
        return prim_type_error(th, args[1], MISER_CLASS_SIMPLE_STRING);
    }
    if (!is_fixnum(args[2])) {
        return prim_type_error(th, args[2], MISER_CLASS_FIXNUM);
    }
    begin_read(&r, args[1]);
    do {
        read_string(&r);
        *result = table_symbol(args[0], r.view.bytes, r.view.length, (uint32_t)fixnum_value(args[2]));
    } while (!read_done(&r));
    end_read(&r);
    return PRIM_OK;
}

/* The words of a package that hold these slots. */
enum {
    PACKAGE_USE_LIST = MISER_PACKAGE_USE_LIST_SLOT + 2,
    PACKAGE_INTERNAL = MISER_PACKAGE_INTERNAL_SLOT + 2,
    PACKAGE_EXTERNAL = MISER_PACKAGE_EXTERNAL_SLOT + 2
};

/* FIND-SYMBOL: (package name start end). SYMBOL-STATUS returns where it was:
 * 0 nowhere, 1 external, 2 internal, 3 inherited. */
int find_symbol(struct thread *th, value *args, value *result)
{
    value package = args[0], none = make_fixnum(0), symbol, tail;
    const unsigned char *bytes;
    struct string_read r;
    unsigned where;
    size_t length;
    uint32_t hash;
    int status;

    if (!is_type(package, MISER_WIDETAG_STRUCTURE_INSTANCE) ||
        header_info(word_load(obj(package))) + 1 < PACKAGE_EXTERNAL) {
        return prim_type_error(th, package, MISER_CLASS_FIXNUM);
    }
    /* The caller has read the count of finished updates, and reads that of
     * started ones next. */
    atomic_thread_fence(memory_order_acquire);
    begin_read(&r, args[1]);
    do {
        status = name_range(th, args[1], args[2], args[3], &bytes, &length, &r);
        if (status != PRIM_OK) {
            return status;
        }
        hash = name_hash(bytes, length);
        where = 1;
        symbol = table_symbol(word_load_acquire(&obj(package)[PACKAGE_EXTERNAL]),
                              bytes, length, hash);
        if (symbol == none) {
            where = 2;
            symbol = table_symbol(word_load_acquire(&obj(package)[PACKAGE_INTERNAL]),
                                  bytes, length, hash);
        }
        if (symbol == none) {
            where = 3;
            tail = word_load_acquire(&obj(package)[PACKAGE_USE_LIST]);
            for (; symbol == none && is_cons(tail); tail = word_load_acquire(&obj(tail)[1])) {
                value used = word_load_acquire(&obj(tail)[0]);

                symbol = table_symbol(word_load_acquire(&obj(used)[PACKAGE_EXTERNAL]),
                                      bytes, length, hash);
            }
        }
    } while (!range_done(args[1], &r));
    end_read(&r);
    atomic_thread_fence(memory_order_acquire);
    th->symbol_status = symbol == none ? 0 : where;
    *result = symbol;
    return PRIM_OK;
}

/* FIND-NAMED: (table name start end). */
int find_named(struct thread *th, value *args, value *result)
{
    const unsigned char *bytes;
    struct string_read r;
    size_t length, mask, i, probes;
    value table = args[0];
    int status;

    if (!is_type(table, MISER_WIDETAG_SIMPLE_VECTOR) || header_length(obj(table)[0]) < 2) {
        return prim_type_error(th, table, MISER_CLASS_SIMPLE_VECTOR);
    }
    mask = header_length(obj(table)[0]) / 2 - 1;
    atomic_thread_fence(memory_order_acquire);
    begin_read(&r, args[1]);
    do {
        status = name_range(th, args[1], args[2], args[3], &bytes, &length, &r);
        if (status != PRIM_OK) {
            return status;
        }
        *result = vm.nil;
        i = name_hash(bytes, length) & mask;
        for (probes = 0; probes <= mask; probes++, i = (i + 1) & mask) {
            value name = word_load_acquire(&obj(table)[1 + 2 * i]);

            if (!is_type(name, MISER_WIDETAG_STRING)) {
                break;
            }
            if (has_bytes(name, bytes, length)) {
                *result = word_load(&obj(table)[2 + 2 * i]);
                break;
            }
        }
    } while (!range_done(args[1], &r));
    end_read(&r);
    return PRIM_OK;
}

/* PROBE-STRING: (vector index mask slot key). Return the word of vector, the
 * pairs of an EQUAL hash table, that holds the simple string key; -1 - the
 * empty slot of index where the search from slot ended; or NIL if another
 * kind of key is there or the table changed, for the Lisp code to look at. */
int probe_string(struct thread *th, value *args, value *result)
{
    value vector = args[0], index = args[1], key = args[4];
    size_t length, mask, slot, tries;
    const void *entries;
    unsigned w;

    *result = vm.nil;
    if (!is_type(vector, MISER_WIDETAG_SIMPLE_VECTOR) || !is_type(key, MISER_WIDETAG_STRING) ||
        !is_headered(index) || !is_fixnum(args[2] | args[3])) {
        return prim_type_error(th, key, MISER_CLASS_SIMPLE_STRING);
    }
    w = widetag_of(index);
    mask = (size_t)fixnum_value(args[2]);
    slot = (size_t)fixnum_value(args[3]) & mask;
    if (mask >= header_length(obj(index)[0]) ||
        (w != MISER_WIDETAG_U8_VECTOR && w != MISER_WIDETAG_U16_VECTOR &&
         w != MISER_WIDETAG_U32_VECTOR)) {
        return PRIM_OK;
    }
    entries = obj(index) + 1;
    length = header_length(obj(vector)[0]);
    /* The index has room, unless another thread is changing the table. */
    for (tries = 0; tries <= mask; tries++, slot = (slot + 1) & mask) {
        size_t entry = w == MISER_WIDETAG_U8_VECTOR ? ((const uint8_t *)entries)[slot]
                       : w == MISER_WIDETAG_U16_VECTOR ? ((const uint16_t *)entries)[slot]
                       : ((const uint32_t *)entries)[slot];
        value other;

        if (!entry) {
            *result = make_fixnum(-1 - (int64_t)slot);
            return PRIM_OK;
        }
        if (2 * entry > length) {
            return PRIM_OK;
        }
        other = word_load_acquire(&obj(vector)[2 * entry - 1]);
        if (other == key || (is_type(other, MISER_WIDETAG_STRING) && same_string(key, other))) {
            *result = make_fixnum((int64_t)(2 * entry - 1));
            return PRIM_OK;
        }
        if (!is_type(other, MISER_WIDETAG_STRING) && !is_type(other, MISER_WIDETAG_SYMBOL)) {
            return PRIM_OK;
        }
    }
    return PRIM_OK;
}

/* NAME-HASH: (object start end). */
int hash_name(struct thread *th, value *args, value *result)
{
    const unsigned char *bytes;
    struct string_read r;
    size_t length;
    int status;

    begin_read(&r, args[0]);
    do {
        status = name_range(th, args[0], args[1], args[2], &bytes, &length, &r);
        if (status != PRIM_OK) {
            return status;
        }
        *result = make_fixnum((int64_t)name_hash(bytes, length));
    } while (!range_done(args[0], &r));
    end_read(&r);
    return PRIM_OK;
}

/* The words of a hash table that hold these slots. */
enum {
    TABLE_SIZE = MISER_HASH_TABLE_SIZE_SLOT + 2,
    TABLE_INDEX = MISER_HASH_TABLE_INDEX_SLOT + 2,
    TABLE_EPOCH = MISER_HASH_TABLE_EPOCH_SLOT + 2,
    TABLE_ADDRESS = MISER_HASH_TABLE_ADDRESS_SLOT + 2,
    TABLE_LOCK = MISER_HASH_TABLE_LOCK_SLOT + 2,
    TABLE_PROBE = MISER_HASH_TABLE_PROBE_SLOT + 2
};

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

/* PROBE-TABLE: (table vector key). As %EQ-PROBE and %STRING-PROBE, for the
 * tables and keys that need nothing else. */
int probe_table(struct thread *th, value *args, value *result)
{
    value table = args[0], vector = args[1], key = args[2], index, size, kind, code;
    size_t length, mask, slot, tries;
    const void *entries;
    uint64_t hash;
    unsigned w;

    *result = vm.nil;
    if (!is_type(table, MISER_WIDETAG_STRUCTURE_INSTANCE) ||
        header_info(word_load(obj(table))) + 1 < TABLE_PROBE ||
        word_load(&obj(table)[TABLE_LOCK]) != vm.nil) {
        return PRIM_OK;
    }
    if (!is_type(vector, MISER_WIDETAG_SIMPLE_VECTOR)) {
        if (vector == vm.nil) {
            *result = make_fixnum(-1);
        }
        return PRIM_OK;
    }
    kind = word_load(&obj(table)[TABLE_PROBE]);
    index = word_load_acquire(&obj(table)[TABLE_INDEX]);
    size = word_load(&obj(table)[TABLE_SIZE]);
    if (kind == make_fixnum(0) || !is_headered(index) || !is_fixnum(size)) {
        return PRIM_OK;
    }
    if (is_type(key, MISER_WIDETAG_SYMBOL)) {
        hash = header_info(word_load(obj(key))) & HASH_BITS;
    } else if (is_fixnum(key)) {
        hash = (uint64_t)fixnum_value(key) & HASH_BITS;
    } else if ((key & MISER_IMMEDIATE_SUBTAG_MASK) == MISER_CHARACTER_SUBTAG) {
        hash = key >> MISER_IMMEDIATE_PAYLOAD_SHIFT;
    } else if (kind == make_fixnum(3)) {
        value name[3], probe[5];

        if (!is_type(key, MISER_WIDETAG_STRING)) {
            return PRIM_OK;
        }
        name[0] = key;
        name[1] = make_fixnum(0);
        name[2] = vm.nil;
        if (hash_name(th, name, &code) != PRIM_OK) {
            return PRIM_OK;
        }
        probe[0] = vector;
        probe[1] = index;
        probe[2] = size - make_fixnum(1);
        probe[3] = make_fixnum((int64_t)scramble((uint64_t)fixnum_value(code) & HASH_BITS));
        probe[4] = key;
        return probe_string(th, probe, result);
    } else if (is_cons(key) ||
               (is_headered(key) && (kind == make_fixnum(1) || !is_boxed_number(key)))) {
        if (word_load(&obj(table)[TABLE_ADDRESS]) != vm.nil &&
            word_load(&obj(table)[TABLE_EPOCH]) != make_fixnum(relocation_counter())) {
            return PRIM_OK;
        }
        hash = scramble((key >> 3) & HASH_BITS) & HASH_BITS;
    } else {
        return PRIM_OK;
    }
    w = widetag_of(index);
    mask = (size_t)fixnum_value(size) - 1;
    if (mask >= header_length(obj(index)[0]) ||
        (w != MISER_WIDETAG_U8_VECTOR && w != MISER_WIDETAG_U16_VECTOR &&
         w != MISER_WIDETAG_U32_VECTOR)) {
        return PRIM_OK;
    }
    entries = obj(index) + 1;
    length = header_length(obj(vector)[0]);
    slot = scramble(hash) & mask;
    /* The index has room, unless another thread is changing the table. */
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
    value w;

    if (is_headered(v)) {
        unsigned tag = widetag_of(v);

        if (tag == MISER_WIDETAG_STANDARD_INSTANCE) {
            w = word_load_acquire(&obj(v)[MISER_STANDARD_INSTANCE_WRAPPER]);
        } else if (tag == MISER_WIDETAG_STRUCTURE_INSTANCE) {
            value layout = word_load_acquire(&obj(v)[MISER_STRUCTURE_INSTANCE_LAYOUT]);

            if (!is_type(layout, MISER_WIDETAG_STRUCTURE_INSTANCE) ||
                header_info(word_load(obj(layout))) <= MISER_LAYOUT_WRAPPER_SLOT) {
                return vm.nil;
            }
            w = word_load_acquire(
                &obj(layout)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_LAYOUT_WRAPPER_SLOT]);
        } else if (tag == MISER_WIDETAG_FUNCALLABLE_INSTANCE) {
            w = word_load_acquire(&obj(v)[MISER_FUNCALLABLE_INSTANCE_WRAPPER]);
        } else if (tag == MISER_WIDETAG_ARRAY_HEADER) {
            return vm.nil;
        } else {
            size_t idx = v == vm.nil ? 0u : (size_t)tag;

            if (!is_type(builtins, MISER_WIDETAG_SIMPLE_VECTOR) ||
                idx >= header_info(word_load(obj(builtins)))) {
                return vm.nil;
            }
            w = word_load_acquire(&obj(builtins)[1 + idx]);
        }
    } else {
        size_t code;

        if (is_cons(v)) {
            code = MISER_TYPE_CODE_CONS;
        } else if (is_fixnum(v)) {
            code = MISER_TYPE_CODE_FIXNUM;
        } else if (is_flonum(v)) {
            code = MISER_TYPE_CODE_FLONUM;
        } else if (is_character(v)) {
            code = MISER_TYPE_CODE_CHARACTER;
        } else if (is_single_float(v)) {
            code = MISER_TYPE_CODE_SINGLE_FLOAT;
        } else {
            return vm.nil;
        }
        if (!is_type(builtins, MISER_WIDETAG_SIMPLE_VECTOR) ||
            code >= header_info(word_load(obj(builtins)))) {
            return vm.nil;
        }
        w = word_load_acquire(&obj(builtins)[1 + code]);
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

#ifdef MISER_JIT
/* The key of the argument v in a cache, and its hash: the EQL specializer that
 * it matches, or else its wrapper, or 0 if that is for the discriminating
 * function. */
static value native_key(value v, value eqls, value builtins, uint64_t *hash)
{
    value key;

    if (eqls != vm.nil) {
        const value *p = obj(eqls) + 1, *end = p + header_length(p[-1]);

        for (; p < end; p += 3) {
            if (p[0] == v) {
                *hash = (uint64_t)fixnum_value(p[2]);
                return p[1];
            }
        }
    }
    key = clos_current_wrapper(v, builtins);
    if (key == vm.nil) {
        return 0;
    }
    v = word_load(&obj(key)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_WRAPPER_HASH_SLOT]);
    *hash = (uint64_t)fixnum_value(v);
    return is_fixnum(v) ? key : 0;
}

/* The entry in the cache for a call from the frame fp, or 0. The keys are as
 * %CURRENT-KEY finds them, and the place is as for %PROBE. */
value find_by_eql(const struct method_site *m, const value *fp)
{
    value cache = word_load_acquire(m->cell), key[2] = {0, 0}, builtins = tag_pointer((value *)(uintptr_t)(m->builtins - 1), MISER_OBJECT_LOWTAG);
    uint64_t hash = 0, further = 0;
    size_t n = m->argument[1] == UINT32_MAX ? 1 : 2, i, start, mask;

    if (!is_cons(cache) && !is_type(cache, MISER_WIDETAG_SIMPLE_VECTOR)) {
        return 0;
    }
    for (i = 0; i < n; i++) {
        key[i] = native_key(fp[m->argument[i] / WORD_BYTES], m->eqls[i], builtins, i ? &further : &hash);
        if (!key[i]) {
            return 0;
        }
    }
    if (is_cons(cache)) {
        value keys = car(cache);

        return car(keys) == key[0] && (n < 2 || car(cdr(keys)) == key[1]) ? cache : 0;
    }
    mask = header_length(word_load(obj(cache))) - 1;
    start = (size_t)(hash ^ 7 * further) & mask;
    for (i = 0; i <= mask; i++) {
        value entry = word_load(&obj(cache)[1 + ((start + i) & mask)]);

        if (entry == vm.nil) {
            return 0;
        }
        if (car(car(entry)) == key[0] && (n < 2 || car(cdr(car(entry))) == key[1])) {
            return entry;
        }
    }
    return 0;
}
#endif

/* CLOS-LOOKUP-1: (cell builtins arg). Return the cached target on a hit,
 * vm.t when the cache is populated but ARG needs the Lisp wrapper path
 * (array header, condition, obsolete instance, uncached built-in), or vm.nil
 * on a miss or empty/invalidated cache. */
static int clos_lookup_1(value *args, value *result)
{
    value cell = args[0];
    value builtins = args[1];
    value cache = is_cons(cell) ? word_load_acquire(&obj(cell)[0]) : vm.nil;
    value k1;

    if (!is_cons(cache) && !is_type(cache, MISER_WIDETAG_SIMPLE_VECTOR)) {
        *result = vm.nil;
        return PRIM_OK;
    }
    k1 = clos_current_wrapper(args[2], builtins);
    if (k1 == vm.nil) {
        *result = vm.t;
        return PRIM_OK;
    }
    if (is_cons(cache)) {
        value keys = car(cache);

        *result = (is_cons(keys) && car(keys) == k1) ? cdr(cache) : vm.nil;
        return PRIM_OK;
    }
    {
        size_t len = header_length(word_load(obj(cache)));

        if (len != 0 && (len & (len - 1)) == 0) {
            value hv = word_load(&obj(k1)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_WRAPPER_HASH_SLOT]);

            if (is_fixnum(hv)) {
                size_t mask = len - 1;
                size_t start = (size_t)(uint64_t)fixnum_value(hv) & mask;
                size_t i = start;
                value *slots = obj(cache) + 1;

                for (;;) {
                    value entry = word_load(&slots[i]);

                    if (entry == vm.nil) {
                        break;
                    }
                    if (is_cons(entry)) {
                        value keys = car(entry);

                        if (is_cons(keys) && car(keys) == k1) {
                            *result = cdr(entry);
                            return PRIM_OK;
                        }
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

/* CLOS-LOOKUP-2: (cell builtins arg1 arg2). Return the cached target on a hit,
 * vm.t when the cache is populated but either argument needs the Lisp wrapper
 * path, or vm.nil on a miss or empty/invalidated cache. */
static int clos_lookup_2(value *args, value *result)
{
    value cell = args[0];
    value builtins = args[1];
    value cache = is_cons(cell) ? word_load_acquire(&obj(cell)[0]) : vm.nil;
    value k1, k2;

    if (!is_cons(cache) && !is_type(cache, MISER_WIDETAG_SIMPLE_VECTOR)) {
        *result = vm.nil;
        return PRIM_OK;
    }
    k1 = clos_current_wrapper(args[2], builtins);
    if (k1 == vm.nil) {
        *result = vm.t;
        return PRIM_OK;
    }
    k2 = clos_current_wrapper(args[3], builtins);
    if (k2 == vm.nil) {
        *result = vm.t;
        return PRIM_OK;
    }
    if (is_cons(cache)) {
        value keys = car(cache);

        if (is_cons(keys) && car(keys) == k1) {
            value rest = cdr(keys);

            if (is_cons(rest) && car(rest) == k2) {
                *result = cdr(cache);
                return PRIM_OK;
            }
        }
        *result = vm.nil;
        return PRIM_OK;
    }
    {
        size_t len = header_length(word_load(obj(cache)));

        if (len != 0 && (len & (len - 1)) == 0) {
            value hv1 = word_load(&obj(k1)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_WRAPPER_HASH_SLOT]);
            value hv2 = word_load(&obj(k2)[MISER_STRUCTURE_INSTANCE_FIXED_WORDS + MISER_WRAPPER_HASH_SLOT]);

            if (is_fixnum(hv1) && is_fixnum(hv2)) {
                uint64_t h1 = (uint64_t)fixnum_value(hv1);
                uint64_t h2 = (uint64_t)fixnum_value(hv2);
                size_t mask = len - 1;
                size_t start = (size_t)(h1 ^ (7u * h2)) & mask;
                size_t i = start;
                value *slots = obj(cache) + 1;

                for (;;) {
                    value entry = word_load(&slots[i]);

                    if (entry == vm.nil) {
                        break;
                    }
                    if (is_cons(entry)) {
                        value keys = car(entry);

                        if (is_cons(keys) && car(keys) == k1) {
                            value rest = cdr(keys);

                            if (is_cons(rest) && car(rest) == k2) {
                                *result = cdr(entry);
                                return PRIM_OK;
                            }
                        }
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
        long n;

        if (th->cleanup_depth == 0 && (atomic_load(&th->pending) & PENDING_INTERRUPT)) {
            if (!have_timeout) {
                have_timeout = 1;
                if (os_get_socket_option(fd, MISER_SOCKET_RECEIVE_TIMEOUT, &rcvtimeo) == 0 &&
                    rcvtimeo > 0) {
                    if (!find_read_deadline(th, fp_offset, pc, fd, rcvtimeo, &deadline)) {
                        deadline = os_real_time() + rcvtimeo;
                    }
                }
            }
            if (rcvtimeo > 0) {
                save_read_deadline(th, fp_offset, pc, fd, rcvtimeo, deadline);
            }
            return os_interrupted_error();
        }
        n = os_socket_read_nonblocking(fd, gen, bytes, length, &would_block);
        if (!would_block) {
            if (n < 0 && os_error_kind(n) == OS_ERROR_INTERRUPTED) {
                if (th->cleanup_depth == 0 && (atomic_load(&th->pending) & PENDING_INTERRUPT)) {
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
            have_timeout = 1;
            if (os_get_socket_option(fd, MISER_SOCKET_RECEIVE_TIMEOUT, &rcvtimeo) == 0 &&
                rcvtimeo > 0) {
                if (!find_read_deadline(th, fp_offset, pc, fd, rcvtimeo, &deadline)) {
                    deadline = os_real_time() + rcvtimeo;
                }
            }
            clear_read_deadline(th, fp_offset, pc, fd);
        }
        for (;;) {
            int64_t slice = 20000;
            unsigned char ready = 0;
            long p;

            if (th->cleanup_depth == 0 && (atomic_load(&th->pending) & PENDING_INTERRUPT)) {
                if (rcvtimeo > 0) {
                    save_read_deadline(th, fp_offset, pc, fd, rcvtimeo, deadline);
                }
                return os_interrupted_error();
            }
            if (os_fd_generation(fd) != gen) {
                clear_read_deadline(th, fp_offset, pc, fd);
                return os_bad_fd_error();
            }
            if (rcvtimeo > 0) {
                int64_t rem = deadline - os_real_time();

                if (rem <= 0) {
                    clear_read_deadline(th, fp_offset, pc, fd);
                    return os_timeout_error();
                }
                if (rem < slice) {
                    slice = rem;
                }
            }
            p = os_poll(&fd, 1, slice, &ready);
            if (os_fd_generation(fd) != gen) {
                clear_read_deadline(th, fp_offset, pc, fd);
                return os_bad_fd_error();
            }
            if (p < 0) {
                if (os_error_kind(p) == OS_ERROR_INTERRUPTED) {
                    if (th->cleanup_depth == 0 && (atomic_load(&th->pending) & PENDING_INTERRUPT)) {
                        if (rcvtimeo > 0) {
                            save_read_deadline(th, fp_offset, pc, fd, rcvtimeo, deadline);
                        }
                        return p;
                    }
                    continue;
                }
                clear_read_deadline(th, fp_offset, pc, fd);
                return p;
            }
            if (p > 0 && ready) {
                break;
            }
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
        long n;

        if (th->cleanup_depth == 0 && (atomic_load(&th->pending) & PENDING_INTERRUPT)) {
            return os_interrupted_error();
        }
        n = os_pipe_read_nonblocking(fd, gen, bytes, length, &would_block);
        if (!would_block) {
            if (n < 0 && os_error_kind(n) == OS_ERROR_INTERRUPTED &&
                !(th->cleanup_depth == 0 && (atomic_load(&th->pending) & PENDING_INTERRUPT))) {
                continue;
            }
            return n;
        }
        for (;;) {
            long p;

            if (th->cleanup_depth == 0 && (atomic_load(&th->pending) & PENDING_INTERRUPT)) {
                return os_interrupted_error();
            }
            if (os_fd_generation(fd) != gen) {
                return os_bad_fd_error();
            }
#ifdef _WIN32
            p = os_poll(0, 0, 5000, 0);
            if (p < 0) {
                return p;
            }
            break;
#else
            {
                unsigned char ready = 0;

                p = os_poll(&fd, 1, 20000, &ready);
                if (os_fd_generation(fd) != gen) {
                    return os_bad_fd_error();
                }
                if (p < 0) {
                    if (os_error_kind(p) == OS_ERROR_INTERRUPTED &&
                        !(th->cleanup_depth == 0 &&
                          (atomic_load(&th->pending) & PENDING_INTERRUPT))) {
                        continue;
                    }
                    return p;
                }
                if (p > 0 && ready) {
                    break;
                }
            }
#endif
        }
    }
}

/* WRITE-BYTES and READ-BYTES: (fd object start end). */
static int transfer(struct thread *th, int reading, value *args, value *result)
{
    value fd = args[0], holder;
    unsigned char *bytes;
    size_t length;
    int status;
    long n;

    if (!is_fixnum(fd) || fd < make_fixnum(0) || fd > make_fixnum(INT32_MAX)) {
        return prim_type_error(th, fd, MISER_CLASS_FIXNUM);
    }
    status = byte_range(th, args[1], args[2], args[3], reading, &bytes, &length, &holder);
    if (status == PRIM_OK) {
        status = enter_safe_holding(th, holder);
    }
    if (status != PRIM_OK) {
        return status;
    }
    /* The OS reports the number of bytes transferred as a signed long. */
    if (length > LONG_MAX) {
        length = LONG_MAX;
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
    size_t unused = region_unused(&th->small) + region_unused(&th->medium) +
                    region_unused(&th->conses);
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

/* GC-SETTING: (which value). */
static int gc_setting(struct thread *th, value *args, value *result)
{
    int factor = args[0] == make_fixnum(1);
    uint64_t setting;

    if (args[1] != vm.nil && (!is_fixnum(args[1]) || fixnum_value(args[1]) < 0)) {
        return prim_type_error(th, args[1], MISER_CLASS_FIXNUM);
    }
    world_lock();
    if (args[1] != vm.nil) {
        uint64_t v = (uint64_t)fixnum_value(args[1]);

        gc_set_policy(factor ? vm.heap.minimum : v > SIZE_MAX ? SIZE_MAX : (size_t)v,
                      !factor ? vm.heap.percent : v > GC_MAX_PERCENT ? GC_MAX_PERCENT : (unsigned)v);
    }
    setting = factor ? vm.heap.percent : vm.heap.minimum;
    world_unlock();
    *result = make_fixnum((int64_t)(setting > MISER_MOST_POSITIVE_FIXNUM
                                    ? MISER_MOST_POSITIVE_FIXNUM : setting));
    return PRIM_OK;
}

/* SAVE-IMAGE (path function), and WRITE-IMAGE (path function flags
 * control-stack-size). */
static int save_image(struct thread *th, unsigned prim, value *args, value *result)
{
    value path = args[0], function = args[1];
    unsigned flags = 0;
    uint64_t stack_mb = 0;
    char *name;
    long code;

    if (!is_type(path, MISER_WIDETAG_STRING)) {
        return prim_type_error(th, path, MISER_CLASS_SIMPLE_STRING);
    }
    if (!is_function(function)) {
        return prim_type_error(th, function, MISER_CLASS_FUNCTION);
    }
    if (prim == MISER_PRIM_WRITE_IMAGE) {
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
    }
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
    if (prim == MISER_PRIM_SAVE_IMAGE && code == 0) {
        th->exit_code = 0;
        return PRIM_EXIT;
    }
    *result = make_fixnum(prim == MISER_PRIM_SAVE_IMAGE ? -1 : code);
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

static int digit_primitive(unsigned prim)
{
    return prim == MISER_PRIM_INTEGER_DIGITS ||
           (prim >= MISER_PRIM_DIGITS_END && prim <= MISER_PRIM_FLOAT_FIXED);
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
        prim == MISER_PRIM_FLOAT_COMPLEX || prim == MISER_PRIM_COMPLEX_PART || digit_primitive(prim)) {
        unsigned i, n = prim_arg_counts[prim];
        int status;

        if (th->nhandles > THREAD_HANDLES - n) {
            return MISER_TRAP_CONTROL_STACK_EXHAUSTED;
        }
        for (i = 0; i < n; i++) {
            handle_push(th, args[i]);
        }
        status = integer ? integer_prim(th, prim, args, result)
                 : digit_primitive(prim) ? digit_prim(th, prim, args, result)
                                         : float_prim(th, prim, args, result);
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
    case MISER_PRIM_NAME_HASH:
        return hash_name(th, args, result);
    case MISER_PRIM_CLOS_LOOKUP_1:
        return clos_lookup_1(args, result);
    case MISER_PRIM_CLOS_LOOKUP_2:
        return clos_lookup_2(args, result);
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
    case MISER_PRIM_GC_SETTING:
        return gc_setting(th, args, result);
    case MISER_PRIM_WEAKEN_FROM_ROOTS:
        *result = gc_weaken_from_roots(th, args[0]) == 0 ? vm.t : vm.nil;
        return PRIM_OK;
    case MISER_PRIM_SAVE_IMAGE:
    case MISER_PRIM_WRITE_IMAGE:
        return save_image(th, prim, args, result);
    case MISER_PRIM_HEAP_STATISTICS:
        return heap_statistics(th, result);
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
    case MISER_PRIM_SUBSTRING:
        return substring(th, args[0], args[1], args[2], MAP_COPY, result);
    case MISER_PRIM_MAPPED_STRING:
        if (args[1] != make_fixnum(MAP_UPCASE) && args[1] != make_fixnum(MAP_DOWNCASE) &&
            args[1] != make_fixnum(MAP_REVERSE)) {
            return prim_type_error(th, args[1], MISER_CLASS_FIXNUM);
        }
        return substring(th, args[0], args[2], args[3], (int)fixnum_value(args[1]), result);
    case MISER_PRIM_FILLED_STRING:
        return filled_string(th, args[0], args[1], result);
    case MISER_PRIM_SAME_STRING_P:
        if (!is_type(args[0], MISER_WIDETAG_STRING) || !is_type(args[1], MISER_WIDETAG_STRING)) {
            return prim_type_error(th, args[is_type(args[0], MISER_WIDETAG_STRING)],
                                   MISER_CLASS_SIMPLE_STRING);
        }
        *result = same_string(args[0], args[1]) ? vm.t : vm.nil;
        return PRIM_OK;
    case MISER_PRIM_ENCODE_STRING:
        return encode_string(th, args, result);
    case MISER_PRIM_COMPARE_STRINGS:
        return compare_strings(th, args, result);
    case MISER_PRIM_FOLDED_HASH:
        return folded_hash(th, args[0], result);
    case MISER_PRIM_COUNT_CHARACTERS:
        return count_characters(th, args, result);
    case MISER_PRIM_READS_AS_WRITTEN:
        return reads_as_written(th, args, result);
    case MISER_PRIM_SEARCH_STRING:
        return search_string(th, args, result);
    case MISER_PRIM_FIND_IN_TABLE:
        return find_in_table(th, args, result);
    case MISER_PRIM_FIND_SYMBOL:
        return find_symbol(th, args, result);
    case MISER_PRIM_SYMBOL_STATUS:
        *result = make_fixnum((int64_t)th->symbol_status);
        return PRIM_OK;
    case MISER_PRIM_FIND_NAMED:
        return find_named(th, args, result);
    case MISER_PRIM_PROBE_TABLE:
        return probe_table(th, args, result);
    case MISER_PRIM_PROBE_STRING:
        return probe_string(th, args, result);
    case MISER_PRIM_DIVIDE_RATIONALS:
        if (!rational_arithmetic(th, MISER_OP_QUOTIENT, args[0], args[1], result)) {
            *result = vm.nil;
        }
        return PRIM_OK;
    case MISER_PRIM_CONCATENATED_STRING:
        return concatenated_string(th, args[0], result);
    case MISER_PRIM_STRING_FROM_ELEMENTS:
        return string_from_elements(th, args[0], args[1], result);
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
