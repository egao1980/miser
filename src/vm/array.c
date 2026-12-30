/* array.c -- The elements of arrays.
 *
 * The elements of every array are in a data vector: a simple vector, a
 * string, or a specialized vector of bits, integers, or floats. AREF1 and
 * SET-AREF1 find an element of any vector through its array headers, and
 * the primitives FILL-VECTOR and REPLACE-VECTOR change a range of the
 * elements of a data vector, and BIT-BOOLE combines bit vectors. If a
 * replacement changes the length of a character's UTF-8 encoding, the
 * string's bytes move to a buffer with room to spare.
 */

#include <stdlib.h>

#include "miser.h"

_Static_assert(MISER_WIDETAG_S8_VECTOR == MISER_WIDETAG_U8_VECTOR + 1 &&
               MISER_WIDETAG_U16_VECTOR == MISER_WIDETAG_U8_VECTOR + 2 &&
               MISER_WIDETAG_S64_VECTOR == MISER_WIDETAG_U8_VECTOR + 7,
               "integer vectors: u8, s8, u16, s16, u32, s32, u64, s64");

/* A nonfinite product stays nonfinite through addition. Stage the result
 * until checked so Lisp can resume at the first uncommitted record. */
static size_t scaled_add_scalar(unsigned char *dst, const unsigned char *src, size_t step,
                                size_t count, float scale, size_t steps)
{
    size_t i, j;

    for (i = 0; i < count; i++) {
        float x, y, product;

        memcpy(&x, src + i * step, sizeof x);
        memcpy(&y, dst + i * step, sizeof y);
        product = scale * x;
        y += product;
        for (j = 1; j < steps; j++) {
            if (dst == src) {
                product = scale * y;
            }
            y += product;
        }
        if ((single_bits(y) & 0x7fffffff) >= 0x7f800000) {
            return i;
        }
        memcpy(dst + i * step, &y, sizeof y);
    }
    return count;
}

enum { F32_LANES = 16 };

/* Repeated addition on a uniform grid. Within one sign and exponent the
 * spacing is constant. After one addition even a halfway case has rounded
 * to an even significand, so the next increment repeats exactly. Check
 * the endpoint before using that increment. At the lower boundary the
 * spacing can halve, so leave exact powers of two to the ordinary loop.
 * With at most 256 steps of less than 2^23 units, unsigned wraparound
 * cannot land back in the same exponent by accident. */
static int constant_spacing(uint32_t *out, const float *x, const float *delta, size_t steps)
{
    unsigned invalid = 0;

    for (size_t i = 0; i < F32_LANES; i++) {
        float first = x[i] + delta[i];
        float second = first + delta[i];
        uint32_t a = single_bits(x[i]), b = single_bits(first), c = single_bits(second);
        uint32_t end = b + (uint32_t)(steps - 1) * (c - b);
        unsigned changed = ((a ^ b) | (b ^ c) | (b ^ end)) >> 23;
        unsigned boundary = !(end & 0x7fffff);
        unsigned nonfinite = (a & 0x7fffffff) >= 0x7f800000;

        invalid |= changed | boundary | nonfinite;
        out[i] = end;
    }
    return !invalid;
}

/* The compiler sees fixed tile sizes for full blocks and short tails. */
static inline int add_block(unsigned char *dst, const unsigned char *src, size_t lanes,
                            float scale, size_t steps)
{
    float sums[F32_LANES], delta[F32_LANES];
    unsigned largest = 0;
    size_t bytes = lanes * sizeof(float);

    memcpy(delta, src, bytes);
    memcpy(sums, dst, bytes);
    for (size_t i = 0; i < lanes; i++) {
        delta[i] *= scale;
    }
    if (lanes == F32_LANES && steps >= 32 && steps <= 256) {
        uint32_t end[F32_LANES];

        if (constant_spacing(end, sums, delta, steps)) {
            memcpy(dst, end, bytes);
            return 1;
        }
    }
    for (size_t j = 0; j < steps; j++) {
        for (size_t i = 0; i < lanes; i++) {
            sums[i] += delta[i];
        }
    }
    for (size_t i = 0; i < lanes; i++) {
        unsigned magnitude = single_bits(sums[i]) << 1;

        largest = magnitude > largest ? magnitude : largest;
    }
    if (largest >= 0xff000000) {
        return 0;
    }
    memcpy(dst, sums, bytes);
    return 1;
}

static size_t scaled_add(unsigned char *dst, const unsigned char *src, size_t step,
                         size_t count, float scale, size_t steps)
{
    size_t base = 0;

    if (step != sizeof(float) || (steps > 1 && dst == src)) {
        return scaled_add_scalar(dst, src, step, count, scale, steps);
    }
    if (steps == 1) {
        /* Align stores after the vector header or a slice boundary. */
        size_t head = (-(uintptr_t)dst & 15) / sizeof(float);

        if (head && count >= F32_LANES) {
            base = scaled_add_scalar(dst, src, step, head, scale, 1);
            if (base != head) {
                return base;
            }
        }
        for (; count - base >= F32_LANES; base += F32_LANES) {
            if (!add_block(dst + base * step, src + base * step, F32_LANES, scale, 1)) {
                return base;
            }
        }
        for (; count - base >= 4; base += 4) {
            if (!add_block(dst + base * step, src + base * step, 4, scale, 1)) {
                return base;
            }
        }
    } else {
        for (; count - base >= F32_LANES; base += F32_LANES) {
            if (!add_block(dst + base * step, src + base * step, F32_LANES, scale, steps)) {
                return base;
            }
        }
    }
    return base + scaled_add_scalar(dst + base * step, src + base * step, step,
                                    count - base, scale, steps);
}

int f32_kernel(struct thread *th, unsigned prim, value *args, value *result)
{
    uint64_t count, stride, start, length;
    unsigned char *data[2];
    unsigned k, vectors = prim == MISER_PRIM_F32_SUM ? 1 : 2;
    float scalar;
    size_t done, steps = 1;

    for (k = 2; k <= 3; k++) {
        if (!is_fixnum(args[k]) || fixnum_value(args[k]) < 0) {
            return prim_type_error(th, args[k], MISER_CLASS_U32);
        }
    }
    if (!is_single_float(args[4])) {
        return prim_type_error(th, args[4], MISER_CLASS_SINGLE_FLOAT);
    }
    scalar = single_float_value(args[4]);
    stride = (uint64_t)fixnum_value(args[2]);
    count = (uint64_t)fixnum_value(args[3]);
    if (!stride || count > 4096) {
        return prim_index_error(th, args[0], stride ? args[3] : args[2], 4097);
    }
    if (prim == MISER_PRIM_F32_AXPY_STEPS) {
        if (!is_fixnum(args[7]) || fixnum_value(args[7]) <= 0 ||
            fixnum_value(args[7]) > 4096) {
            return prim_type_error(th, args[7], MISER_CLASS_U32);
        }
        steps = (size_t)fixnum_value(args[7]);
        if (steps * count > 4096) {
            return prim_index_error(th, args[0], args[3], 4096 / steps + 1);
        }
    }
    for (k = 0; k < vectors; k++) {
        value v = args[k * 5], index = args[k * 5 + 1];

        if (!is_type(v, MISER_WIDETAG_SINGLE_FLOAT_VECTOR) &&
            !is_type(v, MISER_WIDETAG_U32_VECTOR)) {
            return prim_type_error(th, v, MISER_CLASS_VECTOR);
        }
        length = header_info(obj(v)[0]);
        if (!is_fixnum(index)) {
            return prim_type_error(th, index, MISER_CLASS_FIXNUM);
        }
        start = (uint64_t)fixnum_value(index);
        if (start > length || (count && (start == length ||
                                         count - 1 > (length - 1 - start) / stride))) {
            return prim_index_error(th, v, index, length);
        }
        data[k] = (unsigned char *)(obj(v) + 1) + start * sizeof(float);
    }
    if (prim == MISER_PRIM_F32_SUM) {
        for (k = 0; k < count; k++) {
            float x;

            memcpy(&x, data[0] + k * stride * sizeof(float), sizeof x);
            scalar += x;
        }
        *result = (single_bits(scalar) & 0x7fffffff) >= 0x7f800000 ? vm.nil : make_single_float(scalar);
    } else {
        done = scaled_add(data[0], data[1], stride * sizeof(float), count, scalar, steps);
        *result = make_fixnum((int64_t)done);
    }
    return PRIM_OK;
}

static int element_error(struct thread *th, value datum, value array)
{
    th->trap_args[0] = datum;
    th->trap_args[1] = array;
    return MISER_TRAP_ELEMENT_TYPE_ERROR;
}

/* The number of bytes of an element of a data vector with widetag w that
 * holds integers of 8 to 64 bits or floats. */
static size_t element_bytes(unsigned w)
{
    switch (w) {
    case MISER_WIDETAG_SINGLE_FLOAT_VECTOR:
        return 4;
    case MISER_WIDETAG_DOUBLE_FLOAT_VECTOR:
        return 8;
    default:
        return (size_t)1 << (w - MISER_WIDETAG_U8_VECTOR) / 2;
    }
}

/* The integer x as the bits of an element of n bytes of a vector with
 * widetag w, if it is in the range of the elements. */
static int integer_element(value x, unsigned w, size_t n, uint64_t *bits)
{
    int sign = (w - MISER_WIDETAG_U8_VECTOR) & 1;

    if (n == 8) {
        return integer_word(x, sign, bits);
    }
    if (is_fixnum(x)) {
        int64_t v = fixnum_value(x);
        int64_t limit = (int64_t)1 << (8 * n - sign);

        if (v >= limit || v < (sign ? -limit : 0)) {
            return 0;
        }
        *bits = (uint64_t)v;
        return 1;
    }
    return 0;
}

int element_load(struct thread *th, unsigned w, const unsigned char *b, size_t i, value *result)
{
    uint64_t bits;
    double d;

    if (immediate_element(w, b, i, result)) {
        return PRIM_OK;
    }
    if (w == MISER_WIDETAG_DOUBLE_FLOAT_VECTOR) {
        memcpy(&d, b + i * sizeof d, sizeof d);
        *result = make_double(th, d);
        return *result ? PRIM_OK : prim_heap_error(th, 2 * WORD_BYTES);
    }
    if (w != MISER_WIDETAG_S64_VECTOR && w != MISER_WIDETAG_U64_VECTOR) {
        vm_fatal("invalid numeric vector widetag");
    }
    memcpy(&bits, b + i * sizeof bits, sizeof bits);
    return w == MISER_WIDETAG_S64_VECTOR ? integer_from_s64(th, to_signed(bits), result)
                                         : integer_from_u64(th, bits, result);
}

int element_store(unsigned w, unsigned char *b, size_t i, value x)
{
    size_t n, j;
    uint64_t bits;
    float f;

    switch (w) {
    case MISER_WIDETAG_SINGLE_FLOAT_VECTOR:
        if (!is_single_float(x)) {
            return 0;
        }
        f = single_float_value(x);
        memcpy(b + i * sizeof f, &f, sizeof f);
        return 1;
    case MISER_WIDETAG_DOUBLE_FLOAT_VECTOR:
        if (!is_double_float(x)) {
            return 0;
        }
        bits = double_float_bits(x);
        memcpy(b + i * sizeof bits, &bits, sizeof bits);
        return 1;
    default:
        n = element_bytes(w);
        if (!integer_element(x, w, n, &bits)) {
            return 0;
        }
        b += i * n;
        for (j = 0; j < n; j++) {
            b[j] = (unsigned char)(bits >> 8 * j);
        }
        return 1;
    }
}

/* The element at index i of the data vector v, in *result. */
static int data_ref(struct thread *th, value v, size_t i, value *result)
{
    value *p = obj(v);
    const unsigned char *b = (const unsigned char *)(p + 1);
    unsigned w = header_widetag(p[0]);

    switch (w) {
    case MISER_WIDETAG_SIMPLE_VECTOR:
        *result = word_load(&p[1 + i]);
        return PRIM_OK;
    case MISER_WIDETAG_STRING:
        *result = make_character(string_char(th, v, i));
        return PRIM_OK;
    case MISER_WIDETAG_BIT_VECTOR:
        *result = make_fixnum(word_load(&p[1 + i / 64]) >> i % 64 & 1);
        return PRIM_OK;
    default:
        return element_load(th, w, b, i, result);
    }
}

/* Whether s holds its characters itself, one to a byte. */
static inline int is_inline_ascii(value s)
{
    value mask = HEADER_FLAG(MISER_FLAG_ASCII) | HEADER_FLAG(MISER_FLAG_INDIRECT);

    return (word_load_acquire(obj(s)) & mask) == HEADER_FLAG(MISER_FLAG_ASCII);
}

static void lock_string_pair(value a, value b)
{
    unsigned ia = string_lock_index(a), ib = string_lock_index(b);

    if (ia <= ib) {
        os_mutex_lock(vm.string_locks[ia]);
        if (ia != ib) {
            os_mutex_lock(vm.string_locks[ib]);
        }
    } else {
        os_mutex_lock(vm.string_locks[ib]);
        os_mutex_lock(vm.string_locks[ia]);
    }
}

static void unlock_string_pair(value a, value b)
{
    unsigned ia = string_lock_index(a), ib = string_lock_index(b);

    os_mutex_unlock(vm.string_locks[ia]);
    if (ia != ib) {
        os_mutex_unlock(vm.string_locks[ib]);
    }
}

/* How often a thread reads strings without their mutexes before it takes them. */
#define STRING_READS 4

static value string_version(value s)
{
    return word_load_acquire(&vm.string_versions[string_lock_index(s)].number);
}

/* Between these, a thread reads the strings r->a and r->b, which others may
 * change meanwhile. If finish_reading returns zero, one has changed: what
 * the thread read is of no use, and it starts again. After some tries it
 * holds the mutexes, so that writers can't keep it from finishing. */
void start_reading(struct string_reads *r)
{
    if (r->tries++ == STRING_READS) {
        lock_string_pair(r->a, r->b);
        return;
    }
    r->version_a = string_version(r->a);
    r->version_b = string_version(r->b);
}

int finish_reading(struct string_reads *r)
{
    if (r->tries > STRING_READS) {
        unlock_string_pair(r->a, r->b);
        return 1;
    }
    atomic_thread_fence(memory_order_acquire);
    /* A version is odd while a thread changes the string. */
    return !((r->version_a | r->version_b) & 1) && string_version(r->a) == r->version_a &&
           string_version(r->b) == r->version_b;
}

static value next_string_layout(const struct string_view *view, int moved)
{
    int64_t raw = is_fixnum(view->layout) && fixnum_value(view->layout) >= 0
                      ? fixnum_value(view->layout)
                      : 0;

    if (view->ascii || moved) {
        return make_fixnum(((raw >> STRING_WRITE_BITS) + 1) << STRING_WRITE_BITS);
    }
    return make_fixnum((raw & ~STRING_WRITE_MASK) | ((raw + 1) & STRING_WRITE_MASK));
}

static void write_splice(unsigned char *dst, size_t count, const unsigned char *insert,
                         uint32_t fill_char, size_t bytes)
{
    size_t i;

    if (insert) {
        if (bytes) {
            memcpy(dst, insert, bytes);
        }
        return;
    }
    for (i = 0; i < count; i++) {
        dst = utf8_encode(fill_char, dst);
    }
}

/* Replace characters [start, end) of s with n UTF-8 bytes from insert
 * (or end - start copies of fill_char when insert is NULL). In-place
 * layout edits mark INDEX as -1 while bytes and BYTE_LENGTH change so
 * readers never cache a partial offset. Inline-to-indirect transitions
 * set ASCII | INDIRECT while p[1] and p[2] are written, then clear ASCII. */
static int string_splice(struct thread *th, value s, size_t start, size_t end,
                         const unsigned char *insert, uint32_t fill_char, uint64_t n)
{
    void *mutex = string_mutex(s);
    value b = 0;

    for (;;) {
        struct string_view view;
        value *p, *buffer, layout;
        size_t chars, from, past, words;
        uint64_t total, capacity;
        unsigned char *to;

        os_mutex_lock(mutex);
        p = obj(s);
        string_snapshot(s, &view);
        chars = header_length(word_load(&p[0]));
        from = start == chars ? view.length : string_view_offset(th, s, &view, start);
        past = end == chars ? view.length : string_view_offset(th, s, &view, end);
        total = view.length - (past - from) + n;
        layout = next_string_layout(&view, past - from != n || end - start > 1);

        if (past - from == n) {
            string_write_begin(s);
            if (!view.ascii) {
                int indirect = (word_load(&p[0]) & HEADER_FLAG(MISER_FLAG_INDIRECT)) != 0;
                value *holder = indirect ? obj(word_load(&p[1])) : p;
                size_t index = indirect ? MISER_STRING_BUFFER_INDEX : 2;

                store(holder, index, make_fixnum(-1));
                atomic_thread_fence(memory_order_seq_cst);
                write_splice((unsigned char *)view.bytes + from, end - start, insert, fill_char,
                             (size_t)n);
                store(holder, index, layout);
                string_remember_layout(th, s, layout, end, past);
            } else {
                write_splice((unsigned char *)view.bytes + from, end - start, insert, fill_char,
                             (size_t)n);
            }
            string_write_end(s);
            os_mutex_unlock(mutex);
            return PRIM_OK;
        }

        if ((word_load(&p[0]) & HEADER_FLAG(MISER_FLAG_INDIRECT)) &&
            header_info(obj(word_load(&p[1]))[0]) > total) {
            buffer = obj(word_load(&p[1]));
            to = (unsigned char *)(buffer + MISER_STRING_BUFFER_FIXED_WORDS);
            string_write_begin(s);
            store(buffer, MISER_STRING_BUFFER_INDEX, make_fixnum(-1));
            atomic_thread_fence(memory_order_seq_cst);
            memmove(to + from + (size_t)n, to + past, view.length - past);
            write_splice(to + from, end - start, insert, fill_char, (size_t)n);
            to[(size_t)total] = 0;
            store(buffer, MISER_STRING_BUFFER_BYTE_LENGTH, make_fixnum((int64_t)total));
            store(buffer, MISER_STRING_BUFFER_INDEX, layout);
            string_remember_layout(th, s, layout, end, from + (size_t)n);
            string_write_end(s);
            os_mutex_unlock(mutex);
            return PRIM_OK;
        }

        if (!b || header_info(obj(b)[0]) <= total) {
            capacity = total + total / 2 + 8;
            os_mutex_unlock(mutex);
            if (th->nhandles == THREAD_HANDLES) {
                return MISER_TRAP_CONTROL_STACK_EXHAUSTED;
            }
            handle_push(th, s);
            b = alloc_object(th, MISER_WIDETAG_STRING_BUFFER, capacity);
            handle_pop(th, 1);
            if (!b) {
                return prim_heap_error(th, layout_bytes(MISER_WIDETAG_STRING_BUFFER, capacity));
            }
            continue;
        }

        buffer = obj(b);
        to = (unsigned char *)(buffer + MISER_STRING_BUFFER_FIXED_WORDS);
        memcpy(to, view.bytes, from);
        write_splice(to + from, end - start, insert, fill_char, (size_t)n);
        memcpy(to + from + (size_t)n, view.bytes + past, view.length - past);
        to[(size_t)total] = 0;
        buffer[MISER_STRING_BUFFER_BYTE_LENGTH] = make_fixnum((int64_t)total);
        buffer[MISER_STRING_BUFFER_INDEX] = layout;
        string_write_begin(s);
        if (!(word_load(&p[0]) & HEADER_FLAG(MISER_FLAG_INDIRECT))) {
            words = object_words(p);
            word_fetch_or(&p[0], HEADER_FLAG(MISER_FLAG_ASCII) | HEADER_FLAG(MISER_FLAG_INDIRECT));
            store(p, 1, b);
            if (words > 2) {
                /* The rest of the string's old space becomes an unused
                 * u8-vector, so that the objects stay parseable. */
                word_store(&p[2], make_header(MISER_WIDETAG_U8_VECTOR, 0,
                                              (words - 3) * WORD_BYTES));
            }
            word_fetch_and(&p[0], ~HEADER_FLAG(MISER_FLAG_ASCII));
        } else {
            store(p, 1, b);
        }
        string_write_end(s);
        string_remember_layout(th, s, layout, end, from + (size_t)n);
        os_mutex_unlock(mutex);
        return PRIM_OK;
    }
}

/* Store the character with code c in characters start to end of the
 * string s if that takes no more than writing them: c and s are ASCII,
 * and s holds its own bytes. Return whether it did. */
static int fill_ascii(value s, size_t start, size_t end, uint32_t c)
{
    void *mutex = string_mutex(s);
    int stored = 0;

    if (c < 0x80) {
        os_mutex_lock(mutex);
        if (is_inline_ascii(s)) {
            string_write_begin(s);
            memset((unsigned char *)(obj(s) + 1) + start, (int)c, end - start);
            string_write_end(s);
            stored = 1;
        }
        os_mutex_unlock(mutex);
    }
    return stored;
}

/* Store the character with code c in characters start to end of the
 * string s. */
static int string_fill(struct thread *th, value s, size_t start, size_t end, uint32_t c)
{
    if (fill_ascii(s, start, end, c)) {
        return PRIM_OK;
    }
    return string_splice(th, s, start, end, 0, c, (uint64_t)(end - start) * utf8_size(c));
}

/* Copy the UTF-8 bytes of characters [start, end) of string s into a new
 * heap buffer under s's lock. Set *bytes to its length and, if ascii is
 * non-null, *ascii to whether the snapshot was ASCII. Return NULL on
 * allocation failure (still setting *bytes for the error report). */
static unsigned char *copy_string_slice(struct thread *th, value s, size_t start, size_t end,
                                        size_t *bytes, int *ascii)
{
    void *mutex = string_mutex(s);
    struct string_view view;
    size_t from, to, n;
    unsigned char *copy;

    os_mutex_lock(mutex);
    string_snapshot(s, &view);
    from = string_view_offset(th, s, &view, start);
    to = end == header_length(word_load(obj(s))) ? view.length
                                                 : string_view_offset(th, s, &view, end);
    n = to > from ? to - from : 0;
    copy = malloc(n + 1);
    if (copy && n) {
        memcpy(copy, view.bytes + from, n);
    }
    if (ascii) {
        *ascii = view.ascii;
    }
    os_mutex_unlock(mutex);
    *bytes = n;
    return copy;
}

/* Store the elements source-start to source-end of the data vector
 * source in the string target from target-start. */
static int string_replace(struct thread *th, value target, size_t target_start, value source,
                          size_t source_start, size_t source_end)
{
    size_t count = source_end - source_start, n = 0, i;
    unsigned char *copy = 0, *end_ptr;
    int status;

    if (is_type(source, MISER_WIDETAG_STRING)) {
        copy = copy_string_slice(th, source, source_start, source_end, &n, 0);
        if (!copy) {
            return prim_heap_error(th, n);
        }
        status = string_splice(th, target, target_start, target_start + count, copy, 0, n);
        free(copy);
        return status;
    }
    if (!is_type(source, MISER_WIDETAG_SIMPLE_VECTOR)) {
        value x;

        status = data_ref(th, source, source_start, &x);
        return status == PRIM_OK ? element_error(th, x, target) : status;
    }
    if (count > (SIZE_MAX - 1) / 4 || !(copy = malloc(count * 4 + 1))) {
        return prim_heap_error(th, (uint64_t)count * 4);
    }
    end_ptr = copy;
    for (i = source_start; i < source_end; i++) {
        value x = word_load(&obj(source)[1 + i]);

        if (!is_character(x)) {
            free(copy);
            return element_error(th, x, target);
        }
        end_ptr = utf8_encode(character_code(x), end_ptr);
    }
    n = (size_t)(end_ptr - copy);
    status = string_splice(th, target, target_start, target_start + count, copy, 0, n);
    free(copy);
    return status;
}

/* Store the bits of x that are in mask in the word at p. Other threads can
 * store in the others meanwhile. */
static void store_bits(value *p, uint64_t mask, uint64_t x)
{
    value old;

    if (mask == ~UINT64_C(0)) {
        word_store(p, x);
        return;
    }
    old = word_load(p);
    while (!word_cas(p, &old, (old & ~mask) | (x & mask))) {
    }
}

/* Store the bit x in elements start to end, at least one, of the bit
 * vector v. */
static void fill_bits(value v, size_t start, size_t end, int x)
{
    value *p = obj(v) + 1 + start / 64, *last = obj(v) + 1 + (end - 1) / 64;
    uint64_t bits = x ? ~UINT64_C(0) : 0;
    uint64_t from = ~UINT64_C(0) << start % 64, to = ~UINT64_C(0) >> (63 - (end - 1) % 64);

    if (p == last) {
        store_bits(p, from & to, bits);
        return;
    }
    store_bits(p, from, bits);
    while (++p < last) {
        word_store(p, bits);
    }
    store_bits(last, to, bits);
}

/* Up to 64 bits from sp starting at bit s, where src_last is the last
 * word of the range in sp. */
static uint64_t load_bits(const value *sp, size_t src_last, size_t s)
{
    size_t i = s / 64, r = s % 64;
    uint64_t x = word_load(&sp[i]) >> r;

    return r && i < src_last ? x | (word_load(&sp[i + 1]) << (64 - r)) : x;
}

/* Copy count bits, at least one, from source at start to target at to. */
static void copy_bits(value target, size_t to, value source, size_t start, size_t count)
{
    value *dp = obj(target) + 1;
    const value *sp = obj(source) + 1;
    size_t first = to / 64, last = (to + count - 1) / 64;
    size_t src_last = (start + count - 1) / 64, d;
    uint64_t from = ~UINT64_C(0) << to % 64;
    uint64_t end_mask = ~UINT64_C(0) >> (63 - (to + count - 1) % 64);

    if (target == source && to == start) {
        return;
    }
    if (first == last) {
        store_bits(&dp[first], from & end_mask, load_bits(sp, src_last, start) << to % 64);
        return;
    }
    if (target == source && to > start) {
        store_bits(&dp[last], end_mask, load_bits(sp, src_last, start + (64 * last - to)));
        for (d = last - 1; d > first; d--) {
            word_store(&dp[d], load_bits(sp, src_last, start + (64 * d - to)));
        }
        store_bits(&dp[first], from, load_bits(sp, src_last, start) << to % 64);
        return;
    }
    store_bits(&dp[first], from, load_bits(sp, src_last, start) << to % 64);
    for (d = first + 1; d < last; d++) {
        word_store(&dp[d], load_bits(sp, src_last, start + (64 * d - to)));
    }
    store_bits(&dp[last], end_mask, load_bits(sp, src_last, start + (64 * last - to)));
}

/* Store x as the element at index i of the data vector v. */
static int data_set(struct thread *th, value v, size_t i, value x)
{
    value *p = obj(v);
    unsigned char *b = (unsigned char *)(p + 1);
    unsigned w = header_widetag(p[0]);

    switch (w) {
    case MISER_WIDETAG_SIMPLE_VECTOR:
        store(p, 1 + i, x);
        return PRIM_OK;
    case MISER_WIDETAG_STRING:
        if (!is_character(x)) {
            return element_error(th, x, v);
        }
        return string_fill(th, v, i, i + 1, character_code(x));
    case MISER_WIDETAG_BIT_VECTOR:
        if (x != make_fixnum(0) && x != make_fixnum(1)) {
            return element_error(th, x, v);
        }
        if (x == make_fixnum(0)) {
            word_fetch_and(&p[1 + i / 64], ~(UINT64_C(1) << i % 64));
        } else {
            word_fetch_or(&p[1 + i / 64], UINT64_C(1) << i % 64);
        }
        return PRIM_OK;
    default:
        return element_store(w, b, i, x) ? PRIM_OK : element_error(th, x, v);
    }
}

/* Find element index of the vector v, as AREF1 does: set *data to the
 * data vector that holds it and *i to its index there. A vector is a data
 * vector or an array header of rank 1; the arrays that headers are
 * displaced to may have any rank. The data of an array of element type NIL
 * is NIL, which holds no elements. */
static int find_element(struct thread *th, value v, value index, value *data, size_t *i)
{
    value w = v;
    uint64_t k, offset = 0;
    int top = 1;

    if (!is_fixnum(index)) {
        return prim_type_error(th, index, MISER_CLASS_FIXNUM);
    }
    /* k is the index in w, which is offset more than index. A negative
     * index makes k greater than any size, before anything is added. */
    k = (uint64_t)fixnum_value(index);
    while (w != vm.nil && !is_vector_storage(w)) {
        value *p = obj(w);
        value displacement;
        uint64_t size = 1, axis;

        if (!is_type(w, MISER_WIDETAG_ARRAY_HEADER) || (top && header_info(p[0]) != 1)) {
            return prim_type_error(th, v, MISER_CLASS_VECTOR);
        }
        for (axis = 0; axis < header_info(p[0]); axis++) {
            size *= (uint64_t)fixnum_value(word_load_acquire(&p[MISER_ARRAY_HEADER_FIXED_WORDS + axis]));
        }
        if (k >= size) {
            return prim_index_error(th, v, index, size > offset ? size - offset : 0);
        }
        displacement = word_load(&p[MISER_ARRAY_HEADER_DISPLACEMENT]);
        if (is_fixnum(displacement)) {
            k += (uint64_t)fixnum_value(displacement);
            offset += (uint64_t)fixnum_value(displacement);
        }
        w = word_load(&p[MISER_ARRAY_HEADER_DATA]);
        top = 0;
    }
    if (w != vm.nil && k >= header_info(obj(w)[0])) {
        uint64_t n = header_info(obj(w)[0]);

        return prim_index_error(th, v, index, n > offset ? n - offset : 0);
    }
    *data = w;
    *i = (size_t)k;
    return PRIM_OK;
}

int vector_ref(struct thread *th, value v, value index, value *result)
{
    value data;
    size_t i;
    int status = find_element(th, v, index, &data, &i);

    if (status == PRIM_OK && data == vm.nil) {
        return element_error(th, vm.nil, vm.nil);
    }
    if (status == PRIM_OK && is_type(data, MISER_WIDETAG_VALUE_VECTOR)) {
        th->trap_args[0] = data;
        th->trap_args[1] = make_fixnum((int64_t)i);
        return MISER_TRAP_VALUE_VECTOR_REF;
    }
    return status == PRIM_OK ? data_ref(th, data, i, result) : status;
}

int vector_set(struct thread *th, value v, value index, value x)
{
    value data;
    size_t i;
    int status = find_element(th, v, index, &data, &i);

    if (status == PRIM_OK && data == vm.nil) {
        return element_error(th, x, vm.nil);
    }
    if (status == PRIM_OK && is_type(data, MISER_WIDETAG_VALUE_VECTOR)) {
        th->trap_args[0] = data;
        th->trap_args[1] = make_fixnum((int64_t)i);
        th->trap_args[2] = x;
        return MISER_TRAP_VALUE_VECTOR_SET;
    }
    return status == PRIM_OK ? data_set(th, data, i, x) : status;
}

#ifdef MISER_JIT
/* Keep displaced views on the same bounds and offset path as AREF1.
 * Boxing a numeric read or resizing a string could collect, so leave
 * those cases to the interpreter before changing anything. */
int jit_vector_ref(value v, value index, struct thread *th)
{
    value data;
    size_t i;
    unsigned w = indexed_widetag(v, index);

    if (w) {
        data = v;
        i = (size_t)(index >> MISER_FIXNUM_TAG_BITS);
    } else {
        if (find_element(th, v, index, &data, &i) != PRIM_OK || data == vm.nil) {
            return 0;
        }
        w = widetag_of(data);
        if (w == MISER_WIDETAG_VALUE_VECTOR) {
            return 0;
        }
    }
    if (w >= MISER_WIDETAG_U8_VECTOR) {
        return immediate_element(w, (const unsigned char *)(obj(data) + 1), i, &th->acc);
    }
    return data_ref(th, data, i, &th->acc) == PRIM_OK;
}

int jit_vector_set(value v, value index, value x, struct thread *th)
{
    value data;
    size_t i;

    if (store_element(v, index, x, 0)) {
        return 1;
    }
    if (find_element(th, v, index, &data, &i) != PRIM_OK || data == vm.nil) {
        return 0;
    }
    if (is_type(data, MISER_WIDETAG_VALUE_VECTOR)) {
        return 0;
    }
    if (is_type(data, MISER_WIDETAG_STRING)) {
        return is_character(x) && fill_ascii(data, i, i + 1, character_code(x));
    }
    return data_set(th, data, i, x) == PRIM_OK;
}
#endif

/* Check that start and end bound a range of the data vector v. */
static int check_range(struct thread *th, value v, value start, value end, size_t *from,
                       size_t *to)
{
    if (!is_data_vector(v)) {
        return prim_type_error(th, v, MISER_CLASS_VECTOR);
    }
    if (prim_check_range(th, v, start, end, header_length(obj(v)[0])) != PRIM_OK) {
        return MISER_TRAP_INDEX_OUT_OF_BOUNDS;
    }
    *from = (size_t)fixnum_value(start);
    *to = (size_t)fixnum_value(end);
    return PRIM_OK;
}

/* CHANGE-CASE: (s start end change). */
int change_case(struct thread *th, value *args, value *result)
{
    value s = args[0], change = args[3];
    int up = change != make_fixnum(1), words = change == make_fixnum(2);
    unsigned char *p;
    void *mutex;
    size_t i, end;
    int status;

    if (!is_type(s, MISER_WIDETAG_STRING)) {
        return prim_type_error(th, s, MISER_CLASS_SIMPLE_STRING);
    }
    status = check_range(th, s, args[1], args[2], &i, &end);
    if (status != PRIM_OK) {
        return status;
    }
    p = (unsigned char *)(obj(s) + 1);
    mutex = string_mutex(s);
    os_mutex_lock(mutex);
    if (is_inline_ascii(s)) {
        string_write_begin(s);
        for (; i < end; i++) {
            unsigned c = p[i], letter = (c | 0x20) - 'a' < 26;

            if (letter) {
                p[i] = (unsigned char)(up ? c & ~0x20u : c | 0x20);
            }
            if (words) {
                up = !letter && c - '0' >= 10;
            }
        }
        string_write_end(s);
        *result = s;
    } else {
        *result = vm.nil;
    }
    os_mutex_unlock(mutex);
    return PRIM_OK;
}

/* FILL-VECTOR: (vector item start end). */
int fill_vector(struct thread *th, value *args, value *result)
{
    value v = args[0], x = args[1];
    size_t start, end, i;
    int status;

    *result = v;
    if (v == vm.nil) {
        return word_less(args[2], args[3]) ? element_error(th, x, vm.nil) : PRIM_OK;
    }
    status = check_range(th, v, args[2], args[3], &start, &end);
    if (status == PRIM_OK && start < end && is_type(v, MISER_WIDETAG_STRING)) {
        return is_character(x) ? string_fill(th, v, start, end, character_code(x))
                               : element_error(th, x, v);
    }
    if (status == PRIM_OK && start < end && is_type(v, MISER_WIDETAG_BIT_VECTOR) &&
        (x == make_fixnum(0) || x == make_fixnum(1))) {
        fill_bits(v, start, end, x != make_fixnum(0));
        return PRIM_OK;
    }
    for (i = start; status == PRIM_OK && i < end; i++) {
        status = data_set(th, v, i, x);
    }
    return status;
}

static int replacement_range(struct thread *th, const value *args, size_t *to, size_t *start,
                             size_t *end)
{
    size_t limit;
    int status = check_range(th, args[2], args[3], args[4], start, end);

    if (status != PRIM_OK) {
        return status;
    }
    if (!is_fixnum(args[1])) {
        return prim_type_error(th, args[1], MISER_CLASS_FIXNUM);
    }
    return check_range(th, args[0], args[1], args[1] + make_fixnum((int64_t)(*end - *start)),
                       to, &limit);
}

/* Bit vectors, matching numeric formats, and inline ASCII strings can be
 * moved without per-element stores. Tagged elements need a write barrier. */
static int move_elements(value target, size_t to, value source, size_t start, size_t count)
{
    unsigned w = widetag_of(target);
    size_t n;

    if (w != widetag_of(source)) {
        return 0;
    }
    if (w >= MISER_WIDETAG_U8_VECTOR) {
        n = element_bytes(w);
    } else if (w == MISER_WIDETAG_BIT_VECTOR) {
        if (count) {
            copy_bits(target, to, source, start, count);
        }
        return 1;
    } else if (w == MISER_WIDETAG_STRING) {
        int ok;

        lock_string_pair(target, source);
        ok = is_inline_ascii(target) && is_inline_ascii(source);
        if (ok) {
            string_write_begin(target);
            memmove((unsigned char *)(obj(target) + 1) + to,
                    (unsigned char *)(obj(source) + 1) + start, count);
            string_write_end(target);
        }
        unlock_string_pair(target, source);
        return ok;
    } else {
        return 0;
    }
    memmove((unsigned char *)(obj(target) + 1) + to * n,
            (unsigned char *)(obj(source) + 1) + start * n, count * n);
    return 1;
}

/* Check that start and end, which is NIL for its end, are a range of
 * characters of the simple string s. */
static int string_range(struct thread *th, value s, value start, value end, size_t *from,
                        size_t *to)
{
    if (!is_type(s, MISER_WIDETAG_STRING)) {
        return prim_type_error(th, s, MISER_CLASS_SIMPLE_STRING);
    }
    if (end == vm.nil) {
        end = make_fixnum((int64_t)header_length(obj(s)[0]));
    }
    return check_range(th, s, start, end, from, to);
}

/* The ranges of two strings: args are (a a-start a-end b b-start b-end). */
static int string_ranges(struct thread *th, const value *args, size_t range[4])
{
    int status = string_range(th, args[0], args[1], args[2], &range[0], &range[1]);

    return status != PRIM_OK ? status
                             : string_range(th, args[3], args[4], args[5], &range[2], &range[3]);
}

/* The bytes of characters start to end of the string s, and their number,
 * for a caller between start_reading and finish_reading. */
static const unsigned char *string_slice(struct thread *th, value s, size_t start, size_t end,
                                         size_t *bytes)
{
    struct string_view view;
    size_t from, to;

    string_snapshot(s, &view);
    from = string_view_offset(th, s, &view, start);
    to = end == header_length(word_load(obj(s))) ? view.length
                                                 : string_view_offset(th, s, &view, end);
    *bytes = to > from ? to - from : 0;
    return view.bytes + from;
}

/* The number of characters that start in the n bytes at s: bytes that do
 * not continue one. */
static int64_t count_characters(const unsigned char *s, size_t n)
{
    int64_t count = 0;
    size_t i;

    for (i = 0; i < n; i++) {
        count += (s[i] & 0xC0) != 0x80;
    }
    return count;
}

/* Byte i of the encoding s, or that of the uppercase character. Only ASCII
 * and Latin-1 letters have one; the latter start with the byte C3. */
static unsigned folded_byte(const unsigned char *s, size_t i)
{
    unsigned c = s[i];
    int latin = c >= 0xA0 && c <= 0xBE && c != 0xB7 && i > 0 && s[i - 1] == 0xC3;

    return (c >= 'a' && c <= 'z') || latin ? c - 0x20 : c;
}

/* The result of COMPARE-STRINGS for the encodings a and b, which UTF-8
 * orders as it does their characters. */
static value compare_encodings(const unsigned char *a, size_t na, const unsigned char *b,
                               size_t nb, int fold)
{
    size_t common = na < nb ? na : nb, i = 0;
    unsigned x = 0, y = 0;
    int64_t k;

    if (na == nb && memcmp(a, b, na) == 0) {
        return make_fixnum(0);
    }
    for (; i < common; i++) {
        x = fold ? folded_byte(a, i) : a[i];
        y = fold ? folded_byte(b, i) : b[i];
        if (x != y) {
            break;
        }
    }
    if (i == common && na == nb) {
        return make_fixnum(0);
    }
    /* If the strings differ in a character, its first byte may be before i. */
    k = count_characters(a, i) - (i < common && (a[i] & 0xC0) == 0x80);
    return make_fixnum((i < common ? x < y : na < nb) ? -k - 1 : k + 1);
}

/* COMPARE-STRINGS: (a a-start a-end b b-start b-end fold). */
int compare_strings(struct thread *th, value *args, value *result)
{
    value a = args[0], b = args[3];
    size_t range[4], na, nb;
    int fold = args[6] != vm.nil;
    const unsigned char *pa, *pb;
    struct string_reads r = {a, b, 0, 0, 0};
    int status = string_ranges(th, args, range);

    if (status != PRIM_OK) {
        return status;
    }
    do {
        start_reading(&r);
        pa = string_slice(th, a, range[0], range[1], &na);
        pb = string_slice(th, b, range[2], range[3], &nb);
        *result = compare_encodings(pa, na, pb, nb, fold);
    } while (!finish_reading(&r));
    return PRIM_OK;
}

/* SEARCH-STRING: (a a-start a-end b b-start b-end from-end). A character
 * never starts inside another in UTF-8, so bytes that match do so at the
 * start of one. */
int search_string(struct thread *th, value *args, value *result)
{
    value a = args[0], b = args[3];
    size_t range[4], na, nb, i, k;
    int from_end = args[6] != vm.nil;
    const unsigned char *pa, *pb;
    struct string_reads r = {a, b, 0, 0, 0};
    int status = string_ranges(th, args, range);

    if (status != PRIM_OK) {
        return status;
    }
    do {
        start_reading(&r);
        pa = string_slice(th, a, range[0], range[1], &na);
        pb = string_slice(th, b, range[2], range[3], &nb);
        *result = vm.nil;
        for (k = 0; na <= nb && k <= nb - na; k++) {
            i = from_end ? nb - na - k : k;
            if (na == 0 || (pa[0] == pb[i] && memcmp(pa, pb + i, na) == 0)) {
                *result = make_fixnum(count_characters(pb, i));
                break;
            }
        }
    } while (!finish_reading(&r));
    return PRIM_OK;
}

/* ENCODE-STRING: (target target-start string start end). */
int encode_string(struct thread *th, value *args, value *result)
{
    value target = args[0], s = args[2];
    const unsigned char *from;
    unsigned char *to;
    size_t at, room, start, end, n;
    int status;
    struct string_reads r = {s, s, 0, 0, 0};

    if (!is_type(target, MISER_WIDETAG_U8_VECTOR)) {
        return prim_type_error(th, target, MISER_CLASS_U8_VECTOR);
    }
    status = check_range(th, target, args[1], make_fixnum((int64_t)header_length(obj(target)[0])),
                         &at, &room);
    if (status != PRIM_OK) {
        return status;
    }
    status = string_range(th, s, args[3], args[4], &start, &end);
    if (status != PRIM_OK) {
        return status;
    }
    room -= at;
    to = (unsigned char *)(obj(target) + 1) + at;
    do {
        start_reading(&r);
        from = string_slice(th, s, start, end, &n);
        if (n <= room) {
            memcpy(to, from, n);
        }
    } while (!finish_reading(&r));
    *result = make_fixnum(n <= room ? (int64_t)(at + n) : -(int64_t)n);
    return PRIM_OK;
}

#ifdef MISER_JIT
int jit_replace_vector(struct thread *th, const value *args)
{
    size_t to, start, end;

    if (replacement_range(th, args, &to, &start, &end) != PRIM_OK ||
        !move_elements(args[0], to, args[2], start, end - start)) {
        return 0;
    }
    th->acc = args[0];
    return 1;
}
#endif

/* REPLACE-VECTOR: (target target-start source source-start source-end). */
int replace_vector(struct thread *th, value *args, value *result)
{
    value target = args[0], source = args[2], x = vm.nil;
    size_t target_start, start, end, count, i, at;
    int status;

    *result = target;
    if (target == vm.nil || source == vm.nil) {
        /* The data of an array of element type NIL holds no elements. */
        if (!word_less(args[3], args[4])) {
            return PRIM_OK;
        }
        status = source == vm.nil ? PRIM_OK : vector_ref(th, source, args[3], &x);
        return status == PRIM_OK ? element_error(th, x, vm.nil) : status;
    }
    status = replacement_range(th, args, &target_start, &start, &end);
    if (status != PRIM_OK) {
        return status;
    }
    count = end - start;
    if (!count || move_elements(target, target_start, source, start, count)) {
        return PRIM_OK;
    }
    if (is_type(target, MISER_WIDETAG_STRING)) {
        return string_replace(th, target, target_start, source, start, end);
    }
    if (is_type(source, MISER_WIDETAG_STRING)) {
        int ascii = 0;
        size_t slice;
        unsigned char *copy = copy_string_slice(th, source, start, end, &slice, &ascii);

        if (!copy) {
            return prim_heap_error(th, slice);
        }
        if (ascii) {
            for (i = 0; status == PRIM_OK && i < count; i++) {
                status = data_set(th, target, target_start + i, make_character(copy[i]));
            }
        } else {
            for (i = 0, at = 0; status == PRIM_OK && i < count; i++) {
                size_t avail = slice > at ? slice - at : 0;
                size_t step;

                x = make_character(utf8_decode_bounded(copy + at, avail));
                step = avail ? utf8_length(copy[at]) : 0;
                at += step <= avail ? step : avail;
                status = data_set(th, target, target_start + i, x);
            }
        }
        free(copy);
        return status;
    }
    for (i = 0; status == PRIM_OK && i < count; i++) {
        size_t j = target == source && target_start > start ? count - 1 - i : i;

        status = data_ref(th, source, start + j, &x);
        if (status == PRIM_OK) {
            status = data_set(th, target, target_start + j, x);
        }
    }
    return status;
}

/* The bits that the truth table t, whose bit 2a+b is the result for bits a
 * and b, makes of the words x and y, bit by bit. */
static uint64_t boole_word(unsigned t, uint64_t x, uint64_t y)
{
    return (t & 1 ? ~x & ~y : 0) | (t & 2 ? ~x & y : 0) | (t & 4 ? x & ~y : 0) |
           (t & 8 ? x & y : 0);
}

/* BIT-BOOLE: (table result a b count). */
int bit_boole(struct thread *th, value *args, value *result)
{
    value r = args[1], a = args[2], b = args[3], count = args[4];
    const value *ap, *bp;
    value *rp;
    unsigned t;
    size_t n, i;
    int k;

    *result = r;
    if (!is_fixnum(args[0])) {
        return prim_type_error(th, args[0], MISER_CLASS_FIXNUM);
    }
    t = (unsigned)fixnum_value(args[0]) & 15;
    if (!is_fixnum(count) || fixnum_value(count) < 0) {
        return prim_type_error(th, count, MISER_CLASS_FIXNUM);
    }
    for (k = 1; k <= 3; k++) {
        if (!is_type(args[k], MISER_WIDETAG_BIT_VECTOR)) {
            return prim_type_error(th, args[k], MISER_CLASS_VECTOR);
        }
        if ((uint64_t)fixnum_value(count) > header_info(obj(args[k])[0])) {
            return prim_index_error(th, args[k], count, header_info(obj(args[k])[0]));
        }
    }
    n = (size_t)fixnum_value(count);
    rp = obj(r) + 1;
    ap = obj(a) + 1;
    bp = obj(b) + 1;
    /* Each bit of the result depends only on the bits at its own index, so
     * the vectors may be the same. */
    for (i = 0; i < n / 64; i++) {
        word_store(&rp[i], boole_word(t, word_load(&ap[i]), word_load(&bp[i])));
    }
    if (n % 64) {
        store_bits(&rp[i], (UINT64_C(1) << n % 64) - 1,
                   boole_word(t, word_load(&ap[i]), word_load(&bp[i])));
    }
    return PRIM_OK;
}
