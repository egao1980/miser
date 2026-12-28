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
    double d;

    switch (w) {
    case MISER_WIDETAG_SINGLE_FLOAT_VECTOR:
        if (!is_single_float(x)) {
            return 0;
        }
        f = single_float_value(x);
        memcpy(b + i * sizeof f, &f, sizeof f);
        return 1;
    case MISER_WIDETAG_DOUBLE_FLOAT_VECTOR:
        if (is_flonum(x)) {
            d = flonum_value(x);
        } else if (is_type(x, MISER_WIDETAG_DOUBLE_FLOAT)) {
            d = bits_double(obj(x)[MISER_DOUBLE_FLOAT_BITS]);
        } else {
            return 0;
        }
        memcpy(b + i * sizeof d, &d, sizeof d);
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
        *result = make_fixnum(b[i / 8] >> i % 8 & 1);
        return PRIM_OK;
    default:
        return element_load(th, w, b, i, result);
    }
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
            if (!view.ascii) {
                value *slot = (word_load(&p[0]) & HEADER_FLAG(MISER_FLAG_INDIRECT))
                                  ? &obj(word_load(&p[1]))[MISER_STRING_BUFFER_INDEX]
                                  : &p[2];

                store(slot, make_fixnum(-1));
                atomic_thread_fence(memory_order_seq_cst);
                write_splice((unsigned char *)view.bytes + from, end - start, insert, fill_char,
                             (size_t)n);
                store(slot, layout);
                string_remember_layout(th, s, layout, end, past);
            } else {
                string_write_begin(s);
                write_splice((unsigned char *)view.bytes + from, end - start, insert, fill_char,
                             (size_t)n);
                string_write_end(s);
            }
            os_mutex_unlock(mutex);
            return PRIM_OK;
        }

        if ((word_load(&p[0]) & HEADER_FLAG(MISER_FLAG_INDIRECT)) &&
            header_info(obj(word_load(&p[1]))[0]) > total) {
            buffer = obj(word_load(&p[1]));
            to = (unsigned char *)(buffer + MISER_STRING_BUFFER_FIXED_WORDS);
            store(&buffer[MISER_STRING_BUFFER_INDEX], make_fixnum(-1));
            atomic_thread_fence(memory_order_seq_cst);
            memmove(to + from + (size_t)n, to + past, view.length - past);
            write_splice(to + from, end - start, insert, fill_char, (size_t)n);
            to[(size_t)total] = 0;
            store(&buffer[MISER_STRING_BUFFER_BYTE_LENGTH], make_fixnum((int64_t)total));
            store(&buffer[MISER_STRING_BUFFER_INDEX], layout);
            string_remember_layout(th, s, layout, end, from + (size_t)n);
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
        if (!(word_load(&p[0]) & HEADER_FLAG(MISER_FLAG_INDIRECT))) {
            words = object_words(p);
            string_write_begin(s);
            word_fetch_or(&p[0], HEADER_FLAG(MISER_FLAG_ASCII) | HEADER_FLAG(MISER_FLAG_INDIRECT));
            store(&p[1], b);
            if (words > 2) {
                /* The rest of the string's old space becomes an unused
                 * u8-vector, so that the objects stay parseable. */
                word_store(&p[2], make_header(MISER_WIDETAG_U8_VECTOR, 0,
                                              (words - 3) * WORD_BYTES));
            }
            word_fetch_and(&p[0], ~HEADER_FLAG(MISER_FLAG_ASCII));
            string_write_end(s);
        } else {
            store(&p[1], b);
        }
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
    value mask = HEADER_FLAG(MISER_FLAG_ASCII) | HEADER_FLAG(MISER_FLAG_INDIRECT);
    int stored = 0;

    if (c < 0x80) {
        os_mutex_lock(mutex);
        if ((word_load(obj(s)) & mask) == HEADER_FLAG(MISER_FLAG_ASCII)) {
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

/* Store the elements source-start to source-end of the data vector
 * source in the string target from target-start. */
static int string_replace(struct thread *th, value target, size_t target_start, value source,
                          size_t source_start, size_t source_end)
{
    size_t count = source_end - source_start, n = 0, i;
    unsigned char *copy = 0, *end_ptr;
    int status;

    if (is_type(source, MISER_WIDETAG_STRING)) {
        void *src_mutex = string_mutex(source);
        struct string_view view;
        size_t end_off;

        os_mutex_lock(src_mutex);
        string_snapshot(source, &view);
        i = string_view_offset(th, source, &view, source_start);
        end_off = source_end == header_length(word_load(obj(source)))
                      ? view.length
                      : string_view_offset(th, source, &view, source_end);
        n = end_off > i ? end_off - i : 0;
        copy = malloc(n + 1);
        if (copy && n) {
            memcpy(copy, view.bytes + i, n);
        }
        os_mutex_unlock(src_mutex);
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

/* Store x as the element at index i of the data vector v. */
static int data_set(struct thread *th, value v, size_t i, value x)
{
    value *p = obj(v);
    unsigned char *b = (unsigned char *)(p + 1);
    unsigned w = header_widetag(p[0]);

    switch (w) {
    case MISER_WIDETAG_SIMPLE_VECTOR:
        store(&p[1 + i], x);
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
        b[i / 8] = (unsigned char)((b[i / 8] & ~(1u << i % 8)) | (unsigned)(x >> 2) << i % 8);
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
    while (w != vm.nil && !is_data_vector(w)) {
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
    if (status == PRIM_OK && start < end && is_type(v, MISER_WIDETAG_SIMPLE_VECTOR)) {
        value *p = obj(v) + 1;

        for (i = start; i < end; i++) {
            word_store(&p[i], x);
        }
        mark_cards(p + start, end - start);
        return status;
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

enum { SHORT_COPY = 128 };

/* Move the elements of a simple vector word by word, since other threads can
 * read them, and then do for them all what a write barrier does. */
static void move_values(value target, size_t to, value source, size_t start, size_t count)
{
    value *t = obj(target) + 1 + to, *s = obj(source) + 1 + start;
    size_t i;

    if (target == source && to > start) {
        for (i = count; i-- > 0;) {
            word_store(&t[i], word_load(&s[i]));
        }
    } else {
        for (i = 0; i < count; i++) {
            word_store(&t[i], word_load(&s[i]));
        }
    }
    if (count) {
        mark_cards(t, count);
    }
}

/* Only matching formats can be moved without a look at each element. */
static int move_elements(value target, size_t to, value source, size_t start, size_t count)
{
    unsigned w = widetag_of(target);
    size_t n;

    if (w != widetag_of(source)) {
        return 0;
    }
    if (w >= MISER_WIDETAG_U8_VECTOR) {
        n = element_bytes(w);
    } else if (w == MISER_WIDETAG_STRING) {
        value mask = HEADER_FLAG(MISER_FLAG_ASCII) | HEADER_FLAG(MISER_FLAG_INDIRECT);
        unsigned char copy[SHORT_COPY];
        int ok;

        if (count <= sizeof copy) {
            void *mutex;

            /* Many threads may copy from one string. A writer sets INDIRECT
             * before it writes anything but characters into a string, so if
             * that is still clear, what was read before is characters. */
            if ((word_load_acquire(obj(source)) & mask) != HEADER_FLAG(MISER_FLAG_ASCII)) {
                return 0;
            }
            memcpy(copy, (unsigned char *)(obj(source) + 1) + start, count);
            atomic_thread_fence(memory_order_acquire);
            if ((word_load(obj(source)) & mask) != HEADER_FLAG(MISER_FLAG_ASCII)) {
                return 0;
            }
            mutex = string_mutex(target);
            os_mutex_lock(mutex);
            ok = (word_load(obj(target)) & mask) == HEADER_FLAG(MISER_FLAG_ASCII);
            if (ok) {
                string_write_begin(target);
                memcpy((unsigned char *)(obj(target) + 1) + to, copy, count);
                string_write_end(target);
            }
            os_mutex_unlock(mutex);
            return ok;
        }
        lock_string_pair(target, source);
        ok = (word_load(obj(target)) & mask) == HEADER_FLAG(MISER_FLAG_ASCII) &&
             (word_load(obj(source)) & mask) == HEADER_FLAG(MISER_FLAG_ASCII);
        if (ok) {
            string_write_begin(target);
            memmove((unsigned char *)(obj(target) + 1) + to,
                    (unsigned char *)(obj(source) + 1) + start, count);
            string_write_end(target);
        }
        unlock_string_pair(target, source);
        return ok;
    } else if (w == MISER_WIDETAG_SIMPLE_VECTOR) {
        move_values(target, to, source, start, count);
        return 1;
    } else {
        return 0;
    }
    memmove((unsigned char *)(obj(target) + 1) + to * n,
            (unsigned char *)(obj(source) + 1) + start * n, count * n);
    return 1;
}

#ifdef MISER_JIT
int jit_replace_vector(struct thread *th, const value *args)
{
    size_t to, start, end;

    if (is_type(args[0], MISER_WIDETAG_SIMPLE_VECTOR) &&
        is_type(args[2], MISER_WIDETAG_SIMPLE_VECTOR) && is_fixnum(args[1] | args[3] | args[4])) {
        uint64_t count = (uint64_t)fixnum_value(args[4]) - (uint64_t)fixnum_value(args[3]);
        uint64_t room = header_length(obj(args[0])[0]), length = header_length(obj(args[2])[0]);

        /* Negative numbers are large ones here. What is wrong is left to
         * the checks below, which know the error. */
        to = (size_t)fixnum_value(args[1]);
        start = (size_t)fixnum_value(args[3]);
        if (start <= length && count <= length - start && to <= room && count <= room - to) {
            move_values(args[0], to, args[2], start, (size_t)count);
            th->acc = args[0];
            return 1;
        }
    }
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
        void *src_mutex = string_mutex(source);
        struct string_view view;
        unsigned char *copy;
        size_t end_off, slice;

        os_mutex_lock(src_mutex);
        string_snapshot(source, &view);
        if (view.ascii) {
            copy = malloc(count + 1);
            if (copy) {
                memcpy(copy, view.bytes + start, count);
            }
            os_mutex_unlock(src_mutex);
            if (!copy) {
                return prim_heap_error(th, count);
            }
            for (i = 0; status == PRIM_OK && i < count; i++) {
                status = data_set(th, target, target_start + i, make_character(copy[i]));
            }
            free(copy);
            return status;
        }
        at = string_view_offset(th, source, &view, start);
        end_off = end == header_length(word_load(obj(source)))
                      ? view.length
                      : string_view_offset(th, source, &view, end);
        slice = end_off > at ? end_off - at : 0;
        copy = malloc(slice + 1);
        if (copy && slice) {
            memcpy(copy, view.bytes + at, slice);
        }
        os_mutex_unlock(src_mutex);
        if (!copy) {
            return prim_heap_error(th, slice);
        }
        for (i = 0, at = 0; status == PRIM_OK && i < count; i++) {
            size_t avail = slice > at ? slice - at : 0;
            size_t step;

            x = make_character(utf8_decode_bounded(copy + at, avail));
            step = avail ? utf8_length(copy[at]) : 0;
            at += step <= avail ? step : avail;
            status = data_set(th, target, target_start + i, x);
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
    const unsigned char *ap, *bp;
    unsigned char *rp;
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
    rp = (unsigned char *)(obj(r) + 1);
    ap = (const unsigned char *)(obj(a) + 1);
    bp = (const unsigned char *)(obj(b) + 1);
    /* Each bit of the result depends only on the bits at its own index, so
     * the vectors may be the same. */
    for (i = 0; i + 8 <= n / 8; i += 8) {
        uint64_t x, y, z;

        memcpy(&x, ap + i, 8);
        memcpy(&y, bp + i, 8);
        z = boole_word(t, x, y);
        memcpy(rp + i, &z, 8);
    }
    for (; i < n / 8; i++) {
        rp[i] = (unsigned char)boole_word(t, ap[i], bp[i]);
    }
    if (n % 8) {
        unsigned mask = (1u << n % 8) - 1;

        rp[i] = (unsigned char)((rp[i] & ~mask) | (boole_word(t, ap[i], bp[i]) & mask));
    }
    return PRIM_OK;
}
