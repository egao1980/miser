/* bignum.c -- Integer kernels: the classical arithmetic algorithms of
 * Knuth, TAOCP volume 2, sections 4.3.1, 4.3.3 and 4.5.2, with division by
 * a reciprocal (Moller and Granlund, "Improved division by invariant
 * integers", 2011).
 *
 * Objects use signed base-2^64 digits, and so do the kernels, on unsigned
 * magnitudes. Large balanced products use a bounded number-theoretic
 * transform. A result of few digits is made on the C stack, a longer one in
 * its object. Scratch is local for small operands, otherwise allocated only
 * for the call.
 */

#include <stdlib.h>

#include "miser.h"

/* MISER_NARROW_PRODUCT chooses the portable product, for tests. */
#if defined(MISER_NARROW_PRODUCT)
#elif defined(__SIZEOF_INT128__) && UINTPTR_MAX == UINT64_MAX
#define INT128_PRODUCT
#elif defined(_MSC_VER) && defined(_M_X64)
#include <intrin.h>
#define UMUL128_PRODUCT
#endif

#define HEADER_DIGITS ((UINT64_C(1) << MISER_HEADER_INFO_BITS) - 1)
#define MAX_DIGITS (HEADER_DIGITS < SIZE_MAX / WORD_BYTES ? HEADER_DIGITS : SIZE_MAX / WORD_BYTES - 1)

/* In digits: results made on the C stack; factors from which one Karatsuba
 * step pays; those from which a product looks for a waiting collection. */
#define SMALL_DIGITS 32
#define KARATSUBA 32
#define KARATSUBA_SQUARE 48
#define POLL_DIGITS 512

struct integer {
    const uint64_t *d;
    size_t n;
    uint64_t local, sign;
};

static int integer_view(value v, struct integer *a)
{
    if (is_fixnum(v)) {
        a->local = (uint64_t)fixnum_value(v);
        a->d = &a->local;
        a->n = 1;
    } else if (is_type(v, MISER_WIDETAG_BIGNUM)) {
        a->d = obj(v) + 1;
        a->n = header_length(obj(v)[0]);
        if (!a->n) {
            return 0;
        }
    } else {
        return 0;
    }
    a->sign = a->d[a->n - 1] & SIGN_BIT ? UINT64_MAX : 0;
    return 1;
}

static uint64_t digit(const struct integer *a, size_t i)
{
    return i < a->n ? a->d[i] : a->sign;
}

/* The leading zero bits of a nonzero word. */
static inline unsigned leading_zeros(uint64_t x)
{
#if defined(__GNUC__)
    return (unsigned)__builtin_clzll(x);
#else
    unsigned n = 0, step;

    for (step = 32; step; step /= 2) {
        if (!(x >> (64 - step))) {
            n += step;
            x <<= step;
        }
    }
    return n;
#endif
}

/* The trailing zero bits of a nonzero word. */
static inline unsigned trailing_zeros(uint64_t x)
{
#if defined(__GNUC__)
    return (unsigned)__builtin_ctzll(x);
#else
    return 63 - leading_zeros(x & (0 - x));
#endif
}

static inline unsigned word_length(uint64_t x)
{
    return x ? 64 - leading_zeros(x) : 0;
}

/* The low word of x * y, and the high one in *high. */
static inline uint64_t multiply_words(uint64_t x, uint64_t y, uint64_t *high)
{
#if defined(INT128_PRODUCT)
    __uint128_t p = (__uint128_t)x * y;

    *high = (uint64_t)(p >> 64);
    return (uint64_t)p;
#elif defined(UMUL128_PRODUCT)
    return _umul128(x, y, high);
#else
    uint64_t xl = (uint32_t)x, xh = x >> 32, yl = (uint32_t)y, yh = y >> 32;
    uint64_t low = xl * yl, a = xh * yl + (low >> 32), b = xl * yh + (uint32_t)a;

    *high = xh * yh + (a >> 32) + (b >> 32);
    return b << 32 | (uint32_t)low;
#endif
}

/* The low word of x * y + z + *carry, and the high one in *carry. */
static inline uint64_t multiply_add(uint64_t x, uint64_t y, uint64_t z, uint64_t *carry)
{
#if defined(INT128_PRODUCT)
    __uint128_t p = (__uint128_t)x * y + z + *carry;

    *carry = (uint64_t)(p >> 64);
    return (uint64_t)p;
#else
    uint64_t high, low = multiply_words(x, y, &high);

    low += z;
    high += (uint64_t)(low < z);
    low += *carry;
    *carry = high + (uint64_t)(low < *carry);
    return low;
#endif
}

/* The sum of x, y, and *carry, which is 0 or 1. */
static inline uint64_t add_words(uint64_t x, uint64_t y, uint64_t *carry)
{
#if defined(__clang__)
    unsigned long long out;
    uint64_t sum = __builtin_addcll(x, y, *carry, &out);

    *carry = out;
    return sum;
#else
    uint64_t s = x + y, t = s + *carry;

    *carry = (uint64_t)(s < x) | (uint64_t)(t < s);
    return t;
#endif
}

static inline uint64_t subtract_words(uint64_t x, uint64_t y, uint64_t *borrow)
{
#if defined(__clang__)
    unsigned long long out;
    uint64_t difference = __builtin_subcll(x, y, *borrow, &out);

    *borrow = out;
    return difference;
#else
    uint64_t s = x - y, t = s - *borrow;

    *borrow = (uint64_t)(x < y) | (uint64_t)(s < t);
    return t;
#endif
}

/* Whether one object of at most so many bytes can be made without a
 * collection. A short one comes from another region than a long one. */
static int room_up_to(struct thread *th, size_t bytes)
{
    return bytes <= LINE_BYTES ? alloc_room(th, &th->small, bytes)
                               : alloc_room(th, &th->small, LINE_BYTES) && object_room(th, bytes);
}

/* The same for an integer of n digits or fewer. */
static int room_for_digits(struct thread *th, size_t n)
{
    return room_up_to(th, (n + 1) * WORD_BYTES);
}

/* The digits that the signed integer of n digits needs. */
static inline size_t signed_length(const uint64_t *d, size_t n)
{
    while (n > 1 && d[n - 1] == (d[n - 2] & SIGN_BIT ? UINT64_MAX : 0)) {
        n--;
    }
    return n;
}

static int signed_result(struct thread *th, const uint64_t *d, size_t n, value *result)
{
    value *p;
    size_t i;

    if (!n) {
        *result = make_fixnum(0);
        return PRIM_OK;
    }
    n = signed_length(d, n);
    if (n == 1) {
        int64_t x = to_signed(d[0]);

        if (x >= MISER_MOST_NEGATIVE_FIXNUM && x <= (int64_t)MISER_MOST_POSITIVE_FIXNUM) {
            *result = make_fixnum(x);
            return PRIM_OK;
        }
    }
    if (n > MAX_DIGITS) {
        return prim_heap_error(th, SIZE_MAX);
    }
    p = alloc_raw(th, n + 1, make_header(MISER_WIDETAG_BIGNUM, 0, n));
    if (!p) {
        return prim_heap_error(th, (n + 1) * WORD_BYTES);
    }
    if (n <= SMALL_DIGITS) {
        for (i = 0; i < n; i++) {
            p[i + 1] = d[i];
        }
    } else {
        memcpy(p + 1, d, n * sizeof *d);
    }
    *result = tag_pointer(p, MISER_OBJECT_LOWTAG);
    return PRIM_OK;
}

/* A signed result in the making, of at most n digits. */
struct draft {
    uint64_t *d;
    size_t n;
    value object;               /* that holds the digits, or 0 */
    uint64_t local[SMALL_DIGITS + 1];
};

static int begin_result(struct thread *th, struct draft *r, size_t n)
{
    value *p;

    r->n = n;
    r->object = 0;
    r->d = r->local;
    if (n <= SMALL_DIGITS + 1) {
        return PRIM_OK;
    }
    if (n > MAX_DIGITS) {
        return prim_heap_error(th, SIZE_MAX);
    }
    p = alloc_raw(th, n + 1, make_header(MISER_WIDETAG_BIGNUM, 0, n));
    if (!p) {
        return prim_heap_error(th, (n + 1) * WORD_BYTES);
    }
    r->d = p + 1;
    r->object = tag_pointer(p, MISER_OBJECT_LOWTAG);
    return PRIM_OK;
}

/* The object is the result unless it has digits to spare. */
static int end_result(struct thread *th, struct draft *r, value *result)
{
    int status;

    if (!r->object) {
        return signed_result(th, r->d, r->n, result);
    }
    if (signed_length(r->d, r->n) == r->n) {
        *result = r->object;
        return PRIM_OK;
    }
    handle_push(th, r->object);
    status = signed_result(th, r->d, r->n, result);
    handle_pop(th, 1);
    return status;
}

static int unsigned_result(struct thread *th, uint64_t x, value *result)
{
    uint64_t d[2] = {x, 0};

    return signed_result(th, d, 2, result);
}

int integer_from_s64(struct thread *th, int64_t x, value *result)
{
    uint64_t d = (uint64_t)x;

    return signed_result(th, &d, 1, result);
}

int integer_from_u64(struct thread *th, uint64_t x, value *result)
{
    return unsigned_result(th, x, result);
}

static int compare(const struct integer *a, const struct integer *b)
{
    size_t i = a->n > b->n ? a->n : b->n;

    if (a->sign != b->sign) {
        return a->sign ? -1 : 1;
    }
    while (i > 0) {
        uint64_t x = digit(a, i - 1), y = digit(b, i - 1);

        if (x != y) {
            return x < y ? -1 : 1;
        }
        i--;
    }
    return 0;
}

static int add(struct thread *th, const struct integer *a, const struct integer *b,
               int subtract, value *result)
{
    const struct integer *t = a;
    uint64_t carry = (uint64_t)subtract, am = 0, bm = subtract ? UINT64_MAX : 0, sign, top;
    struct draft r;
    size_t i, n, more;
    int status;

    /* The masks go with the operands: a is the longer one from here on. */
    if (a->n < b->n) {
        a = b;
        b = t;
        am = bm;
        bm = 0;
    }
    n = a->n;
    /* The top digits tell, but for a carry, if there is one digit more. */
    top = a->d[n - 1] ^ am;
    sign = (b->n == n ? b->d[n - 1] : b->sign) ^ bm;
    more = (size_t)((~(top ^ sign) & (top ^ (top + sign))) >> 63);
    status = begin_result(th, &r, n + more);
    if (status != PRIM_OK) {
        return status;
    }
    if (!subtract) {
        for (i = 0; i < b->n; i++) {
            r.d[i] = add_words(a->d[i], b->d[i], &carry);
        }
    } else {
        for (i = 0; i < b->n; i++) {
            r.d[i] = add_words(a->d[i] ^ am, b->d[i] ^ bm, &carry);
        }
    }
    sign = b->sign ^ bm;
    /* Copy the rest once the carry can go no further. */
    for (; i < n && carry != (sign & 1); i++) {
        r.d[i] = add_words(a->d[i] ^ am, sign, &carry);
    }
    if (am) {
        for (; i < n; i++) {
            r.d[i] = ~a->d[i];
        }
    } else {
        for (; i < n; i++) {
            r.d[i] = a->d[i];
        }
    }
    top = (a->sign ^ am) + sign + carry;
    if (more) {
        r.d[n] = top;
        return end_result(th, &r, result);
    }
    if (top != (r.d[n - 1] & SIGN_BIT ? UINT64_MAX : 0)) {
        /* One digit more than either operand. */
        uint64_t *from = r.d;
        value *p;

        if (n <= SMALL_DIGITS) {
            r.d[n] = top;
            return signed_result(th, r.d, n + 1, result);
        }
        if (n >= MAX_DIGITS) {
            return prim_heap_error(th, SIZE_MAX);
        }
        if (r.object) {
            handle_push(th, r.object);
        }
        p = alloc_raw(th, n + 2, make_header(MISER_WIDETAG_BIGNUM, 0, n + 1));
        if (r.object) {
            handle_pop(th, 1);
        }
        if (!p) {
            return prim_heap_error(th, (n + 2) * WORD_BYTES);
        }
        memcpy(p + 1, from, n * sizeof *from);
        p[n + 1] = top;
        *result = tag_pointer(p, MISER_OBJECT_LOWTAG);
        return PRIM_OK;
    }
    return end_result(th, &r, result);
}

#define LOGICAL(OP)                                                       \
    for (i = 0; i < b->n; i++) {                                          \
        r.d[i] = a->d[i] OP b->d[i];                                      \
    }                                                                     \
    for (; i < n; i++) {                                                  \
        r.d[i] = a->d[i] OP b->sign;                                      \
    }                                                                     \
    break

/* op is the code of an instruction, or 0 for the complement of a. */
static int logical(struct thread *th, unsigned op, const struct integer *a,
                   const struct integer *b, value *result)
{
    struct draft r;
    size_t i, n;
    int status;

    if (a->n < b->n) {
        const struct integer *t = a;

        a = b;
        b = t;
    }
    /* The rest of the longer one does not matter to a nonnegative mask. */
    n = op == MISER_OP_LOGAND && !b->sign ? b->n : a->n;
    status = begin_result(th, &r, n);
    if (status != PRIM_OK) {
        return status;
    }
    switch (op) {
    case MISER_OP_LOGAND:
        LOGICAL(&);
    case MISER_OP_LOGIOR:
        LOGICAL(|);
    case MISER_OP_LOGXOR:
        LOGICAL(^);
    default:
        for (i = 0; i < n; i++) {
            r.d[i] = ~a->d[i];
        }
    }
    return end_result(th, &r, result);
}

#undef LOGICAL

/* Shift by a fixnum of bits, to the left if it is positive. */
static int shift(struct thread *th, const struct integer *a, int64_t bits, value *result)
{
    uint64_t distance = (uint64_t)(bits < 0 ? -bits : bits);
    size_t whole, n, i;
    unsigned part = (unsigned)(distance % 64);
    struct draft r;
    int status;

    if (a->n == 1 && a->d[0] == 0) {
        *result = make_fixnum(0);
        return PRIM_OK;
    }
    if (bits < 0 && distance / 64 >= a->n) {
        *result = make_fixnum(a->sign ? -1 : 0);
        return PRIM_OK;
    }
    if (bits >= 0 && distance / 64 >= MAX_DIGITS - a->n) {
        return prim_heap_error(th, SIZE_MAX);
    }
    whole = (size_t)(distance / 64);
    n = bits < 0 ? a->n - whole : a->n + whole;
    /* Whether the sign and the bits shifted out of the top digit need one more. */
    if (bits >= 0 && part && to_signed(a->d[a->n - 1] << part) >> part != to_signed(a->d[a->n - 1])) {
        n++;
    }
    status = begin_result(th, &r, n);
    if (status != PRIM_OK) {
        return status;
    }
    if (bits < 0) {
        const uint64_t *d = a->d + whole;

        if (part) {
            for (i = 0; i + 1 < n; i++) {
                r.d[i] = d[i] >> part | d[i + 1] << (64 - part);
            }
            r.d[i] = (uint64_t)(to_signed(d[i]) >> part);
        } else {
            memcpy(r.d, d, n * sizeof *d);
        }
    } else {
        for (i = 0; i < whole; i++) {
            r.d[i] = 0;
        }
        r.d[i++] = a->d[0] << part;
        for (; i < whole + a->n; i++) {
            r.d[i] = part ? a->d[i - whole] << part | a->d[i - whole - 1] >> (64 - part)
                          : a->d[i - whole];
        }
        if (i < n) {
            r.d[i] = (uint64_t)(to_signed(a->d[a->n - 1]) >> (64 - part));
        }
    }
    return end_result(th, &r, result);
}

/* ASH with any integer for a count. */
static int shift_by(struct thread *th, const struct integer *a, value count, value *result)
{
    struct integer c;

    if (!integer_view(count, &c)) {
        return prim_type_error(th, count, MISER_CLASS_INTEGER);
    }
    if (!is_fixnum(count)) {
        if (!c.sign && !(a->n == 1 && a->d[0] == 0)) {
            return prim_heap_error(th, SIZE_MAX);
        }
        *result = make_fixnum(a->sign ? -1 : 0);
        return PRIM_OK;
    }
    return shift(th, a, fixnum_value(count), result);
}

static inline size_t trim(const uint64_t *a, size_t n)
{
    while (n && !a[n - 1]) {
        n--;
    }
    return n;
}

/* The first nonzero signed digit is where two's-complement negation
 * stops carrying. This permits reading a magnitude without copying it. */
static size_t first_nonzero(const struct integer *a)
{
    size_t i = 0;

    while (i < a->n && !a->d[i]) {
        i++;
    }
    return i;
}

static uint64_t magnitude_digit(const struct integer *a, size_t first, size_t i)
{
    if (i >= a->n) {
        return 0;
    }
    return !a->sign ? a->d[i] : i < first ? 0 : ~a->d[i] + (uint64_t)(i == first);
}

/* Set d to the two's complement of a. */
static void negate(uint64_t *d, const uint64_t *a, size_t n)
{
    size_t i;

    for (i = 0; i < n && !a[i]; i++) {
        d[i] = 0;
    }
    if (i < n) {
        d[i] = 0 - a[i];
        i++;
    }
    for (; i < n; i++) {
        d[i] = ~a[i];
    }
}

/* Copy the magnitude of a to d and return its length. */
static size_t copy_magnitude(const struct integer *a, uint64_t *d)
{
    if (a->sign) {
        negate(d, a->d, a->n);
    } else {
        memcpy(d, a->d, a->n * sizeof *d);
    }
    return trim(d, a->n);
}

/* The digits of the magnitude of a, copied to d only if a is negative. */
static const uint64_t *magnitude_of(const struct integer *a, uint64_t *d, size_t *n)
{
    if (a->sign) {
        *n = copy_magnitude(a, d);
        return d;
    }
    *n = trim(a->d, a->n);
    return a->d;
}

/* d is not the object of a draft: this can collect. */
static int magnitude_result(struct thread *th, const uint64_t *d, size_t n,
                            int negative, value *result)
{
    struct draft r;
    size_t extra;
    int status;

    n = trim(d, n);
    if (!n) {
        *result = make_fixnum(0);
        return PRIM_OK;
    }
    extra = (size_t)(d[n - 1] >> 63);
    if (negative && d[n - 1] == SIGN_BIT && !trim(d, n - 1)) {
        extra = 0;
    }
    status = begin_result(th, &r, n + extra);
    if (status != PRIM_OK) {
        return status;
    }
    if (negative) {
        negate(r.d, d, n);
    } else {
        memcpy(r.d, d, n * sizeof *d);
    }
    if (extra) {
        r.d[n] = negative ? UINT64_MAX : 0;
    }
    return end_result(th, &r, result);
}

/* r = a * x; return the carry. */
static uint64_t multiply_row(uint64_t *r, const uint64_t *a, size_t n, uint64_t x)
{
    uint64_t carry = 0;
    size_t i;

    for (i = 0; i < n; i++) {
        r[i] = multiply_add(a[i], x, 0, &carry);
    }
    return carry;
}

/* r += a * x; return the carry. */
static uint64_t add_row(uint64_t *r, const uint64_t *a, size_t n, uint64_t x)
{
    uint64_t carry = 0;
    size_t i;

    for (i = 0; i < n; i++) {
        r[i] = multiply_add(a[i], x, r[i], &carry);
    }
    return carry;
}

/* r -= a * x; return what is left to subtract from the next digit. */
static uint64_t subtract_row(uint64_t *r, const uint64_t *a, size_t n, uint64_t x)
{
    uint64_t carry = 0;
    size_t i;

    for (i = 0; i < n; i++) {
        uint64_t low = multiply_add(a[i], x, 0, &carry), old = r[i];

        r[i] = old - low;
        carry += (uint64_t)(old < low);
    }
    return carry;
}

/* r = a + b, na >= nb; return the carry. */
static uint64_t sum(uint64_t *r, const uint64_t *a, size_t na, const uint64_t *b, size_t nb)
{
    uint64_t carry = 0;
    size_t i;

    for (i = 0; i < nb; i++) {
        r[i] = add_words(a[i], b[i], &carry);
    }
    for (; i < na; i++) {
        r[i] = add_words(a[i], 0, &carry);
    }
    return carry;
}

/* r = a - b, na >= nb; return the borrow. */
static uint64_t difference(uint64_t *r, const uint64_t *a, size_t na, const uint64_t *b, size_t nb)
{
    uint64_t borrow = 0;
    size_t i;

    for (i = 0; i < nb; i++) {
        r[i] = subtract_words(a[i], b[i], &borrow);
    }
    for (; i < na; i++) {
        r[i] = subtract_words(a[i], 0, &borrow);
    }
    return borrow;
}

/* r = |a - b|, na >= nb; return whether a < b. */
static int distance(uint64_t *r, const uint64_t *a, size_t na, const uint64_t *b, size_t nb)
{
    size_t i = na;
    int less = 0;

    while (i > 0) {
        uint64_t x = a[i - 1], y = i <= nb ? b[i - 1] : 0;

        if (x != y) {
            less = x < y;
            break;
        }
        i--;
    }
    if (less) {
        /* The digits of a beyond b are zero then. */
        difference(r, b, nb, a, nb);
        memset(r + nb, 0, (na - nb) * sizeof *r);
    } else {
        difference(r, a, na, b, nb);
    }
    return less;
}

static void multiply_basic(uint64_t *r, const uint64_t *a, size_t na, const uint64_t *b, size_t nb)
{
    size_t i;

    r[na] = multiply_row(r, a, na, b[0]);
    for (i = 1; i < nb; i++) {
        r[na + i] = add_row(r + i, a, na, b[i]);
    }
}

/* Each product of two different digits once, twice their sum, the squares. */
static void square_basic(uint64_t *r, const uint64_t *a, size_t n)
{
    uint64_t carry = 0, bit = 0;
    size_t i;

    r[0] = 0;
    if (n > 1) {
        r[n] = multiply_row(r + 1, a + 1, n - 1, a[0]);
        for (i = 1; i + 1 < n; i++) {
            r[n + i] = add_row(r + 2 * i + 1, a + i + 1, n - i - 1, a[i]);
        }
    }
    r[2 * n - 1] = 0;
    for (i = 0; i < n; i++) {
        uint64_t high, low = multiply_words(a[i], a[i], &high);
        uint64_t x = r[2 * i], y = r[2 * i + 1];

        r[2 * i] = add_words(x << 1 | bit, low, &carry);
        r[2 * i + 1] = add_words(y << 1 | x >> 63, high, &carry);
        bit = y >> 63;
    }
}

/* The scratch that multiply_equal needs. */
static uint64_t equal_scratch(uint64_t n)
{
    return 3 * n + 256;
}

/* r = a * b, both of n digits, after Karatsuba, with the product of the
 * differences of the halves, which have no more digits than the halves. */
static void multiply_equal(struct thread *th, uint64_t *r, const uint64_t *a, const uint64_t *b,
                           size_t n, uint64_t *work)
{
    size_t low = n - n / 2, high = n / 2;
    uint64_t *middle = work, *both = work + 2 * low, carry;
    int sign;

    if (a == b ? n < KARATSUBA_SQUARE : n < KARATSUBA) {
        if (a == b) {
            square_basic(r, a, n);
        } else {
            multiply_basic(r, a, n, b, n);
        }
        return;
    }
    if (n >= POLL_DIGITS && atomic_load_explicit(&th->pending, memory_order_relaxed) & PENDING_STOP) {
        safepoint_stop(th);
    }
    sign = distance(r, a, low, a + low, high);
    if (a == b) {
        sign = 1;
        multiply_equal(th, middle, r, r, low, both);
    } else {
        sign ^= !distance(r + low, b, low, b + low, high);
        multiply_equal(th, middle, r, r + low, low, both);
    }
    multiply_equal(th, r, a, b, low, both);
    multiply_equal(th, r + 2 * low, a + low, b + low, high, both);
    /* The middle is the sum of the outer products, less or plus the other. */
    carry = sum(both, r, 2 * low, r + 2 * low, 2 * high);
    if (sign) {
        carry -= difference(middle, both, 2 * low, middle, 2 * low);
    } else {
        carry += sum(middle, both, 2 * low, middle, 2 * low);
    }
    carry += sum(r + low, r + low, 2 * low, middle, 2 * low);
    for (low *= 3; carry; low++) {
        r[low] += carry;
        carry = (uint64_t)(r[low] < carry);
    }
}

/* The scratch that multiply_digits needs, na >= nb. */
static uint64_t multiply_scratch(uint64_t nb)
{
    return nb < KARATSUBA ? 0 : equal_scratch(nb) + 2 * nb;
}

/* r = a * b, na >= nb > 0. Cut the longer one in pieces as long as b. */
static void multiply_digits(struct thread *th, uint64_t *r, const uint64_t *a, size_t na,
                            const uint64_t *b, size_t nb, uint64_t *work)
{
    uint64_t *piece = work, *next = work + 2 * nb;
    size_t i;

    if (nb < KARATSUBA) {
        if (a == b && na == nb && nb > 2) {
            square_basic(r, a, na);
        } else {
            multiply_basic(r, a, na, b, nb);
        }
        return;
    }
    multiply_equal(th, r, a, b, nb, next);
    for (i = nb; na - i >= nb; i += nb) {
        uint64_t carry;

        multiply_equal(th, piece, a + i, b, nb, next);
        carry = sum(r + i, piece, nb, r + i, nb);
        memcpy(r + i + nb, piece + nb, nb * sizeof *r);
        for (piece = r + i + nb; carry; piece++) {
            carry = (uint64_t)(++*piece == 0);
        }
        piece = work;
    }
    if (i < na) {
        size_t rest = na - i, j;
        uint64_t carry = 0;

        /* Rows of b, if the rest is short, or else the same way round again. */
        if (rest < KARATSUBA) {
            multiply_basic(piece, b, nb, a + i, rest);
        } else {
            uint64_t *more = malloc((size_t)multiply_scratch(rest) * sizeof *more);

            if (more) {
                multiply_digits(th, piece, b, nb, a + i, rest, more);
                free(more);
            } else {
                multiply_basic(piece, b, nb, a + i, rest);
            }
        }
        for (j = 0; j < nb; j++) {
            r[i + j] = add_words(r[i + j], piece[j], &carry);
        }
        for (; j < nb + rest; j++) {
            r[i + j] = add_words(piece[j], 0, &carry);
        }
    }
}

/* Both primes have primitive root 31. With N points and B-bit digits,
 * each coefficient (including carry) is below (N/2) * 2^(2B). Use
 * 20, 19 and 18 bits through 2^22, 2^24 and 2^26 points respectively,
 * keeping that bound at 2^61. The largest transform uses 768 MiB. */
#define NTT_MIN_WORDS 50000     /* about a million decimal digits per operand */
#define NTT_LIMIT (1u << 26)
#define NTT_MIN_BITS 18
#define NTT_MASK(bits) ((1u << (bits)) - 1)
#define NTT_P 1811939329u
#define NTT_Q 2013265921u

_Static_assert(NTT_P < NTT_Q && NTT_Q < (1u << 31), "NTT residue sums must fit in 32 bits");
_Static_assert((NTT_P - 1) % NTT_LIMIT == 0 && (NTT_Q - 1) % NTT_LIMIT == 0,
               "both primes must support the longest transform");
_Static_assert((uint64_t)NTT_P * NTT_Q > ((uint64_t)(NTT_LIMIT / 2) << (2 * NTT_MIN_BITS)),
               "NTT coefficients must fit the product of the primes");

static uint32_t ntt_power(uint64_t x, uint32_t e, uint32_t p)
{
    uint64_t y = 1;

    while (e) {
        if (e & 1) {
            y = y * x % p;
        }
        x = x * x % p;
        e >>= 1;
    }
    return (uint32_t)y;
}

/* Montgomery multiplication by a root scaled by 2^32. Both primes are
 * 1 modulo 2^16, so p - 2 is the negative inverse of p modulo 2^32. */
static uint32_t times_root(uint32_t x, uint32_t root, uint32_t p)
{
    uint64_t z = (uint64_t)x * root;
    uint32_t m = (uint32_t)z * (p - 2);
    uint32_t t = (uint32_t)((z + (uint64_t)m * p) >> 32);

    return t >= p ? t - p : t;
}

/* Decimate in frequency going forward and in time going back: the pointwise
 * product stays in bit-reversed order. Generate the roots a stage at a time. */
static void ntt(struct thread *th, uint32_t *a, size_t n, uint32_t p, int inverse)
{
    uint32_t one = (uint32_t)((UINT64_C(1) << 32) % p);
    size_t width, k, j;

    for (width = inverse ? 2 : n; width >= 2 && width <= n;
         width = inverse ? width * 2 : width / 2) {
        size_t half = width / 2;
        uint32_t e = (p - 1) / (uint32_t)width;
        uint32_t root = ntt_power(31, inverse ? p - 1 - e : e, p);
        uint32_t step = (uint32_t)(((uint64_t)root << 32) % p);

        if (atomic_load(&th->pending) & PENDING_STOP) {
            safepoint_stop(th);
        }
        for (k = 0; k < n; k += width) {
            uint32_t w = one;

            for (j = k; j < k + half; j++) {
                uint32_t x = a[j], y = a[j + half], sum, diff;

                if (inverse) {
                    y = times_root(y, w, p);
                }
                sum = x + y;
                diff = x >= y ? x - y : x + p - y;
                a[j] = sum >= p ? sum - p : sum;
                a[j + half] = inverse ? diff : times_root(diff, w, p);
                w = times_root(w, step, p);
            }
        }
    }
}

static uint64_t ntt_digits(const struct integer *a, unsigned bits)
{
    return ((uint64_t)a->n * 64 + bits - 1) / bits;
}

static void ntt_load(uint32_t *v, size_t n, const struct integer *a, unsigned bits)
{
    size_t i, first = first_nonzero(a), count = (size_t)ntt_digits(a, bits);

    for (i = 0; i < count; i++) {
        size_t word = i * bits / 64;
        unsigned shift = (unsigned)(i * bits % 64);
        uint64_t x = magnitude_digit(a, first, word) >> shift;

        if (shift > 64 - bits) {
            x |= magnitude_digit(a, first, word + 1) << (64 - shift);
        }
        v[i] = (uint32_t)x & NTT_MASK(bits);
    }
    memset(v + count, 0, (n - count) * sizeof *v);
}

static int ntt_product(struct thread *th, const struct integer *a, const struct integer *b,
                       size_t count, unsigned bits, value *result)
{
    size_t i, n = 1, nr = 0;
    uint32_t *x, *y, *saved;
    uint32_t inverse_p_mod_q = ntt_power(NTT_P, NTT_Q - 2, NTT_Q);
    uint64_t carry = 0, buffer = 0;
    unsigned pass, buffered = 0;
    int status;

    while (n < count) {
        n *= 2;
    }
    x = malloc((2 * n + count) * sizeof *x);
    if (!x) {
        return prim_heap_error(th, (2 * n + count) * sizeof *x);
    }
    y = x + n;
    saved = y + n;
    for (pass = 0; pass < 2; pass++) {
        uint32_t p = pass ? NTT_Q : NTT_P;
        uint32_t *residues = pass ? x : saved;
        const uint32_t *other = a->d == b->d ? x : y;

        /* n divides p - 1, so -(p - 1)/n is the inverse of n modulo p. */
        uint32_t scale = p - (p - 1) / (uint32_t)n;

        scale = (uint32_t)(((uint64_t)scale << 32) % p);
        ntt_load(x, n, a, bits);
        ntt(th, x, n, p, 0);
        if (other != x) {
            ntt_load(y, n, b, bits);
            ntt(th, y, n, p, 0);
        }
        for (i = 0; i < n; i++) {
            x[i] = (uint32_t)((uint64_t)x[i] * other[i] % p);
        }
        ntt(th, x, n, p, 1);
        for (i = 0; i < count; i++) {
            residues[i] = times_root(x[i], scale, p);
        }
    }
    /* Reconstruct by the Chinese remainder theorem, carrying into the
     * extra digit included in COUNT. Reuse Y for the 32-bit product. */
    for (i = 0; i < count; i++) {
        uint64_t delta = x[i] + NTT_Q - saved[i];
        uint64_t c = saved[i] + NTT_P * (delta * inverse_p_mod_q % NTT_Q) + carry;

        carry = c >> bits;
        buffer |= (c & NTT_MASK(bits)) << buffered;
        buffered += bits;
        if (buffered >= 32) {
            y[nr++] = (uint32_t)buffer;
            buffer >>= 32;
            buffered -= 32;
        }
    }
    /* Pair the 32-bit digits in place. */
    if (nr % 2) {
        y[nr++] = 0;
    }
    for (i = 0; i < nr; i += 2) {
        uint64_t word = y[i] | (uint64_t)y[i + 1] << 32;

        memcpy(y + i, &word, sizeof word);
    }
    status = magnitude_result(th, (const uint64_t *)(const void *)y, nr / 2, a->sign != b->sign, result);
    free(x);
    return status;
}

static int multiply(struct thread *th, const struct integer *a, const struct integer *b,
                    value *result)
{
    int negative = a->sign != b->sign;
    uint64_t local[2 * SMALL_DIGITS + 2], *copies = local, *work = NULL, space;
    const uint64_t *x, *y;
    size_t nx, ny;
    struct draft r;
    int status;

    if (a->n == 1 && b->n == 1) {
        uint64_t p[2];

        p[0] = multiply_words((a->d[0] ^ a->sign) - a->sign, (b->d[0] ^ b->sign) - b->sign, &p[1]);
        if (negative) {
            p[1] = ~p[1] + (uint64_t)(p[0] == 0);
            p[0] = 0 - p[0];
        }
        return signed_result(th, p, 2, result);
    }
    if ((a->n == 1 && !a->d[0]) || (b->n == 1 && !b->d[0])) {
        *result = make_fixnum(0);
        return PRIM_OK;
    }
    if (a->n >= NTT_MIN_WORDS && b->n >= NTT_MIN_WORDS &&
        a->n <= 2 * b->n && b->n <= 2 * a->n) {
        unsigned bits;

        /* Each extra bit per digit costs a factor of four in capacity. */
        for (bits = 20; bits >= NTT_MIN_BITS; bits--) {
            uint64_t count = ntt_digits(a, bits) + ntt_digits(b, bits);

            if (count <= (NTT_LIMIT >> (2 * (bits - NTT_MIN_BITS)))) {
                return ntt_product(th, a, b, (size_t)count, bits, result);
            }
        }
    }
    if (a->n < b->n) {
        const struct integer *t = a;

        a = b;
        b = t;
    }
    /* Copies of negative factors first, then what Karatsuba needs. */
    space = (a->sign ? a->n : 0) + (b->sign ? b->n : 0);
    if (space > sizeof local / sizeof *local || b->n >= KARATSUBA) {
        space += multiply_scratch(b->n);
        if (space > SIZE_MAX / sizeof *work) {
            return prim_heap_error(th, SIZE_MAX);
        }
        work = copies = malloc((size_t)(space ? space : 1) * sizeof *work);
        if (!work) {
            return prim_heap_error(th, space * sizeof *work);
        }
    }
    x = magnitude_of(a, copies, &nx);
    copies += a->sign ? a->n : 0;
    y = a->d == b->d && a->n == b->n ? x : magnitude_of(b, copies, &ny);
    if (y == x) {
        ny = nx;
    } else {
        copies += b->sign ? b->n : 0;
    }
    if (nx < ny) {
        const uint64_t *t = x;
        size_t n = nx;

        x = y;
        nx = ny;
        y = t;
        ny = n;
    }
    /* One more digit for the sign if the product can fill the others. */
    status = begin_result(th, &r, nx + ny + (size_t)(leading_zeros(x[nx - 1]) +
                                                     leading_zeros(y[ny - 1]) < 2));
    if (status == PRIM_OK) {
        r.d[r.n - 1] = 0;
        if (r.object) {
            /* The product may stop for a collection. */
            handle_push(th, r.object);
        }
        multiply_digits(th, r.d, x, nx, y, ny, copies);
        if (r.object) {
            handle_pop(th, 1);
        }
        if (negative) {
            negate(r.d, r.d, r.n);
        }
        status = end_result(th, &r, result);
    }
    free(work);
    return status;
}

/* The quotient of high and low, two digits, by the divisor, which is greater
 * than high and has its top bit set, and the remainder: Algorithm D with
 * half digits. Only for reciprocals and other divisions by a new divisor. */
static uint64_t divide_words(uint64_t high, uint64_t low, uint64_t divisor, uint64_t *remainder)
{
    const uint64_t half = UINT64_C(1) << 32;
    uint64_t dh = divisor >> 32, dl = (uint32_t)divisor, q = 0;
    int i;

    for (i = 0; i < 2; i++) {
        uint64_t next = low >> 32, trial = high / dh, rest = high - trial * dh;

        while (trial >= half || trial * dl > (rest << 32 | next)) {
            trial--;
            rest += dh;
            if (rest >= half) {
                break;
            }
        }
        high = (high << 32 | next) - trial * divisor;
        low <<= 32;
        q = q << 32 | (uint32_t)trial;
    }
    *remainder = high;
    return q;
}

/* The reciprocal of d, whose top bit is set: (2^128 - 1) / d - 2^64. */
static uint64_t reciprocal(uint64_t d)
{
    uint64_t rest;

    return divide_words(~d, UINT64_MAX, d, &rest);
}

/* The same quotient as divide_words with the reciprocal v of d. */
static inline uint64_t divide_by(uint64_t high, uint64_t low, uint64_t d, uint64_t v,
                                 uint64_t *remainder)
{
    uint64_t q1, q0 = multiply_words(v, high, &q1), rest;

    q0 += low;
    q1 += high + (uint64_t)(q0 < low) + 1;
    rest = low - q1 * d;
    if (rest > q0) {
        q1--;
        rest += d;
    }
    if (rest >= d) {
        q1++;
        rest -= d;
    }
    *remainder = rest;
    return q1;
}

/* Set q, which may be a or NULL, to the quotient of a by d, which was shifted
 * left by its s leading zeros and has the reciprocal v. Return the remainder. */
static uint64_t divide_row_by(uint64_t *q, const uint64_t *a, size_t n, uint64_t d, unsigned s,
                              uint64_t v)
{
    uint64_t rest = 0, digit;
    size_t i;

    if (s) {
        rest = a[n - 1] >> (64 - s);
    }
    for (i = n; i > 0; i--) {
        uint64_t low = a[i - 1] << s;

        if (s && i > 1) {
            low |= a[i - 2] >> (64 - s);
        }
        digit = divide_by(rest, low, d, v, &rest);
        if (q) {
            q[i - 1] = digit;
        }
    }
    return rest >> s;
}

/* The same for any d but 0. */
static uint64_t divide_row(uint64_t *q, const uint64_t *a, size_t n, uint64_t d)
{
    unsigned s = leading_zeros(d);

    if (n == 1) {
        uint64_t x = a[0];

        if (q) {
            q[0] = x / d;
        }
        return x % d;
    }
    return divide_row_by(q, a, n, d << s, s, reciprocal(d << s));
}

/* The reciprocal of the two digits d1 and d0, the top bit of d1 set:
 * (2^192 - 1) / d - 2^64. */
static uint64_t reciprocal_of_two(uint64_t d1, uint64_t d0)
{
    uint64_t v = reciprocal(d1), p = d1 * v + d0, high, low;

    if (p < d0) {
        v--;
        if (p >= d1) {
            v--;
            p -= d1;
        }
        p -= d1;
    }
    low = multiply_words(v, d0, &high);
    p += high;
    if (p < high) {
        v--;
        if (p > d1 || (p == d1 && low >= d0)) {
            v--;
        }
    }
    return v;
}

/* Algorithm D. v has at least two digits; u has room for one more. The
 * quotient has nu - nv + 1 digits; the remainder replaces the low nv digits
 * of u. v is changed. */
static void divide_digits(uint64_t *q, uint64_t *u, size_t nu, uint64_t *v, size_t nv)
{
    unsigned s = leading_zeros(v[nv - 1]);
    uint64_t d1, d0, inverse;
    size_t i, j;

    if (s) {
        for (i = nv - 1; i > 0; i--) {
            v[i] = v[i] << s | v[i - 1] >> (64 - s);
        }
        v[0] <<= s;
        u[nu] = u[nu - 1] >> (64 - s);
        for (i = nu - 1; i > 0; i--) {
            u[i] = u[i] << s | u[i - 1] >> (64 - s);
        }
        u[0] <<= s;
    } else {
        u[nu] = 0;
    }
    d1 = v[nv - 1];
    d0 = v[nv - 2];
    inverse = reciprocal_of_two(d1, d0);
    for (j = nu - nv + 1; j > 0; j--) {
        uint64_t *w = u + j - 1;
        uint64_t u2 = w[nv], u1 = w[nv - 1], u0 = w[nv - 2], trial;

        if (u2 == d1 && u1 == d0) {
            trial = UINT64_MAX;
            w[nv] = u2 - subtract_row(w, v, nv, trial);
        } else {
            /* The quotient of three digits by two, and the remainder. */
            uint64_t q0, r1, r0, t1, t0, borrow = 0, less;

            q0 = multiply_words(inverse, u2, &trial);
            q0 += u1;
            trial += u2 + (uint64_t)(q0 < u1);
            r1 = u1 - trial * d1;
            t0 = multiply_words(d0, trial, &t1);
            r0 = subtract_words(u0, t0, &borrow);
            r1 = r1 - t1 - borrow;
            borrow = 0;
            r0 = subtract_words(r0, d0, &borrow);
            r1 = r1 - d1 - borrow;
            trial++;
            if (r1 >= q0) {
                uint64_t carry = 0;

                trial--;
                r0 = add_words(r0, d0, &carry);
                r1 += d1 + carry;
            }
            if (r1 > d1 || (r1 == d1 && r0 >= d0)) {
                trial++;
                borrow = 0;
                r0 = subtract_words(r0, d0, &borrow);
                r1 = r1 - d1 - borrow;
            }
            /* The two top digits are done; now the others. */
            less = subtract_row(w, v, nv - 2, trial);
            borrow = 0;
            w[nv - 2] = subtract_words(r0, less, &borrow);
            w[nv - 1] = r1 - borrow;
            w[nv] = (uint64_t)0 - (uint64_t)(r1 < borrow);
        }
        if (w[nv]) {
            trial--;
            w[nv] += sum(w, w, nv, v, nv);
        }
        q[j - 1] = trial;
    }
    if (s) {
        for (i = 0; i + 1 < nv; i++) {
            u[i] = u[i] >> s | u[i + 1] << (64 - s);
        }
        u[i] >>= s;
    }
}

static int truncate_integer(struct thread *th, const struct integer *a,
                            const struct integer *b, value *result)
{
    uint64_t space = 2 * (uint64_t)a->n + b->n + 2;
    uint64_t local[2 * SMALL_DIGITS], *work = local, *u, *v, *q;
    size_t nu, nv, nq;
    value quotient, remainder;
    int status;

    if (space > sizeof local / sizeof *local) {
        if (space > SIZE_MAX / sizeof *work) {
            return prim_heap_error(th, SIZE_MAX);
        }
        work = malloc((size_t)space * sizeof *work);
        if (!work) {
            return prim_heap_error(th, space * sizeof *work);
        }
    }
    u = work;
    v = u + a->n + 1;
    q = v + b->n;
    nu = copy_magnitude(a, u);
    nv = copy_magnitude(b, v);
    nq = nu >= nv ? nu - nv + 1 : 0;
    if (nq) {
        if (nv == 1) {
            u[0] = divide_row(q, u, nu, v[0]);
        } else {
            divide_digits(q, u, nu, v, nv);
        }
    }
    status = magnitude_result(th, q, nq, a->sign != b->sign, &quotient);
    if (status == PRIM_OK) {
        handle_push(th, quotient);
        status = magnitude_result(th, u, nu < nv ? nu : nv, a->sign != 0, &remainder);
        if (status == PRIM_OK) {
            *result = make_cons(th, quotient, remainder);
            if (!*result) {
                status = prim_heap_error(th, 2 * WORD_BYTES);
            }
        }
        handle_pop(th, 1);
    }
    if (work != local) {
        free(work);
    }
    return status;
}

/* Euclid's algorithm; and while the operands are long, the binary one, whose
 * steps are more but take no division. */
static uint64_t word_gcd(uint64_t x, uint64_t y)
{
    if ((x | y) >> 48 && x && y) {
        unsigned twos = trailing_zeros(x | y);

        x >>= trailing_zeros(x);
        y >>= trailing_zeros(y);
        while (x != y) {
            uint64_t less = x < y ? x : y, more = x < y ? y - x : x - y;

            x = less;
            y = more >> trailing_zeros(more);
        }
        return x << twos;
    }
    while (y) {
        uint64_t r = x % y;

        x = y;
        y = r;
    }
    return x;
}

/* A rational whose parts are fixnums, or whose numerator is and whose
 * denominator is 1. */
struct small_rational {
    int64_t numerator, denominator;
};

static int small_rational(value v, struct small_rational *r)
{
    if (is_fixnum(v)) {
        r->numerator = fixnum_value(v);
        r->denominator = 1;
        return 1;
    }
    if (is_type(v, MISER_WIDETAG_RATIO)) {
        value n = obj(v)[MISER_RATIO_NUMERATOR], d = obj(v)[MISER_RATIO_DENOMINATOR];

        if (is_fixnum(n | d)) {
            r->numerator = fixnum_value(n);
            r->denominator = fixnum_value(d);
            return 1;
        }
    }
    return 0;
}

static inline uint64_t magnitude(int64_t x)
{
    return x < 0 ? 0 - (uint64_t)x : (uint64_t)x;
}

/* Multiply unless the magnitude of the product can exceed 2^61. */
static inline int multiply_small(int64_t x, int64_t y, int64_t *product)
{
    uint64_t ux = magnitude(x), uy = magnitude(y);

    if ((ux | uy) >> 30 && uy && ux > (UINT64_C(1) << 61) / uy) {
        return 0;
    }
    *product = x * y;
    return 1;
}

/* The greatest common divisor, often of 1 and another. */
static inline int64_t small_gcd(int64_t x, int64_t y)
{
    return x == 1 || y == 1 ? 1 : (int64_t)word_gcd(magnitude(x), magnitude(y));
}

/* Set *order to a negative number, 0, or a positive one, as a is less than b,
 * equal, or greater. Return 0 unless both are integers or have fixnum parts. */
int rational_order(value a, value b, int *order)
{
    struct small_rational x, y;
    struct integer i, j;

    if (integer_view(a, &i) && integer_view(b, &j)) {
        *order = compare(&i, &j);
        return 1;
    }
    if (!small_rational(a, &x) || !small_rational(b, &y)) {
        return 0;
    }
    if ((x.numerator ^ y.numerator) < 0) {
        *order = x.numerator < 0 ? -1 : 1;
    } else {
        uint64_t h1, h2, l1 = multiply_words(magnitude(x.numerator), (uint64_t)y.denominator, &h1);
        uint64_t l2 = multiply_words(magnitude(y.numerator), (uint64_t)x.denominator, &h2);
        int above = h1 != h2 ? (h1 > h2 ? 1 : -1) : (l1 > l2) - (l1 < l2);

        *order = x.numerator < 0 ? -above : above;
    }
    return 1;
}

/* Set *result to the sum, difference, product, or quotient, as op, a MISER_OP_
 * code, says. Return 0 without an effect if a or b is not a small rational, the result isn't one, a
 * divisor is zero, or there is no room for a ratio. As in %RATIONAL-OP, take
 * the common divisors before the products. */
int rational_arithmetic(struct thread *th, unsigned op, value a, value b, value *result)
{
    struct small_rational x, y;
    int64_t n, d, g, h;
    value *p;

    if (!small_rational(a, &x) || !small_rational(b, &y)) {
        return 0;
    }
    /* Often one operand leaves the other as it is. */
    if (op == MISER_OP_ADD || op == MISER_OP_SUB ? b == make_fixnum(0) : b == make_fixnum(1)) {
        *result = a;
        return 1;
    }
    if ((op == MISER_OP_ADD && a == make_fixnum(0)) || (op == MISER_OP_MUL && a == make_fixnum(1))) {
        *result = b;
        return 1;
    }
    if (op == MISER_OP_ADD || op == MISER_OP_SUB) {
        int64_t left, right;

        g = small_gcd(x.denominator, y.denominator);
        if (!multiply_small(x.numerator, y.denominator / g, &left) ||
            !multiply_small(y.numerator, x.denominator / g, &right)) {
            return 0;
        }
        n = op == MISER_OP_ADD ? left + right : left - right;
        h = small_gcd(n, g);
        n /= h;
        if (!multiply_small(x.denominator / g, y.denominator / h, &d)) {
            return 0;
        }
    } else {
        if (op != MISER_OP_MUL) {
            int64_t t = y.numerator;

            if (!t) {
                return 0;
            }
            /* Keep the sign in the numerator. */
            y.numerator = t < 0 ? -y.denominator : y.denominator;
            y.denominator = t < 0 ? -t : t;
        }
        g = small_gcd(x.numerator, y.denominator);
        h = small_gcd(y.numerator, x.denominator);
        if (!multiply_small(x.numerator / g, y.numerator / h, &n) ||
            !multiply_small(x.denominator / h, y.denominator / g, &d)) {
            return 0;
        }
    }
    if (n < MISER_MOST_NEGATIVE_FIXNUM || n > (int64_t)MISER_MOST_POSITIVE_FIXNUM ||
        d > (int64_t)MISER_MOST_POSITIVE_FIXNUM) {
        return 0;
    }
    if (d == 1) {
        *result = make_fixnum(n);
        return 1;
    }
    if (!room_to_box(th)) {
        return 0;
    }
    p = alloc_raw(th, MISER_RATIO_FIXED_WORDS, make_header(MISER_WIDETAG_RATIO, 0, 0));
    if (!p) {
        return 0;
    }
    p[MISER_RATIO_NUMERATOR] = make_fixnum(n);
    p[MISER_RATIO_DENOMINATOR] = make_fixnum(d);
    *result = tag_pointer(p, MISER_OBJECT_LOWTAG);
    return 1;
}

/* The 63 bits of u, of at least two digits, that follow the shift highest. */
static uint64_t prefix63(const uint64_t *u, size_t n, unsigned shift)
{
    return (shift ? u[n - 1] << shift | u[n - 2] >> (64 - shift) : u[n - 1]) >> 1;
}

/* Set u to c[0] * u + c[1] * v, and v to c[2] * u + c[3] * v. Of the first two
 * coefficients one is not positive and the other not negative, and the last
 * two have the opposite signs. Neither result is negative or has more digits. */
static void lehmer_step(uint64_t *u, uint64_t *v, size_t n, const int64_t c[4])
{
    int flip = c[0] < 0 || c[1] > 0;
    uint64_t a = c[0] < 0 ? 0 - (uint64_t)c[0] : (uint64_t)c[0];
    uint64_t b = c[1] < 0 ? 0 - (uint64_t)c[1] : (uint64_t)c[1];
    uint64_t e = c[2] < 0 ? 0 - (uint64_t)c[2] : (uint64_t)c[2];
    uint64_t f = c[3] < 0 ? 0 - (uint64_t)c[3] : (uint64_t)c[3];
    uint64_t ca = 0, cb = 0, ce = 0, cf = 0, less1 = 0, less2 = 0;
    size_t i;

    for (i = 0; i < n; i++) {
        uint64_t x = u[i], y = v[i];
        uint64_t p = multiply_add(a, x, 0, &ca), q = multiply_add(b, y, 0, &cb);
        uint64_t s = multiply_add(e, x, 0, &ce), t = multiply_add(f, y, 0, &cf);

        /* The signs of the two rows are opposite. */
        u[i] = flip ? subtract_words(q, p, &less1) : subtract_words(p, q, &less1);
        v[i] = flip ? subtract_words(s, t, &less2) : subtract_words(t, s, &less2);
    }
}

/* Lehmer's GCD: run Euclid on the leading 63 bits of the larger operand
 * and the same bits of the other. Apply the accumulated steps in one pass. */
static int lehmer(uint64_t *u, uint64_t *v, size_t n)
{
    const uint64_t margin = UINT64_C(1) << 32;
    unsigned shift = leading_zeros(u[n - 1] | v[n - 1]);
    uint64_t x = prefix63(u, n, shift), y = prefix63(v, n, shift);
    int64_t c[4] = {1, 0, 0, 1};

    while (y >= margin) {
        uint64_t r = x % y;
        int64_t q = (int64_t)(x / y), e, f;

        /* Each new coefficient is bounded by the larger original prefix
         * divided by y, hence < 2^31. The two in each row have opposite
         * signs, so omitted bits perturb each remainder by < 2^31. Keep
         * only steps for which the true remainder is between 0 and y. */
        if (r < margin || y - r < margin) {
            break;
        }
        e = c[0] - q * c[2];
        f = c[1] - q * c[3];
        c[0] = c[2];
        c[1] = c[3];
        c[2] = e;
        c[3] = f;
        x = y;
        y = r;
    }
    if (!c[2]) {
        return 0;
    }
    lehmer_step(u, v, n, c);
    return 1;
}

static int integer_gcd(struct thread *th, const struct integer *a,
                       const struct integer *b, value *result)
{
    uint64_t max = a->n > b->n ? a->n : b->n;
    uint64_t space = 2 * (max + a->n + b->n) + 4;
    uint64_t local[2 * SMALL_DIGITS], *work = local, *u, *v, *scratch;
    size_t nu, nv;
    int status;

    if (a->n == 1 && b->n == 1) {
        return unsigned_result(th, word_gcd((a->d[0] ^ a->sign) - a->sign,
                                            (b->d[0] ^ b->sign) - b->sign), result);
    }
    if (space > sizeof local / sizeof *local) {
        if (space > SIZE_MAX / sizeof *work) {
            return prim_heap_error(th, SIZE_MAX);
        }
        work = malloc((size_t)space * sizeof *work);
        if (!work) {
            return prim_heap_error(th, space * sizeof *work);
        }
    }
    u = work;
    v = u + a->n + 1;
    scratch = v + b->n + 1;
    nu = copy_magnitude(a, u);
    nv = copy_magnitude(b, v);
    while (nv && (nu > 1 || nv > 1)) {
        uint64_t *tmp;
        size_t n;

        if (nu == nv + 1) {
            v[nv] = 0;
        }
        if (nu > 1 && nu >= nv && nu <= nv + 1 && lehmer(u, v, nu)) {
            nu = trim(u, nu);
            nv = trim(v, nu);
            continue;
        }
        if (nu >= nv) {
            /* One exact step. Algorithm D normalizes its divisor in place. */
            if (nv == 1) {
                u[0] = divide_row(NULL, u, nu, v[0]);
            } else {
                memcpy(scratch, v, nv * sizeof *v);
                divide_digits(scratch + nv, u, nu, scratch, nv);
            }
            nu = trim(u, nv);
        }
        tmp = u;
        u = v;
        v = tmp;
        n = nu;
        nu = nv;
        nv = n;
    }
    if (nu && nv) {
        status = unsigned_result(th, word_gcd(u[0], v[0]), result);
    } else {
        status = magnitude_result(th, nu ? u : v, nu ? nu : nv, 0, result);
    }
    if (work != local) {
        free(work);
    }
    return status;
}

/* Set *result to what the instruction op, one of ADD, SUB, MUL, LOGAND,
 * LOGIOR, LOGXOR, and ASH, gives for the integers a and b. Return 0 without
 * an effect if they aren't integers or are long, or if there is no room for
 * the result: this never collects. */
int integer_arithmetic(struct thread *th, unsigned op, value a, value b, value *result)
{
    struct integer x, y;
    size_t n;

    if (!integer_view(a, &x) || !integer_view(b, &y)) {
        return 0;
    }
    if (op == MISER_OP_ASH) {
        int64_t bits;

        if (!is_fixnum(b)) {
            return 0;
        }
        bits = fixnum_value(b);
        if (bits > 64 * SMALL_DIGITS) {
            return 0;
        }
        n = x.n + (bits > 0 ? (size_t)bits / 64 + 1 : 0);
    } else if (op == MISER_OP_MUL) {
        n = x.n + y.n + 1;
    } else {
        n = (x.n > y.n ? x.n : y.n) + 1;
    }
    if (n > SMALL_DIGITS || !room_for_digits(th, n)) {
        return 0;
    }
    switch (op) {
    case MISER_OP_ADD:
    case MISER_OP_SUB:
        return add(th, &x, &y, op == MISER_OP_SUB, result) == PRIM_OK;
    case MISER_OP_MUL:
        return multiply(th, &x, &y, result) == PRIM_OK;
    case MISER_OP_ASH:
        return shift(th, &x, fixnum_value(b), result) == PRIM_OK;
    default:
        return logical(th, op, &x, &y, result) == PRIM_OK;
    }
}

static uint64_t integer_float_bits(const struct integer *a, int single, int *overflow)
{
    unsigned precision = single ? 24 : 53, maximum = single ? 128 : 1024;
    uint64_t sign = a->sign ? (single ? UINT64_C(1) << 31 : SIGN_BIT) : 0;
    uint64_t infinity = single ? UINT64_C(0x7F800000) : UINT64_C(0x7FF0000000000000);
    size_t first = first_nonzero(a), n = a->n, shift, word, i;
    unsigned part;
    uint64_t length, significand, sticky = 0;

    *overflow = 0;
    while (n && !magnitude_digit(a, first, n - 1)) {
        n--;
    }
    if (!n) {
        return 0;
    }
    length = (uint64_t)(n - 1) * 64 + word_length(magnitude_digit(a, first, n - 1));
    if (length > maximum) {
        *overflow = 1;
        return sign | infinity;
    }
    shift = length > precision ? (size_t)length - precision : 0;
    word = shift / 64;
    part = (unsigned)(shift % 64);
    significand = magnitude_digit(a, first, word) >> part;
    if (part) {
        significand |= magnitude_digit(a, first, word + 1) << (64 - part);
    }
    if (shift) {
        size_t guard = shift - 1;
        uint64_t low = magnitude_digit(a, first, guard / 64);
        unsigned bit = (unsigned)(guard % 64);

        for (i = 0; i < guard / 64; i++) {
            sticky |= magnitude_digit(a, first, i);
        }
        sticky |= low & ((UINT64_C(1) << bit) - 1);
        if ((low >> bit & 1) && (sticky || (significand & 1))) {
            significand++;
            if (significand == UINT64_C(1) << precision) {
                significand >>= 1;
                length++;
            }
        }
    } else {
        significand <<= precision - (unsigned)length;
    }
    if (length > maximum) {
        *overflow = 1;
        return sign | infinity;
    }
    return sign | (uint64_t)(length + maximum - 2) << (precision - 1) |
           (significand & ((UINT64_C(1) << (precision - 1)) - 1));
}

/* Decode the IEEE fields without arithmetic on the float (including NaNs).
 * Return 0 for a nonfloat, 1 for finite, and 2 for nonfinite. */
static int unpack_float(value v, uint64_t *sig, int *exponent, int *negative)
{
    uint64_t bits, exp;
    unsigned fraction, bias, limit;

    if (is_single_float(v)) {
        bits = v >> MISER_IMMEDIATE_PAYLOAD_SHIFT;
        fraction = 23;
        bias = 127;
        limit = 255;
        *negative = (int)(bits >> 31);
    } else if (is_flonum(v) || is_type(v, MISER_WIDETAG_DOUBLE_FLOAT)) {
        bits = is_flonum(v) ? double_bits(flonum_value(v)) : obj(v)[MISER_DOUBLE_FLOAT_BITS];
        fraction = 52;
        bias = 1023;
        limit = 2047;
        *negative = (int)(bits >> 63);
    } else {
        return 0;
    }
    exp = bits >> fraction & limit;
    *sig = bits & ((UINT64_C(1) << fraction) - 1);
    *exponent = (int)(exp ? exp : 1) - (int)bias - (int)fraction;
    if (exp) {
        *sig |= UINT64_C(1) << fraction;
    }
    return exp == limit ? 2 : 1;
}

static int from_float(struct thread *th, unsigned prim, value arg, value *result)
{
    uint64_t sig, d[18] = {0};
    int exponent, negative, kind;
    size_t n = 2, i, word;

    kind = unpack_float(arg, &sig, &exponent, &negative);
    if (!kind) {
        return prim_type_error(th, arg, MISER_CLASS_DOUBLE_FLOAT);
    }
    if (kind == 2) {
        return prim_numeric_error(th, MISER_TRAP_FLOATING_POINT_INVALID_OPERATION,
                                  prim, arg, make_fixnum(0));
    }
    if (prim == MISER_PRIM_FLOAT_DECODE) {
        value v;

        if (!sig) {
            exponent = 0;
        }
        v = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 3);
        if (!v) {
            return prim_heap_error(th, 4 * WORD_BYTES);
        }
        obj(v)[1] = make_fixnum((int64_t)sig);
        obj(v)[2] = make_fixnum(exponent);
        obj(v)[3] = make_fixnum(negative ? -1 : 1);
        *result = v;
        return PRIM_OK;
    }
    if (exponent < 0) {
        d[0] = exponent <= -64 ? 0 : sig >> (unsigned)-exponent;
    } else {
        unsigned part = (unsigned)exponent % 64;

        word = (size_t)exponent / 64;
        d[word] = sig << part;
        d[word + 1] = part ? sig >> (64 - part) : 0;
        n = word + 3;
    }
    if (negative) {
        uint64_t carry = 1;

        for (i = 0; i < n; i++) {
            d[i] = ~d[i] + carry;
            carry = carry && d[i] == 0;
        }
    }
    return signed_result(th, d, n, result);
}

/* Conversions between integers or floats and digits. Those of long integers
 * that take a time quadratic in the length are left to Lisp, which splits
 * them in halves. */

/* The most digits of an integer that INTEGER-DIGITS converts by division. */
#define DIVISION_DIGITS 60
/* The digits of the integers that the conversions of floats need: 5^400 and
 * the least doubles have less than 1100 bits. */
#define FLOAT_DIGITS 24

/* The largest power of base below 2^64, and its exponent in *width. */
static uint64_t chunk_power(unsigned base, unsigned *width)
{
    uint64_t power = base;

    if (base == 10) {
        *width = 19;
        return UINT64_C(10000000000000000000);
    }
    for (*width = 1; power <= UINT64_MAX / base; ++*width) {
        power *= base;
    }
    return power;
}

/* Write the digits of x before p, at least width of them. */
static unsigned char *write_digits(unsigned char *p, uint64_t x, unsigned base, unsigned width)
{
    static const char digits[] = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ";
    unsigned char *end = p;

    if (base == 10) {
        while (x >= 10) {
            uint64_t q = x / 100;
            unsigned r = (unsigned)(x - q * 100);

            *--p = (unsigned char)('0' + r % 10);
            *--p = (unsigned char)('0' + r / 10);
            x = q;
        }
    }
    while (x) {
        *--p = (unsigned char)digits[x % base];
        x /= base;
    }
    while ((size_t)(end - p) < width) {
        *--p = '0';
    }
    return p;
}

/* INTEGER-DIGITS: (integer base). */
static int integer_digits(struct thread *th, const struct integer *a, unsigned base, value *result)
{
    uint64_t local[SMALL_DIGITS], *d = local;
    unsigned char text[640], *copy = text, *p;
    unsigned width, shift;
    size_t n, size;

    if (a->n == 1 && base >= 8) {
        /* At most 22 digits and a sign. */
        p = write_digits(text + 24, (a->d[0] ^ a->sign) - a->sign, base, 1);
        if (a->sign) {
            *--p = '-';
        }
        n = (size_t)(text + 24 - p);
        *result = alloc_object(th, MISER_WIDETAG_STRING, n);
        if (!*result) {
            return prim_heap_error(th, n + 2 * WORD_BYTES);
        }
        memcpy(obj(*result) + 1, p, n);
        return PRIM_OK;
    }
    shift = base & (base - 1) ? 0 : trailing_zeros(base);
    /* No base has more than 59 bits to spare in its chunk. */
    size = shift ? a->n * 64 / shift + 2 : (a->n * 64 / 58 + 1) * 41 + 1;

    if (!shift && a->n > DIVISION_DIGITS) {
        *result = vm.nil;
        return PRIM_OK;
    }
    if (a->n > SMALL_DIGITS || size > sizeof text) {
        d = malloc(a->n * sizeof *d + size);
        if (!d) {
            return prim_heap_error(th, a->n * sizeof *d + size);
        }
        copy = (unsigned char *)(d + a->n);
    }
    p = copy + size;
    n = copy_magnitude(a, d);
    if (shift) {
        uint64_t bits = n * 64, i;

        bits -= n ? leading_zeros(d[n - 1]) : 0;
        for (i = 0; i < bits; i += shift) {
            size_t w = (size_t)(i / 64);
            unsigned part = (unsigned)(i % 64);
            uint64_t x = d[w] >> part;

            if (part + shift > 64 && w + 1 < n) {
                x |= d[w + 1] << (64 - part);
            }
            x &= base - 1;
            *--p = (unsigned char)(x < 10 ? '0' + x : 'A' + x - 10);
        }
    } else if (n > 1) {
        uint64_t power = chunk_power(base, &width), inverse;
        unsigned s = leading_zeros(power);

        inverse = reciprocal(power << s);
        while (n > 1) {
            uint64_t rest = divide_row_by(d, d, n, power << s, s, inverse);

            n = trim(d, n);
            p = write_digits(p, rest, base, n ? width : 0);
        }
    }
    if (!shift && n) {
        p = write_digits(p, d[0], base, 0);
    }
    if (p == copy + size) {
        *--p = '0';
    }
    if (a->sign) {
        *--p = '-';
    }
    n = (size_t)(copy + size - p);
    *result = alloc_object(th, MISER_WIDETAG_STRING, n);
    if (*result) {
        memcpy(obj(*result) + 1, p, n);
    }
    if (d != local) {
        free(d);
    }
    return *result ? PRIM_OK : prim_heap_error(th, n + 2 * WORD_BYTES);
}

/* The weight of the character c as a digit, or 255. */
static inline unsigned digit_weight(unsigned c)
{
    return c - '0' < 10 ? c - '0' : (c | 32) - 'a' < 26 ? (c | 32) - 'a' + 10 : 255;
}

static int check_digits(struct thread *th, const value *args)
{
    value string = args[0];
    int status;

    if (!is_type(string, MISER_WIDETAG_STRING)) {
        return prim_type_error(th, string, MISER_CLASS_SIMPLE_STRING);
    }
    status = prim_check_range(th, string, args[1], args[2],
                              header_length(word_load(obj(string))));
    if (status != PRIM_OK) {
        return status;
    }
    if (!is_fixnum(args[3]) || args[3] < make_fixnum(2) || args[3] > make_fixnum(36)) {
        return prim_index_error(th, vm.nil, args[3], 37);
    }
    return PRIM_OK;
}

/* DIGITS-END: (string start end base). */
int digits_end(struct thread *th, value *args, value *result)
{
    struct string_view view;
    size_t i, to;
    unsigned base;
    int status = check_digits(th, args);

    if (status != PRIM_OK) {
        return status;
    }
    base = (unsigned)fixnum_value(args[3]);
    to = (size_t)fixnum_value(args[2]);
    string_snapshot(args[0], &view);
    i = (size_t)fixnum_value(args[1]);
    *result = vm.nil;
    if (view.ascii) {
        while (i < to && digit_weight(view.bytes[i]) < base) {
            i++;
        }
        if (!inline_string_moved(args[0], args[0])) {
            *result = make_fixnum((int64_t)i);
        }
    }
    return PRIM_OK;
}

/* DIGITS-INTEGER: (string start end base). */
static int digits_integer(struct thread *th, value *args, value *result)
{
    struct string_view view;
    struct draft r;
    size_t i, from, to, n, len = 0;
    unsigned base, width, shift;
    int status = check_digits(th, args);
    value string = args[0];

    if (status != PRIM_OK) {
        return status;
    }
    base = (unsigned)fixnum_value(args[3]);
    from = (size_t)fixnum_value(args[1]);
    to = (size_t)fixnum_value(args[2]);
    *result = vm.nil;
    shift = base & (base - 1) ? 0 : trailing_zeros(base);
    n = (to - from) / 64 * word_length(base - 1) + (to - from) % 64 * word_length(base - 1) / 64 + 2;
    status = begin_result(th, &r, n);
    if (status != PRIM_OK) {
        return status;
    }
    string_snapshot(string, &view);
    if (!view.ascii) {
        return PRIM_OK;
    }
    if (shift) {
        uint64_t word = 0;
        unsigned part = 0;

        for (i = to; i > from; i--) {
            uint64_t x = digit_weight(view.bytes[i - 1]);

            if (x >= base) {
                return PRIM_OK;
            }
            word |= x << part;
            part += shift;
            if (part >= 64) {
                r.d[len++] = word;
                part -= 64;
                word = part ? x >> (shift - part) : 0;
            }
        }
        r.d[len++] = word;
    } else {
        uint64_t power = chunk_power(base, &width);
        size_t next = from + (to - from) % width;

        for (i = from; i < to || i == next; next += width) {
            uint64_t word = 0;
            size_t k;

            for (; i < next; i++) {
                unsigned x = digit_weight(view.bytes[i]);

                if (x >= base) {
                    return PRIM_OK;
                }
                word = word * base + x;
            }
            for (k = 0; k < len; k++) {
                r.d[k] = multiply_add(r.d[k], power, 0, &word);
            }
            if (word) {
                r.d[len++] = word;
            }
            if (i == to) {
                break;
            }
        }
    }
    if (inline_string_moved(string, string)) {
        return PRIM_OK;
    }
    while (len < n) {
        r.d[len++] = 0;
    }
    return end_result(th, &r, result);
}

/* INTEGER-HASH: (integer). Fold 28 bits at a time until a fixnum remains. */
static int64_t integer_hash(const struct integer *a)
{
    uint64_t hash = 0, bits = (uint64_t)signed_length(a->d, a->n) * 64, i;
    uint64_t top = a->d[bits / 64 - 1] ^ a->sign;

    bits -= 64 - word_length(top);
    for (i = 0;; i += 28) {
        size_t w = (size_t)(i / 64);
        unsigned part = (unsigned)(i % 64);
        uint64_t x = digit(a, w) >> part;

        if (part > 36) {
            x |= digit(a, w + 1) << (64 - part);
        }
        hash = (hash * 31 + (x & 0xFFFFFFF)) & 0xFFFFFFF;
        if (bits <= i + 61) {
            return (int64_t)hash;
        }
    }
}

/* INTEGER-FIELD: (integer size position). */
static int integer_field(struct thread *th, const struct integer *a, value size, value position,
                         value *result)
{
    uint64_t bits, n;
    size_t whole, i;
    unsigned part;
    struct draft r;
    int status;

    if (!is_fixnum(size) || !is_fixnum(position) || word_less(size, 0) || word_less(position, 0)) {
        return prim_type_error(th, is_fixnum(size) && !word_less(size, 0) ? position : size,
                               MISER_CLASS_FIXNUM);
    }
    bits = (uint64_t)fixnum_value(size);
    n = bits / 64 + 1;
    if ((uint64_t)fixnum_value(position) / 64 >= a->n) {
        whole = a->n;
        part = 0;
    } else {
        whole = (size_t)((uint64_t)fixnum_value(position) / 64);
        part = (unsigned)((uint64_t)fixnum_value(position) % 64);
    }
    if (!a->sign && n > a->n - whole) {
        n = a->n - whole + 1;
        bits = UINT64_MAX;
    }
    if (n > MAX_DIGITS) {
        return prim_heap_error(th, SIZE_MAX);
    }
    status = begin_result(th, &r, (size_t)n);
    if (status != PRIM_OK) {
        return status;
    }
    for (i = 0; i < n; i++) {
        r.d[i] = part ? digit(a, whole + i) >> part | digit(a, whole + i + 1) << (64 - part)
                      : digit(a, whole + i);
    }
    if (bits != UINT64_MAX) {
        r.d[n - 1] &= (UINT64_C(1) << bits % 64) - 1;
    }
    return end_result(th, &r, result);
}

/* Set r, of room for FLOAT_DIGITS, to a * 5^k and return its length. */
static size_t times_power_of_five(uint64_t *r, size_t n, unsigned k)
{
    const uint64_t five27 = UINT64_C(7450580596923828125);

    while (k) {
        uint64_t power = five27, carry = 0;
        size_t i;

        if (k < 27) {
            for (power = 1; k; k--) {
                power *= 5;
            }
        } else {
            k -= 27;
        }
        for (i = 0; i < n; i++) {
            r[i] = multiply_add(r[i], power, 0, &carry);
        }
        if (carry) {
            r[n++] = carry;
        }
    }
    return n;
}

/* Shift the n digits of r left, to the length returned. */
static size_t shift_left(uint64_t *r, size_t n, unsigned bits)
{
    size_t whole = bits / 64, i;
    unsigned part = bits % 64;

    r[n] = 0;
    for (i = n + 1; i > 0; i--) {
        uint64_t x = r[i - 1] << part;

        if (part && i > 1) {
            x |= r[i - 2] >> (64 - part);
        }
        r[i - 1 + whole] = x;
    }
    memset(r, 0, whole * sizeof *r);
    return trim(r, n + 1 + whole);
}

/* Set *bits to those of the float nearest to the n digits of q, and a little
 * more if sticky, times 2^exponent, with ties to even. Return 0 if it is too
 * large or rounds to zero. */
static int nearest_float(const uint64_t *q, size_t n, int sticky, int exponent,
                         int single, uint64_t *bits)
{
    unsigned precision = single ? 24 : 53, drop = 64 - precision, s;
    int least = single ? -126 : -1022, e;
    uint64_t top, rest, half, infinity = single ? UINT64_C(0x7F800000) : UINT64_C(0x7FF0000000000000);
    size_t i;

    s = leading_zeros(q[n - 1]);
    top = q[n - 1] << s;
    if (n > 1) {
        top |= s ? q[n - 2] >> (64 - s) : 0;
        sticky |= (s ? q[n - 2] << s : q[n - 2]) != 0;
        for (i = 0; i + 2 < n; i++) {
            sticky |= q[i] != 0;
        }
    }
    e = exponent + (int)(n * 64 - s) - 1;
    if (e < least) {
        if (least - e >= (int)precision) {
            return 0;
        }
        drop += (unsigned)(least - e);
        e = least;
        *bits = 0;
    } else {
        if (e > (single ? 127 : 1023)) {
            return 0;
        }
        *bits = (uint64_t)(e - least) << (precision - 1);
    }
    half = UINT64_C(1) << (drop - 1);
    rest = top & (2 * half - 1);
    top = drop == 64 ? 0 : top >> drop;
    if (rest > half || (rest == half && (sticky || (top & 1)))) {
        top++;
    }
    *bits += top;
    return *bits < infinity;
}

/* The same for the quotient of u and v times 2^exponent. Both arrays have room
 * for the longer one shifted by the length of the other. */
static int nearest_quotient(uint64_t *u, size_t nu, uint64_t *v, size_t nv,
                            int exponent, int single, uint64_t *bits)
{
    uint64_t q[2 * FLOAT_DIGITS + 4];
    /* The quotient gets at least 65 bits. */
    size_t have = nu * 64 - leading_zeros(u[nu - 1]), need = nv * 64 - leading_zeros(v[nv - 1]) + 66, nq;

    if (have < need) {
        nu = shift_left(u, nu, (unsigned)(need - have));
        exponent -= (int)(need - have);
    }
    if (nv == 1) {
        u[0] = divide_row(q, u, nu, v[0]);
        nq = nu;
    } else {
        nq = nu - nv + 1;
        divide_digits(q, u, nu, v, nv);
    }
    return nearest_float(q, trim(q, nq), trim(u, nv) != 0, exponent, single, bits);
}

static int float_result(struct thread *th, uint64_t bits, int single, int negative, value *result)
{
    if (single) {
        bits |= (uint64_t)negative << 31;
        *result = bits << MISER_IMMEDIATE_PAYLOAD_SHIFT | MISER_SINGLE_FLOAT_SUBTAG;
        return PRIM_OK;
    }
    *result = make_double(th, bits_double(bits | (uint64_t)negative << 63));
    return *result ? PRIM_OK : prim_heap_error(th, 2 * WORD_BYTES);
}

/* RATIO-FLOAT: (numerator denominator single-p). */
static int ratio_float(struct thread *th, const struct integer *a, const struct integer *b,
                       int single, value *result)
{
    uint64_t u[2 * FLOAT_DIGITS + 4], v[FLOAT_DIGITS + 1], bits;
    size_t nu, nv;

    *result = vm.nil;
    if (a->n > FLOAT_DIGITS || b->n > FLOAT_DIGITS) {
        return PRIM_OK;
    }
    nu = copy_magnitude(a, u);
    nv = copy_magnitude(b, v);
    if (!nu || !nv) {
        return PRIM_OK;
    }
    if (nu == 1 && nv == 1 && (u[0] | v[0]) >> (single ? 24 : 53) == 0) {
        /* Both are exact, and one operation rounds once. For a single, the
         * double quotient has the digits for a second rounding to be harmless. */
        double x = (double)u[0] / (double)v[0];

        if (single) {
            union { float f; uint32_t u; } y;

            y.f = (float)x;
            bits = y.u;
        } else {
            bits = double_bits(x);
        }
    } else if (!nearest_quotient(u, nu, v, nv, 0, single, &bits)) {
        return PRIM_OK;
    }
    return float_result(th, bits, single, a->sign != b->sign, result);
}

/* DECIMAL-FLOAT: (integer scale single-p). */
static int decimal_float(struct thread *th, const struct integer *a, value scale, int single,
                         value *result)
{
    static const double tens[] = {1e0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11,
                                  1e12, 1e13, 1e14, 1e15, 1e16, 1e17, 1e18, 1e19, 1e20, 1e21, 1e22};
    uint64_t u[2 * FLOAT_DIGITS + 4], v[FLOAT_DIGITS + 1], bits;
    size_t n;
    int64_t k;
    int done;

    *result = vm.nil;
    if (a->sign || a->n > 4 || !is_fixnum(scale) || fixnum_value(scale) > 400 ||
        fixnum_value(scale) < -400) {
        return PRIM_OK;
    }
    k = fixnum_value(scale);
    n = copy_magnitude(a, u);
    if (!n) {
        return PRIM_OK;
    }
    if (!single && n == 1 && u[0] >> 53 == 0 && k >= -22 && k <= 22) {
        double x = (double)u[0];

        *result = make_double(th, k < 0 ? x / tens[-k] : x * tens[k]);
        return *result ? PRIM_OK : prim_heap_error(th, 2 * WORD_BYTES);
    }
    if (k >= 0) {
        n = times_power_of_five(u, n, (unsigned)k);
        done = nearest_float(u, n, 0, (int)k, single, &bits);
    } else {
        v[0] = 1;
        done = nearest_quotient(u, n, v, times_power_of_five(v, 1, (unsigned)-k), (int)k,
                                single, &bits);
    }
    return done ? float_result(th, bits, single, 0, result) : PRIM_OK;
}

/* a - b for numbers of n digits, as -1, 0, or 1. */
static int order(const uint64_t *a, const uint64_t *b, size_t n)
{
    while (n > 0) {
        n--;
        if (a[n] != b[n]) {
            return a[n] < b[n] ? -1 : 1;
        }
    }
    return 0;
}

static void times_ten(uint64_t *a, size_t n)
{
    uint64_t carry = 0;
    size_t i;

    for (i = 0; i < n; i++) {
        a[i] = multiply_add(a[i], 10, 0, &carry);
    }
}

/* FLOAT-DECIMAL: (float). The shortest digits that read back, after Burger and
 * Dybvig: r / s is the value of the digits to come, and m / s what it can miss
 * below, and above unless the float is a power of two, when that is twice m. */
static int float_decimal(struct thread *th, value v, value *result)
{
    uint64_t r[FLOAT_DIGITS + 1] = {0}, s[FLOAT_DIGITS + 1] = {0}, m[FLOAT_DIGITS + 1] = {0};
    uint64_t up[FLOAT_DIGITS + 1], sig;
    unsigned char text[24];
    int exponent, negative, k, binary, unequal, even, single = is_single_float(v);
    int kind = unpack_float(v, &sig, &exponent, &negative), low, high;
    unsigned shift, spare;
    size_t nr = 1, ns = 1, nm = 1, n, length = 0;

    if (!kind) {
        return prim_type_error(th, v, MISER_CLASS_DOUBLE_FLOAT);
    }
    if (kind == 2 || !sig) {
        return prim_numeric_error(th, MISER_TRAP_FLOATING_POINT_INVALID_OPERATION,
                                  MISER_PRIM_FLOAT_DECIMAL, v, make_fixnum(0));
    }
    unequal = sig == UINT64_C(1) << (single ? 23 : 52) && exponent > (single ? -149 : -1074);
    even = !(sig & 1);
    /* The least k with the value below 10^k, or one more or less. */
    k = (exponent + (int)word_length(sig) - 1) * 30103;
    k = k > 0 ? (k + 99999) / 100000 : -(-k / 100000);
    binary = exponent - k;
    shift = unequal ? 2 : 1;
    r[0] = sig;
    s[0] = m[0] = 1;
    if (k > 0) {
        ns = times_power_of_five(s, ns, (unsigned)k);
    } else {
        nr = times_power_of_five(r, nr, (unsigned)-k);
        nm = times_power_of_five(m, nm, (unsigned)-k);
    }
    /* Leave four spare bits at the top of s, for r times ten. */
    spare = (leading_zeros(s[ns - 1]) + 128 - 4 - (shift + (unsigned)(binary < 0 ? -binary : 0)) % 64) % 64;
    ns = shift_left(s, ns, shift + (unsigned)(binary < 0 ? -binary : 0) + spare);
    nr = shift_left(r, nr, shift + (unsigned)(binary > 0 ? binary : 0) + spare);
    nm = shift_left(m, nm, (unsigned)(binary > 0 ? binary : 0) + spare);
    n = (nr > ns ? nr : ns) + 1;
    for (;;) {
        /* Correct the estimate: the upper bound is at most s, but its tenth not. */
        sum(up, r, n, m, n);
        if (unequal) {
            sum(up, up, n, m, n);
        }
        if (order(up, s, n) >= (even ? 0 : 1)) {
            times_ten(s, n);
            k++;
            continue;
        }
        times_ten(up, n);
        if (order(up, s, n) >= (even ? 0 : 1)) {
            break;
        }
        times_ten(r, n);
        times_ten(m, n);
        k--;
    }
    ns = trim(s, n);
    if (leading_zeros(s[ns - 1]) < 4) {
        ns++;
    }
    n = ns;
    do {
        uint64_t digit = 0;
        int c;

        times_ten(r, n);
        times_ten(m, n);
        if (s[n - 1]) {
            /* At most one too small, or a little more if the top is short. */
            digit = r[n - 1] / (s[n - 1] + 1);
            subtract_row(r, s, n, digit);
        }
        while (order(r, s, n) >= 0) {
            difference(r, r, n, s, n);
            digit++;
        }
        sum(up, r, n, m, n);
        if (unequal) {
            sum(up, up, n, m, n);
        }
        low = order(r, m, n) < (even ? 1 : 0);
        high = order(up, s, n) >= (even ? 0 : 1);
        if (high) {
            if (low) {
                sum(up, r, n, r, n);
                c = order(up, s, n);
                digit += (uint64_t)(c > 0 || (c == 0 && (digit & 1)));
            } else {
                digit++;
            }
        }
        text[length++] = (unsigned char)('0' + digit);
    } while (!low && !high && length < sizeof text);
    v = alloc_object(th, MISER_WIDETAG_STRING, length);
    if (!v) {
        return prim_heap_error(th, 4 * WORD_BYTES);
    }
    memcpy(obj(v) + 1, text, length);
    *result = make_cons(th, v, make_fixnum(k));
    return *result ? PRIM_OK : prim_heap_error(th, 2 * WORD_BYTES);
}

/* FLOAT-RATIONAL: (float). An odd numerator over a power of two is reduced. */
static int float_rational(struct thread *th, value v, value *result)
{
    uint64_t sig, d[2 * SMALL_DIGITS] = {0};
    int exponent, negative, kind = unpack_float(v, &sig, &exponent, &negative), status;
    unsigned twos;
    value numerator, denominator, *p;

    if (!kind) {
        return prim_type_error(th, v, MISER_CLASS_DOUBLE_FLOAT);
    }
    if (kind == 2) {
        return prim_numeric_error(th, MISER_TRAP_FLOATING_POINT_INVALID_OPERATION,
                                  MISER_PRIM_FLOAT_RATIONAL, v, make_fixnum(0));
    }
    if (!sig) {
        *result = make_fixnum(0);
        return PRIM_OK;
    }
    twos = trailing_zeros(sig);
    sig >>= twos;
    exponent += (int)twos;
    if (exponent >= 0) {
        d[0] = sig;
        return magnitude_result(th, d, shift_left(d, 1, (unsigned)exponent), negative, result);
    }
    numerator = make_fixnum(negative ? -(int64_t)sig : (int64_t)sig);
    d[-exponent / 64] = UINT64_C(1) << -exponent % 64;
    status = magnitude_result(th, d, (size_t)(-exponent / 64) + 1, 0, &denominator);
    if (status != PRIM_OK) {
        return status;
    }
    handle_push(th, denominator);
    p = alloc_raw(th, MISER_RATIO_FIXED_WORDS, make_header(MISER_WIDETAG_RATIO, 0, 0));
    handle_pop(th, 1);
    if (!p) {
        return prim_heap_error(th, MISER_RATIO_FIXED_WORDS * WORD_BYTES);
    }
    p[MISER_RATIO_NUMERATOR] = numerator;
    p[MISER_RATIO_DENOMINATOR] = denominator;
    *result = tag_pointer(p, MISER_OBJECT_LOWTAG);
    return PRIM_OK;
}

/* FLOAT-FIXED: (float places). */
static int float_fixed(struct thread *th, value v, value places, value *result)
{
    uint64_t d[FLOAT_DIGITS + 1] = {0}, sig;
    int exponent, negative, kind = unpack_float(v, &sig, &exponent, &negative);
    struct integer a;
    size_t n;

    if (!kind) {
        return prim_type_error(th, v, MISER_CLASS_DOUBLE_FLOAT);
    }
    *result = vm.nil;
    /* 5^200 has 465 bits. */
    if (kind == 2 || !is_fixnum(places) || word_less(places, 0) || places > make_fixnum(200) ||
        exponent > 700) {
        return PRIM_OK;
    }
    d[0] = sig;
    n = sig ? times_power_of_five(d, 1, (unsigned)fixnum_value(places)) : 1;
    exponent += (int)fixnum_value(places);
    if (exponent >= 0) {
        n = shift_left(d, n, (unsigned)exponent);
    } else {
        size_t whole = (size_t)(-exponent / 64), i;
        unsigned part = (unsigned)(-exponent % 64);
        uint64_t rest = 0, half = 0, odd;

        /* The bit below the point, and whether there are others after it. */
        for (i = 0; i < n && i <= whole; i++) {
            uint64_t low = i < whole ? d[i] : d[i] & ((UINT64_C(1) << part) - 1);
            size_t top = part ? whole : whole - 1;

            if (i == top) {
                half = low >> ((part ? part : 64) - 1);
                low &= (UINT64_C(1) << ((part ? part : 64) - 1)) - 1;
            }
            rest |= low;
        }
        for (i = 0; i + whole < n; i++) {
            d[i] = d[i + whole] >> part;
            if (part && i + whole + 1 < n) {
                d[i] |= d[i + whole + 1] << (64 - part);
            }
        }
        memset(d + i, 0, (n - i) * sizeof *d);
        odd = d[0] & 1;
        if (half && (rest || odd)) {
            uint64_t carry = 1;

            for (i = 0; carry; i++) {
                d[i] = add_words(d[i], 0, &carry);
            }
        }
    }
    a.d = d;
    a.n = FLOAT_DIGITS;
    a.sign = 0;
    while (a.n > 1 && !d[a.n - 1]) {
        a.n--;
    }
    return integer_digits(th, &a, 10, result);
}

/* Whether the primitive on numbers can run in native code, which allows no
 * collection: it allocates nothing, or there is room for the most that it can
 * allocate for these arguments. Wrong arguments are for the primitive. */
int number_room(struct thread *th, unsigned prim, const value *args)
{
    struct integer a, b;
    uint64_t sig;
    size_t n;
    int exponent, negative;

    switch (prim) {
    case MISER_PRIM_INTEGER_COMPARE:
    case MISER_PRIM_INTEGER_HASH:
        return 1;
    case MISER_PRIM_RATIO_FLOAT:
    case MISER_PRIM_DECIMAL_FLOAT:
        return room_to_box(th);
    case MISER_PRIM_FLOAT_DECIMAL:
        /* A string of at most 24 characters and a cons. */
        return alloc_room(th, &th->small, 8 * WORD_BYTES) &&
               alloc_room(th, &th->conses, 2 * WORD_BYTES);
    case MISER_PRIM_FLOAT_RATIONAL:
        /* A power of two and a ratio, or an integer; each of them short. */
        if (unpack_float(args[0], &sig, &exponent, &negative) != 1 || exponent > 700 ||
            exponent < -800) {
            return 0;
        }
        n = (size_t)(exponent < 0 ? -exponent : exponent) / 64 + 4;
        return alloc_room(th, &th->small, (n + MISER_RATIO_FIXED_WORDS) * WORD_BYTES);
    case MISER_PRIM_FLOAT_FIXED:
        /* Below 2^64 times 10^20, which has 40 digits. */
        return is_fixnum(args[1]) && !word_less(args[1], 0) && args[1] <= make_fixnum(20) &&
               unpack_float(args[0], &sig, &exponent, &negative) == 1 && exponent < 11 &&
               alloc_room(th, &th->small, 9 * WORD_BYTES);
    case MISER_PRIM_DIGITS_INTEGER:
        /* No digit has more than six bits. */
        if (!is_fixnum(args[1] | args[2]) || word_less(args[2], args[1]) ||
            args[2] - args[1] > make_fixnum(320)) {
            return 0;
        }
        return room_for_digits(th, (size_t)fixnum_value(args[2] - args[1]) * 6 / 64 + 2);
    default:
        break;
    }
    if (prim == MISER_PRIM_INTEGER_DIGITS && is_fixnum(args[0])) {
        return alloc_room(th, &th->small, 12 * WORD_BYTES);
    }
    if (!integer_view(args[0], &a) || a.n >= SMALL_DIGITS) {
        return 0;
    }
    switch (prim) {
    case MISER_PRIM_INTEGER_DIGITS:
        if (!is_fixnum(args[1]) || word_less(args[1], make_fixnum(2)) || a.n > 8) {
            return 0;
        }
        n = a.n * 64 / (word_length((uint64_t)fixnum_value(args[1])) - 1) + 2;
        return room_up_to(th, (3 + (n + 8) / 8) * WORD_BYTES);
    case MISER_PRIM_INTEGER_FIELD:
        if (!is_fixnum(args[1])) {
            return 0;
        }
        n = a.sign && (args[1] < 0 || fixnum_value(args[1]) / 64 >= SMALL_DIGITS)
                ? SMALL_DIGITS : a.sign ? (size_t)fixnum_value(args[1]) / 64 + 1 : a.n + 1;
        return n < SMALL_DIGITS && room_for_digits(th, n);
    case MISER_PRIM_INTEGER_NEGATE:
    case MISER_PRIM_INTEGER_LOGNOT:
        return room_for_digits(th, a.n + 1);
    default:
        break;
    }
    if (!integer_view(args[1], &b) || b.n >= SMALL_DIGITS) {
        return 0;
    }
    n = (a.n > b.n ? a.n : b.n) + 1;
    switch (prim) {
    case MISER_PRIM_INTEGER_MULTIPLY:
        n = a.n + b.n + 1;
        break;
    case MISER_PRIM_INTEGER_TRUNCATE:
        /* Two short integers side by side, and a cons. */
        return a.n <= 14 && b.n <= 14 &&
               alloc_room(th, &th->small, (a.n + b.n + 4) * WORD_BYTES) &&
               alloc_room(th, &th->conses, 2 * WORD_BYTES);
    case MISER_PRIM_INTEGER_ASH:
        if (!is_fixnum(args[1]) || fixnum_value(args[1]) > 64 * SMALL_DIGITS) {
            return 0;
        }
        n = a.n + (fixnum_value(args[1]) > 0 ? (size_t)fixnum_value(args[1]) / 64 + 1 : 0);
        break;
    default:
        break;
    }
    return n <= SMALL_DIGITS && room_for_digits(th, n);
}

/* The primitives on digits and those of integers with other arguments. */
int digit_prim(struct thread *th, unsigned prim, value *args, value *result)
{
    struct integer a, b;

    if (prim == MISER_PRIM_DIGITS_END) {
        return digits_end(th, args, result);
    }
    if (prim == MISER_PRIM_DIGITS_INTEGER) {
        return digits_integer(th, args, result);
    }
    if (prim == MISER_PRIM_FLOAT_DECIMAL) {
        return float_decimal(th, args[0], result);
    }
    if (prim == MISER_PRIM_FLOAT_RATIONAL) {
        return float_rational(th, args[0], result);
    }
    if (prim == MISER_PRIM_FLOAT_FIXED) {
        return float_fixed(th, args[0], args[1], result);
    }
    if (!integer_view(args[0], &a)) {
        return prim_type_error(th, args[0], MISER_CLASS_INTEGER);
    }
    switch (prim) {
    case MISER_PRIM_INTEGER_DIGITS:
        if (!is_fixnum(args[1]) || args[1] < make_fixnum(2) || args[1] > make_fixnum(36)) {
            return prim_index_error(th, vm.nil, args[1], 37);
        }
        return integer_digits(th, &a, (unsigned)fixnum_value(args[1]), result);
    case MISER_PRIM_INTEGER_HASH:
        *result = make_fixnum(integer_hash(&a));
        return PRIM_OK;
    case MISER_PRIM_INTEGER_FIELD:
        return integer_field(th, &a, args[1], args[2], result);
    case MISER_PRIM_DECIMAL_FLOAT:
        return decimal_float(th, &a, args[1], args[2] != vm.nil, result);
    default:
        if (!integer_view(args[1], &b)) {
            return prim_type_error(th, args[1], MISER_CLASS_INTEGER);
        }
        return ratio_float(th, &a, &b, args[2] != vm.nil, result);
    }
}

/* INTEGER-LENGTH: (integer). Native code calls this and the next directly. */
int integer_length(struct thread *th, value *args, value *result)
{
    struct integer a;
    size_t n;

    if (!integer_view(args[0], &a)) {
        return prim_type_error(th, args[0], MISER_CLASS_INTEGER);
    }
    n = a.n;
    while (n && !(a.d[n - 1] ^ a.sign)) {
        n--;
    }
    *result = make_fixnum(n ? (int64_t)(n - 1) * 64 + word_length(a.d[n - 1] ^ a.sign) : 0);
    return PRIM_OK;
}

/* INTEGER-LOGCOUNT: (integer). */
int integer_logcount(struct thread *th, value *args, value *result)
{
    struct integer a;
    uint64_t count = 0;
    size_t i;

    if (!integer_view(args[0], &a)) {
        return prim_type_error(th, args[0], MISER_CLASS_INTEGER);
    }
    for (i = 0; i < a.n; i++) {
        uint64_t x = a.d[i] ^ a.sign;

        x -= x >> 1 & UINT64_C(0x5555555555555555);
        x = (x & UINT64_C(0x3333333333333333)) + (x >> 2 & UINT64_C(0x3333333333333333));
        x = (x + (x >> 4)) & UINT64_C(0x0F0F0F0F0F0F0F0F);
        count += x * UINT64_C(0x0101010101010101) >> 56;
    }
    *result = make_fixnum((int64_t)count);
    return PRIM_OK;
}

int integer_prim(struct thread *th, unsigned prim, value *args, value *result)
{
    struct integer a, b;
    value av = args[0], bv = make_fixnum(0);
    int binary = prim == MISER_PRIM_INTEGER_ADD || prim == MISER_PRIM_INTEGER_SUBTRACT ||
                 prim == MISER_PRIM_INTEGER_MULTIPLY || prim == MISER_PRIM_INTEGER_TRUNCATE ||
                 prim == MISER_PRIM_INTEGER_COMPARE || prim == MISER_PRIM_INTEGER_GCD ||
                 (prim >= MISER_PRIM_INTEGER_LOGAND && prim <= MISER_PRIM_INTEGER_LOGXOR);

    if (prim == MISER_PRIM_FLOAT_TO_INTEGER || prim == MISER_PRIM_FLOAT_DECODE) {
        return from_float(th, prim, av, result);
    }
    if (prim == MISER_PRIM_SINGLE_BITS) {
        if (!is_single_float(av)) {
            return prim_type_error(th, av, MISER_CLASS_SINGLE_FLOAT);
        }
        *result = make_fixnum((int64_t)(av >> MISER_IMMEDIATE_PAYLOAD_SHIFT));
        return PRIM_OK;
    }
    if (prim == MISER_PRIM_DOUBLE_BITS) {
        uint64_t bits;

        if (!is_flonum(av) && !is_type(av, MISER_WIDETAG_DOUBLE_FLOAT)) {
            return prim_type_error(th, av, MISER_CLASS_DOUBLE_FLOAT);
        }
        bits = is_flonum(av) ? double_bits(flonum_value(av)) : obj(av)[MISER_DOUBLE_FLOAT_BITS];
        return unsigned_result(th, bits, result);
    }
    if (!integer_view(av, &a)) {
        return prim_type_error(th, av, MISER_CLASS_INTEGER);
    }
    if (binary) {
        bv = args[1];
    }
    if (th->nhandles > THREAD_HANDLES - 3) {
        return MISER_TRAP_CONTROL_STACK_EXHAUSTED;
    }
    if (!integer_view(bv, &b)) {
        return prim_type_error(th, bv, MISER_CLASS_INTEGER);
    }
    switch (prim) {
    case MISER_PRIM_INTEGER_ADD:
    case MISER_PRIM_INTEGER_SUBTRACT:
        return add(th, &a, &b, prim == MISER_PRIM_INTEGER_SUBTRACT, result);
    case MISER_PRIM_INTEGER_NEGATE:
        return add(th, &b, &a, 1, result);
    case MISER_PRIM_INTEGER_MULTIPLY:
        return multiply(th, &a, &b, result);
    case MISER_PRIM_INTEGER_GCD:
        if ((av == make_fixnum(0) && !b.sign) || (bv == make_fixnum(0) && !a.sign)) {
            *result = av == make_fixnum(0) ? bv : av;
            return PRIM_OK;
        }
        return integer_gcd(th, &a, &b, result);
    case MISER_PRIM_INTEGER_TRUNCATE:
        if (b.n == 1 && !b.d[0]) {
            return prim_numeric_error(th, MISER_TRAP_DIVISION_BY_ZERO, prim, av, bv);
        }
        if (a.n == 1 && !a.d[0]) {
            *result = make_cons(th, make_fixnum(0), make_fixnum(0));
            return *result ? PRIM_OK : prim_heap_error(th, 2 * WORD_BYTES);
        }
        return truncate_integer(th, &a, &b, result);
    case MISER_PRIM_INTEGER_COMPARE:
        *result = make_fixnum(compare(&a, &b));
        return PRIM_OK;
    case MISER_PRIM_INTEGER_LOGAND:
        return logical(th, MISER_OP_LOGAND, &a, &b, result);
    case MISER_PRIM_INTEGER_LOGIOR:
        return logical(th, MISER_OP_LOGIOR, &a, &b, result);
    case MISER_PRIM_INTEGER_LOGXOR:
        return logical(th, MISER_OP_LOGXOR, &a, &b, result);
    case MISER_PRIM_INTEGER_LOGNOT:
        return logical(th, 0, &a, &b, result);
    case MISER_PRIM_INTEGER_ASH:
        if (args[1] == make_fixnum(0)) {
            *result = av;
            return PRIM_OK;
        }
        return shift_by(th, &a, args[1], result);
    case MISER_PRIM_INTEGER_LENGTH:
        return integer_length(th, args, result);
    case MISER_PRIM_INTEGER_LOGCOUNT:
        return integer_logcount(th, args, result);
    case MISER_PRIM_INTEGER_TO_DOUBLE:
    case MISER_PRIM_INTEGER_TO_SINGLE: {
        int single = prim == MISER_PRIM_INTEGER_TO_SINGLE, overflow;
        uint64_t bits = integer_float_bits(&a, single, &overflow);

        if (overflow && (th->float_traps & MISER_FLOAT_TRAP_OVERFLOW)) {
            return prim_numeric_error(th, MISER_TRAP_FLOATING_POINT_OVERFLOW, prim, av, bv);
        }
        *result = single ? bits << MISER_IMMEDIATE_PAYLOAD_SHIFT | MISER_SINGLE_FLOAT_SUBTAG
                         : make_double(th, bits_double(bits));
        return *result ? PRIM_OK : prim_heap_error(th, 2 * WORD_BYTES);
    }
    case MISER_PRIM_BITS_DOUBLE:
    case MISER_PRIM_BITS_SINGLE:
        if (a.sign || a.n > 2 || (a.n == 2 && a.d[1]) ||
            (prim == MISER_PRIM_BITS_SINGLE && a.d[0] > UINT32_MAX)) {
            return prim_type_error(th, av, MISER_CLASS_INTEGER);
        }
        *result = prim == MISER_PRIM_BITS_SINGLE
                      ? a.d[0] << MISER_IMMEDIATE_PAYLOAD_SHIFT | MISER_SINGLE_FLOAT_SUBTAG
                      : make_double(th, bits_double(a.d[0]));
        return *result ? PRIM_OK : prim_heap_error(th, 2 * WORD_BYTES);
    default:
        return prim_type_error(th, make_fixnum(prim), MISER_CLASS_FIXNUM);
    }
}
