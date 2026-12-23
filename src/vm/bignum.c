/* bignum.c -- Integer kernels: the classical arithmetic algorithms of
 * Knuth, TAOCP volume 2, sections 4.3.1 and 4.3.3.
 *
 * Objects use signed base-2^64 digits. Multiplication and Algorithm D use
 * unsigned base-2^32 working digits, so every intermediate fits ISO C11.
 * Scratch is local for small operands, otherwise allocated only for the call.
 */

#include <stdlib.h>

#include "miser.h"

#define HEADER_DIGITS ((UINT64_C(1) << MISER_HEADER_INFO_BITS) - 1)
#define MAX_DIGITS (HEADER_DIGITS < SIZE_MAX / WORD_BYTES ? HEADER_DIGITS : SIZE_MAX / WORD_BYTES - 1)
#define KARATSUBA 64     /* 32-bit working digits */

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

static unsigned word_length(uint64_t x)
{
    unsigned n = 0;

    while (x) {
        x >>= 1;
        n++;
    }
    return n;
}

static int signed_result(struct thread *th, const uint64_t *d, size_t n, value *result)
{
    value *p;

    if (!n) {
        *result = make_fixnum(0);
        return PRIM_OK;
    }
    while (n > 1 && d[n - 1] == (d[n - 2] & SIGN_BIT ? UINT64_MAX : 0)) {
        n--;
    }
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
    memcpy(p + 1, d, n * sizeof *d);
    *result = tag_pointer(p, MISER_OBJECT_LOWTAG);
    return PRIM_OK;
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
    size_t n = (a->n > b->n ? a->n : b->n) + 1, i;
    uint64_t local[8] = {0}, *d = n <= 8 ? local : malloc(n * sizeof *d);
    uint64_t carry = (uint64_t)subtract, mask = subtract ? UINT64_MAX : 0;
    int status;

    if (!d) {
        return prim_heap_error(th, n * sizeof *d);
    }
    for (i = 0; i < n; i++) {
        uint64_t x = digit(a, i), y = digit(b, i) ^ mask;
        uint64_t s = x + y, t = s + carry;

        carry = (uint64_t)(s < x || t < s);
        d[i] = t;
    }
    status = signed_result(th, d, n, result);
    if (d != local) {
        free(d);
    }
    return status;
}

static int logical(struct thread *th, unsigned prim, const struct integer *a,
                   const struct integer *b, value *result)
{
    size_t n = a->n > b->n ? a->n : b->n, i;
    uint64_t local[8] = {0}, *d = n <= 8 ? local : malloc(n * sizeof *d);
    int status;

    if (!d) {
        return prim_heap_error(th, n * sizeof *d);
    }
    d[0] = 0;
    for (i = 0; i < n; i++) {
        uint64_t x = digit(a, i), y = digit(b, i);

        d[i] = prim == MISER_PRIM_INTEGER_LOGAND ? x & y
                   : prim == MISER_PRIM_INTEGER_LOGIOR ? x | y
                   : prim == MISER_PRIM_INTEGER_LOGXOR ? x ^ y : ~x;
    }
    status = signed_result(th, d, n, result);
    if (d != local) {
        free(d);
    }
    return status;
}

static int shift(struct thread *th, const struct integer *a, value count, value *result)
{
    struct integer c;
    int64_t bits;
    uint64_t distance;
    size_t whole, n, i;
    unsigned part;
    uint64_t local[8] = {0}, *d;
    int status;

    if (!integer_view(count, &c)) {
        return prim_type_error(th, count, MISER_CLASS_INTEGER);
    }
    if (a->n == 1 && a->d[0] == 0) {
        *result = make_fixnum(0);
        return PRIM_OK;
    }
    if (!is_fixnum(count)) {
        if (!c.sign) {
            return prim_heap_error(th, SIZE_MAX);
        }
        *result = make_fixnum(a->sign ? -1 : 0);
        return PRIM_OK;
    }
    bits = fixnum_value(count);
    distance = (uint64_t)(bits < 0 ? -bits : bits);
    if (bits < 0 && distance / 64 >= a->n) {
        *result = make_fixnum(a->sign ? -1 : 0);
        return PRIM_OK;
    }
    if (bits >= 0 && distance / 64 >= MAX_DIGITS - a->n) {
        return prim_heap_error(th, SIZE_MAX);
    }
    whole = (size_t)(distance / 64);
    part = (unsigned)(distance % 64);
    n = bits < 0 ? a->n - whole : a->n + whole + 1;
    d = n <= 8 ? local : malloc(n * sizeof *d);
    if (!d) {
        return prim_heap_error(th, n * sizeof *d);
    }
    for (i = 0; i < n; i++) {
        if (bits < 0) {
            d[i] = digit(a, i + whole) >> part;
            if (part) {
                d[i] |= digit(a, i + whole + 1) << (64 - part);
            }
        } else {
            d[i] = i < whole ? 0 : digit(a, i - whole) << part;
            if (part && i > whole) {
                d[i] |= digit(a, i - whole - 1) >> (64 - part);
            }
        }
    }
    status = signed_result(th, d, n, result);
    if (d != local) {
        free(d);
    }
    return status;
}

static size_t trim32(const uint32_t *a, size_t n)
{
    while (n && !a[n - 1]) {
        n--;
    }
    return n;
}

static size_t magnitude32(const struct integer *a, uint32_t *d)
{
    size_t i;
    uint64_t carry = a->sign & 1;

    for (i = 0; i < a->n; i++) {
        uint64_t x = (a->d[i] ^ a->sign) + carry;

        carry = carry && x == 0;
        d[2 * i] = (uint32_t)x;
        d[2 * i + 1] = (uint32_t)(x >> 32);
    }
    return trim32(d, 2 * a->n);
}

static uint64_t packed_word(const uint32_t *d, size_t n, size_t i)
{
    uint64_t x = d[2 * i];

    return 2 * i + 1 < n ? x | (uint64_t)d[2 * i + 1] << 32 : x;
}

static int magnitude_result(struct thread *th, const uint32_t *d, size_t n,
                            int negative, value *result)
{
    size_t words, i, extra;
    uint64_t top, lower = 0, carry = (uint64_t)negative;
    value *p;

    n = trim32(d, n);
    if (!n) {
        *result = make_fixnum(0);
        return PRIM_OK;
    }
    words = (n + 1) / 2;
    top = packed_word(d, n, words - 1);
    if (words == 1) {
        uint64_t small[2] = {negative ? 0 - top : top, negative ? UINT64_MAX : 0};

        return signed_result(th, small, 2, result);
    }
    for (i = 0; negative && i + 1 < words; i++) {
        lower |= packed_word(d, n, i);
    }
    extra = negative ? (size_t)(top > SIGN_BIT || (top == SIGN_BIT && lower))
                     : (size_t)((top & SIGN_BIT) != 0);
    if (words + extra > MAX_DIGITS) {
        return prim_heap_error(th, SIZE_MAX);
    }
    p = alloc_raw(th, words + extra + 1,
                  make_header(MISER_WIDETAG_BIGNUM, 0, words + extra));
    if (!p) {
        return prim_heap_error(th, (words + extra + 1) * WORD_BYTES);
    }
    for (i = 0; i < words; i++) {
        uint64_t x = packed_word(d, n, i);

        p[i + 1] = negative ? ~x + carry : x;
        carry = carry && p[i + 1] == 0;
    }
    if (extra) {
        p[words + 1] = negative ? UINT64_MAX : 0;
    }
    *result = tag_pointer(p, MISER_OBJECT_LOWTAG);
    return PRIM_OK;
}

static size_t sum32(uint32_t *r, const uint32_t *a, size_t na,
                    const uint32_t *b, size_t nb)
{
    size_t i, n = na > nb ? na : nb;
    uint64_t carry = 0;

    for (i = 0; i < n; i++) {
        uint64_t s = (i < na ? (uint64_t)a[i] : 0) + (i < nb ? b[i] : 0) + carry;

        r[i] = (uint32_t)s;
        carry = s >> 32;
    }
    r[n] = (uint32_t)carry;
    return n + (size_t)(carry != 0);
}

static void subtract32(uint32_t *a, size_t na, const uint32_t *b, size_t nb)
{
    size_t i;
    uint64_t borrow = 0;

    for (i = 0; i < na; i++) {
        uint64_t x = a[i], y = (i < nb ? (uint64_t)b[i] : 0) + borrow;

        a[i] = (uint32_t)(x - y);
        borrow = (uint64_t)(x < y);
    }
}

static uint64_t multiply_space(uint64_t n)
{
    uint64_t words = 0;

    while (n >= KARATSUBA) {
        n = (n + 1) / 2 + 1;
        words += 4 * n;
    }
    return words;
}

static void multiply32(uint32_t *r, const uint32_t *a, size_t na,
                       const uint32_t *b, size_t nb, uint32_t *work)
{
    size_t i, j, n = na > nb ? na : nb;

    memset(r, 0, (na + nb) * sizeof *r);
    if (na < KARATSUBA || nb < KARATSUBA || n / 2 >= (na < nb ? na : nb)) {
        for (i = 0; i < na; i++) {
            uint64_t carry = 0;

            for (j = 0; j < nb; j++) {
                uint64_t p = (uint64_t)a[i] * b[j] + r[i + j] + carry;

                r[i + j] = (uint32_t)p;
                carry = p >> 32;
            }
            r[i + nb] = (uint32_t)carry;
        }
    } else {
        size_t k = n / 2, cap = (n + 1) / 2 + 1;
        uint32_t *sa = work, *sb = sa + cap, *middle = sb + cap;
        uint32_t *next = middle + 2 * cap;
        size_t ns, nt, nm;
        uint64_t carry = 0;

        multiply32(r, a, k, b, k, next);
        multiply32(r + 2 * k, a + k, na - k, b + k, nb - k, next);
        ns = sum32(sa, a, k, a + k, na - k);
        nt = sum32(sb, b, k, b + k, nb - k);
        nm = ns + nt;
        multiply32(middle, sa, ns, sb, nt, next);
        subtract32(middle, nm, r, 2 * k);
        subtract32(middle, nm, r + 2 * k, na + nb - 2 * k);
        for (i = k; i < na + nb; i++) {
            uint64_t s = (uint64_t)r[i] + (i - k < nm ? middle[i - k] : 0) + carry;

            r[i] = (uint32_t)s;
            carry = s >> 32;
        }
    }
}

static int multiply(struct thread *th, const struct integer *a, const struct integer *b,
                    value *result)
{
    size_t na = 2 * a->n, nb = 2 * b->n;
    uint64_t space = 2 * ((uint64_t)na + nb) + multiply_space(na > nb ? na : nb);
    uint32_t local[64], *work, *x, *y, *r;
    int status;

    if ((a->n == 1 && !a->d[0]) || (b->n == 1 && !b->d[0])) {
        *result = make_fixnum(0);
        return PRIM_OK;
    }
    if (a->n + b->n + 1 > MAX_DIGITS || space > SIZE_MAX / sizeof *work) {
        return prim_heap_error(th, space * sizeof *work);
    }
    work = space <= 64 ? local : malloc((size_t)space * sizeof *work);
    if (!work) {
        return prim_heap_error(th, space * sizeof *work);
    }
    x = work;
    y = x + na;
    r = y + nb;
    na = magnitude32(a, x);
    nb = magnitude32(b, y);
    multiply32(r, x, na, y, nb, r + na + nb);
    status = magnitude_result(th, r, na + nb, a->sign != b->sign, result);
    if (work != local) {
        free(work);
    }
    return status;
}

/* Algorithm D, including its trial-quotient correction and add-back.
 * u has an extra high working digit; the remainder replaces its low nv digits. */
static void divide32(uint32_t *u, size_t nu, uint32_t *v, size_t nv, uint32_t *q)
{
    const uint64_t base = UINT64_C(1) << 32;
    size_t i, j;
    unsigned s = 32 - word_length(v[nv - 1]);
    uint32_t carry = 0;

    if (nv == 1) {
        uint64_t rem = 0;

        for (i = nu; i > 0; i--) {
            uint64_t x = rem << 32 | u[i - 1];

            q[i - 1] = (uint32_t)(x / v[0]);
            rem = x % v[0];
        }
        u[0] = (uint32_t)rem;
        return;
    }
    for (i = 0; s && i < nv; i++) {
        uint32_t x = v[i];

        v[i] = x << s | carry;
        carry = x >> (32 - s);
    }
    carry = 0;
    for (i = 0; s && i < nu; i++) {
        uint32_t x = u[i];

        u[i] = x << s | carry;
        carry = x >> (32 - s);
    }
    u[nu] = carry;
    for (j = nu - nv + 1; j > 0; j--) {
        size_t at = j - 1;
        uint64_t x = (uint64_t)u[at + nv] << 32 | u[at + nv - 1];
        uint64_t trial, rem, high = 0, borrow = 0, sub;
        uint32_t old;

        if (u[at + nv] == v[nv - 1]) {
            trial = base - 1;
            rem = (uint64_t)u[at + nv - 1] + v[nv - 1];
        } else {
            trial = x / v[nv - 1];
            rem = x % v[nv - 1];
        }
        while (rem < base && trial * v[nv - 2] > (rem << 32 | u[at + nv - 2])) {
            trial--;
            rem += v[nv - 1];
        }
        for (i = 0; i < nv; i++) {
            uint64_t p = trial * v[i] + high;

            high = p >> 32;
            sub = (uint32_t)p + borrow;
            old = u[at + i];
            u[at + i] = (uint32_t)((uint64_t)old - sub);
            borrow = (uint64_t)((uint64_t)old < sub);
        }
        old = u[at + nv];
        sub = high + borrow;
        u[at + nv] = (uint32_t)((uint64_t)old - sub);
        if ((uint64_t)old < sub) {
            uint64_t c = 0;

            trial--;
            for (i = 0; i < nv; i++) {
                uint64_t sum = (uint64_t)u[at + i] + v[i] + c;

                u[at + i] = (uint32_t)sum;
                c = sum >> 32;
            }
            u[at + nv] += (uint32_t)c;
        }
        q[at] = (uint32_t)trial;
    }
    for (i = 0; s && i < nv; i++) {
        u[i] = u[i] >> s | (i + 1 < nv ? u[i + 1] << (32 - s) : 0);
    }
}

static int truncate_integer(struct thread *th, const struct integer *a,
                            const struct integer *b, value *result)
{
    uint64_t space = 4 * (uint64_t)a->n + 2 * b->n + 2;
    uint32_t local[64], *work;
    uint32_t *u, *v, *q;
    size_t nu, nv, nq;
    value quotient, remainder;
    int status;

    if (space > SIZE_MAX / sizeof *work) {
        return prim_heap_error(th, space * sizeof *work);
    }
    work = space <= 64 ? local : malloc((size_t)space * sizeof *work);
    if (!work) {
        return prim_heap_error(th, space * sizeof *work);
    }
    u = work;
    v = u + 2 * a->n + 1;
    q = v + 2 * b->n;
    nu = magnitude32(a, u);
    nv = magnitude32(b, v);
    nq = nu >= nv ? nu - nv + 1 : 0;
    if (nq) {
        divide32(u, nu, v, nv, q);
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

/* The first nonzero signed digit is where two's-complement negation
 * stops carrying. This permits reading a magnitude without copying it. */
static uint64_t magnitude_digit(const struct integer *a, size_t first, size_t i)
{
    if (i >= a->n) {
        return 0;
    }
    return !a->sign ? a->d[i] : i < first ? 0 : ~a->d[i] + (uint64_t)(i == first);
}

static uint64_t integer_float_bits(const struct integer *a, int single, int *overflow)
{
    unsigned precision = single ? 24 : 53, maximum = single ? 128 : 1024;
    uint64_t sign = a->sign ? (single ? UINT64_C(1) << 31 : SIGN_BIT) : 0;
    uint64_t infinity = single ? UINT64_C(0x7F800000) : UINT64_C(0x7FF0000000000000);
    size_t first = 0, n = a->n, shift, word, i;
    unsigned part;
    uint64_t length, significand, sticky = 0;

    *overflow = 0;
    while (first < a->n && !a->d[first]) {
        first++;
    }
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

int integer_prim(struct thread *th, unsigned prim, value *args, value *result)
{
    struct integer a, b;
    value av = args[0], bv = make_fixnum(0);
    int binary = prim == MISER_PRIM_INTEGER_ADD || prim == MISER_PRIM_INTEGER_SUBTRACT ||
                 prim == MISER_PRIM_INTEGER_MULTIPLY || prim == MISER_PRIM_INTEGER_TRUNCATE ||
                 prim == MISER_PRIM_INTEGER_COMPARE ||
                 (prim >= MISER_PRIM_INTEGER_LOGAND && prim <= MISER_PRIM_INTEGER_LOGXOR);
    size_t i;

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
    case MISER_PRIM_INTEGER_TRUNCATE:
        if (b.n == 1 && !b.d[0]) {
            return prim_numeric_error(th, MISER_TRAP_DIVISION_BY_ZERO, prim, av, bv);
        }
        if (th->nhandles > THREAD_HANDLES - 3) {
            return MISER_TRAP_CONTROL_STACK_EXHAUSTED;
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
    case MISER_PRIM_INTEGER_LOGIOR:
    case MISER_PRIM_INTEGER_LOGXOR:
    case MISER_PRIM_INTEGER_LOGNOT:
        return logical(th, prim, &a, &b, result);
    case MISER_PRIM_INTEGER_ASH:
        if (args[1] == make_fixnum(0)) {
            *result = av;
            return PRIM_OK;
        }
        return shift(th, &a, args[1], result);
    case MISER_PRIM_INTEGER_LENGTH: {
        size_t n = a.n;

        while (n && !(a.d[n - 1] ^ a.sign)) {
            n--;
        }
        *result = make_fixnum(n ? (int64_t)(n - 1) * 64 + word_length(a.d[n - 1] ^ a.sign) : 0);
        return PRIM_OK;
    }
    case MISER_PRIM_INTEGER_LOGCOUNT: {
        uint64_t count = 0;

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
