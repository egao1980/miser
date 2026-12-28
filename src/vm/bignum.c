/* bignum.c -- Integer kernels: the classical arithmetic algorithms of
 * Knuth, TAOCP volume 2, sections 4.3.1, 4.3.3 and 4.5.2.
 *
 * Objects use signed base-2^64 digits. Unsigned base-2^32 working digits
 * suffice for ISO C11; the multiplier pairs them where a wide product is
 * available. Large balanced products use a bounded number-theoretic
 * transform. Scratch is local for small operands, otherwise allocated
 * only for the call.
 */

#include <stdlib.h>

#include "miser.h"

#if defined(__SIZEOF_INT128__) && UINTPTR_MAX == UINT64_MAX
#define WIDE_PRODUCT
#elif defined(_MSC_VER) && defined(_M_X64)
#include <intrin.h>
#define WIDE_PRODUCT
#endif

#define HEADER_DIGITS ((UINT64_C(1) << MISER_HEADER_INFO_BITS) - 1)
#define MAX_DIGITS (HEADER_DIGITS < SIZE_MAX / WORD_BYTES ? HEADER_DIGITS : SIZE_MAX / WORD_BYTES - 1)

/* Count 32-bit working digits, even when the inner loop pairs them. */
#ifdef WIDE_PRODUCT
#define KARATSUBA 80
#else
#define KARATSUBA 64
#endif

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

static uint64_t pair32(const uint32_t *d)
{
    return d[0] | (uint64_t)d[1] << 32;
}

static uint64_t packed_word(const uint32_t *d, size_t n, size_t i)
{
    return 2 * i + 1 < n ? pair32(d + 2 * i) : d[2 * i];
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

static void add_row32(uint32_t *r, const uint32_t *b, size_t n, uint32_t x)
{
    uint64_t carry = 0;
    size_t j;

    for (j = 0; j < n; j++) {
        uint64_t p = (uint64_t)x * b[j] + r[j] + carry;

        r[j] = (uint32_t)p;
        carry = p >> 32;
    }
    r[n] = (uint32_t)carry;
}

#ifdef WIDE_PRODUCT
/* A Karatsuba split need not be word-aligned. Pair digits without casting
 * the arrays to uint64_t pointers. */
static void add_row64(uint32_t *r, const uint32_t *b, size_t n, uint64_t x)
{
    uint64_t carry = 0;
    size_t j;

    for (j = 0; j < n; j += 2) {
        uint64_t y = pair32(b + j), z = pair32(r + j);
#ifdef __SIZEOF_INT128__
        __uint128_t p = (__uint128_t)x * y + z + carry;

        z = (uint64_t)p;
        carry = (uint64_t)(p >> 64);
#else
        uint64_t high, low = _umul128(x, y, &high);
        uint64_t sum = low + z;

        z = sum + carry;
        carry = high + (sum < low) + (z < sum);
#endif
        r[j] = (uint32_t)z;
        r[j + 1] = (uint32_t)(z >> 32);
    }
    r[n] = (uint32_t)carry;
    r[n + 1] = (uint32_t)(carry >> 32);
}
#endif

static void multiply32(uint32_t *r, const uint32_t *a, size_t na,
                       const uint32_t *b, size_t nb, uint32_t *work)
{
    size_t i, n = na > nb ? na : nb;

    if (na < KARATSUBA || nb < KARATSUBA || n / 2 >= (na < nb ? na : nb)) {
        memset(r, 0, (na + nb) * sizeof *r);
        if (nb == 1) {
            add_row32(r, a, na, b[0]);
            return;
        }
        i = 0;
#ifdef WIDE_PRODUCT
        /* Multiply the even parts, then the odd column and row, if any. */
        for (; i + 1 < na; i += 2) {
            add_row64(r + i, b, nb - nb % 2, pair32(a + i));
        }
        if (nb % 2) {
            add_row32(r + nb - 1, a, i, b[nb - 1]);
        }
#endif
        for (; i < na; i++) {
            add_row32(r + i, b, nb, a[i]);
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
    status = magnitude_result(th, y, nr, a->sign != b->sign, result);
    free(x);
    return status;
}

static int multiply(struct thread *th, const struct integer *a, const struct integer *b,
                    value *result)
{
    size_t na = 2 * a->n, nb = 2 * b->n;
    uint64_t space;
    uint32_t local[64], *work, *x, *y, *r;
    int status;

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
    space = 2 * ((uint64_t)na + nb) + multiply_space(na > nb ? na : nb);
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

static uint64_t word_gcd(uint64_t x, uint64_t y)
{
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
 * equal, or greater. Return 0 if that takes integers beyond a word. */
int rational_order(value a, value b, int *order)
{
    struct small_rational x, y;
    int64_t left, right;

    if (!small_rational(a, &x) || !small_rational(b, &y) ||
        !multiply_small(x.numerator, y.denominator, &left) ||
        !multiply_small(y.numerator, x.denominator, &right)) {
        return 0;
    }
    *order = (left > right) - (left < right);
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

static uint64_t prefix63(const uint32_t *u, size_t n, unsigned shift)
{
    return (uint64_t)u[n - 1] << (64 - shift) | pair32(u + n - 3) >> shift;
}

/* Lehmer's GCD: run Euclid on the leading 63 bits of the larger operand
 * and the same bits of the other. Apply the accumulated steps in one pass. */
static int lehmer32(uint32_t *u, uint32_t *v, size_t n)
{
    const uint64_t margin = UINT64_C(1) << 32;
    unsigned shift = word_length(u[n - 1] | v[n - 1]) + 1;
    uint64_t x = prefix63(u, n, shift), y = prefix63(v, n, shift);
    int64_t a = 1, b = 0, c = 0, d = 1, cu = 0, cv = 0;
    size_t i;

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
        e = a - q * c;
        f = b - q * d;
        a = c;
        b = d;
        c = e;
        d = f;
        x = y;
        y = r;
    }
    if (!c) {
        return 0;
    }
    for (i = 0; i < n; i++) {
        int64_t s = a * u[i] + b * v[i] + cu;
        int64_t t = c * u[i] + d * v[i] + cv;

        u[i] = (uint32_t)s;
        v[i] = (uint32_t)t;
        cu = s >> 32;
        cv = t >> 32;
    }
    return 1;
}

static int integer_gcd(struct thread *th, const struct integer *a,
                       const struct integer *b, value *result)
{
    uint64_t max = a->n > b->n ? a->n : b->n;
    uint64_t space = 2 * (max + a->n + b->n) + 3;
    uint32_t local[64], *work, *u, *v, *scratch;
    size_t nu, nv;
    int status;

    if (a->n == 1 && b->n == 1) {
        uint64_t x = a->sign ? 0 - a->d[0] : a->d[0];
        uint64_t y = b->sign ? 0 - b->d[0] : b->d[0];

        return unsigned_result(th, word_gcd(x, y), result);
    }
    if (space > SIZE_MAX / sizeof *work) {
        return prim_heap_error(th, space * sizeof *work);
    }
    work = space <= 64 ? local : malloc((size_t)space * sizeof *work);
    if (!work) {
        return prim_heap_error(th, space * sizeof *work);
    }
    u = work;
    v = u + 2 * a->n + 1;
    scratch = v + 2 * b->n + 1;
    nu = magnitude32(a, u);
    nv = magnitude32(b, v);
    while (nv && (nu > 2 || nv > 2)) {
        uint32_t *tmp;
        size_t n;

        if (nu == nv + 1) {
            v[nv] = 0;
        }
        if (nu >= nv && nu <= nv + 1 && lehmer32(u, v, nu)) {
            nu = trim32(u, nu);
            nv = trim32(v, nv);
            continue;
        }
        if (nu >= nv) {
            /* One exact step. Algorithm D normalizes its divisor in place. */
            memcpy(scratch, v, nv * sizeof *v);
            divide32(u, nu, scratch, nv, scratch + nv);
            nu = trim32(u, nv);
        }
        tmp = u;
        u = v;
        v = tmp;
        n = nu;
        nu = nv;
        nv = n;
    }
    if (nu && nv) {
        uint64_t g = word_gcd(packed_word(u, nu, 0), packed_word(v, nv, 0));

        status = unsigned_result(th, g, result);
    } else {
        status = magnitude_result(th, nu ? u : v, nu ? nu : nv, 0, result);
    }
    if (work != local) {
        free(work);
    }
    return status;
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

int integer_prim(struct thread *th, unsigned prim, value *args, value *result)
{
    struct integer a, b;
    value av = args[0], bv = make_fixnum(0);
    int binary = prim == MISER_PRIM_INTEGER_ADD || prim == MISER_PRIM_INTEGER_SUBTRACT ||
                 prim == MISER_PRIM_INTEGER_MULTIPLY || prim == MISER_PRIM_INTEGER_TRUNCATE ||
                 prim == MISER_PRIM_INTEGER_COMPARE || prim == MISER_PRIM_INTEGER_GCD ||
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
