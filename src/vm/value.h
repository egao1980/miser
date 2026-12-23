/* value.h -- Lisp values: tags, immediates, and headers.
 *
 * Arithmetic on values uses uint64_t, where wraparound is defined.
 * Bits are reinterpreted with memcpy.
 */

#ifndef MISER_VALUE_H
#define MISER_VALUE_H

#include <stdatomic.h>
#include <string.h>

#include "port.h"
#include "layout.h"

typedef uint64_t value;

/* Lisp words are always eight-byte aligned, even on ABIs where C only
 * aligns uint64_t to four bytes but its atomic counterpart to eight. */
_Static_assert(sizeof(_Atomic value) == MISER_WORD_BYTES &&
                   MISER_WORD_BYTES % _Alignof(_Atomic value) == 0,
               "Miser requires an atomic word to fit in a Lisp word");

/* The program can change a word with COMPARE-AND-SWAP or ATOMIC-ADD while
 * other threads read or write it, so the VM accesses the words of objects
 * that hold values, and their headers, through these, as atomic objects:
 * relaxed, except for the read-modify-write operations, which are
 * sequentially consistent. Code that runs with the world stopped, or on an
 * object that no other thread can reach yet, accesses words directly. */
static inline value word_load(const value *p)
{
    return atomic_load_explicit((const _Atomic value *)p, memory_order_relaxed);
}

static inline value word_load_acquire(const value *p)
{
    return atomic_load_explicit((const _Atomic value *)p, memory_order_acquire);
}

static inline void word_store(value *p, value v)
{
    atomic_store_explicit((_Atomic value *)p, v, memory_order_relaxed);
}

/* Set *p to new if it holds *old, and return whether it did; else store
 * what it holds in *old. */
static inline int word_cas(value *p, value *old, value new)
{
    return atomic_compare_exchange_strong((_Atomic value *)p, old, new);
}

static inline value word_fetch_or(value *p, value bits)
{
    return atomic_fetch_or((_Atomic value *)p, bits);
}

static inline value word_fetch_and(value *p, value bits)
{
    return atomic_fetch_and((_Atomic value *)p, bits);
}

#define SIGN_BIT (UINT64_C(1) << 63)

static inline unsigned lowtag(value v)
{
    return (unsigned)(v & MISER_LOWTAG_MASK);
}

static inline int is_fixnum(value v)
{
    return (v & MISER_FIXNUM_TAG_MASK) == MISER_FIXNUM_TAG;
}

static inline int is_flonum(value v)
{
    return (v & MISER_FIXNUM_TAG_MASK) == MISER_FLONUM_TAG;
}

static inline int is_cons(value v)
{
    return lowtag(v) == MISER_CONS_LOWTAG;
}

static inline int is_function(value v)
{
    return lowtag(v) == MISER_FUNCTION_LOWTAG;
}

/* A pointer to a headered object: tag 011 or 111. */
static inline int is_headered(value v)
{
    return (v & 3) == 3;
}

/* A pointer of any kind: tag 001, 011, or 111. */
static inline int is_pointer(value v)
{
    return (0x8A >> lowtag(v)) & 1;
}

#ifdef MISER_PROFILE_IMAGE
/* A VM built with MISER_PROFILE_IMAGE records the image objects that it
 * reads (image.c). */
void image_profile_read(const void *p);
#endif

static inline value *obj(value v)
{
#ifdef MISER_PROFILE_IMAGE
    image_profile_read((const void *)(uintptr_t)(v & ~(value)MISER_LOWTAG_MASK));
#endif
    return (value *)(uintptr_t)(v & ~(value)MISER_LOWTAG_MASK);
}

/* The address of the object v refers to, to compare it rather than read
 * the object, which a profile does not count as a use. */
static inline value *object_address(value v)
{
    return (value *)(uintptr_t)(v & ~(value)MISER_LOWTAG_MASK);
}

static inline value tag_pointer(const void *p, unsigned tag)
{
    return (value)(uintptr_t)p | tag;
}

/* Integers. Conversion to a signed type avoids implementation-defined
 * behavior; compilers reduce it to nothing. */

static inline int64_t to_signed(uint64_t u)
{
    return u <= INT64_MAX ? (int64_t)u : -(int64_t)~u - 1;
}

static inline value make_fixnum(int64_t n)
{
    return (value)n << MISER_FIXNUM_TAG_BITS;
}

static inline int64_t fixnum_value(value v)
{
    return to_signed(v) >> MISER_FIXNUM_TAG_BITS;
}

/* Signed comparison of two fixnums, or of any two 64-bit words. */
static inline int word_less(value a, value b)
{
    return (a ^ SIGN_BIT) < (b ^ SIGN_BIT);
}

/* Doubles and flonums. */

static inline uint64_t double_bits(double d)
{
    uint64_t u;

    memcpy(&u, &d, sizeof u);
    return u;
}

static inline double bits_double(uint64_t u)
{
    double d;

    memcpy(&d, &u, sizeof d);
    return d;
}

/* Return the flonum for d, or 0 if d must be boxed. */
static inline value flonum_encode(double d)
{
    uint64_t b = double_bits(d);
    unsigned top = (unsigned)(b >> 60) & 7;

    if (top - 3u <= 1u && (b & ~SIGN_BIT) != MISER_FLONUM_EXCLUDED_BITS) {
        return (((b << 3) | (b >> 61)) & ~(value)3) | MISER_FLONUM_TAG;
    }
    if ((b & ~SIGN_BIT) == 0) {
        return b ? MISER_FLONUM_NEGATIVE_ZERO : MISER_FLONUM_POSITIVE_ZERO;
    }
    return 0;
}

static inline double flonum_value(value v)
{
    uint64_t b;

    if ((v & ~(value)4) == MISER_FLONUM_POSITIVE_ZERO) {
        return bits_double((v & 4) << 61);
    }
    /* Bit 63 is the exponent's bit 60; the two bits above it differ
     * from it, so exponent bits 62..61 are 01 if it is set, else 10. */
    b = (v & ~(value)3) | (2 - (v >> 63));
    return bits_double((b >> 3) | (b << 61));
}

/* Other immediates. */

static inline unsigned subtag(value v)
{
    return (unsigned)(v & MISER_IMMEDIATE_SUBTAG_MASK);
}

static inline int is_character(value v)
{
    return subtag(v) == MISER_CHARACTER_SUBTAG;
}

static inline value make_character(uint32_t code)
{
    return (value)code << MISER_IMMEDIATE_PAYLOAD_SHIFT | MISER_CHARACTER_SUBTAG;
}

static inline uint32_t character_code(value v)
{
    return (uint32_t)(v >> MISER_IMMEDIATE_PAYLOAD_SHIFT);
}

static inline int is_single_float(value v)
{
    return subtag(v) == MISER_SINGLE_FLOAT_SUBTAG;
}

static inline value make_single_float(float f)
{
    uint32_t u;

    memcpy(&u, &f, sizeof u);
    return (value)u << MISER_IMMEDIATE_PAYLOAD_SHIFT | MISER_SINGLE_FLOAT_SUBTAG;
}

static inline float single_float_value(value v)
{
    uint32_t u = (uint32_t)(v >> MISER_IMMEDIATE_PAYLOAD_SHIFT);
    float f;

    memcpy(&f, &u, sizeof f);
    return f;
}

/* Headers. */

#define HEADER_FLAG(flag) ((value)1 << (MISER_HEADER_FLAGS_SHIFT + (flag)))

static inline value make_header(unsigned widetag, unsigned flags, uint64_t info)
{
    return (value)widetag | (value)flags << MISER_HEADER_FLAGS_SHIFT |
           info << MISER_HEADER_INFO_SHIFT;
}

static inline unsigned header_widetag(value h)
{
    return (unsigned)(h & MISER_HEADER_WIDETAG_MASK);
}

static inline uint64_t header_info(value h)
{
    return h >> MISER_HEADER_INFO_SHIFT;
}

/* Unlike arbitrary header info, an object's length has been checked
 * to fit in size_t at allocation or image load. */
static inline size_t header_length(value h)
{
    return (size_t)header_info(h);
}

static inline unsigned header_weakness(value h)
{
    return (unsigned)(h >> (MISER_HEADER_FLAGS_SHIFT + MISER_WEAKNESS_SHIFT)) & 7;
}

/* The widetag of a headered object. */
static inline unsigned widetag_of(value v)
{
    return header_widetag(word_load(obj(v)));
}

static inline int is_type(value v, unsigned widetag)
{
    return is_headered(v) && widetag_of(v) == widetag;
}

static inline value car(value cons)
{
    return word_load(&obj(cons)[0]);
}

static inline value cdr(value cons)
{
    return word_load(&obj(cons)[1]);
}

#endif
