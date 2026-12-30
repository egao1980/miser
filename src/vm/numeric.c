/* Checked arithmetic for contiguous, unboxed numeric columns.
 * Each vector is committed only when every lane is finite. On an
 * exception Lisp must be able to resume at the first unwritten record,
 * even when the destination aliases either input. */

#include <float.h>
#include <math.h>

#include "miser.h"

#ifdef MISER_X86_SIMD
#include <immintrin.h>
#ifdef _MSC_VER
#include <intrin.h>
#endif
#elif defined(__aarch64__) || defined(_M_ARM64)
#define MAP_NEON 1
#if defined(_MSC_VER) && !defined(__clang__)
#include <arm64_neon.h>
#else
#include <arm_neon.h>
#endif
#endif

/* Probe once before starting workers. Integer arithmetic needs AVX2
 * alone. Only the packed motion decoder also needs FMA. */
void init_numeric_features(void)
{
#if defined(MISER_X86_SIMD) && defined(_MSC_VER)
    int regs[4];
    const int required = (1 << 27) | (1 << 28); /* OSXSAVE, AVX */

    __cpuid(regs, 0);
    if (regs[0] < 7) {
        return;
    }
    __cpuid(regs, 1);
    if ((regs[2] & required) != required || (_xgetbv(0) & 6) != 6) {
        return;
    }
    int fma = regs[2] & (1 << 12);

    __cpuidex(regs, 7, 0);
    vm.avx2 = (regs[1] & (1 << 5)) != 0;
    vm.motion_avx2 = vm.avx2 && fma;
    vm.map_avx512 = vm.avx2 && (regs[1] & (1 << 16)) && (_xgetbv(0) & 0xe6) == 0xe6;
#elif defined(MISER_X86_SIMD)
    vm.avx2 = __builtin_cpu_supports("avx2") != 0;
    vm.motion_avx2 = vm.avx2 && __builtin_cpu_supports("fma");
    vm.map_avx512 = vm.avx2 && __builtin_cpu_supports("avx512f");
#endif
}

/* memcpy handles unaligned payloads without casting the VM's word
 * storage to a vector pointer. Each instantiation has a fixed width. */
#define MAP_BLOCK(T, ADD, SUB, MUL, FINITE)                                      \
    do {                                                                         \
        size_t lanes = sizeof(T) / width;                                         \
        for (; count - i >= lanes; i += lanes) {                                  \
            T x, y, z;                                                           \
            memcpy(&x, a + i * width, sizeof x);                                  \
            memcpy(&y, b + i * width, sizeof y);                                  \
            z = op == 0 ? ADD(x, y) : op == 1 ? SUB(x, y) : MUL(x, y);            \
            if (!(FINITE(z))) {                                                   \
                return i;                                                        \
            }                                                                    \
            memcpy(dst + i * width, &z, sizeof z);                                \
        }                                                                        \
    } while (0)

#ifdef MISER_X86_SIMD
#if defined(__clang__) || defined(__GNUC__)
#define TARGET(isa) __attribute__((target(isa), noinline))
#else
#pragma warning(push)
#pragma warning(disable : 4752)
#define TARGET(isa) __declspec(noinline)
#endif

#define FINITE_PS(x) (_mm256_movemask_ps(_mm256_cmp_ps(                           \
    _mm256_andnot_ps(_mm256_set1_ps(-0.0f), x), _mm256_set1_ps(FLT_MAX), _CMP_LE_OQ)) == 255)
#define FINITE_PD(x) (_mm256_movemask_pd(_mm256_cmp_pd(                           \
    _mm256_andnot_pd(_mm256_set1_pd(-0.0), x), _mm256_set1_pd(DBL_MAX), _CMP_LE_OQ)) == 15)

TARGET("avx2")
static size_t map_avx2(unsigned char *dst, const unsigned char *a, const unsigned char *b,
                       size_t count, size_t width, unsigned op)
{
    size_t i = 0;

    if (width == 4) {
        MAP_BLOCK(__m256, _mm256_add_ps, _mm256_sub_ps, _mm256_mul_ps, FINITE_PS);
    } else {
        MAP_BLOCK(__m256d, _mm256_add_pd, _mm256_sub_pd, _mm256_mul_pd, FINITE_PD);
    }
    return i;
}

#define FINITE_512_PS(x) (_mm512_cmp_ps_mask(_mm512_abs_ps(x), _mm512_set1_ps(FLT_MAX), \
                                              _CMP_LE_OQ) == 65535)
#define FINITE_512_PD(x) (_mm512_cmp_pd_mask(_mm512_abs_pd(x), _mm512_set1_pd(DBL_MAX), \
                                              _CMP_LE_OQ) == 255)

TARGET("avx512f")
static size_t map_avx512(unsigned char *dst, const unsigned char *a, const unsigned char *b,
                         size_t count, size_t width, unsigned op)
{
    size_t i = 0;

    if (width == 4) {
        MAP_BLOCK(__m512, _mm512_add_ps, _mm512_sub_ps, _mm512_mul_ps, FINITE_512_PS);
    } else {
        MAP_BLOCK(__m512d, _mm512_add_pd, _mm512_sub_pd, _mm512_mul_pd, FINITE_512_PD);
    }
    return i;
}

#if defined(_MSC_VER) && !defined(__clang__)
#pragma warning(pop)
#endif
#elif defined(MAP_NEON)
#define FINITE_F32(x) vminvq_u32(vcleq_f32(vabsq_f32(x), vdupq_n_f32(FLT_MAX)))
#define FINITE_F64(x) vminvq_u32(vreinterpretq_u32_u64(vcleq_f64(vabsq_f64(x), vdupq_n_f64(DBL_MAX))))
#endif

#define ADD(x, y) ((x) + (y))
#define SUB(x, y) ((x) - (y))
#define MUL(x, y) ((x) * (y))

size_t map_floats(unsigned char *dst, const unsigned char *a, const unsigned char *b,
                  size_t count, size_t width, unsigned op)
{
    size_t i = 0;

#ifdef MISER_X86_SIMD
    if (vm.map_avx512 && count >= 256) {
        i = map_avx512(dst, a, b, count, width, op);
    } else if (vm.avx2) {
        i = map_avx2(dst, a, b, count, width, op);
    }
#elif defined(MAP_NEON)
    if (width == 4) {
        MAP_BLOCK(float32x4_t, vaddq_f32, vsubq_f32, vmulq_f32, FINITE_F32);
    } else {
        MAP_BLOCK(float64x2_t, vaddq_f64, vsubq_f64, vmulq_f64, FINITE_F64);
    }
#endif
    if (width == 4) {
        MAP_BLOCK(float, ADD, SUB, MUL, isfinite);
    } else {
        MAP_BLOCK(double, ADD, SUB, MUL, isfinite);
    }
    return i;
}

/* Use unsigned arithmetic even for signed fields. The sign bits of the
 * operands and result detect signed addition/subtraction overflow.
 * Check magnitudes before multiplication, including INT64_MIN * -1. */
static inline int integer_result(uint64_t x, uint64_t y, uint64_t mask, int sign,
                                 unsigned op, uint64_t *result)
{
    uint64_t high = sign ? (mask >> 1) + 1 : 0;

    if (op == 0) {
        *result = x + y;
        return sign ? !((x ^ *result) & (y ^ *result) & high) : x <= mask - y;
    }
    if (op == 1) {
        *result = x - y;
        return sign ? !((x ^ y) & (x ^ *result) & high) : x >= y;
    }
    uint64_t u = (x & high) ? ((~x + 1) & mask) : x;
    uint64_t v = (y & high) ? ((~y + 1) & mask) : y;
    uint64_t limit = sign ? high - (((x ^ y) & high) == 0) : mask;

    if (v && u > limit / v) {
        return 0;
    }
    *result = x * y;
    return 1;
}

/* Keep each copy a constant size even when the compiler does not
 * inline integer_result. Unsigned types preserve the field bits. */
#define MAP_SCALAR(T, MASK)                                                                   \
    for (; i < count; i++) {                                                                  \
        T x, y, z;                                                                            \
        uint64_t result;                                                                      \
        memcpy(&x, a + i * sizeof x, sizeof x);                                               \
        memcpy(&y, b + i * sizeof y, sizeof y);                                               \
        if (!integer_result(x, y, MASK, sign, op, &result)) {                                 \
            return i;                                                                         \
        }                                                                                     \
        z = (T)result;                                                                        \
        memcpy(dst + i * sizeof z, &z, sizeof z);                                             \
    }

#ifdef MAP_NEON
/* Process signed 32-bit columns in groups of four vectors. Test the
 * combined overflow flags before writing any result in a group. */
static inline size_t map_s32(unsigned char *dst, const unsigned char *a, const unsigned char *b,
                             size_t count, size_t available, unsigned op)
{
    size_t i = 0;
    enum { vectors = 4, lanes = vectors * 4 };

    (void)available;
    for (; count - i >= lanes; i += lanes) {
        int32x4_t x[vectors], y[vectors], z[vectors];
        uint32x4_t bad = vdupq_n_u32(0);

#if defined(__APPLE__) && defined(__clang__)
        /* Stagger the streams by 1 KiB. Prefetch into the next block
         * only within the validated slice, even at a poll boundary. */
        if (available - i > 512) {
            __builtin_prefetch(a + 4 * (i + 256), 0, 0);
            __builtin_prefetch(b + 4 * (i + 512), 0, 0);
        }
#endif
        memcpy(x, a + i * 4, sizeof x);
        memcpy(y, b + i * 4, sizeof y);
        for (int j = 0; j < vectors; j++) {
            if (op == 2) {
                /* A product fits if bits 63..31 all equal bit 31.
                 * Avoid setting FPSR.QC for INT32_MIN squared by adding
                 * one to INT32_MIN in the high part only. Only 0 and 1
                 * fit as multipliers, and -1 still fails on the low sign. */
                z[j] = vmulq_s32(x[j], y[j]);
                int32x4_t u = vmaxq_s32(x[j], vdupq_n_s32(INT32_MIN + 1));
                uint32x4_t hi = vreinterpretq_u32_s32(vqdmulhq_s32(u, y[j]));
                bad = vorrq_u32(bad, vsraq_n_u32(hi, vreinterpretq_u32_s32(z[j]), 31));
            } else {
                /* Without overflow x+y < x and x-y > x are both
                 * equivalent to y < 0. Only the sign bit matters. */
                z[j] = op ? vsubq_s32(x[j], y[j]) : vaddq_s32(x[j], y[j]);
                uint32x4_t moved = op ? vcgtq_s32(z[j], x[j]) : vcltq_s32(z[j], x[j]);
                bad = vorrq_u32(bad, veorq_u32(moved, vreinterpretq_u32_s32(y[j])));
            }
        }
        if (op == 2 ? vmaxvq_u32(bad) != 0 : vminvq_s32(vreinterpretq_s32_u32(bad)) < 0) {
            break;
        }
        memcpy(dst + i * 4, z, sizeof z);
    }
    return i;
}

/* Check two vectors together to share one horizontal reduction. Retry
 * a failing pair from its first lane in scalar order, before any of
 * its stores, since dst can alias either input. */
#define MAP_SUM(B, L)                                                                         \
    for (; count - i >= 2 * L; i += 2 * L) {                                                  \
        uint##B##x##L##_t x[2], y[2], z[2], bad = vdupq_n_u##B(0);                            \
        uint8x16_t bits;                                                                      \
        memcpy(x, a + i * width, sizeof x);                                                   \
        memcpy(y, b + i * width, sizeof y);                                                   \
        for (int j = 0; j < 2; j++) {                                                         \
            z[j] = op ? vsubq_u##B(x[j], y[j]) : vaddq_u##B(x[j], y[j]);                      \
            uint##B##x##L##_t overflow = sign                                                 \
                ? vandq_u##B(veorq_u##B(x[j], z[j]), veorq_u##B(op ? x[j] : z[j], y[j]))      \
                : (op ? vcltq_u##B(x[j], y[j]) : vcltq_u##B(z[j], x[j]));                     \
            bad = vorrq_u##B(bad, overflow);                                                  \
        }                                                                                     \
        bad = vshrq_n_u##B(bad, B - 1);                                                       \
        memcpy(&bits, &bad, sizeof bits);                                                     \
        if (vmaxvq_u8(bits)) {                                                                \
            break;                                                                            \
        }                                                                                     \
        memcpy(dst + i * width, z, sizeof z);                                                 \
    }

/* Multiply into double-width lanes. Narrowing must be reversible.
 * NEON has no widening 64-bit product. */
#define MAP_PRODUCT(T, WIDE, SUFFIX, WSUFFIX)                                                 \
    for (; count - i >= 2 * sizeof(T) / width; i += 2 * sizeof(T) / width) {                  \
        T x[2], y[2], z[2];                                                                   \
        uint8x16_t bad = vdupq_n_u8(0);                                                       \
        memcpy(x, a + i * width, sizeof x);                                                   \
        memcpy(y, b + i * width, sizeof y);                                                   \
        for (int j = 0; j < 2; j++) {                                                         \
            WIDE product = vmull_##SUFFIX(x[j], y[j]);                                        \
            z[j] = vmovn_##WSUFFIX(product);                                                  \
            WIDE restored = vmovl_##SUFFIX(z[j]);                                             \
            uint8x16_t p, q;                                                                  \
            memcpy(&p, &product, sizeof p);                                                   \
            memcpy(&q, &restored, sizeof q);                                                  \
            bad = vorrq_u8(bad, veorq_u8(p, q));                                              \
        }                                                                                     \
        if (vmaxvq_u8(bad)) {                                                                 \
            break;                                                                            \
        }                                                                                     \
        memcpy(dst + i * width, z, sizeof z);                                                 \
    }
#endif

static size_t scalar_integers(unsigned char *dst, const unsigned char *a, const unsigned char *b,
                              size_t i, size_t count, size_t width, int sign, unsigned op)
{
    switch (width) {
    case 1: MAP_SCALAR(uint8_t, UINT8_MAX); break;
    case 2: MAP_SCALAR(uint16_t, UINT16_MAX); break;
    case 4: MAP_SCALAR(uint32_t, UINT32_MAX); break;
    case 8: MAP_SCALAR(uint64_t, UINT64_MAX); break;
    }
    return i;
}

size_t map_integers(unsigned char *dst, const unsigned char *a, const unsigned char *b,
                    size_t count, size_t available, size_t width, int sign, unsigned op)
{
    size_t i = 0;

    (void)available;
#ifdef MISER_X86_SIMD
    if (vm.avx2 && count * width >= 32) {
        /* Align long runs of stores so a vector never spans two cache
         * lines. The first scalar lanes obey the same overflow rules. */
        size_t head = count >= 256 ? ((32 - ((uintptr_t)dst & 31)) & 31) / width : 0;
        if (head) {
            i = scalar_integers(dst, a, b, 0, head, width, sign, op);
            if (i != head) {
                return i;
            }
        }
        size_t off = i * width;
        i += map_integer_avx2(dst + off, a + off, b + off, count - i, width, sign, op);
        if (i == count) {
            return i;
        }
    }
#elif defined(MAP_NEON)
    if (width == 4 && sign) {
        /* Keep the operation choice out of the vector loop. */
        switch (op) {
        case 0: i = map_s32(dst, a, b, count, available, 0); break;
        case 1: i = map_s32(dst, a, b, count, available, 1); break;
        case 2: i = map_s32(dst, a, b, count, available, 2); break;
        }
    } else if (op != 2) {
        switch (width) {
        case 1: MAP_SUM(8, 16); break;
        case 2: MAP_SUM(16, 8); break;
        case 4: MAP_SUM(32, 4); break;
        case 8: MAP_SUM(64, 2); break;
        }
    } else if (sign) {
        switch (width) {
        case 1: MAP_PRODUCT(int8x8_t, int16x8_t, s8, s16); break;
        case 2: MAP_PRODUCT(int16x4_t, int32x4_t, s16, s32); break;
        }
    } else {
        switch (width) {
        case 1: MAP_PRODUCT(uint8x8_t, uint16x8_t, u8, u16); break;
        case 2: MAP_PRODUCT(uint16x4_t, uint32x4_t, u16, u32); break;
        case 4: MAP_PRODUCT(uint32x2_t, uint64x2_t, u32, u64); break;
        }
    }
#endif
    return scalar_integers(dst, a, b, i, count, width, sign, op);
}
