/* float.c -- Single/double arithmetic and ISO C11 libm wrappers.
 * The wrappers and bit-level rounding are original implementations;
 * libm itself is supplied by the platform C runtime, not bundled here.
 */

#include <math.h>

#include "miser.h"

static int get_float(value v, double *d)
{
    if (is_single_float(v)) {
        *d = single_float_value(v);
    } else if (is_flonum(v)) {
        *d = flonum_value(v);
    } else if (is_type(v, MISER_WIDETAG_DOUBLE_FLOAT)) {
        *d = bits_double(obj(v)[MISER_DOUBLE_FLOAT_BITS]);
    } else {
        return 0;
    }
    return 1;
}

/* Comparisons, unlike arithmetic, must not round an integer to the
 * other operand's format. All singles widen exactly to double. */
int comparison_double(value v, double *d)
{
    if (is_fixnum(v)) {
        const int64_t limit = INT64_C(1) << DBL_MANT_DIG;
        int64_t n = fixnum_value(v);

        if (n < -limit || n > limit) {
            return 0;
        }
        *d = (double)n;
        return 1;
    }
    return get_float(v, d);
}

static uint64_t round_even(uint64_t x, unsigned shift)
{
    uint64_t half = UINT64_C(1) << (shift - 1);
    uint64_t low = x & ((half << 1) - 1);

    x >>= shift;
    return x + (uint64_t)(low > half || (low == half && (x & 1)));
}

/* Narrow without an out-of-range C cast, including the half-ulp above
 * FLT_MAX that still rounds to FLT_MAX, and the subnormal/zero ties. */
static uint32_t narrow(double x)
{
    uint64_t bits = double_bits(x);
    uint64_t mantissa = bits & UINT64_C(0x000FFFFFFFFFFFFF);
    uint32_t sign = (uint32_t)(bits >> 32) & UINT32_C(0x80000000);
    unsigned field = (unsigned)(bits >> 52) & 2047;
    int exponent = (int)field - 1023;

    if (field == 2047) {
        uint32_t payload = mantissa ? (uint32_t)(mantissa >> 29) | UINT32_C(0x00400000) : 0;

        return sign | UINT32_C(0x7F800000) | payload;
    }
    if (exponent < -150) {
        return sign;
    }
    mantissa |= UINT64_C(1) << 52;
    if (exponent < -126) {
        return sign | (uint32_t)round_even(mantissa, (unsigned)(-exponent - 97));
    }
    mantissa = round_even(mantissa, 29);
    if (mantissa == UINT64_C(1) << 24) {
        mantissa >>= 1;
        exponent++;
    }
    if (exponent > 127) {
        return sign | UINT32_C(0x7F800000);
    }
    return sign | (uint32_t)(exponent + 127) << 23 |
           ((uint32_t)mantissa & UINT32_C(0x007FFFFF));
}

static value classify(value v)
{
    uint64_t bits;
    unsigned exponent, maximum, sign;
    uint64_t fraction;
    int category;

    if (is_single_float(v)) {
        bits = v >> MISER_IMMEDIATE_PAYLOAD_SHIFT;
        exponent = (unsigned)(bits >> 23) & 255;
        maximum = 255;
        fraction = bits & UINT64_C(0x007FFFFF);
        sign = (unsigned)(bits >> 31);
    } else {
        bits = is_flonum(v) ? double_bits(flonum_value(v)) : obj(v)[MISER_DOUBLE_FLOAT_BITS];
        exponent = (unsigned)(bits >> 52) & 2047;
        maximum = 2047;
        fraction = bits & UINT64_C(0x000FFFFFFFFFFFFF);
        sign = (unsigned)(bits >> 63);
    }
    category = !exponent ? (fraction ? 1 : 0) : exponent == maximum ? (fraction ? 4 : 3) : 2;
    return make_fixnum(category + (int)(8 * sign));
}

static int scale_exponent(value v, int *exponent)
{
    if (is_fixnum(v)) {
        int64_t n = fixnum_value(v);

        *exponent = n < INT_MIN ? INT_MIN : n > INT_MAX ? INT_MAX : (int)n;
        return 1;
    }
    if (is_type(v, MISER_WIDETAG_BIGNUM)) {
        size_t n = (size_t)header_info(obj(v)[0]);

        if (n) {
            *exponent = obj(v)[n] & SIGN_BIT ? INT_MIN : INT_MAX;
            return 1;
        }
    }
    return 0;
}

static int complex_part(struct thread *th, value *args, value *result)
{
    value z = args[0], index = args[1];
    unsigned part;

    if (!is_fixnum(index)) {
        return prim_type_error(th, index, MISER_CLASS_FIXNUM);
    }
    if (index != make_fixnum(0) && index != make_fixnum(1)) {
        return prim_index_error(th, z, index, 2);
    }
    part = (unsigned)fixnum_value(index);
    if (is_type(z, MISER_WIDETAG_COMPLEX_RATIONAL)) {
        *result = obj(z)[MISER_COMPLEX_RATIONAL_REAL + part];
    } else if (is_type(z, MISER_WIDETAG_COMPLEX_SINGLE_FLOAT)) {
        uint32_t bits = (uint32_t)(obj(z)[MISER_COMPLEX_SINGLE_FLOAT_PARTS] >> (32 * part));

        *result = (value)bits << MISER_IMMEDIATE_PAYLOAD_SHIFT | MISER_SINGLE_FLOAT_SUBTAG;
    } else if (is_type(z, MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT)) {
        *result = make_double(th, bits_double(obj(z)[MISER_COMPLEX_DOUBLE_FLOAT_REAL + part]));
        if (!*result) {
            return prim_heap_error(th, 2 * WORD_BYTES);
        }
    } else {
        return prim_type_error(th, z, MISER_CLASS_T);
    }
    return PRIM_OK;
}

static size_t complex_words(int single)
{
    return single ? MISER_COMPLEX_SINGLE_FLOAT_FIXED_WORDS : MISER_COMPLEX_DOUBLE_FLOAT_FIXED_WORDS;
}

/* REAL and IMAG are the bits of the parts in their common format. */
static value make_complex(struct thread *th, int single, uint64_t real, uint64_t imag)
{
    unsigned type = single ? MISER_WIDETAG_COMPLEX_SINGLE_FLOAT
                           : MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT;
    value *p = alloc_raw(th, complex_words(single), make_header(type, 0, 0));

    if (!p) {
        return 0;
    }
    if (single) {
        p[MISER_COMPLEX_SINGLE_FLOAT_PARTS] = real | imag << 32;
    } else {
        p[MISER_COMPLEX_DOUBLE_FLOAT_REAL] = real;
        p[MISER_COMPLEX_DOUBLE_FLOAT_IMAG] = imag;
    }
    return tag_pointer(p, MISER_OBJECT_LOWTAG);
}

#define UNARY(name, function)                                             \
    case MISER_PRIM_FLOAT_##name:                                         \
        d = single ? (double)function##f((float)x) : function(x);          \
        break

int float_prim(struct thread *th, unsigned prim, value *args, value *result)
{
    value av = args[0], bv = make_fixnum(0);
    double x, y = 0, d;
    int binary = prim <= MISER_PRIM_FLOAT_DIVIDE || prim == MISER_PRIM_FLOAT_ATAN2 ||
                 prim == MISER_PRIM_FLOAT_POW || prim == MISER_PRIM_FLOAT_COMPLEX;
    int single = is_single_float(av), pole = 0, trap, exponent;

    if (prim == MISER_PRIM_COMPLEX_PART) {
        return complex_part(th, args, result);
    }
    if (!get_float(av, &x)) {
        return prim_type_error(th, av, MISER_CLASS_DOUBLE_FLOAT);
    }
    if (binary) {
        bv = args[1];
        if (!get_float(bv, &y)) {
            return prim_type_error(th, bv, MISER_CLASS_DOUBLE_FLOAT);
        }
        single = single && is_single_float(bv);
    }
    switch (prim) {
    case MISER_PRIM_FLOAT_COMPLEX:
        *result = single ? make_complex(th, 1, av >> MISER_IMMEDIATE_PAYLOAD_SHIFT,
                                        bv >> MISER_IMMEDIATE_PAYLOAD_SHIFT)
                         : make_complex(th, 0, double_bits(x), double_bits(y));
        return *result ? PRIM_OK : prim_heap_error(th, complex_words(single) * WORD_BYTES);
    case MISER_PRIM_FLOAT_CLASSIFY:
        *result = classify(av);
        return PRIM_OK;
    case MISER_PRIM_FLOAT_TO_DOUBLE:
        *result = is_single_float(av) ? make_double(th, x) : av;
        return *result ? PRIM_OK : prim_heap_error(th, 2 * WORD_BYTES);
    case MISER_PRIM_FLOAT_TO_SINGLE: {
        uint32_t bits = single ? (uint32_t)(av >> MISER_IMMEDIATE_PAYLOAD_SHIFT) : narrow(x);

        if ((bits & UINT32_C(0x7FFFFFFF)) == UINT32_C(0x7F800000) && isfinite(x) &&
            (th->float_traps & MISER_FLOAT_TRAP_OVERFLOW)) {
            return prim_numeric_error(th, MISER_TRAP_FLOATING_POINT_OVERFLOW, prim, av, bv);
        }
        *result = (value)bits << MISER_IMMEDIATE_PAYLOAD_SHIFT | MISER_SINGLE_FLOAT_SUBTAG;
        return PRIM_OK;
    }
    case MISER_PRIM_FLOAT_ADD:
        d = single ? (double)((float)x + (float)y) : x + y;
        break;
    case MISER_PRIM_FLOAT_SUBTRACT:
        d = single ? (double)((float)x - (float)y) : x - y;
        break;
    case MISER_PRIM_FLOAT_MULTIPLY:
        d = single ? (double)((float)x * (float)y) : x * y;
        break;
    case MISER_PRIM_FLOAT_DIVIDE:
        d = single ? (double)((float)x / (float)y) : x / y;
        break;
    UNARY(SQRT, sqrt);
    UNARY(EXP, exp);
    UNARY(LOG, log);
    UNARY(SIN, sin);
    UNARY(COS, cos);
    UNARY(TAN, tan);
    /* Compute single-float inverse trig in double and narrow once; some
     * platforms' single-precision libm rounds pi and its half toward zero. */
    case MISER_PRIM_FLOAT_ASIN:
        d = asin(x);
        break;
    case MISER_PRIM_FLOAT_ACOS:
        d = acos(x);
        break;
    UNARY(SINH, sinh);
    UNARY(COSH, cosh);
    UNARY(TANH, tanh);
    UNARY(ASINH, asinh);
    UNARY(ACOSH, acosh);
    UNARY(ATANH, atanh);
    UNARY(FLOOR, floor);
    UNARY(CEILING, ceil);
    case MISER_PRIM_FLOAT_ATAN2:
        d = atan2(x, y);
        break;
    case MISER_PRIM_FLOAT_POW:
        d = single ? (double)powf((float)x, (float)y) : pow(x, y);
        break;
    case MISER_PRIM_FLOAT_SCALE:
        bv = args[1];
        if (!scale_exponent(bv, &exponent)) {
            return prim_type_error(th, bv, MISER_CLASS_INTEGER);
        }
        d = single ? (double)scalbnf((float)x, exponent) : scalbn(x, exponent);
        break;
    default:
        return prim_type_error(th, make_fixnum(prim), MISER_CLASS_FIXNUM);
    }
    pole = (prim == MISER_PRIM_FLOAT_LOG && x == 0) ||
           (prim == MISER_PRIM_FLOAT_ATANH && (x == 1 || x == -1)) ||
           (prim == MISER_PRIM_FLOAT_POW && x == 0 && y < 0 && isfinite(y));
    if (pole && isinf(d)) {
        trap = th->float_traps & MISER_FLOAT_TRAP_DIVISION_BY_ZERO ? MISER_TRAP_DIVISION_BY_ZERO
                                                                   : -1;
    } else {
        trap = float_trap(d, x, y, prim == MISER_PRIM_FLOAT_DIVIDE, th->float_traps);
    }
    if (trap >= 0) {
        return prim_numeric_error(th, trap, prim, av, bv);
    }
    *result = single ? make_single_float((float)d) : make_double(th, d);
    return *result ? PRIM_OK : prim_heap_error(th, 2 * WORD_BYTES);
}

#undef UNARY

_Static_assert(MISER_TRAP_GENERIC_SUB == MISER_TRAP_GENERIC_ADD + 1 &&
                   MISER_TRAP_GENERIC_MUL == MISER_TRAP_GENERIC_ADD + 2,
               "the arithmetic traps index the descriptors of the kernels");

/* A number, with its parts widened exactly to double. FORMAT is 0 for an
 * integer, 1 for a single, and 2 for a double, so the larger one wins. */
struct number {
    double real, imag;
    unsigned code;              /* its type code */
    int format, complex;
};

static inline int get_number(value v, struct number *n)
{
    n->code = type_code(v);
    n->complex = 1;
    if (n->code == MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT) {
        n->real = bits_double(obj(v)[MISER_COMPLEX_DOUBLE_FLOAT_REAL]);
        n->imag = bits_double(obj(v)[MISER_COMPLEX_DOUBLE_FLOAT_IMAG]);
        n->format = 2;
    } else if (n->code == MISER_WIDETAG_COMPLEX_SINGLE_FLOAT) {
        value parts = obj(v)[MISER_COMPLEX_SINGLE_FLOAT_PARTS];

        n->real = bits_single((uint32_t)parts);
        n->imag = bits_single((uint32_t)(parts >> 32));
        n->format = 1;
    } else {
        if (!comparison_double(v, &n->real)) {
            return 0;
        }
        /* As in IMAGPART, the zero of a float takes the float's sign. */
        n->imag = is_fixnum(v) ? 0 : n->real * 0;
        n->format = is_fixnum(v) ? 0 : is_single_float(v) ? 1 : 2;
        n->complex = 0;
    }
    return 1;
}

#define ARITHMETIC(trap, x, y)                                            \
    ((trap) == MISER_TRAP_GENERIC_ADD ? (x) + (y)                         \
     : (trap) == MISER_TRAP_GENERIC_SUB ? (x) - (y) : (x) * (y))

/* Keep both parts unboxed, but decline any intermediate that would leave
 * the ordinary VM's immediate arithmetic path. It could need the handler
 * of another trap, which we have not checked. */
#define COMPLEX_RESULT(name, type, fits, single, bits)                    \
    static value name(struct thread *th, unsigned trap, type ar, type ai, type br, type bi) \
    {                                                                     \
        type real = ARITHMETIC(trap, ar, br), imag = ARITHMETIC(trap, ai, bi); \
                                                                          \
        if (trap == MISER_TRAP_GENERIC_MUL) {                             \
            /* Round all four products separately, as the Lisp code does. */ \
            type ac = real, bd = imag, ad = ar * bi, bc = ai * br;        \
                                                                          \
            if (!fits(ac) || !fits(bd) || !fits(ad) || !fits(bc)) {       \
                return 0;                                                 \
            }                                                             \
            real = ac - bd;                                               \
            imag = ad + bc;                                               \
        }                                                                 \
        if (!fits(ar) || !fits(ai) || !fits(br) || !fits(bi) ||           \
            !fits(real) || !fits(imag) || !room_to_box(th)) {             \
            return 0;                                                     \
        }                                                                 \
        return make_complex(th, single, bits(real), bits(imag));          \
    }

COMPLEX_RESULT(complex_single, float, isfinite, 1, single_bits)
COMPLEX_RESULT(complex_double, double, flonum_fits, 0, double_bits)

/* What the Lisp handlers would compute, or zero. They must see any
 * nonfinite result, which can signal. */
static value number_result(struct thread *th, unsigned trap,
                           const struct number *a, const struct number *b)
{
    int complex = a->complex || b->complex;
    double d;

    if (a->format < 2 && b->format < 2) {
        /* An integer has at most 53 bits here, so this rounds it only once. */
        float x = (float)a->real, y = (float)b->real, f;

        if (complex) {
            return complex_single(th, trap, x, (float)a->imag, y, (float)b->imag);
        }
        f = ARITHMETIC(trap, x, y);
        return isfinite(f) ? make_single_float(f) : 0;
    }
    if (complex) {
        return complex_double(th, trap, a->real, a->imag, b->real, b->imag);
    }
    d = ARITHMETIC(trap, a->real, b->real);
    if (flonum_fits(d)) {
        return flonum_pack(d);
    }
    return isfinite(d) && room_to_box(th) ? make_double(th, d) : 0;
}

#undef ARITHMETIC
#undef COMPLEX_RESULT

/* %FLOAT-OP and %COMPLEX-OP supply #(add subtract multiply single double):
 * their names for the operations, and the kinds of their operands in each
 * format. Both belong to Lisp, not to the VM. */
static const value *kernel_for(value name, unsigned arity, size_t available,
                               unsigned trap, value operation)
{
    const value *kernel = arithmetic_target(name, arity, available);
    const value *ops = kernel ? specialization(kernel, 5) : NULL;

    return ops && word_load(&ops[trap - MISER_TRAP_GENERIC_ADD]) == operation ? ops : NULL;
}

/* Whether %BINARY would find the kind that the operand's kernel expects. */
static int has_kind(value kinds, const struct number *n, const value *ops)
{
    value kind = n->format ? word_load(&ops[2 + n->format]) : make_fixnum(0);

    return n->code < header_length(obj(kinds)[0]) &&
           make_fixnum(((const int8_t *)(obj(kinds) + 1))[n->code]) == kind;
}

/* The same for %RATIONAL-OP, which supplies its names for the operations and the
 * kinds of integers and ratios. */
static int rational_dispatch(struct thread *th, unsigned trap, value a, value b, value *result)
{
    const value *handler, *path, *ops;
    size_t available = 0;
    value kinds = 0, operation = 0;
    const int8_t *kind;

    /* This has no effect but for a little garbage if a check below fails. */
    if (!rational_arithmetic(th, trap == MISER_TRAP_GENERIC_ADD ? MISER_OP_ADD
                                 : trap == MISER_TRAP_GENERIC_SUB ? MISER_OP_SUB : MISER_OP_MUL,
                             a, b, result)) {
        return 0;
    }
    handler = trap_handler(th, trap, 2, &available);
    path = handler ? arithmetic_path(handler, available, &operation, &kinds) : NULL;
    ops = path ? kernel_for(word_load(&path[6]), 3, available, trap, operation) : NULL;
    if (!ops || header_length(obj(kinds)[0]) <= MISER_TYPE_CODE_FIXNUM ||
        header_length(obj(kinds)[0]) <= MISER_WIDETAG_RATIO) {
        return 0;
    }
    kind = (const int8_t *)(obj(kinds) + 1);
    return make_fixnum(kind[MISER_TYPE_CODE_FIXNUM]) == word_load(&ops[3]) &&
           make_fixnum(kind[MISER_WIDETAG_RATIO]) == word_load(&ops[4]);
}

/* Set *result and return 1 if the handler of the trap would do no more than
 * number_result, rational_arithmetic, or integer_arithmetic does. */
int number_dispatch(struct thread *th, unsigned trap, value a, value b, value *result)
{
    const value *handler, *path, *real = NULL, *complex = NULL;
    struct number x, y;
    size_t available = 0;
    value kinds = 0, operation = 0;

    if ((is_fixnum(a) || is_type(a, MISER_WIDETAG_BIGNUM)) &&
        (is_fixnum(b) || is_type(b, MISER_WIDETAG_BIGNUM))) {
        unsigned op = trap == MISER_TRAP_GENERIC_ADD ? MISER_OP_ADD
                      : trap == MISER_TRAP_GENERIC_SUB ? MISER_OP_SUB : MISER_OP_MUL;

        return word_handler(th, op) && integer_arithmetic(th, op, a, b, result);
    }
    if (is_type(a, MISER_WIDETAG_RATIO) || is_type(b, MISER_WIDETAG_RATIO)) {
        return rational_dispatch(th, trap, a, b, result);
    }
    if (!get_number(a, &x) || !get_number(b, &y) || !(x.format || y.format)) {
        return 0;
    }
    handler = trap_handler(th, trap, 2, &available);
    if (!handler) {
        return 0;
    }
    path = arithmetic_path(handler, available, &operation, &kinds);
    if (!path) {
        return 0;
    }
    if (x.complex || y.complex) {
        complex = kernel_for(word_load(&path[1]), 5, available, trap, operation);
        if (!complex) {
            return 0;
        }
    }
    /* Arithmetic on the parts of a mixed pair goes back through this trap. */
    if (!x.complex || x.code != y.code) {
        real = kernel_for(word_load(&path[5]), 4, available, trap, operation);
        if (!real || !has_kind(kinds, &y, y.complex ? complex : real)) {
            return 0;
        }
    }
    /* No float is a zero word. */
    *result = has_kind(kinds, &x, x.complex ? complex : real) ? number_result(th, trap, &x, &y) : 0;
    return *result != 0;
}
