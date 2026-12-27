/* test_numbers.c -- Numeric boundaries and deterministic randomized identities. */

#include <math.h>
#include <stdlib.h>

#include "test.h"
#include "../../src/vm/miser.h"

#define FIX(n) make_fixnum(n)
#define N(op, a, b) number(MISER_PRIM_##op, (a), (b))

static struct thread th;

static void numbers_begin(void)
{
    unsigned i;

    test_vm_init(&th, 1 << 20);
    for (i = 0; i < 10; i++) {
        handle_push(&th, FIX(0));
    }
}

static value number(unsigned prim, value a, value b)
{
    value args[2] = {a, b}, result;
    int status = prim_call(&th, prim, args, &result);

    if (status != PRIM_OK) {
        fprintf(stderr, "numeric primitive %u: unexpected trap %d\n", prim, status);
        abort();
    }
    return result;
}

static int normalized(value v)
{
    size_t n;
    const value *p;

    if (is_fixnum(v)) {
        return 1;
    }
    if (!is_type(v, MISER_WIDETAG_BIGNUM)) {
        return 0;
    }
    p = obj(v);
    n = (size_t)header_info(p[0]);
    if (n == 1) {
        int64_t x = to_signed(p[1]);

        return x < MISER_MOST_NEGATIVE_FIXNUM || x > (int64_t)MISER_MOST_POSITIVE_FIXNUM;
    }
    return n && p[n] != (p[n - 1] & SIGN_BIT ? UINT64_MAX : 0);
}

static value raw_integer(const uint64_t *digits, size_t n)
{
    value v = alloc_object(&th, MISER_WIDETAG_BIGNUM, n);

    if (!v) {
        abort();
    }
    memcpy(obj(v) + 1, digits, n * sizeof *digits);
    return v;
}

static value signed_integer(int64_t x)
{
    uint64_t d = (uint64_t)x;

    return x >= MISER_MOST_NEGATIVE_FIXNUM && x <= (int64_t)MISER_MOST_POSITIVE_FIXNUM
               ? FIX(x) : raw_integer(&d, 1);
}

static uint64_t next_word(uint64_t *state)
{
    *state = *state * UINT64_C(6364136223846793005) + UINT64_C(1442695040888963407);
    return *state ^ (*state >> 29);
}

static value random_integer(size_t n, int negative, uint64_t *state)
{
    value v = alloc_object(&th, MISER_WIDETAG_BIGNUM, n);
    size_t i;

    if (!v) {
        abort();
    }
    for (i = 1; i <= n; i++) {
        obj(v)[i] = next_word(state);
    }
    obj(v)[n] = negative ? (obj(v)[n] | SIGN_BIT) & ~(SIGN_BIT >> 1)
                        : (obj(v)[n] & ~SIGN_BIT) | (SIGN_BIT >> 1);
    return v;
}

static int numeric_call_contract(void)
{
    const unsigned char code[] = {
        MISER_OP_ENTRY_EXACT, 2, MISER_OP_CALL_PRIM,
        (unsigned char)MISER_PRIM_INTEGER_TRUNCATE,
        (unsigned char)(MISER_PRIM_INTEGER_TRUNCATE >> 8), 0, 2, MISER_OP_RETURN_MV,
    };
    value args[2] = {FIX(-7), FIX(3)};
    value *p = alloc_raw(&th, MISER_TEMPLATE_FIXED_WORDS + 1,
                         make_header(MISER_WIDETAG_TEMPLATE, 0, 0));

    CHECK(p);
    p[MISER_TEMPLATE_NAME] = p[MISER_TEMPLATE_DEBUG_INFO] = vm.nil;
    p[MISER_TEMPLATE_FRAME_SIZE] = FIX(2);
    p[MISER_TEMPLATE_BYTECODE_LENGTH] = FIX(sizeof code);
    p[MISER_TEMPLATE_FLAGS] = FIX(0);
    memcpy(p + MISER_TEMPLATE_FIXED_WORDS, code, sizeof code);
    th.handles[8] = tag_pointer(p, MISER_FUNCTION_LOWTAG);
    th.mv_count = 2; th.mv_buf[0] = FIX(37);
    CHECK(vm_call(&th, th.handles[8], 2, args) == VM_RETURNED);
    CHECK(car(th.acc) == FIX(-2) && cdr(th.acc) == FIX(-1));
    CHECK(th.mv_count == 2 && th.mv_buf[0] == FIX(37));
    th.mv_count = 0;
    return 0;
}

int test_integers(void)
{
    static const size_t sizes[][2] = {
        {1, 1}, {2, 1}, {3, 2}, {7, 3}, {31, 32}, {32, 32},
        {33, 32}, {63, 65}, {65, 64}, {80, 1}, {1, 80}, {95, 48}, {1024, 1025},
    };
    static const uint64_t correction_u[] = {SIGN_BIT, UINT64_C(0x7FFFFFFF)};
    static const uint64_t correction_v[] = {UINT64_C(0x80000000FFFFFFFF), 0};
    static const uint64_t addback_u[] = {0, UINT64_C(0x80000000)};
    static const uint64_t addback_v[] = {1, UINT64_C(0x80000000)};
    value *a, *b, *p, *q, *r, *s;
    uint64_t state = 17;
    unsigned i;

    numbers_begin();
    CHECK(numeric_call_contract() == 0);
    a = &th.handles[0]; b = a + 1; p = b + 1; q = p + 1; r = q + 1; s = r + 1;
    *a = N(INTEGER_ADD, FIX((int64_t)MISER_MOST_POSITIVE_FIXNUM), FIX(1));
    CHECK(normalized(*a) && obj(*a)[1] == UINT64_C(1) << 61);
    CHECK(N(INTEGER_NEGATE, *a, 0) == FIX(MISER_MOST_NEGATIVE_FIXNUM));
    *r = N(INTEGER_TRUNCATE, FIX(MISER_MOST_NEGATIVE_FIXNUM), FIX(-1));
    CHECK(N(INTEGER_COMPARE, car(*r), *a) == FIX(0) && cdr(*r) == FIX(0));
    CHECK(N(INTEGER_LENGTH, FIX(-1), 0) == FIX(0));
    CHECK(N(INTEGER_LOGCOUNT, FIX(-1), 0) == FIX(0));
    CHECK(N(INTEGER_ASH, FIX(-3), FIX(-1)) == FIX(-2));
    *a = raw_integer(correction_u, 2); *b = raw_integer(correction_v, 2);
    *r = N(INTEGER_TRUNCATE, *a, *b);
    CHECK(car(*r) == FIX(INT64_C(4294967293)) && cdr(*r) == FIX(INT64_C(17179869181)));
    *a = raw_integer(addback_u, 2); *b = raw_integer(addback_v, 2);
    *r = N(INTEGER_TRUNCATE, *a, *b);
    CHECK(car(*r) == FIX(0) && N(INTEGER_COMPARE, cdr(*r), *a) == FIX(0));
    for (i = 0; i < 300; i++) {
        int64_t x = (int64_t)(uint32_t)next_word(&state) - INT64_C(2147483648);
        int64_t y = (int64_t)(uint32_t)next_word(&state) - INT64_C(2147483648);

        if (!y) { y = 1; }
        *p = N(INTEGER_MULTIPLY, FIX(x), FIX(y)); *q = signed_integer(x * y);
        CHECK(normalized(*p) && N(INTEGER_COMPARE, *p, *q) == FIX(0));
        *r = N(INTEGER_TRUNCATE, FIX(x), FIX(y));
        CHECK(car(*r) == FIX(x / y) && cdr(*r) == FIX(x % y));
        CHECK(N(INTEGER_ADD, FIX(x), FIX(y)) == FIX(x + y));
        CHECK(N(INTEGER_SUBTRACT, FIX(x), FIX(y)) == FIX(x - y));
    }
    vm.heap.stress = 1;
    heap_reset_regions(&th);
    for (i = 0; i < 96; i++) {
        size_t at = i % (sizeof sizes / sizeof sizes[0]);
        int64_t k = (int64_t)(i * 31 % 193);

        *a = random_integer(sizes[at][0], (int)(i & 1), &state);
        *b = random_integer(sizes[at][1], (int)(i >> 1 & 1), &state);
        *p = N(INTEGER_MULTIPLY, *a, *b);
        *r = N(INTEGER_TRUNCATE, *p, *b);
        CHECK(normalized(*p) && normalized(car(*r)) && normalized(cdr(*r)));
        CHECK(N(INTEGER_COMPARE, car(*r), *a) == FIX(0) && cdr(*r) == FIX(0));
        *r = i & 2 ? N(INTEGER_NEGATE, *b, 0) : *b;
        *s = N(INTEGER_GCD, *p, *b);
        CHECK(normalized(*s) && N(INTEGER_COMPARE, *s, *r) == FIX(0));
        *q = N(INTEGER_TRUNCATE, *a, *b);
        *p = N(INTEGER_MULTIPLY, car(*q), *b);
        *s = N(INTEGER_ADD, *p, cdr(*q));
        CHECK(normalized(*s) && N(INTEGER_COMPARE, *s, *a) == FIX(0));
        *s = i & 1 ? N(INTEGER_NEGATE, cdr(*q), 0) : cdr(*q);
        CHECK(N(INTEGER_COMPARE, *s, FIX(0)) != FIX(-1));
        CHECK(N(INTEGER_COMPARE, *s, *r) == FIX(-1));
        *r = N(INTEGER_ASH, *a, FIX(k)); *s = N(INTEGER_ASH, *r, FIX(-k));
        CHECK(normalized(*r) && N(INTEGER_COMPARE, *s, *a) == FIX(0));
        *r = N(INTEGER_LOGXOR, *a, *b); *s = N(INTEGER_LOGXOR, *r, *b);
        CHECK(N(INTEGER_COMPARE, *s, *a) == FIX(0));
        *r = N(INTEGER_LOGNOT, *a, 0);
        CHECK(N(INTEGER_ADD, *r, *a) == FIX(-1));
        *r = N(INTEGER_LOGAND, *a, *b); *s = N(INTEGER_LOGIOR, *a, *b);
        *p = N(INTEGER_ADD, *r, *s); *q = N(INTEGER_ADD, *a, *b);
        CHECK(N(INTEGER_COMPARE, *p, *q) == FIX(0));
    }
    *a = N(INTEGER_ASH, FIX(1), FIX(200));
    CHECK(N(INTEGER_LENGTH, *a, 0) == FIX(201) && N(INTEGER_LOGCOUNT, *a, 0) == FIX(1));
    *b = N(INTEGER_NEGATE, *a, 0);
    CHECK(N(INTEGER_LENGTH, *b, 0) == FIX(200) && N(INTEGER_LOGCOUNT, *b, 0) == FIX(200));
    CHECK(N(INTEGER_ASH, *b, *b) == FIX(-1) && N(INTEGER_ASH, FIX(0), *a) == FIX(0));
    {
        value args[2] = {*a, *a}, result;

        CHECK(prim_call(&th, MISER_PRIM_INTEGER_ASH, args, &result) == MISER_TRAP_HEAP_EXHAUSTED);
        /* A shift of a fixnum number of bits can span more than SIZE_MAX words. */
        args[1] = FIX(INT64_C(1) << 60);
        CHECK(prim_call(&th, MISER_PRIM_INTEGER_ASH, args, &result) == MISER_TRAP_HEAP_EXHAUSTED);
        CHECK(N(INTEGER_ASH, *b, FIX(-(INT64_C(1) << 60))) == FIX(-1));
        args[1] = FIX(0);
        CHECK(prim_call(&th, MISER_PRIM_INTEGER_TRUNCATE, args, &result) == MISER_TRAP_DIVISION_BY_ZERO);
        CHECK(th.trap_args[0] == FIX(-MISER_PRIM_INTEGER_TRUNCATE - 1));
        args[0] = make_character(42);
        CHECK(prim_call(&th, MISER_PRIM_INTEGER_ADD, args, &result) == MISER_TRAP_TYPE_ERROR);
        args[0] = FIX(0);
        args[1] = make_character(42);
        CHECK(prim_call(&th, MISER_PRIM_INTEGER_GCD, args, &result) == MISER_TRAP_TYPE_ERROR);
        CHECK(th.trap_args[0] == args[1]);
    }
    CHECK(th.nhandles == 10 && vm.heap.collections > 100);
    test_vm_free(&th);
    return 0;
}

int test_numeric_conversions(void)
{
    static const uint64_t patterns[] = {
        0, SIGN_BIT, 1, SIGN_BIT | 1, UINT64_C(0x000FFFFFFFFFFFFF),
        UINT64_C(0x0010000000000000), UINT64_C(0x3000000000000000),
        UINT64_C(0x7FEFFFFFFFFFFFFF), UINT64_C(0x7FF0000000000000),
        UINT64_C(0xFFF0000000000000), UINT64_C(0x7FF8123456789ABC),
    };
    value *a, *b, *c, *d;
    uint64_t state = 61;
    unsigned i;

    numbers_begin();
    a = &th.handles[0]; b = a + 1; c = b + 1; d = c + 1;
    vm.heap.stress = 1;
    heap_reset_regions(&th);
    for (i = 0; i < 400; i++) {
        uint64_t bits = i < sizeof patterns / sizeof patterns[0] ? patterns[i] : next_word(&state);
        uint32_t single = (uint32_t)next_word(&state);
        value f = (value)single << 32 | MISER_SINGLE_FLOAT_SUBTAG;

        *a = make_double(&th, bits_double(bits)); *b = N(DOUBLE_BITS, *a, 0);
        *c = N(BITS_DOUBLE, *b, 0);
        CHECK(normalized(*b));
        *c = N(DOUBLE_BITS, *c, 0);
        CHECK(N(INTEGER_COMPARE, *b, *c) == FIX(0));
        CHECK(N(BITS_SINGLE, N(SINGLE_BITS, f, 0), 0) == f);
        if ((bits >> 52 & 2047) != 2047) {
            double x = bits_double(bits), integral = trunc(x);
            value decoded;

            *b = N(FLOAT_TO_INTEGER, *a, 0); *c = N(INTEGER_TO_DOUBLE, *b, 0);
            CHECK(normalized(*b));
            *d = N(FLOAT_TO_INTEGER, *c, 0);
            CHECK(N(INTEGER_COMPARE, *d, *b) == FIX(0));
            decoded = N(FLOAT_DECODE, *a, 0);
            CHECK(scalbn((double)fixnum_value(obj(decoded)[1]),
                         (int)fixnum_value(obj(decoded)[2])) *
                      (double)fixnum_value(obj(decoded)[3]) == x);
            CHECK((is_flonum(*c) ? flonum_value(*c) : bits_double(obj(*c)[1])) == integral);
            if (fabs(x) <= FLT_MAX) {
                CHECK(N(FLOAT_TO_SINGLE, *a, 0) == make_single_float((float)x));
            }
        }
        if ((single >> 23 & 255) != 255) {
            *a = f; *b = N(FLOAT_TO_INTEGER, *a, 0); *c = N(INTEGER_TO_SINGLE, *b, 0);
            CHECK(normalized(*b) && single_float_value(*c) == truncf(single_float_value(f)));
        }
    }
    *a = N(INTEGER_ASH, FIX(1), FIX(54));
    *b = N(INTEGER_ADD, *a, FIX(2)); *c = N(INTEGER_TO_DOUBLE, *b, 0);
    CHECK(flonum_value(*c) == 0x1p54);
    *b = N(INTEGER_ADD, *a, FIX(3)); *c = N(INTEGER_TO_DOUBLE, *b, 0);
    CHECK(flonum_value(*c) == 0x1.0000000000001p54);
    *a = N(INTEGER_ASH, FIX(1), FIX(80));
    *b = N(INTEGER_ASH, FIX(1), FIX(56)); *a = N(INTEGER_ADD, *a, *b);
    *a = N(INTEGER_ADD, *a, FIX(1)); *b = N(INTEGER_TO_SINGLE, *a, 0);
    CHECK(single_float_value(*b) == 0x1.000002p80f);
    *a = N(INTEGER_ASH, FIX(1), FIX(1100));
    {
        value args[2] = {*a, FIX(0)}, result;

        CHECK(prim_call(&th, MISER_PRIM_INTEGER_TO_DOUBLE, args, &result) ==
              MISER_TRAP_FLOATING_POINT_OVERFLOW);
        th.float_traps = 0;
        *b = N(INTEGER_TO_DOUBLE, *a, 0);
        CHECK(isinf(bits_double(obj(*b)[1])));
        args[0] = *b;
        CHECK(prim_call(&th, MISER_PRIM_FLOAT_TO_INTEGER, args, &result) ==
              MISER_TRAP_FLOATING_POINT_INVALID_OPERATION);
        args[0] = FIX(-1);
        CHECK(prim_call(&th, MISER_PRIM_BITS_DOUBLE, args, &result) == MISER_TRAP_TYPE_ERROR);
    }
    CHECK(th.nhandles == 10);
    test_vm_free(&th);
    return 0;
}

static double unfloat(value v)
{
    return is_single_float(v) ? (double)single_float_value(v)
               : is_flonum(v) ? flonum_value(v) : bits_double(obj(v)[MISER_DOUBLE_FLOAT_BITS]);
}

int test_float_primitives(void)
{
    const struct { unsigned prim; double a, b, answer; } cases[] = {
        {MISER_PRIM_FLOAT_ADD, 1.5, 2.25, 3.75},
        {MISER_PRIM_FLOAT_SUBTRACT, 1.5, 2.25, -0.75},
        {MISER_PRIM_FLOAT_MULTIPLY, 1.5, 2.25, 3.375},
        {MISER_PRIM_FLOAT_DIVIDE, 1.5, 2.0, 0.75},
        {MISER_PRIM_FLOAT_SQRT, 4, 0, 2}, {MISER_PRIM_FLOAT_EXP, 0.5, 0, exp(0.5)},
        {MISER_PRIM_FLOAT_LOG, 2, 0, log(2)}, {MISER_PRIM_FLOAT_SIN, 0.5, 0, sin(0.5)},
        {MISER_PRIM_FLOAT_COS, 0.5, 0, cos(0.5)}, {MISER_PRIM_FLOAT_TAN, 0.5, 0, tan(0.5)},
        {MISER_PRIM_FLOAT_ASIN, 0.5, 0, asin(0.5)}, {MISER_PRIM_FLOAT_ACOS, 0.5, 0, acos(0.5)},
        {MISER_PRIM_FLOAT_ATAN2, 0.5, -2, atan2(0.5, -2)},
        {MISER_PRIM_FLOAT_SINH, 0.5, 0, sinh(0.5)}, {MISER_PRIM_FLOAT_COSH, 0.5, 0, cosh(0.5)},
        {MISER_PRIM_FLOAT_TANH, 0.5, 0, tanh(0.5)}, {MISER_PRIM_FLOAT_ASINH, 0.5, 0, asinh(0.5)},
        {MISER_PRIM_FLOAT_ACOSH, 2, 0, acosh(2)}, {MISER_PRIM_FLOAT_ATANH, 0.5, 0, atanh(0.5)},
        {MISER_PRIM_FLOAT_POW, 2, 10, 1024}, {MISER_PRIM_FLOAT_FLOOR, -1.25, 0, -2},
        {MISER_PRIM_FLOAT_CEILING, -1.25, 0, -1},
    };
    value *a, *b, *r, args[2], result;
    size_t i;
    int format;

    numbers_begin();
    a = &th.handles[0]; b = a + 1; r = b + 1;
    vm.heap.stress = 1;
    heap_reset_regions(&th);
    for (i = 0; i < sizeof cases / sizeof cases[0]; i++) {
        for (format = 0; format < 3; format++) {
            *a = format == 1 ? make_single_float((float)cases[i].a) : make_double(&th, cases[i].a);
            *b = format ? make_single_float((float)cases[i].b) : make_double(&th, cases[i].b);
            *r = number(cases[i].prim, *a, *b);
            CHECK(is_single_float(*r) == (format == 1));
            CHECK(fabs(unfloat(*r) - cases[i].answer) < (format == 1 ? 2e-6 : 1e-14));
        }
    }
    *a = make_double(&th, -0.0);
    CHECK(N(FLOAT_CLASSIFY, *a, 0) == FIX(8));
    *r = N(FLOAT_SCALE, *a, FIX(INT64_MAX >> 3));
    CHECK(double_bits(unfloat(*r)) == SIGN_BIT);
    *a = make_double(&th, bits_double(1));
    CHECK(N(FLOAT_CLASSIFY, *a, 0) == FIX(1));
    *r = N(FLOAT_SCALE, *a, FIX(1074)); CHECK(unfloat(*r) == 1.0);
    *a = make_single_float(1.0f); *r = N(FLOAT_SCALE, *a, FIX(-149));
    CHECK(N(SINGLE_BITS, *r, 0) == FIX(1));
    *a = make_double(&th, 0x1p-150); CHECK(N(SINGLE_BITS, N(FLOAT_TO_SINGLE, *a, 0), 0) == FIX(0));
    *a = make_double(&th, 0x1.0000000000001p-150);
    CHECK(N(SINGLE_BITS, N(FLOAT_TO_SINGLE, *a, 0), 0) == FIX(1));
    *a = make_double(&th, 0x1.fffffefffffffp127);
    CHECK(N(SINGLE_BITS, N(FLOAT_TO_SINGLE, *a, 0), 0) == FIX(INT64_C(0x7F7FFFFF)));
    *a = make_double(&th, 0x1.ffffffp127); args[0] = *a;
    CHECK(prim_call(&th, MISER_PRIM_FLOAT_TO_SINGLE, args, &result) == MISER_TRAP_FLOATING_POINT_OVERFLOW);
    *a = make_single_float(1.25f); *r = N(FLOAT_TO_DOUBLE, *a, 0);
    CHECK(is_flonum(*r) && flonum_value(*r) == 1.25);
    args[0] = make_single_float(1); args[1] = make_single_float(0);
    CHECK(prim_call(&th, MISER_PRIM_FLOAT_DIVIDE, args, &result) == MISER_TRAP_DIVISION_BY_ZERO);
    args[0] = make_single_float(0);
    CHECK(prim_call(&th, MISER_PRIM_FLOAT_DIVIDE, args, &result) == MISER_TRAP_FLOATING_POINT_INVALID_OPERATION);
    CHECK(prim_call(&th, MISER_PRIM_FLOAT_LOG, args, &result) == MISER_TRAP_DIVISION_BY_ZERO);
    args[0] = make_single_float(1);
    CHECK(prim_call(&th, MISER_PRIM_FLOAT_ATANH, args, &result) == MISER_TRAP_DIVISION_BY_ZERO);
    args[0] = make_single_float(0); args[1] = make_single_float(-1);
    CHECK(prim_call(&th, MISER_PRIM_FLOAT_POW, args, &result) == MISER_TRAP_DIVISION_BY_ZERO);
    args[0] = make_single_float(-1);
    CHECK(prim_call(&th, MISER_PRIM_FLOAT_SQRT, args, &result) == MISER_TRAP_FLOATING_POINT_INVALID_OPERATION);
    args[0] = make_single_float(2);
    CHECK(prim_call(&th, MISER_PRIM_FLOAT_ASIN, args, &result) == MISER_TRAP_FLOATING_POINT_INVALID_OPERATION);
    CHECK(prim_call(&th, MISER_PRIM_FLOAT_ACOS, args, &result) == MISER_TRAP_FLOATING_POINT_INVALID_OPERATION);
    CHECK(N(FLOAT_ASIN, make_single_float(1), 0) == make_single_float((float)asin(1.0)));
    CHECK(N(FLOAT_ACOS, make_single_float(-1), 0) == make_single_float((float)acos(-1.0)));
    CHECK(N(FLOAT_ATAN2, make_single_float(0), make_single_float(-1)) ==
          make_single_float((float)atan2(0.0, -1.0)));
    CHECK(N(FLOAT_ATAN2, make_single_float(-0x1p-149f), make_single_float(FLT_MAX)) ==
          make_single_float(-0.0f));
    args[0] = make_single_float(1000);
    CHECK(prim_call(&th, MISER_PRIM_FLOAT_EXP, args, &result) == MISER_TRAP_FLOATING_POINT_OVERFLOW);
    args[0] = FIX(MISER_FLOAT_TRAP_OVERFLOW);
    CHECK(prim_call(&th, MISER_PRIM_FLOAT_TRAPS, args, &result) == PRIM_OK && result == FIX(7));
    *a = make_single_float(0); *r = N(FLOAT_LOG, *a, 0);
    CHECK(isinf(unfloat(*r)) && signbit(unfloat(*r)));
    CHECK(N(FLOAT_TRAPS, FIX(0), 0) == FIX(MISER_FLOAT_TRAP_OVERFLOW));
    *r = N(FLOAT_SQRT, make_single_float(-1), 0); CHECK(isnan(unfloat(*r)));
    *r = N(FLOAT_EXP, make_single_float(1000), 0); CHECK(isinf(unfloat(*r)));
    args[0] = FIX(8);
    CHECK(prim_call(&th, MISER_PRIM_FLOAT_TRAPS, args, &result) == MISER_TRAP_TYPE_ERROR);
    CHECK(N(FLOAT_TRAPS, vm.nil, 0) == FIX(0));
    CHECK(N(FLOAT_TRAPS, FIX(7), 0) == FIX(0));
    *r = N(FLOAT_ADD, *r, make_single_float(1)); CHECK(isinf(unfloat(*r)));
    *a = make_double(&th, bits_double(UINT64_C(0x7FF8123456789ABC)));
    CHECK(N(FLOAT_CLASSIFY, *a, 0) == FIX(4));
    *r = N(FLOAT_SQRT, *a, 0); CHECK(isnan(unfloat(*r)));
    for (format = 0; format < 3; format++) {
        *a = format == 1 ? make_single_float(-0.0f) : make_double(&th, -0.0);
        *b = format ? make_single_float(2.5f) : make_double(&th, 2.5);
        *r = N(FLOAT_COMPLEX, *a, *b);
        CHECK(is_type(*r, format == 1 ? MISER_WIDETAG_COMPLEX_SINGLE_FLOAT
                                     : MISER_WIDETAG_COMPLEX_DOUBLE_FLOAT));
        *a = N(COMPLEX_PART, *r, FIX(0));
        *b = N(COMPLEX_PART, *r, FIX(1));
        CHECK(signbit(unfloat(*a)) && unfloat(*a) == 0);
        CHECK(unfloat(*b) == 2.5 && is_single_float(*b) == (format == 1));
    }
    *a = (value)UINT32_C(0x7FC12345) << 32 | MISER_SINGLE_FLOAT_SUBTAG;
    *r = N(FLOAT_COMPLEX, *a, make_single_float(-0.0f));
    CHECK(N(COMPLEX_PART, *r, FIX(0)) == *a);
    CHECK(N(COMPLEX_PART, *r, FIX(1)) == make_single_float(-0.0f));
    args[0] = *r; args[1] = FIX(2);
    CHECK(prim_call(&th, MISER_PRIM_COMPLEX_PART, args, &result) == MISER_TRAP_INDEX_OUT_OF_BOUNDS &&
          th.trap_args[2] == FIX(2));
    CHECK(th.nhandles == 10);
    test_vm_free(&th);
    return 0;
}
