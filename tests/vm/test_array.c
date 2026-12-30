/* test_array.c -- Elements of data vectors and array headers, and stores
 * into strings that change their UTF-8 layout. */

#include <stdlib.h>

#include "test.h"
#include "../../src/vm/miser.h"

#define FIX(n) make_fixnum(n)
#define CHR(c) make_character(c)

static struct thread th;

/* A new object, kept alive by a handle until test_vm_free. */
static value make(unsigned widetag, uint64_t info)
{
    value v = alloc_object(&th, widetag, info);

    if (!v) {
        abort();
    }
    handle_push(&th, v);
    return v;
}

static value ref(value v, int64_t i)
{
    value x = 0;

    return vector_ref(&th, v, FIX(i), &x) == PRIM_OK ? x : 0;
}

static int boxing_miss(value v, size_t i)
{
    value result = vm.nil;

    return !immediate_element(widetag_of(v), (const unsigned char *)(obj(v) + 1), i, &result) &&
           result == vm.nil;
}

static int set(value v, int64_t i, value x)
{
    return vector_set(&th, v, FIX(i), x);
}

static int ascii_p(value s)
{
    return (obj(s)[0] & HEADER_FLAG(MISER_FLAG_ASCII)) != 0;
}

/* True if the string s has the characters of the UTF-8 C string expected,
 * which must be as long as s, and its bytes end with a zero byte. */
static int string_is(value s, const char *expected)
{
    size_t length, i;
    const unsigned char *bytes = string_bytes(s, &length);

    if (length != strlen(expected) || bytes[length] != 0 || memcmp(bytes, expected, length)) {
        return 0;
    }
    for (i = 0; i < header_info(obj(s)[0]); i++) {
        if (character_code(ref(s, (int64_t)i)) != string_char(&th, s, i)) {
            return 0;
        }
    }
    return 1;
}

/* Compare the selected kernel and the portable path with ordinary float
 * updates, including both edges of a wrapped, partially filled range. */
int test_packed_motion(void)
{
    enum { n = 4096 + 128 };
    float velocity[n], expected[n];
    value args[6], result;

    test_vm_init(&th, 1 << 20);
    int detected = vm.motion_avx2;
    value v = make(MISER_WIDETAG_SINGLE_FLOAT_VECTOR, n);
    value x = make(MISER_WIDETAG_SINGLE_FLOAT_VECTOR, n);

    for (int i = 0; i < n; i++) {
        int q = (i * 40503 % 65536) - 32768;

        velocity[i] = q / 6143.0f + 0.375f;
    }
    for (int codes = 32; codes <= 40; codes += 8) {
        args[0] = v;
        args[1] = make(MISER_WIDETAG_U8_VECTOR, 16 + n / 64 * (256 - 2 * codes));
        args[3] = make_single_float(0.5f);
        args[4] = make_single_float(6143.0f);
        args[5] = make_single_float(0.375f);
        memcpy(obj(v) + 1, velocity, sizeof velocity);
        for (int start = 0; start < n; start += 4096) {
            args[2] = FIX(start);
            CHECK(prim_call(&th, MISER_PRIM_F32_PACK, args, &result) == PRIM_OK);
            CHECK(result == FIX(start ? n : 4096));
        }
        args[0] = x;
        for (int pass = 0; pass < 2; pass++) {
            vm.motion_avx2 = pass ? 0 : detected;
            for (int i = 0; i < n; i++) {
                expected[i] = (i % 17 - 8) / 127.0f;
            }
            memcpy(obj(x) + 1, expected, sizeof expected);
            args[2] = FIX(0);
            args[3] = FIX(n);
            atomic_store(&th.pending, PENDING_INTERRUPT);
            CHECK(prim_call(&th, MISER_PRIM_F32_ADD_PACKED, args, &result) == PRIM_OK);
            atomic_store(&th.pending, 0);
            CHECK(result == FIX(4096));
            for (int i = 0; i < 4096; i++) {
                expected[i] += velocity[i] * 0.5f;
            }
            CHECK(memcmp(obj(x) + 1, expected, sizeof expected) == 0);

            args[2] = FIX(n - 67);
            args[3] = FIX(n - 9);
            CHECK(prim_call(&th, MISER_PRIM_F32_ADD_PACKED, args, &result) == PRIM_OK);
            CHECK(result == FIX(n - 9));
            for (int i = 0; i < n - 9; i++) {
                int j = (n - 67 + i) % n;

                expected[j] += velocity[j] * 0.5f;
            }
            CHECK(memcmp(obj(x) + 1, expected, sizeof expected) == 0);
        }
    }
    test_vm_free(&th);
    return 0;
}

int test_array_elements(void)
{
    static const struct {
        unsigned widetag;
        int64_t low, high;
    } kinds[] = {
        {MISER_WIDETAG_BIT_VECTOR, 0, 1},       {MISER_WIDETAG_U8_VECTOR, 0, 255},
        {MISER_WIDETAG_S8_VECTOR, -128, 127},   {MISER_WIDETAG_U16_VECTOR, 0, 65535},
        {MISER_WIDETAG_S16_VECTOR, -32768, 32767},
        {MISER_WIDETAG_U32_VECTOR, 0, 4294967295},
        {MISER_WIDETAG_S32_VECTOR, -2147483647 - 1, 2147483647},
    };
    value v, w, big, header, plane, x, args[5], result;
    size_t k;

    test_vm_init(&th, 1 << 20);
    for (k = 0; k < sizeof kinds / sizeof *kinds; k++) {
        v = make(kinds[k].widetag, 9);
        CHECK(set(v, 3, FIX(kinds[k].high)) == PRIM_OK && ref(v, 3) == FIX(kinds[k].high));
        CHECK(set(v, 8, FIX(kinds[k].low)) == PRIM_OK && ref(v, 8) == FIX(kinds[k].low));
        CHECK(ref(v, 2) == FIX(0) && ref(v, 4) == FIX(0) && ref(v, 7) == FIX(0));
        CHECK(set(v, 0, FIX(kinds[k].high + 1)) == MISER_TRAP_ELEMENT_TYPE_ERROR);
        CHECK(set(v, 0, FIX(kinds[k].low - 1)) == MISER_TRAP_ELEMENT_TYPE_ERROR);
        CHECK(set(v, 0, CHR('a')) == MISER_TRAP_ELEMENT_TYPE_ERROR);
        CHECK(vector_ref(&th, v, FIX(9), &x) == MISER_TRAP_INDEX_OUT_OF_BOUNDS &&
              th.trap_args[2] == FIX(9));
        CHECK(vector_ref(&th, v, FIX(-1), &x) == MISER_TRAP_INDEX_OUT_OF_BOUNDS);
    }

    /* 64-bit integers beyond the fixnums are bignums. */
    v = make(MISER_WIDETAG_U64_VECTOR, 2);
    big = make(MISER_WIDETAG_BIGNUM, 2);
    obj(big)[1] = UINT64_MAX;
    CHECK(set(v, 1, big) == PRIM_OK && ((uint64_t *)(obj(v) + 1))[1] == UINT64_MAX);
    CHECK(boxing_miss(v, 1));
    x = ref(v, 1);
    CHECK(is_type(x, MISER_WIDETAG_BIGNUM) && header_info(obj(x)[0]) == 2 &&
          obj(x)[1] == UINT64_MAX && obj(x)[2] == 0);
    CHECK(set(v, 0, FIX(-1)) == MISER_TRAP_ELEMENT_TYPE_ERROR);
    v = make(MISER_WIDETAG_S64_VECTOR, 1);
    CHECK(set(v, 0, big) == MISER_TRAP_ELEMENT_TYPE_ERROR);
    big = make(MISER_WIDETAG_BIGNUM, 1);
    obj(big)[1] = SIGN_BIT;
    CHECK(set(v, 0, big) == PRIM_OK && ((int64_t *)(obj(v) + 1))[0] == INT64_MIN);
    CHECK(boxing_miss(v, 0));
    x = ref(v, 0);
    CHECK(is_type(x, MISER_WIDETAG_BIGNUM) && obj(x)[1] == SIGN_BIT);

    /* Floats are raw IEEE values. */
    v = make(MISER_WIDETAG_DOUBLE_FLOAT_VECTOR, 2);
    CHECK(set(v, 1, make_double(&th, 1e300)) == PRIM_OK);
    CHECK(boxing_miss(v, 1));
    x = ref(v, 1);
    CHECK(is_type(x, MISER_WIDETAG_DOUBLE_FLOAT) && bits_double(obj(x)[MISER_DOUBLE_FLOAT_BITS]) == 1e300);
    x = ref(v, 0);
    CHECK(x == MISER_FLONUM_POSITIVE_ZERO);
    CHECK(set(v, 0, make_single_float(1.5f)) == MISER_TRAP_ELEMENT_TYPE_ERROR);
    v = make(MISER_WIDETAG_SINGLE_FLOAT_VECTOR, 1);
    CHECK(set(v, 0, make_single_float(-2.5f)) == PRIM_OK && ref(v, 0) == make_single_float(-2.5f));

    /* A vector displaced to a two-dimensional array displaced to the data. */
    w = make(MISER_WIDETAG_SIMPLE_VECTOR, 10);
    CHECK(set(w, 9, CHR('z')) == PRIM_OK && ref(w, 9) == CHR('z'));
    plane = make(MISER_WIDETAG_ARRAY_HEADER, 2);
    obj(plane)[MISER_ARRAY_HEADER_DATA] = w;
    obj(plane)[MISER_ARRAY_HEADER_DISPLACEMENT] = FIX(2);
    obj(plane)[MISER_ARRAY_HEADER_FIXED_WORDS] = FIX(2);
    obj(plane)[MISER_ARRAY_HEADER_FIXED_WORDS + 1] = FIX(4);
    header = make(MISER_WIDETAG_ARRAY_HEADER, 1);
    obj(header)[MISER_ARRAY_HEADER_DATA] = plane;
    obj(header)[MISER_ARRAY_HEADER_DISPLACEMENT] = FIX(5);
    obj(header)[MISER_ARRAY_HEADER_FIXED_WORDS] = FIX(3);
    CHECK(set(header, 2, CHR('q')) == PRIM_OK && ref(w, 9) == CHR('q'));
    CHECK(vector_ref(&th, header, FIX(3), &x) == MISER_TRAP_INDEX_OUT_OF_BOUNDS &&
          th.trap_args[2] == FIX(3));
    CHECK(vector_ref(&th, plane, FIX(0), &x) == MISER_TRAP_TYPE_ERROR &&
          th.trap_args[1] == FIX(MISER_CLASS_VECTOR));
    /* The plane has room for 3 of the header's 4 elements. */
    obj(header)[MISER_ARRAY_HEADER_FIXED_WORDS] = FIX(4);
    CHECK(vector_ref(&th, header, FIX(3), &x) == MISER_TRAP_INDEX_OUT_OF_BOUNDS &&
          th.trap_args[2] == FIX(3));

    /* An index error names the bound that is out of range, and its limit. */
    args[0] = w, args[1] = FIX(0), args[2] = FIX(-2), args[3] = FIX(3);
    CHECK(fill_vector(&th, args, &result) == MISER_TRAP_INDEX_OUT_OF_BOUNDS &&
          th.trap_args[1] == FIX(-2) && th.trap_args[2] == FIX(11));
    args[2] = FIX(0), args[3] = vm.nil;
    CHECK(fill_vector(&th, args, &result) == MISER_TRAP_INDEX_OUT_OF_BOUNDS &&
          th.trap_args[1] == vm.nil && th.trap_args[2] == FIX(11));
    args[2] = FIX(5), args[3] = FIX(3);
    CHECK(fill_vector(&th, args, &result) == MISER_TRAP_INDEX_OUT_OF_BOUNDS &&
          th.trap_args[1] == FIX(5) && th.trap_args[2] == FIX(4));

    v = make(MISER_WIDETAG_BIT_VECTOR, 8);
    args[0] = FIX(15), args[1] = args[2] = args[3] = v, args[4] = FIX((INT64_C(1) << 32) + 5);
    CHECK(bit_boole(&th, args, &result) == MISER_TRAP_INDEX_OUT_OF_BOUNDS &&
          th.trap_args[1] == args[4] && th.trap_args[2] == FIX(8));
    test_vm_free(&th);
    return 0;
}

int test_string_mutation(void)
{
    value s, t, v, args[5], result;
    size_t i;

    test_vm_init(&th, 1 << 20);
    vm.heap.stress = 1;

    /* A store of a longer character makes an ASCII string indirect, and
     * fills the rest of its old space so that the heap stays parseable. */
    s = make(MISER_WIDETAG_STRING, 20);
    for (i = 0; i < 20; i++) {
        CHECK(set(s, (int64_t)i, CHR('a' + (uint32_t)i % 26)) == PRIM_OK);
    }
    CHECK(ascii_p(s) && string_is(s, "abcdefghijklmnopqrst"));
    CHECK(set(s, 1, CHR(0x3BB)) == PRIM_OK);
    CHECK(!ascii_p(s) && (obj(s)[0] & HEADER_FLAG(MISER_FLAG_INDIRECT)));
    CHECK(object_words(obj(s)) == 2 && 2 + object_words(obj(s) + 2) == 1 + (20 + 8) / 8);
    CHECK(string_is(s, "a\xCE\xBB" "cdefghijklmnopqrst"));
    CHECK(set(s, 19, CHR(0x1F600)) == PRIM_OK && set(s, 0, CHR('A')) == PRIM_OK);
    CHECK(string_is(s, "A\xCE\xBB" "cdefghijklmnopqrs\xF0\x9F\x98\x80"));
    CHECK(set(s, 1, CHR('b')) == PRIM_OK && set(s, 19, CHR('t')) == PRIM_OK);
    CHECK(string_is(s, "Abcdefghijklmnopqrst"));

    /* Fill and replace splice the bytes once. */
    args[0] = s, args[1] = CHR(0xE9), args[2] = FIX(2), args[3] = FIX(5);
    CHECK(fill_vector(&th, args, &result) == PRIM_OK && result == s);
    CHECK(string_is(s, "Ab\xC3\xA9\xC3\xA9\xC3\xA9" "fghijklmnopqrst"));
    args[0] = s, args[1] = FIX(4), args[2] = s, args[3] = FIX(1), args[4] = FIX(8);
    CHECK(replace_vector(&th, args, &result) == PRIM_OK);
    CHECK(string_is(s, "Ab\xC3\xA9\xC3\xA9" "b\xC3\xA9\xC3\xA9\xC3\xA9" "fghlmnopqrst"));
    v = make(MISER_WIDETAG_SIMPLE_VECTOR, 2);
    obj(v)[1] = CHR('x'), obj(v)[2] = CHR(0x2713);
    args[0] = s, args[1] = FIX(18), args[2] = v, args[3] = FIX(0), args[4] = FIX(2);
    CHECK(replace_vector(&th, args, &result) == PRIM_OK);
    CHECK(string_is(s, "Ab\xC3\xA9\xC3\xA9" "b\xC3\xA9\xC3\xA9\xC3\xA9" "fghlmnopqrx\xE2\x9C\x93"));
    obj(v)[1] = FIX(1);
    CHECK(replace_vector(&th, args, &result) == MISER_TRAP_ELEMENT_TYPE_ERROR);
    CHECK(string_is(s, "Ab\xC3\xA9\xC3\xA9" "b\xC3\xA9\xC3\xA9\xC3\xA9" "fghlmnopqrx\xE2\x9C\x93"));

    /* Reading a string into other vectors decodes it. */
    t = make(MISER_WIDETAG_SIMPLE_VECTOR, 20);
    args[0] = t, args[1] = FIX(0), args[2] = s, args[3] = FIX(0), args[4] = FIX(20);
    CHECK(replace_vector(&th, args, &result) == PRIM_OK);
    CHECK(obj(t)[3] == CHR(0xE9) && obj(t)[20] == CHR(0x2713) && obj(t)[19] == CHR('x'));
    args[0] = make(MISER_WIDETAG_U8_VECTOR, 20);
    CHECK(replace_vector(&th, args, &result) == MISER_TRAP_ELEMENT_TYPE_ERROR);
    args[1] = FIX(19);
    CHECK(replace_vector(&th, args, &result) == MISER_TRAP_INDEX_OUT_OF_BOUNDS);

    /* Reading backward, and from two strings in turn, finds the same
     * characters as reading forward. */
    v = make(MISER_WIDETAG_STRING, 20);
    args[0] = v, args[1] = CHR(0x3BB), args[2] = FIX(0), args[3] = FIX(20);
    CHECK(fill_vector(&th, args, &result) == PRIM_OK);
    for (i = 20; i-- > 0;) {
        CHECK(ref(s, (int64_t)i) == obj(t)[1 + i] && ref(v, (int64_t)i) == CHR(0x3BB));
    }

    /* REPLACE-BYTES copies the UTF-8 bytes of a string, and bytes within a
     * u8-vector as memmove does. */
    v = make(MISER_WIDETAG_U8_VECTOR, 6);
    args[0] = v, args[1] = FIX(1), args[2] = s, args[3] = FIX(1), args[4] = FIX(4);
    CHECK(prim_call(&th, MISER_PRIM_REPLACE_BYTES, args, &result) == PRIM_OK && result == v);
    CHECK(memcmp(obj(v) + 1, "\0b\xC3\xA9\0\0", 6) == 0);
    args[1] = FIX(2), args[2] = v, args[3] = FIX(1), args[4] = FIX(5);
    CHECK(prim_call(&th, MISER_PRIM_REPLACE_BYTES, args, &result) == PRIM_OK);
    CHECK(memcmp(obj(v) + 1, "\0bb\xC3\xA9\0", 6) == 0);
    args[1] = FIX(3);
    CHECK(prim_call(&th, MISER_PRIM_REPLACE_BYTES, args, &result) == MISER_TRAP_INDEX_OUT_OF_BOUNDS &&
          th.trap_args[1] == FIX(7) && th.trap_args[2] == FIX(7));
    args[0] = s, args[1] = FIX(0);
    CHECK(prim_call(&th, MISER_PRIM_REPLACE_BYTES, args, &result) == MISER_TRAP_TYPE_ERROR);

    /* STRING-FROM-BYTES accepts WTF-8 (including lone surrogates) and
     * rejects malformed sequences; make_string escapes malformed bytes and,
     * on POSIX, lone surrogates. */
    memcpy(obj(v) + 1, "\xED\xA0\x80\xC0\x80\xF4", 6);
    args[0] = v, args[1] = FIX(0), args[2] = FIX(3);
    CHECK(prim_call(&th, MISER_PRIM_STRING_FROM_BYTES, args, &result) == PRIM_OK &&
          ref(result, 0) == CHR(0xD800));
    args[2] = FIX(5);
    CHECK(prim_call(&th, MISER_PRIM_STRING_FROM_BYTES, args, &result) == MISER_TRAP_TYPE_ERROR);
    args[1] = FIX(5), args[2] = FIX(6);
    CHECK(prim_call(&th, MISER_PRIM_STRING_FROM_BYTES, args, &result) == MISER_TRAP_TYPE_ERROR);
    s = make_string(&th, "\xED\xA0\x80\xFF", 4);
    CHECK(ref(s, 0) == CHR(OS_UTF16 ? 0xD800 : 0xDCED) &&
          ref(s, OS_UTF16 ? 1 : 3) == CHR(0xDCFF));
    test_vm_free(&th);
    return 0;
}
