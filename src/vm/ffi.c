/* ffi.c -- Foreign libraries, memory, and functions.
 *
 * A foreign pointer holds an address. Foreign memory holds values of the
 * foreign types, which are read and written as the elements of the
 * specialized vectors that hold them are. With libffi, the VM calls
 * functions of any signature and makes callbacks. Built without it, by
 * defining MISER_NO_FFI, it calls through a fixed table of signatures,
 * whose arguments are up to six integers or pointers, or up to four that
 * mix them with doubles, and whose result is nothing, an integer or a
 * pointer, or a double. The table passes integers in pointer-sized
 * words. Wider integers require libffi, and on wasm64 narrower integers
 * need a separate signature.
 */

#include <limits.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "miser.h"

#ifndef MISER_NO_FFI
#include <ffi.h>
#endif

_Static_assert(sizeof(void (*)(void)) == sizeof(void *), "function and data pointer sizes differ");

#define STACK_ARGUMENTS 32

#if CHAR_MIN < 0
#define CHAR_SIGNED 1
#else
#define CHAR_SIGNED 0
#endif

/* A value of a foreign type, as a call passes or returns it. */
union slot {
    int64_t integer;
    intptr_t i;              /* the fixed signature table's integer or pointer */
    double d;
    unsigned char bytes[8];
};

static int value_error(struct thread *th, value x, unsigned type)
{
    th->trap_args[0] = x;
    th->trap_args[1] = make_fixnum(type);
    return MISER_TRAP_FOREIGN_VALUE_ERROR;
}

static int unsupported(struct thread *th, value type)
{
    th->trap_args[0] = type;
    return MISER_TRAP_UNSUPPORTED_FOREIGN_TYPE;
}

/* The address of x if it is a foreign pointer whose address is not 0. */
static void *address_of(value x)
{
    return is_type(x, MISER_WIDETAG_FOREIGN_POINTER)
               ? (void *)(uintptr_t)obj(x)[MISER_FOREIGN_POINTER_ADDRESS] : 0;
}

static int foreign_pointer(struct thread *th, uintptr_t address, value *result)
{
    *result = alloc_object(th, MISER_WIDETAG_FOREIGN_POINTER, 0);
    if (!*result) {
        return prim_heap_error(th, MISER_FOREIGN_POINTER_FIXED_WORDS * WORD_BYTES);
    }
    obj(*result)[MISER_FOREIGN_POINTER_ADDRESS] = address;
    return PRIM_OK;
}

/* The widetag of the vectors that hold the values of a foreign integer
 * or float type. */
static unsigned vector_widetag(unsigned type)
{
    return type == MISER_FOREIGN_TYPE_FLOAT    ? MISER_WIDETAG_SINGLE_FLOAT_VECTOR
           : type == MISER_FOREIGN_TYPE_DOUBLE ? MISER_WIDETAG_DOUBLE_FLOAT_VECTOR
                                               : MISER_WIDETAG_U8_VECTOR + type;
}

/* The value of the type at b, in *result. */
static int load(struct thread *th, unsigned type, const void *b, value *result)
{
    uintptr_t address;

    if (type == MISER_FOREIGN_TYPE_POINTER) {
        memcpy(&address, b, sizeof address);
        return foreign_pointer(th, address, result);
    }
    return element_load(th, vector_widetag(type), b, 0, result);
}

/* Store x as the type at b; return 0 if it is not a value of the type. */
static int store_value(unsigned type, void *b, value x)
{
    uintptr_t address;

    if (type == MISER_FOREIGN_TYPE_POINTER) {
        if (!is_type(x, MISER_WIDETAG_FOREIGN_POINTER)) {
            return 0;
        }
        address = (uintptr_t)obj(x)[MISER_FOREIGN_POINTER_ADDRESS];
        memcpy(b, &address, sizeof address);
        return 1;
    }
    return element_store(vector_widetag(type), b, 0, x);
}

/* The integer of the type in s, extended to 64 bits. */
static int64_t extended(unsigned type, const union slot *s)
{
    unsigned bits = 8u << type / 2;
    uint64_t u = 0;
    unsigned j;

    for (j = 0; j < bits / 8; j++) {
        u |= (uint64_t)s->bytes[j] << 8 * j;
    }
    if (bits < 64 && (type & 1) && u >> (bits - 1)) {
        u |= UINT64_MAX << bits;
    }
    return to_signed(u);
}

/* The result type precedes the arguments in both kinds of signature. */
static int signature_count(value signature, unsigned widetag)
{
    size_t length;

    if (!is_type(signature, widetag)) {
        return -1;
    }
    length = header_length(obj(signature)[0]);
    return length && length <= MISER_CALL_ARGUMENTS_LIMIT ? (int)length - 1 : -1;
}

struct arguments {
    union slot *slots;
#ifdef MISER_NO_FFI
    unsigned char *types;
#else
    ffi_type **types;
    void **values;
#endif
};

#ifdef MISER_NO_FFI

typedef intptr_t gpr;
typedef double f64;

/* The signatures of the table, by their number of arguments and a mask
 * whose bit i says that argument i is a double. */
#define SIGNATURES(X)                                                                            \
    X(0, 0x0, (void), ())                                                                        \
    X(1, 0x0, (gpr), (a[0].i))                                                                   \
    X(1, 0x1, (f64), (a[0].d))                                                                   \
    X(2, 0x0, (gpr, gpr), (a[0].i, a[1].i))                                                      \
    X(2, 0x1, (f64, gpr), (a[0].d, a[1].i))                                                      \
    X(2, 0x2, (gpr, f64), (a[0].i, a[1].d))                                                      \
    X(2, 0x3, (f64, f64), (a[0].d, a[1].d))                                                      \
    X(3, 0x0, (gpr, gpr, gpr), (a[0].i, a[1].i, a[2].i))                                         \
    X(3, 0x1, (f64, gpr, gpr), (a[0].d, a[1].i, a[2].i))                                         \
    X(3, 0x2, (gpr, f64, gpr), (a[0].i, a[1].d, a[2].i))                                         \
    X(3, 0x3, (f64, f64, gpr), (a[0].d, a[1].d, a[2].i))                                         \
    X(3, 0x4, (gpr, gpr, f64), (a[0].i, a[1].i, a[2].d))                                         \
    X(3, 0x5, (f64, gpr, f64), (a[0].d, a[1].i, a[2].d))                                         \
    X(3, 0x6, (gpr, f64, f64), (a[0].i, a[1].d, a[2].d))                                         \
    X(3, 0x7, (f64, f64, f64), (a[0].d, a[1].d, a[2].d))                                         \
    X(4, 0x0, (gpr, gpr, gpr, gpr), (a[0].i, a[1].i, a[2].i, a[3].i))                            \
    X(4, 0x1, (f64, gpr, gpr, gpr), (a[0].d, a[1].i, a[2].i, a[3].i))                            \
    X(4, 0x2, (gpr, f64, gpr, gpr), (a[0].i, a[1].d, a[2].i, a[3].i))                            \
    X(4, 0x3, (f64, f64, gpr, gpr), (a[0].d, a[1].d, a[2].i, a[3].i))                            \
    X(4, 0x4, (gpr, gpr, f64, gpr), (a[0].i, a[1].i, a[2].d, a[3].i))                            \
    X(4, 0x5, (f64, gpr, f64, gpr), (a[0].d, a[1].i, a[2].d, a[3].i))                            \
    X(4, 0x6, (gpr, f64, f64, gpr), (a[0].i, a[1].d, a[2].d, a[3].i))                            \
    X(4, 0x7, (f64, f64, f64, gpr), (a[0].d, a[1].d, a[2].d, a[3].i))                            \
    X(4, 0x8, (gpr, gpr, gpr, f64), (a[0].i, a[1].i, a[2].i, a[3].d))                            \
    X(4, 0x9, (f64, gpr, gpr, f64), (a[0].d, a[1].i, a[2].i, a[3].d))                            \
    X(4, 0xA, (gpr, f64, gpr, f64), (a[0].i, a[1].d, a[2].i, a[3].d))                            \
    X(4, 0xB, (f64, f64, gpr, f64), (a[0].d, a[1].d, a[2].i, a[3].d))                            \
    X(4, 0xC, (gpr, gpr, f64, f64), (a[0].i, a[1].i, a[2].d, a[3].d))                            \
    X(4, 0xD, (f64, gpr, f64, f64), (a[0].d, a[1].i, a[2].d, a[3].d))                            \
    X(4, 0xE, (gpr, f64, f64, f64), (a[0].i, a[1].d, a[2].d, a[3].d))                            \
    X(4, 0xF, (f64, f64, f64, f64), (a[0].d, a[1].d, a[2].d, a[3].d))                            \
    X(5, 0x0, (gpr, gpr, gpr, gpr, gpr), (a[0].i, a[1].i, a[2].i, a[3].i, a[4].i))               \
    X(6, 0x0, (gpr, gpr, gpr, gpr, gpr, gpr), (a[0].i, a[1].i, a[2].i, a[3].i, a[4].i, a[5].i))

static int table_type(unsigned type)
{
#ifdef __wasm64__
    /* The general table has i64 slots, not the i32 that C integers
     * of up to 32 bits require for both arguments and results. */
    if (type <= MISER_FOREIGN_TYPE_S32) {
        return 0;
    }
#endif
    return type != MISER_FOREIGN_TYPE_FLOAT &&
           (sizeof(gpr) == 8 || (type != MISER_FOREIGN_TYPE_U64 && type != MISER_FOREIGN_TYPE_S64));
}

/* Call f with n arguments and put its result in *r. Return 0 if the
 * table has no such signature. */
static int call(void (*f)(void), unsigned result_type, unsigned n, int fixed,
                const struct arguments *args, union slot *r)
{
    const union slot *a = args->slots;
    unsigned mask = 0, i;

    if (fixed >= 0 || !table_type(result_type) || n > 6) {
        return 0;
    }
#ifdef __wasm64__
    /* WebAssembly checks the exact widths at an indirect call. The int
     * in memset is i32, not the i64 used for pointers and size_t. */
    if (n == 3 && result_type == MISER_FOREIGN_TYPE_POINTER &&
        args->types[0] == MISER_FOREIGN_TYPE_POINTER && args->types[1] == MISER_FOREIGN_TYPE_S32 &&
        args->types[2] == MISER_FOREIGN_TYPE_U64) {
        typedef void *(*function)(void *, int, size_t);

        r->i = (gpr)((function)f)((void *)a[0].i, (int)a[1].i, (size_t)a[2].i);
        return 1;
    }
#endif
    for (i = 0; i < n; i++) {
        if (!table_type(args->types[i])) {
            return 0;
        }
        mask |= (unsigned)(args->types[i] == MISER_FOREIGN_TYPE_DOUBLE) << i;
    }
    /* The mask has a bit for each of up to six arguments, so it is kept
     * apart from their number. */
    switch (n << 8 | mask) {
#define X(n, mask, types, values)                                         \
    case (n) << 8 | (mask):                                               \
        if (result_type == MISER_FOREIGN_TYPE_VOID) {                     \
            ((void (*) types)f) values;                                   \
        } else if (result_type == MISER_FOREIGN_TYPE_DOUBLE) {            \
            r->d = ((f64 (*) types)f) values;                               \
        } else {                                                          \
            r->i = ((gpr (*) types)f) values;                               \
        }                                                                 \
        return 1;
        SIGNATURES(X)
#undef X
    default:
        return 0;
    }
}

#else

static ffi_type *const ffi_types[] = {
    &ffi_type_uint8, &ffi_type_sint8, &ffi_type_uint16, &ffi_type_sint16,
    &ffi_type_uint32, &ffi_type_sint32, &ffi_type_uint64, &ffi_type_sint64,
    &ffi_type_float, &ffi_type_double, &ffi_type_pointer, &ffi_type_void,
};

/* Large scalar calls and the struct arena each store all three arrays in
 * one allocation, with the widest slots first. */
static size_t argument_bytes(size_t n)
{
    return n * (sizeof(union slot) + sizeof(ffi_type *) + sizeof(void *));
}

static struct arguments arguments_at(void *storage, size_t n)
{
    struct arguments args;

    args.slots = storage;
    args.types = (ffi_type **)(args.slots + n);
    args.values = (void **)(args.types + n);
    return args;
}

static ffi_status prepare_call(ffi_cif *cif, unsigned n, int fixed, ffi_type *result_type,
                               ffi_type **types)
{
    return fixed >= 0
               ? ffi_prep_cif_var(cif, FFI_DEFAULT_ABI, (unsigned)fixed, n, result_type, types)
               : ffi_prep_cif(cif, FFI_DEFAULT_ABI, n, result_type, types);
}

static int call(void (*f)(void), unsigned result_type, unsigned n, int fixed,
                const struct arguments *args, union slot *r)
{
    ffi_cif cif;

    if (prepare_call(&cif, n, fixed, ffi_types[result_type], args->types) != FFI_OK) {
        return 0;
    }
    ffi_call(&cif, f, r, args->values);
    return 1;
}

/* A callback: the code that foreign functions call, and what it needs to
 * call the Lisp function vm.callbacks[root]. */
struct callback {
    ffi_cif cif;
    unsigned char *signature;
    size_t root;
    ffi_closure *closure;
    struct callback *next;    /* in vm.callback_list */
};

/* The arguments of a call of a callback. */
struct call {
    const struct callback *cb;
    void **args;
};

static int callback_argument(struct thread *th, unsigned i, value *x, void *data)
{
    const struct call *c = data;

    return load(th, c->cb->signature[1 + i], c->args[i], x);
}

/* The arguments of the FOREIGN-THREAD trap: the function, and then those of
 * the callback. */
static int foreign_thread_argument(struct thread *th, unsigned i, value *x, void *data)
{
    const struct call *c = data;

    if (i == 0) {
        world_lock();
        *x = vm.callbacks[c->cb->root];
        world_unlock();
        return PRIM_OK;
    }
    return callback_argument(th, i - 1, x, data);
}

/* Say why a callback on a foreign thread returns zero, at first and then
 * each time their number has doubled, since C can make many such calls. */
static void report_refusal(const char *why)
{
    static atomic_uint refusals;
    unsigned n = atomic_fetch_add(&refusals, 1) + 1;

    if ((n & (n - 1)) == 0) {
        fprintf(stderr, "miser: a callback on a foreign thread returned zero: %s (%u so far)\n",
                why, n);
    }
}

/* Store the callback's result, of which the slot holds the bytes, where
 * libffi expects it. */
static void return_value(const ffi_cif *cif, unsigned type, const union slot *s, void *ret)
{
    if (type < MISER_FOREIGN_TYPE_FLOAT && cif->rtype->size < sizeof(ffi_arg)) {
        /* libffi returns small integers as a whole ffi_arg. */
        ffi_arg x = (ffi_arg)extended(type, s);

        memcpy(ret, &x, sizeof x);
    } else if (type != MISER_FOREIGN_TYPE_VOID) {
        memcpy(ret, s->bytes, cif->rtype->size);
    }
}

/* Enter Lisp from a foreign function that FOREIGN-CALL called on this
 * thread, which is therefore in the safe state with its registers saved,
 * or on a thread that C made. The latter calls the function through the
 * FOREIGN-THREAD trap's handler, and returns zero if that has no value. */
static void enter_callback(ffi_cif *cif, void *ret, void **args, void *data)
{
    struct callback *cb = data;
    struct thread *th = vm_current_thread();
    unsigned type = cb->signature[0];
    struct call c;
    union slot s;
    value f, result;
    int64_t saved_os_errno = os_last_error(), saved_foreign_errno;
    int status;

    memset(&s, 0, sizeof s);
    if (!th && !(th = thread_attach())) {
        report_refusal("out of memory for the thread");
        return_value(cif, type, &s, ret);
        os_set_last_error(saved_os_errno);
        return;
    }
    if (th->state != THREAD_SAFE) {
        vm_fatal("a foreign function called Lisp outside a foreign call");
    }
    leave_safe(th);
    saved_foreign_errno = th->foreign_errno;
    c.cb = cb;
    c.args = args;
    if (th->foreign) {
        f = vm_trap_handler(MISER_TRAP_FOREIGN_THREAD);
        if (f == vm.nil) {
            report_refusal("this world has no threads");
            enter_safe(th);
            return_value(cif, type, &s, ret);
            os_set_last_error(saved_os_errno);
            return;
        }
        status = vm_callback(th, f, 1 + cif->nargs, foreign_thread_argument, &c, &result);
    } else {
        world_lock();
        f = vm.callbacks[cb->root];
        world_unlock();
        status = vm_callback(th, f, cif->nargs, callback_argument, &c, &result);
    }
    if (status != VM_RETURNED) {
        /* EXIT, or a trap with no handler, ends the program. */
        os_exit(status);
    }
    if (type != MISER_FOREIGN_TYPE_VOID && !(th->foreign && th->mv_count == 0) &&
        !store_value(type, s.bytes, result)) {
        if (!th->foreign) {
            vm_fatal("a callback returned a value that is not of its foreign type");
        }
        report_refusal("its value is not of its foreign type");
        memset(&s, 0, sizeof s);
    }
    return_value(cif, type, &s, ret);
    th->mv_count = 1;
    th->foreign_errno = saved_foreign_errno;
    enter_safe(th);
    os_set_last_error(saved_os_errno);
}

/* FOREIGN-CALLBACK: (function signature). The callback and the Lisp
 * function it calls live as long as the process. */
static int make_callback(struct thread *th, value function, value signature, value *result)
{
    int n = signature_count(signature, MISER_WIDETAG_U8_VECTOR);
    struct callback *cb;
    ffi_type **types;
    size_t bytes;
    ffi_closure *closure;
    void *code = 0;
    unsigned i;
    int rooted;

    if (!is_function(function)) {
        return prim_type_error(th, function, MISER_CLASS_FUNCTION);
    }
    if (n < 0) {
        return unsupported(th, signature);
    }
    /* The cif retains the type array for the lifetime of the callback. */
    bytes = sizeof *cb + n * sizeof *types + 1 + n;
    cb = malloc(bytes);
    if (!cb) {
        return prim_heap_error(th, bytes);
    }
    types = (ffi_type **)(cb + 1);
    cb->signature = (unsigned char *)(types + n);
    memcpy(cb->signature, obj(signature) + 1, 1 + (size_t)n);
    if (cb->signature[0] > MISER_FOREIGN_TYPE_VOID) {
        free(cb);
        return unsupported(th, signature);
    }
    for (i = 0; i < (unsigned)n; i++) {
        unsigned type = cb->signature[1 + i];

        if (type > MISER_FOREIGN_TYPE_POINTER) {
            free(cb);
            return unsupported(th, signature);
        }
        types[i] = ffi_types[type];
    }
    closure = ffi_closure_alloc(sizeof *closure, &code);
    if (!closure) {
        free(cb);
        return prim_heap_error(th, sizeof *closure);
    }
    world_lock();
    if (vm.callback_count == vm.callback_capacity) {
        size_t capacity = vm.callback_capacity ? 2 * vm.callback_capacity : 16;
        value *grown = realloc(vm.callbacks, capacity * sizeof *grown);

        if (grown) {
            vm.callbacks = grown;
            vm.callback_capacity = capacity;
        }
    }
    cb->root = vm.callback_count;
    rooted = cb->root < vm.callback_capacity;
    if (rooted) {
        vm.callbacks[vm.callback_count++] = function;
    }
    world_unlock();
    if (!rooted ||
        ffi_prep_cif(&cb->cif, FFI_DEFAULT_ABI, (unsigned)n, ffi_types[cb->signature[0]],
                     types) != FFI_OK ||
        ffi_prep_closure_loc(closure, &cb->cif, enter_callback, cb, code) != FFI_OK) {
        /* The function stays in its root, which nothing else uses. */
        ffi_closure_free(closure);
        free(cb);
        return prim_heap_error(th, bytes);
    }
    cb->closure = closure;
    world_lock();
    cb->next = vm.callback_list;
    vm.callback_list = cb;
    world_unlock();
    return foreign_pointer(th, (uintptr_t)code, result);
}

#endif

/* FOREIGN-CALL: (function signature arguments) and
 * FOREIGN-CALL-VAR: (function signature fixed-count arguments). */
static int invoke_foreign(struct thread *th, value fn, value signature, int fixed,
                          value arguments, value *result)
{
    void *address = address_of(fn);
    int n = signature_count(signature, MISER_WIDETAG_U8_VECTOR);
    const unsigned char *t;
    unsigned result_type;
    union slot slots[STACK_ARGUMENTS], r;
#ifdef MISER_NO_FFI
    unsigned char types[STACK_ARGUMENTS];
    struct arguments args = {slots, types};
#else
    ffi_type *types[STACK_ARGUMENTS];
    void *values[STACK_ARGUMENTS];
    struct arguments args = {slots, types, values};
    void *storage = 0;
#endif
    void (*f)(void);
    int called, status, i;

    if (!address) {
        return value_error(th, fn, MISER_FOREIGN_TYPE_POINTER);
    }
    if (n < 0 || (fixed >= 0 && (fixed < 1 || fixed > n))) {
        return unsupported(th, signature);
    }
    /* Lisp can change the signature. Read each type once and keep only
     * the validated native types across the call. */
    t = (const unsigned char *)(obj(signature) + 1);
    result_type = t[0];
    if (result_type > MISER_FOREIGN_TYPE_VOID) {
        return unsupported(th, signature);
    }
    if (!is_type(arguments, MISER_WIDETAG_SIMPLE_VECTOR) ||
        header_info(obj(arguments)[0]) != (uint64_t)n) {
        return prim_type_error(th, arguments, MISER_CLASS_SIMPLE_VECTOR);
    }
    if (n > STACK_ARGUMENTS) {
#ifdef MISER_NO_FFI
        return unsupported(th, signature);
#else
        size_t bytes = argument_bytes(n);

        storage = malloc(bytes);
        if (!storage) {
            return prim_heap_error(th, bytes);
        }
        args = arguments_at(storage, n);
#endif
    }
    for (i = 0; i < n; i++) {
        value x = obj(arguments)[1 + i];
        union slot *s = &args.slots[i];
        unsigned type = t[1 + i];

        if (type > MISER_FOREIGN_TYPE_POINTER) {
            status = unsupported(th, signature);
            goto done;
        }
        s->integer = 0;
        if (!store_value(type, s->bytes, x)) {
            status = value_error(th, x, type);
            goto done;
        }
        if (type < MISER_FOREIGN_TYPE_FLOAT) {
            s->integer = extended(type, s);
        }
#ifdef MISER_NO_FFI
        args.types[i] = (unsigned char)type;
#else
        args.types[i] = ffi_types[type];
        args.values[i] = s;
#endif
    }
    /* ISO C has no conversion from void * to a function pointer. */
    memcpy(&f, &address, sizeof f);
    memset(&r, 0, sizeof r);
    enter_safe(th);
    os_set_last_error(th->foreign_errno);
    called = call(f, result_type, (unsigned)n, fixed, &args, &r);
    if (called) {
        th->foreign_errno = os_last_error();
    }
    leave_safe(th);
    if (!called) {
        status = unsupported(th, signature);
    } else if (result_type == MISER_FOREIGN_TYPE_VOID) {
        *result = vm.nil;
        status = PRIM_OK;
    } else {
        status = load(th, result_type, r.bytes, result);
    }
done:
#ifndef MISER_NO_FFI
    if (storage) {
        free(storage);
    }
#endif
    return status;
}

static int foreign_call(struct thread *th, value *args, value *result)
{
    return invoke_foreign(th, args[0], args[1], -1, args[2], result);
}

static int foreign_call_var(struct thread *th, value *args, value *result)
{
    int64_t fixed;

    if (!is_fixnum(args[2])) {
        return prim_type_error(th, args[2], MISER_CLASS_FIXNUM);
    }
    fixed = fixnum_value(args[2]);
    if (fixed < 1 || fixed >= MISER_CALL_ARGUMENTS_LIMIT) {
        return unsupported(th, args[1]);
    }
    return invoke_foreign(th, args[0], args[1], (int)fixed, args[3], result);
}

#ifndef MISER_NO_FFI

#define MAX_STRUCT_TYPES 64
#define MAX_STRUCT_ELEMENTS 512
#define MAX_STRUCT_DEPTH 16

struct type_arena {
    ffi_type structs[MAX_STRUCT_TYPES];
    ffi_type *elements[MAX_STRUCT_ELEMENTS];
    unsigned nstructs;
    unsigned nelements;
};

/* Parse a foreign type descriptor: either a FOREIGN-TYPE- fixnum or a
 * non-empty simple vector of field descriptors for a C struct. */
static ffi_type *parse_type_desc(struct type_arena *arena, value desc, int allow_void,
                                 unsigned depth)
{
    if (is_fixnum(desc)) {
        int64_t code = fixnum_value(desc);
        int64_t limit = allow_void ? MISER_FOREIGN_TYPE_VOID : MISER_FOREIGN_TYPE_POINTER;

        return code >= 0 && code <= limit ? ffi_types[code] : 0;
    }
    if (is_type(desc, MISER_WIDETAG_SIMPLE_VECTOR)) {
        size_t count = header_length(obj(desc)[0]);
        ffi_type *st, **elems;
        size_t i;

        if (depth >= MAX_STRUCT_DEPTH || count < 1 || arena->nstructs >= MAX_STRUCT_TYPES ||
            count + 1 > (size_t)(MAX_STRUCT_ELEMENTS - arena->nelements)) {
            return 0;
        }
        st = &arena->structs[arena->nstructs++];
        elems = &arena->elements[arena->nelements];
        arena->nelements += (unsigned)(count + 1);
        for (i = 0; i < count; i++) {
            elems[i] = parse_type_desc(arena, obj(desc)[1 + i], 0, depth + 1);
            if (!elems[i]) {
                return 0;
            }
        }
        elems[count] = 0;
        st->size = 0;
        st->alignment = 0;
        st->type = FFI_TYPE_STRUCT;
        st->elements = elems;
        return st;
    }
    return 0;
}

#endif

/* FOREIGN-CALL-STRUCT: (function signature fixed-count arguments result-buffer). */
static int foreign_call_struct(struct thread *th, value *args, value *result)
{
    void *address = address_of(args[0]);
    value signature = args[1];

    if (!address) {
        return value_error(th, args[0], MISER_FOREIGN_TYPE_POINTER);
    }
#ifdef MISER_NO_FFI
    (void)result;
    return unsupported(th, signature);
#else
    {
        struct type_arena *arena;
        struct arguments call_args;
        ffi_cif cif;
        ffi_type *rtype;
        union slot r;
        uint64_t scratch[2];
        void *result_buf = 0;
        void (*f)(void);
        int n = signature_count(signature, MISER_WIDETAG_SIMPLE_VECTOR);
        size_t bytes;
        int fixed = -1, i;
        ffi_status status;

        if (n < 0) {
            return unsupported(th, signature);
        }
        if (args[2] != vm.nil) {
            int64_t fc;

            if (!is_fixnum(args[2])) {
                return prim_type_error(th, args[2], MISER_CLASS_FIXNUM);
            }
            fc = fixnum_value(args[2]);
            if (fc < 1 || fc > n) {
                return unsupported(th, signature);
            }
            fixed = (int)fc;
        }
        if (!is_type(args[3], MISER_WIDETAG_SIMPLE_VECTOR) ||
            header_info(obj(args[3])[0]) != (uint64_t)n) {
            return prim_type_error(th, args[3], MISER_CLASS_SIMPLE_VECTOR);
        }
        bytes = sizeof *arena + argument_bytes(n);
        arena = calloc(1, bytes);
        if (!arena) {
            return prim_heap_error(th, bytes);
        }
        call_args = arguments_at(arena + 1, n);
        rtype = parse_type_desc(arena, obj(signature)[1], 1, 0);
        if (!rtype) {
            free(arena);
            return unsupported(th, signature);
        }
        for (i = 0; i < n; i++) {
            call_args.types[i] = parse_type_desc(arena, obj(signature)[2 + i], 0, 0);
            if (!call_args.types[i]) {
                free(arena);
                return unsupported(th, signature);
            }
        }
        if (rtype->type == FFI_TYPE_STRUCT) {
            result_buf = address_of(args[4]);
            if (!result_buf) {
                free(arena);
                return value_error(th, args[4], MISER_FOREIGN_TYPE_POINTER);
            }
        } else if (args[4] != vm.nil) {
            free(arena);
            return value_error(th, args[4], MISER_FOREIGN_TYPE_POINTER);
        }
        for (i = 0; i < n; i++) {
            value x = obj(args[3])[1 + i];

            if (call_args.types[i]->type == FFI_TYPE_STRUCT) {
                void *p = address_of(x);

                if (!p) {
                    free(arena);
                    return value_error(th, x, MISER_FOREIGN_TYPE_POINTER);
                }
                call_args.values[i] = p;
            } else {
                unsigned code = (unsigned)fixnum_value(obj(signature)[2 + i]);

                if (!store_value(code, call_args.slots[i].bytes, x)) {
                    free(arena);
                    return value_error(th, x, code);
                }
                if (code < MISER_FOREIGN_TYPE_FLOAT) {
                    call_args.slots[i].integer = extended(code, &call_args.slots[i]);
                }
                call_args.values[i] = &call_args.slots[i];
            }
        }
        status = prepare_call(&cif, (unsigned)n, fixed, rtype, call_args.types);
        if (status != FFI_OK) {
            free(arena);
            return unsupported(th, signature);
        }
        memcpy(&f, &address, sizeof f);
        memset(&r, 0, sizeof r);
        memset(scratch, 0, sizeof scratch);
        if (rtype->type == FFI_TYPE_STRUCT) {
            /* libffi may write at least sizeof(ffi_arg) (or two registers) for
             * small struct returns, so stage small structs through scratch. */
            size_t struct_size = rtype->size;
            void *rptr = struct_size < sizeof scratch ? (void *)scratch : result_buf;

            enter_safe(th);
            os_set_last_error(th->foreign_errno);
            ffi_call(&cif, f, rptr, call_args.values);
            th->foreign_errno = os_last_error();
            leave_safe(th);
            free(arena);
            if (rptr != result_buf) {
                memcpy(result_buf, scratch, struct_size);
            }
            *result = args[4];
            return PRIM_OK;
        }
        {
            unsigned ret_code = (unsigned)fixnum_value(obj(signature)[1]);

            enter_safe(th);
            os_set_last_error(th->foreign_errno);
            ffi_call(&cif, f, &r, call_args.values);
            th->foreign_errno = os_last_error();
            leave_safe(th);
            free(arena);
            if (ret_code == MISER_FOREIGN_TYPE_VOID) {
                *result = vm.nil;
                return PRIM_OK;
            }
            return load(th, ret_code, r.bytes, result);
        }
    }
#endif
}

/* On i386 a struct member can have less alignment than a standalone
 * scalar. Measure the padding the compiler actually gives each field. */
struct int64_field { char pad; int64_t x; };
struct double_field { char pad; double x; };

/* Keep FFI-INFO's four fields and describe departures from the original
 * ABI in its capability mask. See kernel/system.lisp and ext/ffi.lisp. */
enum {
    CAP_POINTER_32 = 4,
    CAP_ALIGN_INT64_4 = 8,
    CAP_ALIGN_DOUBLE_4 = 16,
    ABI_CAPS = (sizeof(void *) == 4 ? CAP_POINTER_32 : 0) |
               (offsetof(struct int64_field, x) == 4 ? CAP_ALIGN_INT64_4 : 0) |
               (offsetof(struct double_field, x) == 4 ? CAP_ALIGN_DOUBLE_4 : 0)
};

static int ffi_info(struct thread *th, value *result)
{
    value v = alloc_object(th, MISER_WIDETAG_SIMPLE_VECTOR, 4);
    int64_t caps = os_library_supported() ? MISER_FFI_CAP_DYNAMIC_LOADING : 0;

    if (!v) {
        return prim_heap_error(th, layout_words(MISER_WIDETAG_SIMPLE_VECTOR, 4) * WORD_BYTES);
    }
#ifndef MISER_NO_FFI
    caps |= MISER_FFI_CAP_LIBFFI;
#endif
    obj(v)[1] = make_fixnum(caps | ABI_CAPS);
    obj(v)[2] = make_fixnum((int64_t)sizeof(long));
    obj(v)[3] = make_fixnum((int64_t)sizeof(wchar_t));
    obj(v)[4] = make_fixnum(CHAR_SIGNED);
    *result = v;
    return PRIM_OK;
}

/* FOREIGN-LAST-ERROR: (value). */
static int foreign_last_error(struct thread *th, value arg, value *result)
{
    if (arg != vm.nil) {
        int64_t code;

        if (!is_fixnum(arg)) {
            return prim_type_error(th, arg, MISER_CLASS_FIXNUM);
        }
        code = fixnum_value(arg);
        if (code < INT32_MIN || code > (int64_t)UINT32_MAX) {
            return value_error(th, arg, MISER_FOREIGN_TYPE_S64);
        }
        th->foreign_errno = code;
        os_set_last_error(code);
    }
    *result = make_fixnum(th->foreign_errno);
    return PRIM_OK;
}

/* VECTOR-DATA-POINTER: (vector). */
static int data_pointer(struct thread *th, value v, value *result)
{
    unsigned w = is_headered(v) ? widetag_of(v) : 0;
    const void *data;

    if (w == MISER_WIDETAG_STRING) {
        size_t n;

        data = string_bytes(v, &n);
    } else if (w >= MISER_WIDETAG_BIT_VECTOR && w <= MISER_WIDETAG_DOUBLE_FLOAT_VECTOR) {
        data = obj(v) + 1;
    } else {
        return prim_type_error(th, v, MISER_CLASS_VECTOR);
    }
    return foreign_pointer(th, (uintptr_t)data, result);
}

/* FOREIGN-LIBRARY-OPEN: (path). */
static int open_library(struct thread *th, value path, value *result)
{
    char *name = 0, *why = 0;
    char message[256];
    void *library = 0;

    if (path != vm.nil) {
        if (!is_type(path, MISER_WIDETAG_STRING)) {
            return prim_type_error(th, path, MISER_CLASS_SIMPLE_STRING);
        }
        name = c_string(path);
    }
    if (path != vm.nil && !name) {
        os_error_message(os_invalid(), message, sizeof message);
    } else {
        enter_safe(th);
        library = os_library_open(name, &why);
        leave_safe(th);
        snprintf(message, sizeof message, "%s", why ? why : "out of memory");
    }
    free(name);
    free(why);
    if (library) {
        return foreign_pointer(th, (uintptr_t)library, result);
    }
    *result = make_string(th, message, strlen(message));
    return *result ? PRIM_OK : prim_heap_error(th, sizeof message);
}

/* Statically linked VMs can have these functions but no dynamic loader. */
static int builtin_symbol(struct thread *th, value name, value *result)
{
    static const struct {
        const char *name;
        void (*function)(void);
    } symbols[] = {
        {"memcpy", (void (*)(void))memcpy},
        {"memmove", (void (*)(void))memmove},
        {"memset", (void (*)(void))memset},
    };
    size_t i, n;
    const unsigned char *bytes = string_bytes(name, &n);

    for (i = 0; i < sizeof symbols / sizeof symbols[0]; i++) {
        if (n == strlen(symbols[i].name) && memcmp(bytes, symbols[i].name, n) == 0) {
            return load(th, MISER_FOREIGN_TYPE_POINTER, &symbols[i].function, result);
        }
    }
    *result = vm.nil;
    return PRIM_OK;
}

/* FOREIGN-LIBRARY-SYMBOL: (library name). */
static int library_symbol(struct thread *th, value library, value name, value *result)
{
    void *handle, *address;
    char *s;

    if (!is_type(name, MISER_WIDETAG_STRING)) {
        return prim_type_error(th, name, MISER_CLASS_SIMPLE_STRING);
    }
    if (library == vm.nil) {
        return builtin_symbol(th, name, result);
    }
    handle = address_of(library);
    if (!handle) {
        return value_error(th, library, MISER_FOREIGN_TYPE_POINTER);
    }
    s = c_string(name);
    address = 0;
    if (s) {
        /* The system's loader can wait for another thread. */
        enter_safe(th);
        address = os_library_symbol(handle, s);
        leave_safe(th);
    }
    free(s);
    *result = vm.nil;
    return address ? foreign_pointer(th, (uintptr_t)address, result) : PRIM_OK;
}

/* FOREIGN-REF and FOREIGN-SET: (pointer offset type [value]). */
static int memory_access(struct thread *th, int set, value *args, value *result)
{
    unsigned char *address = address_of(args[0]);
    value offset = args[1], type = args[2];

    if (!is_fixnum(offset)) {
        return prim_type_error(th, offset, MISER_CLASS_FIXNUM);
    }
    if (!is_fixnum(type) || type > make_fixnum(MISER_FOREIGN_TYPE_POINTER)) {
        return unsupported(th, type);
    }
    if (!address) {
        return value_error(th, args[0], MISER_FOREIGN_TYPE_POINTER);
    }
    if (fixnum_value(offset) < PTRDIFF_MIN || fixnum_value(offset) > PTRDIFF_MAX) {
        return value_error(th, offset, MISER_FOREIGN_TYPE_S32);
    }
    address += (ptrdiff_t)fixnum_value(offset);
    if (!set) {
        return load(th, (unsigned)fixnum_value(type), address, result);
    }
    if (!store_value((unsigned)fixnum_value(type), address, args[3])) {
        return value_error(th, args[3], (unsigned)fixnum_value(type));
    }
    *result = args[3];
    return PRIM_OK;
}

void ffi_free(void)
{
#ifndef MISER_NO_FFI
    struct callback *cb, *next;

    for (cb = vm.callback_list; cb; cb = next) {
        next = cb->next;
        ffi_closure_free(cb->closure);
        free(cb);
    }
#endif
    free(vm.callbacks);
}

int ffi_prim(struct thread *th, unsigned prim, value *args, value *result)
{
    union slot s;
    void *p;
    int status;

    switch (prim) {
    case MISER_PRIM_FOREIGN_LIBRARY_OPEN:
        return open_library(th, args[0], result);
    case MISER_PRIM_FOREIGN_LIBRARY_SYMBOL:
        return library_symbol(th, args[0], args[1], result);
    case MISER_PRIM_FOREIGN_LIBRARY_CLOSE:
        p = address_of(args[0]);
        if (!p) {
            return value_error(th, args[0], MISER_FOREIGN_TYPE_POINTER);
        }
        enter_safe(th);
        status = os_library_close(p);
        leave_safe(th);
        *result = status == 0 ? vm.t : vm.nil;
        return PRIM_OK;
    case MISER_PRIM_MAKE_FOREIGN_POINTER: {
        unsigned type = sizeof(uintptr_t) == 4 ? MISER_FOREIGN_TYPE_U32 : MISER_FOREIGN_TYPE_U64;

        if (!store_value(type, s.bytes, args[0])) {
            return value_error(th, args[0], type);
        }
        return load(th, MISER_FOREIGN_TYPE_POINTER, s.bytes, result);
    }
    case MISER_PRIM_FOREIGN_POINTER_ADDRESS:
        if (!is_type(args[0], MISER_WIDETAG_FOREIGN_POINTER)) {
            return value_error(th, args[0], MISER_FOREIGN_TYPE_POINTER);
        }
        return integer_from_u64(th, obj(args[0])[MISER_FOREIGN_POINTER_ADDRESS], result);
    case MISER_PRIM_FOREIGN_REF:
    case MISER_PRIM_FOREIGN_SET:
        return memory_access(th, prim == MISER_PRIM_FOREIGN_SET, args, result);
    case MISER_PRIM_FOREIGN_ALLOC:
        if (!is_fixnum(args[0]) || word_less(args[0], 0)) {
            return prim_type_error(th, args[0], MISER_CLASS_FIXNUM);
        }
        *result = vm.nil;
        if ((uint64_t)fixnum_value(args[0]) > SIZE_MAX) {
            return PRIM_OK;
        }
        p = malloc(args[0] == make_fixnum(0) ? 1 : (size_t)fixnum_value(args[0]));
        return p ? foreign_pointer(th, (uintptr_t)p, result) : PRIM_OK;
    case MISER_PRIM_FOREIGN_FREE:
        if (!is_type(args[0], MISER_WIDETAG_FOREIGN_POINTER)) {
            return value_error(th, args[0], MISER_FOREIGN_TYPE_POINTER);
        }
        free(address_of(args[0]));
        *result = vm.nil;
        return PRIM_OK;
    case MISER_PRIM_VECTOR_DATA_POINTER:
        return data_pointer(th, args[0], result);
    case MISER_PRIM_FOREIGN_CALL:
        return foreign_call(th, args, result);
    case MISER_PRIM_FOREIGN_CALL_VAR:
        return foreign_call_var(th, args, result);
    case MISER_PRIM_FOREIGN_CALL_STRUCT:
        return foreign_call_struct(th, args, result);
    case MISER_PRIM_FFI_INFO:
        return ffi_info(th, result);
    case MISER_PRIM_FOREIGN_LAST_ERROR:
        return foreign_last_error(th, args[0], result);
    case MISER_PRIM_FOREIGN_CALLBACK:
#ifdef MISER_NO_FFI
        if (!is_function(args[0])) {
            return prim_type_error(th, args[0], MISER_CLASS_FUNCTION);
        }
        *result = vm.nil;
        return PRIM_OK;
#else
        return make_callback(th, args[0], args[1], result);
#endif
    default:
        return prim_type_error(th, make_fixnum(prim), MISER_CLASS_FIXNUM);
    }
}
