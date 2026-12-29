/* test_main.c -- Runner for the VM's C unit tests.
 *
 * The test program is built from every file in src/vm/ except main.c,
 * plus every file in tests/vm/. Each test file defines test functions
 * returning 0 on success, and tests.def lists them. With the argument
 * "bench", it runs the benchmark in test_vm.c instead, with "child",
 * the child process of test_os.c, and with "mapped", it checks that a
 * saved executable's image maps without copying or, on 64-bit native
 * platforms, relocating. On Windows, with MISER_TEST_COMPARE_ARGUMENTS
 * in the environment, it only checks its own arguments, for test_os.c.
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "test.h"
#include "../../src/vm/miser.h"

void test_vm_init(struct thread *th, size_t stack_bytes)
{
    unsigned i;

    vm_init();
    vm.heap.stress = 0;
#ifdef MISER_JIT
    /* Tests count compilations. */
    vm.jit_callee_threshold = 0;
#endif
    if (thread_init(th, stack_bytes) != 0) {
        abort();
    }
    vm.nil = alloc_object(th, MISER_WIDETAG_SYMBOL, 0);
    for (i = 0; i < MISER_ROOT_COUNT; i++) {
        vm.roots[i] = vm.nil;
    }
    for (i = MISER_SYMBOL_NAME; i < MISER_SYMBOL_FIXED_WORDS; i++) {
        obj(vm.nil)[i] = vm.nil;
    }
    vm.t = vm.roots[MISER_ROOT_T] = alloc_object(th, MISER_WIDETAG_SYMBOL, 0);
    obj(vm.t)[MISER_SYMBOL_VALUE] = vm.t;
    th->acc = th->fn = vm.nil;
}

void test_vm_free(struct thread *th)
{
    if (th) {
        thread_free(th);
    }
    vm_free();
}

static int test_platform(void)
{
    CHECK(os_check_platform() == 0);
    return 0;
}

#define TEST(name) int name(void);
#include "tests.def"
#undef TEST

int run_benchmarks(void);
int os_test_child(int argc, char **argv);
int os_test_arguments(int argc, char **argv);

static const struct {
    const char *name;
    int (*run)(void);
} TESTS[] = {
    {"platform", test_platform},
#define TEST(name) {#name, name},
#include "tests.def"
#undef TEST
};

int main(int argc, char **argv)
{
    size_t i;
    int failures = 0;
    int count = (int)(sizeof TESTS / sizeof TESTS[0]);

    argv = os_arguments(&argc, argv);
#ifdef _WIN32
    {
        char *compare = os_getenv("MISER_TEST_COMPARE_ARGUMENTS");

        if (compare) {
            free(compare);
            return os_test_arguments(argc, argv);
        }
    }
#endif
    if (argc > 1 && strcmp(argv[1], "bench") == 0) {
        return run_benchmarks();
    }
    if (argc > 1 && strcmp(argv[1], "child") == 0) {
        return os_test_child(argc, argv);
    }
    if (argc > 1 && strcmp(argv[1], "mapped") == 0) {
        uint64_t start;
        long fd;

        CHECK(argc == 3);
        vm_init();
        fd = os_open(argv[2], MISER_OPEN_INPUT);
        CHECK(fd >= 0 && image_embedded(fd, &start));
        CHECK(image_load(fd, argv[2], start) == 0);
        CHECK(!vm.image.copied);
#ifdef __APPLE__
        CHECK(vm.image.preferred_base == MISER_MACOS_IMAGE_BASE);
#else
        CHECK(vm.image.preferred_base == MISER_IMAGE_BASE);
#endif
#ifndef __EMSCRIPTEN__
        CHECK(sizeof(void *) < 8 || vm.image.relocations == 0);
#endif
        vm_free();
        return 0;
    }
#ifdef MISER_JIT
    /* Native cases check entry counts. Only the benchmark above should
     * inherit the caller's choice of execution mode. */
    CHECK(os_setenv("MISER_JIT", NULL) == 0);
#endif
    for (i = 0; i < sizeof TESTS / sizeof TESTS[0]; i++) {
        int result = TESTS[i].run();

        printf("%-40s %s\n", TESTS[i].name, result ? "FAIL" : "ok");
        fflush(stdout);
        failures += result != 0;
    }
    printf("%d of %d tests failed\n", failures, count);
    return failures != 0;
}
