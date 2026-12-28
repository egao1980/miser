/* main.c -- Entry point of the Miser VM.
 *
 *   miser-vm [--control-stack-size MEGABYTES] WORLD [ARGUMENT...]
 *   miser-vm --relayout PROFILE OUTPUT WORLD
 *   PROGRAM [ARGUMENT...]
 *
 * The bare VM loads the world WORLD, a file that holds an image, and calls
 * its initial function. A WORLD that names no file and has no extension
 * stands for WORLD.mir. A program, such as the miser executable, is the VM
 * with an image in its own file. It loads that image and leaves every
 * argument to the program. The main thread's control stack is the
 * size that the world records, or the VM's default, unless the bare
 * VM's option says otherwise. With --relayout, the VM saves WORLD to
 * OUTPUT without running it, placing the objects used by the session
 * recorded in PROFILE first. When the program calls RUN-WORLD, the VM
 * unloads the world and runs the one it names. MISER_JIT=0 starts the VM
 * in the interpreter. Environment variables debug the collector:
 * MISER_GC_STRESS collects at every allocation, and
 * MISER_GC_THRESHOLD=N whenever N bytes have been allocated, both filling
 * the memory they free with garbage; MISER_GC_VERIFY checks the write
 * barrier at each collection, and that OBJECT-REF and its kin stay within
 * their object; MISER_GC_VERBOSE prints a line about each collection;
 * MISER_GC_YOUNG=N lets N young collections share the allocation between
 * two of the whole heap, and 0 turns them off.
 */

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>

#include "miser.h"

/* The version that --version prints, which the build defines from
 * MISER_VERSION, as the world's LISP-IMPLEMENTATION-VERSION is; without it,
 * this is a development build. */
#ifndef MISER_VERSION
#define MISER_VERSION "dev"
#endif

#define DEFAULT_STACK_BYTES ((size_t)(sizeof(void *) == 4 ? 16 : 224) * 1024 * 1024)
#define USAGE "usage: miser-vm [--control-stack-size MEGABYTES] WORLD [ARGUMENT...]\n" \
              "       miser-vm --relayout PROFILE OUTPUT WORLD\n"

static struct thread main_thread;

/* Ctrl-C: the main thread takes an interrupt at its next safepoint, and
 * learns that Ctrl-C caused it. */
static void interrupt(void)
{
    atomic_fetch_or(&main_thread.pending, PENDING_INTERRUPT | PENDING_CTRL_C);
}

static void free_arguments(char **argv, int argc)
{
    int i;

    for (i = 0; argv && i < argc; i++) {
        free(argv[i]);
    }
    free(argv);
}

/* The megabytes that the text s gives, or 0 if not a valid stack size. */
static size_t megabytes(const char *s)
{
    unsigned long n;
    char *end;

    if (*s < '0' || *s > '9') {
        return 0;
    }
    errno = 0;
    n = strtoul(s, &end, 10);
    return errno == 0 && *end == 0 && valid_stack_size(n) ? (size_t)n : 0;
}

int main(int argc, char **argv)
{
    const char *problem = os_check_platform();
    char *self = 0, *path = 0, **owned = 0;
    const char *profile = 0, *output = 0;
    uint64_t start = 0;
    size_t stack_bytes = 0;
    long file = -1;
    int i = 1, status;

    if (problem) {
        fprintf(stderr, "miser: %s\n", problem);
        return 1;
    }
    argv = os_arguments(&argc, argv);
    if (os_executable_path(&self) == 0) {
        file = os_open(self, MISER_OPEN_INPUT);
        if (!image_embedded(file, &start) && file >= 0) {
            os_close(file);
            file = -1;
        }
    }
    if (file >= 0) {
        path = self;
        self = 0;
    } else {
        for (; i < argc && strncmp(argv[i], "--", 2) == 0; i++) {
            if (strcmp(argv[i], "--version") == 0) {
                puts("miser " MISER_VERSION);
                return 0;
            }
            if (strcmp(argv[i], "--relayout") == 0 && i + 2 < argc) {
                profile = argv[++i];
                output = argv[++i];
                continue;
            }
            if (strcmp(argv[i], "--control-stack-size") != 0 || i + 1 == argc ||
                megabytes(argv[i + 1]) == 0) {
                fputs(USAGE, stderr);
                return 1;
            }
            stack_bytes = megabytes(argv[++i]) * 1024 * 1024;
        }
        if (i == argc) {
            fputs(USAGE, stderr);
            return 1;
        }
        path = image_world_name(argv[i++]);
        file = path ? os_open(path, MISER_OPEN_INPUT) : -1;
        if (output && file >= 0) {
            char why[256];

            /* --relayout walks the objects, which may not be relocated,
             * and so are checked first. */
            if (!image_check(file, 0, why, sizeof why)) {
                fprintf(stderr, "miser: %s: %s\n", path, why);
                return 1;
            }
        }
    }
    free(self);
    for (;;) {
        if (file < 0) {
            char why[256];

            os_error_message(file, why, sizeof why);
            fprintf(stderr, "miser: %s: %s\n", path ? path : "", why);
            return 1;
        }
        vm_init();
        vm.argc = argc;
        vm.argv = argv;
        vm.first_argument = i;
        status = image_load(file, path, start);
        free(path);
        if (status != 0) {
            return 1;
        }
        if (output) {
            long code;

            if (image_read_profile(profile) != 0) {
                return 1;
            }
            code = image_save(output, vm.roots[MISER_ROOT_INITIAL_FUNCTION], 0,
                              vm.image.control_stack_bytes / (1024 * 1024));
            if (code != 0) {
                char why[256];

                os_error_message(code, why, sizeof why);
                fprintf(stderr, "miser: %s: %s\n", output, why);
            }
            return code != 0;
        }
        if (!stack_bytes) {
            stack_bytes = vm.image.control_stack_bytes ? vm.image.control_stack_bytes
                                                       : DEFAULT_STACK_BYTES;
        }
        memset(&main_thread, 0, sizeof main_thread);
        if (thread_init(&main_thread, stack_bytes) != 0) {
            fputs("miser: cannot reserve the stacks\n", stderr);
            return 1;
        }
        os_catch_interrupts(interrupt);
        status = vm_call(&main_thread, vm.roots[MISER_ROOT_INITIAL_FUNCTION], 0, 0);
        if (status != VM_RUN_WORLD) {
            return status == VM_RETURNED ? 0 : status;
        }
        /* RUN-WORLD: nothing of the old world is left on the C stack. */
        thread_free(&main_thread);
        vm_free();
        free_arguments(owned, argc);
        owned = argv = next_world.argv;
        argc = next_world.argc;
        path = next_world.path;
        stack_bytes = next_world.control_stack_bytes;
        file = next_world.fd;
        memset(&next_world, 0, sizeof next_world);
        i = 2;
        start = 0;
    }
}
