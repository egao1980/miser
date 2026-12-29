/* test.h -- Minimal assertions for the VM's C unit tests. */

#ifndef MISER_TEST_H
#define MISER_TEST_H

#include <stdio.h>

/* Report a failed condition and make the enclosing test return 1. */
#define CHECK(condition)                                                  \
    do {                                                                  \
        if (!(condition)) {                                               \
            fprintf(stderr, "%s:%d: check failed: %s\n", __FILE__,        \
                    __LINE__, #condition);                                \
            return 1;                                                     \
        }                                                                 \
    } while (0)

struct thread;
void test_vm_init(struct thread *th, size_t stack_bytes);
void test_vm_free(struct thread *th);
/* Start Winsock on Windows, which the VM leaves to the socket module. */
void test_start_sockets(void);

#endif
