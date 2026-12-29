/* os_common.c -- Parts of the OS interface that are portable ISO C. */

#include <stdlib.h>
#include <string.h>

#include "os.h"

const char *os_check_platform(void)
{
    uint64_t word = UINT64_C(0x0102030405060708);
    unsigned char bytes[sizeof word];

    memcpy(bytes, &word, sizeof word);
    if (bytes[0] != 0x08) {
        return "Miser requires a little-endian platform";
    }
    return 0;
}

_Noreturn void os_exit(int code)
{
    exit(code);
}

int64_t os_unix_time(void)
{
    int64_t us = os_unix_time_microseconds();

    return us >= 0 || us % 1000000 == 0 ? us / 1000000 : us / 1000000 - 1;
}

int os_add_string(char ***list, size_t *n, size_t *capacity, char *s)
{
    if (!s) {
        return -1;
    }
    if (*n == *capacity) {
        size_t next = 2 * *capacity + 16;
        char **grown = realloc(*list, next * sizeof *grown);

        if (!grown) {
            free(s);
            return -1;
        }
        *list = grown;
        *capacity = next;
    }
    (*list)[(*n)++] = s;
    return 0;
}

void os_free_strings(char **strings, size_t n)
{
    while (n > 0) {
        free(strings[--n]);
    }
    free(strings);
}
