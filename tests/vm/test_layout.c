/* test_layout.c -- Checks of the headers generated from src/layout.lisp. */

#include "test.h"
#include "../../src/vm/layout.h"
#include "../../src/vm/opcodes.h"

int test_layout_constants(void)
{
    CHECK((MISER_UNBOUND_MARKER & MISER_LOWTAG_MASK) == MISER_IMMEDIATE_LOWTAG);
    return 0;
}

#define CHECK_LENGTH(name, number, format, length)                        \
    CHECK(length == 1 + widths(format));

static int widths(const char *format)
{
    int total = 0;

    for (; *format; format++) {
        switch (*format) {
        case 'R': case 'K': case 'N': case 'p': total += 2; break;
        case 'J': total += 4; break;
        default: total += 1; break;
        }
    }
    return total;
}

int test_layout_opcodes(void)
{
    MISER_OPCODE_LIST(CHECK_LENGTH)
    CHECK(MISER_OP_COUNT <= 256);
    return 0;
}
