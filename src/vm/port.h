/* port.h -- Portability assumptions of the Miser VM.
 *
 * Check the VM's assumptions at compile time where ISO C11 permits it.
 * Little-endianness cannot be checked by a constant expression, so
 * os_check_platform checks it at startup.
 */

#ifndef MISER_PORT_H
#define MISER_PORT_H

#include <float.h>
#include <limits.h>
#include <stddef.h>
#include <stdint.h>

_Static_assert(CHAR_BIT == 8, "Miser requires 8-bit bytes");
_Static_assert((sizeof(void *) == 4 || sizeof(void *) == 8) &&
                   sizeof(uintptr_t) == sizeof(void *) && sizeof(size_t) == sizeof(void *) &&
                   sizeof(ptrdiff_t) == sizeof(void *),
               "Miser requires 32-bit or 64-bit pointers and matching address types");
_Static_assert(sizeof(double) == 8 && sizeof(float) == 4,
               "Miser requires 32-bit float and 64-bit double");
_Static_assert(FLT_RADIX == 2 && FLT_MANT_DIG == 24 && FLT_MAX_EXP == 128 &&
                   DBL_MANT_DIG == 53 && DBL_MAX_EXP == 1024,
               "Miser requires IEEE 754 single and double formats");
_Static_assert((-8 >> 1) == -4,
               "Miser requires arithmetic right shift of negative integers");

#endif
