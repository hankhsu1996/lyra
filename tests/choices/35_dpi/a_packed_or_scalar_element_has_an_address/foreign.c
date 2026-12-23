/* Each entry takes the array as a C array of the type an individual value of
   its element crosses as (LRM Annex H.7.4, H.7.7), and exchanges its two
   elements. */
#include <svdpi.h>

#define ENTRY(name, type)                                             \
  int name(const svOpenArrayHandle a) {                               \
    type* elements = (type*)svGetArrayPtr(a);                         \
    if (elements == 0 || svSizeOfArray(a) != 2 * (int)sizeof(type) || \
        svGetArrElemPtr1(a, 1) != (void*)(elements + 1)) {            \
      return 0;                                                       \
    }                                                                 \
    const type first = elements[0];                                   \
    elements[0] = elements[1];                                        \
    elements[1] = first;                                              \
    return 1;                                                         \
  }

ENTRY(bits, svBit)
ENTRY(logics, svLogic)
ENTRY(switches, svBit)
ENTRY(narrow, svBitVecVal)
ENTRY(digits, svLogicVecVal)
ENTRY(integers, svLogicVecVal)
ENTRY(any_width, svBitVecVal)
