/* Every element is read through the form for its number of indices and through
   the one taking variable arguments, which have to agree, and written back
   through one of the two in turn (LRM Annex H.12.3 to H.12.6). */
#include <svdpi.h>

/* The bits of a 40-bit value in its second group; those above are
   undetermined (LRM Annex H.7.7). */
#define HIGH_BITS 0xFFU

/* 0 to 1 to z to x to 0. */
static svLogic next_scalar(svLogic value) {
  switch (value) {
    case sv_0:
      return sv_1;
    case sv_1:
      return sv_z;
    case sv_z:
      return sv_x;
    default:
      return sv_0;
  }
}

/* One element of each array, named by the indices given: 1 where both forms
   read it alike. */
#define ELEMENT(count, turn, ...)                                    \
  do {                                                               \
    svBitVecVal bits[2] = {0, 0};                                    \
    svBitVecVal bits_too[2] = {0, 0};                                \
    svLogicVecVal logics[2] = {{0, 0}, {0, 0}};                      \
    svLogicVecVal logics_too[2] = {{0, 0}, {0, 0}};                  \
    svGetBitArrElem##count##VecVal(bits, b, __VA_ARGS__);            \
    svGetBitArrElemVecVal(bits_too, b, __VA_ARGS__);                 \
    svGetLogicArrElem##count##VecVal(logics, l, __VA_ARGS__);        \
    svGetLogicArrElemVecVal(logics_too, l, __VA_ARGS__);             \
    const svBit bit = svGetBitArrElem##count(s, __VA_ARGS__);        \
    const svLogic logic = svGetLogicArrElem##count(t, __VA_ARGS__);  \
    int* number = (int*)svGetArrElemPtr##count(n, __VA_ARGS__);      \
    if (bits[0] != bits_too[0] ||                                    \
        ((bits[1] ^ bits_too[1]) & HIGH_BITS) != 0 ||                \
        logics[0].aval != logics_too[0].aval ||                      \
        logics[0].bval != logics_too[0].bval ||                      \
        ((logics[1].aval ^ logics_too[1].aval) & HIGH_BITS) != 0 ||  \
        ((logics[1].bval ^ logics_too[1].bval) & HIGH_BITS) != 0 ||  \
        bit != svGetBitArrElem(s, __VA_ARGS__) ||                    \
        logic != svGetLogicArrElem(t, __VA_ARGS__) || number == 0 || \
        number != (int*)svGetArrElemPtr(n, __VA_ARGS__)) {           \
      return 0;                                                      \
    }                                                                \
    for (int g = 0; g < 2; g++) {                                    \
      bits[g] = ~bits[g];                                            \
      logics[g].aval ^= ~logics[g].bval;                             \
    }                                                                \
    if ((turn) % 2 == 0) {                                           \
      svPutBitArrElem##count##VecVal(b, bits, __VA_ARGS__);          \
      svPutLogicArrElem##count##VecVal(l, logics, __VA_ARGS__);      \
      svPutBitArrElem##count(s, (svBit)(bit == 0), __VA_ARGS__);     \
      svPutLogicArrElem##count(t, next_scalar(logic), __VA_ARGS__);  \
    } else {                                                         \
      svPutBitArrElemVecVal(b, bits, __VA_ARGS__);                   \
      svPutLogicArrElemVecVal(l, logics, __VA_ARGS__);               \
      svPutBitArrElem(s, (svBit)(bit == 0), __VA_ARGS__);            \
      svPutLogicArrElem(t, next_scalar(logic), __VA_ARGS__);         \
    }                                                                \
    *number += 100;                                                  \
  } while (0)

int one(
    const svOpenArrayHandle b, const svOpenArrayHandle l,
    const svOpenArrayHandle s, const svOpenArrayHandle t,
    const svOpenArrayHandle n) {
  for (int i = 0; i < svSize(b, 1); i++) {
    ELEMENT(1, i, i);
  }
  return 1;
}

int two(
    const svOpenArrayHandle b, const svOpenArrayHandle l,
    const svOpenArrayHandle s, const svOpenArrayHandle t,
    const svOpenArrayHandle n) {
  for (int i = 0; i < svSize(b, 1); i++) {
    for (int j = 0; j < svSize(b, 2); j++) {
      ELEMENT(2, i + j, i, j);
    }
  }
  return 1;
}

int three(
    const svOpenArrayHandle b, const svOpenArrayHandle l,
    const svOpenArrayHandle s, const svOpenArrayHandle t,
    const svOpenArrayHandle n) {
  for (int i = 0; i < svSize(b, 1); i++) {
    for (int j = 0; j < svSize(b, 2); j++) {
      for (int k = 0; k < svSize(b, 3); k++) {
        ELEMENT(3, i + j + k, i, j, k);
      }
    }
  }
  return 1;
}
