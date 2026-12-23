/* The two elements of an array read as canonical groups, compared, and written
   back in each other's place (LRM Annex H.12.5). */
#include <svdpi.h>

/* The groups past an element's own, which a copy leaves alone. */
#define UNTOUCHED 0xA5A5A5A5U

/* Exchanges the elements, each `count` groups, where they hold `first` and
   `second` in the low `mask` bits of their last group. */
static int exchanged(
    const svOpenArrayHandle a, int count, svBitVecVal mask,
    const svBitVecVal* first, const svBitVecVal* second) {
  svBitVecVal held[2][3] = {
      {UNTOUCHED, UNTOUCHED, UNTOUCHED}, {UNTOUCHED, UNTOUCHED, UNTOUCHED}};
  svGetBitArrElem1VecVal(held[0], a, 0);
  svGetBitArrElem1VecVal(held[1], a, 1);
  for (int g = 0; g < count; g++) {
    const svBitVecVal known = g == count - 1 ? mask : 0xFFFFFFFFU;
    if (((held[0][g] ^ first[g]) & known) != 0 ||
        ((held[1][g] ^ second[g]) & known) != 0) {
      return 0;
    }
  }
  if (held[0][count] != UNTOUCHED || held[1][count] != UNTOUCHED ||
      svGetBitArrElem1(a, 0) != (first[0] & 1U)) {
    return 0;
  }
  /* The bits above the element's width are undetermined (LRM Annex H.7.7), so
     setting them changes no element. */
  held[0][count - 1] |= ~mask;
  held[1][count - 1] |= ~mask;
  svPutBitArrElem1VecVal(a, held[1], 0);
  svPutBitArrElemVecVal(a, held[0], 1);
  return 1;
}

/* Bit 0 of the second element set on its own, the bits above it kept. */
static int then_set_bit_0(const svOpenArrayHandle a, int done) {
  svPutBitArrElem1(a, sv_1, 1);
  return done;
}

int byte_groups(const svOpenArrayHandle a) {
  const svBitVecVal first = 0x12U;
  const svBitVecVal second = 0xFEU;
  return then_set_bit_0(a, exchanged(a, 1, 0xFFU, &first, &second));
}

int short_groups(const svOpenArrayHandle a) {
  const svBitVecVal first = 0x1234U;
  const svBitVecVal second = 0xFFFEU;
  return then_set_bit_0(a, exchanged(a, 1, 0xFFFFU, &first, &second));
}

int int_groups(const svOpenArrayHandle a) {
  const svBitVecVal first = 0x12345678U;
  const svBitVecVal second = 0xFFFFFFFEU;
  return then_set_bit_0(a, exchanged(a, 1, 0xFFFFFFFFU, &first, &second));
}

int long_groups(const svOpenArrayHandle a) {
  const svBitVecVal first[2] = {0x9ABCDEF0U, 0x12345678U};
  const svBitVecVal second[2] = {0xFFFFFFFEU, 0xFFFFFFFFU};
  return then_set_bit_0(a, exchanged(a, 2, 0xFFFFFFFFU, first, second));
}

int enum_groups(const svOpenArrayHandle a) {
  const svBitVecVal first = 3U;
  const svBitVecVal second = 6U;
  return exchanged(a, 1, 0xFFU, &first, &second);
}

/* An svBit is 0 or 1 whatever the group it was copied from held above bit 0. */
int bit_groups(const svOpenArrayHandle a) {
  const svBitVecVal first = 1U;
  const svBitVecVal second = 0U;
  const svBit* scalars = (const svBit*)svGetArrayPtr(a);
  return exchanged(a, 1, 1U, &first, &second) && scalars[0] == sv_0 &&
         scalars[1] == sv_1;
}

/* Four scalars holding 0, 1, z and x, reversed. */
int logic_groups(const svOpenArrayHandle a) {
  svLogicVecVal held[4];
  for (int i = 0; i < 4; i++) {
    svGetLogicArrElem1VecVal(&held[i], a, i);
    if ((held[i].aval & 1U) != (i % 2 == 1 ? 1U : 0U) ||
        (held[i].bval & 1U) != (i >= 2 ? 1U : 0U)) {
      return 0;
    }
  }
  for (int i = 0; i < 4; i++) {
    svPutLogicArrElem1VecVal(a, &held[3 - i], i);
  }
  return 1;
}
