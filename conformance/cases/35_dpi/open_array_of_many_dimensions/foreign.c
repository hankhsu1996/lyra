/* Every element is reached through the access functions taking one index per
   dimension as variable arguments (LRM Annex H.12.3, H.12.5, H.12.6). */
#include <svdpi.h>

/* The dimension count, plus five where every element reads back as the value
   its indices give it. */
int walk(const svOpenArrayHandle h) {
  int matched = 1;
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = svLow(h, 2); j <= svHigh(h, 2); j++) {
      for (int k = svLow(h, 3); k <= svHigh(h, 3); k++) {
        for (int l = svLow(h, 4); l <= svHigh(h, 4); l++) {
          const int expected = (i * 1000) + (j * 100) + (k * 10) + l;
          svBitVecVal element = 0;
          svGetBitArrElemVecVal(&element, h, i, j, k, l);
          if ((int)element != expected) {
            matched = 0;
          }
        }
      }
    }
  }
  return svDimensions(h) + (matched != 0 ? 5 : 0);
}

/* An element with no unknown bit is advanced; one with an unknown bit is left
   as it stands, which only the unknown plane arriving intact decides. */
void bump(const svOpenArrayHandle h) {
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = svLow(h, 2); j <= svHigh(h, 2); j++) {
      for (int k = svLow(h, 3); k <= svHigh(h, 3); k++) {
        for (int l = svLow(h, 4); l <= svHigh(h, 4); l++) {
          svLogicVecVal element = {0, 0};
          svGetLogicArrElemVecVal(&element, h, i, j, k, l);
          if ((element.bval & 0xFFU) == 0) {
            element.aval = (element.aval + 1U) & 0xFFU;
            svPutLogicArrElemVecVal(h, &element, i, j, k, l);
          }
        }
      }
    }
  }
}

int count_set(const svOpenArrayHandle h) {
  int set = 0;
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = svLow(h, 2); j <= svHigh(h, 2); j++) {
      for (int k = svLow(h, 3); k <= svHigh(h, 3); k++) {
        for (int l = svLow(h, 4); l <= svHigh(h, 4); l++) {
          for (int m = svLow(h, 5); m <= svHigh(h, 5); m++) {
            set += (int)svGetBitArrElem(h, i, j, k, l, m);
          }
        }
      }
    }
  }
  return set;
}

void mark(const svOpenArrayHandle h) {
  svPutLogicArrElem(h, sv_1, 0, 0, 0, 0);
  svPutLogicArrElem(h, sv_z, 0, 0, 0, 1);
  svPutLogicArrElem(h, sv_x, 0, 1, 0, 0);
  svPutLogicArrElem(h, sv_0, 0, 1, 0, 1);
}

/* A variable-argument entry serves an array of one dimension as well. */
int first_of(const svOpenArrayHandle h) {
  svBitVecVal first = 0;
  svBitVecVal second = 0;
  svGetBitArrElemVecVal(&first, h, 0);
  svGetBitArrElemVecVal(&second, h, 1);
  return (int)first + (int)second;
}
