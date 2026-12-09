/* Each entry asks the handle for every dimension's range (LRM Annex H.12.2),
   so none assumes a size of its own. */
#include <svdpi.h>

/* The two dimensions' sizes, the outer one in the hundreds. */
int shape_of(const svOpenArrayHandle h) {
  return (svSize(h, 1) * 100) + svSize(h, 2);
}

void doubled(const svOpenArrayHandle h) {
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = svLow(h, 2); j <= svHigh(h, 2); j++) {
      svBitVecVal element = 0;
      svGetBitArrElem2VecVal(&element, h, i, j);
      const svBitVecVal twice = (element * 2U) & 0xFFU;
      svPutBitArrElem2VecVal(h, &twice, i, j);
    }
  }
}

void numbered(const svOpenArrayHandle h) {
  svBitVecVal number = 1;
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = svLow(h, 2); j <= svHigh(h, 2); j++) {
      svPutBitArrElem2VecVal(h, &number, i, j);
      number++;
    }
  }
}

/* The outer dimension's range in the thousands and hundreds, the inner one's
   size, and the element at the outer dimension's left bound in the ten
   thousands. */
int sized_shape_of(const svOpenArrayHandle h) {
  svBitVecVal first = 0;
  svGetBitArrElem2VecVal(&first, h, svLeft(h, 1), svLow(h, 2));
  return (int)(first * 10000U) + (svLeft(h, 1) * 1000) + (svRight(h, 1) * 100) +
         svSize(h, 2);
}

void sized_doubled(const svOpenArrayHandle h) {
  doubled(h);
}

double weighted(const svOpenArrayHandle h) {
  double total = 0.0;
  int weight = 1;
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = svLow(h, 2); j <= svHigh(h, 2); j++) {
      total += weight * *(const double*)svGetArrElemPtr2(h, i, j);
      weight++;
    }
  }
  return total;
}
