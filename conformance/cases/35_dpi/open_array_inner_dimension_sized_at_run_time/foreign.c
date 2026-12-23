/* Each entry asks the handle for every dimension's range (LRM Annex H.12.2),
   so none assumes a size of its own, and reaches an element, held as the C
   type of an individual value, through its address (Annex H.7.3, H.12.4). */
#include <svdpi.h>

/* The two dimensions' sizes, the outer one in the hundreds. */
int shape_of(const svOpenArrayHandle h) {
  return (svSize(h, 1) * 100) + svSize(h, 2);
}

void doubled(const svOpenArrayHandle h) {
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = svLow(h, 2); j <= svHigh(h, 2); j++) {
      signed char* element = (signed char*)svGetArrElemPtr2(h, i, j);
      *element = (signed char)(*element * 2);
    }
  }
}

void numbered(const svOpenArrayHandle h) {
  int number = 1;
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = svLow(h, 2); j <= svHigh(h, 2); j++) {
      *(int*)svGetArrElemPtr2(h, i, j) = number;
      number++;
    }
  }
}

/* The outer dimension's range in the thousands and hundreds, the inner one's
   size, and the element at the outer dimension's left bound in the ten
   thousands. */
int sized_shape_of(const svOpenArrayHandle h) {
  const signed char* first =
      (const signed char*)svGetArrElemPtr2(h, svLeft(h, 1), svLow(h, 2));
  return (*first * 10000) + (svLeft(h, 1) * 1000) + (svRight(h, 1) * 100) +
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
