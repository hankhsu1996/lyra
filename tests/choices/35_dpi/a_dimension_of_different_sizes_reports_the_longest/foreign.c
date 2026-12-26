/* The range of dimension 2, and how many elements a walk over it finds. */
#include <stddef.h>
#include <svdpi.h>

int32_t describe(
    const svOpenArrayHandle h, int32_t* low, int32_t* high, int32_t* found) {
  *low = svLow(h, 2);
  *high = svHigh(h, 2);
  *found = 0;
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = *low; j <= *high; j++) {
      if (svGetArrElemPtr2(h, i, j) != NULL) *found += 1;
    }
  }
  return svSize(h, 2);
}
