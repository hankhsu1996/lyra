/* Each element written with its position counted from 1, whatever the actual
   held before. */
#include <svdpi.h>

void numbered(const svOpenArrayHandle h) {
  int number = 1;
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    *(int*)svGetArrElemPtr1(h, i) = number++;
  }
}

void rows_numbered(const svOpenArrayHandle h) {
  int number = 1;
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = svLow(h, 2); j <= svHigh(h, 2); j++) {
      *(int*)svGetArrElemPtr2(h, i, j) = number++;
    }
  }
}
