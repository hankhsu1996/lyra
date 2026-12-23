/* An open array reaches this side as a handle whose range is the actual's
   (LRM Annex H.7.6, H.12.2), so neither entry assumes a size of its own. */
#include <svdpi.h>

/* Each element of the actual doubled where it lies, a byte being held as a C
   char (LRM Annex H.7.3, H.7.4, H.12.4). */
void doubled(const svOpenArrayHandle h) {
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    signed char* element = (signed char*)svGetArrElemPtr1(h, i);
    *element = (signed char)(*element * 2);
  }
}

/* Each element of each row doubled where it lies, the rows' count and each
   row's width both asked of the handle. */
void rows_doubled(const svOpenArrayHandle h) {
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = svLow(h, 2); j <= svHigh(h, 2); j++) {
      signed char* element = (signed char*)svGetArrElemPtr2(h, i, j);
      *element = (signed char)(*element * 2);
    }
  }
}

/* Each element of an output actual written with its position counted from 1,
   whatever the actual held before. */
void numbered(const svOpenArrayHandle h) {
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    *(signed char*)svGetArrElemPtr1(h, i) = (signed char)(i - svLow(h, 1) + 1);
  }
}
