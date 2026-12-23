/* One definition per imported name, called from whichever instance's
   declaration a call names (LRM 35.4). */
#include <svdpi.h>

/* The exported subroutine called from here, declared as the design exports
   it (LRM 35.5.6, Annex H). */
int32_t own_mine(void);

int32_t twice(int32_t x) {
  return 2 * x;
}

int32_t twice_of_package(int32_t x) {
  return 2 * x;
}

int32_t add(int32_t a, int32_t b) {
  return a + b;
}

int32_t sum_of(const svOpenArrayHandle a, int32_t n) {
  int32_t total = 0;
  for (int32_t i = 0; i < n; i++) {
    total += *(const int*)svGetArrElemPtr1(a, svLow(a, 1) + i);
  }
  return total;
}

int32_t rows_plus(const svOpenArrayHandle a, int32_t n) {
  return n + svSize(a, 1);
}

/* The size, the left bound, then the elements left to right, a digit each. */
static int32_t shown(const svOpenArrayHandle a) {
  int32_t number = (svSize(a, 1) * 10) + svLeft(a, 1);
  for (int i = 0, at = svLeft(a, 1); i < svSize(a, 1);
       i++, at -= svIncrement(a, 1)) {
    number = (number * 10) + *(const int*)svGetArrElemPtr1(a, at);
  }
  return number;
}

int32_t shown_of_package(const svOpenArrayHandle a) {
  return shown(a);
}

int32_t shown_grown(const svOpenArrayHandle a) {
  return shown(a);
}

int32_t shown_fixed(const svOpenArrayHandle a) {
  return shown(a);
}

int32_t shown_queued(const svOpenArrayHandle a) {
  return shown(a);
}

int32_t shown_written(const svOpenArrayHandle a) {
  return shown(a);
}

/* The array as above, then the argument before it. */
int32_t shown_from(int32_t x, const svOpenArrayHandle a) {
  return (shown(a) * 10) + x;
}

/* The left bound of the dimension the formal sizes, the size of the one under
   it, then the elements left to right. */
int32_t shown_rows(const svOpenArrayHandle a) {
  int32_t number = (svLeft(a, 1) * 10) + svSize(a, 2);
  for (int i = svHigh(a, 1); i >= svLow(a, 1); i--) {
    for (int j = svLow(a, 2); j <= svHigh(a, 2); j++) {
      number = (number * 10) + *(const int*)svGetArrElemPtr2(a, i, j);
    }
  }
  return number;
}

void double_each(const svOpenArrayHandle a) {
  for (int i = svLow(a, 1); i <= svHigh(a, 1); i++) {
    *(int*)svGetArrElemPtr1(a, i) *= 2;
  }
}

void fill(int32_t* x) {
  *x = 77;
}

/* A context import observes its declaring instance, so the export called
   back reads that instance's variable (LRM 35.5.3). Both the argument and the
   export's answer reach the result, so neither can be missing from it. */
int32_t through_export(int32_t x) {
  return (x * 100) + own_mine();
}
