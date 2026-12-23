/* Each entry asks the handle for every dimension's range (LRM Annex H.12.2). A
   reading one answers the elements as decimal digits, first element first,
   below the sizes of the dimensions. */
#include <svdpi.h>

static int with_digit(int number, int digit) {
  return (number * 10) + digit;
}

int digits_of(const svOpenArrayHandle h) {
  int number = svSize(h, 1);
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    number = with_digit(number, *(const int*)svGetArrElemPtr1(h, i));
  }
  return number;
}

int rows_of(const svOpenArrayHandle h) {
  int number = with_digit(svSize(h, 1), svSize(h, 2));
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = svLow(h, 2); j <= svHigh(h, 2); j++) {
      number = with_digit(number, *(const int*)svGetArrElemPtr2(h, i, j));
    }
  }
  return number;
}

int pairs_of(const svOpenArrayHandle h) {
  return rows_of(h);
}

typedef struct {
  int x;
  int y;
} point_t;

int points_of(const svOpenArrayHandle h) {
  int number = svSize(h, 1);
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    const point_t* p = (const point_t*)svGetArrElemPtr1(h, i);
    number = with_digit(with_digit(number, p->x), p->y);
  }
  return number;
}

/* The number of elements and the width of one in two digits, then the low word
   of each. */
int vectors_of(const svOpenArrayHandle h) {
  int number = (svSize(h, 1) * 100) + svSize(h, 0);
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    svBitVecVal words[2];
    svGetBitArrElem1VecVal(words, h, i);
    number = with_digit(number, (int)words[0]);
  }
  return number;
}

/* A task answers 0 where no disable ends it (LRM 35.9). */
int tell_digits(const svOpenArrayHandle h, int* told) {
  *told = digits_of(h);
  return 0;
}

void doubled(const svOpenArrayHandle h) {
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    *(int*)svGetArrElemPtr1(h, i) *= 2;
  }
}

void rows_doubled(const svOpenArrayHandle h) {
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = svLow(h, 2); j <= svHigh(h, 2); j++) {
      *(int*)svGetArrElemPtr2(h, i, j) *= 2;
    }
  }
}
