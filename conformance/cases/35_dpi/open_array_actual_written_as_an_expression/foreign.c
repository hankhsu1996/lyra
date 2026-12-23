/* Each entry asks the handle for every dimension's range (LRM Annex H.12.2) and
   answers the elements as decimal digits, first element first, below the sizes
   of the dimensions. */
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

/* A letter answers its place in the alphabet. */
int letters_of(const svOpenArrayHandle h) {
  int number = svSize(h, 1);
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    number =
        with_digit(number, *(const signed char*)svGetArrElemPtr1(h, i) - 0x60);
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

int two_rows_of(const svOpenArrayHandle h) {
  return rows_of(h);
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
