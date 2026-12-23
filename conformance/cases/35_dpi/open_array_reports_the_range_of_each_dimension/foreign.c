/* Every entry reads what a dimension is through the query functions alone, and
   walks it from its low bound to its high one (LRM Annex H.12.2). */
#include <svdpi.h>

/* The six facts of one dimension, then how many indices lie from its low bound
   to its high one. */
static void describe(const svOpenArrayHandle h, int d, int* facts) {
  facts[0] = svLeft(h, d);
  facts[1] = svRight(h, d);
  facts[2] = svLow(h, d);
  facts[3] = svHigh(h, d);
  facts[4] = svIncrement(h, d);
  facts[5] = svSize(h, d);
  facts[6] = 0;
  for (int i = svLow(h, d); i <= svHigh(h, d); i++) {
    facts[6]++;
  }
}

void describe_line(const svOpenArrayHandle h, int d, int* facts) {
  describe(h, d, facts);
}

void describe_rows(const svOpenArrayHandle h, int d, int* facts) {
  describe(h, d, facts);
}

void describe_vectors(const svOpenArrayHandle h, int d, int* facts) {
  describe(h, d, facts);
}

void describe_pairs(const svOpenArrayHandle h, int d, int* facts) {
  describe(h, d, facts);
}

/* Each element counts as its value weighted by its index. */
int weigh(const svOpenArrayHandle h) {
  int total = 0;
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    total += i * *(const int*)svGetArrElemPtr1(h, i);
  }
  return total;
}

void advance(const svOpenArrayHandle h) {
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    int* element = (int*)svGetArrElemPtr1(h, i);
    *element = (*element * 2) + i;
  }
}

void number(const svOpenArrayHandle h) {
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    *(int*)svGetArrElemPtr1(h, i) = 50 + i;
  }
}

void advance_rows(const svOpenArrayHandle h) {
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = svLow(h, 2); j <= svHigh(h, 2); j++) {
      int* element = (int*)svGetArrElemPtr2(h, i, j);
      *element = (*element * 2) + (i * 10) + j;
    }
  }
}

void advance_pairs(const svOpenArrayHandle h) {
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = svLow(h, 2); j <= svHigh(h, 2); j++) {
      int* element = (int*)svGetArrElemPtr2(h, i, j);
      *element = (*element * 2) + (i * 10) + j;
    }
  }
}
