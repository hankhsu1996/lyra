/* Each check answers 0, or the number of the first thing that was wrong. No
   element's address is read before it is known not to be NULL. */
#include <string.h>
#include <svdpi.h>

static int is_int(const svOpenArrayHandle h, int i, int j, int expected) {
  const int* at = svGetArrElemPtr2(h, i, j);
  return at != NULL && *at == expected;
}

/* `sizes` holds how many elements each row has. */
int32_t check_rows(const svOpenArrayHandle h, const svOpenArrayHandle sizes) {
  if (svGetArrayPtr(h) != NULL) return 1;
  if (svSizeOfArray(h) != 0) return 2;
  if (svLow(h, 1) != 0 || svSize(h, 1) != svSize(sizes, 1)) return 3;
  for (int i = 0; i < svSize(sizes, 1); i++) {
    const int count = *(const int*)svGetArrElemPtr1(sizes, i);
    for (int j = 0; j < count; j++) {
      if (!is_int(h, i, j, (100 * i) + j + 1)) return 4;
      if (svGetArrElemPtr(h, i, j) != svGetArrElemPtr2(h, i, j)) return 5;
    }
    if (svGetArrElemPtr2(h, i, count) != NULL) return 6;
    if (svGetArrElemPtr2(h, i, -1) != NULL) return 7;
  }
  if (svGetArrElemPtr2(h, svSize(sizes, 1), 0) != NULL) return 8;
  return 0;
}

int32_t check_blocks(const svOpenArrayHandle h) {
  static const int sizes[3][2] = {{1, 3}, {0, 0}, {2, 0}};
  if (svGetArrayPtr(h) != NULL || svSizeOfArray(h) != 0) return 1;
  for (int i = 0; i < 3; i++) {
    for (int j = 0; j < 2; j++) {
      for (int k = 0; k < 4; k++) {
        const int* at = svGetArrElemPtr3(h, i, j, k);
        if (k >= sizes[i][j]) {
          if (at != NULL) return 2;
        } else if (at == NULL || *at != (100 * i) + (10 * j) + k + 1) {
          return 3;
        }
      }
    }
  }
  return 0;
}

/* Declared [2:1], with three elements at index 1 and one at index 2. */
int32_t check_descending(const svOpenArrayHandle h) {
  static const signed char first[3] = {11, 12, 13};
  if (svLeft(h, 1) != 2 || svRight(h, 1) != 1) return 1;
  for (int j = 0; j < 3; j++) {
    const signed char* at = svGetArrElemPtr2(h, 1, j);
    if (at == NULL || *at != first[j]) return 2;
  }
  const signed char* second = svGetArrElemPtr2(h, 2, 0);
  if (second == NULL || *second != 21) return 3;
  if (svGetArrElemPtr2(h, 2, 1) != NULL) return 4;
  if (svGetArrElemPtr2(h, 0, 0) != NULL) return 5;
  return 0;
}

int32_t check_words(const svOpenArrayHandle h) {
  svLogicVecVal word[2];
  svGetLogicArrElem2VecVal(word, h, 0, 0);
  if (word[0].aval != 0x3456789AU || word[0].bval != 0) return 1;
  if ((word[1].aval & 0xFFU) != 0x12U || (word[1].bval & 0xFFU) != 0) return 2;
  svGetLogicArrElem2VecVal(word, h, 1, 0);
  if (word[0].aval != 0xFFFFFFFFU || word[0].bval != 0xFFFFFFFFU) return 3;
  svGetLogicArrElem2VecVal(word, h, 1, 1);
  if (word[0].aval != 1U || word[0].bval != 0) return 4;
  if ((word[1].aval & 0xFFU) != 0xFEU || (word[1].bval & 0xFFU) != 0) return 5;
  return 0;
}

static int is_text(
    const svOpenArrayHandle h, int i, int j, const char* expected) {
  const char* const* at = (const char* const*)svGetArrElemPtr2(h, i, j);
  return at != NULL && *at != NULL && strcmp(*at, expected) == 0;
}

int32_t check_names(const svOpenArrayHandle h) {
  if (!is_text(h, 0, 0, "a")) return 1;
  if (!is_text(h, 0, 1, "bc")) return 2;
  if (!is_text(h, 1, 0, "def")) return 3;
  if (svGetArrElemPtr2(h, 1, 1) != NULL) return 4;
  return 0;
}

void add_to_each(const svOpenArrayHandle h, const svOpenArrayHandle sizes) {
  for (int i = 0; i < svSize(sizes, 1); i++) {
    const int count = *(const int*)svGetArrElemPtr1(sizes, i);
    for (int j = 0; j < count; j++) {
      int* at = svGetArrElemPtr2(h, i, j);
      if (at != NULL) *at += 1000;
    }
  }
}

/* Rows of one size, so every element of a row is where its indices say. */
int32_t check_even(const svOpenArrayHandle h) {
  for (int i = 0; i < 2; i++) {
    for (int j = 0; j < 3; j++) {
      if (!is_int(h, i, j, (3 * i) + j + 1)) return 1;
    }
  }
  if (svGetArrElemPtr2(h, 0, 3) != NULL) return 2;
  const int* whole = svGetArrayPtr(h);
  if (whole == NULL) return svSizeOfArray(h) == 0 ? 0 : 3;
  if (svSizeOfArray(h) != 6 * (int)sizeof(int)) return 4;
  for (int n = 0; n < 6; n++) {
    if (whole[n] != n + 1) return 5;
  }
  return 0;
}
