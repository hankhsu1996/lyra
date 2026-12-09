/* Each array arrives as a C array whose element 0 is the formal's element at
   the lowest index (LRM Annex H.7.3), and each entry weights an element by its
   C position, so an array arriving in another order changes the answer. */
#include <string.h>
#include <svdpi.h>

int weigh(const int* a) {
  int total = 0;
  for (int i = 0; i < 4; i++) {
    total += (i + 1) * a[i];
  }
  return total;
}

void scale(double m[2][3]) {
  for (int i = 0; i < 2; i++) {
    for (int j = 0; j < 3; j++) {
      m[i][j] *= (double)(j + 1);
    }
  }
}

void count_up(char* d) {
  for (int i = 0; i < 4; i++) {
    d[i] = (char)i;
  }
}

int total_length(const char** words) {
  int total = 0;
  for (int i = 0; i < 3; i++) {
    total += (i + 1) * (int)strlen(words[i]);
  }
  return total;
}

void name_all(const char** words) {
  words[0] = "first";
  words[1] = "second";
}

/* Each element is two canonical words, the lower 32 bits first (Annex H.7.7);
   the first is decremented and the second inverted across its 40 bits. */
void flip(svBitVecVal p[2][SV_PACKED_DATA_NELEMS(40)]) {
  p[0][0] -= 1U;
  p[1][0] = ~p[1][0];
  p[1][1] = ~p[1][1] & 0xFFU;
}
