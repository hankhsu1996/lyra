/* A pure function reads nothing outside its arguments and writes nothing at
   all -- no file, no environment, no persistent data (LRM 35.5.2). Both
   arguments reach the answer, and they reach it in different decimal places,
   so exchanging them changes it. A wide input arrives as its canonical
   chunks, the lowest 32 bits first (Annex H.7.7). */
#include <svdpi.h>

int32_t blend(int32_t a, int32_t b) {
  return (a * 100) + b;
}

int32_t low_word(const svBitVecVal* v) {
  return (int32_t)v[0];
}
