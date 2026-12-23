/* Each element is reached as a value of the C type Table H.1 gives its type,
   through the address of the whole array and through its own (LRM Annex
   H.12.4). A byte is read as signed char, since C leaves the sign of char to
   the compiler. */
#include <svdpi.h>

/* One entry per C type: `a` is read as one C array, `halves` and `counted`
   element by element. Answers 1 where every address is the one a C array of
   that type has, and writes nothing where one is not. */
#define ENTRY(name, type)                                                    \
  int name(                                                                  \
      const svOpenArrayHandle a, const svOpenArrayHandle halves,             \
      const svOpenArrayHandle counted) {                                     \
    const type* from = (const type*)svGetArrayPtr(a);                        \
    type* half = (type*)svGetArrayPtr(halves);                               \
    type* count = (type*)svGetArrayPtr(counted);                             \
    const int size = svSize(a, 1);                                           \
    if (from == 0 || half == 0 || count == 0 ||                              \
        svSizeOfArray(a) != size * (int)sizeof(type)) {                      \
      return 0;                                                              \
    }                                                                        \
    for (int i = 0; i < size; i++) {                                         \
      type* h = (type*)svGetArrElemPtr1(halves, svLow(halves, 1) + i);       \
      type* c = (type*)svGetArrElemPtr1(counted, svLow(counted, 1) + i);     \
      if (h != half + i || c != count + i ||                                 \
          svGetArrElemPtr1(a, svLow(a, 1) + i) != (const void*)(from + i)) { \
        return 0;                                                            \
      }                                                                      \
      *h = (type)(from[i] / 2);                                              \
      *c = (type)(*c + (type)(i + 1));                                       \
    }                                                                        \
    return 1;                                                                \
  }

ENTRY(bytes, signed char)
ENTRY(unsigned_bytes, unsigned char)
ENTRY(shorts, short int)
ENTRY(unsigned_shorts, unsigned short int)
ENTRY(ints, int)
ENTRY(unsigned_ints, unsigned int)
ENTRY(longs, long long)
ENTRY(unsigned_longs, unsigned long long)
ENTRY(int_enums, int)
ENTRY(byte_enums, unsigned char)

int sum_of(const svOpenArrayHandle a) {
  int total = 0;
  for (int i = 0; i < svSize(a, 1); i++) {
    const int* element = (const int*)svGetArrElemPtr1(a, svLow(a, 1) + i);
    if (element == 0) {
      return -1;
    }
    total += *element;
  }
  return total;
}

/* Two dimensions lie as a C array of C arrays, so an element's address is
   the one its two positions give it. */
int widened(const svOpenArrayHandle m, const svOpenArrayHandle w) {
  const short int* expected = (const short int*)svGetArrayPtr(m);
  if (expected == 0) {
    return 0;
  }
  for (int i = 0; i < svSize(m, 1); i++) {
    for (int j = 0; j < svSize(m, 2); j++) {
      const short int* from = (const short int*)svGetArrElemPtr2(
          m, svLow(m, 1) + i, svLow(m, 2) + j);
      long long* to =
          (long long*)svGetArrElemPtr2(w, svLow(w, 1) + i, svLow(w, 2) + j);
      if (from != expected || to == 0) {
        return 0;
      }
      *to = *from;
      expected++;
    }
  }
  return 1;
}
