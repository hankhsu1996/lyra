/* The foreign side of the imports whose defaults the design gives (LRM
   35.4). */
#include <svdpi.h>

int32_t twice(int32_t x) {
  return 2 * x;
}

int32_t package_twice(int32_t x) {
  return 2 * x;
}

int32_t add(int32_t a, int32_t b) {
  return a + b;
}

int32_t size_plus(const svOpenArrayHandle a, int32_t n) {
  return svSize(a, 1) + n;
}

void fill(int32_t* x) {
  *x = 77;
}
