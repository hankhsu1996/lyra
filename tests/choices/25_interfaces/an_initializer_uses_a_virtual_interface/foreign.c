/* Imports of an interface, each called on the instance a virtual interface
   holds. */
#include <svdpi.h>

int add(int a, int b) {
  return a + b;
}

const char* where_am_i(void) {
  return svGetNameFromScope(svGetScope());
}
