/* Imports of an interface, each called on whichever instance a virtual
   interface holds. */
#include <svdpi.h>

/* The exported subroutines called from here, declared as the design
   exports them (LRM 35.5.6, Annex H). */
extern int own_base(void);
extern int nap(int n);

int add(int a, int b) {
  return a + b;
}

const char* where_am_i(void) {
  return svGetNameFromScope(svGetScope());
}

/* Both the argument and the export's answer reach the result, so neither can
   be missing from it. */
int ask_with(int a) {
  return (a * 100) + own_base();
}

void fill(int* o) {
  *o = 77;
}

int wait_and_ask(int n, int* answer) {
  if (nap(n) != 0) {
    return 1;
  }
  *answer = own_base();
  return 0;
}

int wait_by_default(int n, int* answer) {
  return wait_and_ask(n, answer);
}
