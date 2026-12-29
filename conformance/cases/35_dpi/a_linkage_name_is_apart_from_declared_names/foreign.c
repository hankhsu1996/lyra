/* One C function a linkage name, each adding a number of its own. */
#include <svdpi.h>

/* The exported subroutines called from here, by the names their exports give
   (LRM 35.7). */
extern int plus_forty(int x);
extern int always(int x);
extern int tally(void);
extern int export_and_variable(int x);
extern int export_and_function(int x);
extern int operator(int x);

typedef struct {
  int a;
  int b;
} pair_t;

int import_and_variable(int x) {
  return x + 500;
}

int import_and_function(int x) {
  return x + 600;
}

int pair_sum(const pair_t* p) {
  return p->a + p->b;
}

int delete(int x) {
  return x + 700;
}

int call_the_package_exports(int x) {
  return (export_and_variable(x) * 1000) + export_and_function(x);
}

int call_the_reserved_export(int x) {
  return operator(x);
}

int shared_name(int x) {
  return x + 1;
}

int Widget(int x) {
  return x + 2;
}

int Other(int x) {
  return x + 3;
}

int under__1_(int x) {
  return x + 10;
}

int CaseName(int x) {
  return x + 20;
}

int casename(int x) {
  return x + 30;
}

int swap_a(int x) {
  return x + 100;
}

int swap_b(int x) {
  return x + 200;
}

int begin(int x) {
  return x + 11;
}

int module(int x) {
  return x + 21;
}

int plain_name(int x) {
  return x + 400;
}

int scale(int value, int factor) {
  return value * factor;
}

int next_ticket(void) {
  static int ticket = 0;
  ticket += 1;
  return ticket;
}

/* A static variable of an exported function is one variable for the callers on
   both sides, so these two calls are the first two. */
int call_the_exports(int x) {
  if (tally() != 1 || tally() != 2) {
    return -1;
  }
  return (plus_forty(x) * 1000) + always(x);
}
