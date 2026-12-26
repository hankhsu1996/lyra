/* The count and the stored value are the data outside their arguments that the
   imports not declared pure read and write. */
#include <svdpi.h>

/* The exported subroutine called from here, declared as the design exports
   it (LRM 35.5.6, Annex H). */
extern void note(void);

int digits(int a, int b, int c) {
  return (100 * a) + (10 * b) + c;
}

int answer(void) {
  return 42;
}

static int* count(void) {
  static int calls = 0;
  return &calls;
}

int count_up(int tag) {
  *count() += tag;
  return *count();
}

void count_quietly(int tag) {
  *count() += tag;
}

int count_so_far(void) {
  return *count();
}

static int* stored(void) {
  static int value = 0;
  return &value;
}

void store(int v) {
  *stored() = v;
}

int load(void) {
  return *stored();
}

int difference(int a, int b) {
  return a - b;
}

double twice(double v) {
  return v * 2.0;
}

int low_half(const svBitVecVal* v) {
  return (int)(v[0] & 0xFFFFU);
}

int total(char a, short b, long long c) {
  return (signed char)a + b + (int)c;
}

void advance(int* i) {
  *i += 2;
}

void note_twice(void) {
  note();
  note();
}
