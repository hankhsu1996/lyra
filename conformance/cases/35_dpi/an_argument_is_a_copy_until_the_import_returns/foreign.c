/* An input is read through a pointer to volatile, so that the second read is
   made again after the exported function wrote the actual. */
#include <stddef.h>
#include <svdpi.h>

/* The exported subroutines called from here, declared as the design
   exports them (LRM 35.5.6, Annex H). */
extern int get_x(void);
extern void set_x(int v);
extern void set_element(int i, int v);
extern void set_low_word(int v);
extern int hold(int n);

void write_then_ask(int* o, int* actual_during) {
  *o = 99;
  *actual_during = get_x();
}

void change_both(int* io, int* first, int* second) {
  *first = *io;
  *io = 1;
  set_x(50);
  *second = *io;
  *io = 8;
}

void clear_where_asked(int* io, int asked) {
  set_x(50);
  if (asked) {
    *io = 0;
  }
}

void read_array_twice(const int* a, int* before_it, int* after_it) {
  const volatile int* element = &a[1];
  *before_it = *element;
  set_element(1, 500);
  *after_it = *element;
}

void read_vector_twice(const svLogicVecVal* v, int* before_it, int* after_it) {
  const volatile svLogicVecVal* word = v;
  *before_it = (int)word->aval;
  set_low_word(5);
  *after_it = (int)word->aval;
}

static int element_1(const svOpenArrayHandle a) {
  const int* element = (const int*)svGetArrElemPtr1(a, 1);
  return element == NULL ? -1 : *element;
}

void read_open_array_twice(
    const svOpenArrayHandle a, int* before_it, int* after_it) {
  *before_it = element_1(a);
  set_element(1, 500);
  *after_it = element_1(a);
}

void write_then_read(svBitVecVal* o, const svBitVecVal* i, svBitVecVal* seen) {
  o[0] = 0xFFFF0000U;
  o[1] = 0xFFFF0000U;
  seen[0] = i[0];
  seen[1] = i[1];
}

int restore(int* io) {
  volatile int* value = io;
  const int given = *value;
  *value = given + 5;
  *value = given;
  return given;
}

void pulse(svBit* b) {
  volatile svBit* value = b;
  *value = sv_1;
  *value = sv_0;
}

void raise(svBit* b) {
  *b = sv_1;
}

int write_then_wait(int* o) {
  *o = 5;
  return hold(10);
}
