/* Each driver answers the number of the first check that failed, or 0. */
#include <stddef.h>
#include <string.h>
#include <svdpi.h>

typedef struct {
  int n;
  const char* s;
} record_t;

/* The exported subroutines called from here, declared as the design
   exports them (LRM 35.5.6, Annex H). */
extern void take_input(const char* s);
extern void give_outputs(const char** a, const char** b, const char** c);
extern void change_inout(const char** s);
extern int length_of_inout(const char** s);
extern const char* numbered(int n);
extern void change_record(const record_t* i, record_t* o, record_t* io);
extern void change_array(const char** i, const char** o, const char** io);
extern int exchange(const char* i, const char** o, const char** io);

/* Answers the number of the first check that failed so far, or 0. */
static int check(int number, int held) {
  static int failed = 0;
  if (!held && failed == 0) {
    failed = number;
  }
  return failed;
}

static int is(const char* got, const char* want) {
  return got != NULL && strcmp(got, want) == 0;
}

static void drive_plain_strings(void) {
  char text[32] = "input text";
  take_input(text);
  check(1, is(text, "input text"));
  strcpy(text, "overwritten");

  const char* a = NULL;
  const char* b = NULL;
  const char* c = NULL;
  give_outputs(&a, &b, &c);
  check(2, is(a, "alpha") && is(b, "beta") && is(c, ""));

  strcpy(text, "start");
  const char* p = text;
  change_inout(&p);
  check(3, is(p, "start-changed"));
  check(4, is(text, "start"));

  strcpy(text, "same");
  p = text;
  check(5, length_of_inout(&p) == 4);
  check(6, is(p, "same"));

  check(7, is(numbered(42), "value 42"));
}

static void drive_aggregates(void) {
  char text[16] = "rec in";
  char other[16] = "rec io";
  record_t i = {1, text};
  record_t o = {0, NULL};
  record_t io = {2, other};
  change_record(&i, &o, &io);
  check(8, i.n == 1 && i.s == text && is(text, "rec in"));
  check(9, o.n == 5 && is(o.s, "rec out"));
  check(10, is(io.s, "rec io!") && is(other, "rec io"));

  char i0[8] = "i0";
  char i1[8] = "i1";
  char io0[8] = "io0";
  char io1[8] = "io1";
  const char* given[2] = {i0, i1};
  const char* out[2] = {NULL, NULL};
  const char* both[2] = {io0, io1};
  change_array(given, out, both);
  check(11, given[0] == i0 && is(i0, "i0"));
  check(12, is(out[0], "o0") && is(out[1], "o1"));
  check(13, is(both[0], "io0") && is(both[1], "new1") && is(io1, "io1"));
}

int drive_functions(void) {
  drive_plain_strings();
  drive_aggregates();
  return check(0, 1);
}

int drive_task(int* first_failed) {
  char text[8] = "io";
  const char* o = NULL;
  const char* p = text;
  check(14, exchange("in", &o, &p) == 0);
  check(15, is(o, "in+") && is(p, "io*") && is(text, "io"));
  *first_failed = check(0, 1);
  return 0;
}
