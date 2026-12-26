/* Each import reads its arguments as C arrays and structures declared by hand,
   so the C compiler's own layout is what the design's has to match. The design
   reads the number of the first check that failed. */
#include <stddef.h>
#include <stdio.h>
#include <string.h>
#include <svdpi.h>

typedef struct {
  int a;
  svBitVecVal b[64][SV_PACKED_DATA_NELEMS(6 * 8)];
  int c;
} triple_t;

typedef struct {
  char b;
  double r;
  short s[3];
  long long l;
  char e;
} item_t;

typedef struct {
  const char* t[2];
  int n;
  const char* s;
} texts_t;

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

int first_failure(void) {
  return check(0, 1);
}

/* The range [2:1] puts row 1 first. */
void read_rows(const short two[2][3], const char three[2][2][3]) {
  for (int i = 0; i < 2; ++i) {
    for (int j = 0; j < 3; ++j) {
      check(1, two[i][j] == ((i + 1) * 10) + j);
    }
    for (int j = 0; j < 2; ++j) {
      for (int k = 0; k < 3; ++k) {
        check(2, three[i][j][k] == (i * 64) + (j * 16) + k);
      }
    }
  }
}

void fill_ranges(int* down, int* around_zero, int* one) {
  for (int k = 0; k < 4; ++k) {
    down[k] = 100 + k;
  }
  for (int k = 0; k < 3; ++k) {
    around_zero[k] = 200 + k;
  }
  one[0] = 300;
}

void pass_scalars(const svLogic* v, const svBit* b, svLogic* w) {
  check(3, v[0] == sv_0 && v[1] == sv_1 && v[2] == sv_z && v[3] == sv_x);
  check(4, b[0] == sv_1 && b[1] == sv_0);
  w[0] = sv_x;
  w[1] = sv_z;
  w[2] = sv_1;
  w[3] = sv_0;
}

void pass_packed_elements(const svBitVecVal v[2][2], svLogicVecVal w[3][1]) {
  check(5, v[0][0] == 0x11112222U && (v[0][1] & 0x1FU) == 0x0A);
  check(6, v[1][0] == 0x33334444U && (v[1][1] & 0x1FU) == 0x15);
  check(7, svGetBitselLogic(w[1], 0) == sv_z);
  check(8, svGetBitselLogic(w[1], 1) == sv_0);
  check(9, svGetBitselLogic(w[1], 2) == sv_x);
  check(10, svGetBitselLogic(w[1], 3) == sv_1);
  svPutBitselLogic(w[2], 3, sv_z);
}

void pass_triple(triple_t* t) {
  check(11, t->a == 11 && t->c == -13);
  for (int k = 0; k < 64; ++k) {
    check(12, t->b[k][0] == (0x04030200U | (uint32_t)(k + 2)));
    check(13, (t->b[k][1] & 0xFFFFU) == 0x0605);
  }
  t->a = 12;
  t->c = -14;
  svPutPartselBit(t->b[0], 0xEE, 0, 8);
  svPutPartselBit(t->b[63], 0xDD, 40, 8);
}

void pass_items(item_t* r) {
  for (int i = 0; i < 2; ++i) {
    check(14, r[i].b == 1 + i && r[i].r == 0.5 + i);
    check(15, r[i].s[0] == i * 100 && r[i].s[2] == (i * 100) + 2);
    check(16, r[i].l == 0x0123456789ABCDE0LL + i && r[i].e == 5 + i);
  }
  r[1].r = 7.25;
  r[1].s[2] = 1234;
  r[0].e = 77;
}

void pass_texts(const texts_t* i, texts_t* o) {
  static char number_buffer[32];
  check(17, is(i->t[0], "t0") && is(i->t[1], "") && is(i->s, "deep"));
  snprintf(number_buffer, sizeof number_buffer, "out %d", i->n);
  o->t[0] = "u0";
  o->t[1] = "u1";
  o->n = i->n;
  o->s = number_buffer;
}

void pass_text_array(const char** i, const char** o, const char** io) {
  static char text_buffers[3][16];
  check(18, is(i[1], "one") && is(i[2], "two") && is(io[0], "zero"));
  for (int k = 0; k < 3; ++k) {
    snprintf(text_buffers[k], sizeof text_buffers[k], "%.10s.", i[k]);
    o[k] = text_buffers[k];
  }
  io[2] = "replaced";
}

/* The address of an element is of its pointer (LRM Annex H.8.10.1). */
void pass_open_texts(const svOpenArrayHandle i, const svOpenArrayHandle io) {
  const char** fifth = (const char**)svGetArrElemPtr1(i, 5);
  const char** seventh = (const char**)svGetArrElemPtr1(i, 7);
  const char** sixth = (const char**)svGetArrElemPtr1(io, 6);
  if (fifth == NULL || seventh == NULL || sixth == NULL) {
    check(19, 0);
    return;
  }
  check(20, is(*fifth, "five") && is(*seventh, "seven") && is(*sixth, "b"));
  *sixth = "six again";
}
