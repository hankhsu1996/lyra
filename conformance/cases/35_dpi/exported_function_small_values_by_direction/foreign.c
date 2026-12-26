/* One driver calls every exported function and answers the number of the first
   check that failed, or 0. */
#include <stddef.h>
#include <svdpi.h>

/* The exported subroutines called from here, declared as the design
   exports them (LRM 35.5.6, Annex H). */
extern char pass_byte(char i, char* o, char* io);
extern unsigned char pass_byte_unsigned(
    unsigned char i, unsigned char* o, unsigned char* io);
extern short pass_shortint(short i, short* o, short* io);
extern unsigned short pass_shortint_unsigned(
    unsigned short i, unsigned short* o, unsigned short* io);
extern int pass_int(int i, int* o, int* io);
extern unsigned int pass_int_unsigned(
    unsigned int i, unsigned int* o, unsigned int* io);
extern long long pass_longint(long long i, long long* o, long long* io);
extern unsigned long long pass_longint_unsigned(
    unsigned long long i, unsigned long long* o, unsigned long long* io);
extern double pass_real(double i, double* o, double* io);
extern float pass_shortreal(float i, float* o, float* io);
extern svBit pass_bit(svBit i, svBit* o, svBit* io);
extern svLogic pass_logic(svLogic i, svLogic* o, svLogic* io);
extern void* pass_chandle(void* i, void** o, void** io);
extern void pass_packed(
    const svLogicVecVal* i, svLogicVecVal* o, svBitVecVal* io);
extern int add_integer_and_time(const svLogicVecVal* i, const svLogicVecVal* t);
extern void overwrite_array(const int* i, int* o, int* io);

/* Answers the number of the first check that failed so far, or 0. */
static int check(int number, int held) {
  static int failed = 0;
  if (!held && failed == 0) {
    failed = number;
  }
  return failed;
}

static void drive_integers(void) {
  char b = 0;
  char b_io = -10;
  check(1, pass_byte(-5, &b, &b_io) == (char)-128);
  check(2, b == (char)-4 && b_io == (char)-8);

  unsigned char ub = 0;
  unsigned char ub_io = 250;
  check(3, pass_byte_unsigned(255, &ub, &ub_io) == 200);
  check(4, ub == 254 && ub_io == 252);

  short s = 0;
  short s_io = -1000;
  check(5, pass_shortint(-500, &s, &s_io) == -32768);
  check(6, s == -499 && s_io == -998);

  unsigned short us = 0;
  unsigned short us_io = 60000;
  check(7, pass_shortint_unsigned(65535, &us, &us_io) == 65535);
  check(8, us == 65534 && us_io == 60002);

  int i = 0;
  int i_io = -100000;
  check(9, pass_int(-50000, &i, &i_io) == -2147483647 - 1);
  check(10, i == -49999 && i_io == -99998);

  unsigned int ui = 0;
  unsigned int ui_io = 4000000000U;
  check(11, pass_int_unsigned(4294967295U, &ui, &ui_io) == 4294967295U);
  check(12, ui == 4294967294U && ui_io == 4000000002U);

  long long l = 0;
  long long l_io = -5000000000LL;
  check(13, pass_longint(-6000000000LL, &l, &l_io) == -9000000000LL);
  check(14, l == -5999999999LL && l_io == -4999999998LL);

  unsigned long long ul = 0;
  unsigned long long ul_io = 0x8000000000000005ULL;
  check(
      15, pass_longint_unsigned(0xFFFFFFFFFFFFFFFFULL, &ul, &ul_io) ==
              0xFFFFFFFFFFFFFFFEULL);
  check(16, ul == 0xFFFFFFFFFFFFFFFEULL && ul_io == 0x8000000000000007ULL);
}

static void drive_the_other_small_types(void) {
  double r = 0;
  double r_io = 0.5;
  check(17, pass_real(1.25, &r, &r_io) == -0.75);
  check(18, r == 2.25 && r_io == 2.5);

  float f = 0;
  float f_io = 0.5F;
  check(19, pass_shortreal(1.25F, &f, &f_io) == -0.75F);
  check(20, f == 2.25F && f_io == 2.5F);

  svBit b = sv_0;
  svBit b_io = sv_1;
  check(21, pass_bit(sv_1, &b, &b_io) == sv_1);
  check(22, b == sv_1 && b_io == sv_0);

  svLogic g = sv_0;
  svLogic g_io = sv_z;
  check(23, pass_logic(sv_x, &g, &g_io) == sv_x);
  check(24, g == sv_x && g_io == sv_1);

  static int cell;
  void* c = NULL;
  void* c_io = &cell;
  check(25, pass_chandle(&cell, &c, &c_io) == &cell);
  check(26, c == &cell && c_io == NULL);
}

/* The bits past a packed value's width are not determined (LRM Annex H.7.7),
   so the ones set here above bit 39 and bit 4 are no part of what is passed. */
static void drive_what_passes_by_reference(void) {
  svLogicVecVal wide[2] = {{0xFFFFFFFFU, 0}, {0xFFFFFF12U, 0xFFFFFF00U}};
  svLogicVecVal next[2] = {{0, 0}, {0, 0}};
  svBitVecVal narrow = 0xFFFFFFE3U;
  pass_packed(wide, next, &narrow);
  check(27, next[0].aval == 0 && next[0].bval == 0);
  check(28, (next[1].aval & 0xFFU) == 0x13 && (next[1].bval & 0xFFU) == 0);
  check(29, (narrow & 0x1FU) == 0x1C);
  check(30, wide[0].aval == 0xFFFFFFFFU && (wide[1].aval & 0xFFU) == 0x12);

  const svLogicVecVal n = {100, 0};
  const svLogicVecVal t[2] = {{20, 0}, {3, 0}};
  check(31, add_integer_and_time(&n, t) == 123);

  int a[3] = {1, 2, 3};
  int o[3] = {0, 0, 0};
  int io[3] = {7, 8, 9};
  overwrite_array(a, o, io);
  check(32, o[0] == 10 && o[1] == 20 && o[2] == 30);
  check(33, io[0] == 7 && io[1] == 8 && io[2] == 16);
  check(34, a[0] == 1 && a[1] == 2 && a[2] == 3);
}

int drive(void) {
  drive_integers();
  drive_the_other_small_types();
  drive_what_passes_by_reference();
  return check(0, 1);
}
