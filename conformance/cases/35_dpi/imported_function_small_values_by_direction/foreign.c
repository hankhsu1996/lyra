/* Each import checks the values that arrived and answers with others. The
   design reads the number of the first check that failed. */
#include <stddef.h>
#include <string.h>
#include <svdpi.h>

/* Answers the number of the first check that failed so far, or 0. */
static int check(int number, int held) {
  static int failed = 0;
  if (!held && failed == 0) {
    failed = number;
  }
  return failed;
}

int first_failure(void) {
  return check(0, 1);
}

char pass_byte(char i, char* o, char* io) {
  check(1, i == (char)-5);
  check(2, *io == (char)-100);
  *o = -128;
  *io = 99;
  return -7;
}

unsigned char pass_byte_unsigned(
    unsigned char i, unsigned char* o, unsigned char* io) {
  check(3, i == 255);
  check(4, *io == 200);
  *o = 129;
  *io = 201;
  return 254;
}

short pass_shortint(short i, short* o, short* io) {
  check(5, i == -300);
  check(6, *io == -30000);
  *o = -32768;
  *io = 30001;
  return -301;
}

unsigned short pass_shortint_unsigned(
    unsigned short i, unsigned short* o, unsigned short* io) {
  check(7, i == 65535);
  check(8, *io == 60000);
  *o = 32769;
  *io = 60001;
  return 65534;
}

int pass_int(int i, int* o, int* io) {
  check(9, i == -100000);
  check(10, *io == -70000);
  *o = 123456789;
  *io = 70001;
  return -100001;
}

unsigned int pass_int_unsigned(
    unsigned int i, unsigned int* o, unsigned int* io) {
  check(11, i == 4294967295U);
  check(12, *io == 4000000000U);
  *o = 2147483649U;
  *io = 4000000001U;
  return 4294967294U;
}

long long pass_longint(long long i, long long* o, long long* io) {
  check(13, i == -5000000000LL);
  check(14, *io == 0x0123456789ABCDEFLL);
  *o = 6000000000LL;
  *io = 0x7EDCBA9876543210LL;
  return -5000000001LL;
}

unsigned long long pass_longint_unsigned(
    unsigned long long i, unsigned long long* o, unsigned long long* io) {
  check(15, i == 0xFFFFFFFFFFFFFFFFULL);
  check(16, *io == 0x8000000000000005ULL);
  *o = 0x8000000000000001ULL;
  *io = 0x8000000000000006ULL;
  return 0xFFFFFFFFFFFFFFFEULL;
}

double pass_real(double i, double* o, double* io) {
  check(17, i == -1.25);
  check(18, *io == 2.5);
  *o = 1.0e100;
  *io = 3.5;
  return -1.5;
}

float pass_shortreal(float i, float* o, float* io) {
  check(19, i == -1.25F);
  check(20, *io == 2.5F);
  *o = 1024.125F;
  *io = 3.5F;
  return -1.5F;
}

svBit pass_bit(svBit i, svBit* o, svBit* io) {
  check(21, i == sv_1);
  check(22, *io == sv_0);
  *o = sv_1;
  *io = sv_1;
  return sv_1;
}

svLogic pass_logic(svLogic i, svLogic* o, svLogic* io) {
  check(23, i == sv_x);
  check(24, *io == sv_z);
  *o = sv_x;
  *io = sv_0;
  return sv_z;
}

static int* cell(int n) {
  static int cells[4];
  return &cells[n];
}

void* pass_chandle(void* i, void** o, void** io) {
  check(25, i == NULL);
  check(26, *io == NULL);
  *o = cell(2);
  *io = cell(3);
  return cell(1);
}

/* The cells in the order given, one decimal digit each. */
int which_cells(void* a, void* b, void* c) {
  void* const given[3] = {a, b, c};
  int answer = 0;
  for (int k = 0; k < 3; ++k) {
    int digit = 0;
    for (int n = 1; n < 4; ++n) {
      if (given[k] == cell(n)) {
        digit = n;
      }
    }
    answer = (answer * 10) + digit;
  }
  return answer;
}

long long sum_mixed(
    char a, double b, short c, float d, int e, long long f, svBit g, svLogic h,
    const char* s, int j, int k) {
  return (signed char)a + (long long)b + c + (long long)d + e + f + g + h +
         (long long)strlen(s) + j + k;
}
