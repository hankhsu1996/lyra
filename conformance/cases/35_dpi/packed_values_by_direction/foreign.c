/* Each import checks the bits that arrived and answers with others. The design
   reads the number of the first check that failed. */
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

static void put_known(svLogicVecVal* d, uint32_t value) {
  d->aval = value;
  d->bval = 0;
}

void pass_integer(const svLogicVecVal* i, svLogicVecVal* o, svLogicVecVal* io) {
  check(1, svGetBitselLogic(i, 0) == sv_z);
  check(2, svGetBitselLogic(i, 1) == sv_0);
  check(3, svGetBitselLogic(i, 2) == sv_x);
  check(4, svGetBitselLogic(i, 3) == sv_1);
  check(5, io->aval == 0xFFFFFFFFU && io->bval == 0);
  put_known(o, 0);
  svPutBitselLogic(o, 0, sv_1);
  svPutBitselLogic(o, 2, sv_x);
  svPutBitselLogic(o, 3, sv_z);
  svPutBitselLogic(io, 31, sv_0);
}

void pass_time(const svLogicVecVal* i, svLogicVecVal* o, svLogicVecVal* io) {
  check(6, i[0].aval == 0x80000002U && i[1].aval == 1);
  check(7, i[0].bval == 0 && i[1].bval == 0);
  check(8, io[0].aval == 4 && io[1].aval == 3);
  put_known(&o[0], 3);
  put_known(&o[1], 0xFFFFFFFFU);
  put_known(&io[1], 7);
}

void pass_number(const svLogicVecVal* i, svLogicVecVal* o, svLogicVecVal* io) {
  check(9, i->aval == 70000 && io->aval == 70000);
  put_known(o, 70000);
  put_known(io, 0);
}

void pass_wide(const svLogicVecVal* i, svLogicVecVal* o, svLogicVecVal* io) {
  check(10, svGetBitselLogic(i, 0) == sv_x && svGetBitselLogic(i, 1) == sv_z);
  check(11, svGetBitselLogic(i, 39) == sv_x && svGetBitselLogic(i, 38) == sv_0);
  check(12, (i[0].aval & 0xFFFFFFFCU) == 0x12345670U);
  check(13, (i[1].aval & 0x7FU) == 0x25);
  check(14, io[0].aval == 2 && (io[1].aval & 0xFFU) == 1);
  /* The value is 5A_87654321, and the 24 bits past it are x. */
  put_known(&o[0], 0x87654321U);
  o[1].aval = 0xFFFFFF5AU;
  o[1].bval = 0xFFFFFF00U;
  /* The lowest four bits are x and bits 32 to 35 are z. */
  io[0].aval = 0x0000000FU;
  io[0].bval = 0x0000000FU;
  io[1].aval = 0xFFFFFF00U;
  io[1].bval = 0xFFFFFF0FU;
}

void fill_past_the_width(svBitVecVal* o, svBitVecVal* io) {
  check(15, (*io & 0x1FU) == 0x1F);
  *o = 0xFFFFFFE5U;
  *io = 0xFFFFFFEAU;
}

void pass_one_bit(
    const svLogicVecVal* i, svLogicVecVal* o, const svBitVecVal* b,
    const svLogicVecVal* s, svLogicVecVal* t) {
  check(16, svGetBitselLogic(i, 0) == sv_1);
  check(17, svGetBitselBit(b, 0) == sv_1);
  check(18, svGetBitselLogic(s, 0) == sv_z);
  o->aval = 1;
  o->bval = 1;
  put_known(t, 0);
}

static uint32_t byte_at(const svBitVecVal* v, int low) {
  svBitVecVal d = 0;
  svGetPartselBit(&d, v, low, 8);
  return d & 0xFFU;
}

/* Of the dimensions [3:2][0:2][7:0], [3][0] is the highest byte, [2][0] is
   the third from the bottom, and [2][2] is the lowest. */
void pass_dimensions(const svBitVecVal* i, svBitVecVal* o) {
  check(19, byte_at(i, 0) == 0x3C && byte_at(i, 8) == 0);
  check(20, byte_at(i, 16) == 0x77 && byte_at(i, 24) == 0);
  check(21, byte_at(i, 32) == 0 && byte_at(i, 40) == 0xA5);
  *o = 0x123456;
}
