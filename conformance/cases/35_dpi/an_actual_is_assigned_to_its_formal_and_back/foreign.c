/* Each import hands back what it received, or hands out a value fixed here, so
   what the design reads is the conversion alone. */
#include <svdpi.h>

typedef struct {
  int a;
  int b;
} random_pair_t;

int same_byte(char v) {
  return (signed char)v;
}

int same_int(int v) {
  return v;
}

double same_real(double v) {
  return v;
}

long long same_wide(const svLogicVecVal* v) {
  return ((long long)(v[1].aval & 0xFFU) << 32) | v[0].aval;
}

int holds_words(const svBitVecVal* v, int w0, int w1, int w2) {
  return v[0] == (svBitVecVal)w0 && v[1] == (svBitVecVal)w1 &&
         (v[2] & 0x3FU) == (svBitVecVal)w2;
}

void give_int(int* o, int v) {
  *o = v;
}

/* The value is 4'bx1z0. */
void give_four_states(svLogicVecVal* o) {
  o->aval = 0;
  o->bval = 0;
  svPutBitselLogic(o, 3, sv_x);
  svPutBitselLogic(o, 2, sv_1);
  svPutBitselLogic(o, 1, sv_z);
}

void give_16_bits(svBitVecVal* o) {
  *o = 0xBEEF;
}

void give_4_bits(svBitVecVal* o) {
  *o = 0x9;
}

void double_int(int* io, int* seen) {
  *seen = *io;
  *io = *io * 2;
}

void clear_byte(char* io, char* seen) {
  *seen = *io;
  *io = -1;
}

void swap_pair(const random_pair_t* i, random_pair_t* o) {
  o->a = i->b;
  o->b = i->a;
}
