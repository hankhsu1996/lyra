/* The structure as the user writes it in C (LRM Annex H.10.2), each member in
   the C type of its SV member (Annex H.7.8, Table H.1, H.10.3). */
#include <stdlib.h>
#include <string.h>
#include <svdpi.h>

typedef struct {
  int a;
  char c;
} inner_t;

typedef struct {
  char b;
  svBit flag;
  short s;
  svLogic mark;
  int i;
  long long l;
  double r;
  float f;
  svBitVecVal wide[SV_PACKED_DATA_NELEMS(48)];
  svLogicVecVal nibble[SV_PACKED_DATA_NELEMS(4)];
  int row[3];
  inner_t inner;
  const char* name;
  void* h;
} record_t;

/* A chandle to memory this side owns, holding a value no other cell does. */
void* a_handle(void) {
  int* cell = malloc(sizeof *cell);
  *cell = 42;
  return cell;
}

void free_handle(void* cell) {
  free(cell);
}

/* One bit per member, in declaration order, set where it differs from what
   the SV side assigned. */
int misread(const record_t* r) {
  int mask = 0;
  if (r->b != -3) mask |= 1 << 0;
  if (r->flag != 1) mask |= 1 << 1;
  if (r->s != -300) mask |= 1 << 2;
  if (r->mark != sv_x) mask |= 1 << 3;
  if (r->i != 70000) mask |= 1 << 4;
  if (r->l != 0x100000001LL) mask |= 1 << 5;
  if (r->r != 2.5) mask |= 1 << 6;
  if (r->f != 0.25F) mask |= 1 << 7;
  if (r->wide[0] != 0x56789ABCU || (r->wide[1] & 0xFFFFU) != 0x1234U)
    mask |= 1 << 8;
  if ((r->nibble[0].aval & 0xFU) != 0x9U || (r->nibble[0].bval & 0xFU) != 0x4U)
    mask |= 1 << 9;
  if (r->row[0] != 1 || r->row[1] != 2 || r->row[2] != 3) mask |= 1 << 10;
  if (r->inner.a != 9 || r->inner.c != 4) mask |= 1 << 11;
  if (r->name == 0 || strcmp(r->name, "abc") != 0) mask |= 1 << 12;
  if (r->h == 0 || *(const int*)r->h != 42) mask |= 1 << 13;
  return mask;
}

/* Every member changed from what it held, so a member left behind or written
   to the wrong place shows. */
void advance(record_t* r) {
  int first = r->row[0];
  r->b += 1;
  r->flag = 0;
  r->s += 1;
  r->mark = sv_0;
  r->i += 1;
  r->l += 1;
  r->r *= 2.0;
  r->f *= 2.0F;
  r->wide[0] += 1U;
  r->nibble[0].aval = 0xBU;
  r->nibble[0].bval = 0x2U;
  r->row[0] = r->row[2];
  r->row[2] = first;
  r->inner.a += 1;
  r->inner.c += 1;
  r->name = "abcd";
}

/* Every member written whatever the actual held, since an output's value on
   entry is not the actual's (LRM 35.5.2). */
void make(int seed, record_t* r) {
  r->b = (char)seed;
  r->flag = 1;
  r->s = (short)(seed * 10);
  r->mark = sv_z;
  r->i = seed * 100;
  r->l = seed * 1000LL;
  r->r = seed + 0.5;
  r->f = (float)seed / 10.0F;
  r->wide[0] = (svBitVecVal)seed;
  r->wide[1] = (svBitVecVal)seed;
  r->nibble[0].aval = 0xDU;
  r->nibble[0].bval = 0x8U;
  r->row[0] = seed;
  r->row[1] = seed + 1;
  r->row[2] = seed + 2;
  r->inner.a = seed * 3;
  r->inner.c = (char)(seed + 1);
  r->name = "made";
  r->h = 0;
}
