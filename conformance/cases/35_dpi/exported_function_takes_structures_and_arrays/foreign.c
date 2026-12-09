/* The caller's side of each export: it lays the structure and the arrays out
   as C does (LRM Annex H.7.3, H.7.8), allocates every argument passed by
   reference (H.8.5) and reads what an output or inout one holds once the call
   returns. */
#include <string.h>
#include <svdpi.h>

typedef struct {
  char b;
  int i;
  double r;
  svBitVecVal wide[SV_PACKED_DATA_NELEMS(40)];
  const char* name;
} item_t;

extern int weigh_item(const item_t* t);
extern void fill_item(int seed, item_t* t);
extern void grow_item(item_t* t);
extern int weigh_ints(const int* a);
extern void scale_reals(double* r);
extern void name_all(const char** s);

int drive(void) {
  int verdict = 0;

  const item_t given = {1, 2, 3.0, {7U, 5U}, "abc"};
  if (weigh_item(&given) == 1 + (2 * 2) + (3 * 3) + (4 * 5) + (5 * 3))
    verdict |= 1 << 0;

  item_t filled = {0, 0, 0.0, {0U, 0U}, ""};
  fill_item(4, &filled);
  if (filled.b == 4 && filled.i == 40 && filled.r == 4.25 &&
      filled.wide[0] == 8U && (filled.wide[1] & 0xFFU) == 4U &&
      strcmp(filled.name, "filled") == 0)
    verdict |= 1 << 1;

  item_t grown = {1, 2, 1.5, {0xFFFFFFFFU, 1U}, "x"};
  grow_item(&grown);
  if (grown.b == 2 && grown.i == 3 && grown.r == 3.0 && grown.wide[0] == 0U &&
      (grown.wide[1] & 0xFFU) == 2U && strcmp(grown.name, "x+") == 0)
    verdict |= 1 << 2;

  const int ints[3] = {1, 2, 3};
  if (weigh_ints(ints) == 1 + (2 * 2) + (3 * 3)) verdict |= 1 << 3;

  double reals[2] = {1.0, 1.0};
  scale_reals(reals);
  if (reals[0] == 2.0 && reals[1] == 3.0) verdict |= 1 << 4;

  const char* names[2] = {"", ""};
  name_all(names);
  if (strcmp(names[0], "zero") == 0 && strcmp(names[1], "one") == 0)
    verdict |= 1 << 5;

  return verdict;
}
