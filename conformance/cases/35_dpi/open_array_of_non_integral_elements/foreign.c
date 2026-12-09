/* Each entry reaches the elements through their addresses, which an element
   whose C representation is its individual value's has (LRM Annex H.12.4),
   and weights each by its C position, so an element in another place changes
   the answer. */
#include <stdlib.h>
#include <string.h>
#include <svdpi.h>

typedef struct {
  int x;
  double y;
  const char* tag;
} point_t;

/* The whole array at once, as one C array of the actual's size. */
double sum_weighted(const svOpenArrayHandle h) {
  const double* r = (const double*)svGetArrayPtr(h);
  const int n = svSize(h, 1);
  if (r == 0 || svSizeOfArray(h) != n * (int)sizeof(double)) {
    return -1.0;
  }
  double total = 0.0;
  for (int i = 0; i < n; i++) {
    total += (i + 1) * r[i];
  }
  return total;
}

void halve(const svOpenArrayHandle h) {
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    float* f = (float*)svGetArrElemPtr1(h, i);
    *f = (*f * 0.5F) - ((float)(i - svLow(h, 1)) * 0.5F);
  }
}

int lengths(const svOpenArrayHandle h) {
  int total = 0;
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    const char* const* s = (const char* const*)svGetArrElemPtr1(h, i);
    total += (i - svLow(h, 1) + 1) * (int)strlen(*s);
  }
  return total;
}

void label(const svOpenArrayHandle h) {
  static const char* const kLabels[] = {"l0", "l1", "l2"};
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    const char** s = (const char**)svGetArrElemPtr1(h, i);
    *s = kLabels[i - svLow(h, 1)];
  }
}

void shift(const svOpenArrayHandle h) {
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    point_t* p = (point_t*)svGetArrElemPtr1(h, i);
    p->x += 1;
    p->y += 0.5;
    p->tag = strcmp(p->tag, "p") == 0 ? "p!" : "q!";
  }
}

int sum_x(const svOpenArrayHandle h) {
  int total = 0;
  int weight = 1;
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    for (int j = svLow(h, 2); j <= svHigh(h, 2); j++) {
      const point_t* p = (const point_t*)svGetArrElemPtr2(h, i, j);
      total += weight * p->x;
      weight++;
    }
  }
  return total;
}

int count_handles(const svOpenArrayHandle h, void* h0) {
  int same = 0;
  for (int i = svLow(h, 1); i <= svHigh(h, 1); i++) {
    void* const* handle = (void* const*)svGetArrElemPtr1(h, i);
    same += *handle == h0 ? 1 : 0;
  }
  return same;
}

void* a_handle(void) {
  int* cell = malloc(sizeof *cell);
  *cell = 7;
  return cell;
}

void free_handle(void* cell) {
  free(cell);
}
