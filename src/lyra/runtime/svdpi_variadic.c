/*
 * The open-array entries of Annex H.12.3 that take any number of indices, as
 * C declares and reads a variable argument list. An array has as many indices
 * as it has unpacked dimensions (H.12.2), so each reads that many and hands
 * them to the runtime, which does the rest.
 */

#include <stdarg.h>
#include <stdlib.h>

#include "svdpi.h"

/* What each entry hands its `count` indices to. Declared here because no
 * header can serve both sides: the runtime's own C++ spells a declaration in a
 * form C cannot read. The runtime's definition is the same prototype, spelled
 * again there. */
void* LyraSvElementAddress(svOpenArrayHandle h, const int* indices, int count);
void LyraSvGetBitVecVal(
    svOpenArrayHandle s, const int* indices, int count, svBitVecVal* d);
void LyraSvGetLogicVecVal(
    svOpenArrayHandle s, const int* indices, int count, svLogicVecVal* d);
void LyraSvPutBitVecVal(
    svOpenArrayHandle d, const int* indices, int count, const svBitVecVal* s);
void LyraSvPutLogicVecVal(
    svOpenArrayHandle d, const int* indices, int count, const svLogicVecVal* s);
svBit LyraSvGetBit(svOpenArrayHandle s, const int* indices, int count);
svLogic LyraSvGetLogic(svOpenArrayHandle s, const int* indices, int count);
void LyraSvPutBit(
    svOpenArrayHandle d, const int* indices, int count, svBit value);
void LyraSvPutLogic(
    svOpenArrayHandle d, const int* indices, int count, svLogic value);

/* The indices of an element of `h`, the first `first` and the rest read from
 * `rest`, one per unpacked dimension; the caller frees them. Null where they
 * could not be kept, which then names no element. */
static int* Indices(const svOpenArrayHandle h, int first, va_list rest) {
  const int count = svDimensions(h);
  int* indices = malloc(sizeof(int) * (size_t)(count > 0 ? count : 1));
  if (indices == NULL) {
    return NULL;
  }
  indices[0] = first;
  for (int d = 1; d < count; ++d) {
    indices[d] = va_arg(rest, int);
  }
  return indices;
}

void* svGetArrElemPtr(const svOpenArrayHandle h, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int* indices = Indices(h, indx1, ap);
  va_end(ap);
  void* address = NULL;
  if (indices != NULL) {
    address = LyraSvElementAddress(h, indices, svDimensions(h));
  }
  free(indices);
  return address;
}

void svGetBitArrElemVecVal(
    svBitVecVal* d, const svOpenArrayHandle s, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int* indices = Indices(s, indx1, ap);
  va_end(ap);
  if (indices != NULL) {
    LyraSvGetBitVecVal(s, indices, svDimensions(s), d);
  }
  free(indices);
}

void svGetLogicArrElemVecVal(
    svLogicVecVal* d, const svOpenArrayHandle s, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int* indices = Indices(s, indx1, ap);
  va_end(ap);
  if (indices != NULL) {
    LyraSvGetLogicVecVal(s, indices, svDimensions(s), d);
  }
  free(indices);
}

void svPutBitArrElemVecVal(
    const svOpenArrayHandle d, const svBitVecVal* s, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int* indices = Indices(d, indx1, ap);
  va_end(ap);
  if (indices != NULL) {
    LyraSvPutBitVecVal(d, indices, svDimensions(d), s);
  }
  free(indices);
}

void svPutLogicArrElemVecVal(
    const svOpenArrayHandle d, const svLogicVecVal* s, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int* indices = Indices(d, indx1, ap);
  va_end(ap);
  if (indices != NULL) {
    LyraSvPutLogicVecVal(d, indices, svDimensions(d), s);
  }
  free(indices);
}

svBit svGetBitArrElem(const svOpenArrayHandle s, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int* indices = Indices(s, indx1, ap);
  va_end(ap);
  svBit value = 0;
  if (indices != NULL) {
    value = LyraSvGetBit(s, indices, svDimensions(s));
  }
  free(indices);
  return value;
}

svLogic svGetLogicArrElem(const svOpenArrayHandle s, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int* indices = Indices(s, indx1, ap);
  va_end(ap);
  svLogic value = 0;
  if (indices != NULL) {
    value = LyraSvGetLogic(s, indices, svDimensions(s));
  }
  free(indices);
  return value;
}

void svPutBitArrElem(const svOpenArrayHandle d, svBit value, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int* indices = Indices(d, indx1, ap);
  va_end(ap);
  if (indices != NULL) {
    LyraSvPutBit(d, indices, svDimensions(d), value);
  }
  free(indices);
}

void svPutLogicArrElem(
    const svOpenArrayHandle d, svLogic value, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int* indices = Indices(d, indx1, ap);
  va_end(ap);
  if (indices != NULL) {
    LyraSvPutLogic(d, indices, svDimensions(d), value);
  }
  free(indices);
}
