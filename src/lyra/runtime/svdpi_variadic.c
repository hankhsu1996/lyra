/*
 * The open-array entries of Annex H.12.3 that take any number of indices, as
 * C declares and reads a variable argument list. An array has as many indices
 * as it has unpacked dimensions (H.12.2), so each reads that many and hands
 * them to the runtime, which does the rest.
 */

#include <stdarg.h>
#include <stdlib.h>

#include "svdpi.h"

/* What the runtime is handed: the address of the element the `count` indices
 * at `indices` name, and the canonical groups of one in each state domain,
 * how many of them written to `groups`. Each answers null where the element
 * does not exist so. Declared here because no header can serve both sides:
 * the runtime's own C++ spells a declaration in a form C cannot read. The
 * runtime's definition is the same prototype, spelled again there. */
void* LyraSvElementAddress(svOpenArrayHandle h, const int* indices, int count);
svBitVecVal* LyraSvBitElement(
    svOpenArrayHandle h, const int* indices, int count, int* groups);
svLogicVecVal* LyraSvLogicElement(
    svOpenArrayHandle h, const int* indices, int count, int* groups);

/* The indices of an element of `h`, the first `first` and the rest read from
 * `rest`, one per unpacked dimension; the caller frees them. Null where they
 * could not be kept. */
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
  void* address = indices == NULL
                      ? NULL
                      : LyraSvElementAddress(h, indices, svDimensions(h));
  free(indices);
  return address;
}

/* The canonical groups of the element of `h` the indices name, in each state
 * domain, how many of them written to `groups`. */
static svBitVecVal* BitElement(
    const svOpenArrayHandle h, int first, va_list rest, int* groups) {
  int* indices = Indices(h, first, rest);
  *groups = 0;
  svBitVecVal* element =
      indices == NULL ? NULL
                      : LyraSvBitElement(h, indices, svDimensions(h), groups);
  free(indices);
  return element;
}

static svLogicVecVal* LogicElement(
    const svOpenArrayHandle h, int first, va_list rest, int* groups) {
  int* indices = Indices(h, first, rest);
  *groups = 0;
  svLogicVecVal* element =
      indices == NULL ? NULL
                      : LyraSvLogicElement(h, indices, svDimensions(h), groups);
  free(indices);
  return element;
}

/* An element that does not exist leaves the destination untouched, the same
 * non-answer the addressing entries give as a null. */
void svGetBitArrElemVecVal(
    svBitVecVal* d, const svOpenArrayHandle s, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int groups = 0;
  const svBitVecVal* element = BitElement(s, indx1, ap, &groups);
  va_end(ap);
  for (int i = 0; d != NULL && i < groups; ++i) {
    d[i] = element[i];
  }
}

void svGetLogicArrElemVecVal(
    svLogicVecVal* d, const svOpenArrayHandle s, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int groups = 0;
  const svLogicVecVal* element = LogicElement(s, indx1, ap, &groups);
  va_end(ap);
  for (int i = 0; d != NULL && i < groups; ++i) {
    d[i] = element[i];
  }
}

void svPutBitArrElemVecVal(
    const svOpenArrayHandle d, const svBitVecVal* s, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int groups = 0;
  svBitVecVal* element = BitElement(d, indx1, ap, &groups);
  va_end(ap);
  for (int i = 0; s != NULL && i < groups; ++i) {
    element[i] = s[i];
  }
}

void svPutLogicArrElemVecVal(
    const svOpenArrayHandle d, const svLogicVecVal* s, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int groups = 0;
  svLogicVecVal* element = LogicElement(d, indx1, ap, &groups);
  va_end(ap);
  for (int i = 0; s != NULL && i < groups; ++i) {
    element[i] = s[i];
  }
}

/* A one-bit element's `svBit` / `svLogic` scalar is the select of its bit 0
 * (Annex H.10.1.1, H.11.5). */
svBit svGetBitArrElem(const svOpenArrayHandle s, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int groups = 0;
  const svBitVecVal* element = BitElement(s, indx1, ap, &groups);
  va_end(ap);
  return groups == 0 ? 0 : svGetBitselBit(element, 0);
}

svLogic svGetLogicArrElem(const svOpenArrayHandle s, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int groups = 0;
  const svLogicVecVal* element = LogicElement(s, indx1, ap, &groups);
  va_end(ap);
  return groups == 0 ? 0 : svGetBitselLogic(element, 0);
}

void svPutBitArrElem(const svOpenArrayHandle d, svBit value, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int groups = 0;
  svBitVecVal* element = BitElement(d, indx1, ap, &groups);
  va_end(ap);
  if (groups != 0) {
    svPutBitselBit(element, 0, value);
  }
}

void svPutLogicArrElem(
    const svOpenArrayHandle d, svLogic value, int indx1, ...) {
  va_list ap;
  va_start(ap, indx1);
  int groups = 0;
  svLogicVecVal* element = LogicElement(d, indx1, ap, &groups);
  va_end(ap);
  if (groups != 0) {
    svPutBitselLogic(element, 0, value);
  }
}
