/* One entry for each element type a formal has, all asking one question. */
#include <svdpi.h>

int32_t count_vector(const svOpenArrayHandle h) {
  return svDimensions(h);
}

int32_t count_vectors(const svOpenArrayHandle h) {
  return svDimensions(h);
}

int32_t count_one_bit_vectors(const svOpenArrayHandle h) {
  return svDimensions(h);
}

int32_t count_structures(const svOpenArrayHandle h) {
  return svDimensions(h);
}

int32_t count_ints(const svOpenArrayHandle h) {
  return svDimensions(h);
}

int32_t count_bytes(const svOpenArrayHandle h) {
  return svDimensions(h);
}

int32_t count_scalars(const svOpenArrayHandle h) {
  return svDimensions(h);
}

int32_t count_scalar_rows(const svOpenArrayHandle h) {
  return svDimensions(h);
}

int32_t count_reals(const svOpenArrayHandle h) {
  return svDimensions(h);
}
