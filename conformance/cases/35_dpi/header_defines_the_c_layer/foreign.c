/* The header comes first, so that it needs nothing included before it. */
#include <svdpi.h>

#include <stddef.h>

/* The names the header uses for its own declarations end with it (LRM Annex
   I). */
#if defined(DPI_EXTERN) || defined(DPI_PROTOTYPES) || defined(XXTERN) || \
    defined(EETERN)
#error "the header leaves a macro of its own defined"
#endif
#ifndef VPI_VECVAL
#error "the header does not say it declared s_vpi_vecval"
#endif

/* Answers the number of the first check that failed so far, or 0. */
static int check(int number, int held) {
  static int failed = 0;
  if (!held && failed == 0) {
    failed = number;
  }
  return failed;
}

static void check_values(void) {
  check(1, sv_0 == 0 && sv_1 == 1 && sv_z == 2 && sv_x == 3);
  check(2, _Generic((svScalar)0, unsigned char: 1, default: 0));
  check(3, _Generic((svBit)0, unsigned char: 1, default: 0));
  check(4, _Generic((svLogic)0, unsigned char: 1, default: 0));
  check(5, _Generic((svBitVecVal)0, uint32_t: 1, default: 0));

  struct t_vpi_vecval tagged = {1, 2};
  s_vpi_vecval named = tagged;
  p_vpi_vecval pointed = &named;
  svLogicVecVal element = *pointed;
  check(6, element.aval == 1 && element.bval == 2);
  check(7, sizeof element == 8 && offsetof(s_vpi_vecval, bval) == 4);
  check(8, _Generic(element.aval, uint32_t: 1, default: 0));
  check(9, _Generic(element.bval, uint32_t: 1, default: 0));

  check(10, _Generic((svScope)0, void*: 1, default: 0));
  check(11, _Generic((svOpenArrayHandle)0, void*: 1, default: 0));
}

static void check_macros(void) {
  check(12, SV_PACKED_DATA_NELEMS(1) == 1 && SV_PACKED_DATA_NELEMS(32) == 1);
  check(13, SV_PACKED_DATA_NELEMS(33) == 2 && SV_PACKED_DATA_NELEMS(64) == 2);
  check(14, SV_PACKED_DATA_NELEMS(65) == 3);
  /* 6 | 32 is 38, which takes two elements. */
  check(15, SV_PACKED_DATA_NELEMS(6 | 32) == 2);

  check(16, (uint32_t)SV_MASK(0) == 0 && (uint32_t)SV_MASK(1) == 1);
  check(17, (uint32_t)SV_MASK(4) == 0xFU);
  check(18, (uint32_t)SV_MASK(31) == 0x7FFFFFFFU);

  const uint32_t value = 0xDEADBEEFU;
  int n = 8;
  check(19, SV_GET_UNSIGNED_BITS(value, n) == 0xEFU);
  n = 31;
  check(20, SV_GET_UNSIGNED_BITS(value, n) == 0x5EADBEEFU);
  n = 32;
  check(21, SV_GET_UNSIGNED_BITS(value, n) == value);
  /* The value whose sign is extended has bit n for its sign. */
  const uint32_t negative = 0x108U;
  const uint32_t positive = 0xF5U;
  n = 8;
  check(22, SV_GET_SIGNED_BITS(negative, n) == 0xFFFFFF08U);
  check(23, SV_GET_SIGNED_BITS(positive, n) == 0xF5U);
  n = 32;
  check(24, SV_GET_SIGNED_BITS(value, n) == value);
}

static void check_time(void) {
  struct t_vpi_time tagged = {sv_sim_time, 1, 2, 0.5};
  s_vpi_time named = tagged;
  p_vpi_time pointed = &named;
  svTimeVal time = *pointed;
  check(25, time.type == 2 && time.high == 1 && time.low == 2);
  check(26, time.real == 0.5);
  check(27, _Generic(time.type, int32_t: 1, default: 0));
  check(28, _Generic(time.high, uint32_t: 1, default: 0));
  check(29, _Generic(time.low, uint32_t: 1, default: 0));
  check(30, sv_scaled_real_time == 1 && sv_sim_time == 2);
  check(31, vpiScaledRealTime == 1 && vpiSimTime == 2);
  check(32, vpiSuppressTime == 3);
}

int first_difference(void) {
  check_values();
  check_macros();
  check_time();
  return check(0, 1);
}
