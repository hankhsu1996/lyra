/* Writes a variable of the design through an exported function, and returns as
   the disable protocol asks where that write ended the process this call runs
   in (LRM 35.9). */
#include <svdpi.h>

/* The exported subroutine called from here, declared as the design exports it
   (LRM 35.5.6, Annex H). */
void write_it(int32_t);

/* How often a write returned here, which the design reads back afterwards. */
static int32_t* Returned(void) {
  static int32_t returned = 0;
  return &returned;
}

int32_t writes(int32_t value) {
  write_it(value);
  ++*Returned();
  if (svIsDisabledState()) svAckDisabledState();
  return 0;
}

int32_t times_returned(void) {
  return *Returned();
}
