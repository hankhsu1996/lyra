/* The one definition of each C identifier the design links against, written
   for the declarations of the module the design instantiates. */
#include <svdpi.h>

/* The exported subroutine called from here, declared as the design exports it
   (LRM 35.5.6, Annex H). */
void bump(int32_t*);

int32_t call_bump(int32_t x) {
  bump(&x);
  return x;
}
