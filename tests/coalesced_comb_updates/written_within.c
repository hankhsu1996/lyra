/* Writes a scalar variable by its name, with no delay (LRM 38.34). */
#include <stddef.h>
#include <vpi_user.h>

void put(const char* name, int value) {
  s_vpi_value v = {.format = vpiIntVal, .value.integer = value};
  vpi_put_value(
      vpi_handle_by_name((PLI_BYTE8*)name, NULL), &v, NULL, vpiNoDelay);
}
