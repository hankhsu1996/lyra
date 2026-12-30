/* Writes the variable of a name with no delay, answering whether that was
   refused. */
#include <stddef.h>
#include <sv_vpi_user.h>

int put(const char* name, int number) {
  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)name, NULL);
  if (h == NULL) return 1;
  s_vpi_value value = {.format = vpiIntVal, .value.integer = number};
  vpi_put_value(h, &value, NULL, vpiNoDelay);
  return vpi_chk_error(NULL) != 0;
}
