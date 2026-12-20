/* Toggles a named event with no value handed and again with one, each in its
   own delta, and an element of an array of them once. */
#include <stddef.h>
#include <sv_vpi_user.h>

/* Toggles the event the callback names, handing a value. */
static PLI_INT32 ToggleAgain(p_cb_data data) {
  s_vpi_value value = {.format = vpiIntVal};
  value.value.integer = 1;
  vpi_put_value(
      vpi_handle_by_name(data->user_data, NULL), &value, NULL, vpiNoDelay);
  return 0;
}

void toggle(void) {
  vpi_put_value(
      vpi_handle_by_name((PLI_BYTE8*)"Top.ev", NULL), NULL, NULL, vpiNoDelay);
  vpi_put_value(
      vpi_handle_by_name((PLI_BYTE8*)"Top.evs[1]", NULL), NULL, NULL,
      vpiNoDelay);
  static PLI_BYTE8 again_name[] = "Top.ev";
  s_vpi_time when = {.type = vpiSimTime, .low = 0, .high = 0};
  s_cb_data again = {
      .reason = cbReadWriteSynch,
      .cb_rtn = ToggleAgain,
      .time = &when,
      .user_data = again_name};
  vpi_register_cb(&again);
}
