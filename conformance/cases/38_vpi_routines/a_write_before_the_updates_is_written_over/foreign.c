/* Writes a variable in the Pre-NBA region of the time step under way (LRM
   38.36.2). */
#include <stddef.h>
#include <sv_vpi_user.h>

typedef struct {
  vpiHandle target;
  PLI_INT32 number;
} Pending;

static PLI_INT32 Write(p_cb_data data) {
  const Pending* pending = (const Pending*)data->user_data;
  s_vpi_value value = {.format = vpiIntVal, .value.integer = pending->number};
  vpi_put_value(pending->target, &value, NULL, vpiNoDelay);
  return 0;
}

int write_before_the_updates(const char* name, int value) {
  static Pending pending;
  pending.target = vpi_handle_by_name((PLI_BYTE8*)name, NULL);
  pending.number = value;
  if (pending.target == NULL) return 1;
  s_vpi_time now = {.type = vpiSimTime, .high = 0, .low = 0};
  s_cb_data data = {
      .reason = cbNBASynch,
      .cb_rtn = Write,
      .time = &now,
      .user_data = (PLI_BYTE8*)&pending};
  return vpi_register_cb(&data) != NULL ? 0 : 1;
}
