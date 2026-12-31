/* Changes an input of a process and writes over the process's output, in one
   call or in one callback before the active region. */
#include <stddef.h>
#include <sv_vpi_user.h>

static int Put(const char* name, int number) {
  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)name, NULL);
  if (h == NULL) return 1;
  s_vpi_value value = {.format = vpiIntVal, .value.integer = number};
  vpi_put_value(h, &value, NULL, vpiNoDelay);
  return vpi_chk_error(NULL) != 0;
}

int put_both(int input) {
  return Put("Top.x", input) + Put("Top.y", 1);
}

static PLI_INT32 PutBothThen(p_cb_data data) {
  int* input = (int*)data->user_data;
  put_both(*input);
  return 0;
}

int put_both_next_time(int input) {
  static int kept;
  kept = input;
  s_vpi_time when = {.type = vpiSimTime};
  s_cb_data data = {
      .reason = cbNextSimTime,
      .cb_rtn = PutBothThen,
      .time = &when,
      .user_data = (PLI_BYTE8*)&kept};
  return vpi_register_cb(&data) == NULL;
}
