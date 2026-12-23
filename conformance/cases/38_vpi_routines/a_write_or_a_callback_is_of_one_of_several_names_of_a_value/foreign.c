/* Writes an object by its name with no delay, and counts the changes of one
   through a value-change callback placed and removed by its name. */
#include <stddef.h>
#include <sv_vpi_user.h>

enum { kNames = 12 };

typedef struct {
  vpiHandle callback;
  int calls;
  int last;
} Watched;

static Watched* At(int name) {
  static Watched watched[kNames];
  return &watched[name];
}

static PLI_INT32 Changed(p_cb_data data) {
  Watched* watched = (Watched*)data->user_data;
  s_vpi_value value = {.format = vpiIntVal};
  vpi_get_value(data->obj, &value);
  ++watched->calls;
  watched->last = value.value.integer;
  return 0;
}

int put(const char* name, int number) {
  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)name, NULL);
  if (h == NULL) return 1;
  s_vpi_value value = {.format = vpiIntVal, .value.integer = number};
  vpi_put_value(h, &value, NULL, vpiNoDelay);
  return vpi_chk_error(NULL) != 0;
}

int watch(const char* name, int number) {
  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)name, NULL);
  if (h == NULL) return 1;
  s_vpi_time when = {.type = vpiSuppressTime};
  s_vpi_value value = {.format = vpiSuppressVal};
  s_cb_data data = {.reason = cbValueChange,
                    .cb_rtn = Changed,
                    .obj = h,
                    .time = &when,
                    .value = &value,
                    .user_data = (PLI_BYTE8*)At(number)};
  At(number)->callback = vpi_register_cb(&data);
  return At(number)->callback == NULL;
}

int unwatch(int number) {
  return vpi_remove_cb(At(number)->callback) != 1;
}

int calls(int number) {
  return At(number)->calls;
}

int last(int number) {
  return At(number)->last;
}
