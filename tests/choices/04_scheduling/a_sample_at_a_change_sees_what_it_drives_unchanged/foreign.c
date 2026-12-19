/* Places value-change callbacks that each read, as they are called, what
   another continuous assignment drives: one on Top.n reading Top.m, which an
   assignment of n drives, and one on Top.c1 reading Top.c2, which an
   assignment of the same variable as c1 drives. Writes a variable by name as
   foreign code does.
 */
#include <stddef.h>
#include <sv_vpi_user.h>

/* What one callback reads, and what it last read there. */
struct Watch {
  vpiHandle read;
  PLI_INT32 seen;
};

static struct Watch* WatchOf(int which) {
  static struct Watch watches[2] = {{NULL, -1}, {NULL, -1}};
  return &watches[which];
}

static PLI_INT32 Changed(p_cb_data data) {
  struct Watch* watch = (struct Watch*)data->user_data;
  s_vpi_value value = {.format = vpiIntVal};
  vpi_get_value(watch->read, &value);
  watch->seen = value.value.integer;
  return 0;
}

static int PlaceOn(const char* watched, const char* read_name, int which) {
  vpiHandle on = vpi_handle_by_name((PLI_BYTE8*)watched, NULL);
  struct Watch* watch = WatchOf(which);
  watch->read = vpi_handle_by_name((PLI_BYTE8*)read_name, NULL);
  if (on == NULL || watch->read == NULL) return 1;
  s_vpi_value value = {.format = vpiIntVal};
  s_vpi_time time = {.type = vpiSuppressTime};
  s_cb_data data = {
      .reason = cbValueChange,
      .cb_rtn = Changed,
      .obj = on,
      .time = &time,
      .value = &value,
      .user_data = (PLI_BYTE8*)watch};
  if (vpi_register_cb(&data) == NULL) return 1;
  return 0;
}

int place(void) {
  return PlaceOn("Top.n", "Top.m", 0) | PlaceOn("Top.c1", "Top.c2", 1);
}

int seen(void) {
  return WatchOf(0)->seen;
}

int seen_second(void) {
  return WatchOf(1)->seen;
}

void deposit(const char* name, int written) {
  vpiHandle object = vpi_handle_by_name((PLI_BYTE8*)name, NULL);
  s_vpi_value value = {.format = vpiIntVal, .value.integer = written};
  vpi_put_value(object, &value, NULL, vpiNoDelay);
}
