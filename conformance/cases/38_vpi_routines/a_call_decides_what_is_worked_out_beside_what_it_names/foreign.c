/* Writes, forces and releases a variable by name, and places callbacks that
   each force another variable high the first time they are called with their
   own variable high. Each function answers 0 where nothing failed. */
#include <stddef.h>
#include <sv_vpi_user.h>

enum { kWatches = 2 };

typedef struct {
  vpiHandle forced;
  int done;
} Watch;

typedef struct {
  Watch watches[kWatches];
  int placed;
  int calls;
} Watched;

static Watched* State(void) {
  static Watched state;
  return &state;
}

static int Put(vpiHandle object, int number, int how) {
  if (object == NULL) return 1;
  s_vpi_value value = {.format = vpiIntVal, .value.integer = number};
  vpi_put_value(object, &value, NULL, how);
  return vpi_chk_error(NULL) != 0;
}

static vpiHandle Named(const char* name) {
  return vpi_handle_by_name((PLI_BYTE8*)name, NULL);
}

int write_to(const char* name, int number) {
  return Put(Named(name), number, vpiNoDelay);
}

int force_to(const char* name, int number) {
  return Put(Named(name), number, vpiForceFlag);
}

int release_it(const char* name) {
  return Put(Named(name), 0, vpiReleaseFlag);
}

static PLI_INT32 Changed(p_cb_data data) {
  Watch* watch = (Watch*)data->user_data;
  ++State()->calls;
  if (!watch->done && data->value->value.scalar == vpi1) {
    watch->done = 1;
    Put(watch->forced, 1, vpiForceFlag);
  }
  return 0;
}

int force_at_a_change(const char* watched, const char* forced) {
  Watched* state = State();
  if (state->placed == kWatches) return 1;
  Watch* watch = &state->watches[state->placed++];
  watch->forced = Named(forced);
  s_vpi_value value = {.format = vpiScalarVal};
  s_vpi_time time = {.type = vpiSuppressTime};
  s_cb_data data = {
      .reason = cbValueChange,
      .cb_rtn = Changed,
      .obj = Named(watched),
      .time = &time,
      .value = &value,
      .user_data = (PLI_BYTE8*)watch};
  if (watch->forced == NULL || data.obj == NULL) return 1;
  return vpi_register_cb(&data) == NULL;
}

int calls(void) {
  return State()->calls;
}
