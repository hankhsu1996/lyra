#include "vpi_answers.h"

static PLI_INT32 Ignore(p_cb_data data) {
  return 0;
}

int outside(void) {
  return 0;
}

static void Register(PLI_INT32 reason, vpiHandle object) {
  s_vpi_time time = {.type = vpiSuppressTime};
  s_vpi_value value = {.format = vpiSuppressVal};
  s_cb_data asked = {
      .reason = reason,
      .cb_rtn = Ignore,
      .obj = object,
      .time = &time,
      .value = &value};
  vpi_register_cb(&asked);
}

void ask(void) {
  vpiHandle top = NAMED("Top");

  ASK(Register(cbValueChange, NAMED("Top.count")));
  ASK(Register(cbValueChange, top));          // refused: a callback on a change of an object that is no variable is not yet supported
  ASK(Register(cbDisable, NAMED("Top.block")));
  ASK(Register(cbDisable, NAMED("Top.waits")));
  ASK(Register(cbDisable, NAMED("P::waits")));
  ASK(Register(cbDisable, NAMED("Top.outside"))); // refused: a callback on a disable of a task imported from C is not yet supported

  ASK(Register(cbStmt, top));                 // refused: a callback on a statement is not yet supported
  ASK(Register(cbForce, NULL));               // refused: a callback on a statement is not yet supported
  ASK(Register(cbStartOfFrame, top));         // refused: a callback on a frame is not yet supported
  ASK(Register(cbStartOfThread, top));        // refused: a callback on a thread is not yet supported
  ASK(Register(cbCreateObj, top));            // refused: a callback on a class object or a transient object is not yet supported
  ASK(Register(cbTchkViolation, top));        // refused: a callback on a timing check is not yet supported
}
