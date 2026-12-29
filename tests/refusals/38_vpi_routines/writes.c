#include "vpi_answers.h"

void ask(void) {
  s_vpi_value value = {.format = vpiIntVal, .value.integer = 1};
  s_vpi_time later = {.type = vpiSimTime, .low = 1};

  vpiHandle count = NAMED("Top.count");
  ASK(vpi_put_value(count, &value, NULL, vpiNoDelay));
  ASK(vpi_put_value(count, &value, &later, vpiInertialDelay));   // refused: a write after a delay is not yet supported

  vpiHandle reached = NAMED("Top.reached");
  ASK(vpi_put_value(reached, NULL, NULL, vpiNoDelay));
  ASK(vpi_put_value(reached, NULL, &later, vpiInertialDelay));   // refused: a toggle after a delay is not yet supported

  ASK(vpi_put_value(NAMED("Top.bits[3]"), &value, NULL, vpiForceFlag));
  ASK(vpi_put_value(NAMED("Top.resized[1]"), &value, NULL, vpiForceFlag)); // refused: forcing or releasing this part of a variable is not yet supported
}
