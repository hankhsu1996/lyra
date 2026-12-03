/* Answers whether an iteration of the time queues returns the one at the
   current time. */
#include <stddef.h>
#include <sv_vpi_user.h>

int current_time_is_queued(void) {
  s_vpi_time now = {.type = vpiSimTime};
  vpi_get_time(NULL, &now);
  int found = 0;
  vpiHandle queues = vpi_iterate(vpiTimeQueue, NULL);
  for (vpiHandle queue = queues == NULL ? NULL : vpi_scan(queues);
       queue != NULL; queue = vpi_scan(queues)) {
    s_vpi_time at = {.type = vpiSimTime};
    vpi_get_time(queue, &at);
    if (at.high == now.high && at.low == now.low) found = 1;
  }
  return found;
}
