/* A query that reports an error answers with values no scope of the design
   has. */
#include <stddef.h>
#include <svdpi.h>

/* The exported subroutine called from here, declared as the design
   exports it (LRM 35.5.6, Annex H). */
extern int wait_ten(void);

static double scaled_time(svScope scope) {
  svTimeVal now = {sv_scaled_real_time, 0, 0, -1.0};
  return svGetTime(scope, &now) == 0 ? now.real : -1.0;
}

static long long steps(void) {
  svTimeVal now = {sv_sim_time, 0, 0, 0.0};
  if (svGetTime(NULL, &now) != 0) {
    return -1;
  }
  return ((long long)now.high << 32) | now.low;
}

static void ask(svScope scope, double* now, int* unit, int* precision) {
  int32_t power = 0;
  *now = scaled_time(scope);
  *unit = svGetTimeUnit(scope, &power) == 0 ? power : 99;
  *precision = svGetTimePrecision(scope, &power) == 0 ? power : 99;
}

void probe(double* now, int* unit, int* precision) {
  ask(svGetScope(), now, unit, precision);
}

void probe_named(const char* name, double* now, int* unit, int* precision) {
  svScope scope = svGetScopeFromName(name);
  *now = -1.0;
  *unit = 99;
  *precision = 99;
  if (scope != NULL) {
    ask(scope, now, unit, precision);
  }
}

void probe_simulation(
    long long* now, double* scaled, int* unit, int* precision) {
  ask(NULL, scaled, unit, precision);
  *now = steps();
}

long long steps_without_context(void) {
  return steps();
}

int ask_wait_ask(double* first, double* then) {
  svScope scope = svGetScope();
  *first = scaled_time(scope);
  const int disabled = wait_ten();
  *then = scaled_time(scope);
  return disabled;
}
