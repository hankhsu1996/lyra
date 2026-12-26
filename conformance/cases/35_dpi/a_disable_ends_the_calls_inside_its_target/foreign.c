/* Every import returns 1 exactly where it is in the disabled state, as the
   protocol asks of it (LRM 35.9 item b). What a call saw is kept by its slot
   number and read back through a plain import. */
#include <svdpi.h>

/* The exported subroutines called from here, declared as the design
   exports them (LRM 35.5.6, Annex H). */
extern int nap(int n);
extern int target(int n);
extern int middle(int slot);
extern int disabler(void);

static int* slot_at(int slot) {
  static int slots[32];
  return &slots[slot];
}

int observed(int slot) {
  return *slot_at(slot);
}

static void enter(int slot) {
  *slot_at(slot) = svIsDisabledState() * 100;
}

static int leave(int slot, int returned) {
  const int disabled = svIsDisabledState();
  *slot_at(slot) += 1000 + (returned * 10) + disabled;
  return disabled;
}

int sleep_in(int slot, int n) {
  enter(slot);
  return leave(slot, nap(n));
}

int call_target(int slot) {
  enter(slot);
  const int disabled = leave(slot, target(100));
  return disabled ? 1 : nap(3);
}

int call_middle(int slot) {
  enter(slot);
  return leave(slot, middle(slot + 10));
}

int call_disabler(int slot) {
  enter(slot);
  return leave(slot, disabler());
}
