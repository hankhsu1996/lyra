/* A chain's scope is observed two ways: by the exported function it reaches,
   whose answer is its instance's own, and by the handle svGetScope gives. */
#include <stddef.h>
#include <svdpi.h>

/* The exported subroutines called from here, declared as the design
   exports them (LRM 35.5.6, Annex H). */
extern int leaf_id(void);
extern int call_inner(const char* to);
extern int wait_for(int n);
extern int wait_for_event(void);
extern int wait_for_level(void);
extern int factorial(int n);

/* Answers the scope replaced, or a null one where the name finds none. */
static svScope enter(const char* name) {
  svScope target = svGetScopeFromName(name);
  return target == NULL ? NULL : svSetScope(target);
}

int own_id(void) {
  return leaf_id();
}

int id_in(const char* other, int* was_first) {
  svScope first = svGetScope();
  *was_first = enter(other) == first;
  return leaf_id();
}

int nest(const char* outer, const char* inner, int* scope_kept) {
  if (outer[0] != '\0') {
    enter(outer);
  }
  svScope before = svGetScope();
  const int nested = call_inner(inner);
  *scope_kept = svGetScope() == before;
  return (nested * 10) + leaf_id();
}

int set_and_ask(const char* to) {
  const int first = leaf_id();
  enter(to);
  return (first * 10) + leaf_id();
}

void no_context(void) {
}

int foreign_factorial(int n) {
  return factorial(n);
}

int work(int first_wait, int second_wait, int* total) {
  svScope start = svGetScope();
  int waited = first_wait + second_wait;
  int held = 1;
  int ids = 0;

  held &= wait_for(first_wait) == 0 && svGetScope() == start;
  ids = (ids * 10) + leaf_id();
  held &= wait_for(second_wait) == 0 && svGetScope() == start;
  ids = (ids * 10) + leaf_id();
  held &= wait_for_event() == 0 && svGetScope() == start;
  ids = (ids * 10) + leaf_id();
  held &= wait_for_level() == 0 && svGetScope() == start;
  ids = (ids * 10) + leaf_id();

  *total = (held * 1000) + waited + ids;
  return 0;
}
