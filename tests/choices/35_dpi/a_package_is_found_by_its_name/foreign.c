/* The name the C layer gives the scope each import runs in, and what a name
   finds (LRM Annex H.9.3). */
#include <stddef.h>
#include <svdpi.h>

static const char* own_name(void) {
  const char* name = svGetNameFromScope(svGetScope());
  return name == NULL ? "<no scope>" : name;
}

const char* package_name(void) {
  return own_name();
}

const char* unit_name(void) {
  return own_name();
}

int32_t package_found_by(const char* name) {
  svScope found = svGetScopeFromName(name);
  return found != NULL && found == svGetScope();
}

int32_t unit_found_by_its_name(void) {
  return svGetScopeFromName(own_name()) != NULL;
}
