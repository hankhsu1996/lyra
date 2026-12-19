/* Reaches each named event and array of them and compares what each answers;
   every answer that is not the one stated here is counted. */
#include <stddef.h>
#include <string.h>
#include <sv_vpi_user.h>

/* How many answers differed from the ones stated here. */
static int* Differences(void) {
  static int count;
  return &count;
}

static void Differ(const char* what, const char* of) {
  vpi_printf("difference: %s of '%s'\n", what, of);
  ++*Differences();
}

static void ExpectName(vpiHandle h, const char* full, const char* what) {
  const char* got = h == NULL ? NULL : vpi_get_str(vpiFullName, h);
  if (got == NULL || strcmp(got, full) != 0) {
    vpi_printf(
        "difference: %s is '%s', expected '%s'\n", what,
        got == NULL ? "(null)" : got, full);
    ++*Differences();
  }
}

/* The object `name` names, checked to be of `type`. */
static vpiHandle Expect(const char* name, PLI_INT32 type) {
  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)name, NULL);
  if (h == NULL) {
    Differ("nothing is reached", name);
    return NULL;
  }
  ExpectName(h, name, "the full name");
  if (vpi_get(vpiType, h) != type) Differ("the type", name);
  return h;
}

static int ValueOf(vpiHandle h) {
  s_vpi_value value = {.format = vpiIntVal};
  if (h == NULL) return -1000;
  vpi_get_value(h, &value);
  return value.value.integer;
}

/* How many objects `relation` reaches from `of`, and whether one is named
   `name`. */
static int Related(
    vpiHandle of, PLI_INT32 relation, const char* name, int* found) {
  vpiHandle it = of == NULL ? NULL : vpi_iterate(relation, of);
  int count = 0;
  *found = 0;
  for (vpiHandle next = NULL; it != NULL && (next = vpi_scan(it)) != NULL;
       ++count) {
    const char* named = vpi_get_str(vpiName, next);
    if (named != NULL && strcmp(named, name) == 0) *found = 1;
  }
  return count;
}

int look(void) {
  *Differences() = 0;
  vpiHandle ev = Expect("Top.ev", vpiNamedEvent);
  vpiHandle evs = Expect("Top.evs", vpiNamedEventArray);
  Expect("P::pev", vpiNamedEvent);
  Expect("Top.main.bev", vpiNamedEvent);
  vpiHandle element = Expect("Top.evs[3][1]", vpiNamedEvent);
  vpiHandle entry = Expect("Top.keyed[3]", vpiNamedEvent);
  if (entry != NULL && vpi_get(vpiArrayMember, entry) != 1)
    Differ("an array member", "keyed[3]");

  if (ev != NULL) {
    const char* name = vpi_get_str(vpiName, ev);
    if (name == NULL || strcmp(name, "ev") != 0) Differ("the name", "ev");
    if (vpi_get(vpiArrayMember, ev) != 0) Differ("an array member", "ev");
    if (vpi_get(vpiAutomatic, ev) != 0) Differ("automatic", "ev");
    vpiHandle typespec = vpi_handle(vpiTypespec, ev);
    if (typespec == NULL || vpi_get(vpiType, typespec) != vpiEventTypespec)
      Differ("the typespec", "ev");
    if (vpi_iterate(vpiIndex, ev) != NULL) Differ("an index", "ev");
    /* A named event has no value to read. */
    s_vpi_value value = {.format = vpiIntVal};
    vpi_get_value(ev, &value);
    if (vpi_chk_error(NULL) == 0) Differ("a value is read", "ev");
  }

  if (element != NULL) {
    if (vpi_get(vpiArrayMember, element) != 1)
      Differ("an array member", "evs[3][1]");
    ExpectName(vpi_handle(vpiParent, element), "Top.evs", "the parent");
    vpiHandle indices = vpi_iterate(vpiIndex, element);
    vpiHandle inner = indices == NULL ? NULL : vpi_scan(indices);
    vpiHandle outer = indices == NULL ? NULL : vpi_scan(indices);
    if (ValueOf(inner) != 1 || ValueOf(outer) != 3)
      Differ("the indices", "evs[3][1]");
    if (indices != NULL && vpi_scan(indices) != NULL)
      Differ("an index too many", "evs[3][1]");
  }

  if (evs != NULL) {
    PLI_INT32 at[] = {2, 0};
    ExpectName(
        vpi_handle_by_multi_index(evs, 2, at), "Top.evs[2][0]", "by indices");
    ExpectName(vpi_handle_by_index(evs, 3), "Top.evs[3]", "by index");
    if (vpi_get(vpiType, vpi_handle_by_index(evs, 3)) != vpiNamedEventArray)
      Differ("the type of a row", "evs[3]");
    vpiHandle typespec = vpi_handle(vpiTypespec, evs);
    if (typespec == NULL || vpi_get(vpiType, typespec) != vpiArrayTypespec)
      Differ("the typespec", "evs");
    int found = 0;
    if (Related(evs, vpiRange, "", &found) != 2) Differ("the ranges", "evs");
    if (ValueOf(vpi_handle(vpiLeftRange, evs)) != 2 ||
        ValueOf(vpi_handle(vpiRightRange, evs)) != 3)
      Differ("the bounds", "evs");
  }

  vpiHandle top = vpi_handle_by_name((PLI_BYTE8*)"Top", NULL);
  int found = 0;
  if (Related(top, vpiNamedEvent, "ev", &found) != 1 || !found)
    Differ("the named events", "Top");
  if (Related(top, vpiNamedEventArray, "evs", &found) != 2 || !found)
    Differ("the arrays of named events", "Top");
  Related(top, vpiVariables, "ev", &found);
  if (found) Differ("a named event is a variable", "Top");
  Related(top, vpiVariables, "evs", &found);
  if (found) Differ("an array of named events is a variable", "Top");
  vpiHandle pkg = NULL;
  vpiHandle instances = vpi_iterate(vpiInstance, NULL);
  for (vpiHandle next = NULL;
       instances != NULL && (next = vpi_scan(instances)) != NULL;) {
    const char* named = vpi_get_str(vpiName, next);
    if (named != NULL && strcmp(named, "P") == 0) pkg = next;
  }
  if (Related(pkg, vpiNamedEvent, "pev", &found) != 1 || !found)
    Differ("the named events", "P");
  return *Differences();
}
