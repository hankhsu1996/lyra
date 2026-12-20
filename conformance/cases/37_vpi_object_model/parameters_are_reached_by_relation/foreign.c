/* Walks each relation reaching a parameter, a spec param, a param assign or a
   defparam and compares what it reaches; every answer that is not the one
   stated here is counted. */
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

static vpiHandle Named(const char* name) {
  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)name, NULL);
  if (h == NULL) Differ("nothing is reached", name);
  return h;
}

static int ValueOf(vpiHandle h) {
  s_vpi_value value = {.format = vpiIntVal};
  if (h == NULL) return -1000;
  vpi_get_value(h, &value);
  return value.value.integer;
}

static int IsNamed(vpiHandle h, const char* full) {
  const char* got = h == NULL ? NULL : vpi_get_str(vpiFullName, h);
  return got != NULL && strcmp(got, full) == 0;
}

/* The object `relation` reaches from the scope `of` whose full name is
   `full`, checked to be of `type` and to hold `value` where that is not
   -1000; `count` objects reached in all where that is not -1. */
static vpiHandle ExpectRelated(
    const char* of, PLI_INT32 relation, const char* full, PLI_INT32 type,
    int value, int count) {
  vpiHandle scope = Named(of);
  vpiHandle it = scope == NULL ? NULL : vpi_iterate(relation, scope);
  vpiHandle found = NULL;
  int seen = 0;
  for (vpiHandle next = NULL; it != NULL && (next = vpi_scan(it)) != NULL;
       ++seen) {
    if (IsNamed(next, full)) found = next;
  }
  if (found == NULL) {
    Differ("a relation does not reach it", full);
    return NULL;
  }
  if (vpi_get(vpiType, found) != type) Differ("the type", full);
  if (value != -1000 && ValueOf(found) != value) Differ("the value", full);
  if (count != -1 && seen != count) Differ("how many a relation reaches", of);
  return found;
}

/* The param assigns of `of`, in order; `count` of them. */
static void ExpectAssigns(
    const char* of, int count, const char* const* lhs, const int* by_name) {
  vpiHandle h = Named(of);
  vpiHandle it = h == NULL ? NULL : vpi_iterate(vpiParamAssign, h);
  int at = 0;
  for (vpiHandle next = NULL; it != NULL && (next = vpi_scan(it)) != NULL;
       ++at) {
    if (at >= count) continue;
    if (vpi_get(vpiType, next) != vpiParamAssign)
      Differ("the type of a param assign", of);
    if (vpi_get(vpiConnByName, next) != by_name[at])
      Differ("whether a param assign names its parameter", of);
    if (!IsNamed(vpi_handle(vpiLhs, next), lhs[at]))
      Differ("the parameter a param assign overrides", of);
  }
  if (at != count) Differ("how many param assigns", of);
}

int look(void) {
  *Differences() = 0;

  /* A module's own: value parameters and localparams, then its spec params
     by their own relation. */
  ExpectRelated("Top", vpiParameter, "Top.A", vpiParameter, 1, 2);
  ExpectRelated("Top", vpiParameter, "Top.B", vpiParameter, 2, 2);
  ExpectRelated("Top", vpiSpecParam, "Top.SP", vpiSpecParam, 3, 1);
  /* A child's, the type parameter among them. */
  ExpectRelated("Top.c", vpiParameter, "Top.c.N", vpiParameter, 5, 3);
  ExpectRelated("Top.c", vpiParameter, "Top.c.TWICE", vpiParameter, 10, 3);
  ExpectRelated("Top.c", vpiParameter, "Top.c.T", vpiTypeParameter, -1000, 3);
  ExpectRelated("Top.arr[1]", vpiParameter, "Top.arr[1].N", vpiParameter, 4, 3);
  ExpectRelated("Top.bus", vpiParameter, "Top.bus.LANES", vpiParameter, 16, 1);
  vpiHandle pkg = NULL;
  vpiHandle instances = vpi_iterate(vpiInstance, NULL);
  for (vpiHandle next = NULL;
       instances != NULL && (next = vpi_scan(instances)) != NULL;) {
    const char* named = vpi_get_str(vpiName, next);
    if (named != NULL && strcmp(named, "P") == 0) pkg = next;
  }
  vpiHandle in_pkg = pkg == NULL ? NULL : vpi_iterate(vpiParameter, pkg);
  int pkg_seen = 0;
  int pkg_width = 0;
  for (vpiHandle next = NULL; in_pkg != NULL && (next = vpi_scan(in_pkg));
       ++pkg_seen) {
    if (IsNamed(next, "P::WIDTH") && ValueOf(next) == 24) pkg_width = 1;
  }
  if (pkg_seen != 2 || !pkg_width) Differ("the parameters", "P");
  /* Each block of a loop holds its own value. */
  ExpectRelated(
      "Top.blocks[0]", vpiParameter, "Top.blocks[0].K", vpiParameter, 0, -1);
  ExpectRelated(
      "Top.blocks[1]", vpiParameter, "Top.blocks[1].K", vpiParameter, 3, -1);
  ExpectRelated("Top.main", vpiParameter, "Top.main.BL", vpiParameter, 2, 1);
  ExpectRelated("Top.t", vpiParameter, "Top.t.TL", vpiParameter, 6, 1);

  /* Param assigns, from what they parameterize. */
  const char* const c_lhs[] = {"Top.c.N"};
  const int named[] = {1};
  ExpectAssigns("Top.c", 1, c_lhs, named);
  const char* const d_lhs[] = {"Top.d.N"};
  const int ordered[] = {0};
  ExpectAssigns("Top.d", 1, d_lhs, ordered);
  ExpectAssigns("Top.e", 0, NULL, NULL);
  const char* const g_lhs[] = {"Top.g.T"};
  ExpectAssigns("Top.g", 1, g_lhs, named);
  const char* const bus_lhs[] = {"Top.bus.LANES"};
  ExpectAssigns("Top.bus", 1, bus_lhs, ordered);
  vpiHandle arr = Named("Top.arr");
  vpiHandle arr_assigns = arr == NULL ? NULL : vpi_iterate(vpiParamAssign, arr);
  vpiHandle arr_assign = arr_assigns == NULL ? NULL : vpi_scan(arr_assigns);
  if (arr_assign == NULL || vpi_get(vpiConnByName, arr_assign) != 1)
    Differ("the param assign", "Top.arr");
  else if (vpi_scan(arr_assigns) != NULL)
    Differ("a param assign too many", "Top.arr");
  vpiHandle g = Named("Top.g");
  vpiHandle g_assigns = g == NULL ? NULL : vpi_iterate(vpiParamAssign, g);
  vpiHandle g_assign = g_assigns == NULL ? NULL : vpi_scan(g_assigns);
  vpiHandle type = g_assign == NULL ? NULL : vpi_handle(vpiRhs, g_assign);
  if (type == NULL || vpi_get(vpiType, type) != vpiShortIntTypespec)
    Differ("the type a param assign assigns", "Top.g");
  if (g_assign != NULL) vpi_scan(g_assigns);
  /* A covergroup's type has no typespec, so neither the type parameter given
     it nor the param assign giving it reaches one; both are still objects. */
  const char* const h_lhs[] = {"Top.h.T"};
  ExpectAssigns("Top.h", 1, h_lhs, named);
  vpiHandle h_type = Named("Top.h.T");
  if (h_type != NULL) {
    if (vpi_get(vpiType, h_type) != vpiTypeParameter)
      Differ("the type", "Top.h.T");
    if (vpi_handle(vpiTypespec, h_type) != NULL || vpi_chk_error(NULL) != 0)
      Differ("a typespec", "Top.h.T");
  }
  vpiHandle h = Named("Top.h");
  vpiHandle h_assigns = h == NULL ? NULL : vpi_iterate(vpiParamAssign, h);
  vpiHandle h_assign = h_assigns == NULL ? NULL : vpi_scan(h_assigns);
  if (h_assign != NULL) {
    if (vpi_handle(vpiRhs, h_assign) != NULL || vpi_chk_error(NULL) != 0)
      Differ("the type a param assign assigns", "Top.h");
    vpi_scan(h_assigns);
  }

  /* A defparam, from the module holding it. */
  vpiHandle top = Named("Top");
  vpiHandle defparams = top == NULL ? NULL : vpi_iterate(vpiDefParam, top);
  vpiHandle defparam = defparams == NULL ? NULL : vpi_scan(defparams);
  if (defparam == NULL) {
    Differ("no defparam", "Top");
  } else {
    if (vpi_get(vpiType, defparam) != vpiDefParam)
      Differ("the type", "a defparam");
    vpiHandle set = vpi_handle(vpiLhs, defparam);
    if (!IsNamed(set, "Top.f.N") || ValueOf(set) != 11)
      Differ("the parameter a defparam sets", "Top");
    if (vpi_scan(defparams) != NULL) Differ("a defparam too many", "Top");
  }

  /* Each is related back to the scope declaring it, as a value parameter is:
     a type parameter to its instance, a defparam and a param assign to the
     module whose text holds them. */
  vpiHandle child_type = Named("Top.c.T");
  if (child_type != NULL) {
    if (!IsNamed(vpi_handle(vpiScope, child_type), "Top.c"))
      Differ("the scope", "Top.c.T");
    if (!IsNamed(vpi_handle(vpiModule, child_type), "Top.c"))
      Differ("the module", "Top.c.T");
  }
  if (defparam != NULL && !IsNamed(vpi_handle(vpiScope, defparam), "Top"))
    Differ("the scope", "a defparam");
  vpiHandle c = Named("Top.c");
  vpiHandle c_assigns = c == NULL ? NULL : vpi_iterate(vpiParamAssign, c);
  vpiHandle c_assign = c_assigns == NULL ? NULL : vpi_scan(c_assigns);
  if (c_assign == NULL || !IsNamed(vpi_handle(vpiScope, c_assign), "Top"))
    Differ("the scope", "the param assign of Top.c");
  if (c_assign != NULL) vpi_scan(c_assigns);
  return *Differences();
}
