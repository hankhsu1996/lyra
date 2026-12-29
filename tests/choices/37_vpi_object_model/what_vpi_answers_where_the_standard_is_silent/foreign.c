/* Asks `main.sv`'s scopes what the standard leaves to the tool, and counts
   every answer that is not Lyra's. */
#include <stddef.h>
#include <stdio.h>
#include <string.h>
#include <sv_vpi_user.h>

static void Differ(int* d, const char* what) {
  vpi_printf("difference: %s\n", what);
  ++*d;
}

static void ExpectInt(int* d, PLI_INT32 got, PLI_INT32 want, const char* what) {
  if (got != want) {
    char line[256];
    snprintf(
        line, sizeof line, "%s is %d, expected %d", what, (int)got, (int)want);
    Differ(d, line);
  }
}

static void ExpectStr(
    int* d, const char* got, const char* want, const char* what) {
  if (want == NULL ? got != NULL : got == NULL || strcmp(got, want) != 0) {
    char line[256];
    snprintf(
        line, sizeof line, "%s is '%s', expected '%s'", what,
        got == NULL ? "(null)" : got, want == NULL ? "(null)" : want);
    Differ(d, line);
  }
}

static void ExpectError(int* d, const char* what) {
  if (vpi_chk_error(NULL) != vpiError) {
    char line[256];
    snprintf(line, sizeof line, "%s reported no error", what);
    Differ(d, line);
  }
}

/* The initial block's own `begin` declares nothing, so it is no scope, and the
   two scopes inside it are Top's. A block named inside each answers the
   names of the named scopes around it as its full name, with none for the
   unnamed one, as `%m` prints it. */
static void Unnamed(int* d, vpiHandle top) {
  int unnamed = 0;
  int named_inside = 0;
  vpiHandle it = vpi_iterate(vpiInternalScope, top);
  for (vpiHandle h = it == NULL ? NULL : vpi_scan(it); h != NULL;
       h = vpi_scan(it)) {
    const PLI_INT32 type = vpi_get(vpiType, h);
    if (type != vpiBegin && type != vpiFor) continue;
    ++unnamed;
    ExpectStr(d, vpi_get_str(vpiName, h), NULL, "an unnamed scope's name");
    ExpectStr(
        d, vpi_get_str(vpiFullName, h), NULL, "an unnamed scope's full name");
    const char* inner = type == vpiBegin ? "nested" : "in_for";
    vpiHandle named = vpi_handle_by_name((PLI_BYTE8*)inner, h);
    if (named == NULL) continue;
    ++named_inside;
    char full[64];
    snprintf(full, sizeof full, "Top.%s", inner);
    ExpectStr(d, vpi_get_str(vpiName, named), inner, "an inner block's name");
    ExpectStr(
        d, vpi_get_str(vpiFullName, named), full, "an inner block's full name");
  }
  ExpectInt(d, unnamed, 2, "the unnamed scopes inside the initial block");
  ExpectInt(d, named_inside, 2, "the blocks named inside an unnamed one");
  if (vpi_handle_by_name((PLI_BYTE8*)"Top.nested", NULL) != NULL)
    Differ(d, "Top.nested reaches a block inside an unnamed one");
}

static void Internal(int* d, vpiHandle top) {
  int instances = 0;
  int generated = 0;
  int arrays = 0;
  vpiHandle it = vpi_iterate(vpiInternalScope, top);
  for (vpiHandle h = it == NULL ? NULL : vpi_scan(it); h != NULL;
       h = vpi_scan(it)) {
    switch (vpi_get(vpiType, h)) {
      case vpiModule:
        ++instances;
        break;
      case vpiGenScope:
        ++generated;
        break;
      case vpiModuleArray:
      case vpiGenScopeArray:
        ++arrays;
        break;
      default:
        break;
    }
  }
  ExpectInt(d, instances, 5, "the instances among Top's internal scopes");
  ExpectInt(d, generated, 2, "the generate scopes among them");
  ExpectInt(d, arrays, 0, "the arrays among them");
}

int walk_plus(void) {
  return 0;
}

/* Objects declared under escaped identifiers -- an import, a clocking block, a
   parameter, a type parameter, a variable, an element of it, a variable named
   by a keyword, a member of a structure, a package and a module's definition --
   answer the names a hierarchical name writes for them; a typedef and an
   enumeration's constant answer the bare identifier. */
static void Escaped(int* d, vpiHandle top) {
  const struct {
    const char* lookup;
    const char* name;
  } objects[] = {
      {"\\walk+ ", "\\walk+ "},   {"\\cb+ ", "\\cb+ "},
      {"\\P+ ", "\\P+ "},         {"\\T+ ", "\\T+ "},
      {"\\v+ ", "\\v+ "},         {"\\v+ [1]", "\\v+ [1]"},
      {"\\begin ", "\\begin "},   {"s.\\m+ ", "\\m+ "},
  };
  for (size_t i = 0; i < sizeof objects / sizeof objects[0]; ++i) {
    vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)objects[i].lookup, top);
    if (h == NULL) {
      char line[64];
      snprintf(line, sizeof line, "%s is not reached", objects[i].lookup);
      Differ(d, line);
      continue;
    }
    ExpectStr(
        d, vpi_get_str(vpiName, h), objects[i].name,
        "an escaped object's name");
    char full[64];
    snprintf(full, sizeof full, "Top.%s", objects[i].lookup);
    ExpectStr(
        d, vpi_get_str(vpiFullName, h), full,
        "an escaped object's full name");
  }
  vpiHandle package = vpi_handle_by_name((PLI_BYTE8*)"\\pk+ ", NULL);
  vpiHandle odd = vpi_handle_by_name((PLI_BYTE8*)"odd", top);
  vpiHandle s = vpi_handle_by_name((PLI_BYTE8*)"s", top);
  vpiHandle record = s == NULL ? NULL : vpi_handle(vpiTypespec, s);
  vpiHandle members =
      record == NULL ? NULL : vpi_iterate(vpiTypespecMember, record);
  vpiHandle member = members == NULL ? NULL : vpi_scan(members);
  if (package == NULL || odd == NULL || member == NULL) {
    Differ(d, "an escaped package, definition or member is not reached");
    return;
  }
  ExpectStr(d, vpi_get_str(vpiName, package), "\\pk+ ", "an escaped package");
  ExpectStr(
      d, vpi_get_str(vpiFullName, package), "\\pk+ ::",
      "an escaped package's full name");
  ExpectStr(d, vpi_get_str(vpiDefName, odd), "\\Def+ ", "an escaped module");
  ExpectStr(d, vpi_get_str(vpiName, member), "\\m+ ", "an escaped member");
  vpiHandle painted = vpi_handle_by_name((PLI_BYTE8*)"painted", top);
  vpiHandle paint = painted == NULL ? NULL : vpi_handle(vpiTypespec, painted);
  vpiHandle constants = paint == NULL ? NULL : vpi_iterate(vpiEnumConst, paint);
  vpiHandle red = constants == NULL ? NULL : vpi_scan(constants);
  if (red == NULL) {
    Differ(d, "the constant of an escaped typedef is not reached");
    return;
  }
  ExpectStr(d, vpi_get_str(vpiName, paint), "paint+", "an escaped typedef");
  ExpectStr(d, vpi_get_str(vpiName, red), "RED+", "an escaped constant");
}

/* A parameter holding `$` answers the constant type of `$` and no value. */
static void Unbounded(int* d) {
  const char* names[] = {"Top.OPEN", "Top.UNTYPED_OPEN"};
  for (size_t i = 0; i < sizeof names / sizeof names[0]; ++i) {
    vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)names[i], NULL);
    if (h == NULL) {
      Differ(d, "a parameter holding $ is not reached");
      continue;
    }
    ExpectInt(
        d, vpi_get(vpiConstType, h), vpiUnboundedConst,
        "the constant type of a parameter holding $");
    s_vpi_value value = {.format = vpiIntVal};
    vpi_get_value(h, &value);
    ExpectError(d, "reading a parameter holding $");
  }
}

int ask(void) {
  int d = 0;
  vpiHandle top = vpi_handle_by_name((PLI_BYTE8*)"Top", NULL);
  if (top == NULL) {
    Differ(&d, "Top is not reached");
    return d;
  }
  Unnamed(&d, top);
  Internal(&d, top);
  Escaped(&d, top);
  Unbounded(&d);

  ExpectInt(
      &d, vpi_get(vpiDefDelayMode, top), vpiDelayModeNone, "Top's delay mode");
  ExpectInt(
      &d, vpi_get(vpiDefDecayTime, top), vpiUndefined, "Top's decay time");
  if (vpi_chk_error(NULL) != 0) Differ(&d, "the decay time reported an error");
  ExpectStr(&d, vpi_get_str(vpiConfig, top), NULL, "Top's configuration");
  ExpectStr(&d, vpi_get_str(vpiCell, top), "Top", "Top's cell");
  ExpectStr(&d, vpi_get_str(vpiLibrary, top), "work", "Top's library");
  vpiHandle inner = vpi_handle_by_name((PLI_BYTE8*)"Top.outer.inner", NULL);
  if (inner == NULL) {
    Differ(&d, "Top.outer.inner is not reached");
  } else {
    ExpectStr(&d, vpi_get_str(vpiCell, inner), "Inner", "inner's cell");
  }

  if (vpi_handle_by_name((PLI_BYTE8*)"std", NULL) != NULL)
    Differ(&d, "std reaches a package");
  vpiHandle pkg = vpi_handle_by_name((PLI_BYTE8*)"P", NULL);
  if (pkg == NULL || vpi_get(vpiType, pkg) != vpiPackage)
    Differ(&d, "P does not reach the package");

  if (vpi_iterate(vpiNet, top) != NULL) Differ(&d, "Top's nets are reached");
  ExpectError(&d, "asking for Top's nets");
  ExpectInt(&d, vpi_get(vpiSize, top), vpiUndefined, "Top's size");
  ExpectError(&d, "asking for Top's size");
  return d;
}
