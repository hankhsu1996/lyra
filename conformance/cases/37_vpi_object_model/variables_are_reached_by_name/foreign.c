/* Reaches each variable and part of one by name and compares the names it
   answers and its type; every answer that is not the one stated here is
   counted. */
#include <stddef.h>
#include <string.h>
#include <sv_vpi_user.h>

/* How many answers differed from the ones stated here. */
static int* Differences(void) {
  static int count;
  return &count;
}

static void Differ(const char* what, const char* name) {
  vpi_printf("difference: %s for '%s'\n", what, name);
  ++*Differences();
}

static void ExpectString(
    vpiHandle h, PLI_INT32 property, const char* expected, const char* what) {
  const char* got = vpi_get_str(property, h);
  if (got == NULL || strcmp(got, expected) != 0) {
    vpi_printf(
        "difference: %s is '%s', expected '%s'\n", what,
        got == NULL ? "(null)" : got, expected);
    ++*Differences();
  }
}

/* `full` is the name looked up and the full name it answers. */
static vpiHandle Expect(
    const char* lookup, vpiHandle scope, const char* full, const char* name,
    const char* decompile, PLI_INT32 type) {
  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)lookup, scope);
  if (h == NULL) {
    Differ("nothing is reached", lookup);
    return NULL;
  }
  ExpectString(h, vpiFullName, full, "the full name");
  ExpectString(h, vpiName, name, "the name");
  if (decompile != NULL) {
    ExpectString(h, vpiDecompile, decompile, "the decompiled name");
  }
  if (vpi_get(vpiType, h) != type) Differ("the type differs", lookup);
  return h;
}

static void ExpectNothing(const char* lookup, vpiHandle scope) {
  if (vpi_handle_by_name((PLI_BYTE8*)lookup, scope) != NULL) {
    Differ("a handle is answered", lookup);
  }
}

/* What the variable `lookup` names holds, -1 where it names nothing. */
static int ValueOf(const char* lookup) {
  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)lookup, NULL);
  if (h == NULL) return -1;
  s_vpi_value value = {.format = vpiIntVal};
  vpi_get_value(h, &value);
  return value.value.integer;
}

/* `lookup` names an object. Looking up the full name that object answers
   reaches the same object, and so does looking up its decompiled name from
   `scope`, which declares it. */
static void ExpectNamesReachIt(const char* lookup, vpiHandle scope) {
  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)lookup, NULL);
  if (h == NULL) {
    Differ("nothing is reached", lookup);
    return;
  }
  char full[128];
  char part[128];
  strncpy(full, vpi_get_str(vpiFullName, h), sizeof full - 1);
  full[sizeof full - 1] = '\0';
  strncpy(part, vpi_get_str(vpiDecompile, h), sizeof part - 1);
  part[sizeof part - 1] = '\0';
  vpiHandle again = vpi_handle_by_name((PLI_BYTE8*)full, NULL);
  if (again == NULL || !vpi_compare_objects(h, again))
    Differ("its full name reaches another object or none", lookup);
  again = vpi_handle_by_name((PLI_BYTE8*)part, scope);
  if (again == NULL || !vpi_compare_objects(h, again))
    Differ("its decompiled name reaches another object or none", lookup);
}

int finds(const char* name) {
  return vpi_handle_by_name((PLI_BYTE8*)name, NULL) != NULL;
}

int look(void) {
  *Differences() = 0;
  Expect("Top.arr1", NULL, "Top.arr1", "arr1", "arr1", vpiArrayVar);
  Expect(
      "Top.arr1[1][9]", NULL, "Top.arr1[1][9]", "arr1[1][9]", "arr1[1][9]",
      vpiBitVar);
  Expect(
      "Top.arr1[4][15][7]", NULL, "Top.arr1[4][15][7]", "arr1[4][15][7]",
      "arr1[4][15][7]", vpiVarBit);
  Expect("Top.str1", NULL, "Top.str1", "str1", "str1", vpiStructVar);
  Expect("Top.str1.i1", NULL, "Top.str1.i1", "i1", "str1.i1", vpiIntegerVar);
  Expect(
      "Top.str1.inner1.j1", NULL, "Top.str1.inner1.j1", "j1", "str1.inner1.j1",
      vpiShortIntVar);
  Expect(
      "Top.str1.vec[5]", NULL, "Top.str1.vec[5]", "vec[5]", "str1.vec[5]",
      vpiLogicVar);
  Expect("Top.word[3]", NULL, "Top.word[3]", "word[3]", "word[3]", vpiVarBit);
  Expect(
      "Top.g[1].in_block", NULL, "Top.g[1].in_block", "in_block", NULL,
      vpiIntVar);
  Expect("Top.main.kept", NULL, "Top.main.kept", "kept", NULL, vpiIntVar);
  Expect("P::counter", NULL, "P::counter", "counter", NULL, vpiIntVar);

  /* Within a scope a part is named by the way from its variable. */
  vpiHandle top = vpi_handle_by_name((PLI_BYTE8*)"Top", NULL);
  Expect(
      "str1.inner1.b1", top, "Top.str1.inner1.b1", "b1", "str1.inner1.b1",
      vpiByteVar);
  Expect("arr1[2][10]", top, "Top.arr1[2][10]", "arr1[2][10]", NULL, vpiBitVar);

  /* From the root of the design, and by an escaped identifier. */
  Expect("$root.Top.word", NULL, "Top.word", "word", "word", vpiLogicVar);
  ExpectNothing("$root.word", top);
  if (ValueOf("Top.\\odd.name ") != 11) Differ("the value differs", "odd.name");
  if (ValueOf("Top.held.\\odd.member ") != 12)
    Differ("the value differs", "odd.member");
  ExpectNothing("Top.odd.name", NULL);
  /* An escaped identifier whose own first character is a backslash. */
  if (ValueOf("Top.\\\\slash ") != 13) Differ("the value differs", "\\slash");
  ExpectNothing("Top.\\slash ", NULL);
  /* Beside an array and a package whose own names they spell. */
  if (ValueOf("Top.\\row[2] ") != 14) Differ("the value differs", "\\row[2]");
  if (ValueOf("Top.row[2]") != 22) Differ("the value differs", "row[2]");
  if (ValueOf("Top.\\P::counter ") != 15)
    Differ("the value differs", "\\P::counter");
  if (ValueOf("P::counter") != 7) Differ("the value differs", "P::counter");
  ExpectNamesReachIt("Top.word", top);
  ExpectNamesReachIt("Top.str1.vec[5]", top);
  ExpectNamesReachIt("Top.\\odd.name ", top);
  ExpectNamesReachIt("Top.held.\\odd.member ", top);
  ExpectNamesReachIt("Top.packed_held.\\odd.bits ", top);
  ExpectNamesReachIt("Top.\\\\slash ", top);
  ExpectNamesReachIt("Top.\\row[2] ", top);
  ExpectNamesReachIt("Top.\\odd.row [1]", top);
  ExpectNamesReachIt("Top.\\begin ", top);
  ExpectNamesReachIt("Top.either.\\odd.arm ", top);
  ExpectNamesReachIt("Top.packed_either.\\odd.bits ", top);
  ExpectNamesReachIt(
      "Top.\\odd.block .\\odd.name ",
      vpi_handle_by_name((PLI_BYTE8*)"Top.\\odd.block ", NULL));
  ExpectNamesReachIt(
      "Top.\\odd.named .\\odd.name ",
      vpi_handle_by_name((PLI_BYTE8*)"Top.\\odd.named ", NULL));
  /* In a package declared escaped, one of them beginning with a backslash. */
  ExpectNamesReachIt(
      "\\odd.pkg ::plain", vpi_handle_by_name((PLI_BYTE8*)"\\odd.pkg ", NULL));
  ExpectNamesReachIt(
      "\\odd.pkg ::\\odd.name ",
      vpi_handle_by_name((PLI_BYTE8*)"\\odd.pkg ", NULL));
  ExpectNamesReachIt(
      "\\\\P ::counter", vpi_handle_by_name((PLI_BYTE8*)"\\\\P ", NULL));
  if (ValueOf("\\\\P ::counter") != 8)
    Differ("the value differs", "\\\\P ::counter");
  /* Asked, released and asked again. */
  vpi_release_handle(vpi_handle_by_name((PLI_BYTE8*)"Top.word", NULL));
  Expect("Top.word", NULL, "Top.word", "word", "word", vpiLogicVar);

  ExpectNothing("Top.word[8]", NULL);
  ExpectNothing("Top.arr1[5][9]", NULL);
  ExpectNothing("Top.str1.missing", NULL);
  ExpectNothing("Top.nothing", NULL);
  ExpectNothing("Top.str1.i1.deeper", NULL);
  return *Differences();
}
