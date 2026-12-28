/* Reaches each parameter by name and compares what it answers; every answer
   that is not the one stated here is counted. */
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

/* The object `name` names, checked to be of `type` and to answer `name` as
   its full name. */
static vpiHandle Expect(const char* name, PLI_INT32 type) {
  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)name, NULL);
  if (h == NULL) {
    Differ("nothing is reached", name);
    return NULL;
  }
  const char* full = vpi_get_str(vpiFullName, h);
  if (full == NULL || strcmp(full, name) != 0) Differ("the full name", name);
  if (vpi_get(vpiType, h) != type) Differ("the type", name);
  return h;
}

static void ExpectInt(const char* name, int expected) {
  vpiHandle h = Expect(name, vpiParameter);
  if (h == NULL) return;
  s_vpi_value value = {.format = vpiIntVal};
  vpi_get_value(h, &value);
  if (vpi_chk_error(NULL) != 0 || value.value.integer != expected)
    Differ("the value", name);
}

static void ExpectText(
    const char* name, PLI_INT32 format, const char* expected) {
  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)name, NULL);
  if (h == NULL) return;
  s_vpi_value value = {.format = format};
  vpi_get_value(h, &value);
  if (vpi_chk_error(NULL) != 0 || value.value.str == NULL ||
      strcmp(value.value.str, expected) != 0)
    Differ("the value as text", name);
}

static void ExpectProperty(
    const char* name, PLI_INT32 property, PLI_INT32 expected,
    const char* what) {
  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)name, NULL);
  if (h != NULL && vpi_get(property, h) != expected) Differ(what, name);
}

static int Bound(vpiHandle h, PLI_INT32 relation) {
  vpiHandle bound = h == NULL ? NULL : vpi_handle(relation, h);
  if (bound == NULL) return -1000;
  s_vpi_value value = {.format = vpiIntVal};
  vpi_get_value(bound, &value);
  return value.value.integer;
}

static void ExpectTypespec(
    vpiHandle h, PLI_INT32 relation, PLI_INT32 type, const char* what,
    const char* of) {
  vpiHandle typespec = h == NULL ? NULL : vpi_handle(relation, h);
  if (typespec == NULL || vpi_get(vpiType, typespec) != type) Differ(what, of);
}

/* Whether `type` is a constant type an integral value may be written as
   (the vpiConstType values of Annex M). */
static int IsIntegralConstType(PLI_INT32 type) {
  return type == vpiDecConst || type == vpiBinaryConst || type == vpiOctConst ||
         type == vpiHexConst || type == vpiIntConst;
}

int look(void) {
  *Differences() = 0;

  /* Instances of one module, each given its value its own way. */
  ExpectInt("Top.c.N", 5);
  ExpectInt("Top.d.N", 9);
  ExpectInt("Top.e.N", 3);
  ExpectInt("Top.f.N", 11);
  ExpectInt("Top.c.TWICE", 10);
  ExpectInt("Top.f.TWICE", 22);
  ExpectInt("Top.e.W", 7);
  ExpectInt("Top.DEPTH", 4);
  ExpectInt("Top.UNTYPED", 12);
  ExpectInt("Top.SIGNED_ONLY", -2);
  ExpectInt("Top.NIBBLE", 9);
  ExpectInt("Top.HUE", 1);
  ExpectInt("Top.PAIR", 0x3C);
  ExpectInt("Top.SHIFTED", -3);
  ExpectInt("Top.MASK", 0xA5);
  ExpectInt("P::WIDTH", 24);

  /* What a value is in every format it is held in. */
  ExpectText("Top.MASK", vpiBinStrVal, "10100101");
  ExpectText("Top.MASK", vpiHexStrVal, "a5");
  ExpectText("Top.LABEL", vpiStringVal, "top");
  ExpectText("P::NAME", vpiStringVal, "pkg");
  vpiHandle scale = Expect("Top.SCALE", vpiParameter);
  if (scale != NULL) {
    s_vpi_value value = {.format = vpiRealVal};
    vpi_get_value(scale, &value);
    if (vpi_chk_error(NULL) != 0 || value.value.real != 1.5)
      Differ("the value", "Top.SCALE");
  }
  Expect("Top.LABEL", vpiParameter);
  Expect("P::NAME", vpiParameter);

  /* A spec param is an object of its own type with a value. */
  vpiHandle sp = Expect("Top.SP", vpiSpecParam);
  if (sp != NULL) {
    s_vpi_value value = {.format = vpiIntVal};
    vpi_get_value(sp, &value);
    if (vpi_chk_error(NULL) != 0 || value.value.integer != 3)
      Differ("the value", "Top.SP");
  }

  /* Properties. */
  ExpectProperty("Top.DEPTH", vpiLocalParam, 1, "local");
  ExpectProperty("Top.c.TWICE", vpiLocalParam, 1, "local");
  ExpectProperty("P::NAME", vpiLocalParam, 1, "local");
  ExpectProperty("Top.MASK", vpiLocalParam, 0, "local");
  ExpectProperty("Top.c.N", vpiLocalParam, 0, "local");
  ExpectProperty("Top.c.T", vpiLocalParam, 0, "local");
  ExpectProperty("Top.SCALE", vpiConstType, vpiRealConst, "the constant type");
  ExpectProperty(
      "Top.LABEL", vpiConstType, vpiStringConst, "the constant type");
  const char* const integral[] = {
      "Top.MASK", "Top.c.N", "Top.UNTYPED", "Top.HUE", "Top.PAIR"};
  for (size_t at = 0; at < sizeof integral / sizeof *integral; ++at) {
    vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)integral[at], NULL);
    if (h != NULL && !IsIntegralConstType(vpi_get(vpiConstType, h)))
      Differ("the constant type", integral[at]);
  }
  Expect("Top.OPEN", vpiParameter);
  Expect("Top.UNTYPED_OPEN", vpiParameter);
  ExpectProperty("Top.SHIFTED", vpiSigned, 1, "signed");
  ExpectProperty("Top.c.N", vpiSigned, 1, "signed");
  ExpectProperty("Top.MASK", vpiSigned, 0, "signed");
  ExpectProperty("Top.MASK", vpiSize, 8, "the size");
  ExpectProperty("Top.SHIFTED", vpiSize, 8, "the size");
  ExpectProperty("Top.c.N", vpiSize, 32, "the size");
  ExpectProperty("Top.PAIR", vpiSize, 8, "the size");

  vpiHandle shifted = vpi_handle_by_name((PLI_BYTE8*)"Top.SHIFTED", NULL);
  if (Bound(shifted, vpiLeftRange) != 15 || Bound(shifted, vpiRightRange) != 8)
    Differ("the bounds", "Top.SHIFTED");
  vpiHandle mask = vpi_handle_by_name((PLI_BYTE8*)"Top.MASK", NULL);
  if (Bound(mask, vpiLeftRange) != 7 || Bound(mask, vpiRightRange) != 0)
    Differ("the bounds", "Top.MASK");
  vpiHandle untyped = vpi_handle_by_name((PLI_BYTE8*)"Top.UNTYPED", NULL);
  if (untyped != NULL && (vpi_handle(vpiLeftRange, untyped) != NULL ||
                          vpi_handle(vpiRightRange, untyped) != NULL))
    Differ("a range it does not declare", "Top.UNTYPED");
  vpiHandle signed_only =
      vpi_handle_by_name((PLI_BYTE8*)"Top.SIGNED_ONLY", NULL);
  if (signed_only != NULL && vpi_handle(vpiLeftRange, signed_only) != NULL)
    Differ("a range it does not declare", "Top.SIGNED_ONLY");
  vpiHandle nibble = vpi_handle_by_name((PLI_BYTE8*)"Top.NIBBLE", NULL);
  if (Bound(nibble, vpiLeftRange) != 3 || Bound(nibble, vpiRightRange) != 0)
    Differ("the bounds", "Top.NIBBLE");
  vpiHandle n = vpi_handle_by_name((PLI_BYTE8*)"Top.c.N", NULL);
  if (n != NULL && vpi_handle(vpiLeftRange, n) != NULL)
    Differ("a range it does not declare", "Top.c.N");

  ExpectTypespec(
      mask, vpiTypespec, vpiLogicTypespec, "the typespec", "Top.MASK");
  ExpectTypespec(
      vpi_handle_by_name((PLI_BYTE8*)"Top.HUE", NULL), vpiTypespec,
      vpiEnumTypespec, "the typespec", "Top.HUE");
  ExpectTypespec(
      vpi_handle_by_name((PLI_BYTE8*)"Top.PAIR", NULL), vpiTypespec,
      vpiStructTypespec, "the typespec", "Top.PAIR");
  ExpectTypespec(
      scale, vpiTypespec, vpiRealTypespec, "the typespec", "Top.SCALE");

  /* A type parameter: its settled type, and the type it defaults to. */
  vpiHandle t = Expect("Top.c.T", vpiTypeParameter);
  vpiHandle overridden = Expect("Top.g.T", vpiTypeParameter);
  ExpectTypespec(t, vpiTypespec, vpiByteTypespec, "the typespec", "Top.c.T");
  ExpectTypespec(
      overridden, vpiTypespec, vpiShortIntTypespec, "the typespec", "Top.g.T");
  ExpectTypespec(
      overridden, vpiExpr, vpiByteTypespec, "the default type", "Top.g.T");
  if (t != NULL) {
    const char* name = vpi_get_str(vpiName, t);
    if (name == NULL || strcmp(name, "T") != 0) Differ("the name", "Top.c.T");
  }

  /* A parameter is a constant. */
  if (mask != NULL) {
    s_vpi_value written = {.format = vpiIntVal};
    written.value.integer = 1;
    vpi_put_value(mask, &written, NULL, vpiNoDelay);
    if (vpi_chk_error(NULL) == 0) Differ("a write succeeds", "Top.MASK");
    s_vpi_value value = {.format = vpiIntVal};
    vpi_get_value(mask, &value);
    if (value.value.integer != 0xA5) Differ("a write changed it", "Top.MASK");
  }
  return *Differences();
}
