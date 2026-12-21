/* Reaches each typedef's typespec through everything naming it and compares
   the handles; every answer that is not the one stated here is counted. */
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

/* The typespec the object `name` names relates to through `relation`. */
static vpiHandle TypespecOf(const char* name, PLI_INT32 relation) {
  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)name, NULL);
  vpiHandle typespec = h == NULL ? NULL : vpi_handle(relation, h);
  if (typespec == NULL) Differ("no typespec is reached", name);
  return typespec;
}

/* `typespec`, checked to be of `type` and named `typedef_name`. */
static void ExpectNamed(
    vpiHandle typespec, PLI_INT32 type, const char* typedef_name,
    const char* of) {
  if (typespec == NULL) return;
  if (vpi_get(vpiType, typespec) != type) Differ("the typespec's type", of);
  const char* name = vpi_get_str(vpiName, typespec);
  if (name == NULL || strcmp(name, typedef_name) != 0)
    Differ("the typespec's name", of);
}

static void ExpectSame(vpiHandle one, vpiHandle other, const char* of) {
  if (one != NULL && other != NULL && !vpi_compare_objects(one, other))
    Differ("another typespec object", of);
}

/* The typespec of the member of `typespec` named `member`. */
static vpiHandle MemberTypespec(vpiHandle typespec, const char* member) {
  vpiHandle found = NULL;
  vpiHandle members =
      typespec == NULL ? NULL : vpi_iterate(vpiTypespecMember, typespec);
  if (members == NULL) return NULL;
  for (vpiHandle at = vpi_scan(members); at != NULL; at = vpi_scan(members)) {
    const char* name = vpi_get_str(vpiName, at);
    if (found == NULL && name != NULL && strcmp(name, member) == 0)
      found = vpi_handle(vpiTypespec, at);
  }
  return found;
}

int look(void) {
  *Differences() = 0;

  /* A package's structure, through every kind of object naming it, in two
     modules, one of whose instances each hold their own parameter value. */
  vpiHandle pair = TypespecOf("Top.b.P", vpiTypespec);
  ExpectNamed(pair, vpiStructTypespec, "pair_t", "Top.b.P");
  const char* const naming_pair[] = {
      "Top.a1.P", "Top.a2.P", "Top.a1.v", "Top.a2.v", "Top.a1.typed"};
  for (size_t at = 0; at < sizeof naming_pair / sizeof *naming_pair; ++at) {
    ExpectSame(pair, TypespecOf(naming_pair[at], vpiTypespec), naming_pair[at]);
  }
  ExpectSame(pair, TypespecOf("Top.a1.T", vpiTypespec), "Top.a1.T");
  ExpectSame(pair, TypespecOf("Top.a1.T", vpiExpr), "the default of Top.a1.T");

  /* Its members, as the package declares them. */
  if (MemberTypespec(pair, "hi") == NULL || MemberTypespec(pair, "lo") == NULL)
    Differ("the members", "pair_t");

  /* A member of another package typedef's structure, and a module's typedef
     naming it as the one it aliases. */
  ExpectSame(
      pair, MemberTypespec(TypespecOf("Top.b.rec", vpiTypespec), "p"),
      "member p of rec_t");
  vpiHandle aliased = TypespecOf("Top.b.aliased", vpiTypespec);
  ExpectNamed(aliased, vpiStructTypespec, "alias_t", "Top.b.aliased");
  ExpectSame(
      pair, aliased == NULL ? NULL : vpi_handle(vpiTypedefAlias, aliased),
      "the typedef alias_t aliases");

  /* A package's enumeration, the compilation unit's vector and a class's,
     each named in two modules. */
  vpiHandle hue = TypespecOf("Top.b.hue", vpiTypespec);
  ExpectNamed(hue, vpiEnumTypespec, "hue_t", "Top.b.hue");
  ExpectSame(hue, TypespecOf("Top.a1.hue", vpiTypespec), "Top.a1.hue");
  vpiHandle unit = TypespecOf("Top.b.u", vpiTypespec);
  ExpectNamed(unit, vpiLogicTypespec, "unit_t", "Top.b.u");
  ExpectSame(unit, TypespecOf("Top.a2.u", vpiTypespec), "Top.a2.u");
  vpiHandle code = TypespecOf("Top.b.code", vpiTypespec);
  ExpectNamed(code, vpiLogicTypespec, "code_t", "Top.b.code");
  ExpectSame(code, TypespecOf("Top.a1.code", vpiTypespec), "Top.a1.code");

  /* An interface's typedef, and a module's typedef naming it through a port
     of the interface as the one it aliases. */
  vpiHandle word = TypespecOf("Top.bus.word", vpiTypespec);
  ExpectNamed(word, vpiLogicTypespec, "word_t", "Top.bus.word");
  vpiHandle through_port = TypespecOf("Top.d.held", vpiTypespec);
  ExpectNamed(through_port, vpiLogicTypespec, "port_word_t", "Top.d.held");
  ExpectSame(
      word,
      through_port == NULL ? NULL : vpi_handle(vpiTypedefAlias, through_port),
      "the typedef port_word_t aliases");

  /* A typedef of a class reports the class. */
  ExpectNamed(
      TypespecOf("Top.b.handle", vpiTypespec), vpiClassTypespec, "C",
      "Top.b.handle");

  /* A typedef of a generate block. */
  ExpectNamed(
      TypespecOf("Top.b.g.held", vpiTypespec), vpiLogicTypespec, "local_t",
      "Top.b.g.held");

  /* A module given two widths declares a typedef of each. */
  vpiHandle narrow = TypespecOf("Top.narrow.held", vpiTypespec);
  vpiHandle wide = TypespecOf("Top.wide.held", vpiTypespec);
  ExpectNamed(narrow, vpiLogicTypespec, "w_t", "Top.narrow.held");
  ExpectNamed(wide, vpiLogicTypespec, "w_t", "Top.wide.held");
  if (narrow != NULL && wide != NULL && vpi_compare_objects(narrow, wide))
    Differ("one typespec object for two widths", "w_t");

  return *Differences();
}
