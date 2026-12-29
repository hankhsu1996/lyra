#include "vpi_answers.h"

/* The first entry `array` lists. */
static vpiHandle EntryOf(vpiHandle array) {
  return vpi_scan(vpi_iterate(vpiVarSelect, array));
}

void ask(void) {
  s_vpi_value value = {.format = vpiIntVal};

  vpiHandle whole = NAMED("Top.WHOLE");
  ASK(vpi_get_value(whole, &value));
  ASK(vpi_handle(vpiExpr, whole));                  // refused: a parameter's default expression is not yet supported
  ASK(NAMED("Top.WHOLE[0]"));                       // refused: a select of a parameter is not yet supported

  vpiHandle several = NAMED("Top.SEVERAL");
  ASK(vpi_get(vpiSize, several));
  ASK(vpi_handle_by_index(several, 0));             // refused: a select of a parameter is not yet supported
  ASK(vpi_get(vpiSize, NAMED("Top.QUEUED")));       // refused: how many elements a parameter holds is not yet supported

  vpiHandle numbered = EntryOf(NAMED("Top.by_number"));
  ASK(vpi_get_str(vpiName, numbered));
  ASK(vpi_handle(vpiIndex, numbered));
  vpiHandle spelled = EntryOf(NAMED("Top.by_text"));
  ASK(vpi_get_str(vpiName, spelled));
  ASK(vpi_handle(vpiIndex, spelled));               // refused: the index of an entry of an associative array indexed by a string, a class, a chandle or a value wider than 64 bits is not yet supported
  vpiHandle keyed = EntryOf(NAMED("Top.by_object"));
  ASK(vpi_get_str(vpiName, keyed));                 // refused: the name of an entry of an associative array indexed by a class or a chandle is not yet supported

  ASK(vpi_iterate(vpiVarSelect, NAMED("Top.wild"))); // refused: listing the entries of an associative array with a wildcard index is not yet supported
  ASK(NAMED("Top.wild[3]"));
  ASK(NAMED("Top.wild[-3]"));
  ASK(NAMED("Top.wild[-5000000000]"));              // refused: a negative index wider than 32 bits of an associative array with a wildcard index is not yet supported
  ASK(NAMED("Top.wild[99999999999999999999999]"));  // refused: an index of an associative array with a wildcard index that no 64-bit integer holds is not yet supported
}
