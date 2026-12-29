#include "vpi_answers.h"

/* The one object `relation` lists first from `from`. */
static vpiHandle FirstOf(PLI_INT32 relation, vpiHandle from) {
  return vpi_scan(vpi_iterate(relation, from));
}

void ask(void) {
  vpiHandle top = NAMED("Top");
  vpiHandle package = NAMED("P::");
  vpiHandle several = NAMED("Top.several");
  vpiHandle block = NAMED("Top.block");
  vpiHandle count = NAMED("Top.count");
  vpiHandle bits = NAMED("Top.bits");

  /* A list of what each kind of object is related to. */
  ASK(vpi_iterate(vpiModule, NULL));
  ASK(vpi_iterate(vpiProcess, NULL));       // refused: this relation from no object is not yet supported
  ASK(vpi_iterate(vpiModule, top));
  ASK(vpi_iterate(vpiContAssign, top));     // refused: this relation from a scope is not yet supported
  ASK(vpi_iterate(vpiVariables, package));
  ASK(vpi_iterate(vpiContAssign, package)); // refused: this relation from a package is not yet supported
  ASK(vpi_iterate(vpiModule, several));
  ASK(vpi_iterate(vpiContAssign, several)); // refused: this relation from an array of instances or of blocks is not yet supported
  ASK(vpi_iterate(vpiVariables, block));
  ASK(vpi_iterate(vpiStmt, block));         // refused: this relation from a block, a subroutine, a class or a clocking block is not yet supported
  ASK(vpi_iterate(vpiBit, bits));
  ASK(vpi_iterate(vpiDriver, count));       // refused: this relation from a variable is not yet supported

  /* The one object each is related to. */
  ASK(vpi_handle(vpiScope, NULL));          // refused: this relation from no object is not yet supported
  ASK(vpi_handle(vpiModule, block));
  ASK(vpi_handle(vpiSysTfCall, top));       // refused: this relation from a scope, an array of them, a callback or a time queue is not yet supported
  ASK(vpi_handle(vpiScope, count));
  ASK(vpi_handle(vpiExpr, count));          // refused: a variable's initialization expression is not yet supported
  ASK(vpi_handle(vpiDriver, count));        // refused: this relation from a variable is not yet supported

  /* The parent of a scope, which only an element of an array has here. */
  ASK(vpi_handle(vpiParent, FirstOf(vpiModule, several)));
  ASK(vpi_handle(vpiParent, top));          // refused: the parent of a scope that is no element of an array is not yet supported
  ASK(vpi_handle(vpiParent, package));      // refused: the parent of a package is not yet supported
  ASK(vpi_handle(vpiParent, several));      // refused: the parent of an array of instances or of blocks is not yet supported
  ASK(vpi_handle(vpiParent, block));        // refused: the parent of a block, a subroutine, a class or a clocking block is not yet supported

  ASK(vpi_handle_by_index(several, 1));
  ASK(vpi_handle_by_index(top, 1));         // refused: an element, by its index, of an object that is neither a variable nor an array of instances or of blocks is not yet supported

  /* A typespec, and what it is made of. */
  vpiHandle typespec = vpi_handle(vpiTypespec, NAMED("Top.pair"));
  vpiHandle member = FirstOf(vpiTypespecMember, typespec);
  vpiHandle range = FirstOf(vpiRange, vpi_handle(vpiTypespec, bits));
  vpiHandle left = vpi_handle(vpiLeftRange, range);
  ASK(vpi_iterate(vpiDriver, typespec));    // refused: this relation from a typespec is not yet supported
  ASK(vpi_handle(vpiDriver, typespec));     // refused: this relation from a typespec is not yet supported
  ASK(vpi_handle(vpiTypespec, member));
  ASK(vpi_handle(vpiExpr, member));         // refused: the default value of a member of a typespec is not yet supported
  ASK(vpi_handle(vpiDriver, member));       // refused: this relation from a member of a typespec is not yet supported
  ASK(vpi_handle(vpiDriver, range));        // refused: this relation from a range is not yet supported
  ASK(vpi_handle(vpiDriver, left));         // refused: this relation from a constant is not yet supported
  ASK(vpi_iterate(vpiDriver, left));        // refused: this relation from a constant, a range or a member of a typespec is not yet supported

  /* The two ways a design assigns a parameter from outside. */
  vpiHandle defparam = FirstOf(vpiDefParam, top);
  vpiHandle assign = FirstOf(vpiParamAssign, NAMED("Top.set_here"));
  ASK(vpi_handle(vpiLhs, defparam));
  ASK(vpi_handle(vpiRhs, defparam));        // refused: the expression a defparam assigns is not yet supported
  ASK(vpi_handle(vpiLhs, assign));
  ASK(vpi_handle(vpiRhs, assign));          // refused: the expression a param assign assigns is not yet supported

  ASK(NAMED("Top.net"));                    // refused: a handle to a net is not yet supported
  ASK(vpi_get(vpiSize, count));
  ASK(vpi_get(vpiLineNo, count));           // refused: where an object was written is not yet supported
  ASK(vpi_get_str(vpiFile, count));         // refused: where an object was written is not yet supported
}
