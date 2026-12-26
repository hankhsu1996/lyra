// A package and the compilation unit are each a scope an import may be declared
// in, and the context of an import is the fully qualified name of its
// declaration minus the subroutine name (LRM Annex H.9.2). So a context import
// declared in one of them runs in that scope: `svGetScope` answers it, whoever
// makes the call and from wherever, and user data is stored under it apart from
// any other scope's (LRM Annex H.9.3). Foreign code running under another scope
// sets it with `svSetScope` before it calls an export declared there, and calls
// the export declared beside its own import once it has set the scope back (LRM
// 35.5.3).
import "DPI-C" context function void unit_keep_scope();
import "DPI-C" context function int unit_scope_is_kept();
import "DPI-C" context function void unit_put(input int token);
import "DPI-C" context function int unit_get();

export "DPI-C" function offset_by_scope;
function int offset_by_scope(input int x);
  return x + 100;
endfunction

package Pk;
  import "DPI-C" context function void package_keep_scope();
  import "DPI-C" context function int package_scope_is_kept();
  import "DPI-C" context function void package_put(input int token);
  import "DPI-C" context function int package_get();

  export "DPI-C" function offset_by_scope;
  function int offset_by_scope(input int x);
    return x + 200;
  endfunction

  function int asked_from_inside();
    return package_scope_is_kept();
  endfunction
endpackage

module Asks;
  int answer;
  initial begin
    #1;
    answer = Pk::package_scope_is_kept();
  end
endmodule

module Top;
  import "DPI-C" context function int scopes_differ();
  import "DPI-C" context function int three_answers(input int x);

  export "DPI-C" function offset_by_scope;
  function int offset_by_scope(input int x);
    return x + 300;
  endfunction

  Asks asks ();

  int from_inside;
  int from_module;
  int unit_kept;
  int differ;
  int package_token;
  int unit_token;
  int answers;

  initial begin
    Pk::package_keep_scope();
    unit_keep_scope();
    from_inside = Pk::asked_from_inside();
    from_module = Pk::package_scope_is_kept();
    unit_kept = unit_scope_is_kept();
    differ = scopes_differ();
    Pk::package_put(37);
    unit_put(41);
    package_token = Pk::package_get();
    unit_token = unit_get();
    answers = three_answers(5);
  end

  final begin
    if (from_inside !== 1)
      $fatal(1, "called in its package, the import ran in another scope");
    if (from_module !== 1)
      $fatal(1, "called from a module, the import ran in another scope");
    if (asks.answer !== 1)
      $fatal(1, "called from a second module, it ran in another scope");
    if (unit_kept !== 1)
      $fatal(1, "the compilation unit's import ran in another scope");
    if (differ !== 1)
      $fatal(1, "the package, the unit and the module are not three scopes");
    if (package_token !== 37)
      $fatal(1, "the package's user data came back as %0d, expected 37",
             package_token);
    if (unit_token !== 41)
      $fatal(1, "the unit's user data came back as %0d, expected 41",
             unit_token);
    // The unit's answer, the package's, then the module's own.
    if (answers !== 105205305)
      $fatal(1, "the three exports answered %0d, expected 105205305", answers);
    $display("All checks passed");
  end
endmodule
