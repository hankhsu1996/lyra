// One linkage name may be exported from more than one scope, so long as the
// type signatures agree; what LRM 35.4 forbids is a second export of it within
// one scope. An export may be declared in a module, a program, an interface, a
// generate block, a package or the compilation unit (LRM Annex H.9.2), so each
// of them here exports the name. The name is one global symbol, and a call
// still runs the subroutine of the scope the DPI call chain currently holds,
// which for an import is the scope declaring it (LRM 35.5.3), so each scope
// answers differently through the one symbol.
export "DPI-C" function shared_scale;
function int shared_scale(int x);
  return x * 2;
endfunction

// Declared in the same scope as the export it reaches, so the chain this
// import starts already holds that scope (LRM 35.5.3).
import "DPI-C" context function int call_shared(input int x);

function int asked_of_the_unit(int x);
  return call_shared(x);
endfunction

package Pk;
  export "DPI-C" function shared_scale;
  function int shared_scale(int x);
    return x * 3;
  endfunction

  import "DPI-C" context function int call_shared(input int x);
endpackage

package Pk2;
  export "DPI-C" function shared_scale;
  function int shared_scale(int x);
    return x * 5;
  endfunction

  import "DPI-C" context function int call_shared(input int x);
endpackage

interface Ifc;
  int factor;
  int seen = -1;

  export "DPI-C" function shared_scale;
  function int shared_scale(int x);
    return x * factor;
  endfunction

  import "DPI-C" context function int call_shared(input int x);

  initial begin
    factor = 7;
    seen   = call_shared(7);
  end
endinterface

program Prog;
  int seen = -1;

  export "DPI-C" function shared_scale;
  function int shared_scale(int x);
    return x * 19;
  endfunction

  import "DPI-C" context function int call_shared(input int x);

  initial seen = call_shared(7);

  // A module does not reach into a program (LRM 24.5), so this checks its own.
  final if (seen !== 133) $fatal(1, "Prog answered %0d, expected 133", seen);
endprogram

module Alpha;
  int factor;
  int seen = -1;

  export "DPI-C" function shared_scale;
  function int shared_scale(int x);
    return x * factor;
  endfunction

  import "DPI-C" context function int call_shared(input int x);

  initial begin
    factor = 11;
    seen   = call_shared(7);
  end
endmodule

module Beta;
  int factor;
  int seen = -1;

  export "DPI-C" function shared_scale;
  function int shared_scale(int x);
    return x * factor;
  endfunction

  import "DPI-C" context function int call_shared(input int x);

  initial begin
    factor = 13;
    seen   = call_shared(7);
  end

  if (1) begin : block
    int seen = -1;

    export "DPI-C" function shared_scale;
    function int shared_scale(int x);
      return x * 17;
    endfunction

    import "DPI-C" context function int call_shared(input int x);

    initial seen = call_shared(7);
  end
endmodule

module Top;
  int unit_seen;
  int package_seen;
  int second_package_seen;

  Alpha a ();
  Beta b ();
  Ifc i ();
  Prog p ();

  initial begin
    unit_seen = asked_of_the_unit(7);
    package_seen = Pk::call_shared(7);
    second_package_seen = Pk2::call_shared(7);
  end

  final begin
    // Answers that differ are what separates one surviving definition serving
    // every scope from one scope standing in for another.
    if (unit_seen !== 14)
      $fatal(1, "the compilation unit answered %0d, expected 14", unit_seen);
    if (package_seen !== 21)
      $fatal(1, "Pk answered %0d, expected 21", package_seen);
    if (second_package_seen !== 35)
      $fatal(1, "Pk2 answered %0d, expected 35", second_package_seen);
    if (i.seen !== 49) $fatal(1, "Ifc answered %0d, expected 49", i.seen);
    if (a.seen !== 77) $fatal(1, "Alpha answered %0d, expected 77", a.seen);
    if (b.seen !== 91) $fatal(1, "Beta answered %0d, expected 91", b.seen);
    if (b.block.seen !== 119)
      $fatal(1, "Beta's block answered %0d, expected 119", b.block.seen);
    $display("All checks passed");
  end
endmodule
