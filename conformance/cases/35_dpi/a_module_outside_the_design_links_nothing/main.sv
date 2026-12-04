// Every declaration of one C identifier must have the same type signature (LRM
// 35.5.4), because all of them link to the one C symbol. A module the top-level
// module does not instantiate is not in the design (LRM 23.3.1, 33.5.4), so it
// links nothing, and its declarations of the same identifiers, with signatures
// that differ, take no part in the program.
module Used;
  export "DPI-C" function bump;
  function void bump(inout int v);
    v = v + 1;
  endfunction

  import "DPI-C" context function int call_bump(input int x);

  int seen = -1;
  initial seen = call_bump(41);
endmodule

module Unused;
  export "DPI-C" function bump;
  function void bump(input int v);
  endfunction

  import "DPI-C" context function int call_bump(input int x, input int y);
endmodule

module Top;
  Used u ();

  final begin
    if (u.seen !== 42) $fatal(1, "call_bump answered %0d, expected 42", u.seen);
    $display("All checks passed");
  end
endmodule
