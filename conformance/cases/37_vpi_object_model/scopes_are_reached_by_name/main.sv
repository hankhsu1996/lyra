// `vpi_handle_by_name` reaches a scope by the full name it answers, or by a
// name relative to a scope it is handed and only within it (LRM 38.21): an
// instance, an element of an instance array and of a loop generate, an
// unnamed generate block by the name LRM 27.6 gives it, a named block of a
// process or of a task, one inside a block the source gave no name from that
// block alone (LRM 9.3.4), an escaped identifier, and a task a package
// declares. A full name may begin with `$root` (LRM 23.3.1, 23.6), which names
// nothing alone, nor within a scope handed in. Where the blocks of a
// conditional generate share a name it reaches the one built (LRM 27.5), and
// an index is the one the source gives the element, a negative one included.
// Two instances of one module built with different parameters each answer for
// what they built. A name that names nothing is answered with no handle, and
// so is one naming what the compilation unit's scope declares or what an
// import makes visible (LRM 37.10 detail 6), a block of a conditional generate
// that was not built, a block of a loop generate at a value the loop skipped,
// an element of an instance array at too few or too many indices, and a named
// block at an index. Each scope's full name is the hierarchical name `%m`
// prints inside it (LRM 21.2.1.5, 37.10), so the design hands what `%m` printed
// and the foreign half asks for the full name of what it reaches.
package P;
  import "DPI-C" context function void keep(string written, string name);
  task automatic pt();
    keep($sformatf("%m"), "P::pt");
  endtask
endpackage

task automatic unit_task();
endtask

module Leaf;
  import "DPI-C" context function void keep(string written, string name);
  initial keep($sformatf("%m"), "");
endmodule

module Empty;
endmodule

module Sized #(
    parameter int N = 1
);
  for (genvar i = 0; i < N; i++) begin : g
    Empty l ();
  end
endmodule

module Top;
  import P::*;
  import "DPI-C" context function void keep(string written, string name);
  import "DPI-C" context function int look();

  Leaf u[1:0] ();
  Leaf \esc.name ();
  for (genvar i = 0; i < 2; i++) begin : g
    Leaf l ();
  end
  if (1) begin
    Leaf in_unnamed ();
  end
  if (0) begin : either
    Empty passed_over ();
  end else begin : either
    Empty taken ();
  end
  if (0) begin : unbuilt
    Empty e ();
  end
  for (genvar i = 0; i < 6; i += 2) begin : apart
    Empty l ();
  end
  Empty grid[0:1][0:2] ();
  Empty down[1:-2] ();
  for (genvar i = -4; i < 0; i += 2) begin : below
    Empty l ();
  end
  Sized #(1) one ();
  Sized #(3) three ();

  task t;
    begin : in_task
      keep($sformatf("%m"), "Top.t.in_task");
    end
  endtask

  int differences = -1;

  initial begin
    int x;
    begin : deep
    end
  end

  initial begin : main
    begin : inner
      keep($sformatf("%m"), "Top.main.inner");
    end
    t();
    P::pt();
    #1 differences = look();
  end

  final begin
    if (differences !== 0)
      $fatal(1, "the lookup found %0d differences", differences);
    $display("All checks passed");
  end
endmodule
