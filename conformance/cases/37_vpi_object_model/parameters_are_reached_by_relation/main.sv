// A scope's parameters are reached by its relation to them, value and type
// parameters both (LRM 37.28, 37.10, 37.12), its spec params by theirs: a
// module's, an interface's, a package's, a block of a loop generate's, each
// block holding its own value (LRM 27.4), a named block's and a task's. An
// instance and an instance array reach the param assigns that override their
// parameters (LRM 37.11, 37.28), each saying whether it named the parameter,
// the parameter it overrides (detail 4), and for a type parameter the type it
// assigns -- none for a covergroup's type, which no typespec describes, though
// the type parameter given it is still an object; the module holding a
// defparam reaches it, and the defparam the parameter it sets (LRM 23.10.1).
// Each of these is related back to the scope declaring it.
package P;
  parameter int WIDTH = 24;
  localparam string NAME = "pkg";
endpackage

interface Bus #(
    parameter int LANES = 8
) ();
endinterface

module Child #(
    parameter int N = 3,
    parameter type T = byte
) ();
  localparam int TWICE = N * 2;
endmodule

module Top;
  import "DPI-C" context function int look();

  parameter int A = 1;
  localparam int B = 2;
  specparam SP = 3;

  Bus #(16) bus ();
  Child #(.N(5)) c ();
  Child #(9) d ();
  Child e ();
  Child f ();
  defparam f.N = 11;
  Child #(.T(shortint)) g ();
  Child #(.N(4)) arr[2] ();

  logic clk;
  covergroup cg @(posedge clk);
    coverpoint clk;
  endgroup
  Child #(.T(cg)) h ();

  for (genvar i = 0; i < 2; i++) begin : blocks
    localparam int K = i * 3;
  end

  task automatic t;
    localparam int TL = 6;
  endtask

  int differences = -1;

  initial begin : main
    localparam int BL = 2;
    #1 differences = look();
  end

  final begin
    if (differences !== 0)
      $fatal(1, "the relations differ in %0d answers", differences);
    $display("All checks passed");
  end
endmodule
