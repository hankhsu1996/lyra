// A parameter, a type parameter and a spec param are objects reached by name
// (LRM 37.28, 37.10), a package's by the package's name and `::` (LRM 37.10
// detail 5). A value parameter reads the value it has at the end of
// elaboration in its own instance (detail 1): instances of one module hold
// the value each was given -- by name, by position, by its default, by a
// defparam (LRM 23.10) -- whether or not anything in the module reads it, and
// a localparam computed from it follows it. A parameter answers whether it is
// local, its constant type, its sign and size, its typespec, and the bounds of
// a range it declares, none where it declares none (detail 5). A type
// parameter's typespec is the type it has at the end of elaboration, and its
// expression the type its declaration defaults to (details 2, 3). A
// parameter is a constant, so a write to it fails and leaves it as it was. One
// holding `$` (LRM 6.20.2.1) is an object as any other is.
package P;
  parameter int WIDTH = 24;
  localparam string NAME = "pkg";
endpackage

typedef enum logic [1:0] {
  RED,
  GREEN,
  BLUE
} color_t;
typedef struct packed {
  logic [3:0] hi;
  logic [3:0] lo;
} pair_t;

module Child #(
    parameter int N = 3,
    parameter type T = byte,
    parameter W = 7
) ();
  localparam int TWICE = N * 2;
  T held;
endmodule

module Top;
  import "DPI-C" context function int look();

  parameter logic [7:0] MASK = 8'hA5;
  parameter real SCALE = 1.5;
  parameter string LABEL = "top";
  parameter color_t HUE = GREEN;
  parameter pair_t PAIR = '{4'h3, 4'hC};
  parameter UNTYPED = 12;
  parameter signed SIGNED_ONLY = -2;
  parameter [3:0] NIBBLE = 9;
  parameter logic signed [15:8] SHIFTED = -8'sd3;
  parameter int OPEN = $;
  parameter UNTYPED_OPEN = $;
  localparam int DEPTH = 4;
  specparam SP = 3;

  Child #(.N(5)) c ();
  Child #(9) d ();
  Child e ();
  Child f ();
  defparam f.N = 11;
  Child #(.T(shortint)) g ();

  int differences = -1;

  initial #1 differences = look();

  final begin
    if (differences !== 0)
      $fatal(1, "the parameters differ in %0d answers", differences);
    $display("All checks passed");
  end
endmodule
