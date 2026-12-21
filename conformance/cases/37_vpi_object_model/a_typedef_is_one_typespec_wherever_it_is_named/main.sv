// A typedef declares one typespec, an object of the scope declaring it (LRM
// 37.10 detail 1, 37.11 detail 5), and whatever names the typedef relates to
// that one object (LRM 37.25): a parameter each instance holds alike or each
// holds its own, a variable, a type parameter set to the typedef or
// defaulting to it and a variable declared with that type parameter, a member
// of another typedef's structure, and a typedef naming the typedef as the one
// it aliases. So two handles reaching it through any of these, from any
// instance of any module, refer to the same object (LRM 38.3). A typedef is
// declared in a package, in the compilation unit, in a class, in an interface
// and named through a port of it (LRM 25.10), in a module, in a generate block
// of one; a module given another parameter value declares its own. A typedef of
// a class reports the class (LRM 37.32), and one nothing names is still
// declared.
package pkg;
  typedef struct packed {
    logic [3:0] hi;
    logic [3:0] lo;
  } pair_t;
  typedef enum logic [1:0] {
    RED,
    GREEN,
    BLUE
  } hue_t;
  typedef struct {
    int n;
    pair_t p;
  } rec_t;
  typedef pair_t unnamed_t[2];
endpackage

typedef logic [5:0] unit_t;

class C;
  typedef logic [6:0] code_t;
endclass

interface bus_if;
  typedef logic [2:0] word_t;
  word_t word;
endinterface

module D (
    bus_if port
);
  typedef port.word_t port_word_t;
  port_word_t held;
endmodule

module A #(
    parameter pkg::pair_t P = '0,
    parameter type T = pkg::pair_t
) ();
  pkg::pair_t v;
  pkg::hue_t hue;
  unit_t u;
  C::code_t code;
  T typed;
endmodule

module B ();
  typedef pkg::pair_t alias_t;
  typedef C handle_t;
  handle_t handle;
  parameter pkg::pair_t P = '{4'h1, 4'h2};
  pkg::hue_t hue;
  pkg::rec_t rec;
  alias_t aliased;
  unit_t u;
  C::code_t code;
  if (1) begin : g
    typedef logic [1:0] local_t;
    local_t held;
  end
endmodule

module Wide #(
    parameter int W = 4
) ();
  typedef logic [W-1:0] w_t;
  w_t held;
endmodule

module Top;
  import "DPI-C" context function int look();

  A #(.P('{4'h1, 4'h2})) a1 ();
  A #(.P('{4'h3, 4'h4})) a2 ();
  B b ();
  Wide #(4) narrow ();
  Wide #(8) wide ();
  bus_if bus ();
  D d (.port(bus));

  int differences = -1;

  initial #1 differences = look();

  final begin
    if (differences !== 0)
      $fatal(1, "the typespecs differ in %0d answers", differences);
    $display("All checks passed");
  end
endmodule
