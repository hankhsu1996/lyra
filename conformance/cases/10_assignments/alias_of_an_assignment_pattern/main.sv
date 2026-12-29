// An assignment pattern of nets is a net lvalue (LRM A.8.5), so an alias takes
// one among its members (LRM 10.11). Each net it names is the part of the other
// members its element stands for, whichever side drives it.
module Top;
  typedef logic [1:0] Pair;

  typedef struct packed {
    logic [1:0] high;
    logic low;
  } Packed;

  typedef struct {
    logic [1:0] first;
    logic last;
  } Unpacked;

  wire [1:0] v;
  wire a, b;
  alias v = Pair'{a, b};
  assign v[1] = 1'b1;
  assign b = 1'b0;

  wire Packed s;
  wire [3:0] c;
  wire d;
  alias Packed'{{c[0], c[3]}, d} = s;
  assign s.high = 2'b01;
  assign d = 1'b1;

  wire Unpacked u;
  wire [1:0] e;
  wire f;
  alias u = Unpacked'{e, f};
  assign u.first = 2'b10;
  assign f = 1'b0;

  typedef logic Two[2];
  wire Two elements;
  wire g, h;
  alias elements = Two'{g, h};
  assign elements[0] = 1'b1;
  assign h = 1'b0;

  initial begin
    #1;
    if (v !== 2'b10 || a !== 1'b1) $fatal(1, "v was %b and a %b, expected 10 1", v, a);
    if (c !== 4'b1zz0 || s !== 3'b011)
      $fatal(1, "c was %b and s %b, expected 1zz0 011", c, s);
    if (e !== 2'b10 || u.last !== 1'b0)
      $fatal(1, "e was %b and u.last %b, expected 10 0", e, u.last);
    if (g !== 1'b1 || elements[1] !== 1'b0)
      $fatal(1, "g was %b and elements[1] %b, expected 1 0", g, elements[1]);
    $display("All checks passed");
  end
endmodule
