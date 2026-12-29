// @top: Top PulledTop
//
// An input port of a module, interface or program that an instance leaves
// unconnected is pulled up under `unconnected_drive pull1 and pulled down
// under pull0, instead of the normal default, and the directive in force where
// the design element is written is the one that governs it (LRM 22.9). A pull
// places its value at pull strength on every bit (LRM 28.10), so a driver of
// any stronger strength outranks it (LRM 28.12.1), and a port the instance
// connects is not pulled at all. An input with a default takes the default
// where the connection is omitted, and is pulled where a named connection
// leaves it explicitly empty (LRM 23.2.2.4, 23.3.2.1, 23.3.2.2). `resetall and
// `nounconnected_drive end the pull (LRM 22.3, 22.9). An output or an inout
// is never pulled.
package pull_pkg;
  typedef struct {
    logic [1:0] a;
    logic b;
  } pair_t;
endpackage

`unconnected_drive pull0
`unconnected_drive pull1
module Up (
    input wire a,
    input wire [3:0] v,
    input var logic [1:0] w,
    input var bit [2:0] b,
    input wire logic [1:0] elems[2],
    input wire pull_pkg::pair_t s,
    input var int n,
    // A tri0 net drives itself with 0 at pull strength, which meets the pull's
    // 1 at the same strength (LRM 28.15.1, 28.12.2).
    input tri0 t0,
    input wire d = 1'b0
);
endmodule

// A driver inside the module outranks the pull on the input it drives.
module Driven (input wire a);
  assign a = 1'b0;
endmodule

// A port naming part of a declaration pulls only the bits it names.
module Part (.p(x[1:0]));
  input wire [3:0] x;
endmodule

// A port naming part of a variable pulls only the bits it names, and the
// rest of the variable is left to its other writers.
module PartOfVar (.p(x[1:0]));
  input var logic [3:0] x;
  initial #1 x[3:2] = 2'b01;
endmodule

// A port bundling two declarations pulls both.
module Bundle (.p({hi, lo}));
  input wire hi;
  input wire lo;
endmodule

// A port of an ANSI header joining a net and a part of a variable pulls each.
module Joined (input .p({joined_net, joined_variable[1:0]}));
  wire joined_net;
  logic [3:0] joined_variable;
endmodule

module Ends (output wire o, inout wire io);
endmodule

interface UpIf (input wire clk);
endinterface

program UpProg (input wire p);
  initial begin
    #1;
    if (p !== 1'b1) $fatal(1, "a program's unconnected input read %b, expected 1", p);
  end
endprogram

// A top-level module is instantiated once with no connection list (LRM
// 23.3.1), so each of its inputs is omitted: one with a default takes it, and
// every other is unconnected. A default gives a value no pull could.
module PulledTop (
    input wire t,
    input var logic [1:0] tv,
    input wire td = 1'b0,
    input var real tr = 1.5
);
endmodule
`nounconnected_drive

`unconnected_drive pull0
module Down (input wire a, input wire [3:0] v, input var logic [1:0] w);
endmodule
`resetall

module Plain (input wire a);
endmodule

`unconnected_drive pull1
module Leaf (input wire a);
endmodule
`nounconnected_drive

module Top;
  logic [3:0] src = 4'h5;

  Up none ();
  Up named (.a(), .v(), .w(), .b(), .elems(), .s(), .n(), .t0(), .d());
  Up omitted (.v(src));
  Up ordered (, , , , , , , , );
  Up connected (.a(1'b0), .v(src), .w(2'b01), .b(3'b010), .d(1'b0));
  Up floating (.a(1'bz), .v(4'bz10z));
  Up arr[1:0] ();
  Driven driven ();
  Part part ();
  PartOfVar part_of_var ();
  Bundle bundle ();
  Joined joined ();
  Ends ends ();
  UpIf up_if ();
  UpProg up_prog ();
  Down down ();
  Plain plain ();
  Leaf leaf ();

  final begin
    if (none.a !== 1'b1) $fatal(1, "no connection list: a read %b, expected 1", none.a);
    if (none.v !== 4'b1111) $fatal(1, "no connection list: v read %b, expected 1111", none.v);
    if (none.w !== 2'b11) $fatal(1, "no connection list: w read %b, expected 11", none.w);
    if (none.b !== 3'b111) $fatal(1, "no connection list: b read %b, expected 111", none.b);
    if (none.elems[0] !== 2'b11 || none.elems[1] !== 2'b11)
      $fatal(1, "no connection list: elems read %b %b, expected 11 11", none.elems[0],
             none.elems[1]);
    if (none.s.a !== 2'b11 || none.s.b !== 1'b1)
      $fatal(1, "no connection list: s read %b %b, expected 11 1", none.s.a, none.s.b);
    if (none.n !== -1) $fatal(1, "no connection list: n read %0d, expected -1", none.n);
    if (none.t0 !== 1'bx)
      $fatal(1, "a tri0 input pulled up read %b, expected x", none.t0);
    if (none.d !== 1'b0) $fatal(1, "an omitted input with a default read %b, expected 0", none.d);

    if (named.a !== 1'b1 || named.v !== 4'b1111 || named.w !== 2'b11 || named.b !== 3'b111)
      $fatal(1, "empty named connections read %b %b %b %b, expected 1 1111 11 111", named.a,
             named.v, named.w, named.b);
    if (named.d !== 1'b1)
      $fatal(1, "an input with a default left empty by name read %b, expected 1", named.d);

    if (omitted.a !== 1'b1 || omitted.v !== 4'h5)
      $fatal(1, "a named list omitting a read %b %h, expected 1 5", omitted.a, omitted.v);

    if (ordered.a !== 1'b1 || ordered.v !== 4'b1111 || ordered.w !== 2'b11)
      $fatal(1, "empty ordered positions read %b %b %b, expected 1 1111 11", ordered.a,
             ordered.v, ordered.w);
    if (ordered.d !== 1'b0)
      $fatal(1, "an input with a default at an empty position read %b, expected 0", ordered.d);

    if (connected.a !== 1'b0 || connected.v !== 4'h5 || connected.w !== 2'b01 ||
        connected.b !== 3'b010 || connected.d !== 1'b0)
      $fatal(1, "connected inputs read %b %h %b %b %b, expected 0 5 01 010 0", connected.a,
             connected.v, connected.w, connected.b, connected.d);
    if (floating.a !== 1'bz || floating.v !== 4'bz10z)
      $fatal(1, "inputs connected to z read %b %b, expected z z10z", floating.a, floating.v);

    if (arr[0].a !== 1'b1 || arr[1].v !== 4'b1111)
      $fatal(1, "an instance array's elements read %b %b, expected 1 1111", arr[0].a,
             arr[1].v);
    if (driven.a !== 1'b0)
      $fatal(1, "an input driven inside its module read %b, expected 0", driven.a);
    if (part.x !== 4'bzz11) $fatal(1, "a port naming part of x read %b, expected zz11", part.x);
    if (part_of_var.x !== 4'b0111)
      $fatal(1, "a port naming part of a variable read %b, expected 0111", part_of_var.x);
    if (bundle.hi !== 1'b1 || bundle.lo !== 1'b1)
      $fatal(1, "a bundling port read %b %b, expected 1 1", bundle.hi, bundle.lo);
    if (joined.joined_net !== 1'b1 || joined.joined_variable !== 4'bxx11)
      $fatal(1, "a joining port read %b %b, expected 1 xx11", joined.joined_net,
             joined.joined_variable);
    if (ends.o !== 1'bz || ends.io !== 1'bz)
      $fatal(1, "an unconnected output and inout read %b %b, expected z z", ends.o, ends.io);
    if (up_if.clk !== 1'b1)
      $fatal(1, "an interface's unconnected input read %b, expected 1", up_if.clk);
    if (PulledTop.t !== 1'b1 || PulledTop.tv !== 2'b11)
      $fatal(1, "a top-level module's inputs read %b %b, expected 1 11", PulledTop.t,
             PulledTop.tv);
    if (PulledTop.td !== 1'b0 || PulledTop.tr != 1.5)
      $fatal(1, "a top-level module's inputs with defaults read %b %f, expected 0 1.5",
             PulledTop.td, PulledTop.tr);

    if (down.a !== 1'b0 || down.v !== 4'b0000 || down.w !== 2'b00)
      $fatal(1, "inputs pulled down read %b %b %b, expected 0 0000 00", down.a, down.v,
             down.w);
    if (plain.a !== 1'bz) $fatal(1, "an input after `resetall read %b, expected z", plain.a);
    if (leaf.a !== 1'b1)
      $fatal(1, "an input between the directives read %b, expected 1", leaf.a);
    $display("All checks passed");
  end
endmodule
