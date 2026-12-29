// A synchronous drive is a statement of any procedure (LRM 14.16), an
// always_comb among them: the procedure runs again when what the drive reads
// changes (LRM 9.2.2.2.1), and the value it drove last before an event of the
// block is what the event lands. A whole output, one bit of one, a slice of
// one, and an output reached through an interface port are each driven so.
interface Bus (
    input logic clk
);
  logic [3:0] o = 0;
  clocking cb @(posedge clk);
    output o;
  endclocking
endinterface

module Drives (
    Bus bus,
    input logic [3:0] d
);
  always_comb bus.cb.o <= ~d;
endmodule

module Top;
  logic clk = 0;
  always #10 clk = ~clk;  // rises at 10, 30

  logic [3:0] d = 4'h1;
  logic [3:0] whole = 0, bit_of = 0, slice_of = 0;
  clocking cb @(posedge clk);
    output whole, bit_of, slice_of;
  endclocking
  always_comb cb.whole <= d;
  always_comb cb.bit_of[2] <= d[1];
  always_comb cb.slice_of[3:2] <= d[1:0];

  Bus bus (clk);
  Drives drives (bus, d);

  logic [3:0] whole_at[3], bit_at[3], slice_at[3], port_at[3];
  task automatic take(int i);
    whole_at[i] = whole;
    bit_at[i] = bit_of;
    slice_at[i] = slice_of;
    port_at[i] = bus.o;
  endtask

  initial begin
    #5 d = 4'h2;
    #2 take(0);  // 7, before any event
    #4 take(1);  // 11
    #5 d = 4'h5;
    #4 d = 4'h9;
    #12 take(2);  // 32
    $finish;
  end

  function automatic void check(string what, logic [3:0] got[3],
                                logic [3:0] first, logic [3:0] second);
    if (got[0] !== 0 || got[1] !== first || got[2] !== second)
      $fatal(1, "%s was %h, %h and %h, expected 0, %h and %h", what, got[0],
             got[1], got[2], first, second);
  endfunction

  final begin
    check("the whole output", whole_at, 4'h2, 4'h9);
    check("the output driven at one bit", bit_at, 4'h4, 4'h0);
    check("the output driven at a slice", slice_at, 4'h8, 4'h4);
    check("the output reached through a port", port_at, 4'hd, 4'h6);
    $display("All checks passed");
  end
endmodule
