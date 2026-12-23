// A port connection or a continuous assignment giving the whole of a variable
// is a process of its own (LRM 23.3.3, 10.3.2), and the standard leaves open
// whether it runs before or after the other processes the same change wakes
// (LRM 4.7). Lyra runs every such process, and those its own targets are given
// on by, before any other process the change woke, so what waits on the
// variable reads every one of its names at the value it was woken by, and a
// process waiting on the variable and on one of its names runs once a change.
//
// It holds of a name that is a variable or a net, one level down or two,
// whether the process waiting is written before the names are or after them,
// and before, while and after one of the names is forced (LRM 10.6.2), where
// the others go on as they were.
module Deep (
    input wire [7:0] i
);
endmodule

module Sink (
    input var logic [7:0] i
);
  Deep d (.i(i));
endmodule

module Top;
  logic [7:0] a = 8'd0;
  logic [7:0] v;
  wire [7:0] n;
  bit checking = 0;
  bit forced = 0;

  int runs_before = 0;
  int runs_after = 0;

  function automatic void compare(string at, logic [7:0] v, logic [7:0] n,
                                  logic [7:0] s, logic [7:0] d);
    if (!checking) return;
    if (v !== a || n !== a || s !== a)
      $fatal(1, "%s: woken by a at %0d, its names read %0d %0d %0d", at, a, v, n, s);
    if (d !== (forced ? 8'd200 : a))
      $fatal(1, "%s: woken by a at %0d, the name acted on reads %0d", at, a, d);
  endfunction

  always @(a) compare("written first", v, n, s.i, s.d.i);
  always @(a or v or n or s.i or s.d.i) runs_before++;

  assign v = a;
  assign n = v;
  Sink s (.i(a));

  always @(a) compare("written last", v, n, s.i, s.d.i);
  always @(a or v or n or s.i) runs_after++;

  task automatic change(int times);
    repeat (times) begin
      runs_before = 0;
      runs_after = 0;
      #1 a = a + 8'd1;
      #1;
      if (runs_before != 1 || runs_after != 1)
        $fatal(1, "what waits on every name ran %0d and %0d times, expected 1 1",
               runs_before, runs_after);
    end
  endtask

  initial begin
    #1 checking = 1;
    change(3);
    force s.d.i = 8'd200;
    forced = 1;
    #1;
    change(3);
    release s.d.i;
    forced = 0;
    #1;
    change(6);
    $display("All checks passed");
    $finish;
  end
endmodule
