// A `force` decides what its target holds until its `release` (LRM 10.6.2),
// whichever of its names the statement writes and wherever the statement
// stands: the variable a `ref` port is connected to, the net on the other side
// of a port, and what an interface's modport gives a name of its own (LRM
// 25.5.4), from a module beside it or a class's method. What is assigned from
// the target in the same module, from the very inputs the target's own driver
// reads, follows the value it then shows.
interface Bus;
  logic a = 0, b = 0;
  logic both, either_way;
  wire sum;
  assign both = a & b;
  assign either_way = both | (a & b);
  assign sum = both ^ a ^ b;
  modport Side (ref .meet(both), input sum);
endinterface

module ForcesByModport (Bus.Side side);
  task automatic hold_high();
    force side.meet = 1;
  endtask
  task automatic end_it();
    release side.meet;
  endtask
endmodule

module ForcesByRefPort (ref logic shared);
  task automatic hold_high();
    force shared = 1;
  endtask
  task automatic end_it();
    release shared;
  endtask
endmodule

module ForcesByNetPort (inout wire pin);
  task automatic hold_high();
    force pin = 1;
  endtask
  task automatic end_it();
    release pin;
  endtask
endmodule

module Work (input logic a, b);
  logic x, y, kept, follows_kept;
  wire n, m;
  assign x = a & b;
  assign y = x | (a & b);
  assign n = a & b;
  assign m = n ^ (a & b);
  always_comb kept = a & b;
  always_comb follows_kept = kept ^ (a & b);

  ForcesByRefPort by_ref (.shared(x));
  ForcesByNetPort by_net (.pin(n));
endmodule

module Top;
  logic a = 0, b = 0;
  Work w (a, b);
  Work untouched (a, b);
  Bus bus ();
  ForcesByModport by_modport (bus);

  class Driver;
    task hold_low();
      force w.kept = 0;
    endtask
    function void give_back();
      release w.kept;
    endfunction
  endclass
  Driver driver = new;

  task automatic check(string at, logic [5:0] expected);
    logic both = a & b;
    if ({w.x, w.y, w.n, w.m, w.kept, w.follows_kept} !== expected)
      $fatal(1, "%s: x=%b y=%b n=%b m=%b kept=%b follows=%b", at,
             w.x, w.y, w.n, w.m, w.kept, w.follows_kept);
    if ({untouched.x, untouched.y, untouched.n, untouched.m, untouched.kept,
         untouched.follows_kept} !== {both, both, both, 1'b0, both, 1'b0})
      $fatal(1, "%s: the other instance changed", at);
  endtask

  task automatic check_bus(string at, logic [2:0] expected);
    if ({bus.both, bus.either_way, bus.sum} !== expected)
      $fatal(1, "%s: both=%b either_way=%b sum=%b", at,
             bus.both, bus.either_way, bus.sum);
  endtask

  initial begin
    #1 check("both low", 6'b000000);
    w.by_ref.hold_high();
    #1 check("x forced through the ref port", 6'b110000);
    a = 1;
    #1 check("a high under that force", 6'b110000);
    w.by_ref.end_it();
    a = 0;
    #1 a = 1;
    #1 check("x driven again", 6'b000000);

    w.by_net.hold_high();
    #1 check("n forced through the port", 6'b001100);
    b = 1;
    #1 check("b high under that force", 6'b111010);
    w.by_net.end_it();
    #1 check("n driven again", 6'b111010);

    driver.hold_low();
    #1 check("kept forced by a method", 6'b111001);
    b = 0;
    #1 check("b low under that force", 6'b000000);
    driver.give_back();
    b = 1;
    #1 check("kept assigned again", 6'b111010);

    bus.a = 1;
    #1 check_bus("a high", 3'b001);
    by_modport.hold_high();
    #1 check_bus("both forced through the modport", 3'b110);
    bus.b = 1;
    #1 check_bus("b high under that force", 3'b111);
    by_modport.end_it();
    bus.b = 0;
    #1 check_bus("both driven again", 3'b001);
    $display("All checks passed");
  end
endmodule
