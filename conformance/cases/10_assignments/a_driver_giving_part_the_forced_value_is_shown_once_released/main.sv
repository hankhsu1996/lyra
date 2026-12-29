// While a force holds a variable, a continuous assignment to part of it goes
// on, and a release reestablishes it (LRM 10.6.2). So a value it gives that
// part meanwhile is shown once released, also where it equals what the force
// shows there and the variable showed no change when it was given. The part is
// a member, an element or a run of bits of a packed value (LRM 7.2.1, 7.4.1),
// and the driver an assignment by name, an output port connected to the part
// (LRM 23.3.3), or an assignment within a module the whole is lent to by a ref
// port.
typedef struct packed {
  logic [3:0] high;
  logic [3:0] low;
} pair_t;

module Give #(int WIDTH = 4)(
    output var logic [WIDTH-1:0] out, input var logic [WIDTH-1:0] from);
  assign out = from;
endmodule

module GiveMember(ref pair_t whole, input var logic [3:0] from);
  assign whole.high = from;
  assign whole.low = 4'h1;
endmodule

// A variable whose upper WIDTH bits one driver gives and whose lower WIDTH
// bits another does.
module HeldRun #(int WIDTH = 4)();
  logic [WIDTH-1:0] source;
  logic [2*WIDTH-1:0] named;
  logic [2*WIDTH-1:0] connected;
  logic [1:0][WIDTH-1:0] elements;
  assign named[WIDTH+:WIDTH] = source;
  assign named[0+:WIDTH] = WIDTH'(1);
  Give #(WIDTH) give(.out(connected[WIDTH+:WIDTH]), .from(source));
  assign connected[0+:WIDTH] = WIDTH'(1);
  assign elements[1] = source;
  assign elements[0] = WIDTH'(1);
  int woken;
  always @(named or connected or elements) woken++;

  function automatic bit all_show(logic [2*WIDTH-1:0] value);
    return named === value && connected === value && elements === value;
  endfunction

  localparam logic [2*WIDTH-1:0] Before = {WIDTH'(2), WIDTH'(1)};
  localparam logic [2*WIDTH-1:0] Forced = {WIDTH'(7), WIDTH'(5)};
  localparam logic [2*WIDTH-1:0] After = {WIDTH'(7), WIDTH'(1)};

  initial begin
    source = 2;
    #1;
    if (!all_show(Before)) $fatal(1, "%m: a driver did not show");
    force named = Forced;
    force connected = Forced;
    force elements = Forced;
    #1;
    if (!all_show(Forced)) $fatal(1, "%m: a force did not show");
    woken = 0;
    source = 7;
    #1;
    if (!all_show(Forced)) $fatal(1, "%m: a driver showed beneath a force");
    if (woken !== 0) $fatal(1, "%m: an equal driven value was an event");
    release named;
    release connected;
    release elements;
    #1;
    if (!all_show(After))
      $fatal(1, "%m: by name, port and element shows %h %h %h, not %h",
             named, connected, elements, After);
    source = 2;
    #1;
    if (!all_show(Before)) $fatal(1, "%m: a driver did not show once released");
  end
endmodule

module Top;
  HeldRun #(4) within_a_word();
  HeldRun #(32) a_word();
  HeldRun #(80) past_a_word();
  HeldRun #(2048) wide();

  logic [3:0] source = 2;
  pair_t named;
  pair_t lent;
  assign named.high = source;
  assign named.low = 4'h1;
  GiveMember through(.whole(lent), .from(source));
  int rises;
  always @(posedge named.high[0]) rises++;

  initial begin
    #1 force named = 8'h75;
    force lent = 8'h75;
    #1 rises = 0;
    source = 7;
    #1;
    if (named !== 8'h75 || lent !== 8'h75)
      $fatal(1, "a driver of a member showed beneath a force");
    release named;
    release lent;
    #1;
    if (named !== 8'h71)
      $fatal(1, "a member given by name shows %h, expected 71", named);
    if (lent !== 8'h71)
      $fatal(1, "a member given through a ref port shows %h, expected 71", lent);
    if (rises !== 0) $fatal(1, "the edge wait resumed %0d times", rises);
    #10 $display("All checks passed");
  end
endmodule
