// While a force holds a variable a continuous assignment drives, the driver
// goes on, and a release reestablishes it (LRM 10.6.2). So a value it gives
// meanwhile is shown once released, also where it equals the forced value and
// the variable showed no change when it was given. The driver is an
// assignment by name, a port connection (LRM 23.3.3), an assignment through a
// ref port, and an `assign` beneath the force; the variable is of each kind of
// singular type (LRM 6.4), and one with a wait on an edge of it.
module Sink #(type T = int)(input var T in);
endmodule

module Through #(type T = int)(
    ref T target, input var T from, input var T other, input logic takes_other);
  assign target = takes_other ? other : from;
endmodule

module Held #(
    type T = int, T Before = T'(0), T Forced = T'(0), bit IsReal = 0)();
  T source;
  T named;
  T lent;
  T beneath;
  assign named = source;
  Sink #(T) port(.in(source));
  Through #(T) through(.target(lent), .from(source), .other(Before),
                       .takes_other(1'b0));
  int woken;
  always @(named or port.in or lent or beneath) woken++;

  // Case equality tells an x from every other value, and is of any type but a
  // real (LRM 11.4.5).
  if (IsReal) begin : g_equality
    function automatic bit same(T left, T right);
      return left == right;
    endfunction
  end else begin : g_equality
    function automatic bit same(T left, T right);
      return left === right;
    endfunction
  end

  function automatic bit all_show(T value);
    return g_equality.same(named, value) && g_equality.same(port.in, value)
        && g_equality.same(lent, value) && g_equality.same(beneath, value);
  endfunction

  initial begin
    source = Before;
    assign beneath = source;
    #1;
    force named = Forced;
    force port.in = Forced;
    force lent = Forced;
    force beneath = Forced;
    #1;
    if (!all_show(Forced)) $fatal(1, "%m: a force did not show");
    woken = 0;
    source = Forced;
    #1;
    if (woken !== 0) $fatal(1, "%m: an equal driven value was an event");
    release named;
    release port.in;
    release lent;
    release beneath;
    #1;
    if (!all_show(Forced))
      $fatal(1, "%m: by name, port, ref port and assign shows %p %p %p %p, not %p",
             named, port.in, lent, beneath, Forced);
    if (woken !== 0) $fatal(1, "%m: a release showing the same was an event");
    source = Before;
    #1;
    if (!all_show(Before)) $fatal(1, "%m: a driver did not show once released");
  end
endmodule

module Top;
  typedef struct packed {
    logic [6:0] high;
    logic low;
  } pair_t;
  typedef enum logic [1:0] {IDLE, BUSY, DONE} state_t;

  Held #(logic, 1'b0, 1'b1) one_bit();
  Held #(logic [7:0], 8'd3, 8'd5) byte_wide();
  Held #(bit [63:0], 64'd3, {32'd1, 32'd0}) word_wide();
  Held #(logic [64:0], 65'd3, {1'b1, 64'd0}) past_a_word();
  Held #(logic [4095:0], 4096'd3, {1'b1, 4095'd0}) wide();
  Held #(pair_t, 8'd3, 8'd5) packed_structure();
  Held #(state_t, IDLE, DONE) enumeration();
  Held #(real, 1.5, 2.5, 1) real_number();
  Held #(string, "before", "forced") text();

  logic [7:0] source = 3;
  logic [7:0] watched;
  assign watched = source;
  int rises;
  always @(posedge watched[0]) rises++;

  initial begin
    #1 force watched = 5;
    #1 rises = 0;
    source = 5;
    #1 release watched;
    #1;
    if (watched !== 5)
      $fatal(1, "a variable with an edge wait shows %0d, expected 5", watched);
    if (rises !== 0) $fatal(1, "the edge wait resumed %0d times", rises);
    #10 $display("All checks passed");
  end
endmodule
