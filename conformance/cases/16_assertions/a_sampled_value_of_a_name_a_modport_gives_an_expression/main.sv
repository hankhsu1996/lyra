// A modport may give an input a name for an expression of what its interface
// declares (LRM 25.5.4). The sampled value of an expression is that expression
// over the sampled values of the variables and nets it reads (LRM 16.5.1), so
// the sampled value of such a name is its expression over them, whether the
// name is reached through a port or through a virtual interface (LRM 25.9). A
// function the expression calls is called on the sampled values of its
// arguments. `$past` answers what the name's sampled value was at the earlier
// tick, and before the first tick the expression over the default sampled
// values, which for a static variable are the values its declaration assigns
// (LRM 16.9.3). A virtual interface that holds null before any read of it is no
// error.
//
// The interface starts with `v` at 3 and advances it by 2 in the same time step
// as each positive edge, before anything reads it there, so what a name reads
// now and what it reads as sampled differ at every edge. At the k-th edge the
// sampled value of `v` is 3 + 2(k - 1), and one tick earlier it was 2 less, or 3
// at the first edge. The event `odd` is triggered in the time step of every
// other edge, the first included, and the sampled value of an event's triggered
// state is its current value (LRM 16.5.1).
interface Bus;
  bit clk = 0;
  logic [7:0] v = 3;
  logic [7:0] words[4] = '{8'd10, 8'd20, 8'd30, 8'd40};
  logic [1:0] index = 0;
  event odd;
  wire [7:0] doubled;
  assign doubled = v * 2;

  function automatic logic [7:0] tripled(input logic [7:0] x);
    return x * 3;
  endfunction

  function automatic logic [7:0] by_reference(const ref logic [7:0] x);
    return x + 100;
  endfunction

  modport view(
    input clk,
    input .next(v + 8'd1),
    input .chosen(words[index]),
    input .called(tripled(v)),
    input .referred(by_reference(v)),
    input .of_a_net(doubled + v),
    input .low(v[3:0]),
    input .is_odd(odd.triggered)
  );

  initial
    repeat (4) begin
      #2;
      v = v + 2;
      index = index + 1;
      if (index[0]) ->odd;
      clk = 1;
      #1 clk = 0;
    end
endinterface

package checks;
  int wrong = 0;

  function automatic void expect_value(
      string what, int edges, logic [7:0] got, logic [7:0] expected);
    if (got !== expected) begin
      $display("edge %0d: %s was %0d, expected %0d", edges, what, got, expected);
      wrong++;
    end
  endfunction

  // What `v` was as sampled `back` ticks before the k-th edge.
  function automatic logic [7:0] sampled_v(int k, int back);
    int tick = k - back;
    return 8'(tick < 1 ? 3 : 3 + 2 * (tick - 1));
  endfunction

  // What the element the index names was as sampled then.
  function automatic logic [7:0] sampled_word(int k, int back);
    int tick = k - back;
    return 8'(tick < 1 ? 10 : 10 * (((tick - 1) % 4) + 1));
  endfunction
endpackage

module Child(Bus.view bus);
  import checks::*;
  int edges = 0;
  int held = 0;

  default clocking @(posedge bus.clk);
  endclocking

  always @(posedge bus.clk) begin
    edges = edges + 1;
    expect_value("next", edges, bus.next, sampled_v(edges, 0) + 8'd3);
    expect_value("sampled next", edges, $sampled(bus.next), sampled_v(edges, 0) + 8'd1);
    expect_value("past next", edges, $past(bus.next), sampled_v(edges, 1) + 8'd1);
    expect_value("past next by 2", edges, $past(bus.next, 2), sampled_v(edges, 2) + 8'd1);
    expect_value("past bits", edges, 8'($past(bus.next[2:1])),
                 8'(((sampled_v(edges, 1) + 8'd1) >> 1) & 8'd3));
    expect_value("sampled chosen", edges, $sampled(bus.chosen), sampled_word(edges, 0));
    expect_value("past chosen", edges, $past(bus.chosen), sampled_word(edges, 1));
    expect_value("sampled called", edges, $sampled(bus.called), sampled_v(edges, 0) * 8'd3);
    expect_value("past called", edges, $past(bus.called), sampled_v(edges, 1) * 8'd3);
    expect_value("sampled referred", edges, $sampled(bus.referred),
                 sampled_v(edges, 0) + 8'd100);
    expect_value("past referred", edges, $past(bus.referred), sampled_v(edges, 1) + 8'd100);
    expect_value("sampled of a net", edges, $sampled(bus.of_a_net),
                 sampled_v(edges, 0) * 8'd3);
    if (edges > 1)
      expect_value("past of a net", edges, $past(bus.of_a_net), sampled_v(edges, 1) * 8'd3);
    expect_value("sampled triggered state", edges, 8'($sampled(bus.is_odd)), 8'(edges % 2));
    if ($changed(bus.next) !== (edges > 1)) begin
      $display("edge %0d: a change of next was reported wrongly", edges);
      wrong++;
    end
  end

  // Sampled at an edge, `edges` counts the edges before it.
  assert property (@(posedge bus.clk) bus.next == 8'(4 + 2 * edges)) held++;
endmodule

module Top;
  import checks::*;
  Bus bus();
  Child child(bus);
  Bus other();

  virtual Bus.view late;
  virtual Bus.view handles[2];
  int edges = 0;
  int picks = 0;

  default clocking @(posedge bus.clk);
  endclocking

  // Names `bus` through the array, counting how often it is asked.
  function automatic int pick();
    picks++;
    return 1;
  endfunction

  function automatic logic [7:0] past_through(virtual Bus.view handle);
    return $past(handle.next);
  endfunction

  function automatic logic [7:0] sampled_through(virtual Bus.view handle);
    return $sampled(handle.next);
  endfunction

  // `late` holds null at the first edge and names `bus` from then on.
  initial begin
    handles[0] = other;
    handles[1] = bus;
    #3 late = bus;
  end

  always @(posedge bus.clk) begin
    edges = edges + 1;
    expect_value("next through a handle", edges, handles[pick()].next,
                 sampled_v(edges, 0) + 8'd3);
    if (picks != edges) begin
      $display("the index was evaluated %0d times by edge %0d", picks, edges);
      wrong++;
    end
    expect_value("sampled through a handle", edges, sampled_through(bus),
                 sampled_v(edges, 0) + 8'd1);
    expect_value("sampled triggered state through a handle", edges,
                 8'($sampled(handles[1].is_odd)), 8'(edges % 2));
    expect_value("past through a handle", edges, past_through(bus),
                 sampled_v(edges, 1) + 8'd1);
    if (edges > 1) begin
      expect_value("sampled through a late handle", edges, $sampled(late.next),
                   sampled_v(edges, 0) + 8'd1);
      expect_value("sampled element through a late handle", edges,
                   $sampled(late.chosen), sampled_word(edges, 0));
    end
    if (edges > 2) begin
      expect_value("past through a late handle", edges, $past(late.next),
                   sampled_v(edges, 1) + 8'd1);
      expect_value("past bits through a late handle", edges, 8'($past(late.low)),
                   sampled_v(edges, 1) & 8'd15);
    end
  end

  final begin
    if (edges != 4 || child.edges != 4)
      $fatal(1, "the clock reached %0d and %0d edges, expected 4", edges, child.edges);
    if (child.held != 4)
      $fatal(1, "the assertion held %0d times, expected 4", child.held);
    if (wrong != 0) $fatal(1, "%0d reads were wrong", wrong);
    $display("All checks passed");
  end
endmodule
