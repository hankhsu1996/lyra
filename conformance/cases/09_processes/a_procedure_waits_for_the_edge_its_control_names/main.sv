// An edge is a transition of the least significant bit of the event
// expression, a posedge toward 1 and a negedge toward 0 by Table 9-2, and
// `edge` is either (LRM 9.4.2). It is the same event however the bit comes to
// change -- a write of the whole variable or of a part holding the bit, a
// slice of an array holding it, a nonblocking assignment, a net's driver, a
// force -- and wherever the bit lies: a variable, a member, an element of an
// array of one dimension or of many, a select, a port, the last operand of a
// concatenation, a reference into a queue. A write beside the bit is no event,
// and an `iff` lets through only the edges it holds at (LRM 9.4.2.3). Every
// procedure here counts the events of its control, so one woken by a change
// that was no event shows as a count too high, and each write is a step of its
// own (LRM 9.4.2 counts events, and two writes in one time step could be one
// change).
module Edges (
    input logic clk,
    output int rises
);
  initial rises = 0;
  always @(posedge clk) rises++;
endmodule

module Top;
  typedef struct {
    int pad;
    logic clk;
  } holder_t;

  logic v = 1'b0;
  int v_pos = 0;
  int v_neg = 0;
  int v_edge = 0;
  int v_change = 0;
  always @(posedge v) v_pos++;
  always @(negedge v) v_neg++;
  always @(edge v) v_edge++;
  always @(v) v_change++;

  bit two_state = 1'b0;
  int two_state_neg = 0;
  always @(negedge two_state) two_state_neg++;

  logic [3:0] w = 4'b0000;
  int w_pos = 0;
  always @(posedge w) w_pos++;

  logic [99:0] big = '0;
  int big_pos = 0;
  always @(posedge big) big_pos++;

  logic [7:0] bus = 8'h00;
  int bit_pos = 0;
  int part_pos = 0;
  always @(posedge bus[2]) bit_pos++;
  always @(posedge bus[5:4]) part_pos++;

  holder_t h = '{pad: 0, clk: 1'b0};
  int member_pos = 0;
  always @(posedge h.clk) member_pos++;

  logic clks[4] = '{1'b0, 1'b0, 1'b0, 1'b0};
  int element_pos = 0;
  always @(posedge clks[2]) element_pos++;

  logic nested[2][2][2][2][2][2][2][2] = '{default: 1'b0};
  int nested_pos = 0;
  int nested_change = 0;
  always @(posedge nested[1][1][1][1][1][1][1][1]) nested_pos++;
  always @(nested[1][1][1][1][1][1][1][1]) nested_change++;

  logic sliced[4] = '{1'b0, 1'b0, 1'b0, 1'b0};
  int sliced_pos = 0;
  always @(posedge sliced[1]) sliced_pos++;

  logic nb = 1'b0;
  int nb_pos = 0;
  always @(posedge nb) nb_pos++;

  logic drv = 1'b0;
  wire wn;
  assign wn = drv;
  int net_pos = 0;
  always @(posedge wn) net_pos++;

  logic f = 1'b0;
  int forced_pos = 0;
  always @(posedge f) forced_pos++;

  logic g = 1'b0;
  logic en = 1'b0;
  int gated_pos = 0;
  always @(posedge g iff en) gated_pos++;

  logic p = 1'b0;
  logic [1:0] pb = 2'b00;
  int p_rises;
  int pb_rises;
  Edges whole_port (
      .clk  (p),
      .rises(p_rises)
  );
  Edges bit_port (
      .clk  (pb[1]),
      .rises(pb_rises)
  );

  logic hi = 1'b0;
  logic lo = 1'b0;
  int cat_pos = 0;
  always @(posedge {hi, lo}) cat_pos++;

  logic qs[$] = '{1'b0, 1'b0};
  int queued_pos = 0;
  int queued_gated_pos = 0;
  int queued_change = 0;
  task automatic count_rises(ref logic r);
    forever begin
      @(posedge r);
      queued_pos++;
    end
  endtask
  task automatic count_gated_rises(ref logic r);
    forever begin
      @(posedge r iff qs[0]);
      queued_gated_pos++;
    end
  endtask
  task automatic count_changes(ref logic r);
    forever begin
      @(r);
      queued_change++;
    end
  endtask
  initial begin
    fork
      count_rises(qs[1]);
      count_gated_rises(qs[1]);
      count_changes(qs[1]);
    join
  end

  initial begin
    #1 v = 1'b1;
    #1 v = 1'b0;
    #1 v = 1'bx;
    #1 v = 1'bz;
    #1 v = 1'b1;
    #1 v = 1'bz;
    #1 v = 1'b0;
    #1 v = 1'bz;
    #1 v = 1'bx;
    #1 v = 1'b0;
    #1 v = 1'b0;

    #1 two_state = 1'b1;
    #1 two_state = 1'b0;
    #1 two_state = 1'b1;
    #1 two_state = 1'b0;

    #1 w = 4'b0010;
    #1 w = 4'b0011;
    #1 w[3] = 1'b1;
    #1 w[0] = 1'b0;
    #1 w = 4'b1111;

    #1 big = 100'h1;
    #1 big = {1'b1, 99'b0};
    #1 big = 100'h3;

    #1 bus[2] = 1'b1;
    #1 bus = 8'h00;
    #1 bus[1] = 1'b1;
    #1 bus = 8'h04;
    #1 bus[7:4] = 4'hF;

    #1 h.clk = 1'b1;
    #1 h = '{pad: 5, clk: 1'b0};
    #1 h.pad = 7;
    #1 h = '{pad: 7, clk: 1'b1};

    #1 clks[2] = 1'b1;
    #1 clks = '{1'b1, 1'b1, 1'b0, 1'b1};
    #1 clks[1] = 1'b0;
    #1 clks = '{1'b0, 1'b0, 1'b1, 1'b0};

    #1 nested[1][1][1][1][1][1][1][0] = 1'b1;
    #1 nested[1][1][1][1][1][1][1][1] = 1'b1;
    #1 nested[1][1][1][1][1][1][1][0] = 1'b0;
    #1 nested[1][1][1][1][1][1][1][1] = 1'b0;

    #1 sliced[1] = 1'b1;
    #1 sliced[1] = 1'b0;
    #1 sliced[0:1] = '{1'b1, 1'b1};
    #1 sliced[1:2] = '{1'b1, 1'b1};
    #1 sliced[1:2] = '{1'b0, 1'b0};
    #1 sliced[0:1] = '{1'b0, 1'b1};

    #1 nb <= 1'b1;
    #1 nb <= 1'b0;
    #1 nb <= 1'b1;

    #1 drv = 1'b1;
    #1 drv = 1'b0;
    #1 drv = 1'b1;

    #1 force f = 1'b1;
    #1 release f;
    #1 f = 1'b0;
    #1 f = 1'b1;

    #1 g = 1'b1;
    #1 g = 1'b0;
    #1 en = 1'b1;
    #1 g = 1'b1;
    #1 g = 1'b0;
    #1 en = 1'b0;
    #1 g = 1'b1;

    #1 p = 1'b1;
    #1 p = 1'b0;
    #1 p = 1'b1;
    #1 pb[1] = 1'b1;
    #1 pb[0] = 1'b1;
    #1 pb = 2'b00;
    #1 pb = 2'b10;

    #1 hi = 1'b1;
    #1 lo = 1'b1;
    #1 hi = 1'b0;
    #1 lo = 1'b0;
    #1 lo = 1'b1;

    #1 qs[1] = 1'b1;
    #1 qs[0] = 1'b1;
    #1 qs[1] = 1'b0;
    #1 qs[1] = 1'b1;
    #1 qs[0] = 1'b0;
    #1 qs[0] = 1'b1;
  end

  final begin
    if (v_pos !== 4) $fatal(1, "v_pos was %0d, expected 4", v_pos);
    if (v_neg !== 4) $fatal(1, "v_neg was %0d, expected 4", v_neg);
    if (v_edge !== 8) $fatal(1, "v_edge was %0d, expected 8", v_edge);
    if (v_change !== 10)
      $fatal(1, "v_change was %0d, expected 10", v_change);
    if (two_state_neg !== 2)
      $fatal(1, "two_state_neg was %0d, expected 2", two_state_neg);
    if (w_pos !== 2) $fatal(1, "w_pos was %0d, expected 2", w_pos);
    if (big_pos !== 2) $fatal(1, "big_pos was %0d, expected 2", big_pos);
    if (bit_pos !== 2) $fatal(1, "bit_pos was %0d, expected 2", bit_pos);
    if (part_pos !== 1) $fatal(1, "part_pos was %0d, expected 1", part_pos);
    if (member_pos !== 2)
      $fatal(1, "member_pos was %0d, expected 2", member_pos);
    if (element_pos !== 2)
      $fatal(1, "element_pos was %0d, expected 2", element_pos);
    if (nested_pos !== 1)
      $fatal(1, "nested_pos was %0d, expected 1", nested_pos);
    if (nested_change !== 2)
      $fatal(1, "nested_change was %0d, expected 2", nested_change);
    if (sliced_pos !== 3)
      $fatal(1, "sliced_pos was %0d, expected 3", sliced_pos);
    if (nb_pos !== 2) $fatal(1, "nb_pos was %0d, expected 2", nb_pos);
    if (net_pos !== 2) $fatal(1, "net_pos was %0d, expected 2", net_pos);
    if (forced_pos !== 2)
      $fatal(1, "forced_pos was %0d, expected 2", forced_pos);
    if (gated_pos !== 1)
      $fatal(1, "gated_pos was %0d, expected 1", gated_pos);
    if (p_rises !== 2) $fatal(1, "p_rises was %0d, expected 2", p_rises);
    if (pb_rises !== 2) $fatal(1, "pb_rises was %0d, expected 2", pb_rises);
    if (cat_pos !== 2) $fatal(1, "cat_pos was %0d, expected 2", cat_pos);
    if (queued_pos !== 2)
      $fatal(1, "queued_pos was %0d, expected 2", queued_pos);
    if (queued_gated_pos !== 1)
      $fatal(1, "queued_gated_pos was %0d, expected 1", queued_gated_pos);
    if (queued_change !== 3)
      $fatal(1, "queued_change was %0d, expected 3", queued_change);
    $display("All checks passed");
  end
endmodule
