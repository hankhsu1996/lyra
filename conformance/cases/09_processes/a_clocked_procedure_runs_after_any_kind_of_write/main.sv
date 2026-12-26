// A clocked procedure executes at every edge its event control names (LRM
// 9.4.2), reading what its inputs hold then and assigning its targets again. So
// it follows an input however that was written -- one member, one element, one
// bit, by a force of a port, by a procedural continuous assignment -- and it
// assigns a target anew though the other clock's procedure assigned it last, or
// a part of it was written, or a procedural continuous assignment to it ended
// (LRM 10.6.1), before the updates of the same edge or between two edges.
typedef struct packed {
  logic [7:0] high;
  logic [7:0] low;
} pair_t;

typedef struct {
  int count;
  int words[3];
} record_t;

module Follower (
    input logic clk,
    input int d,
    output int q
);
  always @(posedge clk) q <= d;
endmodule

module Top;
  logic clk = 0;
  logic other = 0;

  pair_t pair_in = '{high: 1, low: 2};
  pair_t pair_out;
  record_t record_in = '{count: 3, words: '{4, 5, 6}};
  int word_out, count_out;
  logic [15:0] bits_in = 16'h0100;
  logic [15:0] bits_out;
  int d = 7;
  int follower_q;
  int wired_in = 8;
  int wired_out, assigned_out;
  int first = 10, second = 20;
  int shared, crossed;

  always @(posedge clk) pair_out <= pair_in;
  always @(posedge clk) word_out <= record_in.words[1];
  always @(posedge clk) count_out <= record_in.count;
  always @(posedge clk) begin
    for (int i = 0; i < 16; i++) bits_out[i] <= bits_in[15-i];
  end
  always @(posedge clk) wired_out <= wired_in;
  always @(posedge clk) assigned_out <= d;
  Follower follower (.clk, .d, .q(follower_q));

  // One variable that the procedures of two clocks assign.
  always @(posedge clk) shared <= first;
  always @(posedge other) shared <= second;
  // One that is read on the clock it is not assigned on.
  always @(posedge other) crossed <= wired_out;

  task automatic Cycle(int times = 1);
    repeat (times) begin
      #1 clk = 1;
      #1 clk = 0;
    end
  endtask

  task automatic CycleOther(int times = 1);
    repeat (times) begin
      #1 other = 1;
      #1 other = 0;
    end
  endtask

  task automatic Expect(string what, int got, int wanted);
    if (got !== wanted)
      $fatal(1, "%s was %0h, expected %0h", what, got, wanted);
  endtask

  initial begin
    Cycle(4);
    Expect("the pair", pair_out, 16'h0102);
    Expect("the word", word_out, 5);
    Expect("the count", count_out, 3);
    Expect("the bits", bits_out, 16'h0080);

    // An input written in part.
    pair_in.low = 9;
    record_in.words[1] = 50;
    bits_in[0] = 1;
    Cycle();
    Expect("the pair after one member", pair_out, 16'h0109);
    Expect("the word after one element", word_out, 50);
    Expect("the bits after one bit", bits_out, 16'h8080);
    Cycle(3);
    record_in.count++;
    pair_in.high <= 3;
    #1;
    Cycle();
    Expect("the count after an increment", count_out, 4);
    Expect("the pair after an update of one member", pair_out, 16'h0309);

    // A target written in part, between two edges and ahead of the updates of
    // the edge it follows.
    Cycle(3);
    pair_out.low = 8'hff;
    bits_out[3:0] = 4'hf;
    #1;
    Expect("the pair written in part", pair_out, 16'h03ff);
    Cycle();
    Expect("the pair at the edge after", pair_out, 16'h0309);
    Expect("the bits at the edge after", bits_out, 16'h8080);
    Cycle(3);
    #1 clk = 1;
    #0 pair_out.low = 8'hee;
    bits_out[9] = 1;
    pair_in.low = 8'h55;
    #1;
    Expect("the pair written in part after its edge", pair_out, 16'h0309);
    Expect("the bits written in part after their edge", bits_out, 16'h8080);
    clk = 0;
    Cycle();
    Expect("the pair an edge later", pair_out, 16'h0355);

    // A port forced and released.
    Cycle(3);
    force follower.d = 70;
    Cycle();
    Expect("the follower of a forced port", follower_q, 70);
    Cycle(3);
    release follower.d;
    Cycle();
    Expect("the follower of a released port", follower_q, 7);

    // Released after the edge, which had read the forced value.
    force follower.d = 71;
    Cycle(4);
    #1 clk = 1;
    #0 release follower.d;
    #1;
    Expect("the follower of a port released after its edge", follower_q, 71);
    clk = 0;
    Cycle();
    Expect("the follower an edge later", follower_q, 7);

    // Procedural continuous assignments, of an input and of a target.
    Cycle(3);
    assign wired_in = 80;
    Cycle(4);
    Expect("the register of an input so assigned", wired_out, 80);
    deassign wired_in;
    wired_in = 81;
    Cycle();
    Expect("the register once that ended", wired_out, 81);
    assign assigned_out = 90;
    Cycle(4);
    Expect("the target so assigned", assigned_out, 90);
    deassign assigned_out;
    #1;
    Expect("the target as that ends", assigned_out, 90);
    Cycle();
    Expect("the target at the edge after", assigned_out, 7);
    assign assigned_out = 91;
    Cycle(4);
    #1 clk = 1;
    #0 deassign assigned_out;
    #1;
    Expect("the target ended after its edge", assigned_out, 7);
    clk = 0;

    // Two clocks in turn, with neither procedure's input changing.
    for (int turn = 0; turn < 3; turn++) begin
      Cycle(2);
      Expect("the variable after the one clock", shared, 10);
      CycleOther(2);
      Expect("the variable after the other", shared, 20);
    end
    wired_in = 82;
    Cycle();
    Expect("what crosses before the other clock", crossed, 81);
    CycleOther();
    Expect("what crosses after it", crossed, 82);

    $display("All checks passed");
  end
endmodule
