// A loop may wait for one event at several of its timing controls. Each ends at
// the first such event once the process reaches it (LRM 9.4.2), never at the one
// that ended the control before it, at one that happened while the process was
// held elsewhere, or at a change the process made itself on the way. That holds
// where the process is suspended at one of them or the block it lies in is
// disabled (LRM 9.7, 9.6.2), and for each process and each activation of a task
// apart from every other waiting for the same event (LRM 9.3.2, 13.3.1). Two
// `wait` statements reading the same variable each wait for a condition of
// their own (LRM 9.4.3).
module Lane #(
    parameter int INDEX = 0
) (
    input logic [1:0] strobes,
    output int firsts,
    output int seconds
);
  initial begin
    firsts = 0;
    seconds = 0;
    forever begin
      @(posedge strobes[INDEX]);
      firsts = firsts + 1;
      @(posedge strobes[INDEX]);
      seconds = seconds + 1;
    end
  end
endmodule

module Top;
  logic clk = 0;
  logic level = 0;
  logic gate = 0;
  logic [1:0] strobes = 0;
  int stage = 0;

  // The clock rises at 10, 20, ... and falls halfway between.
  initial
    repeat (12) begin
      #5 clk = 0;
      #5 clk = 1;
    end

  task automatic check(input string what, input int got, input int expected);
    if (got !== expected)
      $fatal(1, "%s was %0d, expected %0d", what, got, expected);
  endtask

  // Three controls in turn take three edges.
  int turns[3] = '{default: 0};
  initial
    forever begin
      @(posedge clk);
      turns[0]++;
      @(posedge clk);
      turns[1]++;
      @(posedge clk);
      turns[2]++;
    end

  // The edge at 20 finds the process in its delay.
  time after_delay = 0;
  initial
    forever begin
      @(posedge clk);
      #15;
      @(posedge clk);
      if (after_delay == 0) after_delay = $time;
    end

  // Its own change of what it waits for is no event for it.
  int level_firsts = 0, level_seconds = 0;
  initial
    forever begin
      @(level);
      level_firsts++;
      level = ~level;
      @(level);
      level_seconds++;
    end

  // A control inside an inner loop, and one only some passes reach.
  int inner = 0, outer = 0, seldom = 0;
  initial
    forever begin
      @(posedge clk);
      outer++;
      repeat (2) begin
        @(posedge clk);
        inner++;
      end
      if (outer == 2) begin
        @(posedge clk);
        seldom++;
      end
    end

  // The processes a pass starts wait for the event apart from the loop.
  int started = 0, parent = 0;
  initial
    forever begin
      fork
        begin
          @(posedge clk);
          @(posedge clk);
          started++;
        end
      join_none
      @(posedge clk);
      @(posedge clk);
      parent++;
    end

  // Two activations of one task, a clock apart.
  int from_tasks[2] = '{default: 0};
  task automatic count_pairs(input int slot, input int skip);
    repeat (skip) @(posedge clk);
    repeat (2) begin
      @(posedge clk);
      from_tasks[slot]++;
      @(posedge clk);
      from_tasks[slot]++;
    end
  endtask
  initial count_pairs(0, 0);
  initial count_pairs(1, 1);

  // Suspended at the second control from 12 to 32, so the edges at 20 and 30
  // pass it by.
  process held;
  time resumed_at = 0;
  initial begin
    held = process::self();
    forever begin
      @(posedge clk);
      @(posedge clk);
      if (resumed_at == 0) resumed_at = $time;
    end
  end
  initial begin
    #12 held.suspend();
    #20 held.resume();
  end

  // Disabled at the second control, and back at the first in the same pass.
  int block_firsts = 0, block_seconds = 0;
  initial
    forever begin
      begin : pair
        @(posedge clk);
        block_firsts++;
        @(posedge clk);
        block_seconds++;
      end
    end
  initial #12 disable pair;

  // One variable read by two conditions.
  time stage_two = 0, stage_one = 0;
  initial
    forever begin
      wait (stage == 1);
      stage_one = $time;
      wait (stage == 2);
      stage_two = $time;
    end

  // The same edge with a qualifier and without.
  int plain = 0, qualified = 0;
  initial
    forever begin
      @(posedge clk);
      plain++;
      @(posedge clk iff gate);
      qualified++;
    end

  // Controls that name one variable and wait for different events of it: its two
  // edges, two of its bits, and either of two bits and then one of them.
  time rose = 0, fell = 0;
  initial
    forever begin
      @(posedge clk);
      if (rose == 0) rose = $time;
      @(negedge clk);
      if (fell == 0) fell = $time;
    end

  logic [1:0] picks = 0;
  time first_bit = 0, second_bit = 0;
  initial
    forever begin
      @(posedge picks[0]);
      if (first_bit == 0) first_bit = $time;
      @(posedge picks[1]);
      if (second_bit == 0) second_bit = $time;
    end

  time either_bit = 0, then_second = 0;
  initial
    forever begin
      @(posedge picks[0] or posedge picks[1]);
      if (either_bit == 0) either_bit = $time;
      @(posedge picks[1]);
      if (then_second == 0) then_second = $time;
    end

  initial begin
    #3 picks[0] = 1;
    #2 picks[0] = 0;
    #2 picks[0] = 1;
    #2 picks[1] = 1;
  end

  // An activation waits while the one that called it is at neither of its own.
  int nested = 0;
  task automatic nest(input int depth);
    repeat (2) begin
      @(posedge clk);
      if (depth > 0) nest(depth - 1);
      @(posedge clk);
      nested++;
    end
  endtask
  initial nest(1);

  // Two events of one control in one assignment end it once, and each ends it
  // again by itself.
  logic left = 0, right = 0;
  int either = 0;
  initial forever begin @(posedge left or posedge right); either++; end
  initial begin
    #3 {left, right} = 2'b11;
    #2 {left, right} = 2'b00;
    #2 right = 1;
    #2 left = 1;
  end

  int lane_firsts[2], lane_seconds[2];
  for (genvar i = 0; i < 2; i++) begin : lanes
    Lane #(.INDEX(i)) lane (
        .strobes(strobes),
        .firsts(lane_firsts[i]),
        .seconds(lane_seconds[i])
    );
  end

  initial begin
    #1;
    repeat (4) #2 level = ~level;
    #2 stage = 1;
    #2 stage = 3;
    #2 stage = 2;
    repeat (3) begin
      #1 strobes[1] = 1;
      #1 strobes[1] = 0;
    end
    #1 strobes[0] = 1;
    // No edge but the one at 70 finds the gate open.
    #40 gate = 1;
    #10 gate = 0;
  end

  initial begin
    #65;
    check("either", either, 3);
    check("nested", nested, 3);
    check("first of three", turns[0], 2);
    check("second of three", turns[1], 2);
    check("third of three", turns[2], 2);
    check("after the delay", int'(after_delay), 30);
    check("first at a level", level_firsts, 2);
    check("second at a level", level_seconds, 2);
    check("outer", outer, 2);
    check("inner", inner, 4);
    check("seldom", seldom, 0);
    check("started", started, 3);
    check("parent", parent, 3);
    check("first task", from_tasks[0], 4);
    check("second task", from_tasks[1], 4);
    check("resumed at", int'(resumed_at), 40);
    check("firsts of a block", block_firsts, 4);
    check("seconds of a block", block_seconds, 2);
    check("stage one", int'(stage_one), 11);
    check("stage two", int'(stage_two), 15);
    check("plain", plain, 1);
    check("qualified", qualified, 0);
    check("rose", int'(rose), 10);
    check("fell", int'(fell), 15);
    check("first bit", int'(first_bit), 3);
    check("second bit", int'(second_bit), 9);
    check("either bit", int'(either_bit), 3);
    check("then the second", int'(then_second), 9);
    check("firsts of lane 0", lane_firsts[0], 1);
    check("seconds of lane 0", lane_seconds[0], 0);
    check("firsts of lane 1", lane_firsts[1], 2);
    check("seconds of lane 1", lane_seconds[1], 1);
    #10;
    check("seldom", seldom, 1);
    check("qualified", qualified, 1);
    check("plain", plain, 1);
    #10;
    check("plain", plain, 2);
    check("outer", outer, 3);
    $display("All checks passed");
    $finish;
  end
endmodule
