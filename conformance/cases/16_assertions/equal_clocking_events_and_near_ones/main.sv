// An assertion is evaluated at each occurrence of its own clocking event and
// at no other (LRM 16.5, 16.13.3), however many assertions stand beside it
// under an event written alike. Beside `posedge clk` stand the events that
// differ from it by one thing: the edge (LRM 9.4.2), an `iff` qualifier (LRM
// 9.4.2.3), an entry more in its list (LRM 9.4.2.1), a clocking block whose
// event it is (LRM 14.3), and a named event (LRM 15.5). A sampled value
// function given one of them counts the ticks of that one (LRM 16.9.3).
//
// Two ports of a module may stand for one instance or for two (LRM 25.3), so
// the same two names are one clock in one instance of the module and two in
// the next: `a.clk` and `b.inner.clk`. The two parts of a property chained by
// `|=>` are under one clock or under two accordingly (LRM 16.13.2), and each
// instance answers for its own clocks. So does each block of a loop, where
// `lane[i].clk` is `lane[0].clk` in one block and not in the next (LRM 27.4).
interface Inner;
  logic clk = 0;
  logic ok = 1;
  sequence tick;
    @(posedge clk) ok;
  endsequence
endinterface

interface Outer;
  Inner inner ();
endinterface

module Reader (Inner a, Outer b);
  int at_a = 0;
  int at_b = 0;
  int across = 0;
  int instances = 0;
  int kept = 0;
  int count = 0;

  always @(posedge b.inner.clk) count <= count + 1;

  assert property (@(posedge a.clk) 1) at_a++;
  assert property (@(posedge b.inner.clk) 1) at_b++;
  assert property (@(posedge a.clk) 1 |=> @(posedge b.inner.clk) 1) across++;
  assert property (a.tick |=> b.inner.tick) instances++;
  assert property (@(posedge b.inner.clk)
                   $past(count, 1, 1, @(posedge b.inner.clk)) + 1 == count
                   || count == 0) kept++;
endmodule

module Top;
  logic clk = 0;
  logic other = 0;
  logic en = 0;
  event named;
  int moved = 0;

  int rising = 0;
  int rising_again = 0;
  int falling = 0;
  int either_edge = 0;
  int qualified = 0;
  int qualified_otherwise = 0;
  int listed = 0;
  int listed_in_other_order = 0;
  int in_block = 0;
  int triggered = 0;
  int past_rising = 0;
  int past_falling = 0;

  clocking block @(posedge clk);
  endclocking

  assert property (@(posedge clk) 1) rising++;
  assert property (@(negedge clk) 1) falling++;
  assert property (@(clk) 1) either_edge++;
  assert property (@(posedge clk iff en) 1) qualified++;
  assert property (@(posedge clk iff !en) 1) qualified_otherwise++;
  assert property (@(posedge clk or posedge other) 1) listed++;
  assert property (@(posedge other or posedge clk) 1) listed_in_other_order++;
  assert property (@(block) 1) in_block++;
  assert property (@(named) 1) triggered++;
  assert property (@(posedge clk) 1) rising_again++;

  // `moved` changes between any two edges, so a value kept at the wrong edge
  // is another number.
  always @(negedge clk) begin
    past_rising <= $past(moved, 1, 1, @(posedge clk));
    past_falling <= $past(moved, 1, 1, @(negedge clk));
  end

  int lanes[2] = '{default: 0};
  for (genvar i = 0; i < 2; i++) begin : lane
    logic clk = 0;
    assert property (@(posedge lane[i].clk) 1 |=> @(posedge lane[0].clk) 1)
      lanes[i]++;
  end

  Outer one ();
  Outer two ();
  Reader same (one.inner, one);
  Reader apart (two.inner, one);

  task automatic Expect(string what, int got, int want);
    if (got !== want) $fatal(1, "%s: %0d, expected %0d", what, got, want);
  endtask

  initial begin
    // Five periods: a rise at 2, 6, 10, 14 and 18 and a fall two after each.
    // `en` is high over the last two rises.
    for (int i = 0; i < 5; i++) begin
      #1 en = i >= 3;
      moved++;
      #1 clk = 1;
      #1 moved++;
      #1 clk = 0;
    end
    #1 other = 1;
    #1 ->named;
    #1 ->named;

    // `one` ticks three times, and once it has, `two` ticks four times.
    repeat (3) begin
      #1 one.inner.clk = 1;
      #1 one.inner.clk = 0;
    end
    repeat (4) begin
      #1 two.inner.clk = 1;
      #1 two.inner.clk = 0;
    end
    repeat (3) begin
      #1 lane[0].clk = 1;
      #1 lane[0].clk = 0;
    end
    repeat (4) begin
      #1 lane[1].clk = 1;
      #1 lane[1].clk = 0;
    end
    #1;

    Expect("rising", rising, 5);
    Expect("rising_again", rising_again, 5);
    Expect("falling", falling, 5);
    Expect("either_edge", either_edge, 10);
    Expect("qualified", qualified, 2);
    Expect("qualified_otherwise", qualified_otherwise, 3);
    Expect("listed", listed, 6);
    Expect("listed_in_other_order", listed_in_other_order, 6);
    Expect("in_block", in_block, 5);
    Expect("triggered", triggered, 2);
    // At the fall at 20 the last rise strictly before it is at 18, where
    // `moved` was sampled as 9, and the last fall is at 16, where it was 8.
    Expect("past_rising", past_rising, 9);
    Expect("past_falling", past_falling, 8);

    Expect("same.at_a", same.at_a, 3);
    Expect("same.at_b", same.at_b, 3);
    Expect("same.across", same.across, 2);
    Expect("same.instances", same.instances, 2);
    Expect("same.kept", same.kept, 3);
    Expect("apart.at_a", apart.at_a, 4);
    Expect("apart.at_b", apart.at_b, 3);
    Expect("apart.across", apart.across, 0);
    Expect("apart.instances", apart.instances, 0);
    Expect("apart.kept", apart.kept, 3);
    Expect("lanes[0]", lanes[0], 2);
    Expect("lanes[1]", lanes[1], 0);
    $display("All checks passed");
    $finish;
  end
endmodule
