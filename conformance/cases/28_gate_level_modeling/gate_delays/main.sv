// A gate's output changes the delay the value it changes to picks (LRM 28.16,
// Table 28-9): the rise delay to a 1, the fall delay to a 0, the turn-off
// delay to a z, and the least of them to an x. Given two, a change to an x or a
// z takes the lesser, and given one, every change takes it. A three-state
// gate's change to an L or an H takes a change to an x's (LRM 28.6), and a
// gate's change to a value it drives at highz is a change to a z (LRM 28.3.2).
// Every check is made at a time no output changes at.
module Top;
  logic d, en, a;

  wire three;
  bufif1 #(4, 6, 8) g_three (three, d, en);

  wire two;
  bufif1 #(10, 6) g_two (two, d, en);

  wire one;
  not #4 g_one (one, a);

  // An H meeting a pullup shows a 1 and an L an x, so a change between them
  // shows when it reaches the net.
  logic h_or_l;
  wire pulled;
  bufif1 #(4, 6, 8) g_pulled (pulled, h_or_l, 1'bx);
  pullup (pulled);

  // An open-collector nor's 1 is a z, which takes the lesser of its two
  // delays rather than the rise delay.
  logic n;
  wire open_collector;
  nor (highz1, strong0) #(8, 4) g_open (open_collector, n, n);

  // A three-state gate driving its 0 at highz drives nothing for a 0 or an L,
  // so a change between those is no change of its output, and a change to one
  // of them takes the turn-off delay.
  logic d_hz, en_hz;
  wire open_zero;
  bufif1 (highz0, strong1) #(4, 6, 8) g_hz (open_zero, d_hz, en_hz);

  int failures = 0;

  task automatic expect_bit(string what, logic seen, logic expected);
    if (seen !== expected) begin
      $display("at %0t %s was %b, expected %b", $time, what, seen, expected);
      failures++;
    end
  endtask

  initial begin
    // At 0 the control is x: an H, reached at the least delay of each, at 4
    // and at 6; the not's 1 is reached at 4.
    d = 1'b1;
    en = 1'bx;
    a = 1'b0;
    h_or_l = 1'b1;
    n = 1'b1;
    #3;
    expect_bit("three before its x", three, 1'bz);
    expect_bit("two before its x", two, 1'bz);
    expect_bit("one before its 1", one, 1'bz);
    #2;
    // 5
    expect_bit("three at its x", three, 1'bx);
    expect_bit("two still before its x", two, 1'bz);
    expect_bit("one at its 1", one, 1'b1);
    #2;
    // 7
    expect_bit("two at its x", two, 1'bx);

    // At 10 the gates are enabled: rises at 14 and at 20.
    #3 en = 1'b1;
    #3;
    // 13
    expect_bit("three before its rise", three, 1'bx);
    #2;
    // 15
    expect_bit("three at its rise", three, 1'b1);
    expect_bit("two before its rise", two, 1'bx);
    #6;
    // 21
    expect_bit("two at its rise", two, 1'b1);

    // At 30 the gates are disabled: turn-offs at 38 and, given two delays,
    // at the lesser, 36.
    #9 en = 1'b0;
    #5;
    // 35
    expect_bit("two before its turn-off", two, 1'b1);
    #2;
    // 37
    expect_bit("two at its turn-off", two, 1'bz);
    expect_bit("three before its turn-off", three, 1'b1);
    #2;
    // 39
    expect_bit("three at its turn-off", three, 1'bz);

    // At 50 a 0 is driven: falls at 56.
    #11 d = 1'b0;
    en = 1'b1;
    #5;
    // 55
    expect_bit("three before its fall", three, 1'bz);
    #2;
    // 57
    expect_bit("three at its fall", three, 1'b0);
    expect_bit("two at its fall", two, 1'b0);

    // At 60 the not's input rises: a fall at 64.
    #3 a = 1'b1;
    #3;
    // 63
    expect_bit("one before its fall", one, 1'b1);
    #2;
    // 65
    expect_bit("one at its fall", one, 1'b0);
    expect_bit("open_collector at its 0", open_collector, 1'b0);
    expect_bit("pulled at its H", pulled, 1'b1);

    // At 70 the H becomes an L, reached at the least delay, 74; at 80 an H
    // again, at 84.
    #5 h_or_l = 1'b0;
    #3;
    // 73
    expect_bit("pulled before its L", pulled, 1'b1);
    #2;
    // 75
    expect_bit("pulled at its L", pulled, 1'bx);
    #5 h_or_l = 1'b1;
    #3;
    // 83
    expect_bit("pulled before its H", pulled, 1'bx);
    #2;
    // 85
    expect_bit("pulled at its H again", pulled, 1'b1);

    // At 90 the nor's output becomes a z: reached at 94, not risen at 98.
    #5 n = 1'b0;
    #3;
    // 93
    expect_bit("open_collector before its z", open_collector, 1'b0);
    #2;
    // 95
    expect_bit("open_collector at its z", open_collector, 1'bz);
  end

  initial begin
    // A rise at 4.
    d_hz = 1'b1;
    en_hz = 1'b1;
    #5;
    // 5
    expect_bit("open_zero at its rise", open_zero, 1'b1);
    // At 10 a 0, which it drives at highz: turned off at 18. Disabling it at
    // 12 leaves it driving nothing, which puts nothing off.
    #5 d_hz = 1'b0;
    #2 en_hz = 1'b0;
    #5;
    // 17
    expect_bit("open_zero before its turn-off", open_zero, 1'b1);
    #2;
    // 19
    expect_bit("open_zero at its turn-off", open_zero, 1'bz);
    // A rise at 34, then at 40 an L, which drives nothing: turned off at 48.
    #11 d_hz = 1'b1;
    en_hz = 1'b1;
    #5;
    // 35
    expect_bit("open_zero at its second rise", open_zero, 1'b1);
    #5 d_hz = 1'b0;
    en_hz = 1'bx;
    #5;
    // 45
    expect_bit("open_zero before its L turns it off", open_zero, 1'b1);
    #4;
    // 49
    expect_bit("open_zero turned off by its L", open_zero, 1'bz);
  end

  final begin
    if (failures != 0) $fatal(1, "%0d checks failed", failures);
    $display("All checks passed");
  end
endmodule
