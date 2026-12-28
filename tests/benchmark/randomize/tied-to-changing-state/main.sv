// @measure: run
// @work: call
//
// Each call fills a table whose elements may each take the bound of an earlier
// one, and which of them may hold a number is state that differs from call to
// call. No call can then draw from what an earlier one found, so this costs
// finding the solutions of a new question whose values are all tied.
module Top;
  class Slot;
    rand bit link;
    rand bit [2:0] src;
    rand bit [11:0] hi;
    rand bit on;
    rand bit [7:0] x;
    bit want;
    constraint c {
      on -> want;
      if (!on) x == 0;
      if (on) x < hi;
    }
  endclass
  class Table;
    rand Slot s[8];
    constraint tie {
      foreach (s[i]) foreach (s[j])
        if (j < i) (s[i].link && s[i].src == j) -> s[i].hi == s[j].hi;
    }
    function new();
      foreach (s[i]) s[i] = new;
    endfunction
  endclass

  initial begin
    int num_calls;
    int drawn;
    int broken;
    bit [7:0] wanted;
    automatic Table t = new;

    if (!$value$plusargs("work=%d", num_calls)) num_calls = 1;

    drawn = 0;
    broken = 0;
    // Steps through all 256 choices of the elements before one comes again.
    wanted = 1;
    for (int n = 0; n < num_calls; n++) begin
      wanted = wanted * 8'd5 + 8'd3;
      foreach (t.s[i]) t.s[i].want = wanted[i];
      if (t.randomize()) drawn++;
      foreach (t.s[i]) if (t.s[i].on && !wanted[i]) broken++;
    end

    $display("tied-to-changing-state done: drawn=%0d broken=%0d", drawn,
             broken);
    $finish;
  end
endmodule
