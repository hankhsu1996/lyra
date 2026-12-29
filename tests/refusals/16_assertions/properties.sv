module Top;
  bit clk, a;
  int v;

  sequence matched;
    @(posedge clk) a;
  endsequence

  property counts_down(local input int n);
    n == 0 or (1 |=> counts_down(n - 1));
  endproperty

  property follows(int last);
    int now;
    (v == last, now = v) |=> follows(now);  // refused: a recursive property whose arguments do not repeat within a few steps is not yet supported in a concurrent assertion
  endproperty

  assert property (@(posedge clk) counts_down(v));
  assert property (@(posedge clk) follows(v));
  cover property (@(posedge clk) a ##1 a);
  cover sequence (@(posedge clk) a ##1 a);  // refused: a 'cover sequence' statement is not yet supported in a concurrent assertion
  assert property (@(posedge clk) v inside {1, 2});
  assert property (@(posedge clk) v dist {1 := 1, 2 := 2});  // refused: 'dist' in an assertion is not yet supported
  assert property (@(posedge clk) matched);
  assert property (@(posedge clk) matched.triggered |-> a);  // refused: a sequence used as an event, or its 'triggered' or 'matched' method, is not yet supported
endmodule
