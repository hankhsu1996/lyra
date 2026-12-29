// The sampled value of an expression holding a function call is the function
// called on the sampled values of its arguments (LRM 16.5.1). That holds for an
// argument a `const ref` formal takes (LRM 13.5.2) as for one an `input` does,
// for a whole variable, an element of an array and an array, in `$sampled`, in
// `$past` and in a concurrent assertion. An automatic variable's sampled value
// is its current one.
//
// `v` starts at 3 and is advanced by 2 at each positive edge before anything
// reads it there, so at the k-th edge its sampled value is 3 + 2(k - 1). The
// element `words[1]` is always twice `v`.
module Top;
  bit clk = 0;
  logic [7:0] v = 3;
  logic [7:0] words[3] = '{8'd1, 8'd6, 8'd1};
  int edges = 0;
  int held = 0;
  int wrong = 0;

  default clocking @(posedge clk);
  endclocking

  function automatic logic [7:0] plus_one(const ref logic [7:0] x);
    return x + 1;
  endfunction

  function automatic logic [7:0] total(const ref logic [7:0] x[3]);
    return x[0] + x[1] + x[2];
  endfunction

  function automatic void expect_value(
      string what, logic [7:0] got, logic [7:0] expected);
    if (got !== expected) begin
      $display("edge %0d: %s was %0d, expected %0d", edges, what, got, expected);
      wrong++;
    end
  endfunction

  function automatic logic [7:0] sampled_v(int back);
    int tick = edges - back;
    return 8'(tick < 1 ? 3 : 3 + 2 * (tick - 1));
  endfunction

  always @(posedge clk) begin
    automatic logic [7:0] now;
    edges = edges + 1;
    now = 8'(edges);
    expect_value("now", plus_one(v), sampled_v(0) + 8'd3);
    expect_value("sampled", $sampled(plus_one(v)), sampled_v(0) + 8'd1);
    expect_value("past", $past(plus_one(v)), sampled_v(1) + 8'd1);
    expect_value("sampled element", $sampled(plus_one(words[1])),
                 sampled_v(0) * 8'd2 + 8'd1);
    expect_value("past element", $past(plus_one(words[1])),
                 sampled_v(1) * 8'd2 + 8'd1);
    expect_value("sampled array", $sampled(total(words)), sampled_v(0) * 8'd2 + 8'd2);
    expect_value("past array", $past(total(words)), sampled_v(1) * 8'd2 + 8'd2);
    expect_value("sampled automatic", $sampled(plus_one(now)), 8'(edges + 1));
  end

  // Sampled at an edge, `edges` counts the edges before it.
  assert property (@(posedge clk) plus_one(v) == 8'(4 + 2 * edges)) held++;

  initial begin
    repeat (4) begin
      #2;
      v = v + 2;
      words[1] = v * 2;
      clk = 1;
      #1 clk = 0;
    end
  end

  final begin
    if (edges != 4) $fatal(1, "the clock reached %0d edges, expected 4", edges);
    if (held != 4) $fatal(1, "the assertion held %0d times, expected 4", held);
    if (wrong != 0) $fatal(1, "%0d reads were wrong", wrong);
    $display("All checks passed");
  end
endmodule
