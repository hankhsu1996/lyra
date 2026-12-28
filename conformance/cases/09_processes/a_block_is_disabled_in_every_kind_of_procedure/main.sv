// A named block may stand in any procedure, and disabling it from inside goes
// on with the statement after the block (LRM 9.6.2), each time the procedure
// runs: an `always` that waits, an `always_comb`, an `always_ff`, an `initial`
// and a `final` (LRM 9.2). A disable written there may end the block it stands
// in directly, as a `break` or a `continue` of a loop does, or a block further
// out, past everything between them. A block declared in a module or a generate
// block is one per instance, so a disable of one instance's block leaves the
// other instances where they are.
module Leaf (
    input logic go
);
  int left_at = -1;
  int ran_on = 0;

  initial begin
    begin : held
      #20;
      ran_on = 1;
    end
    left_at = $time;
  end

  int triggered = 0;
  int reached = 0;
  always @(posedge go) begin
    begin : on_go
      triggered++;
      disable on_go;
      reached++;
    end
    triggered += 10;
  end
endmodule

module Top;
  logic clk = 0;
  logic go = 0;
  int d = 0;

  Leaf leaves[3] (.go(go));

  for (genvar i = 0; i < 2; i++) begin : gen
    int left_at = -1;
    initial begin
      begin : held
        #20;
      end
      left_at = $time;
    end
  end

  int comb_value;
  always_comb begin
    comb_value = 1;
    begin : limit
      if (d < 2) disable limit;
      comb_value = 2;
    end
    comb_value = comb_value + 10 * d;
  end

  int ff_runs = 0;
  int ff_past = 0;
  always_ff @(posedge clk) begin
    begin : skip
      ff_runs <= ff_runs + 1;
      if (d == 0) disable skip;
      ff_past <= ff_past + 1;
    end
  end

  int evens = 0;
  int seen = 0;
  int past_search = 0;
  initial begin
    begin : search
      for (int i = 0; i < 10; i++) begin : each
        if (i % 2 == 1) disable each;
        evens++;
        if (i == 6) begin : found
          seen = i;
          disable search;
        end
      end
      past_search = 1;
    end
  end

  int thread_runs = 0;
  int thread_past = 0;
  always begin
    begin : turn
      #1;
      thread_runs++;
      if (thread_runs < 3) disable turn;
      thread_past++;
    end
    if (thread_runs == 4) wait (0);
  end

  initial begin
    #1 clk = 1;
    #1 clk = 0;
    d = 3;
    #1 clk = 1;
    #1 clk = 0;
    go = 1;
    #1 go = 0;
    #1 go = 1;
    #1 disable leaves[1].held;
    disable gen[0].held;
  end

  int in_final = 9;
  final begin
    begin : ending
      in_final = 1;
      disable ending;
      in_final = 2;
    end
    if (in_final !== 1) $fatal(1, "in_final was %0d, expected 1", in_final);
    if (leaves[0].left_at !== 20)
      $fatal(1, "the first leaf left at %0d, expected 20", leaves[0].left_at);
    if (leaves[1].left_at !== 7)
      $fatal(1, "the disabled leaf left at %0d, expected 7", leaves[1].left_at);
    if (leaves[2].left_at !== 20)
      $fatal(1, "the last leaf left at %0d, expected 20", leaves[2].left_at);
    if (leaves[0].ran_on !== 1)
      $fatal(1, "leaves[0].ran_on was %0d, expected 1", leaves[0].ran_on);
    if (leaves[1].ran_on !== 0)
      $fatal(1, "leaves[1].ran_on was %0d, expected 0", leaves[1].ran_on);
    if (leaves[2].triggered !== 22)
      $fatal(1, "triggered was %0d, expected 22", leaves[2].triggered);
    if (leaves[2].reached !== 0)
      $fatal(1, "reached was %0d, expected 0", leaves[2].reached);
    if (gen[0].left_at !== 7)
      $fatal(1, "gen[0] left at %0d, expected 7", gen[0].left_at);
    if (gen[1].left_at !== 20)
      $fatal(1, "gen[1] left at %0d, expected 20", gen[1].left_at);
    if (comb_value !== 32)
      $fatal(1, "comb_value was %0d, expected 32", comb_value);
    if (ff_runs !== 2) $fatal(1, "ff_runs was %0d, expected 2", ff_runs);
    if (ff_past !== 1) $fatal(1, "ff_past was %0d, expected 1", ff_past);
    if (evens !== 4) $fatal(1, "evens was %0d, expected 4", evens);
    if (seen !== 6) $fatal(1, "seen was %0d, expected 6", seen);
    if (past_search !== 0)
      $fatal(1, "past_search was %0d, expected 0", past_search);
    if (thread_runs !== 4)
      $fatal(1, "thread_runs was %0d, expected 4", thread_runs);
    if (thread_past !== 2)
      $fatal(1, "thread_past was %0d, expected 2", thread_past);
    $display("All checks passed");
  end
endmodule
