// An actual argument of a recursive instance may be a formal argument that is a
// local variable (LRM 16.12.17, Restriction 4). The instance then reads the
// value that variable had where the instance is written, and no later step's.
module Top;
  logic clk = 0;
  int seen = 0, seen_wrong = 0;
  int tick = -1;

  always #5 clk = ~clk;

  // Tick k = 0..5 lands at 10k + 5, and each value is written at 10k, so the
  // tick reads it sampled. `seen` counts 9, 3, 2, 1, and `seen_wrong` is `seen`
  // but for tick 2.
  localparam int SEEN[6] = '{9, 3, 2, 1, 0, 0};

  initial begin
    foreach (SEEN[k]) begin
      tick = k;
      seen = SEEN[k];
      seen_wrong = k == 2 ? 3 : SEEN[k];
      #10;
    end
    $finish;
  end

  property counts_down(value, expected, local input int left);
    (value == expected) and
    ((left > 0) |=> counts_down(value, left, left - 1));
  endproperty

  int held = 0, failed = 0;
  int wrong_held = 0, wrong_failed = 0, wrong_failed_at = -1;

  initial begin
    assert property (@(posedge clk) counts_down(seen, 9, 3)) held++;
    else failed++;
  end
  initial begin
    assert property (@(posedge clk) counts_down(seen_wrong, 9, 3)) wrong_held++;
    else begin
      wrong_failed++;
      wrong_failed_at = tick;
    end
  end

  final begin
    if (held !== 1 || failed !== 0) $fatal(1, "held %0d, failed %0d", held, failed);
    if (wrong_held !== 0 || wrong_failed !== 1 || wrong_failed_at !== 2)
      $fatal(1, "wrong: held %0d, failed %0d at %0d", wrong_held, wrong_failed, wrong_failed_at);
    $display("All checks passed");
  end
endmodule
