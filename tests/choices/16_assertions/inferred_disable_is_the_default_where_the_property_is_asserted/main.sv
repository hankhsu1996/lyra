// `$inferred_disable` is the disable condition of the `default disable iff`
// declaration whose scope includes the call, and is replaced as determined
// where the property is instantiated (LRM 16.14.7). For a property declared in
// one scope and asserted in a block with a default of its own, the call stands
// in the first and the instance in the second, and the standard does not say
// which sentence governs. Lyra takes the default where the instance stands.
// This case holds Lyra to that.
module Top;
  logic clk = 0;
  // Held through the ticks at 5, 15, 25 and 35.
  logic rst = 1;
  // Held through the ticks at 5 up to 65.
  logic block_rst = 1;

  default disable iff rst;

  property never_inferred(r = $inferred_disable);
    @(posedge clk) disable iff (r) 1'b0;
  endproperty

  always #5 clk = ~clk;
  initial #40 rst = 0;
  initial #70 block_rst = 0;

  if (1) begin : overrides
    default disable iff block_rst;
    int fails = 0;
    assert property (never_inferred) else fails++;
  end

  initial #100 $finish;

  final begin
    // The clock rises at 5, 15, ..., 95, the last three ticks after
    // `block_rst` falls.
    if (overrides.fails !== 3)
      $fatal(1, "'$inferred_disable' in a block with its own default left %0d ticks, expected 3",
             overrides.fails);
    $display("All checks passed");
  end
endmodule
