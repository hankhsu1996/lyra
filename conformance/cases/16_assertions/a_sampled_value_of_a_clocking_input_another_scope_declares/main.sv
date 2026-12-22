// The sampled value of a clocking block input is the value its block samples
// at the clocking event (LRM 16.5.1, 14.13), whichever scope reads it: one
// naming the input by a hierarchical name, and one reaching it through a
// virtual interface (LRM 25.9), read it as the block's own scope does, now and
// as of an earlier tick (LRM 16.9.3).
interface Bus;
  bit clk;
  int a = 0;

  clocking cb @(posedge clk);
    input a;
  endclocking
endinterface

module Reader;
  int checks = 0;
  int failures = 0;

  always @(posedge Top.bus.clk) begin
    checks++;
    if ($sampled(Top.bus.cb.a) !== $sampled(Top.bus.a)) begin
      failures++;
      $display("$sampled(Top.bus.cb.a) was %0d, expected %0d",
               $sampled(Top.bus.cb.a), $sampled(Top.bus.a));
    end
    if ($past(Top.bus.cb.a, 1, 1'b1, @(posedge Top.bus.clk)) !==
        $past(Top.bus.a, 1, 1'b1, @(posedge Top.bus.clk))) begin
      failures++;
      $display("$past(Top.bus.cb.a) was %0d, expected %0d",
               $past(Top.bus.cb.a, 1, 1'b1, @(posedge Top.bus.clk)),
               $past(Top.bus.a, 1, 1'b1, @(posedge Top.bus.clk)));
    end
  end
endmodule

module Top;
  Bus bus();
  Reader reader();
  virtual Bus vif = bus;
  int checks = 0;
  int failures = 0;

  always #5 bus.clk = !bus.clk;
  always @(negedge bus.clk) bus.a = bus.a + 1;

  always @(posedge bus.clk) begin
    checks++;
    if ($sampled(vif.cb.a) !== $sampled(bus.a)) begin
      failures++;
      $display("$sampled(vif.cb.a) was %0d, expected %0d", $sampled(vif.cb.a),
               $sampled(bus.a));
    end
    if ($past(vif.cb.a, 1, 1'b1, @(posedge bus.clk)) !==
        $past(bus.a, 1, 1'b1, @(posedge bus.clk))) begin
      failures++;
      $display("$past(vif.cb.a) was %0d, expected %0d",
               $past(vif.cb.a, 1, 1'b1, @(posedge bus.clk)),
               $past(bus.a, 1, 1'b1, @(posedge bus.clk)));
    end
  end

  initial #50 $finish;

  final begin
    if (checks != 5) $fatal(1, "%0d checks ran, expected 5", checks);
    if (reader.checks != 5)
      $fatal(1, "%0d checks ran in reader, expected 5", reader.checks);
    if (failures != 0) $fatal(1, "%0d of %0d checks failed", failures, checks);
    if (reader.failures != 0)
      $fatal(1, "%0d of %0d checks failed in reader", reader.failures,
             reader.checks);
    $display("All checks passed");
  end
endmodule
