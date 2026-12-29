// @reports: error line=12 time=1 scope=Top
//
// A `wait_order` that fails with no else clause calls `$error` by default (LRM
// 15.5.4, 20.10), which reports where the statement is written, and when.
module Top;
  event a, b;

  initial begin
    $display("Ready for the report");
    fork
      begin
        wait_order (a, b) $fatal(1, "succeeded out of order");
      end
      #1 -> b;
    join
    $display("All checks passed");
  end
endmodule
