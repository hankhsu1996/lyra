// @reports-none: error
//
// The error a failing `wait_order` reports by default stands in for a missing
// else clause (LRM 15.5.4), so one whose else clause is an empty statement
// reports nothing as it fails, and neither does one without an else clause that
// succeeds.
module Top;
  event a, b;

  initial begin
    fork
      wait_order (a, b) $fatal(1, "succeeded out of order"); else;
      #1 -> b;
    join
    #1 fork
      wait_order (a, b);
      begin
        #1 -> a;
        -> b;
      end
    join
    $display("All checks passed");
  end
endmodule
