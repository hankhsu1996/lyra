// @remakes:
//
// A line directive names another line for the text after it (LRM 22.12), so
// every report that text makes names another line, while no unit means
// anything else.

module Reports;
  logic failed;
`line 200 "reports.sv" 0
  initial if (failed) $error("the check failed");
endmodule

module Top;
  Reports reports ();
endmodule
