// @reports: error line=15 message="'$q_exam' is asked for a statistic that is unknown"
//
// A q_stat_code with an x or z bit names no statistic of LRM Table 20-10, and
// the standard does not say what it asks for. Lyra ends the run with an error at
// the call, as it does for a number the table does not have, rather than answer
// the statistic its known bits spell.
module Top;
  int status, value;

  initial begin
    $q_initialize(1, 1, 1, status);
    if (status !== 0) $fatal(1, "$q_initialize answered status %0d", status);

    $display("Ready for the report");
    $q_exam(1, 32'b0x1, value, status);
    $display("All checks passed");
  end
endmodule
