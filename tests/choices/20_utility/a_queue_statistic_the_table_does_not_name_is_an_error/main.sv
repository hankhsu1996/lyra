// @reports: error line=18 message="'$q_exam' has no statistic 7"
//
// $q_exam answers the statistic its q_stat_code names (LRM Table 20-10), and
// the standard does not say what a code outside the table asks for. No status
// code of LRM Table 20-11 says so either, so none of them would be true of the
// call. Lyra ends the run with an error at the call.
module Top;
  int status, value, code;

  initial begin
    // A queue that is not there is answered first, by its own status.
    code = 7;
    $q_exam(1, code, value, status);
    if (status !== 2) $fatal(1, "$q_exam of no queue left status %0d", status);

    $q_initialize(1, 1, 1, status);
    $display("Ready for the report");
    $q_exam(1, code, value, status);
    $display("All checks passed");
  end
endmodule
