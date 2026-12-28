// LRM Table 20-11 lets $q_initialize answer 7 where there is not enough memory
// to create the queue, and does not say what memory a queue takes. Lyra takes
// it for the jobs a queue holds and not for its maximum length, so a queue of
// the greatest length an integer states is created and used as any other is.
module Top;
  int status = -1, full = -1;
  integer job, inform;

  initial begin
    $q_initialize(1, 1, 2147483647, status);
    if (status !== 0) $fatal(1, "$q_initialize answered status %0d", status);
    $q_add(1, 2, 3, status);
    full = $q_full(1, status);
    if (full !== 0 || status !== 0)
      $fatal(1, "$q_full is %0d with status %0d", full, status);
    $q_remove(1, job, inform, status);
    if (job !== 2 || inform !== 3)
      $fatal(1, "the job came back as %0d with %0d", job, inform);
    $display("All checks passed");
  end
endmodule
