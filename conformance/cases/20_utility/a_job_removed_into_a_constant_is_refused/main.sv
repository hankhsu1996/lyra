// @rejected:
//
// The job_id argument of $q_remove is an output that identifies the entry being
// removed (LRM 20.15.3), and a const variable cannot be written once it is
// initialized (LRM 6.20.6), so a conforming tool rejects this program.
module Top;
  const integer JOB = 3;
  integer inform;
  int status;

  initial begin
    $q_initialize(1, 1, 2, status);
    $q_add(1, 7, 8, status);
    $q_remove(1, JOB, inform, status);
    $display("the program the standard rejects ran with %0d", JOB);
  end
endmodule
