// $q_exam answers four statistics that are times (LRM Table 20-10), and the
// standard says neither the unit they are in, nor how a mean that is no whole
// number is answered, nor which jobs a wait is counted over. Lyra answers them
// as $time answers the time (LRM 20.3.1): in the time unit of the scope the
// call is written in, rounded to the nearest whole number, a half away from
// zero. The shortest and the average wait are over the jobs removed, whose
// waits have ended; the longest is over the jobs still there, as the table
// says. The time between arrivals is between jobs the queue took, so a job it
// refused is none, and the maximum length is the longest the queue has been
// rather than the length it was created with.
`timescale 1ns / 1ps
module Top;
  localparam int INTERARRIVAL = 2, MAXIMUM = 3, SHORTEST = 4, LONGEST = 5,
                 AVERAGE = 6;

  InPicoseconds fine ();

  int status;
  time value;

  task automatic examine(int code, time expected);
    $q_exam(1, code, value, status);
    if (status !== 0 || value !== expected)
      $fatal(1, "statistic %0d is %0d with status %0d, expected %0d", code,
             value, status, expected);
  endtask

  initial begin
    $q_initialize(1, 1, 3, status);
    #5 $q_add(1, 1, 0, status);
    #2 $q_add(1, 2, 0, status);
    // Arrivals at 5 and 7.
    examine(INTERARRIVAL, 2);
    #1 $q_remove(1, value, value, status);
    // The job that left waited 3, and the one still there has waited 1.
    examine(SHORTEST, 3);
    examine(LONGEST, 1);
    examine(AVERAGE, 3);
    examine(MAXIMUM, 2);
    #3;
    examine(LONGEST, 4);
    $q_add(1, 3, 0, status);
    $q_add(1, 4, 0, status);
    // Refused at 12: the queue holds the three it may.
    #1 $q_add(1, 5, 0, status);
    if (status !== 1) $fatal(1, "a full queue answered status %0d", status);
    // Arrivals at 5, 7, 11 and 11.
    examine(INTERARRIVAL, 2);
    fine.examine(INTERARRIVAL, 2000);
    examine(MAXIMUM, 3);

    // The second waited 5.25 and the third 1.25, beside the first's 3: they
    // are 3.1666 on average.
    #250ps;
    $q_remove(1, value, value, status);
    $q_remove(1, value, value, status);
    examine(SHORTEST, 1);
    fine.examine(SHORTEST, 1250);
    examine(LONGEST, 1);
    fine.examine(LONGEST, 1250);
    examine(AVERAGE, 3);
    fine.examine(AVERAGE, 3167);

    // Two arrivals 1 apart and one more 0 apart are 0.5 apart on average, and
    // 0.49 where they are 0.98 in all, though 0.98 itself rounds to 1.
    $q_initialize(2, 2, 3, status);
    $q_add(2, 1, 0, status);
    #1;
    $q_add(2, 2, 0, status);
    $q_add(2, 3, 0, status);
    $q_exam(2, INTERARRIVAL, value, status);
    if (value !== 1) $fatal(1, "a mean of a half is %0d, expected 1", value);
    $q_initialize(3, 2, 3, status);
    $q_add(3, 1, 0, status);
    #980ps;
    $q_add(3, 2, 0, status);
    $q_add(3, 3, 0, status);
    $q_exam(3, INTERARRIVAL, value, status);
    if (value !== 0) $fatal(1, "a mean of 0.49 is %0d, expected 0", value);
    fine.examine_queue(3, INTERARRIVAL, 490);

    // The last job in first out of a queue has waited the least, and the
    // longest wait is still the first's.
    #1 $q_remove(2, value, value, status);
    if (value !== 0) $fatal(1, "the job's inform_id is %0d", value);
    $q_exam(2, SHORTEST, value, status);
    if (value !== 2) $fatal(1, "the shortest wait is %0d, expected 2", value);
    $q_exam(2, LONGEST, value, status);
    if (value !== 3) $fatal(1, "the longest wait is %0d, expected 3", value);

    // A time too long for an integer is whole in a variable that holds it.
    #5_000_000_000ns;
    $q_exam(3, LONGEST, value, status);
    if (value !== 64'd5_000_000_002)
      $fatal(1, "the longest wait is %0d, expected 5000000002", value);

    // A mean is whole too, however long the waits: one of more picoseconds
    // than a real counts singly, and two whose sum is longer than a time holds.
    $q_initialize(4, 1, 2, status);
    $q_add(4, 1, 0, status);
    #9_007_199_254_741ns;
    #1ps;
    $q_remove(4, value, value, status);
    fine.examine_queue(4, AVERAGE, 64'd9_007_199_254_741_001);
    $q_initialize(5, 1, 2, status);
    $q_add(5, 1, 0, status);
    $q_add(5, 2, 0, status);
    #(64'd12_000_000_000_000_000);
    $q_remove(5, value, value, status);
    $q_remove(5, value, value, status);
    $q_exam(5, AVERAGE, value, status);
    if (value !== 64'd12_000_000_000_000_000)
      $fatal(1, "the average wait is %0d, expected 12000000000000000", value);
    $display("All checks passed");
  end
endmodule

`timescale 1ps / 1ps
module InPicoseconds;
  task automatic examine_queue(int id, int code, time expected);
    int status;
    time value;
    $q_exam(id, code, value, status);
    if (status !== 0 || value !== expected)
      $fatal(1, "statistic %0d is %0dps with status %0d, expected %0dps", code,
             value, status, expected);
  endtask

  task automatic examine(int code, time expected);
    examine_queue(1, code, expected);
  endtask
endmodule
