// The queue tasks answer through integer output arguments (LRM 20.15), and the
// standard does not say what one holds where there is nothing to answer: the
// job of a $q_remove that found none, a statistic of a queue that is not
// there, or a time no job has given yet. Lyra leaves each as an integer nothing
// assigned, which is x (LRM Table 6-7), so it is never mistaken for a job or a
// wait of 0; a time with nothing to measure is no failure of $q_exam, so its
// status is 0. $q_full answers an int, which holds no x, and answers 0. An id
// with an x or z bit names no queue, so a call given one answers status 2,
// $q_initialize among them, rather than reaching the queue its known bits
// spell; a type or a length with one is answered as one that is not allowed.
// The job_id and inform_id a queue was handed come back as they were, x and z
// bits among them.
module Top;
  localparam int LENGTH = 1, INTERARRIVAL = 2, MAXIMUM = 3, SHORTEST = 4,
                 LONGEST = 5, AVERAGE = 6;

  integer job, inform, value, unset;
  int status, answer;

  task automatic unknown(string what, integer held, int expected);
    if (held !== 'x) $fatal(1, "%s left %0d, expected x", what, held);
    if (status !== expected)
      $fatal(1, "%s answered status %0d, expected %0d", what, status, expected);
  endtask

  task automatic answered(string what, int expected);
    if (status !== expected)
      $fatal(1, "%s answered status %0d, expected %0d", what, status, expected);
  endtask

  initial begin
    $q_initialize(0, 1, 2, status);

    {job, inform} = '0;
    $q_remove(0, job, inform, status);
    unknown("the job_id of an empty queue", job, 3);
    unknown("the inform_id of an empty queue", inform, 3);
    {job, inform} = '0;
    $q_remove(1, job, inform, status);
    unknown("the job_id of no queue", job, 2);
    unknown("the inform_id of no queue", inform, 2);
    value = 0;
    $q_exam(1, LENGTH, value, status);
    unknown("the length of no queue", value, 2);
    answer = 7;
    answer = $q_full(1, status);
    answered("$q_full of no queue", 2);
    if (answer !== 0) $fatal(1, "$q_full of no queue is %0d", answer);

    $q_exam(0, LENGTH, value, status);
    if (value !== 0) $fatal(1, "an empty queue holds %0d", value);
    $q_exam(0, MAXIMUM, value, status);
    if (value !== 0) $fatal(1, "a queue never used held %0d", value);
    $q_exam(0, INTERARRIVAL, value, status);
    unknown("the time between no arrivals", value, 0);
    $q_exam(0, SHORTEST, value, status);
    unknown("the shortest of no waits", value, 0);
    $q_exam(0, LONGEST, value, status);
    unknown("the longest of no waits", value, 0);
    $q_exam(0, AVERAGE, value, status);
    unknown("the average of no waits", value, 0);

    // One job has arrived and none has left.
    $q_add(0, 32'h1x, 32'hz2, status);
    answered("$q_add of a job with unknown bits", 0);
    $q_exam(0, INTERARRIVAL, value, status);
    unknown("the time between one arrival", value, 0);
    $q_exam(0, SHORTEST, value, status);
    unknown("the shortest wait with none over", value, 0);
    $q_exam(0, AVERAGE, value, status);
    unknown("the average wait with none over", value, 0);
    $q_exam(0, LONGEST, value, status);
    if (value !== 0 || status !== 0)
      $fatal(1, "the job just added has waited %0d", value);

    $q_add(unset, 1, 1, status);
    answered("$q_add to an unknown id", 2);
    $q_remove(unset, job, inform, status);
    unknown("the job_id of an unknown id", job, 2);
    $q_exam(unset, LENGTH, value, status);
    unknown("the length of an unknown id", value, 2);
    answer = $q_full(unset, status);
    answered("$q_full of an unknown id", 2);
    $q_initialize(unset, 1, 1, status);
    answered("$q_initialize of an unknown id", 2);
    $q_initialize(5, 'x, 1, status);
    answered("$q_initialize with an unknown type", 4);
    $q_initialize(5, 1, 'x, status);
    answered("$q_initialize with an unknown length", 5);
    // With several at once, the first of the table's codes is answered.
    $q_initialize(0, 3, 0, status);
    answered("$q_initialize with a bad type and length", 4);
    $q_initialize(0, 1, 0, status);
    answered("$q_initialize of a queue there is with a bad length", 5);

    $q_remove(0, job, inform, status);
    if (job !== 32'h1x || inform !== 32'hz2)
      $fatal(1, "the job came back as %h with %h", job, inform);
    $display("All checks passed");
  end
endmodule
