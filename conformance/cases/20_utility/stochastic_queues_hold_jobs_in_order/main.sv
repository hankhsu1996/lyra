// The queue tasks manage queues of jobs, each named by an integer that is one
// queue wherever in the design it is written (LRM 20.15.1). A queue gives its
// jobs back first-in first-out or last-in first-out by its type (Table 20-9),
// each with the inform_id stored beside it (LRM 20.15.2, 20.15.3), holds no
// more than its maximum length, and says through $q_full whether another fits
// (LRM 20.15.4). $q_exam answers how many it holds and the maximum it has held
// (Table 20-10); this queue is filled to the length it was created with, so
// that maximum is one number however the table is read. Every call reports how
// it went in its status argument (Table 20-11), and an argument is converted
// as in any assignment, so variables of other integral types serve.
module Top;
  localparam int FIFO = 1, LIFO = 2;
  localparam int LENGTH = 1, MAXIMUM = 3;
  localparam int OK = 0, FULL = 1, UNDEFINED = 2, EMPTY = 3;
  localparam int BAD_TYPE = 4, BAD_LENGTH = 5, DUPLICATE = 6;
  localparam int UNSET = -1;

  Producer producer ();

  int status = UNSET;
  integer job, inform;
  int value;

  byte signed narrow_job;
  logic signed [63:0] wide_inform;
  logic [3:0] upper;
  logic [27:0] lower;
  int statuses[2];

  // Each check leaves the status as no call answers it, so the next one fails
  // where its call wrote none.
  function automatic void answered(string what, int expected);
    if (status !== expected)
      $fatal(1, "%s answered status %0d, expected %0d", what, status, expected);
    status = UNSET;
  endfunction

  function automatic void succeeded(string what);
    answered(what, OK);
  endfunction

  task automatic remove(int id, int expected_job, int expected_inform);
    $q_remove(id, job, inform, status);
    succeeded("$q_remove");
    if (job !== expected_job || inform !== expected_inform)
      $fatal(1, "queue %0d gave job %0d with %0d, expected %0d with %0d", id,
             job, inform, expected_job, expected_inform);
  endtask

  task automatic holds(int id, int length, int maximum);
    value = UNSET;
    $q_exam(id, LENGTH, value, status);
    succeeded("$q_exam");
    if (value !== length)
      $fatal(1, "queue %0d holds %0d, expected %0d", id, value, length);
    value = UNSET;
    $q_exam(id, MAXIMUM, value, status);
    succeeded("$q_exam");
    if (value !== maximum)
      $fatal(1, "queue %0d held at most %0d, expected %0d", id, value, maximum);
  endtask

  task automatic is_full(int id, int expected);
    value = $q_full(id, status);
    succeeded("$q_full");
    if (value !== expected)
      $fatal(1, "$q_full(%0d) is %0d, expected %0d", id, value, expected);
  endtask

  initial begin
    $q_initialize(1, FIFO, 3, status);
    succeeded("$q_initialize");
    $q_initialize(-2, LIFO, 3, status);
    succeeded("$q_initialize");

    for (int i = 1; i <= 3; i++) begin
      is_full(1, 0);
      $q_add(1, i, 10 * i, status);
      succeeded("$q_add");
      is_full(-2, 0);
      $q_add(-2, i, -10 * i, status);
      succeeded("$q_add");
    end
    is_full(1, 1);
    is_full(-2, 1);
    holds(1, 3, 3);
    holds(-2, 3, 3);

    // A job refused by a full queue leaves it as it was.
    $q_add(1, 99, 99, status);
    answered("$q_add to a full queue", FULL);
    holds(1, 3, 3);

    // Jobs added after others left still take their turn.
    remove(1, 1, 10);
    remove(-2, 3, -30);
    is_full(1, 0);
    $q_add(1, 4, 40, status);
    $q_add(-2, 4, -40, status);
    remove(1, 2, 20);
    remove(1, 3, 30);
    remove(1, 4, 40);
    remove(-2, 4, -40);
    remove(-2, 2, -20);
    remove(-2, 1, -10);
    holds(1, 0, 3);
    holds(-2, 0, 3);

    $q_remove(1, job, inform, status);
    answered("$q_remove from an empty queue", EMPTY);

    $q_add(7, 1, 1, status);
    answered("$q_add to no queue", UNDEFINED);
    $q_remove(7, job, inform, status);
    answered("$q_remove from no queue", UNDEFINED);
    value = $q_full(7, status);
    answered("$q_full of no queue", UNDEFINED);
    $q_exam(7, LENGTH, value, status);
    answered("$q_exam of no queue", UNDEFINED);

    // A queue that could not be created is not there afterwards.
    $q_initialize(7, 0, 3, status);
    answered("$q_initialize with type 0", BAD_TYPE);
    $q_initialize(7, 3, 3, status);
    answered("$q_initialize with type 3", BAD_TYPE);
    $q_initialize(7, FIFO, 0, status);
    answered("$q_initialize with length 0", BAD_LENGTH);
    $q_initialize(7, LIFO, -1, status);
    answered("$q_initialize with length -1", BAD_LENGTH);
    $q_add(7, 1, 1, status);
    answered("$q_add to a queue not created", UNDEFINED);

    // Creating one again changes nothing of the queue that is there.
    $q_add(1, 5, 50, status);
    $q_initialize(1, LIFO, 9, status);
    answered("$q_initialize of a queue there is", DUPLICATE);
    $q_add(1, 6, 60, status);
    remove(1, 5, 50);
    remove(1, 6, 60);

    // A step of a for loop may be a call (LRM 12.7.1), made once an iteration.
    for (int i = 0; i < 2; i++, $q_add(1, i, 10 * i, status)) begin
    end
    succeeded("$q_add as the step of a loop");
    remove(1, 1, 10);
    remove(1, 2, 20);

    // Another scope's queue, and variables of other types and shapes.
    #1;
    statuses[1] = UNSET;
    $q_remove(20, narrow_job, wide_inform, statuses[1]);
    if (narrow_job !== -8'sd5 || wide_inform !== -64'sd6 || statuses[1] !== OK)
      $fatal(1, "narrow and wide variables took %0d and %0d, status %0d",
             narrow_job, wide_inform, statuses[1]);
    $q_remove(20, {upper, lower}, job[7:0], status);
    if ({upper, lower} !== 32'h8000_0001 || job[7:0] !== 8'h34)
      $fatal(1, "a concatenation and a part-select took %h%h and %h", upper,
             lower, job[7:0]);

    $display("All checks passed");
  end
endmodule

module Producer;
  shortint id = 20;
  int status = -1;

  initial begin
    $q_initialize(id, 2'b01, 8'd4, status);
    $q_add(id, -8'sd5, -64'sd6, status);
    $q_add(id, 64'h7_8000_0001, 16'h1234, status);
    if (status !== 0) $fatal(1, "the producer's $q_add answered %0d", status);
  end
endmodule
