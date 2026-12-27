// A process that killed itself waits for nothing again, and one another process
// suspended leaves its event control: a change while it is suspended does not
// resume it, and once resumed it is sensitive again (LRM 9.7). Neither changes
// what another process waiting on the same bits is told (LRM 9.4.2). So of
// several procedures counting the changes of one part of a variable, each
// counts what happens while it runs, whichever of the others was stopped, and
// the part changes before any is stopped as well as after. The changes come one
// to a step.
module Top;
  logic [99:0] v = '0;
  process paused_bit, paused_run;
  int killed_bit = 0, held_bit = 0, going_bit = 0;
  int killed_run = 0, held_run = 0, going_run = 0;

  always @(v[3]) begin
    killed_bit++;
    if (killed_bit == 2) process::self().kill();
  end
  always @(v[3]) begin
    paused_bit = process::self();
    held_bit++;
  end
  always @(v[3]) going_bit++;

  always @(v[70:62]) begin
    killed_run++;
    if (killed_run == 2) process::self().kill();
  end
  always @(v[70:62]) begin
    paused_run = process::self();
    held_run++;
  end
  always @(v[70:62]) going_run++;

  task automatic move();
    #1;
    v[3] = ~v[3];
    v[65] = ~v[65];
  endtask

  task automatic expect_counts(string when_, int killed, int held, int going);
    #1;
    if (killed_bit !== killed || killed_run !== killed)
      $fatal(1, "%s the killed counted %0d and %0d, expected %0d", when_,
             killed_bit, killed_run, killed);
    if (held_bit !== held || held_run !== held)
      $fatal(1, "%s the suspended counted %0d and %0d, expected %0d", when_,
             held_bit, held_run, held);
    if (going_bit !== going || going_run !== going)
      $fatal(1, "%s the others counted %0d and %0d, expected %0d", when_,
             going_bit, going_run, going);
  endtask

  initial begin
    move();
    expect_counts("before any stopped,", 1, 1, 1);
    move();
    expect_counts("as one was killed,", 2, 2, 2);
    move();
    expect_counts("after one was killed,", 2, 3, 3);
    paused_bit.suspend();
    paused_run.suspend();
    move();
    expect_counts("while one was suspended,", 2, 3, 4);
    paused_bit.resume();
    paused_run.resume();
    move();
    expect_counts("once it was resumed,", 2, 4, 5);
    $display("All checks passed");
    $finish;
  end
endmodule
