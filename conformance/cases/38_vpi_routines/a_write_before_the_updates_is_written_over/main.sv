// A callback in the Pre-NBA region runs once what a clock's edge woke has run,
// and before the nonblocking updates that scheduled (LRM 4.4.3.3, 38.36.2). So
// an input it writes is read at the next edge and not at this one, and a target
// it writes is written over by this edge's update, however long the clocked
// procedures had found nothing changed.
module Top;
  import "DPI-C" context function int write_before_the_updates(
      string name, int value);

  logic clk = 0;
  int d = 1;
  int q, r;
  int n = 0;

  always @(posedge clk) q <= d;
  always_ff @(posedge clk) r <= q;
  always @(posedge clk) n <= n + 1;

  task automatic Cycle(int times = 1);
    repeat (times) begin
      #1 clk = 1;
      #1 clk = 0;
    end
  endtask

  // Has `value` written to the variable named `name` at the next edge, once
  // what the edge wakes has run.
  task automatic CycleWriting(string name, int value);
    #1;
    if (write_before_the_updates(name, value) !== 0)
      $fatal(1, "placing the write of %s failed", name);
    clk = 1;
    #1 clk = 0;
  endtask

  task automatic Expect(string what, int got, int wanted);
    if (got !== wanted)
      $fatal(1, "%s was %0d, expected %0d", what, got, wanted);
  endtask

  initial begin
    Cycle(4);
    CycleWriting("Top.d", 2);
    Expect("the input written", d, 2);
    Expect("q at the edge its input followed", q, 1);
    Cycle();
    Expect("q an edge later", q, 2);
    Expect("r an edge later", r, 1);
    Cycle();
    Expect("r two edges later", r, 2);

    Cycle(4);
    CycleWriting("Top.q", 50);
    Expect("q written before its update", q, 2);
    Expect("r beside it", r, 2);
    Cycle();
    Expect("r an edge after that", r, 2);

    Cycle(4);
    CycleWriting("Top.n", 1000);
    Expect("the count written before its update", n, 18);

    $display("All checks passed");
    $finish;
  end
endmodule
