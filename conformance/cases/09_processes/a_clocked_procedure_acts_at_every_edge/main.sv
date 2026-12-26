// A clocked procedure executes at every edge its event control names (LRM
// 9.4.2), so each thing it does beside assigning its targets is done once an
// edge though nothing it reads has changed: counting in a static variable of a
// function, advancing a seed (LRM 20.14.1), reading the time (LRM 20.3),
// appending to a queue, writing an object, triggering an event, running an
// assertion's action, assigning as it goes, testing the clock itself.
class Tally;
  int n = 0;
  function void Add();
    n++;
  endfunction
endclass

module Top;
  logic clk = 0;
  logic gate = 1;
  int d = 3;

  int counted, seed, drawn, as_it_goes, asserted, triggers, high, gated;
  time at;
  int appended[$];
  event struck;
  Tally tally = new;

  function int Count();
    static int calls = 0;
    calls++;
    return calls;
  endfunction

  function automatic void Append(int value);
    appended.push_back(value);
  endfunction

  always @(posedge clk) counted <= Count();
  always @(posedge clk) drawn <= $random(seed);
  always @(posedge clk) at <= $time;
  always @(posedge clk) Append(d);
  always @(posedge clk) tally.Add();
  always @(posedge clk) ->struck;
  always @(posedge clk) assert (d == 3) asserted++;
  always @(posedge clk) as_it_goes = as_it_goes + d;
  always @(clk) if (clk) high <= high + 1;
  always @(posedge clk iff gate) gated <= gated + 1;

  always @(struck) triggers++;

  task automatic Expect(string what, int got, int wanted);
    if (got !== wanted)
      $fatal(1, "%s was %0d, expected %0d", what, got, wanted);
  endtask

  initial begin
    seed = 1;
    for (int edges = 1; edges <= 6; edges++) begin
      int seed_before;
      seed_before = seed;
      if (edges == 5) gate = 0;
      #1 clk = 1;
      #1;
      if (at !== $time - 1)
        $fatal(1, "the time read was %0t, expected %0t", at, $time - 1);
      if (seed === seed_before) $fatal(1, "edge %0d drew no number", edges);
      clk = 0;
      #1;
      Expect("the function's count", counted, edges);
      Expect("the queue's size", appended.size(), edges);
      Expect("the object's count", tally.n, edges);
      Expect("the triggers", triggers, edges);
      Expect("the assertion's action", asserted, edges);
      Expect("the running sum", as_it_goes, 3 * edges);
      Expect("the high phases", high, edges);
      Expect("the gated edges", gated, edges < 5 ? edges : 4);
    end
    $display("All checks passed");
  end
endmodule
