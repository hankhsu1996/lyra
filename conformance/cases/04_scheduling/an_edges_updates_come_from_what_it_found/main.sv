// What an edge wakes runs in the Active region, ahead of anything in the
// Inactive one, and the nonblocking updates it schedules are made after both,
// in the order their assignments executed (LRM 4.4.2, 4.5, 4.6). So a write in
// the Inactive region of the edge's own time step is not what the clocked
// procedures read at that edge, and their updates are made over it; and an
// update scheduled there is made after theirs. All of this holds at an edge
// before which nothing the procedures read had changed for some time.
interface Bus;
  int q, r, s;
endinterface

module Stage (
    Bus bus,
    input logic clk,
    input int d
);
  always @(posedge clk) bus.q <= d;
  always_ff @(posedge clk) bus.r <= bus.q;
  always @(posedge clk) bus.s <= bus.s;
endmodule

module Top;
  logic clk = 0;
  int d = 1;
  Bus bus ();
  virtual Bus view = bus;
  Stage stage (.bus, .clk, .d);

  int n, seen, twice;
  initial n = 0;
  always @(posedge clk) n <= n + 1;

  task automatic Cycle(int times = 1);
    repeat (times) begin
      #1 clk = 1;
      #1 clk = 0;
    end
  endtask

  task automatic Expect(string what, int got, int wanted);
    if (got !== wanted)
      $fatal(1, "%s was %0d, expected %0d", what, got, wanted);
  endtask

  initial begin
    bus.s = 7;

    // An input that changes after the edge is read at the next one.
    Cycle(4);
    #1 clk = 1;
    #0 d = 2;
    #1;
    Expect("q at the edge its input followed", bus.q, 1);
    clk = 0;
    Cycle();
    Expect("q an edge later", bus.q, 2);
    Expect("r an edge later", bus.r, 1);

    // A target written after the edge is written over by the edge's update.
    Cycle(4);
    #1 clk = 1;
    #0 view.q = 50;
    seen = bus.q;
    #1;
    Expect("q as it was written", seen, 50);
    Expect("q written after the edge", bus.q, 2);
    Expect("r beside it", bus.r, 2);
    clk = 0;

    // The input and then the target, both after the edge.
    Cycle(4);
    #1 clk = 1;
    #0 d = 3;
    view.q = 51;
    #1;
    Expect("q with both written after the edge", bus.q, 2);
    clk = 0;
    Cycle(4);

    // An update scheduled before the edge is made before the edge's own, and
    // one scheduled after it, after.
    #1 view.q <= 52;
    clk = 1;
    #1;
    Expect("q updated ahead of the edge", bus.q, 3);
    clk = 0;
    Cycle(4);
    #1 clk = 1;
    #0 view.q <= 53;
    #1;
    Expect("q updated behind the edge", bus.q, 53);
    Expect("r behind the edge", bus.r, 3);
    clk = 0;
    Cycle();
    Expect("r an edge after that", bus.r, 53);
    Expect("q an edge after that", bus.q, 3);

    // It stays behind the edge's own though the target is written after both.
    Cycle(4);
    #1 clk = 1;
    #0 view.q <= 54;
    view.q = 55;
    #1;
    Expect("q updated and then written behind the edge", bus.q, 54);
    clk = 0;

    // A variable that keeps itself takes back what it held at the edge.
    Cycle(4);
    #1 clk = 1;
    #0 view.s = 70;
    #1;
    Expect("s written after the edge", bus.s, 7);
    clk = 0;
    #1 view.s = 71;
    Cycle(2);
    Expect("s written between edges", bus.s, 71);

    // Two edges ahead of the updates of either: each reads what stood then.
    Cycle(4);
    twice = n;
    #1 clk = 1;
    #0 clk = 0;
    d = 4;
    #0 clk = 1;
    #0 d = 5;
    #1;
    Expect("the count of two edges in one step", n, twice + 1);
    Expect("q after two edges in one step", bus.q, 4);
    clk = 0;
    Cycle();
    Expect("q at the next edge", bus.q, 5);

    $display("All checks passed");
  end
endmodule
