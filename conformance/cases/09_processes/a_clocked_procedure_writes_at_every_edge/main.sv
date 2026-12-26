// A clocked procedure executes at every edge its event control names, whether
// or not anything it reads has changed since the last one (LRM 9.4.2), so what
// something else put in its target lasts until the next edge and no longer: a
// force while it holds, a value a release leaves behind (LRM 10.6.2), a write
// through a virtual interface (LRM 25.9).
interface Port (
    input logic clk
);
  int held, driven;
  always @(posedge clk) driven <= held;
endinterface

module Checked (
    input logic clk,
    input logic en,
    input int d,
    output int q
);
  always_ff @(posedge clk) if (en) q <= d;
endmodule

module General (
    input logic clk,
    input logic en,
    input int d,
    output int q
);
  always @(posedge clk) if (en) q <= d;
endmodule

module Counter (
    input logic clk,
    output int n
);
  initial n = 0;
  always @(posedge clk) n <= n + 1;
endmodule

module Memory (
    input logic clk,
    input logic [1:0] at,
    output int read
);
  int words[4];
  always_ff @(posedge clk) read <= words[at];
endmodule

module Reset (
    input logic clk,
    input logic rst_n,
    input int d,
    output int q
);
  always_ff @(posedge clk or negedge rst_n)
    if (!rst_n) q <= -1;
    else q <= d;
endmodule

module Top;
  logic clk = 0;
  logic en = 1;
  logic rst_n = 1;
  logic [1:0] at = 2;
  int d = 3;
  int checked_q, general_q, n, read, reset_q;
  int counted;

  Checked checked (.clk, .en, .d, .q(checked_q));
  General general (.clk, .en, .d, .q(general_q));
  Counter counter (.clk, .n);
  Memory memory (.clk, .at, .read);
  Reset reset (.clk, .rst_n, .d, .q(reset_q));
  Port port (.clk);
  virtual Port view = port;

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
    port.held = 8;
    memory.words[2] = 20;
    memory.words[3] = 30;
    Cycle(4);
    Expect("the checked register", checked_q, 3);
    Expect("the general register", general_q, 3);
    Expect("the word read", read, 20);
    Expect("the register with a reset", reset_q, 3);
    Expect("the interface's register", port.driven, 8);

    counted = n;
    Cycle(5);
    Expect("the count", n, counted + 5);

    // A released variable keeps the forced value until it is next assigned,
    // which the next edge does though no input moved.
    force checked.q = 50;
    force general.q = 60;
    #1;
    Expect("the forced checked register", checked.q, 50);
    Expect("the forced general register", general.q, 60);
    Cycle(2);
    Expect("the checked register under a force", checked.q, 50);
    Expect("the general register under a force", general.q, 60);
    release checked.q;
    release general.q;
    #1;
    Expect("the released checked register", checked.q, 50);
    Expect("the released general register", general.q, 60);
    Cycle();
    Expect("the checked register after a release", checked.q, 3);
    Expect("the general register after a release", general.q, 3);

    // Released in the time step the edge is in, after what the edge woke ran
    // and before its updates land.
    Cycle(3);
    force general.q = 61;
    Cycle(2);
    #1 clk = 1;
    #0 release general.q;
    #1;
    Expect("the general register released before its update", general.q, 3);
    clk = 0;

    // A force of the value already held changes nothing until it is released.
    Cycle(2);
    force general.q = 3;
    d = 4;
    Cycle(2);
    Expect("the general register forced to what it held", general.q, 3);
    release general.q;
    Cycle();
    Expect("the general register once that is released", general.q, 4);
    Expect("the checked register given a new input", checked_q, 4);

    // Holding by an enable leaves the value whatever the data does.
    en = 0;
    d = 5;
    Cycle(3);
    Expect("the checked register held", checked_q, 4);
    Expect("the general register held", general_q, 4);
    en = 1;
    Cycle();
    Expect("the checked register enabled", checked_q, 5);
    Expect("the general register enabled", general_q, 5);

    // A write the design does not state as one of this variable.
    Cycle(3);
    view.driven = 90;
    #1;
    Expect("the interface's register written over", port.driven, 90);
    Cycle();
    Expect("the interface's register at the next edge", port.driven, 8);
    Cycle(3);
    view.driven <= 91;
    #1;
    Expect("the interface's register updated over", port.driven, 91);
    Cycle();
    Expect("the interface's register at the edge after", port.driven, 8);

    // A word written while another is being read, and then an address.
    memory.words[3] = 31;
    Cycle();
    Expect("the word read beside a written one", read, 20);
    memory.words[2] = 21;
    Cycle();
    Expect("the word read once written", read, 21);
    at = 3;
    Cycle();
    Expect("the word at another address", read, 31);

    // The reset's edge writes though the data stands, and so does the clock's
    // once the reset is over.
    Cycle(3);
    #1 rst_n = 0;
    #1;
    Expect("the register reset", reset_q, -1);
    Cycle(2);
    Expect("the register held in reset", reset_q, -1);
    rst_n = 1;
    #1;
    Expect("the register out of reset", reset_q, -1);
    Cycle();
    Expect("the register at the edge after its reset", reset_q, 5);

    $display("All checks passed");
  end
endmodule
