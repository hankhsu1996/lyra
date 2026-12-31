// A change a program makes is an event for the design's processes, which run
// once the reactive region set is empty (LRM 4.5, 24.3.2). So a process whose
// input a program changed runs after everything the program did in that time
// step, and what the program wrote over the process's output is written again,
// however many earlier changes of that input left the output as it was. Where
// no input changed, nothing runs the process, and what was written over its
// output stands. A forced variable keeps its value once released until it is
// next assigned (LRM 10.6.2).
module Gate (
    input logic x,
    input logic en,
    output logic y
);
  always @(x or en) y = x & en;
endmodule

module Middle (
    input logic x,
    input logic en,
    output logic y
);
  Gate inner (x, en, y);
endmodule

module Top;
  logic x = 1'b0, en = 1'b0;
  logic blocking, nonblocking, forced, part_of;
  logic [3:0] several;
  logic source = 1'b0;
  wire through_a_port, through_another, through_two;
  wire net = source;
  logic from_a_net, held;

  always @(x or en) blocking = x & en;
  always @(x or en) nonblocking = x & en;
  always_comb forced = x & en;
  always @(x or en) begin
    several[0] = x & en;
    several[2] = 1'b0;
  end
  always @(net or en) from_a_net = net & en;
  Gate gate (source, en, through_a_port);
  Gate another (source, en, through_another);
  Middle middle (source, en, through_two);

  Drive drive ();
endmodule

program Drive;
  task automatic Toggle();
    repeat (40) begin
      Top.x = !Top.x;
      Top.source = !Top.source;
      #1;
    end
  endtask

  task automatic Expect(string what, logic got, logic want);
    if (got !== want) $fatal(1, "%s was %b, expected %b", what, got, want);
  endtask

  task automatic WriteOver();
    Top.blocking = 1'b1;
    Top.nonblocking <= 1'b1;
    force Top.forced = 1'b1;
    release Top.forced;
    Top.several = 4'b1111;
  endtask

  task automatic ExpectAll(string what, logic want);
    Expect({what, ", blocking"}, Top.blocking, want);
    Expect({what, ", nonblocking"}, Top.nonblocking, want);
    Expect({what, ", forced"}, Top.forced, want);
    Expect({what, ", one bit"}, Top.several[0], want);
    Expect({what, ", another bit"}, Top.several[2], want);
    Expect({what, ", a bit nothing else writes"}, Top.several[1], 1'b1);
  endtask

  initial begin
    #1 Toggle();
    Top.x = !Top.x;
    WriteOver();
    #1 ExpectAll("the input changed first", 1'b0);

    Toggle();
    WriteOver();
    Top.x = !Top.x;
    #1 ExpectAll("the input changed last", 1'b0);

    Toggle();
    WriteOver();
    #1 ExpectAll("the input changed in earlier time steps", 1'b1);

    Toggle();
    Top.x <= !Top.x;
    Top.nonblocking <= 1'b1;
    #1 Expect("both nonblocking", Top.nonblocking, 1'b0);

    // The input is a port, changed by its source and then forced to that same
    // value.
    Toggle();
    Top.source = !Top.source;
    force Top.gate.x = Top.source;
    force Top.gate.y = 1'b1;
    release Top.gate.y;
    #1 Expect("a port changed by its source", Top.gate.y, 1'b0);
    release Top.gate.x;

    // The same port, changed by the force alone.
    Toggle();
    force Top.gate.x = !Top.source;
    force Top.gate.y = 1'b1;
    release Top.gate.y;
    #1 Expect("a port changed by a force", Top.gate.y, 1'b0);
    release Top.gate.x;

    // A port forced to the value it has, once by itself and once above the port
    // the process reads, each having been forced to many values before.
    Top.held = 1'b0;
    force Top.another.x = Top.held;
    force Top.middle.x = Top.held;
    repeat (40) #1 Top.held = !Top.held;
    #1 release Top.another.x;
    release Top.middle.x;
    repeat (5) Toggle();
    Top.source = !Top.source;
    #1 Top.held = Top.source;
    force Top.another.x = Top.held;
    force Top.another.y = 1'b1;
    release Top.another.y;
    force Top.middle.x = Top.held;
    force Top.middle.inner.y = 1'b1;
    release Top.middle.inner.y;
    #1 Expect("a port forced to its value", Top.another.y, 1'b1);
    Expect("a port above forced to its value", Top.middle.inner.y, 1'b1);
    release Top.another.x;
    release Top.middle.x;

    // A net, forced to another value than its driver's.
    Toggle();
    Top.held = !Top.source;
    force Top.net = Top.held;
    Top.from_a_net = 1'b1;
    #1 Expect("a net changed by a force", Top.from_a_net, 1'b0);
    release Top.net;

    $display("All checks passed");
  end
endprogram
