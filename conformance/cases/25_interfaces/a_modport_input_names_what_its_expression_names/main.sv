// A modport may give an input a name for an element or a part of what the
// interface declares (LRM 25.5.4). The name stands for that part as an output's
// or an inout's does, and the direction says only that the module does not
// write it. So where the part is a net's, the strength conversion writes the
// net's strength (LRM 21.2.1.4), and in a concurrent assertion the name has the
// sampled value of that part (LRM 16.5.1). A name for a range of bits or of
// elements has the type of that range, so a select of the name counts as a
// select of the declaration does. An input's name may also stand for a value no
// declaration holds: a bit chosen by a variable, or an expression.
interface Bus;
  bit clk;
  wire [3:0] lines;
  logic [7:0] data = 8'h00;
  logic [7:0] words[4] = '{8'h10, 8'h11, 8'h12, 8'h13};
  logic [1:0] sum;
  logic carry, over;
  int index = 1;

  assign (pull0, pull1) lines[1:0] = 2'b01;
  assign (weak0, weak1) lines[3:2] = 2'b10;

  modport view(
    input clk,
    input .line(lines[0]),
    input .upper(lines[3:2]),
    inout .driven_upper(lines[3:2]),
    input .middle(words[1:2]),
    output .written_middle(words[1:2]),
    input .low(data[3:0]),
    input .nested({data[1:0], {data[2], data[3]}}),
    output .written_nested({sum, {carry, over}}),
    input .chosen(data[index]),
    input .next(data[3:0] + 4'd1)
  );
endinterface

module Reads(Bus.view bus);
  string strengths = "unset";
  int held = 0;
  int held_before = 0;
  int low_changes = 0;

  initial #1 strengths = $sformatf(
    "%v|%v|%v|%v", bus.line, bus.upper, bus.upper[3], bus.driven_upper);

  initial #1 begin
    if (bus.middle[1] !== 8'h11 || bus.middle[2] !== 8'h12)
      $fatal(1, "middle held %h and %h, expected 11 and 12", bus.middle[1],
             bus.middle[2]);
    if (bus.written_middle[1] !== 8'h11 || bus.written_middle[2] !== 8'h12)
      $fatal(1, "written_middle held %h and %h, expected 11 and 12",
             bus.written_middle[1], bus.written_middle[2]);
  end

  // The write of the data at an edge comes too late for that edge's sample.
  assert property (@(posedge bus.clk) bus.low == 4'h2) held++; else;
  always @(posedge bus.clk)
    if ($past(bus.low) === 4'h2 && $past(bus.nested) === 4'b1000)
      held_before++;

  initial bus.written_nested = 4'b1001;

  // Only a change of the part named is a change of the name.
  always @(bus.low) low_changes++;
endmodule

module Top;
  Bus bus();
  Reads reads(bus);
  virtual Bus.view handle = bus;
  string through_handle = "unset";

  initial begin
    #1;
    through_handle = $sformatf("%v", handle.line);
    bus.data = 8'h02;
    #1;
    if (bus.view.low !== 4'h2)
      $fatal(1, "low was %h, expected 2", bus.view.low);
    if (handle.chosen !== 1'b1)
      $fatal(1, "chosen was %b, expected 1", handle.chosen);
    bus.index = 0;
    if (handle.chosen !== 1'b0)
      $fatal(1, "chosen was %b after the index moved, expected 0",
             handle.chosen);
    if (handle.next !== 4'h3)
      $fatal(1, "next was %h, expected 3", handle.next);
    #1;
    bus.clk = 1;
    bus.data = 8'h05;
    #1;
    bus.clk = 0;
    #1;
    bus.data = 8'hf5;
    #1;
    bus.clk = 1;
    #1;
    if (reads.strengths != "Pu1|We1 We0|We1|We1 We0")
      $fatal(1, "the strengths were '%s'", reads.strengths);
    if (through_handle != "Pu1")
      $fatal(1, "the strength through a handle was '%s'", through_handle);
    if (reads.held !== 1)
      $fatal(1, "the assertion held %0d times, expected 1", reads.held);
    if (reads.held_before !== 1)
      $fatal(1, "the past value matched %0d times, expected 1",
             reads.held_before);
    if (bus.sum !== 2'b10 || bus.carry !== 1'b0 || bus.over !== 1'b1)
      $fatal(1, "the nested parts held %b %b %b, expected 10 0 1", bus.sum,
             bus.carry, bus.over);
    if (reads.low_changes !== 2)
      $fatal(1, "low changed %0d times, expected 2", reads.low_changes);
    $display("All checks passed");
  end
endmodule
