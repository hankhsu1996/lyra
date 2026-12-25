// A reference to a ref port is a reference to the variable it is connected to in
// its instantiation (LRM 23.3.3.2), so a continuous assignment to the port is
// one to that variable (LRM 10.3.2), and so is the assignment that connecting
// an output port to it implies (LRM 23.3.3.2). The variable takes the value the
// assignment gives, a later change of the source reaches it, and whatever waits
// on the variable sees one event for each change and none where nothing changed.
//
// Each assignment here gives the whole of an object of the port's own type. It
// is of an input port, a variable of the module, a net or another ref port, is
// written in the module or in a generate block of it, in the module that
// instantiates it through a hierarchical name, or in a module reaching the port
// through an interface or a modport, and the port may be connected to a ref
// port in turn.
module FromInput(ref int target, input var int from);
  assign target = from;
endmodule

module FromOwnVariable(ref int target, input var int from);
  int own;
  always_comb own = from;
  assign target = own;
endmodule

module FromNet(ref logic [7:0] target, input wire logic [7:0] from);
  assign target = from;
endmodule

module FromRef(ref int target, ref int from);
  assign target = from;
endmodule

module InGenerateBlock(ref int target, input var int from);
  if (1) begin : block
    assign target = from;
  end
endmodule

module GivesOutput(output int given, input var int from);
  assign given = from;
endmodule

module OutputToRef(ref int target, input var int from);
  GivesOutput gives(.given(target), .from(from));
endmodule

module Forwards(ref int target, input var int from);
  FromInput below(.target(target), .from(from));
endmodule

module Holds(ref int target);
  int seen;
  always_comb seen = target;
endmodule

interface Carrier(ref int target);
endinterface

interface CarrierWithView(ref int target);
  modport writes(output target);
endinterface

module ThroughInterface(Carrier carrier, input var int from);
  assign carrier.target = from;
endmodule

module ThroughModport(CarrierWithView.writes carrier, input var int from);
  assign carrier.target = from;
endmodule

// The same of a value of any type a variable may have.
module OfType #(parameter type T = int)(ref T target, input var T from);
  assign target = from;
endmodule

module Top;
  typedef struct {
    int number;
    string text;
  } record_t;
  typedef int array_t[4];

  int source = 3;
  logic [7:0] byte_source = 8'd3;

  int from_input, from_own, from_ref, in_block, from_output, forwarded;
  int by_name, by_name_output, by_interface, by_modport;
  logic [7:0] from_net;

  FromInput u_input(.target(from_input), .from(source));
  FromOwnVariable u_own(.target(from_own), .from(source));
  FromNet u_net(.target(from_net), .from(byte_source));
  FromRef u_ref(.target(from_ref), .from(source));
  InGenerateBlock u_block(.target(in_block), .from(source));
  OutputToRef u_output(.target(from_output), .from(source));
  Forwards u_forwards(.target(forwarded), .from(source));

  Holds u_named(.target(by_name));
  assign u_named.target = source;
  Holds u_named_output(.target(by_name_output));
  GivesOutput u_gives(.given(u_named_output.target), .from(source));

  Carrier u_interface(.target(by_interface));
  ThroughInterface u_through_interface(.carrier(u_interface), .from(source));
  CarrierWithView u_modport(.target(by_modport));
  ThroughModport u_through_modport(.carrier(u_modport), .from(source));

  logic [99:0] wide_source = 100'd3, wide;
  logic [2047:0] huge_source = 2048'd3, huge;
  real real_source = 1.5, real_target;
  string text_source = "three", text;
  record_t record_source = '{3, "three"}, record;
  array_t array_source = '{3, 3, 3, 3}, array;

  OfType #(logic [99:0]) u_wide(.target(wide), .from(wide_source));
  OfType #(logic [2047:0]) u_huge(.target(huge), .from(huge_source));
  OfType #(real) u_real(.target(real_target), .from(real_source));
  OfType #(string) u_text(.target(text), .from(text_source));
  OfType #(record_t) u_record(.target(record), .from(record_source));
  OfType #(array_t) u_array(.target(array), .from(array_source));

  int input_events = 0, output_events = 0, forwarded_events = 0;
  always @(from_input) input_events++;
  always @(from_output) output_events++;
  always @(forwarded) forwarded_events++;

  task automatic expect_ints(int expected);
    if (from_input !== expected)
      $fatal(1, "from an input: %0d, expected %0d", from_input, expected);
    if (from_own !== expected)
      $fatal(1, "from a variable: %0d, expected %0d", from_own, expected);
    if (from_ref !== expected)
      $fatal(1, "from a ref port: %0d, expected %0d", from_ref, expected);
    if (in_block !== expected)
      $fatal(1, "in a block: %0d, expected %0d", in_block, expected);
    if (from_output !== expected)
      $fatal(1, "from an output: %0d, expected %0d", from_output, expected);
    if (forwarded !== expected)
      $fatal(1, "forwarded: %0d, expected %0d", forwarded, expected);
    if (by_name !== expected || u_named.seen !== expected)
      $fatal(1, "by name: %0d, inside %0d, expected %0d", by_name,
             u_named.seen, expected);
    if (by_name_output !== expected || u_named_output.seen !== expected)
      $fatal(1, "an output by name: %0d, inside %0d, expected %0d",
             by_name_output, u_named_output.seen, expected);
    if (by_interface !== expected)
      $fatal(1, "by an interface: %0d, expected %0d", by_interface, expected);
    if (by_modport !== expected)
      $fatal(1, "by a modport: %0d, expected %0d", by_modport, expected);
  endtask

  initial begin
    #1;
    expect_ints(3);
    if (from_net !== 8'd3) $fatal(1, "from a net: %0d", from_net);
    if (wide !== 100'd3 || huge !== 2048'd3)
      $fatal(1, "wide values: %0d %0d", wide, huge);
    if (real_target != 1.5) $fatal(1, "a real: %g", real_target);
    if (text != "three") $fatal(1, "a string: %s", text);
    if (record.number !== 3 || record.text != "three")
      $fatal(1, "a structure: %0d %s", record.number, record.text);
    if (array != array_t'{3, 3, 3, 3}) $fatal(1, "an array: %p", array);

    input_events = 0;
    output_events = 0;
    forwarded_events = 0;
    #1;
    source = 5;
    byte_source = 8'd5;
    wide_source[99:98] = 2'b11;
    huge_source[2047] = 1'b1;
    real_source = 2.5;
    text_source = "five";
    record_source.text = "five";
    array_source[2] = 5;
    #1;
    expect_ints(5);
    if (from_net !== 8'd5) $fatal(1, "from a net, changed: %0d", from_net);
    if (wide !== {2'b11, 98'd3} || huge !== {1'b1, 2047'd3})
      $fatal(1, "wide values, changed: %h %h", wide, huge);
    if (real_target != 2.5) $fatal(1, "a real, changed: %g", real_target);
    if (text != "five") $fatal(1, "a string, changed: %s", text);
    if (record.number !== 3 || record.text != "five")
      $fatal(1, "a structure, changed: %0d %s", record.number, record.text);
    if (array != array_t'{3, 3, 5, 3}) $fatal(1, "an array, changed: %p", array);

    source = 5;
    #1;
    if (input_events !== 1 || output_events !== 1 || forwarded_events !== 1)
      $fatal(1, "one change gave %0d, %0d and %0d events", input_events,
             output_events, forwarded_events);
    $display("All checks passed");
  end
endmodule
