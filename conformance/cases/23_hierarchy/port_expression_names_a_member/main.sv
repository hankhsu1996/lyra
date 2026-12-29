// An explicit port in an ANSI header may name a member of a structure or a union
// the module declares (LRM 23.2.2.2). What crosses the port is that member: an
// input lands in it and leaves its neighbours alone, an output follows it, and
// an inout joins its nets with what the port is connected to. It has the
// member's own type, so a signed member is read as signed (LRM 7.2.1). A module
// at the top of the design may have such a port, which nothing connects.
typedef enum logic [1:0] {Idle, Busy, Done} State;

typedef struct packed {
  State state;
  logic signed [3:0] level;
} Status;

typedef struct {
  Status status;
  logic [7:0] bytes[3];
  string name;
} Record;

typedef union {
  int number;
  logic [7:0] letter;
} Overlaid;

module Child(
  input .level(taken.level),
  input .name(record.name),
  input .number(overlaid.number),
  output .state(record.status.state),
  output .last(record.bytes[1:2]),
  inout .shared(joined.level)
);
  Status taken;
  Record record;
  Overlaid overlaid;
  wire Status joined;
  int widened;

  initial taken.state = Busy;
  always_comb widened = taken.level;
  assign record.status.state = Done;
  assign record.bytes[1] = 8'h5a;
  assign record.bytes[2] = {4'h0, taken.level};
  assign joined.state = Idle;
endmodule

module Top(input .unconnected(own.level), input .unconnected_too(either.letter));
  Status own;
  Overlaid either;

  logic signed [3:0] level = -4'sd2;
  State state;
  wire [7:0] last[2];
  wire signed [3:0] shared = 4'sd5;

  Child child(
    .level(level), .name("child"), .number(1234), .state(state), .last(last),
    .shared(shared));

  initial begin
    own.state = Done;
    #1;
    if (own.state !== Done)
      $fatal(1, "the top's own state was %b, expected 10", own.state);
    if (child.taken !== 6'b01_1110)
      $fatal(1, "taken was %b, expected 011110", child.taken);
    if (child.widened !== -2)
      $fatal(1, "level widened to %0d, expected -2", child.widened);
    if (child.record.name != "child")
      $fatal(1, "name was '%s', expected child", child.record.name);
    if (child.overlaid.number !== 1234)
      $fatal(1, "number was %0d, expected 1234", child.overlaid.number);
    if (state !== Done) $fatal(1, "state was %b, expected 10", state);
    if (last[0] !== 8'h5a || last[1] !== 8'h0e)
      $fatal(1, "last was %h %h, expected 5a 0e", last[0], last[1]);
    if (child.joined !== 6'b00_0101)
      $fatal(1, "joined was %b, expected 000101", child.joined);
    level = 4'sd3;
    #1;
    if (child.taken !== 6'b01_0011 || last[1] !== 8'h03)
      $fatal(1, "after the change taken was %b and last %h", child.taken,
             last[1]);
    $display("All checks passed");
  end
endmodule
