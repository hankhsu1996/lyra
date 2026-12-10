// An array of gate instances connects each instance to a part-select of each
// terminal wider than one instance's, the least significant to the instance
// at the right-hand index, and every instance to a terminal as wide as one
// instance's (LRM 28.3.5, 28.3.6).

// LRM 28.3.6's own example: an array of three-state buffers, equivalent to
// four declared one by one.
module driver (input [3:0] in, output [3:0] out, input en);
  bufif0 ar[3:0] (out, in, en);
endmodule

module Top;
  logic [3:0] a, b;
  logic en;

  // Each instance takes one bit of each vector.
  wire [3:0] ands;
  and g_and[3:0] (ands, a, b);

  // A range written low to high gives each instance one bit all the same.
  wire [3:0] nots;
  not g_not[0:3] (nots, a);

  // A scalar input reaches every instance.
  wire [3:0] masked;
  and g_mask[3:0] (masked, a, en);

  // Two dimensions give each instance a bit of each vector (LRM 23.3.3.5).
  wire [1:0][1:0] grid;
  logic [1:0][1:0] cells;
  or g_grid[1:0][1:0] (grid, cells, 1'b0);

  // A constant and a 2-state vector are split as any vector is, each bit
  // read as a gate's input reads it.
  wire [3:0] from_constant;
  buf g_constant[3:0] (from_constant, 4'b1001);
  bit [3:0] two_state;
  wire [3:0] from_two_state;
  not g_two_state[3:0] (from_two_state, two_state);

  // A terminal that is itself a part of a wider net is split as any vector
  // is, each instance driving its bit of that part.
  wire [7:0] wide;
  buf g_part[1:0] (wide[5:4], a[2:1]);

  // A gate inside a generate loop drives its bit.
  wire [3:0] generated;
  for (genvar i = 0; i < 4; i++) begin : gen
    xor g (generated[i], a[i], b[i]);
  end

  // A gate array inside a child, driving the parent through an output port.
  wire [3:0] from_child;
  driver child (.in(a), .out(from_child), .en(en));

  int failures = 0;

  task automatic expect_bits(string what, logic [3:0] seen,
                             logic [3:0] expected);
    if (seen !== expected) begin
      $display("%s was %b, expected %b", what, seen, expected);
      failures++;
    end
  endtask

  initial begin
    a = 4'b1100;
    b = 4'b1010;
    en = 1'b1;
    cells = 4'b1001;
    two_state = 4'b0110;
    #1;
    expect_bits("from_constant", from_constant, 4'b1001);
    expect_bits("from_two_state", from_two_state, 4'b1001);
    if (wide !== 8'bzz10zzzz) begin
      $display("wide was %b, expected zz10zzzz", wide);
      failures++;
    end
    expect_bits("ands", ands, 4'b1000);
    expect_bits("nots", nots, 4'b0011);
    expect_bits("masked enabled", masked, 4'b1100);
    expect_bits("grid", grid, 4'b1001);
    expect_bits("generated", generated, 4'b0110);
    en = 1'b0;
    a = 4'b01x0;
    #1;
    expect_bits("masked disabled", masked, 4'b0000);
    expect_bits("from_child enabled", from_child, 4'b01x0);
    en = 1'b1;
    #1;
    expect_bits("from_child disabled", from_child, 4'bzzzz);
  end

  final begin
    if (failures != 0) $fatal(1, "%0d checks failed", failures);
    $display("All checks passed");
  end
endmodule
