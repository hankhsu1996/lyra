// A continuous assignment's drive strength "applies only to assignments to
// scalar nets, except for nets of types supply0 and supply1" (LRM 10.3.4), so
// a strength written on an assignment to a vector, a part of one, a supply
// net, a concatenation or a variable is a text the standard restricts without
// giving it a meaning. The front end accepts it, and Lyra carries the
// assignment out as written, its delay the one a vector's assignment takes,
// chosen once by the value it gives (LRM 10.3.3), and gives each bit at that
// strength as an assignment to a scalar net would "whenever the continuous
// assignment drives the net" (LRM 10.3.4), each bit resolving on its own (LRM
// 6.6.7). On a supply net that value meets the net's own supply strength (LRM
// 6.6.6, 28.12). A variable holds the value given, having no strength to hold
// it at (LRM 6.5).
module Top;
  logic [3:0] n4;
  logic [1:0] n2;

  // A weak driver of a vector under a strong one.
  wire [3:0] vector;
  assign (weak0, weak1) vector = 4'b0101;
  assign vector = n4;

  // A weak driver of a part under a strong driver of the whole.
  wire [7:0] part;
  assign (weak0, weak1) part[7:4] = 4'ha;
  assign part = {n4, 4'h3};

  // A supply strength meeting the net's own.
  supply1 rail;
  assign (supply0, highz1) rail = 1'b0;

  // A concatenation of a scalar and a vector, each bit at the strength.
  wire one;
  wire [1:0] two;
  assign (weak0, weak1) {one, two} = 3'b101;
  assign two = n2;

  // Variables hold the value given.
  logic scalar_variable;
  assign (weak0, weak1) scalar_variable = 1'b1;
  logic [3:0] vector_variable;
  assign (pull0, pull1) vector_variable = 4'b10x1;

  // A vector given at high impedance where it gives a 1 still takes the delay
  // its value chooses: a change to 4'b1111 is neither all zeros nor all z, so
  // it takes the rise delay.
  logic [3:0] vector_in;
  wire [3:0] open_wide;
  assign (strong0, highz1) #(6, 4, 8) open_wide = vector_in;

  int failures = 0;

  task automatic expect_bits(string what, logic [7:0] seen,
                             logic [7:0] expected);
    if (seen !== expected) begin
      $display("%s was %b at %0t, expected %b", what, seen, $time, expected);
      failures++;
    end
  endtask

  initial begin
    n4 = 4'bzzzz;
    n2 = 2'bzz;
    vector_in = 4'b0000;
    #1;
    expect_bits("vector under nothing", 8'(vector), 8'(4'b0101));
    expect_bits("part under nothing", part, 8'ha3);
    expect_bits("rail", 8'(rail), 8'(1'bx));
    expect_bits("one", 8'(one), 8'(1'b1));
    expect_bits("two under nothing", 8'(two), 8'(2'b01));
    expect_bits("scalar_variable", 8'(scalar_variable), 8'(1'b1));
    expect_bits("vector_variable", 8'(vector_variable), 8'(4'b10x1));

    n4 = 4'b1100;
    n2 = 2'b10;
    #1;
    expect_bits("vector under strong", 8'(vector), 8'(4'b1100));
    expect_bits("part under strong", part, 8'hc3);
    expect_bits("two under strong", 8'(two), 8'(2'b10));

    #8;
    vector_in = 4'b1111;
    #5;
    expect_bits("open_wide before the rise delay", 8'(open_wide),
                8'(4'b0000));
    #2;
    expect_bits("open_wide after the rise delay", 8'(open_wide),
                8'(4'bzzzz));
  end

  final begin
    if (failures != 0) $fatal(1, "%0d checks failed", failures);
    $display("All checks passed");
  end
endmodule
