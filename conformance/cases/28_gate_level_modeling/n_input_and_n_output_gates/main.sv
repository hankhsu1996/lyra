// An n-input gate drives its one output with the logic its type names over
// every input (LRM 28.4, Table 28-3), and an n-output gate drives each of its
// outputs with its one input, inverted for `not` (LRM 28.5, Table 28-4). An
// input at z is read as an x. Each table below is the standard's, a row per
// first input and a column per second, in the order 0, 1, x, z.
module Top;
  logic a, b, c;

  wire y_and, y_nand, y_or, y_nor, y_xor, y_xnor;
  and g_and (y_and, a, b);
  nand g_nand (y_nand, a, b);
  or g_or (y_or, a, b);
  nor g_nor (y_nor, a, b);
  xor g_xor (y_xor, a, b);
  xnor g_xnor (y_xnor, a, b);

  // Three inputs fold as two do.
  wire y_and3, y_or3, y_xor3;
  and g_and3 (y_and3, a, b, c);
  or g_or3 (y_or3, a, b, c);
  xor g_xor3 (y_xor3, a, b, c);

  // Every output of a buf or a not carries the same value.
  wire y_buf0, y_buf1, y_not0, y_not1;
  buf g_buf (y_buf0, y_buf1, a);
  not g_not (y_not0, y_not1, a);

  // An instance needs no name, and its output may be a bit of a vector net.
  wire [2:0] bits;
  nand (bits[1], a, b);

  // An output terminal is connected as an output port is, by a continuous
  // assignment of its one bit (LRM 23.3.3, 23.3.3.3): a variable takes the
  // value, a 2-state one with an x taken as 0, and a wider net takes it
  // extended, its upper bits driven with 0.
  logic held;
  bit held_2state;
  wire [3:0] wide;
  nand g_held (held, a, b);
  nand g_held_2state (held_2state, a, b);
  nand g_wide (wide, a, b);

  localparam logic [0:3] kValues = 4'b01xz;
  localparam logic [0:15] kAnd = 16'b0000_01xx_0xxx_0xxx;
  localparam logic [0:15] kNand = 16'b1111_10xx_1xxx_1xxx;
  localparam logic [0:15] kOr = 16'b01xx_1111_x1xx_x1xx;
  localparam logic [0:15] kNor = 16'b10xx_0000_x0xx_x0xx;
  localparam logic [0:15] kXor = 16'b01xx_10xx_xxxx_xxxx;
  localparam logic [0:15] kXnor = 16'b10xx_01xx_xxxx_xxxx;
  localparam logic [0:3] kBuf = 4'b01xx;
  localparam logic [0:3] kNot = 4'b10xx;

  int failures = 0;

  task automatic expect_bit(string what, logic seen, logic expected);
    if (seen !== expected) begin
      $display("%s was %b, expected %b", what, seen, expected);
      failures++;
    end
  endtask

  task automatic expect_vector(string what, logic expected_held,
                               bit expected_2state, logic [3:0] expected_wide);
    expect_bit({"a variable output ", what}, held, expected_held);
    if (held_2state !== expected_2state) begin
      $display("a 2-state output %s was %b, expected %b", what, held_2state,
               expected_2state);
      failures++;
    end
    if (wide !== expected_wide) begin
      $display("a vector output %s was %b, expected %b", what, wide,
               expected_wide);
      failures++;
    end
  endtask

  initial begin
    c = 1'b1;
    for (int i = 0; i < 4; i++) begin
      for (int j = 0; j < 4; j++) begin
        a = kValues[i];
        b = kValues[j];
        #1;
        expect_bit($sformatf("and(%b, %b)", a, b), y_and, kAnd[i * 4 + j]);
        expect_bit($sformatf("nand(%b, %b)", a, b), y_nand, kNand[i * 4 + j]);
        expect_bit($sformatf("or(%b, %b)", a, b), y_or, kOr[i * 4 + j]);
        expect_bit($sformatf("nor(%b, %b)", a, b), y_nor, kNor[i * 4 + j]);
        expect_bit($sformatf("xor(%b, %b)", a, b), y_xor, kXor[i * 4 + j]);
        expect_bit($sformatf("xnor(%b, %b)", a, b), y_xnor, kXnor[i * 4 + j]);
        expect_bit($sformatf("bits[1] for (%b, %b)", a, b), bits[1],
                   kNand[i * 4 + j]);
      end
      expect_bit($sformatf("buf(%b) first", a), y_buf0, kBuf[i]);
      expect_bit($sformatf("buf(%b) second", a), y_buf1, kBuf[i]);
      expect_bit($sformatf("not(%b) first", a), y_not0, kNot[i]);
      expect_bit($sformatf("not(%b) second", a), y_not1, kNot[i]);
    end

    a = 1'b1; b = 1'b1; c = 1'bz;
    #1;
    expect_bit("and(1, 1, z)", y_and3, 1'bx);
    expect_bit("or(1, 1, z)", y_or3, 1'b1);
    a = 1'b1; b = 1'b0; c = 1'bx;
    #1;
    expect_bit("and(1, 0, x)", y_and3, 1'b0);
    expect_bit("or(1, 0, x)", y_or3, 1'b1);
    expect_bit("xor(1, 0, x)", y_xor3, 1'bx);
    a = 1'b1; b = 1'b1; c = 1'b1;
    #1;
    expect_bit("xor(1, 1, 1)", y_xor3, 1'b1);
    expect_bit("bits[0], driven by nothing", bits[0], 1'bz);
    expect_bit("bits[2], driven by nothing", bits[2], 1'bz);
    expect_vector("driving 0", 1'b0, 1'b0, 4'b0000);
    a = 1'b0; b = 1'b0;
    #1;
    expect_vector("driving 1", 1'b1, 1'b1, 4'b0001);
    a = 1'bx; b = 1'b1;
    #1;
    expect_vector("driving x", 1'bx, 1'b0, 4'b000x);
  end

  final begin
    if (failures != 0) $fatal(1, "%0d checks failed", failures);
    $display("All checks passed");
  end
endmodule
