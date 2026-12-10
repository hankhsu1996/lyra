// A bufif or notif gate is a three-state driver: it drives its output with its
// data input, inverted for a notif, where its control enables it, and leaves
// it at z where the control disables it (LRM 28.6, Table 28-5). A control of x
// or z gives an L or an H, "a value 0 or z" or "a value 1 or z", which on a net
// nothing else drives shows as an x. LRM 28.12.2 reads an L or an H as a range
// of strengths from high impedance to the gate's strength for that value, so
// where it meets another driver every level the other outweighs disappears
// and what remains decides (LRM 28.12.3, 28.12.4).
module Top;
  logic d, en;

  wire y_bufif0, y_bufif1, y_notif0, y_notif1;
  bufif0 g_bufif0 (y_bufif0, d, en);
  bufif1 g_bufif1 (y_bufif1, d, en);
  notif0 g_notif0 (y_notif0, d, en);
  notif1 g_notif1 (y_notif1, d, en);

  // An H meeting a pull 1 is a 1 at every level it occupies.
  wire h_meets_pullup;
  bufif1 (h_meets_pullup, d, en);
  pullup (h_meets_pullup);

  // An L meeting a pull 0 is a 0 at every level it occupies.
  wire l_meets_pulldown;
  notif1 (l_meets_pulldown, d, en);
  pulldown (l_meets_pulldown);

  // An H meeting a pull 0 keeps both: its high impedance end is the 0, and its
  // strong end the 1.
  wire h_meets_pulldown;
  bufif1 (h_meets_pulldown, d, en);
  pulldown (h_meets_pulldown);

  // An H driven at weak is outweighed by a pull 0 at every level.
  wire weak_h_meets_pulldown;
  bufif1 (weak0, weak1) (weak_h_meets_pulldown, d, en);
  pulldown (weak_h_meets_pulldown);

  // An H meeting a supply 0 is outweighed at every level.
  wire h_meets_supply0;
  bufif1 (h_meets_supply0, d, en);
  assign (supply0, supply1) h_meets_supply0 = 1'b0;

  // Two drivers of one wire, one enabled where the other is not, share it.
  wire shared;
  bufif1 (shared, d, en);
  notif0 (shared, d, en);

  // An L meeting a strong 1 on a wor: the tie of the strong levels goes to the
  // net's or, and the levels below are outweighed, so the net is a 1.
  wor l_on_wor;
  bufif1 (l_on_wor, d, en);
  assign l_on_wor = 1'b1;

  // What keeps no strength takes the value the output takes, an H as an x,
  // and a 2-state variable that x as 0. A wider net takes the output extended,
  // its upper bits driven with 0 whether the gate drives or not (LRM 23.3.3).
  logic held;
  bufif1 (held, d, en);
  bit held_2state;
  bufif1 (held_2state, d, en);
  wire [3:0] wide;
  bufif1 (wide, d, en);
  wire [99:0] very_wide;
  bufif1 (very_wide, d, en);

  // A gate driving its 1 at highz outputs a z in its place (LRM 28.3.2), so
  // its H is a 1 or a z that is a z, and its L still a 0 or a z.
  logic open_drain;
  bufif1 (strong0, highz1) (open_drain, d, en);

  localparam logic [0:3] kValues = 4'b01xz;
  // A row per data input and a column per control, in the order 0, 1, x, z,
  // an L or an H written as the x it shows alone.
  localparam logic [0:15] kBufif0 = 16'b0zxx_1zxx_xzxx_xzxx;
  localparam logic [0:15] kBufif1 = 16'bz0xx_z1xx_zxxx_zxxx;
  localparam logic [0:15] kNotif0 = 16'b1zxx_0zxx_xzxx_xzxx;
  localparam logic [0:15] kNotif1 = 16'bz1xx_z0xx_zxxx_zxxx;

  int failures = 0;

  task automatic expect_bit(string what, logic seen, logic expected);
    if (seen !== expected) begin
      $display("%s was %b, expected %b", what, seen, expected);
      failures++;
    end
  endtask

  task automatic expect_connected(string what, logic expected);
    expect_bit({"a variable ", what}, held, expected);
    if (held_2state !== (expected === 1'b1)) begin
      $display("a 2-state variable %s was %b, expected %b", what, held_2state,
               expected === 1'b1);
      failures++;
    end
    if (wide !== {3'b000, expected}) begin
      $display("a vector %s was %b, expected 000%b", what, wide, expected);
      failures++;
    end
    if (very_wide !== {99'b0, expected}) begin
      $display("a wide vector %s was %b, expected %b in its last bit alone",
               what, very_wide, expected);
      failures++;
    end
  endtask

  initial begin
    for (int i = 0; i < 4; i++) begin
      for (int j = 0; j < 4; j++) begin
        d = kValues[i];
        en = kValues[j];
        #1;
        expect_bit($sformatf("bufif0(%b, %b)", d, en), y_bufif0,
                   kBufif0[i * 4 + j]);
        expect_bit($sformatf("bufif1(%b, %b)", d, en), y_bufif1,
                   kBufif1[i * 4 + j]);
        expect_bit($sformatf("notif0(%b, %b)", d, en), y_notif0,
                   kNotif0[i * 4 + j]);
        expect_bit($sformatf("notif1(%b, %b)", d, en), y_notif1,
                   kNotif1[i * 4 + j]);
      end
    end

    // A control of x and of z each give the H or the L.
    for (int j = 2; j < 4; j++) begin
      d = 1'b1;
      en = kValues[j];
      #1;
      expect_bit($sformatf("H(en=%b) meeting a pullup", en), h_meets_pullup,
                 1'b1);
      expect_bit($sformatf("L(en=%b) meeting a pulldown", en),
                 l_meets_pulldown, 1'b0);
      expect_bit($sformatf("H(en=%b) meeting a pulldown", en),
                 h_meets_pulldown, 1'bx);
      expect_bit($sformatf("weak H(en=%b) meeting a pulldown", en),
                 weak_h_meets_pulldown, 1'b0);
      expect_bit($sformatf("H(en=%b) meeting a supply 0", en), h_meets_supply0,
                 1'b0);
    end

    d = 1'b0;
    en = 1'bx;
    #1;
    expect_bit("L meeting a strong 1 on a wor", l_on_wor, 1'b1);

    // With its control known the gate either drives nothing, and the pull
    // decides, or drives at strong and outweighs it.
    d = 1'b1;
    en = 1'b0;
    #1;
    expect_bit("disabled meeting a pulldown", h_meets_pulldown, 1'b0);
    expect_bit("bufif1 off, notif0 on", shared, 1'b0);
    expect_connected("disabled", 1'bz);
    en = 1'b1;
    #1;
    expect_bit("enabled meeting a pulldown", h_meets_pulldown, 1'b1);
    expect_bit("bufif1 on, notif0 off", shared, 1'b1);
    expect_connected("enabled", 1'b1);
    en = 1'bx;
    #1;
    expect_connected("given an H", 1'bx);
    d = 1'b0;
    #1;
    expect_bit("an L at highz1", open_drain, 1'bx);
    en = 1'b1;
    #1;
    expect_bit("a 0 at highz1", open_drain, 1'b0);
    d = 1'b1;
    en = 1'bx;
    #1;
    expect_bit("an H at highz1", open_drain, 1'bz);
  end

  final begin
    if (failures != 0) $fatal(1, "%0d checks failed", failures);
    $display("All checks passed");
  end
endmodule
