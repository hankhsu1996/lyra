// The strength conversion writes a scalar net as three characters: its strength
// and its logic value (LRM 21.2.1.4). A 0 or a 1 of one strength, an L, an H,
// and an x whose two components are of one strength take the strength's
// mnemonic. A 0 or a 1 over a range of strengths takes the range's greatest and
// least level, and an x of unlike components the level of its 0 and that of its
// 1. A net of high impedance is `HiZ`.

// A net a port connects is one net with the net it is connected to, so both
// sides have the strength its drivers resolve to (LRM 23.3.3, 23.3.3.7).
module Inside(input wire given, inout wire shared);
  assign (supply0, supply1) shared = 1'b0;
endmodule

interface Lines;
  wire line;
endinterface

module Top;
  typedef struct packed {
    logic high;
    logic low;
  } pair_t;

  wire strong_one = 1'b1;
  wire (pull0, pull1) pull_zero = 1'b0;
  wire (weak0, weak1) weak_one = 1'b1;
  wire strong_x = 1'bx;
  wire undriven;

  // An x given at a high-impedance 1 is a 0 or a z, an L, and one given at a
  // high-impedance 0 a 1 or a z, an H (LRM 28.11, 28.12.2).
  wire (pull0, highz1) pull_low = 1'bx;
  wire (highz0, weak1) weak_high = 1'bx;
  // A three-state driver whose control is x gives its value or z (LRM 28.6).
  wire maybe_one;
  bufif1 (maybe_one, 1'b1, 1'bx);

  wire (strong0, pull1) strong_zero_pull_one = 1'bx;
  // The weak 0 leaves the levels of the x above it (LRM 28.12.3).
  wire x_meets_weak_zero;
  assign (strong0, highz1) x_meets_weak_zero = 1'bx;
  assign (weak0, weak1) x_meets_weak_zero = 1'b0;
  wire x_meets_pull_one;
  assign (highz0, supply1) x_meets_pull_one = 1'bx;
  assign (pull0, pull1) x_meets_pull_one = 1'b1;

  // The strongest of several drivers is what the net has (LRM 28.12.1).
  wire outweighed;
  assign (weak0, weak1) outweighed = 1'b1;
  assign (pull0, pull1) outweighed = 1'b0;

  // A net type of a strength of its own (LRM 6.6.5, 6.6.6).
  supply1 power;
  tri0 pulled_down;
  tri1 pulled_up;

  // A trireg no driver drives holds its charge at its charge strength (LRM
  // 6.6.4, 28.15.2), and a driver's range of strengths begins above it.
  logic charge = 1'b0;
  trireg held;
  assign (pull0, highz1) held = charge;
  trireg (small) held_small;
  assign (pull0, highz1) held_small = charge;
  trireg (large) held_large;
  assign (pull0, highz1) held_large = charge;

  // Each bit of a vector net, and each member of a net of a structure, is a
  // scalar with a strength of its own.
  wire [3:0] bits;
  assign (weak0, weak1) bits[1:0] = 2'b10;
  assign bits[2] = 1'b0;
  wire pair_t pair;
  assign (pull0, pull1) pair.high = 1'b1;
  assign (weak0, weak1) pair.low = 1'b0;

  wire shared;
  assign (pull0, pull1) shared = 1'b1;
  Inside child (.given(weak_one), .shared(shared));

  Lines lines();
  assign (weak0, weak1) lines.line = 1'b0;

  int calls = 0;
  function automatic int next_index();
    calls++;
    return calls;
  endfunction

  string of_one_strength = "unset";
  string without_value = "unset";
  string of_a_range = "unset";
  string of_net_types = "unset";
  string driven_charge = "unset";
  string kept_charge = "unset";
  string above_charge = "unset";
  string of_bits = "unset";
  string of_members = "unset";
  string across_ports = "unset";
  string of_an_interface = "unset";
  string of_a_called_index = "unset";
  string computed = "unset";
  string computed_index = "unset";
  string written_to = "unset";
  string format = "%v|%b|%V|%0d";
  string one_format = "%v";

  initial begin
    #1;
    of_one_strength = $sformatf("%v %v %v %v %v", strong_one, pull_zero,
                                weak_one, strong_x, outweighed);
    without_value = $sformatf("%v %v %v %v", undriven, pull_low, weak_high,
                              maybe_one);
    of_a_range = $sformatf("%v %v %v", strong_zero_pull_one,
                           x_meets_weak_zero, x_meets_pull_one);
    of_net_types = $sformatf("%v %v %v", power, pulled_down, pulled_up);
    driven_charge = $sformatf("%v %v %v", held, held_small, held_large);
    of_bits = $sformatf("%v %v %v %v", bits[3], bits[2], bits[1], bits[0]);
    of_members = $sformatf("%v %v", pair.high, pair.low);
    across_ports = $sformatf("%v %v %v", child.given, shared, child.shared);
    of_an_interface = $sformatf("%v", lines.line);
    of_a_called_index = $sformatf("%v", bits[next_index()]);
    computed_index = $sformatf(one_format, bits[next_index()]);
    computed = $sformatf(format, weak_one, pull_zero, pull_low, 7);
    $swrite(written_to, "%v", pull_zero);

    charge = 1'bx;
    #1;
    above_charge = $sformatf("%v %v %v", held, held_small, held_large);
    charge = 1'b1;
    #1;
    kept_charge = $sformatf("%v %v %v", held, held_small, held_large);
  end

  final begin
    if (of_one_strength != "St1 Pu0 We1 StX Pu0")
      $fatal(1, "of_one_strength was '%s'", of_one_strength);
    if (without_value != "HiZ PuL WeH StH")
      $fatal(1, "without_value was '%s'", without_value);
    if (of_a_range != "65X 630 751")
      $fatal(1, "of_a_range was '%s'", of_a_range);
    if (of_net_types != "Su1 Pu0 Pu1")
      $fatal(1, "of_net_types was '%s'", of_net_types);
    if (driven_charge != "Pu0 Pu0 Pu0")
      $fatal(1, "driven_charge was '%s'", driven_charge);
    if (above_charge != "520 510 540")
      $fatal(1, "above_charge was '%s'", above_charge);
    if (kept_charge != "Me0 Sm0 La0")
      $fatal(1, "kept_charge was '%s'", kept_charge);
    if (of_bits != "HiZ St0 We1 We0")
      $fatal(1, "of_bits was '%s'", of_bits);
    if (of_members != "Pu1 We0")
      $fatal(1, "of_members was '%s'", of_members);
    if (across_ports != "We1 Su0 Su0")
      $fatal(1, "across_ports was '%s'", across_ports);
    if (of_an_interface != "We0")
      $fatal(1, "of_an_interface was '%s'", of_an_interface);
    if (of_a_called_index != "We1")
      $fatal(1, "of_a_called_index was '%s'", of_a_called_index);
    if (computed_index != "St0")
      $fatal(1, "computed_index was '%s'", computed_index);
    if (calls !== 2) $fatal(1, "calls was %0d, expected 2", calls);
    if (computed != "We1|0|PuL|7")
      $fatal(1, "computed was '%s'", computed);
    if (written_to != "Pu0")
      $fatal(1, "written_to was '%s'", written_to);
    $display("All checks passed");
  end
endmodule
