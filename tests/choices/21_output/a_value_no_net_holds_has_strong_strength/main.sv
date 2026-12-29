// LRM 21.2.1.4 gives the strength conversion a scalar net and says no more. An
// operand that names no net has no strength of its own: a variable, an
// expression, a concatenation of nets. It is written as a strong driver would
// give it, as VPI reads a variable (LRM 38.15), and a z as high impedance. A
// procedural continuous assignment to a net gives such a value, so a forced net
// is strong until it is released.
//
// An operand of several bits is written bit by bit from the most significant, a
// space between two. A select that names no bit of a net reads x (LRM 11.5.1).
module Top;
  typedef enum logic {OFF, ON} switch_t;

  wire (weak0, weak1) weak_one = 1'b1;
  wire (pull0, pull1) pull_zero = 1'b0;
  wire [2:0] bits;
  assign (weak0, weak1) bits[1:0] = 2'b10;
  wire switch_t light;
  assign (pull0, pull1) light = ON;
  trireg never_driven;
  logic held = 1'b0;
  logic unknown_index = 1'bx;
  int beyond = 3;

  string of_values;
  string of_several_bits;
  string of_no_bit;
  string of_charge;
  string forced;
  string forced_in_part;
  string released;
  string computed;
  string several = "%v/%p/%v/%v";

  initial begin
    #1;
    of_values = $sformatf("%v %v %v %v", held, 1'bz, weak_one & 1'b1,
                          {weak_one, pull_zero});
    of_several_bits = $sformatf("%v", bits);
    of_no_bit = $sformatf("%v %v", bits[beyond], bits[unknown_index]);
    of_charge = $sformatf("%v", never_driven);
    computed = $sformatf(several, light, light, held, bits);
    force weak_one = 1'b0;
    force bits[1] = 1'b0;
    #1;
    forced = $sformatf("%v", weak_one);
    forced_in_part = $sformatf("%v", bits);
    release weak_one;
    release bits[1];
    #1;
    released = $sformatf("%v %v", weak_one, bits);
  end

  final begin
    if (of_values != "St0 HiZ St1 St1 St0")
      $fatal(1, "of_values was '%s'", of_values);
    if (of_several_bits != "HiZ We1 We0")
      $fatal(1, "of_several_bits was '%s'", of_several_bits);
    if (of_no_bit != "StX StX") $fatal(1, "of_no_bit was '%s'", of_no_bit);
    if (of_charge != "MeX") $fatal(1, "of_charge was '%s'", of_charge);
    if (computed != "Pu1/ON/St0/HiZ We1 We0")
      $fatal(1, "computed was '%s'", computed);
    if (forced != "St0") $fatal(1, "forced was '%s'", forced);
    if (forced_in_part != "HiZ St0 We0")
      $fatal(1, "forced_in_part was '%s'", forced_in_part);
    if (released != "We1 HiZ We1 We0")
      $fatal(1, "released was '%s'", released);
    $display("All checks passed");
  end
endmodule
