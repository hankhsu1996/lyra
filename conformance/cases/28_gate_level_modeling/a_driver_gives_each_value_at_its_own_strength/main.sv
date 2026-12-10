// A drive strength states the strength of a 0 and of a 1 separately, and the
// two may differ; either may be high impedance, which makes that value a z
// (LRM 28.11). A driver giving an x then occupies every level from its 0
// strength to its 1 strength (LRM 28.12.2), and where it meets another signal
// the levels the other outweighs disappear and the rest remain (LRM 28.12.3),
// so an x can resolve to a known value. On a wired net a tie of levels goes to
// the net's logic function rather than to an x, over every combination of the
// levels each signal occupies (LRM 28.12.4).

// A driver inside a module, across an `inout` port: the nets on both sides
// are one net, so its range meets the parent's driver as one driver of that
// net does another (LRM 23.3.3.7).
module Inside(inout wire w);
  assign (weak0, strong1) w = 1'bx;
endmodule

module Top;
  // A 1 given at weak meets a 0 given at pull, and the 0 wins, though the
  // driver of the 1 gives its 0s at strong.
  wire one_at_its_own;
  assign (strong0, weak1) one_at_its_own = 1'b1;
  assign (pull0, pull1) one_at_its_own = 1'b0;

  // A 0 given at weak meets a 1 given at pull, and the 1 wins, though the
  // driver of the 0 gives its 1s at strong.
  wire zero_at_its_own;
  assign (weak0, strong1) zero_at_its_own = 1'b0;
  assign (pull0, pull1) zero_at_its_own = 1'b1;

  // A net declaration's own assignment gives its 1 at pull, over a weak 0.
  wire (weak0, pull1) declared = 1'b1;
  assign (weak0, weak1) declared = 1'b0;

  // A value given at high impedance is a z, even from the net's one driver.
  wire zero_at_highz;
  assign (highz0, strong1) zero_at_highz = 1'b0;
  wire one_at_highz;
  assign (strong0, highz1) one_at_highz = 1'b1;

  // An x from weak 0 to strong 1 meeting a pull 1: the 0 levels and the 1
  // levels up to pull disappear, and what remains is a 1.
  wire x_meets_pull_one;
  assign (weak0, strong1) x_meets_pull_one = 1'bx;
  assign (pull0, pull1) x_meets_pull_one = 1'b1;

  // The same x meeting a supply 0 is outweighed at every level.
  wire x_meets_supply_zero;
  assign (weak0, strong1) x_meets_supply_zero = 1'bx;
  assign (supply0, supply1) x_meets_supply_zero = 1'b0;

  // An x from high impedance to strong 1 meeting a weak 0 keeps both.
  wire h_meets_weak_zero;
  assign (highz0, strong1) h_meets_weak_zero = 1'bx;
  assign (weak0, weak1) h_meets_weak_zero = 1'b0;

  // An x from weak 0 to strong 1 meeting a strong 0: on a wire the strong
  // levels tie into an x, while a wand's tie is a 0.
  wire tie_on_wire;
  assign (weak0, strong1) tie_on_wire = 1'bx;
  assign tie_on_wire = 1'b0;
  wand tie_on_wand;
  assign (weak0, strong1) tie_on_wand = 1'bx;
  assign tie_on_wand = 1'b0;

  // An x from strong 0 to weak 1 meeting a strong 1: a wor's tie is a 1.
  wor tie_on_wor;
  assign (strong0, weak1) tie_on_wor = 1'bx;
  assign tie_on_wor = 1'b1;

  // A net whose one driver gives the whole of a variable, at high impedance
  // for a 0, follows what the variable comes to hold.
  logic source = 1'b0;
  wire from_source;
  assign (highz0, strong1) from_source = source;

  // Each bit of a vector resolves on its own, here driven a bit to a gate of
  // an array (LRM 28.3.6).
  wire [3:0] bits;
  buf (weak0, strong1) weak0_strong1[3:0] (bits, 4'b01x1);
  buf (pull0, pull1) pull_both[3:0] (bits, 4'b1000);

  // A net type's own value takes part like a driver (LRM 6.6.5): a 1 given
  // at weak is outweighed by a tri0's pull 0, and a 1 given at high impedance
  // leaves a tri1 its pull 1.
  tri0 pulled_down;
  assign (strong0, weak1) pulled_down = 1'b1;
  tri1 pulled_up;
  assign (weak0, highz1) pulled_up = 1'b1;

  // A trireg keeps its charge while its one driver gives a value at high
  // impedance (LRM 6.6.4).
  logic charge_source = 1'b0;
  trireg held;
  assign (weak0, highz1) held = charge_source;

  // The parent's pull 1 meets the child's x from weak 0 to strong 1.
  wire across_port;
  assign (pull0, pull1) across_port = 1'b1;
  Inside child (.w(across_port));

  // Three drivers: the pull 1 outweighs every level of the weak 0 and of the
  // x below it, and the x's strong 1 outweighs the pull 1.
  wire three_drivers;
  assign (weak0, strong1) three_drivers = 1'bx;
  assign (pull0, pull1) three_drivers = 1'b1;
  assign (weak0, weak1) three_drivers = 1'b0;

  // Two supply 0s and a supply 1 resolve alike whichever two meet first.
  wire supply_conflict;
  assign (supply0, supply1) supply_conflict = 1'b0;
  assign (supply0, supply1) supply_conflict = 1'b0;
  assign (supply0, supply1) supply_conflict = 1'b1;

  logic seen_one_at_its_own;
  logic seen_zero_at_its_own;
  logic seen_declared;
  logic seen_zero_at_highz;
  logic seen_one_at_highz;
  logic seen_x_meets_pull_one;
  logic seen_x_meets_supply_zero;
  logic seen_h_meets_weak_zero;
  logic seen_tie_on_wire;
  logic seen_tie_on_wand;
  logic seen_tie_on_wor;
  logic seen_source_zero;
  logic seen_source_one;
  logic seen_source_x;
  logic [3:0] seen_bits;
  logic seen_pulled_down;
  logic seen_pulled_up;
  logic seen_held_driven;
  logic seen_held_kept;
  logic seen_across_port;
  logic seen_inside;
  logic seen_three_drivers;
  logic seen_supply_conflict;

  initial begin
    #1;
    seen_one_at_its_own = one_at_its_own;
    seen_zero_at_its_own = zero_at_its_own;
    seen_declared = declared;
    seen_zero_at_highz = zero_at_highz;
    seen_one_at_highz = one_at_highz;
    seen_x_meets_pull_one = x_meets_pull_one;
    seen_x_meets_supply_zero = x_meets_supply_zero;
    seen_h_meets_weak_zero = h_meets_weak_zero;
    seen_tie_on_wire = tie_on_wire;
    seen_tie_on_wand = tie_on_wand;
    seen_tie_on_wor = tie_on_wor;
    seen_bits = bits;
    seen_pulled_down = pulled_down;
    seen_pulled_up = pulled_up;
    seen_across_port = across_port;
    seen_inside = child.w;
    seen_three_drivers = three_drivers;
    seen_supply_conflict = supply_conflict;
    seen_held_driven = held;
    charge_source = 1'b1;
    seen_source_zero = from_source;
    source = 1'b1;
    #1;
    seen_held_kept = held;
    seen_source_one = from_source;
    source = 1'bx;
    #1;
    seen_source_x = from_source;
  end

  final begin
    if (seen_one_at_its_own !== 1'b0)
      $fatal(1, "seen_one_at_its_own was %b, expected 0", seen_one_at_its_own);
    if (seen_zero_at_its_own !== 1'b1)
      $fatal(1, "seen_zero_at_its_own was %b, expected 1",
             seen_zero_at_its_own);
    if (seen_declared !== 1'b1)
      $fatal(1, "seen_declared was %b, expected 1", seen_declared);
    if (seen_zero_at_highz !== 1'bz)
      $fatal(1, "seen_zero_at_highz was %b, expected z", seen_zero_at_highz);
    if (seen_one_at_highz !== 1'bz)
      $fatal(1, "seen_one_at_highz was %b, expected z", seen_one_at_highz);
    if (seen_x_meets_pull_one !== 1'b1)
      $fatal(1, "seen_x_meets_pull_one was %b, expected 1",
             seen_x_meets_pull_one);
    if (seen_x_meets_supply_zero !== 1'b0)
      $fatal(1, "seen_x_meets_supply_zero was %b, expected 0",
             seen_x_meets_supply_zero);
    if (seen_h_meets_weak_zero !== 1'bx)
      $fatal(1, "seen_h_meets_weak_zero was %b, expected x",
             seen_h_meets_weak_zero);
    if (seen_tie_on_wire !== 1'bx)
      $fatal(1, "seen_tie_on_wire was %b, expected x", seen_tie_on_wire);
    if (seen_tie_on_wand !== 1'b0)
      $fatal(1, "seen_tie_on_wand was %b, expected 0", seen_tie_on_wand);
    if (seen_tie_on_wor !== 1'b1)
      $fatal(1, "seen_tie_on_wor was %b, expected 1", seen_tie_on_wor);
    if (seen_source_zero !== 1'bz)
      $fatal(1, "seen_source_zero was %b, expected z", seen_source_zero);
    if (seen_source_one !== 1'b1)
      $fatal(1, "seen_source_one was %b, expected 1", seen_source_one);
    if (seen_source_x !== 1'bx)
      $fatal(1, "seen_source_x was %b, expected x", seen_source_x);
    if (seen_bits !== 4'b11x1)
      $fatal(1, "seen_bits was %b, expected 11x1", seen_bits);
    if (seen_pulled_down !== 1'b0)
      $fatal(1, "seen_pulled_down was %b, expected 0", seen_pulled_down);
    if (seen_pulled_up !== 1'b1)
      $fatal(1, "seen_pulled_up was %b, expected 1", seen_pulled_up);
    if (seen_held_driven !== 1'b0)
      $fatal(1, "seen_held_driven was %b, expected 0", seen_held_driven);
    if (seen_held_kept !== 1'b0)
      $fatal(1, "seen_held_kept was %b, expected 0", seen_held_kept);
    if (seen_across_port !== 1'b1)
      $fatal(1, "seen_across_port was %b, expected 1", seen_across_port);
    if (seen_inside !== 1'b1)
      $fatal(1, "seen_inside was %b, expected 1", seen_inside);
    if (seen_three_drivers !== 1'b1)
      $fatal(1, "seen_three_drivers was %b, expected 1", seen_three_drivers);
    if (seen_supply_conflict !== 1'bx)
      $fatal(1, "seen_supply_conflict was %b, expected x",
             seen_supply_conflict);
    $display("All checks passed");
  end
endmodule
