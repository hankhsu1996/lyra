// %v reads a strength as %v writes one: two characters naming the strength --
// a mnemonic of Table 21-4, or two digits from 0 to 7 naming a range of
// strength levels -- then one naming the value (LRM 21.3.4.3, 21.2.1.4). An
// integral variable takes the 4-state value it names, a one-bit unsigned
// number, so L and H, each a value that may be high impedance, read as x, and
// a wider variable is zero-extended. Three characters that %v never writes
// match nothing, and a field width below three leaves no room for a strength.
module Top;
  logic strong_zero;
  logic weak_one;
  logic pull_unknown;
  logic high_impedance;
  logic supply_low;
  logic small_high;
  logic range_one;
  logic range_unknown;
  logic [3:0] widened_one;
  logic [3:0] widened_z;
  int across_forms;

  logic untouched;
  int high_impedance_at_a_strength;
  int known_value_at_hi;
  int low_after_a_range;
  int not_a_strength;
  int too_narrow;

  initial begin
    across_forms = $sscanf("St0 We1 PuX HiZ SuL SmH 651 07X St1 HiZ",
                           "%v %v %v %v %v %v %v %v %v %v", strong_zero,
                           weak_one, pull_unknown, high_impedance, supply_low,
                           small_high, range_one, range_unknown, widened_one,
                           widened_z);
    untouched = 1'b0;
    high_impedance_at_a_strength = $sscanf("StZ", "%v", untouched);
    known_value_at_hi = $sscanf("Hi1", "%v", untouched);
    low_after_a_range = $sscanf("65L", "%v", untouched);
    not_a_strength = $sscanf("Ab0", "%v", untouched);
    too_narrow = $sscanf("St1", "%2v", untouched);
  end

  final begin
    if (across_forms !== 10)
      $fatal(1, "ten strengths returned %0d, expected 10", across_forms);
    if (strong_zero !== 1'b0)
      $fatal(1, "%%v of St0 was %b, expected 0", strong_zero);
    if (weak_one !== 1'b1)
      $fatal(1, "%%v of We1 was %b, expected 1", weak_one);
    if (pull_unknown !== 1'bx)
      $fatal(1, "%%v of PuX was %b, expected x", pull_unknown);
    if (high_impedance !== 1'bz)
      $fatal(1, "%%v of HiZ was %b, expected z", high_impedance);
    if (supply_low !== 1'bx)
      $fatal(1, "%%v of SuL was %b, expected x", supply_low);
    if (small_high !== 1'bx)
      $fatal(1, "%%v of SmH was %b, expected x", small_high);
    if (range_one !== 1'b1)
      $fatal(1, "%%v of 651 was %b, expected 1", range_one);
    if (range_unknown !== 1'bx)
      $fatal(1, "%%v of 07X was %b, expected x", range_unknown);
    if (widened_one !== 4'b0001)
      $fatal(1, "%%v of St1 into 4 bits was %b, expected 0001", widened_one);
    if (widened_z !== 4'b000z)
      $fatal(1, "%%v of HiZ into 4 bits was %b, expected 000z", widened_z);

    if (high_impedance_at_a_strength !== 0)
      $fatal(1, "%%v of StZ returned %0d, expected 0",
             high_impedance_at_a_strength);
    if (known_value_at_hi !== 0)
      $fatal(1, "%%v of Hi1 returned %0d, expected 0", known_value_at_hi);
    if (low_after_a_range !== 0)
      $fatal(1, "%%v of 65L returned %0d, expected 0", low_after_a_range);
    if (not_a_strength !== 0)
      $fatal(1, "%%v of Ab0 returned %0d, expected 0", not_a_strength);
    if (too_narrow !== 0)
      $fatal(1, "%%2v of St1 returned %0d, expected 0", too_narrow);
    if (untouched !== 1'b0)
      $fatal(1, "an unmatched strength wrote %b, expected 0 left alone",
             untouched);
    $display("All checks passed");
  end
endmodule
