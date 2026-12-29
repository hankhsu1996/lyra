// A value a bin lists is compared with its cast to the coverpoint's type before
// it is one of the bin's (LRM 19.5.7): a single value the type does not hold is
// left out, and a range keeps the values it does hold. The rule reads the same
// wherever a bin's values come from -- its text, a covergroup's argument, a
// queue -- and wherever they are written, a transition's step among them.
module Top;
  typedef enum bit [1:0] {A, B, C, D} letter_t;
  bit [2:0] p1;
  bit signed [2:0] p2;
  letter_t l;
  bit [99:0] wide;
  int listed[$] = '{-1, 3, 9, 7};
  logic [3:0] unknown[$] = '{4'b0x01, 4'd2, 4'd12};

  // The four examples of the clause, with a bin per value.
  covergroup examples;
    b1: coverpoint p1 { bins b[] = {1, [2:5], [6:10]}; }
    b2: coverpoint p1 { bins b[] = {-1, [1:10], 15}; }
    b3: coverpoint p2 { bins b[] = {1, [2:5], [6:10]}; }
    b4: coverpoint p2 { bins b[] = {-1, [1:10], 15}; }
  endgroup

  covergroup sources(int least, int greatest, logic [3:0] one);
    queue: coverpoint p1 { bins b[] = listed; }
    unknowns: coverpoint p1 { bins b[] = unknown; }
    range: coverpoint p1 { bins b[] = {[least:greatest]}; }
    below: coverpoint p2 { bins b[] = {[$:greatest]}; }
    above: coverpoint p2 { bins b[] = {[least:$]}; }
    single: coverpoint p1 { bins b[] = {one, 5}; }
    letters: coverpoint l { bins b[] = {A, [2:9]}; }
  endgroup

  covergroup forms;
    // Nothing is left of the first two elements.
    outside: coverpoint p1 { bins b[] = {[8:20], [-9:-1], 4}; }
    // An x or z bit is no value of a bin that is not a wildcard bin.
    unknown_bits: coverpoint p1 { bins b[] = {3'b0x1, [3'b00z:3'd5], 2}; }
    // An unsigned value of as many bits equals the signed value of its bits.
    same_bits: coverpoint p2 { bins b[] = {3'b111, [3'b101:3'b110]}; }
    across_the_sign: coverpoint p2 { bins b[] = {[3'd2:3'd5]}; }
    // A real value equals its cast where it has no fraction, and a range holds
    // the values of the type between its ends, however large those are.
    reals: coverpoint p1 { bins b[] = {1.5, 2.0, [5.0:1e30]}; }
    fractions: coverpoint p1 { bins b[] = {[-0.5:2.5]}; }
    tolerance: coverpoint p1 { bins b[] = {[2 +/- 3]}; }
    distributed: coverpoint p1 { bins b[3] = {[2:9]}; }
    ignored: coverpoint p1 {
      bins b[] = {[0:7]};
      ignore_bins past_the_end = {[5:20]};
    }
    // The x and z bits of a wildcard bin's value stand for both bits first, so
    // 4'b?00? is 0, 1, 8 and 9, of which the type holds two.
    wild: coverpoint p1 { wildcard bins b[] = {4'b?00?}; }
    wild_signed: coverpoint p2 { wildcard bins b[] = {4'sb??1?}; }
    // The low end is 0 or 1, and the high end 4 or 6.
    wild_range: coverpoint p1 { wildcard bins b[] = {[3'b00?:3'b1?0]}; }
    // No sample is 9, so only the second sequence is one of the bin's, and the
    // second bin has none.
    steps: coverpoint p1 {
      bins taken = (9 => 2), (1 => [3:12]);
      bins never = (1 => 8);
    }
    // The step of 9 may occur no times, which leaves 1 => 2.
    no_times: coverpoint p1 { bins b[] = (1 => 9[*0:1] => 2); }
    // Bins left with nothing are still the coverpoint's, so it gets no
    // automatic ones (LRM 19.5.3).
    no_values: coverpoint p1 { bins b[] = {[8:9]}; }
    no_sequences: coverpoint p1 { bins b[] = (9 => 2); }
    beyond_64_bits: coverpoint wide {
      bins b[] = {100'hF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF, 120'h1 << 100, 5};
    }
  endgroup

  covergroup selected;
    a: coverpoint p1 { bins b[] = {[0:7]}; }
    w: coverpoint l { bins only = {[A:D]}; }
    both: cross a, w {
      bins high = binsof(a) intersect {9, [6:10]};
      ignore_bins rest = binsof(a) intersect {0, [2:5]};
    }
  endgroup

  examples e = new;
  sources s = new(-6, 9, 4'd13);
  forms f = new;
  selected x = new;

  int covered, total, prior;
  real ignored;

  // Checks that a coverpoint has a bin for each value whose bit of `held` is
  // set, the bit's position being the value's three bits, and no other bin.
  `define HOLDS(point, group, var, held) \
    begin \
      ignored = point.get_inst_coverage(covered, total); \
      if (total != $countones(8'(held))) \
        $fatal(1, `"point has %0d bins, expected %0d`", total, $countones(8'(held))); \
      point.start(); \
      prior = covered; \
      for (int value = 0; value < 8; value++) begin \
        var = 3'(value); \
        group.sample(); \
        ignored = point.get_inst_coverage(covered, total); \
        if ((covered != prior) != held[value]) \
          $fatal(1, `"point holds %0d is %0b`", value, covered != prior); \
        prior = covered; \
      end \
    end

  localparam bit [7:0] ONE_TO_SEVEN = 8'b1111_1110;

  initial begin
    static bit [7:0] held;
    static examples again = new;
    held = ONE_TO_SEVEN;
    `HOLDS(e.b1, e, p1, held)
    `HOLDS(again.b2, again, p1, held)
    e = new;
    held = 8'b0000_1110;
    `HOLDS(e.b3, e, p2, held)
    e = new;
    held = 8'b1000_1110;
    `HOLDS(e.b4, e, p2, held)

    held = 8'b1000_1000;
    `HOLDS(s.queue, s, p1, held)
    s = new(-6, 9, 4'd13);
    held = 8'b0000_0100;
    `HOLDS(s.unknowns, s, p1, held)
    s = new(-6, 9, 4'd13);
    held = 8'b1111_1111;
    `HOLDS(s.range, s, p1, held)
    s = new(-6, 9, 4'd13);
    `HOLDS(s.below, s, p2, held)
    s = new(-1, 9, 4'd13);
    held = 8'b1000_1111;
    `HOLDS(s.above, s, p2, held)
    s = new(-6, 9, 4'd13);
    held = 8'b0010_0000;
    `HOLDS(s.single, s, p1, held)
    ignored = s.letters.get_inst_coverage(covered, total);
    if (total != 3) $fatal(1, "letters has %0d bins, expected 3", total);

    held = 8'b0001_0000;
    `HOLDS(f.outside, f, p1, held)
    f = new;
    held = 8'b0000_0100;
    `HOLDS(f.unknown_bits, f, p1, held)
    f = new;
    held = 8'b1110_0000;
    `HOLDS(f.same_bits, f, p2, held)
    f = new;
    held = 8'b0011_1100;
    `HOLDS(f.across_the_sign, f, p2, held)
    f = new;
    held = 8'b1110_0100;
    `HOLDS(f.reals, f, p1, held)
    f = new;
    held = 8'b0000_0111;
    `HOLDS(f.fractions, f, p1, held)
    f = new;
    held = 8'b0011_1111;
    `HOLDS(f.tolerance, f, p1, held)
    f = new;
    // Six values in three bins are two each: 2 and 3, 4 and 5, 6 and 7.
    ignored = f.distributed.get_inst_coverage(covered, total);
    if (total != 3) $fatal(1, "distributed has %0d bins, expected 3", total);
    p1 = 2; f.sample();
    p1 = 3; f.sample();
    ignored = f.distributed.get_inst_coverage(covered, total);
    if (covered != 1) $fatal(1, "2 and 3 covered %0d bins, expected 1", covered);
    p1 = 7; f.sample();
    ignored = f.distributed.get_inst_coverage(covered, total);
    if (covered != 2) $fatal(1, "7 did not cover a second bin");
    ignored = f.no_values.get_inst_coverage(covered, total);
    if (total != 0) $fatal(1, "no_values has %0d bins, expected 0", total);
    ignored = f.no_sequences.get_inst_coverage(covered, total);
    if (total != 0) $fatal(1, "no_sequences has %0d bins, expected 0", total);
    ignored = f.beyond_64_bits.get_inst_coverage(covered, total);
    if (total != 2) $fatal(1, "beyond_64_bits has %0d bins, expected 2", total);
    wide = '1; f.sample();
    ignored = f.beyond_64_bits.get_inst_coverage(covered, total);
    if (covered != 1) $fatal(1, "the greatest 100-bit value covered no bin");
    f = new;
    held = 8'b0001_1111;
    `HOLDS(f.ignored, f, p1, held)
    f = new;
    held = 8'b0000_0011;
    `HOLDS(f.wild, f, p1, held)
    f = new;
    // -2 and -1 are 3'b110 and 3'b111, and 2 and 3 are 3'b010 and 3'b011.
    held = 8'b1100_1100;
    `HOLDS(f.wild_signed, f, p2, held)
    f = new;
    held = 8'b0111_1111;
    `HOLDS(f.wild_range, f, p1, held)

    f = new;
    p1 = 1; f.sample();
    p1 = 0; f.sample();
    p1 = 2; f.sample();
    ignored = f.steps.get_inst_coverage(covered, total);
    if (covered != 0 || total != 1)
      $fatal(1, "%0d of %0d transition bins covered, expected 0 of 1", covered, total);
    p1 = 1; f.sample();
    p1 = 7; f.sample();
    ignored = f.steps.get_inst_coverage(covered, total);
    if (covered != 1) $fatal(1, "the sequence 1 => 7 covered %0d bins", covered);
    ignored = f.no_times.get_inst_coverage(covered, total);
    if (total != 1) $fatal(1, "no_times has %0d bins, expected 1", total);
    p1 = 1; f.sample();
    p1 = 2; f.sample();
    ignored = f.no_times.get_inst_coverage(covered, total);
    if (covered != 1) $fatal(1, "the sequence 1 => 2 covered no bin");

    // The bins of `a` for 6 and 7 are the cross bin's. No bin of `a` holds 9,
    // so the pair of 1, which 9 is cast to, keeps the bin the cross makes it.
    ignored = x.both.get_inst_coverage(covered, total);
    if (total != 2) $fatal(1, "the cross has %0d bins, expected 2", total);
    p1 = 6; x.sample();
    p1 = 7; x.sample();
    ignored = x.both.get_inst_coverage(covered, total);
    if (covered != 1) $fatal(1, "6 and 7 covered %0d cross bins, expected 1", covered);
    p1 = 1; x.sample();
    ignored = x.both.get_inst_coverage(covered, total);
    if (covered != 2) $fatal(1, "1 covered no cross bin of its own");
    $display("All checks passed");
  end
endmodule
