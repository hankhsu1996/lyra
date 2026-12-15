// A wildcard bin is one bin of the values that agree with its pattern on the
// bits the pattern knows, whichever bits it leaves open (LRM 19.5.4): as one
// bin, an array of a bin per value, an array of a fixed number of bins taking
// the values in ascending order of the coverpoint's type (LRM 19.5.1, 19.5.7),
// a set expression, beside a default bin, an ignored or illegal bin removing
// its values from every other after they are distributed (LRM 19.5.5, 19.5.6),
// a transition and a bin per transition sequence, a value a cross's select
// intersects (LRM 19.6.1), and a `with` filter's candidates, of a bin and of a
// cross bin (LRM 19.6.1.2).
// A pattern of 64 and 96 bits leaving all but its lowest bits open is one bin
// all the same.
module Top;
  bit [3:0] v;
  bit signed [3:0] s;
  bit [63:0] w64;
  bit [95:0] w96;
  // 4, 6, 12 and 14.
  logic [3:0] patterns[$] = '{4'b?1?0};

  covergroup sweep;
    exact4: coverpoint v { option.at_least = 4; wildcard bins b = {4'b?1?0}; }
    exact5: coverpoint v { option.at_least = 5; wildcard bins b = {4'b?1?0}; }
    set4: coverpoint v { option.at_least = 4; wildcard bins b = patterns; }
    set5: coverpoint v { option.at_least = 5; wildcard bins b = patterns; }
    // 0 to 7 without 4 to 7.
    ignored4: coverpoint v {
      option.at_least = 4;
      bins low = {[0:7]};
      wildcard ignore_bins i = {4'b?1??};
    }
    ignored5: coverpoint v {
      option.at_least = 5;
      bins low = {[0:7]};
      wildcard ignore_bins i = {4'b?1??};
    }
    // The even values without 4, 6, 12 and 14.
    pattern_less4: coverpoint v {
      option.at_least = 4;
      wildcard bins b = {4'b???0};
      wildcard ignore_bins i = {4'b?1?0};
    }
    pattern_less5: coverpoint v {
      option.at_least = 5;
      wildcard bins b = {4'b???0};
      wildcard ignore_bins i = {4'b?1?0};
    }
    // Beside a bin catching what no other does (LRM 19.5).
    defaulted4: coverpoint v {
      option.at_least = 4;
      wildcard bins b = {4'b?1?0};
      bins rest = default;
    }
    defaulted5: coverpoint v {
      option.at_least = 5;
      wildcard bins b = {4'b?1?0};
      bins rest = default;
    }
    each: coverpoint v { wildcard bins b[] = {4'b?1?0}; }
    filtered: coverpoint v { wildcard bins f[] = {4'b?1?0} with (item > 5); }
    // 7, 9, 11, 13 and 15: an ignored pattern reaching past an ignored value
    // within its bounds still removes what lies beyond that value.
    nested: coverpoint v {
      bins b[] = {[0:15]} with (item > 5);
      wildcard ignore_bins even = {4'b???0};
      ignore_bins three = {3};
    }
    // -8, -6, -4 and -2.
    signed4: coverpoint s { option.at_least = 4; wildcard bins n = {4'b1??0}; }
    signed5: coverpoint s { option.at_least = 5; wildcard bins n = {4'b1??0}; }
  endgroup

  // Sampled at 4 then 6, and at 1 then 5 for `s`.
  covergroup partial;
    // {4, 6} and {12, 14}.
    halves: coverpoint v { wildcard bins b[2] = {4'b?1?0}; }
    // {4}, {6} and {12, 14}.
    thirds: coverpoint v { wildcard bins b[3] = {4'b?1?0}; }
    // In the type's order -7, -3, 1, 5: {-7}, {-3} and {1, 5}.
    signed_thirds: coverpoint s { wildcard bins b[3] = {4'b??01}; }
    w: coverpoint v { wildcard bins b = {4'b?1?0}; bins one = {1}; }
    low_bit: coverpoint v[0] { bins zero = {0}; bins one = {1}; }
    // `w.b` holds 14 and nothing from 7 to 11.
    meets: cross w, low_bit {
      option.cross_retain_auto_bins = 0;
      bins sel = binsof(w) intersect {[13:15]};
    }
    misses: cross w, low_bit {
      option.cross_retain_auto_bins = 0;
      bins sel = !binsof(w) intersect {[7:11]};
    }
    // `w.b`'s values include 14.
    filtered_cross: cross w, low_bit {
      option.cross_retain_auto_bins = 0;
      bins sel = binsof(w.b) with (w > 12);
    }
    // 4 => 6, 4 => 7, 6 => 6 and 6 => 7.
    each_step: coverpoint v { wildcard bins t[] = (4'b01?0 => 4'b011?); }
  endgroup

  // Sampled at every value but the illegal ones.
  covergroup legal;
    all: coverpoint v { bins every[] = {[0:15]}; wildcard illegal_bins bad = {4'b1?1?}; }
  endgroup

  // Sampled at 6, 8, 5 and 0: 6 => 8 is ignored, 5 => 0 counts.
  covergroup steps;
    rise1: coverpoint v {
      option.at_least = 1;
      wildcard bins t = (4'b?1?? => 4'b??00);
      ignore_bins ig = (6 => 8);
    }
    rise2: coverpoint v {
      option.at_least = 2;
      wildcard bins t = (4'b?1?? => 4'b??00);
      ignore_bins ig = (6 => 8);
    }
    wild1: coverpoint v {
      option.at_least = 1;
      wildcard bins t = (4'b?1?? => 4'b??00);
      wildcard ignore_bins ig = (4'b011? => 4'b1?00);
    }
    wild2: coverpoint v {
      option.at_least = 2;
      wildcard bins t = (4'b?1?? => 4'b??00);
      wildcard ignore_bins ig = (4'b011? => 4'b1?00);
    }
  endgroup

  // Sampled at 1, 3, 2, 5 and 4.
  covergroup wide;
    odd3: coverpoint w64 {
      option.at_least = 3;
      wildcard bins b = {64'b????????_????????_????????_????????_????????_????????_????????_???????1};
    }
    odd4: coverpoint w64 {
      option.at_least = 4;
      wildcard bins b = {64'b????????_????????_????????_????????_????????_????????_????????_???????1};
    }
    kept3: coverpoint w64 {
      option.at_least = 3;
      bins all = {[0:$]};
      wildcard ignore_bins even = {64'b????????_????????_????????_????????_????????_????????_????????_???????0};
    }
    kept4: coverpoint w64 {
      option.at_least = 4;
      bins all = {[0:$]};
      wildcard ignore_bins even = {64'b????????_????????_????????_????????_????????_????????_????????_???????0};
    }
    halves: coverpoint w64 {
      wildcard bins b[2] = {64'b????????_????????_????????_????????_????????_????????_????????_???????1};
    }
    low64: coverpoint w64[0] { bins zero = {0}; bins one = {1}; }
    // `odd3.b` holds 3.
    wide_sel: cross odd3, low64 {
      option.cross_retain_auto_bins = 0;
      bins sel = binsof(odd3) intersect {[3:4]};
    }
    // 1 => 3 and 2 => 5 end on an odd value, 3 => 2 is ignored, 5 => 4 counts.
    rise1: coverpoint w64 {
      option.at_least = 1;
      wildcard bins t = (64'b????????_????????_????????_????????_????????_????????_????????_???????1 =>
                         64'b????????_????????_????????_????????_????????_????????_????????_???????0);
      ignore_bins ig = (3 => 2);
    }
    rise2: coverpoint w64 {
      option.at_least = 2;
      wildcard bins t = (64'b????????_????????_????????_????????_????????_????????_????????_???????1 =>
                         64'b????????_????????_????????_????????_????????_????????_????????_???????0);
      ignore_bins ig = (3 => 2);
    }
    // Only 1 ends in the digit 1.
    digit1: coverpoint w96 { option.at_least = 1; wildcard bins b = {96'h???????????????????????1}; }
    digit2: coverpoint w96 { option.at_least = 2; wildcard bins b = {96'h???????????????????????1}; }
  endgroup

  int failures = 0;

  function automatic void expect_coverage(string what, real got, real want);
    if (got != want) begin
      $display("%s: coverage %0f, expected %0f", what, got, want);
      failures++;
    end
  endfunction

  function automatic void expect_bins(string what, int covered, int total, int want_covered,
                                      int want_total);
    if (covered != want_covered || total != want_total) begin
      $display("%s: %0d of %0d bins covered, expected %0d of %0d", what, covered, total,
               want_covered, want_total);
      failures++;
    end
  endfunction

  initial begin
    static sweep g = new;
    static partial p = new;
    static legal l = new;
    static steps t = new;
    static wide d = new;
    int covered, total;
    real ignored;

    for (int i = 0; i < 16; i++) begin
      v = i;
      s = i;
      g.sample();
      if (!(i inside {10, 11, 14, 15})) l.sample();
    end
    expect_coverage("exact4", g.exact4.get_inst_coverage(), 100.0);
    expect_coverage("exact5", g.exact5.get_inst_coverage(), 0.0);
    expect_coverage("set4", g.set4.get_inst_coverage(), 100.0);
    expect_coverage("set5", g.set5.get_inst_coverage(), 0.0);
    expect_coverage("ignored4", g.ignored4.get_inst_coverage(), 100.0);
    expect_coverage("ignored5", g.ignored5.get_inst_coverage(), 0.0);
    expect_coverage("pattern_less4", g.pattern_less4.get_inst_coverage(), 100.0);
    expect_coverage("pattern_less5", g.pattern_less5.get_inst_coverage(), 0.0);
    expect_coverage("defaulted4", g.defaulted4.get_inst_coverage(), 100.0);
    expect_coverage("defaulted5", g.defaulted5.get_inst_coverage(), 0.0);
    ignored = g.each.get_inst_coverage(covered, total);
    expect_bins("each", covered, total, 4, 4);
    ignored = g.filtered.get_inst_coverage(covered, total);
    expect_bins("filtered", covered, total, 3, 3);
    ignored = g.nested.get_inst_coverage(covered, total);
    expect_bins("nested", covered, total, 5, 5);
    expect_coverage("signed4", g.signed4.get_inst_coverage(), 100.0);
    expect_coverage("signed5", g.signed5.get_inst_coverage(), 0.0);
    ignored = l.all.get_inst_coverage(covered, total);
    expect_bins("legal", covered, total, 12, 12);

    v = 4; s = 1; p.sample();
    v = 6; s = 5; p.sample();
    ignored = p.halves.get_inst_coverage(covered, total);
    expect_bins("halves", covered, total, 1, 2);
    ignored = p.thirds.get_inst_coverage(covered, total);
    expect_bins("thirds", covered, total, 2, 3);
    ignored = p.signed_thirds.get_inst_coverage(covered, total);
    expect_bins("signed_thirds", covered, total, 1, 3);
    expect_coverage("meets", p.meets.get_inst_coverage(), 100.0);
    expect_coverage("misses", p.misses.get_inst_coverage(), 100.0);
    expect_coverage("filtered_cross", p.filtered_cross.get_inst_coverage(), 100.0);
    ignored = p.each_step.get_inst_coverage(covered, total);
    expect_bins("each_step", covered, total, 1, 4);

    v = 6; t.sample();
    v = 8; t.sample();
    v = 5; t.sample();
    v = 0; t.sample();
    expect_coverage("rise1", t.rise1.get_inst_coverage(), 100.0);
    expect_coverage("rise2", t.rise2.get_inst_coverage(), 0.0);
    expect_coverage("wild1", t.wild1.get_inst_coverage(), 100.0);
    expect_coverage("wild2", t.wild2.get_inst_coverage(), 0.0);

    w64 = 1; w96 = 1; d.sample();
    w64 = 3; w96 = 3; d.sample();
    w64 = 2; w96 = 2; d.sample();
    w64 = 5; w96 = 5; d.sample();
    w64 = 4; w96 = 4; d.sample();
    expect_coverage("odd3", d.odd3.get_inst_coverage(), 100.0);
    expect_coverage("odd4", d.odd4.get_inst_coverage(), 0.0);
    expect_coverage("kept3", d.kept3.get_inst_coverage(), 100.0);
    expect_coverage("kept4", d.kept4.get_inst_coverage(), 0.0);
    ignored = d.halves.get_inst_coverage(covered, total);
    expect_bins("wide halves", covered, total, 1, 2);
    expect_coverage("wide rise1", d.rise1.get_inst_coverage(), 100.0);
    expect_coverage("wide rise2", d.rise2.get_inst_coverage(), 0.0);
    expect_coverage("digit1", d.digit1.get_inst_coverage(), 100.0);
    expect_coverage("digit2", d.digit2.get_inst_coverage(), 0.0);
    expect_coverage("wide_sel", d.wide_sel.get_inst_coverage(), 100.0);

    if (failures != 0) $fatal(1, "%0d checks failed", failures);
    $display("All checks passed");
  end
endmodule
