// An integral coverpoint's bin may hold an absolute or a relative tolerance
// range, the plain range LRM 11.4.13 defines from it, wherever a range of
// values is written: a bin's values, an item of a transition (LRM 19.5.2) and
// the values a cross bin intersects with (LRM 19.6.1). 25% of -7 is truncated
// to 1, so [-7 +%- 25] is [-8:-6].
module Top;
  int v;
  bit w;

  covergroup cg;
    cp: coverpoint v {
      bins absolute = {[20 +/- 2]};
      bins relative = {[-7 +%- 25]};
      bins step = ([1 +/- 1] => 50);
    }
    other: coverpoint w;
    both: cross cp, other {
      bins near = binsof(cp) intersect {[20 +/- 2]};
    }
  endgroup

  int hit_covered = -1, hit_total = -1, miss_covered = -1, miss_total = -1;
  int cross_covered = -1, cross_total = -1;

  initial begin
    static cg hit = new;
    static cg miss = new;
    real ignored;
    v = 18; w = 0; hit.sample();
    v = -6; hit.sample();
    v = 2; hit.sample();
    v = 50; hit.sample();
    v = 23; miss.sample();
    v = -9; miss.sample();
    v = 3; miss.sample();
    v = 50; miss.sample();
    ignored = hit.cp.get_inst_coverage(hit_covered, hit_total);
    ignored = miss.cp.get_inst_coverage(miss_covered, miss_total);
    ignored = hit.both.get_inst_coverage(cross_covered, cross_total);
  end

  final begin
    if (hit_covered !== 3 || hit_total !== 3)
      $fatal(1, "%0d of %0d bins covered by values inside, expected 3 of 3", hit_covered,
             hit_total);
    if (miss_covered !== 0 || miss_total !== 3)
      $fatal(1, "%0d of %0d bins covered by values outside, expected 0 of 3", miss_covered,
             miss_total);
    if (cross_covered < 1)
      $fatal(1, "the cross bin near 20 was not covered (%0d of %0d)", cross_covered,
             cross_total);
    $display("All checks passed");
  end
endmodule
