// `intersect` takes the range list a bin takes (LRM 19.6.1), whose values are
// cast statically to the coverpoint's type, an enumeration included (LRM
// 19.5.7): an integral value, a value of another enumeration, and a range. A
// value the cast changes, as 5 is by a type of two bits, stands for none.
module Top;
  typedef enum bit [1:0] {A, B, C, D} Letter;
  typedef enum {NONE, SINGLE} Other;
  Letter letter;
  bit x;

  covergroup cg;
    option.per_instance = 1;
    c: coverpoint letter;
    d: coverpoint x;
    by_value: cross c, d {
      option.cross_retain_auto_bins = 0;
      bins one = binsof(c) intersect {2, 5};
    }
    by_enumeration: cross c, d {
      option.cross_retain_auto_bins = 0;
      bins one = binsof(c) intersect {SINGLE};
    }
    by_range: cross c, d {
      option.cross_retain_auto_bins = 0;
      bins some = binsof(c) intersect {[2:$]};
      bins others = binsof(c) intersect {A, 1};
    }
  endgroup
  cg g = new;

  // Samples `sampled` and holds each cross to the percentage of its bins hit.
  task automatic expect_after(Letter sampled, real value, real enumeration, real range);
    letter = sampled;
    g.sample();
    if (g.by_value.get_inst_coverage() != value ||
        g.by_enumeration.get_inst_coverage() != enumeration ||
        g.by_range.get_inst_coverage() != range)
      $fatal(1, "after %s: %f %f %f, expected %f %f %f", sampled.name(),
             g.by_value.get_inst_coverage(), g.by_enumeration.get_inst_coverage(),
             g.by_range.get_inst_coverage(), value, enumeration, range);
  endtask

  initial begin
    expect_after(D, 0.0, 0.0, 50.0);
    expect_after(B, 0.0, 100.0, 100.0);
    expect_after(C, 100.0, 100.0, 100.0);
    $display("All checks passed");
  end
endmodule
