// A repetition in a transition bin names every sequence it stands for, whatever
// stands beside it (LRM 19.5.2): a step that may occur no times may be absent,
// what follows a goto repetition follows its last occurrence immediately, and
// what follows a nonconsecutive one may come later. A list of values that
// repeats is the whole list each time.
module Top;
  bit [2:0] p;
  bit x;

  covergroup matched;
    option.per_instance = 1;
    none_or_one: coverpoint p { bins b = (1 => 6[*0:1] => 2); }
    first_absent: coverpoint p { bins b = (6[*0:1] => 1 => 2); }
    last_absent: coverpoint p { bins b = (1 => 2 => 6[*0:2]); }
    several_absent: coverpoint p { bins b = (1 => 6[*0:1] => 5[*0:1] => 2 => 7[*0:1]); }
    goto_none: coverpoint p { bins b = (1 => 6[->0:1] => 2); }
    apart_none: coverpoint p { bins b = (1 => 6[=0:1] => 2); }
    goto_then: coverpoint p { bins b = (1 => 6[->1:2] => 2); }
    apart_then: coverpoint p { bins b = (1 => 6[=1:2] => 2); }
    goto_in_goto: coverpoint p { bins b = (1 => 6[->1] => 2[->1]); }
  endgroup

  localparam bit [8:0] kNoneOrOne = 9'h001, kFirst = 9'h002, kLast = 9'h004,
      kSeveral = 9'h008, kGotoNone = 9'h010, kApartNone = 9'h020, kGotoThen = 9'h040,
      kApartThen = 9'h080, kGotoInGoto = 9'h100;

  task automatic run(string what, int values[$], bit [8:0] expected);
    matched m = new;
    bit [8:0] hit;
    foreach (values[i]) begin
      p = values[i];
      m.sample();
    end
    hit = {m.goto_in_goto.get_inst_coverage() > 0, m.apart_then.get_inst_coverage() > 0,
           m.goto_then.get_inst_coverage() > 0, m.apart_none.get_inst_coverage() > 0,
           m.goto_none.get_inst_coverage() > 0, m.several_absent.get_inst_coverage() > 0,
           m.last_absent.get_inst_coverage() > 0, m.first_absent.get_inst_coverage() > 0,
           m.none_or_one.get_inst_coverage() > 0};
    if (hit !== expected) $fatal(1, "%s hit %b, expected %b", what, hit, expected);
  endtask

  covergroup listed;
    option.per_instance = 1;
    each: coverpoint p { bins b[] = (1, 3[*2]); }
    each_length: coverpoint p { bins b[] = (1, 3[*1:2] => 5); }
    // 1 => 2 and 1 => 6 => 6 => 2, and 1 => 6 => 2 once, though two ways lead to it.
    each_once: coverpoint p { bins b[] = (1 => 6[*0:1] => 6[*0:1] => 2); }
  endgroup

  // One value is no transition, so a sequence whose steps may be absent down to
  // one value does not name that value, and one that is never longer names
  // nothing.
  covergroup lone;
    option.per_instance = 1;
    one: coverpoint p { bins b = (1 => 3[*0:1]); }
    ones: coverpoint p { bins b[] = (1 => 3[*0:1]); }
    never: coverpoint p { bins b = (3[*0:1]); }
    // Any value but 3, and then a 2.
    after_other: coverpoint p { bins b = (3[=0] => 2); }
    ignored: coverpoint p {
      bins kept = (1 => 3);
      ignore_bins i = (3[*0:1]);
    }
    c: coverpoint p { bins b = (1 => 3[*0:1]); }
    d: coverpoint x { bins any = {0, 1}; }
    on_1: cross c, d { ignore_bins i = !binsof(c) intersect {1}; }
  endgroup

  // 1 => 2 => 6[*0:2] is matched at the 2 and again at each 6.
  covergroup counted;
    option.per_instance = 1;
    three: coverpoint p {
      option.at_least = 3;
      bins b = (1 => 2 => 6[*0:2]);
    }
    four: coverpoint p {
      option.at_least = 4;
      bins b = (1 => 2 => 6[*0:2]);
    }
  endgroup

  // The last value of `ends` is 6, or 2 where the 6 is absent.
  covergroup crossed;
    option.per_instance = 1;
    c: coverpoint p {
      bins ends = (1 => 2 => 6[*0:1]);
      bins other = (4 => 5);
    }
    d: coverpoint x { bins any = {0, 1}; }
    on_2: cross c, d { ignore_bins i = !binsof(c) intersect {2}; }
    on_6: cross c, d { ignore_bins i = !binsof(c) intersect {6}; }
    on_1: cross c, d { ignore_bins i = !binsof(c) intersect {1}; }
  endgroup

  initial begin
    static listed l = new;
    static lone o = new;
    static counted n = new;
    static crossed c = new;
    int covered, total;
    real ignored;

    run("1 2", '{1, 2},
        kNoneOrOne | kFirst | kLast | kSeveral | kGotoNone | kApartNone);
    run("1 6 2", '{1, 6, 2},
        kNoneOrOne | kSeveral | kGotoNone | kApartNone | kGotoThen | kApartThen | kGotoInGoto);
    // Another value may stand before the 2 after a nonconsecutive repetition, or
    // where the 2 is itself a goto repetition.
    run("1 3 2", '{1, 3, 2}, kApartNone);
    run("1 6 3 2", '{1, 6, 3, 2}, kApartNone | kApartThen | kGotoInGoto);
    run("1 3 6 2", '{1, 3, 6, 2},
        kGotoNone | kApartNone | kGotoThen | kApartThen | kGotoInGoto);
    run("1 6 3 6 2", '{1, 6, 3, 6, 2}, kGotoThen | kApartThen | kGotoInGoto);
    run("1 6 6 6 2", '{1, 6, 6, 6, 2}, kGotoInGoto);
    run("1 6 5 2", '{1, 6, 5, 2}, kSeveral | kApartNone | kApartThen | kGotoInGoto);
    run("1 5 6 2", '{1, 5, 6, 2},
        kGotoNone | kApartNone | kGotoThen | kApartThen | kGotoInGoto);

    ignored = l.each.get_inst_coverage(covered, total);
    if (total != 4) $fatal(1, "each has %0d bins, expected 4", total);
    ignored = l.each_length.get_inst_coverage(covered, total);
    if (total != 6) $fatal(1, "each_length has %0d bins, expected 6", total);
    p = 1; l.sample();
    p = 3; l.sample();
    p = 5; l.sample();
    ignored = l.each.get_inst_coverage(covered, total);
    if (covered != 1) $fatal(1, "1 3 5 covered %0d of each, expected 1", covered);
    // 3 => 5 and 1 => 3 => 5.
    ignored = l.each_length.get_inst_coverage(covered, total);
    if (covered != 2) $fatal(1, "1 3 5 covered %0d of each_length, expected 2", covered);

    ignored = l.each_once.get_inst_coverage(covered, total);
    if (total != 3) $fatal(1, "each_once has %0d bins, expected 3", total);

    p = 1; o.sample();
    p = 2; o.sample();
    ignored = o.one.get_inst_coverage(covered, total);
    if (covered != 0 || total != 1)
      $fatal(1, "after 1 2, one covered %0d of %0d, expected 0 of 1", covered, total);
    p = 1; o.sample();
    p = 3; o.sample();
    ignored = o.one.get_inst_coverage(covered, total);
    if (covered != 1) $fatal(1, "1 3 did not match one");
    ignored = o.ones.get_inst_coverage(covered, total);
    if (covered != 1 || total != 1)
      $fatal(1, "ones covered %0d of %0d, expected 1 of 1", covered, total);
    ignored = o.never.get_inst_coverage(covered, total);
    if (total != 0) $fatal(1, "never has %0d bins, expected 0", total);
    ignored = o.after_other.get_inst_coverage(covered, total);
    if (covered != 1) $fatal(1, "1 2 did not match after_other");
    ignored = o.ignored.get_inst_coverage(covered, total);
    if (covered != 1 || total != 1)
      $fatal(1, "ignored covered %0d of %0d, expected 1 of 1", covered, total);
    ignored = o.on_1.get_inst_coverage(covered, total);
    if (total != 0) $fatal(1, "on_1 of lone has %0d bins, expected 0", total);

    p = 1; n.sample();
    p = 2; n.sample();
    p = 6; n.sample();
    p = 6; n.sample();
    ignored = n.three.get_inst_coverage(covered, total);
    if (covered != 1) $fatal(1, "1 2 6 6 did not match three times");
    ignored = n.four.get_inst_coverage(covered, total);
    if (covered != 0) $fatal(1, "1 2 6 6 matched more than three times");

    ignored = c.on_2.get_inst_coverage(covered, total);
    if (total != 1) $fatal(1, "on_2 has %0d bins, expected 1", total);
    ignored = c.on_6.get_inst_coverage(covered, total);
    if (total != 1) $fatal(1, "on_6 has %0d bins, expected 1", total);
    ignored = c.on_1.get_inst_coverage(covered, total);
    if (total != 0) $fatal(1, "on_1 has %0d bins, expected 0", total);
    $display("All checks passed");
  end
endmodule
