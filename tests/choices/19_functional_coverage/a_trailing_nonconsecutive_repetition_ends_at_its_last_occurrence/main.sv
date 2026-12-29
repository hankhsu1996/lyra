// A nonconsecutive repetition is like a goto repetition except for when "the
// transition following" it may occur (LRM 19.5.2). Whether one that nothing
// follows matches again at each later value the standard does not say outright.
// Lyra has it match where a goto repetition does, at the occurrence that
// completes it. This case holds Lyra to that.
module Top;
  bit [2:0] p;

  covergroup cg;
    option.per_instance = 1;
    once: coverpoint p { bins b = (1 => 3[=1]); }
    twice: coverpoint p {
      option.at_least = 2;
      bins b = (1 => 3[=1]);
    }
    then_absent: coverpoint p {
      option.at_least = 2;
      bins b = (1 => 3[=1] => 6[*0:1]);
    }
  endgroup

  int values[] = '{1, 3, 2, 2};

  initial begin
    static cg g = new;
    int covered, total;
    real ignored;
    foreach (values[i]) begin
      p = values[i];
      g.sample();
    end
    ignored = g.once.get_inst_coverage(covered, total);
    if (covered != 1) $fatal(1, "1 3 2 2 did not match");
    ignored = g.twice.get_inst_coverage(covered, total);
    if (covered != 0) $fatal(1, "1 3 2 2 matched more than once");
    ignored = g.then_absent.get_inst_coverage(covered, total);
    if (covered != 0) $fatal(1, "1 3 2 2 matched again where the last step is absent");
    $display("All checks passed");
  end
endmodule
