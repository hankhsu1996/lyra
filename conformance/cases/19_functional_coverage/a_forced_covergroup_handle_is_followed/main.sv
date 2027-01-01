// A covergroup type is no unpacked aggregate, so a variable of one is singular
// (LRM 6.4) and a `force` may decide which instance it names until its `release` (LRM 10.6.2),
// and what is assigned from it in the same module, from the same input its own
// driver reads, follows the instance it then names (LRM 10.3.2, 9.2.2.2.1).
module Work;
  logic pick = 0;
  logic [1:0] value = 0;
  covergroup Seen;
    coverpoint value;
  endgroup
  Seen first = new, second = new;
  Seen chosen, follows;
  assign chosen = pick ? first : second;
  always_comb follows = pick ? chosen : second;
endmodule

module Top;
  Work w ();

  initial begin
    #1 if (w.follows != w.second) $fatal(1, "driven low");
    w.pick = 1;
    #1 if (w.follows != w.first) $fatal(1, "driven high");
    force w.chosen = w.second;
    #1 if (w.follows != w.second) $fatal(1, "forced");
    release w.chosen;
    #1 if (w.follows != w.first) $fatal(1, "released");
    $display("All checks passed");
  end
endmodule
