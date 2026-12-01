// A covergroup a module or an interface declares may be made by another
// module, through a hierarchical name (LRM 23.6) or a type named through an
// interface port (LRM 6.18, 25.10), and still reads the instance declaring it
// (LRM 6.22): what it samples is that instance's variable, not one of the
// module making it.
module Leaf;
  int seen = 2;
  covergroup made_elsewhere;
    coverpoint seen { bins two = {2}; bins three = {3}; }
  endgroup
  made_elsewhere m;
endmodule

interface Bus;
  int seen = 3;
  covergroup bus_cg;
    coverpoint seen { bins two = {2}; bins three = {3}; }
  endgroup
endinterface

module Maker (Bus b);
  typedef b.bus_cg made_t;
  real made_cov = -1;

  initial begin
    made_t mine;
    mine = new;
    #1 mine.sample();
    made_cov = mine.get_inst_coverage();
  end
endmodule

module Top;
  Leaf leaf ();
  Bus bus ();
  Maker maker (bus);
  int seen = 0;

  initial begin
    leaf.m = new;
    leaf.m.sample();
  end

  final begin
    // The module's covergroup read its own `seen`, 2, and the interface's its
    // own, 3: one of two bins each.
    if (leaf.m.get_inst_coverage() != 50.0)
      $fatal(1, "the covergroup made by another module covered %0f, expected 50",
             leaf.m.get_inst_coverage());
    if (maker.made_cov != 50.0)
      $fatal(1, "the covergroup made through a port covered %0f, expected 50",
             maker.made_cov);
    $display("All checks passed");
  end
endmodule
