// A cross bin given by a set expression holds the bin tuples of which enough
// value tuples stand in the set (LRM 19.6.1.4): one, unless `matches` asks for
// another number. The set is a queue of the cross's own tuple type, whose
// members are the crossed items in order (LRM 19.6.1.3), each cross of a
// covergroup having a type of its own.
module Top;
  int a;
  logic [7:0] b;
  bit [1:0] c;

  covergroup cg;
    pa: coverpoint a { bins x[] = {[0 : 10]}; }
    pb: coverpoint b { bins y[] = {[0 : 20]}; }
    pc: coverpoint c { bins low = {0, 1}; bins high = {2, 3}; }
    pairs: cross pa, pb {
      option.cross_retain_auto_bins = 0;
      bins one = '{'{1, 2}, '{3, 4}, '{5, 6}};
    }
    triples: cross pa, pb, pc {
      option.cross_retain_auto_bins = 0;
      bins one = '{'{1, 2, 0}, '{3, 4, 3}};
    }
    // <x[1], low> has two of the tuples and <x[3], high> has one.
    enough: cross pa, pc {
      option.cross_retain_auto_bins = 0;
      bins two = '{'{1, 0}, '{1, 1}, '{3, 2}} matches 2;
    }
  endgroup

  real pairs[3] = '{default: -1.0};
  real triples[3] = '{default: -1.0};
  real enough[3] = '{default: -1.0};

  // What each cross covers of itself where the three items hold these values.
  task automatic sample_once(int i, int va, logic [7:0] vb, bit [1:0] vc);
    cg g = new;
    a = va;
    b = vb;
    c = vc;
    g.sample();
    pairs[i] = g.pairs.get_inst_coverage();
    triples[i] = g.triples.get_inst_coverage();
    enough[i] = g.enough.get_inst_coverage();
  endtask

  initial begin
    // The high bin holds 2 and 3, so the second is in <x[3], y[4], high>.
    sample_once(0, 1, 3, 1);
    sample_once(1, 3, 4, 2);
    sample_once(2, 4, 3, 0);
  end

  final begin
    if (pairs[0] != 0 || pairs[1] != 100 || pairs[2] != 0)
      $fatal(1, "the pairs covered %0f, %0f and %0f, expected 0, 100 and 0",
             pairs[0], pairs[1], pairs[2]);
    if (triples[0] != 0 || triples[1] != 100 || triples[2] != 0)
      $fatal(1, "the triples covered %0f, %0f and %0f, expected 0, 100 and 0",
             triples[0], triples[1], triples[2]);
    if (enough[0] != 100 || enough[1] != 0 || enough[2] != 0)
      $fatal(1, "two tuples covered %0f, %0f and %0f, expected 100, 0 and 0",
             enough[0], enough[1], enough[2]);
    $display("All checks passed");
  end
endmodule
