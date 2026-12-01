// A class extending one that embeds a covergroup may extend the covergroup
// too. The derived covergroup's instance replaces the base's, so the base's
// `new` makes it and every reference to the name, in either class, reaches it;
// a coverpoint it declares again stops the base's from counting, one it adds
// counts beside the base's, and an option it sets overrides the base's. The
// base and the derived covergroup are separate types (LRM 19.4.1). A class
// declared in a generate block may extend one the module declares, and so may
// a class another module declares, naming it through a type parameter (LRM
// 6.20.3), and a class of a third module may extend that one in turn; each
// covergroup then reads the scope its own class was written in (LRM 6.22,
// 23.9): the base's the module's, and an extension's the block or the module
// declaring its class.
module ExtendsAgain #(type T = int);
  int there = 4;

  class ReaderFarther extends T;
    covergroup extends cg;
      pf: coverpoint there { bins four = {4}; }
    endgroup

    function new();
      super.new();
    endfunction
  endclass

  function automatic void sample_one(output real pe, output real pf);
    ReaderFarther r = new;
    r.cg.sample();
    pe = r.cg.pe.get_inst_coverage();
    pf = r.cg.pf.get_inst_coverage();
  endfunction
endmodule

module ExtendsReader #(type T = int);
  int here = 7;

  class ReaderElsewhere extends T;
    covergroup extends cg;
      pe: coverpoint here { bins seven = {7}; }
    endgroup

    function new();
      super.new();
    endfunction
  endclass

  ExtendsAgain #(.T(ReaderElsewhere)) farther ();

  function automatic void sample_one(output real po, output real pe);
    ReaderElsewhere r = new;
    r.cg.sample();
    po = r.cg.po.get_inst_coverage();
    pe = r.cg.pe.get_inst_coverage();
  endfunction
endmodule

module Top;
  class Base;
    int a, b;

    covergroup first;
      coverpoint a { bins one = {1}; }
    endgroup

    covergroup cg;
      option.weight = 10;
      pa: coverpoint a { bins lo = {[0:1]}; bins hi = {[2:3]}; }
      pb: coverpoint b { bins b[] = {[0:1]}; }
    endgroup

    function new();
      first = new;
      cg = new;
    endfunction

    function void tick(int to_a, int to_b);
      a = to_a;
      b = to_b;
      cg.sample();
    endfunction
  endclass

  class Derived extends Base;
    int c;

    covergroup extends cg;
      option.weight = 2;
      pa: coverpoint a { bins zero = {0}; bins one = {1}; }
      pc: coverpoint c { bins c[] = {[0:3]}; }
    endgroup

    function new();
      super.new();
    endfunction
  endclass

  int outer = 1;

  class Reader;
    covergroup cg;
      po: coverpoint outer { bins one = {1}; bins two = {2}; }
    endgroup

    function new();
      cg = new;
    endfunction
  endclass

  real inst_cov = -1, pa_cov = -1, pb_cov = -1, pc_cov = -1;
  real derived_type_cov = -1, base_type_cov = -1;
  real po_cov = -1, pi_cov = -1, block_type_cov = -1;
  real po_elsewhere_cov = -1, pe_cov = -1, pe_farther_cov = -1, pf_cov = -1;
  int weight = -1;
  bit first_made = 0;

  ExtendsReader #(.T(Reader)) elsewhere ();

  initial #1 elsewhere.sample_one(po_elsewhere_cov, pe_cov);
  initial #1 elsewhere.farther.sample_one(pe_farther_cov, pf_cov);

  for (genvar i = 0; i < 1; i++) begin : g
    int inner = 5;

    class ReaderInBlock extends Reader;
      covergroup extends cg;
        pi: coverpoint inner { bins five = {5}; }
      endgroup

      function new();
        super.new();
      endfunction
    endclass

    initial begin
      ReaderInBlock r;
      #1 r = new;
      r.cg.sample();
      po_cov = r.cg.po.get_inst_coverage();
      pi_cov = r.cg.pi.get_inst_coverage();
      block_type_cov = r.cg.get_coverage();
    end
  end

  initial begin
    static Derived d = new;
    static Base plain = new;
    // The base's method samples the derived instance its `new` made.
    d.c = 0; d.tick(0, 0);
    d.c = 1; d.tick(0, 1);
    plain.tick(3, 0);
    inst_cov = d.cg.get_inst_coverage();
    pa_cov = d.cg.pa.get_inst_coverage();
    pb_cov = d.cg.pb.get_inst_coverage();
    pc_cov = d.cg.pc.get_inst_coverage();
    weight = d.cg.option.weight;
    derived_type_cov = d.cg.get_coverage();
    base_type_cov = plain.cg.get_coverage();
    first_made = d.first != null;
  end

  function automatic bit near(real got, real want);
    return got - want < 0.01 && want - got < 0.01;
  endfunction

  final begin
    // The derived `pa` saw 0 and never 1; `pb` saw 0 and 1; `pc` saw 0 and 1
    // of four; the base's `pa` no longer counts.
    if (!near(pa_cov, 50.0)) $fatal(1, "pa's coverage was %0f, expected 50", pa_cov);
    if (!near(pb_cov, 100.0)) $fatal(1, "pb's coverage was %0f, expected 100", pb_cov);
    if (!near(pc_cov, 50.0)) $fatal(1, "pc's coverage was %0f, expected 50", pc_cov);
    if (!near(inst_cov, 200.0 / 3.0))
      $fatal(1, "the instance's coverage was %0f, expected 66.67", inst_cov);
    if (weight != 2) $fatal(1, "the weight was %0d, expected the derived 2", weight);
    // Only the derived instance is of the derived type, and only the plain
    // object's of the base type: `pa` saw 3 (one of two bins), `pb` saw 0.
    if (!near(derived_type_cov, 200.0 / 3.0))
      $fatal(1, "the derived type's coverage was %0f, expected 66.67", derived_type_cov);
    if (!near(base_type_cov, 50.0))
      $fatal(1, "the base type's coverage was %0f, expected 50", base_type_cov);
    if (!first_made) $fatal(1, "the covergroup nothing extends was not made");
    // The base's `po` read the module's 1, one of its two bins; the block's
    // `pi` read the block's 5.
    if (!near(po_cov, 50.0)) $fatal(1, "po's coverage was %0f, expected 50", po_cov);
    if (!near(pi_cov, 100.0)) $fatal(1, "pi's coverage was %0f, expected 100", pi_cov);
    if (!near(block_type_cov, 75.0))
      $fatal(1, "the block's type coverage was %0f, expected 75", block_type_cov);
    // In the other module's object, the base's `po` read this module's 1 and
    // the extension's `pe` read that module's 7.
    if (!near(po_elsewhere_cov, 50.0))
      $fatal(1, "po elsewhere's coverage was %0f, expected 50", po_elsewhere_cov);
    if (!near(pe_cov, 100.0)) $fatal(1, "pe's coverage was %0f, expected 100", pe_cov);
    // In the third module's object, the middle extension's `pe` still read the
    // middle module's 7 and its own `pf` read its module's 4.
    if (!near(pe_farther_cov, 100.0))
      $fatal(1, "pe farther's coverage was %0f, expected 100", pe_farther_cov);
    if (!near(pf_cov, 100.0)) $fatal(1, "pf's coverage was %0f, expected 100", pf_cov);
    $display("All checks passed");
  end
endmodule
