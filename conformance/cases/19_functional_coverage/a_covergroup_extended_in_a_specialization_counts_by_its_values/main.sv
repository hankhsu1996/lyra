// A class extending a specialization of another (LRM 8.25) may extend the
// covergroup that one embeds, which keeps every coverpoint of it and adds its
// own (LRM 19.4.1). The bins of each are given by the values of its own class's
// parameters, so an object counts its inherited coverpoints by what the
// specialization it extends was given and the added one by what its own was.
// An instance's coverage is the average over its coverpoints of the part of
// their bins hit (LRM 19.11).

package lib;
  class Root #(int LIMIT = 2);
    bit [3:0] v;
    covergroup cg with function sample(int extra);
      option.per_instance = 1;
      range: coverpoint v {
        bins low = {[0:LIMIT]};
        bins high = {[LIMIT+1:15]};
      }
      at_limit: coverpoint extra { bins hit = {LIMIT}; }
    endgroup
    function new();
      cg = new;
    endfunction
    function void observe(int extra);
      cg.sample(extra);
    endfunction
  endclass

  class Leaf #(int LIMIT = 2, int MARK = 5) extends Root #(LIMIT);
    covergroup extends cg;
      marked: coverpoint v {
        bins mark = {MARK};
        bins zero = {0};
      }
    endgroup
  endclass
endpackage

module Top;
  import lib::*;

  real root, near_mark, other_limit, other_mark;

  function automatic bit near(real got, real expected);
    return got > expected - 0.01 && got < expected + 0.01;
  endfunction

  initial begin
    automatic Root #(3) r3 = new;
    automatic Leaf #(3, 4) l34 = new;
    automatic Leaf #(7, 9) l79 = new;
    automatic Leaf #(3, 9) l39 = new;

    r3.v = 1;
    r3.observe(3);
    l34.v = 4;
    l34.observe(3);
    l79.v = 9;
    l79.observe(3);
    l39.v = 4;
    l39.observe(3);

    root = r3.cg.get_inst_coverage();
    near_mark = l34.cg.get_inst_coverage();
    other_limit = l79.cg.get_inst_coverage();
    other_mark = l39.cg.get_inst_coverage();
  end

  final begin
    // One of two bins and the only bin.
    if (!near(root, 75.0))
      $fatal(1, "the extended covergroup's own object covered %f, expected 75", root);
    // One of two, the only one, and one of two.
    if (!near(near_mark, 200.0 / 3.0))
      $fatal(1, "limit 3 and mark 4 covered %f, expected 66.67", near_mark);
    // One of two, none, and one of two.
    if (!near(other_limit, 100.0 / 3.0))
      $fatal(1, "limit 7 and mark 9 covered %f, expected 33.33", other_limit);
    // One of two, the only one, and none.
    if (!near(other_mark, 50.0))
      $fatal(1, "limit 3 and mark 9 covered %f, expected 50", other_mark);
    $display("All checks passed");
  end
endmodule
