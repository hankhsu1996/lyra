// A constraint may read an interface through a virtual interface (LRM 25.9),
// and which one it reads through may be a random variable's to decide. The
// member read is then the one of the interface the answer picks (LRM 18.4),
// whatever the variable held before the call, and so is a member of an
// interface instantiated inside it, a name its modport gives an expression (LRM
// 25.5.4), and what a function of the interface returns, the variable being
// chosen before the function is called (LRM 18.5.11). A constraint is
// bidirectional (LRM 18.5), so what a member holds decides the variable as much
// as the variable decides which is read, and a call fails only where no
// interface holds what is asked for. A read through a virtual interface that
// holds null is no error where the condition it stands under is false (LRM
// 18.5.12).
interface Inner;
  int v;
endinterface

interface Outer;
  int v;
  int row[2];
  struct packed {
    logic [3:0] high;
    logic [3:0] low;
  } parts;
  Inner inner ();
  int spare[2] = '{-1, -2};
  modport view(input .next(v + 1), input .rows(v > 0 ? row : spare));

  function automatic int Twice();
    return 2 * v;
  endfunction
endinterface

module Top;
  class Picks;
    virtual Outer vi[2];
    virtual Outer.view views[2];
    virtual Outer.view none;
    rand bit i;
    rand int member, element, nested, computed, called;
    rand int computed_element, listed;

    constraint c {
      i == 1;
      member == vi[i].v;
      element == vi[i].row[i];
      nested == vi[i].inner.v;
      computed == views[i].next;
      called == vi[i].Twice();
      computed_element == views[i].rows[i];
      listed inside {views[i].rows};
      none != null -> computed == none.next;
    }
  endclass

  // One interface of the four holds what each block asks for.
  class Picked;
    virtual Outer vi[4];
    virtual Outer.view views[4];
    rand bit [1:0] by_member, by_element, by_part, by_nested, by_view;

    constraint c {
      vi[by_member].v == 7;
      vi[by_element].row[1] == 31;
      vi[by_part].parts.low == 4'h9;
      vi[by_nested].inner.v == 18;
      views[by_view].next == 7;
    }
  endclass

  Outer outer[4] ();

  int failed = -1;
  int wrong = -1;
  int unpicked = -1;
  logic [9:0] picked = 'x;

  for (genvar g = 0; g < 4; g++) begin : each
    initial begin
      outer[g].v = 5 + g;
      outer[g].row = '{10 * g, 10 * g + 1};
      outer[g].parts = {4'h9, 4'(g + 7)};
      outer[g].inner.v = 15 + g;
    end
  end

  initial begin
    Picks p;
    Picked q;
    #1;
    p = new;
    p.vi[0] = outer[0];
    p.vi[1] = outer[1];
    p.views[0] = outer[0];
    p.views[1] = outer[1];
    failed = 0;
    wrong = 0;
    repeat (8) begin
      p.i = 0;
      if (p.randomize() !== 1) failed++;
      else if (p.member !== 6 || p.element !== 11 || p.nested !== 16) wrong++;
      else if (p.computed !== 7 || p.called !== 12) wrong++;
      else if (p.computed_element !== 11 || !(p.listed inside {10, 11})) wrong++;
    end

    q = new;
    q.vi = '{outer[0], outer[1], outer[2], outer[3]};
    q.views = '{outer[0], outer[1], outer[2], outer[3]};
    unpicked = 0;
    repeat (16) if (q.randomize() !== 1) unpicked++;
    picked = {q.by_member, q.by_element, q.by_part, q.by_nested, q.by_view};
  end

  final begin
    if (failed !== 0) $fatal(1, "%0d calls of 8 failed", failed);
    if (wrong !== 0)
      $fatal(1, "%0d calls of 8 read an interface the answer did not pick", wrong);
    if (unpicked !== 0)
      $fatal(1, "%0d calls of 16 failed where one interface answers each", unpicked);
    if (picked !== {2'd2, 2'd3, 2'd2, 2'd3, 2'd1})
      $fatal(1, "the interfaces picked were %b, expected 1011101101", picked);
    $display("All checks passed");
  end
endmodule
