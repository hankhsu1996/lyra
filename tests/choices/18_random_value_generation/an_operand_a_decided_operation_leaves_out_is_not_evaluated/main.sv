// @reports: error
//
// A function a constraint calls runs an unspecified number of times (LRM
// 18.5.11). Lyra does not evaluate an operand of `&&`, `||`, `->` or `?:` that
// the operand before it decides the operation without, where the description
// holds that operand as the constraint is stated, though the operation also
// reads a random variable: a function there does not run, so one that would
// fail where the operation was meant to keep it from running does not fail the
// run. Nor does it evaluate either operand of `?:` whose condition cannot be
// evaluated, which selects neither; the call fails with the condition's error.
module Top;
  class Item;
    Item next;
    int v = 6;
    function int deep();
      return next.v;
    endfunction
  endclass

  class Operands;
    Item g = new;
    bit pick = 0;
    rand int y;
    rand int selected;
    rand int conjoined;
    rand int argument;
    constraint c {
      y == 4;
      selected == (pick ? g.deep() : y);
      (pick && g.deep() == y) -> conjoined == 1;
      !(pick && g.deep() == y) -> conjoined == 2;
      (!pick || g.deep() == y) -> argument == twice(pick && g.deep() == y);
    }
    function int twice(int a);
      return 2 * a;
    endfunction
  endclass

  class NoCondition;
    Item g;
    int runs = 0;
    rand int x;
    rand int y;
    constraint c { x == (g.v == 6 ? counted() : y); }
    function int counted();
      runs++;
      return 1;
    endfunction
  endclass

  initial begin
    Operands o;
    NoCondition n;
    int answered;
    o = new;
    answered = o.randomize();
    if (answered !== 1) $fatal(1, "randomize answered %0d", answered);
    if (o.selected !== 4) $fatal(1, "selected is %0d", o.selected);
    if (o.conjoined !== 2) $fatal(1, "conjoined is %0d", o.conjoined);
    if (o.argument !== 0) $fatal(1, "argument is %0d", o.argument);

    $display("Ready for the report");
    n = new;
    answered = n.randomize();
    if (answered !== 0) $fatal(1, "with no condition randomize answered %0d", answered);
    if (n.runs !== 0) $fatal(1, "with no condition the function ran %0d times", n.runs);
    $display("All checks passed");
  end
endmodule
