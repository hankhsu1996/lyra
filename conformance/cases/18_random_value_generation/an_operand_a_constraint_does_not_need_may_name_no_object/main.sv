// A value a constraint reads before anything is solved is evaluated only where
// the constraint needs it, so one reaching a member through a handle that is
// null is no evaluation error where nothing it stands in needs it, wherever in
// the expression that is (LRM 18.5.12). A false operand decides `&&` and a
// true one `||`, whatever the other operand gives, an evaluation error
// included (LRM 18.5.12): so the operation has its value though the other
// operand has none, on either side. A conditional operator evaluates only the
// operand its condition selects (LRM 11.4.11), and a condition of `&&&` only
// where those before it are true (LRM 12.6.2). Each holds where the operation
// is a function's argument as much as where it is the constraint itself, and
// in a soft constraint as in a hard one, which then holds of the operand
// evaluated. A hard constraint that is a conjunction with a false operand is
// false, which fails the call with no error (LRM 18.6.3). A random variable a
// function's argument is written with is chosen before the call wherever in
// the argument it stands, an operand of an operator reading through a handle
// included (LRM 18.5.11).
module Top;
  class Item;
    int v;
  endclass

  function automatic int twice(int value);
    return 2 * value;
  endfunction

  class Operands;
    Item g;
    rand int left_false;
    rand int right_false;
    rand int right_true;
    rand int unselected;
    rand int sequenced;
    constraint c {
      left_false == twice(0 && g.v == 1);
      right_false == twice(g.v == 1 && 0);
      right_true == twice(g.v == 1 || 1);
      unselected == (0 ? g.v : 7);
      sequenced == (g != null &&& g.v == 1 ? 5 : 7);
    }
  endclass

  class Handed;
    Item h = new;
    rand int y;
    rand int x;
    rand int wrapped;
    constraint c {
      y == 5;
      x == twice(h.v == 0 ? y : 0);
      wrapped == twice((h.v == 0 ? y : 0) + 1);
    }
  endclass

  class LeftFalse;
    Item g;
    rand int x;
    constraint c { g != null && g.v == x; }
  endclass

  class RightFalse;
    Item g;
    rand int x;
    constraint c { g.v == x && g != null; }
  endclass

  class Rows;
    rand bit [3:0] x;
    rand bit [3:0] a[4];
  endclass

  class Soft;
    rand Rows h;
    Item g;
    rand bit [3:0] y;
    rand bit [3:0] z;
    rand bit [3:0] a[4];
    bit pick = 0;
    constraint c {
      soft (pick ? h.x : y) == 3;
      soft (pick ? a[g.v] : z) == 4;
    }
  endclass

  initial begin
    Operands o;
    Handed hd;
    LeftFalse lf;
    RightFalse rf;
    Soft s;
    int answered;

    o = new;
    answered = o.randomize();
    if (answered !== 1) $fatal(1, "randomize answered %0d", answered);
    if (o.left_false !== 0) $fatal(1, "a false left operand: %0d", o.left_false);
    if (o.right_false !== 0) $fatal(1, "a false right operand: %0d", o.right_false);
    if (o.right_true !== 2) $fatal(1, "a true right operand: %0d", o.right_true);
    if (o.unselected !== 7) $fatal(1, "an operand not selected: %0d", o.unselected);
    if (o.sequenced !== 7) $fatal(1, "a condition after a false one: %0d", o.sequenced);

    hd = new;
    answered = hd.randomize();
    if (answered !== 1) $fatal(1, "a handed variable: randomize answered %0d", answered);
    if (hd.x !== 10) $fatal(1, "a handed variable: x is %0d", hd.x);
    if (hd.wrapped !== 12) $fatal(1, "a handed variable: wrapped is %0d", hd.wrapped);

    lf = new;
    lf.x = 3;
    answered = lf.randomize();
    if (answered !== 0) $fatal(1, "a false left conjunct: randomize answered %0d", answered);
    if (lf.x !== 3) $fatal(1, "a false left conjunct: x is %0d", lf.x);

    rf = new;
    rf.x = 3;
    answered = rf.randomize();
    if (answered !== 0) $fatal(1, "a false right conjunct: randomize answered %0d", answered);
    if (rf.x !== 3) $fatal(1, "a false right conjunct: x is %0d", rf.x);

    s = new;
    answered = s.randomize();
    if (answered !== 1) $fatal(1, "a soft constraint: randomize answered %0d", answered);
    if (s.y !== 3) $fatal(1, "a soft constraint's operand not selected: y is %0d", s.y);
    if (s.z !== 4) $fatal(1, "a soft constraint's index not evaluated: z is %0d", s.z);

    $display("All checks passed");
  end
endmodule
