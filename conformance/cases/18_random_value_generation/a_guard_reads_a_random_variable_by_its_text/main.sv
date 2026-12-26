// @reports: error count=8
//
// A subexpression of a guard that includes a random variable cannot be
// evaluated before the call chooses, whatever its operators make of the
// variable's value (LRM 18.5.12: "Expression includes random variables and
// cannot be evaluated"). By Figure 18-3 it masks no evaluation error beside it
// under `&&` or `||`, so the call fails, answers 0 and leaves every variable as
// it was (LRM 18.6.3). A subexpression of state variables alone has its value
// and does mask the error.
module Top;
  class D;
    int a;
  endclass

  // Every value of `x` is below 256.
  class Comparison;
    rand bit [7:0] x;
    rand bit y;
    D d;
    constraint c { (x < 9'd256 || d.a == 1) -> y; }
  endclass

  // No bit of `x` passes the mask.
  class Mask;
    rand bit [7:0] x;
    rand bit y;
    D d;
    constraint c { ((x & 8'd0) == 8'd1 && d.a == 1) -> y; }
  endclass

  // The same of a variable that is one bit.
  class BitMask;
    rand bit x;
    rand bit y;
    bit clear = 0;
    D d;
    constraint c { (x & clear && d.a == 1) -> y; }
  endclass

  class SameOperands;
    rand bit [7:0] x;
    rand bit y;
    D d;
    constraint c { ((x ^ x) != 8'd0 && d.a == 1) -> y; }
  endclass

  class Negated;
    rand bit [7:0] x;
    rand bit y;
    D d;
    constraint c { (!(x >= 9'd256) || d.a == 1) -> y; }
  endclass

  class IfElse;
    rand bit [7:0] x;
    rand bit y;
    D d;
    constraint c {
      if (x < 9'd256 || d.a == 1) y == 1;
      else y == 0;
    }
  endclass

  class SoftConstraint;
    rand bit [7:0] x;
    rand bit y;
    D d;
    constraint c { (x < 9'd256 || d.a == 1) -> soft y == 1; }
  endclass

  class Weighed;
    rand bit [7:0] x;
    rand bit y;
    D d;
    constraint c { (x < 9'd256 || d.a == 1) -> y dist {1 := 1}; }
  endclass

  class StateMasks;
    rand bit [7:0] x;
    rand bit y;
    bit [7:0] state;
    D d;
    constraint c { (state < 9'd256 || d.a == 1) -> y; }
  endclass

  int answered;

  initial begin
    Comparison comparison;
    Mask mask;
    BitMask bit_mask;
    SameOperands same_operands;
    Negated negated;
    IfElse if_else;
    SoftConstraint soft_constraint;
    Weighed weighed;
    StateMasks state_masks;

    $display("Ready for the report");
    comparison = new;
    comparison.x = 77;
    answered = comparison.randomize();
    if (answered !== 0) $fatal(1, "comparison answered %0d", answered);
    if (comparison.x !== 77) $fatal(1, "comparison left x at %0d", comparison.x);

    mask = new;
    answered = mask.randomize();
    if (answered !== 0) $fatal(1, "mask answered %0d", answered);

    bit_mask = new;
    answered = bit_mask.randomize();
    if (answered !== 0) $fatal(1, "bit mask answered %0d", answered);

    same_operands = new;
    answered = same_operands.randomize();
    if (answered !== 0) $fatal(1, "same operands answered %0d", answered);

    negated = new;
    answered = negated.randomize();
    if (answered !== 0) $fatal(1, "negated answered %0d", answered);

    if_else = new;
    answered = if_else.randomize();
    if (answered !== 0) $fatal(1, "if-else answered %0d", answered);

    soft_constraint = new;
    answered = soft_constraint.randomize();
    if (answered !== 0) $fatal(1, "soft answered %0d", answered);

    weighed = new;
    answered = weighed.randomize();
    if (answered !== 0) $fatal(1, "dist answered %0d", answered);

    state_masks = new;
    answered = state_masks.randomize();
    if (answered !== 1) $fatal(1, "state answered %0d", answered);
    if (state_masks.y !== 1) $fatal(1, "state gave y %0d", state_masks.y);

    $display("All checks passed");
  end
endmodule
