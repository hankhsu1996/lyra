// @reports: error
//
// A guard whose subexpressions combine to an evaluation error by Figure 18-3
// -- here a member reached through a null handle, which no false operand of
// `&&` or true operand of `||` masks -- generates an error and fails the call
// (LRM 18.5.12, Example 1, case 2), so the call answers 0 and leaves every
// variable as it was (LRM 18.6.3), and the run goes on.
module Top;
  class D;
    int x;
  endclass

  class C;
    rand int x, y;
    D a, b;
    constraint c1 { (x < y || a.x > b.x || a.x == 5) -> x + y == 10; }
  endclass

  initial begin
    C c;
    int answered;
    c = new;
    c.x = 3;
    c.y = 4;
    $display("Ready for the report");
    answered = c.randomize();
    if (answered !== 0) $fatal(1, "randomize answered %0d", answered);
    if (c.x !== 3 || c.y !== 4) $fatal(1, "x and y became %0d and %0d", c.x, c.y);
    $display("All checks passed");
  end
endmodule
