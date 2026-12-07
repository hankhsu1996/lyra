// @reports: error
//
// A soft constraint's expression is evaluated before anything is solved, as a
// hard one's is, so one reaching a member through a handle that is null is an
// evaluation error rather than a preference the answer may set aside: an error
// is generated and randomize() fails (LRM 18.5.12, 18.5.13), so the call
// answers 0, leaves every variable as it was (LRM 18.6.3), and the run goes
// on.
module Top;
  class Item;
    rand bit [3:0] x;
  endclass

  class Preferred;
    rand Item h;
    rand bit [3:0] y;
    constraint c { soft h.x == 3; y == 1; }
  endclass

  initial begin
    Preferred p;
    int answered;
    p = new;
    p.y = 9;
    $display("Ready for the report");
    answered = p.randomize();
    if (answered !== 0) $fatal(1, "randomize answered %0d", answered);
    if (p.y !== 9) $fatal(1, "y became %0d", p.y);
    $display("All checks passed");
  end
endmodule
