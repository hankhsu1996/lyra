// A constant function call has no effect on the initial values of the
// variables it uses, and "the variables are initialized as they would be for
// normal simulation" (LRM 13.4.3). Whether a static variable's own initializer
// runs for such a call the clause does not settle: normal simulation runs it
// once, before time zero, and a constant call runs while the design is
// elaborated. The front end runs none, warning that it skips it, so a static
// variable starts each constant call at its type's value. Lyra computes the
// same value its types are built from, so it reads the clause as the front end
// does, for a static variable of a package function and one a class's static
// method declares alike; an ordinary call still finds the initializer's value.
package P;
  function int FromFive(int x);
    static int acc = 5;
    acc = acc + x;
    return acc;
  endfunction

  class Counter;
    static function int FromSeven(int x);
      static int acc = 7;
      acc = acc + x;
      return acc;
    endfunction
  endclass
endpackage

module Leaf #(parameter int W = 1);
  localparam int S = P::FromFive(W);
  localparam int T = P::Counter::FromSeven(W);
  int s = S;
  int t = T;
endmodule

module Top;
  Leaf #(.W(1)) one ();
  Leaf #(.W(3)) three ();

  initial begin
    #1;
    if (one.s !== 1 || three.s !== 3)
      $fatal(1, "a package function's constant calls gave %0d and %0d, expected 1 and 3", one.s,
             three.s);
    if (one.t !== 1 || three.t !== 3)
      $fatal(1, "a static method's constant calls gave %0d and %0d, expected 1 and 3", one.t,
             three.t);
    if (P::FromFive(10) !== 15)
      $fatal(1, "an ordinary call did not start from the initializer");
    if (P::Counter::FromSeven(10) !== 17)
      $fatal(1, "an ordinary call of the method did not start from the initializer");
    $display("All checks passed");
  end
endmodule
