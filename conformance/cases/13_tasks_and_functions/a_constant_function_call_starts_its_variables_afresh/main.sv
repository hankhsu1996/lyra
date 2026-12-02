// A constant function call has no effect on the initial values of the
// variables it uses, at simulation or among its calls while the design is
// elaborated (LRM 13.4.3). A function a package or a design element declares
// without the automatic keyword is static, its locals and formals each one
// variable every ordinary call shares (LRM 13.3.2, 13.4.2), and a static
// variable a class's static method declares is one the class keeps for every
// call (LRM 6.21). So a constant call of any of them reads none of what
// another constant call wrote, and a process calling the function finds its
// variables as they were before any constant call, its own calls then keeping
// what they wrote. A local parameter the function declares is no variable but a
// constant of the instance (LRM 6.20.4), so a constant call reads the value the
// instance settled it to.
package P;
  function int Accumulate(int x);
    int acc;
    acc = acc + x;
    return acc;
  endfunction

  class Counter;
    static function int Accumulate(int x);
      static int acc;
      acc = acc + x;
      return acc;
    endfunction
  endclass
endpackage

module Leaf #(parameter int W = 1);
  function int Local(int x);
    int acc;
    acc = acc + x;
    return acc;
  endfunction

  function automatic int Scaled(int x);
    localparam int K = W * 2;
    return x * K;
  endfunction

  localparam int Q = P::Accumulate(W);
  localparam int R = Local(W);
  localparam int S = P::Counter::Accumulate(W);
  localparam int U = Scaled(W);

  // What the instance itself computed for each, which a name from outside
  // reaching the local parameter would not show.
  int q = -1;
  int r = -1;
  int s = -1;
  int u = -1;
  int formal_before = -1;
  int first = -1;
  int second = -1;

  initial begin
    q = Q;
    r = R;
    s = S;
    u = U;
    formal_before = Local.x;
    first = Local(10);
    second = Local(10);
  end
endmodule

module Top;
  Leaf #(.W(1)) one ();
  Leaf #(.W(3)) three ();

  int package_first = -1;
  int package_second = -1;
  int method_first = -1;

  initial begin
    #1;
    package_first = P::Accumulate(10);
    package_second = P::Accumulate(10);
    method_first = P::Counter::Accumulate(10);
    if (one.q !== 1 || three.q !== 3)
      $fatal(1, "a package function's constant calls gave %0d and %0d, expected 1 and 3", one.q,
             three.q);
    if (one.r !== 1 || three.r !== 3)
      $fatal(1, "a module function's constant calls gave %0d and %0d, expected 1 and 3", one.r,
             three.r);
    if (one.s !== 1 || three.s !== 3)
      $fatal(1, "a static method's constant calls gave %0d and %0d, expected 1 and 3", one.s,
             three.s);
    if (one.u !== 2 || three.u !== 18)
      $fatal(1, "a local parameter of the function gave %0d and %0d, expected 2 and 18", one.u,
             three.u);
    if (three.formal_before !== 0)
      $fatal(1, "a static formal held %0d before any ordinary call, expected 0",
             three.formal_before);
    if (three.first !== 10 || three.second !== 20)
      $fatal(1, "a module function's ordinary calls gave %0d and %0d, expected 10 and 20",
             three.first, three.second);
    if (package_first !== 10 || package_second !== 20)
      $fatal(1, "a package function's ordinary calls gave %0d and %0d, expected 10 and 20",
             package_first, package_second);
    if (method_first !== 10)
      $fatal(1, "a static method's first ordinary call gave %0d, expected 10", method_first);
    $display("All checks passed");
  end
endmodule
