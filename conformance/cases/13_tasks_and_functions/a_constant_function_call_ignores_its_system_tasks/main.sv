// A function called where a constant expression is required is a constant
// function call, evaluated as the design is elaborated, and every system task
// call within it is ignored (LRM 13.4.3): a task writing into a variable, as
// `$sformat` and the task form of `$cast` do (LRM 21.3.3, 6.24.2), leaves the
// variable as it was, and `$assertoff` turns off no assertion (LRM 20.11). So
// does every constant function call the function makes in turn, one within a
// `with` clause of an array method included (LRM 7.12). Each function
// here answers its argument where its task was ignored, and its negation where
// the task wrote.
//
// The positions requiring a constant are a local parameter, a parameter's
// default, the value an instantiation gives a parameter, a generate `if`'s
// condition, a generate `case`'s expression and item, a generate loop's
// initialization, condition and step, a local parameter declared in a generate
// block or in a procedural block, and how many ticks `$past` reaches back (LRM
// 6.20, 23.10, 27.4, 27.5, 16.9.3). The function may be declared by the design
// element calling it, static or automatic, by an interface for its own use, by
// a package, by the compilation-unit scope, or as a static method of a class,
// parameterized or not (LRM 13.4.3).
//
// The same function called as a process runs is an ordinary call, whose task
// acts.
function automatic int UnitKept(int x);
  string s = "kept";
  $sformat(s, "%0d", x);
  return s == "kept" ? x : -x;
endfunction

package P;
  typedef enum int {
    kOne = 1,
    kTwo = 2,
    kThree = 3
  } count_t;

  function automatic int Kept(int x);
    string s = "kept";
    $sformat(s, "%0d", x);
    return s == "kept" ? x : -x;
  endfunction

  class Caster;
    static function int Kept(int x);
      count_t c;
      c = kOne;
      $cast(c, x);
      return c == kOne ? x : -x;
    endfunction
  endclass

  class Scaled #(int K = 1);
    static function int Kept(int x);
      string s = "kept";
      $sformat(s, "%0d", x * K);
      return s == "kept" ? x : -x;
    endfunction
  endclass
endpackage

interface Bus;
  function automatic int Kept(int x);
    string s = "kept";
    $sformat(s, "%0d", x);
    return s == "kept" ? x : -x;
  endfunction

  localparam int L = Kept(7);
  int l = L;
endinterface

module Leaf #(
    parameter int W = P::Kept(2),
    parameter int D = P::Caster::Kept(W)
);
  // A design element's function is static unless declared automatic.
  function int StaticKept(int x);
    string s;
    s = "kept";
    $sformat(s, "%0d", x);
    return s == "kept" ? x : -x;
  endfunction

  function automatic int Kept(int x);
    string s = "kept";
    $sformat(s, "%0d", x);
    return s == "kept" ? x : -x;
  endfunction

  function automatic int Nested(int x);
    return Kept(x) + P::Kept(x) + StaticKept(x);
  endfunction

  function automatic int Summed(int x);
    int a[2] = '{x, x};
    return a.sum() with (Kept(item));
  endfunction

  function automatic int Quiet(int x);
    $assertoff;
    return x;
  endfunction

  localparam int Static = StaticKept(W);
  localparam int Inner = Nested(W);
  localparam int Unit = UnitKept(W);
  localparam int Generic = P::Scaled#(5)::Kept(W);
  localparam int Silent = Quiet(W);
  localparam int Clause = Summed(W);

  // What the instance itself computed for each, which a name from outside
  // reaching a parameter would not show.
  int w = W;
  int d = D;
  int static_kept = Static;
  int inner = Inner;
  int unit_kept = Unit;
  int generic = Generic;
  int silent = Silent;
  int clause = Clause;
  int built = 0;

  if (Kept(W) == W) begin : if_kept
    initial built += 1;
  end

  case (Kept(W))
    Kept(W): begin : case_kept
      initial built += 10;
    end
    default: begin : case_acted
    end
  endcase

  for (genvar i = Kept(0); i < Kept(2); i = i + Kept(1)) begin : loop
    localparam int G = Kept(W);
    initial built += 100 * (G == W);
  end

  logic go = 0;
  int checked = 0;
  always @(go) assert (1) checked += 1;

  // Read before the assertion is checked, so a `$assertoff` that acted would
  // leave it unchecked.
  bit tick = 0;
  int past = 0;
  always @(posedge tick) past = $past(W, Quiet(1));

  int in_block = 0;
  int ordinary = 0;

  initial begin
    localparam int B = Kept(W);
    in_block = B;
    ordinary = Kept(W);
    tick = 1;
    #1 go = ~go;
  end
endmodule

module Top;
  function automatic int Given(int x);
    string s = "kept";
    $sformat(s, "%0d", x);
    return s == "kept" ? x : -x;
  endfunction

  Bus bus ();
  Leaf defaulted ();
  Leaf #(.W(Given(3))) given ();

  initial begin
    #2;
    if (defaulted.w !== 2)
      $fatal(1, "a parameter's default was %0d, expected 2", defaulted.w);
    if (given.w !== 3)
      $fatal(1, "an instantiation's value was %0d, expected 3", given.w);
    if (given.d !== 3)
      $fatal(1, "a class's static method gave the default %0d, expected 3", given.d);
    if (given.static_kept !== 3)
      $fatal(1, "a static function of the module gave %0d, expected 3", given.static_kept);
    if (given.inner !== 9)
      $fatal(1, "a constant function calling three others gave %0d, expected 9", given.inner);
    if (given.unit_kept !== 3)
      $fatal(1, "a compilation-unit function gave %0d, expected 3", given.unit_kept);
    if (given.generic !== 3)
      $fatal(1, "a parameterized class's static method gave %0d, expected 3", given.generic);
    if (given.silent !== 3)
      $fatal(1, "a function calling $assertoff gave %0d, expected 3", given.silent);
    if (given.clause !== 6)
      $fatal(1, "a function called within a with clause gave %0d, expected 6", given.clause);
    if (bus.l !== 7)
      $fatal(1, "an interface's own function gave %0d, expected 7", bus.l);
    if (given.built !== 211)
      $fatal(1, "the generate constructs built %0d, expected 211", given.built);
    if (given.in_block !== 3)
      $fatal(1, "a local parameter in a procedural block was %0d, expected 3", given.in_block);
    if (given.checked !== 1)
      $fatal(1, "an assertion checked %0d times after a constant $assertoff, expected 1",
             given.checked);
    if (given.ordinary !== -3)
      $fatal(1, "an ordinary call gave %0d, expected its task to act and give -3",
             given.ordinary);
    $display("All checks passed");
  end
endmodule
