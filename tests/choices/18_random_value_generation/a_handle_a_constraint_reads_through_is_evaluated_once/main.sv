// A function a constraint calls runs an unspecified number of times, at least
// once (LRM 18.5.11), so a handle a function gives may differ from one run to
// the next. Lyra evaluates a handle the constraint reads a member through once
// each time it states the constraint, and both tests and reads through that
// one value, so a function giving an object on its first run and null on its
// second leaves the constraint reading the object. A function's argument reads
// it through the same value, as does an operand of an operator nested in the
// argument. Where that operand is one an operation may leave unevaluated, Lyra
// reaches the handle again to find the variables the argument is written with,
// which are chosen before the call; a member it then cannot reach is not
// wanted, and the call reads the value it evaluated first. Once those
// variables are chosen, the constraint is stated again, and its handles are
// evaluated and reached again with it.
module Top;
  class Item;
    int v = 6;
  endclass

  class Reader;
    Item held;
    int runs = 0;
    rand int x;
    constraint c { x == object_once().v; }
    function Item object_once();
      runs++;
      return runs == 1 ? held : null;
    endfunction
  endclass

  class Argument;
    Item held;
    int runs = 0;
    rand int x;
    constraint c { x == twice(object_once().v); }
    function Item object_once();
      runs++;
      return runs == 1 ? held : null;
    endfunction
    function int twice(int a);
      return 2 * a;
    endfunction
  endclass

  class Nested;
    Item held;
    int runs = 0;
    rand int x;
    constraint c { x == twice(1 && (object_once().v == 6 && 1)); }
    function Item object_once();
      runs++;
      return runs == 1 ? held : null;
    endfunction
    function int twice(int a);
      return 2 * a;
    endfunction
  endclass

  class Selecting;
    Item held;
    int runs = 0;
    rand int y;
    rand int x;
    constraint c { y == 5; x == twice(object_once().v == 6 ? y : 0); }
    function Item object_once();
      runs++;
      return runs == 2 ? null : held;
    endfunction
    function int twice(int a);
      return 2 * a;
    endfunction
  endclass

  initial begin
    Reader r;
    Argument a;
    Nested n;
    Selecting s;
    int answered;
    r = new;
    r.held = new;
    answered = r.randomize();
    if (answered !== 1) $fatal(1, "randomize answered %0d", answered);
    if (r.x !== 6) $fatal(1, "x is %0d", r.x);
    if (r.runs !== 1) $fatal(1, "the function ran %0d times", r.runs);
    a = new;
    a.held = new;
    answered = a.randomize();
    if (answered !== 1) $fatal(1, "the argument's randomize answered %0d", answered);
    if (a.x !== 12) $fatal(1, "the argument's x is %0d", a.x);
    if (a.runs !== 1) $fatal(1, "the argument's function ran %0d times", a.runs);
    n = new;
    n.held = new;
    answered = n.randomize();
    if (answered !== 1) $fatal(1, "the nested operand's randomize answered %0d", answered);
    if (n.x !== 2) $fatal(1, "the nested operand's x is %0d", n.x);
    if (n.runs !== 2) $fatal(1, "the nested operand's function ran %0d times", n.runs);
    s = new;
    s.held = new;
    answered = s.randomize();
    if (answered !== 1) $fatal(1, "the selecting operand's randomize answered %0d", answered);
    if (s.x !== 10) $fatal(1, "the selecting operand's x is %0d", s.x);
    $display("All checks passed");
  end
endmodule
