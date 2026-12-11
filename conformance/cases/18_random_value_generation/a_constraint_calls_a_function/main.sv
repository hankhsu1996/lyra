// A constraint may call a function, whose answer is a value the constraint
// reads (LRM 18.5.11). A method named without a handle is the method of the
// object whose constraint it is: in a class's own block, the object being
// randomized, and in the constraints a `randomize() with` call writes, also
// the object being randomized wherever its class declares the name, since a
// name there is looked up in that class first (LRM 18.7). A name the class
// does not declare is looked up where the call is written, so a method of the
// class whose method makes the call is that object's. A random variable a
// function is handed is chosen before the function is called, and keeps the
// value the function was handed, whether its class declares it random or a
// call lists it (LRM 18.11, 18.12).
class Doubled;
  rand bit [3:0] r;
  rand bit [7:0] s;

  function bit [7:0] twice(bit [3:0] v);
    return 2 * v;
  endfunction

  constraint pair { r inside {[1:3]}; s == twice(r); }
endclass

class Target;
  rand bit [7:0] v;
  rand bit [7:0] w;
  int bound = 3;

  function int limit();
    return bound;
  endfunction

  constraint own { w == limit() + 1; }
endclass

class Caller;
  int offset = 20;

  function int base();
    return offset;
  endfunction

  function int pin(Target t);
    return t.randomize() with { v == limit() + base(); };
  endfunction
endclass

module Top;
  int named = -1;
  int called = -1;
  bit [7:0] v_named = 0;
  bit [7:0] w_named = 0;
  bit [7:0] v_called = 0;
  int declared_apart = 0;
  int listed_apart = 0;
  int failed = 0;

  function automatic int triple(int v);
    return 3 * v;
  endfunction

  initial begin
    Target t;
    Caller c;
    Doubled d;
    int r;
    int s;
    t = new;
    c = new;
    d = new;
    t.bound = 9;
    named = t.randomize() with { v == limit(); };
    v_named = t.v;
    w_named = t.w;
    t.bound = 4;
    called = c.pin(t);
    v_called = t.v;
    repeat (16) begin
      if (d.randomize() !== 1) failed++;
      else if (d.s !== 2 * d.r) declared_apart++;
      if (std::randomize(r, s) with { r inside {[1:3]}; s == triple(r); } !== 1)
        failed++;
      else if (s !== 3 * r) listed_apart++;
    end
  end

  final begin
    if (named !== 1 || v_named !== 9)
      $fatal(1, "an inline constraint calling the object's method answered %0d, %0d",
             named, v_named);
    if (w_named !== 10)
      $fatal(1, "a class constraint calling the object's method chose %0d", w_named);
    if (called !== 1 || v_called !== 24)
      $fatal(1, "an inline constraint calling both objects' methods answered %0d, %0d",
             called, v_called);
    if (failed !== 0)
      $fatal(1, "%0d calls handing a function a random variable failed", failed);
    if (declared_apart !== 0)
      $fatal(1, "%0d calls changed a declared variable after a function read it",
             declared_apart);
    if (listed_apart !== 0)
      $fatal(1, "%0d calls changed a listed variable after a function read it",
             listed_apart);
    $display("All checks passed");
  end
endmodule
