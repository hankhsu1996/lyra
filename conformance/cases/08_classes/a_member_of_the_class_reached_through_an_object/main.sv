// A member the class holds rather than each object -- a value parameter or a
// local value parameter (LRM 8.5, 8.25), a static property (LRM 8.9) or a
// static method (LRM 8.10) -- may be written qualified by an object of the
// class. What it names is the member of the class the qualifying expression's
// type is, so a null handle reaches it as well as an object does (LRM 8.4), and
// a handle to a subclass reaches what the subclass inherits. The qualifying
// expression is still an operand and is evaluated (LRM 11.3.5): an increment
// in its index happens, and a function returning the handle is called, once
// for each time the member is named, whether it is read, written or called.
module Top;
  class Vector #(parameter int width = 7);
    localparam int twice = width * 2;
    static int count = 5;
    static function int next();
      count = count + 1;
      return count;
    endfunction
  endclass

  class Wide extends Vector #(9);
  endclass

  int calls;
  function automatic Vector #(3) handle_of();
    calls = calls + 1;
    return null;
  endfunction

  initial begin
    Vector #(3) v;
    Vector #(3) none;
    Vector #(3) vs[3];
    Wide w;
    int i;
    int got;

    v = new;
    w = new;
    if (v.width !== 3) $fatal(1, "v.width was %0d, expected 3", v.width);
    if (v.twice !== 6) $fatal(1, "v.twice was %0d, expected 6", v.twice);
    if (none.width !== 3)
      $fatal(1, "a null handle's width was %0d, expected 3", none.width);
    if (w.width !== 9) $fatal(1, "w.width was %0d, expected 9", w.width);
    if (w.twice !== 18) $fatal(1, "w.twice was %0d, expected 18", w.twice);

    i = 0;
    got = vs[i++].width;
    if (i !== 1 || got !== 3)
      $fatal(1, "reading a parameter left i %0d and read %0d", i, got);
    got = vs[i++].count;
    if (i !== 2 || got !== 5)
      $fatal(1, "reading a static left i %0d and read %0d", i, got);
    vs[i++].count = 20;
    if (i !== 3 || Vector#(3)::count !== 20)
      $fatal(1, "writing a static left i %0d and the static %0d", i,
             Vector#(3)::count);
    i = 0;
    vs[i++].count += 2;
    if (i !== 1 || Vector#(3)::count !== 22)
      $fatal(1, "adding to a static left i %0d and the static %0d", i,
             Vector#(3)::count);
    got = vs[i++].next();
    if (i !== 2 || got !== 23)
      $fatal(1, "calling a static method left i %0d and answered %0d", i, got);
    void'(vs[i++].next());
    if (i !== 3 || Vector#(3)::count !== 24)
      $fatal(1, "a discarded static call left i %0d and the static %0d", i,
             Vector#(3)::count);

    got = handle_of().width + handle_of().count;
    if (calls !== 2 || got !== 27)
      $fatal(1, "a returned handle was asked for %0d times and read %0d",
             calls, got);
    handle_of().count = 30;
    got = handle_of().next();
    if (calls !== 4 || got !== 31)
      $fatal(1, "a returned handle was asked for %0d times and answered %0d",
             calls, got);
    $display("All checks passed");
  end
endmodule
