// A call of randomize() on a handle randomizes the object the handle names
// (LRM 18.6.1). Parentheses around an operand only group it (LRM 11.3.2), so
// the call means the same written plain, in parentheses, or under a negation
// as an assertion macro writes it, `!(call)`. The handle may be a variable, a
// property, a function's result or `this`, and the call may carry an inline
// constraint and a list of the variables it chooses (LRM 18.7, 18.11). Called
// bare in a method, or as `super.randomize()` (LRM 8.15), it randomizes the
// object the method runs on.
module Top;
  string failed[$];

  function automatic void check(bit held, string what);
    if (!held) failed.push_back(what);
  endfunction

  class Entry;
    rand bit [3:0] id;
    bit [3:0] note;
  endclass

  class Base;
    rand bit [3:0] b;
  endclass

  class Owner extends Base;
    rand bit [3:0] o;
    Entry member;

    function new;
      member = new;
    endfunction

    function Entry made();
      return member;
    endfunction

    function void run();
      Entry e = new;
      bit ok;

      ok = (e.randomize() with { id > 8; });
      check(ok && e.id > 8, "a local handle in parentheses");
      if (!(e.randomize() with { id < 4; })) check(0, "a local handle under !");
      check(e.id < 4, "a local handle under ! did not take its constraint");
      e.note = 0;
      ok = (e.randomize(note) with { note == 5; });
      check(ok && e.note == 5, "a local handle in parentheses with a list");

      ok = (member.randomize() with { id == 7; });
      check(ok && member.id == 7, "a property in parentheses");
      if (!(member.randomize())) check(0, "a property under !");

      ok = (made().randomize() with { id == 9; });
      check(ok && member.id == 9, "a function's result in parentheses");

      ok = (this.randomize() with { o == 3; b == 2; });
      check(ok && o == 3 && b == 2, "this in parentheses");
      if (!(this.randomize(o) with { o == 11; })) check(0, "this under !");
      check(o == 11 && b == 2, "this under ! with a list");

      ok = (randomize() with { o == 6; });
      check(ok && o == 6, "a bare call in parentheses");
      ok = (super.randomize() with { b == 1; });
      check(ok && b == 1, "super in parentheses");
      check(e.id < 4 && member.id == 9, "a call on this changed another object");
    endfunction
  endclass

  initial begin
    static Owner owner = new;
    static Entry e = new;
    bit ok;

    owner.run();

    ok = (e.randomize());
    check(ok, "a handle in parentheses in a module");
    ok = (e.randomize() with { id == 12; });
    check(ok && e.id == 12, "a handle in parentheses with a constraint in a module");
    if (!(owner.member.randomize() with { id == 13; }))
      check(0, "a property's handle under ! in a module");
    check(owner.member.id == 13, "a property's handle under ! took no constraint");
  end

  final begin
    foreach (failed[i]) $display("failed: %s", failed[i]);
    if (failed.size() != 0) $fatal(1, "%0d checks failed", failed.size());
    $display("All checks passed");
  end
endmodule
