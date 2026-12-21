// A call listing a handle (LRM 18.11) brings the object the handle names into
// the call, as a random handle whose mode is on does (LRM 18.4, 18.5.8). The
// list decides which of the calling object's own variables are random and
// nothing more, so the object a listed handle brings takes part by its own
// declarations and modes: its random variables and its constraint blocks as
// their modes say, and the objects its own random handles reach; and it is
// asked to prepare and to finish (LRM 18.6.2). A listed handle brings its
// object whatever the handle's own mode, a listed array of handles each object
// it holds, and a null handle none. A listed dynamic array of handles takes the
// size its constraints choose, a new element null and an object it no longer
// holds left as it was (LRM 18.4). A handle the call does not list brings
// nothing, though an object it names still joins where a listed handle names
// it as well, and a constraint reading that object through either handle reads
// the variable the call chooses. Every other variable of the calling object is
// state, so a constraint over one still holds or fails the call, and a call
// that fails changes nothing (LRM 18.6.3). Of the objects two listed handles
// bring, the soft constraints of the one whose handle is declared later rank
// higher, whatever order the call names the handles in, a handle the class
// inherits declared before the class's own (LRM 18.5.13.1). A listed
// structure is chosen as one declared random is: its members declared random,
// a handle among them bringing its object (LRM 18.4), and one declared `randc`
// running through its values, since listing does not change a cyclic mode
// (LRM 18.11). `std::randomize()` listing a handle or a structure brings its
// object the same way (LRM 18.12).
module Top;
  class Leaf;
    rand bit [3:0] v;
    rand bit [3:0] off;
    bit [3:0] state;
    rand Leaf next;
    int prepared;
    int finished;
    constraint big { v > 9; }
    function void pre_randomize();
      prepared++;
    endfunction
    function void post_randomize();
      finished++;
    endfunction
  endclass

  class Gate;
    rand bit [3:0] v;
    constraint low { v < 2; }
    constraint high { v > 9; }
  endclass

  class Base;
    rand Leaf inherited;
  endclass

  class Holder extends Base;
    rand Leaf part;
    Leaf plain;
    rand Leaf fixed[2];
    Leaf dyn[];
    Leaf tail[$];
    static Leaf shared;
    Holder itself;
    rand Leaf unlisted;
    rand Gate gate;
    rand bit [3:0] w;
    constraint keep { w != 7; }

    function int pick();
      return randomize(part) with { part.v == 14; };
    endfunction
  endclass

  class One;
    rand Leaf leaf;
    constraint c { soft leaf.v == 11; }
  endclass

  class Two;
    rand Leaf leaf;
    constraint c { soft leaf.v == 12; }
  endclass

  class Ranked;
    rand One one;
    rand Two two;
  endclass

  class RankedBase;
    rand Two two;
  endclass

  class RankedDerived extends RankedBase;
    rand One one;
  endclass

  typedef struct {
    rand Leaf leaf;
    rand bit [3:0] a;
    bit [3:0] b;
    randc bit [1:0] c;
  } bundle_t;

  class Bundled;
    bundle_t s;
    rand bundle_t r;
    constraint c { s.a == 5; }
  endclass

  bundle_t loose;

  int failures;

  task automatic check(bit holds, string what);
    if (!holds) begin
      failures++;
      $display("FAIL: %s", what);
    end
  endtask

  function automatic Leaf fresh();
    Leaf made = new;
    made.v = 0;
    return made;
  endfunction

  initial begin
    Holder h;
    Holder empty;
    Ranked r;
    RankedDerived rd;
    Bundled bd;
    Leaf l;
    Leaf other;
    int x;
    int calls;
    int later;
    bit [3:0] cycled;
    failures = 0;
    h = new;
    empty = new;

    h.part = fresh();
    h.part.off = 0;
    h.part.off.rand_mode(0);
    h.part.state = 0;
    h.part.next = fresh();
    h.w = 0;
    check(h.randomize(part) == 1, "a listed handle's call answered 0");
    check(h.part.v > 9, "the listed handle's object was not randomized");
    check(h.part.off == 0, "a variable the joined object switched off was chosen");
    check(h.part.state == 0, "a variable the joined object does not declare random was chosen");
    check(h.part.next.v > 9, "the joined object's own random handle reached nothing");
    check(h.w == 0, "a variable the call does not list was chosen");
    check(h.part.prepared == 1 && h.part.finished == 1,
           "the joined object was not asked to prepare and finish once");

    h.plain = fresh();
    check(h.randomize(plain) == 1 && h.plain.v > 9,
           "a listed handle not declared random brought no object");

    h.part.v = 0;
    h.part.rand_mode(0);
    check(h.randomize(part) == 1 && h.part.v > 9,
           "a listed handle whose mode is off brought no object");
    check(h.part.rand_mode() == 0, "the call left a listed handle's mode changed");
    h.part.rand_mode(1);

    h.part.v = 0;
    h.part.next.v = 0;
    h.part.next.rand_mode(0);
    check(h.randomize(part) == 1 && h.part.v > 9 && h.part.next.v == 0,
           "the joined object followed its own handle whose mode is off");
    h.part.next.rand_mode(1);

    h.fixed[0] = fresh();
    h.fixed[1] = fresh();
    check(h.randomize(fixed) == 1 && h.fixed[0].v > 9 && h.fixed[1].v > 9,
           "a listed fixed array of handles did not bring each object");
    h.dyn = new[2];
    h.dyn[0] = fresh();
    check(h.randomize(dyn) == 1 && h.dyn.size() == 2 && h.dyn[0].v > 9 &&
           h.dyn[1] == null,
           "a listed dynamic array of handles did not bring the object it holds");
    h.tail.push_back(fresh());
    check(h.randomize(tail) == 1 && h.tail[0].v > 9,
           "a listed queue of handles did not bring the object it holds");
    h.dyn = new[1];
    h.dyn[0] = fresh();
    check(h.randomize(dyn) with { dyn.size() == 3; } == 1 && h.dyn.size() == 3 &&
           h.dyn[0].v > 9 && h.dyn[1] == null && h.dyn[2] == null,
           "a listed dynamic array of handles did not take the size its constraint chose");
    h.dyn = '{fresh(), fresh(), fresh()};
    l = h.dyn[1];
    other = h.dyn[2];
    check(h.randomize(dyn) with { dyn.size() == 1; } == 1 && h.dyn.size() == 1 &&
           h.dyn[0].v > 9 && l.v == 0 && other.v == 0,
           "a listed dynamic array of handles made shorter chose an object it no longer holds");

    h.inherited = fresh();
    check(h.randomize(inherited) == 1 && h.inherited.v > 9,
           "a listed handle the class inherits brought no object");
    Holder::shared = fresh();
    check(h.randomize(shared) == 1 && Holder::shared.v > 9,
           "a listed static handle brought no object");
    check(empty.randomize(part) == 1 && empty.part == null,
           "a listed null handle failed the call");
    h.itself = h;
    check(h.randomize(itself) == 1 && h.w == 0,
           "a listed handle naming the calling object chose its variables");

    h.part.v = 0;
    check(h.pick() == 1 && h.part.v == 14,
           "a call inside the class listing a handle did not bring its object");
    check(h.randomize(part) with { part.v == 13; } == 1 && h.part.v == 13,
           "an inline constraint through a listed handle did not hold");

    h.unlisted = fresh();
    h.unlisted.prepared = 0;
    check(h.randomize(part) == 1 && h.unlisted.v == 0 && h.unlisted.prepared == 0,
           "an unlisted handle brought its object");
    h.unlisted = h.part;
    h.part.prepared = 0;
    check(h.randomize(part) with { unlisted.v == 15; } == 1 && h.part.v == 15,
           "an object named by a listed and an unlisted handle was not chosen as one");
    check(h.part.prepared == 1, "an object named by two handles prepared more than once");

    h.w = 7;
    h.part.v = 0;
    check(h.randomize(part) == 0, "a call broke a constraint over a state variable");
    check(h.part.v == 0, "a call that failed changed the joined object");
    h.w = 0;

    h.gate = new;
    h.gate.v = 5;
    check(h.randomize(gate) == 0 && h.gate.v == 5,
           "the joined object's constraint blocks did not all hold");
    h.gate.low.constraint_mode(0);
    check(h.randomize(gate) == 1 && h.gate.v > 9,
           "the joined object's block switched off still held");

    l = fresh();
    l.prepared = 0;
    check(std::randomize(l) == 1 && l.v > 9 && l.prepared == 1,
           "std::randomize listing a handle brought no object");
    check(std::randomize(l) with { l.v == 10; } == 1 && l.v == 10,
           "std::randomize's inline constraint through a handle did not hold");
    other = fresh();
    l.next = other;
    check(std::randomize(l, x) with { x == 3; } == 1 && x == 3 && other.v > 9,
           "std::randomize listing a handle and a variable did not choose both");

    r = new;
    r.one = new;
    r.two = new;
    r.one.leaf = fresh();
    r.two.leaf = r.one.leaf;
    calls = 0;
    later = 0;
    for (int n = 0; n < 64; n++) begin
      calls += r.randomize(two, one);
      if (r.one.leaf.v == 12) later++;
    end
    check(calls == 64, "a call listing two handles failed");
    check(later == 64, "the soft constraint of the earlier declared handle won");

    rd = new;
    rd.one = new;
    rd.two = new;
    rd.one.leaf = fresh();
    rd.two.leaf = rd.one.leaf;
    calls = 0;
    later = 0;
    for (int n = 0; n < 64; n++) begin
      calls += rd.randomize(one, two);
      if (rd.one.leaf.v == 11) later++;
    end
    check(calls == 64, "a call listing an inherited and an own handle failed");
    check(later == 64, "the soft constraint of the inherited handle won");

    bd = new;
    bd.s.leaf = fresh();
    bd.s.a = 0;
    bd.s.b = 3;
    check(bd.randomize(s) == 1, "a call listing a structure answered 0");
    check(bd.s.a == 5, "a listed structure's random member was not chosen");
    check(bd.s.b == 3, "a listed structure's member not declared random was chosen");
    check(bd.s.leaf.v > 9, "a listed structure's handle brought no object");
    cycled = 0;
    cycled[bd.s.c] = 1;
    repeat (3) begin
      void'(bd.randomize(s));
      cycled[bd.s.c] = 1;
    end
    check(cycled == 4'b1111, "a listed structure's randc member repeated a value");

    bd.r.leaf = fresh();
    bd.r.b = 3;
    bd.s.c = 2;
    check(bd.randomize(r) == 1 && bd.r.b == 3 && bd.r.leaf.v > 9 && bd.s.c == 2,
           "a listed structure declared random was not chosen as its declaration says");

    loose.leaf = fresh();
    loose.b = 3;
    check(std::randomize(loose) with { loose.a == 6; } == 1 && loose.a == 6 &&
           loose.b == 3 && loose.leaf.v > 9,
           "std::randomize listing a structure did not choose its random parts");
    cycled = 0;
    cycled[loose.c] = 1;
    repeat (3) begin
      void'(std::randomize(loose));
      cycled[loose.c] = 1;
    end
    check(cycled == 4'b1111, "std::randomize's structure's randc member repeated a value");
  end

  final begin
    if (failures != 0) $fatal(1, "%0d checks failed", failures);
    $display("All checks passed");
  end
endmodule
