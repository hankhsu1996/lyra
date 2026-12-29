// @reports: error count=16
//
// A constraint no guard keeps from being created that needs a value it can
// reach only through a handle that is null is an evaluation error: an error is
// generated and randomize() fails (LRM 18.5.12), so the call answers 0, leaves
// every variable as it was and calls no post_randomize() (LRM 18.6.3), and the
// run goes on. The value may be a random variable the constraint relates, as
// in the standard's own example, or a value read before anything is solved,
// wherever in the expression it stands: a position an element is selected at,
// an array a set membership is over, a function's argument, the object a
// method acts on, the value a static property or a static method is named
// through, the object whose constraint block's mode is asked, or the object a
// virtual method is called on (LRM 8.4); that value may itself be a null
// handle, since only a member that is not static needs an object (LRM 8.4), but
// a handle it is read through may not. A conditional operator evaluates the
// operand its condition selects (LRM 11.4.11), and a logical operator whose
// other operand is a random variable, and so has no value yet, needs this one
// (LRM 18.5.12). The conditions of `&&&` are evaluated in order up to the first
// that is not true, so one that cannot be evaluated is the answer though a
// later one is false (LRM 12.6.2).
// A part an ordering or a `disable soft` names at a position that cannot be
// evaluated cannot be found.
module Top;
  typedef bit [3:0] row_t[4];

  class Item;
    bit [1:0] k;
    int v;
    string s;
    int rows[][3];
    Item next;
    static int count = 3;
    static function int doubled(int v);
      return 2 * v;
    endfunction
    virtual function int size();
      return 3;
    endfunction
  endclass

  function automatic int twice(int value);
    return 2 * value;
  endfunction

  class Node;
    rand int n;
    rand Node next;
    int posted = 0;
    constraint sort { n < next.n; }
    function void post_randomize();
      posted++;
    endfunction
  endclass

  class Indexed;
    Item g;
    rand row_t a;
    constraint c { a[g.k] == 1; }
  endclass

  class SetIndexed;
    Item g;
    int rows[4][3];
    rand int x;
    constraint c { x inside {rows[g.k]}; }
  endclass

  class SetMember;
    Item g;
    rand int x;
    constraint c { x inside {g.rows[0]}; }
  endclass

  class Argument;
    Item g;
    rand int x;
    constraint c { x == twice(g.v); }
  endclass

  class ArgumentIndex;
    Item g;
    int weights[4] = '{1, 2, 3, 4};
    rand int x;
    constraint c { x == twice(weights[g.k]); }
  endclass

  class Receiver;
    Item g;
    rand int x;
    constraint c { x == g.s.len(); }
  endclass

  class Virtual;
    Item g;
    rand int x;
    constraint c { x == g.size(); }
  endclass

  class Mode;
    Node g;
    rand int x;
    constraint c { x == g.sort.constraint_mode(); }
  endclass

  class Selected;
    Item g;
    rand int x;
    constraint c { x == (1 ? g.v : 7); }
  endclass

  class Sequenced;
    Item g;
    bit off = 0;
    rand int x;
    rand int z;
    constraint c { x == (g.v == 1 &&& off ? z : 2); }
  endclass

  class BesideRandom;
    Item g;
    rand bit r;
    rand int x;
    constraint c { (r && g.v == 1) -> x == 5; }
  endclass

  class StaticThrough;
    Item g;
    rand int x;
    constraint c { x == g.next.count; }
  endclass

  class StaticCallThrough;
    Item g;
    rand int r;
    rand int x;
    constraint c { r inside {[1:3]}; x == g.next.doubled(r); }
  endclass

  class Disabled;
    Item g;
    rand row_t a;
    constraint c { soft a[0] == 2; disable soft a[g.k]; }
  endclass

  class Ordered;
    Item g;
    rand row_t a;
    rand bit [3:0] y;
    constraint c { solve a[g.k] before y; }
  endclass

  initial begin
    Node last;
    Indexed ix;
    SetIndexed si;
    SetMember sm;
    Argument ar;
    ArgumentIndex ai;
    Receiver re;
    Virtual vi;
    Mode mo;
    Selected se;
    Sequenced sq;
    BesideRandom br;
    StaticThrough st;
    StaticCallThrough sc;
    Disabled di;
    Ordered od;
    int answered;

    $display("Ready for the report");

    last = new;
    last.n = 7;
    answered = last.randomize();
    if (answered !== 0) $fatal(1, "a random variable: randomize answered %0d", answered);
    if (last.n !== 7) $fatal(1, "a random variable: n became %0d", last.n);
    if (last.posted !== 0) $fatal(1, "post_randomize ran %0d times", last.posted);

    ix = new;
    ix.a = '{5, 6, 7, 8};
    answered = ix.randomize();
    if (answered !== 0) $fatal(1, "an index: randomize answered %0d", answered);
    if (ix.a !== row_t'('{5, 6, 7, 8})) $fatal(1, "an index: the array became %p", ix.a);

    si = new;
    si.x = 9;
    answered = si.randomize();
    if (answered !== 0) $fatal(1, "a set's index: randomize answered %0d", answered);
    if (si.x !== 9) $fatal(1, "a set's index: x became %0d", si.x);

    sm = new;
    sm.x = 9;
    answered = sm.randomize();
    if (answered !== 0) $fatal(1, "a set's array: randomize answered %0d", answered);
    if (sm.x !== 9) $fatal(1, "a set's array: x became %0d", sm.x);

    ar = new;
    ar.x = 9;
    answered = ar.randomize();
    if (answered !== 0) $fatal(1, "an argument: randomize answered %0d", answered);
    if (ar.x !== 9) $fatal(1, "an argument: x became %0d", ar.x);

    ai = new;
    ai.x = 9;
    answered = ai.randomize();
    if (answered !== 0) $fatal(1, "an argument's index: randomize answered %0d", answered);
    if (ai.x !== 9) $fatal(1, "an argument's index: x became %0d", ai.x);

    re = new;
    re.x = 9;
    answered = re.randomize();
    if (answered !== 0) $fatal(1, "a method's string: randomize answered %0d", answered);
    if (re.x !== 9) $fatal(1, "a method's string: x became %0d", re.x);

    vi = new;
    vi.x = 9;
    answered = vi.randomize();
    if (answered !== 0) $fatal(1, "a virtual method: randomize answered %0d", answered);
    if (vi.x !== 9) $fatal(1, "a virtual method: x became %0d", vi.x);

    mo = new;
    mo.x = 9;
    answered = mo.randomize();
    if (answered !== 0) $fatal(1, "a block's mode: randomize answered %0d", answered);
    if (mo.x !== 9) $fatal(1, "a block's mode: x became %0d", mo.x);

    se = new;
    se.x = 9;
    answered = se.randomize();
    if (answered !== 0) $fatal(1, "a selected operand: randomize answered %0d", answered);
    if (se.x !== 9) $fatal(1, "a selected operand: x became %0d", se.x);

    sq = new;
    sq.x = 9;
    answered = sq.randomize();
    if (answered !== 0) $fatal(1, "a sequenced condition: randomize answered %0d", answered);
    if (sq.x !== 9) $fatal(1, "a sequenced condition: x became %0d", sq.x);

    br = new;
    br.x = 9;
    answered = br.randomize();
    if (answered !== 0) $fatal(1, "beside a random variable: randomize answered %0d", answered);
    if (br.x !== 9) $fatal(1, "beside a random variable: x became %0d", br.x);

    st = new;
    st.x = 9;
    answered = st.randomize();
    if (answered !== 0) $fatal(1, "a static member's handle: randomize answered %0d", answered);
    if (st.x !== 9) $fatal(1, "a static member's handle: x became %0d", st.x);
    st.g = new;
    answered = st.randomize();
    if (answered !== 1) $fatal(1, "a static member through a null handle: randomize answered %0d", answered);
    if (st.x !== 3) $fatal(1, "a static member through a null handle: x became %0d", st.x);

    sc = new;
    sc.x = 9;
    answered = sc.randomize();
    if (answered !== 0) $fatal(1, "a static method's handle: randomize answered %0d", answered);
    if (sc.x !== 9) $fatal(1, "a static method's handle: x became %0d", sc.x);
    sc.g = new;
    answered = sc.randomize();
    if (answered !== 1) $fatal(1, "a static method through a null handle: randomize answered %0d", answered);
    if (sc.x !== 2 * sc.r) $fatal(1, "a static method through a null handle: x became %0d", sc.x);

    di = new;
    di.a = '{5, 6, 7, 8};
    answered = di.randomize();
    if (answered !== 0) $fatal(1, "a disable: randomize answered %0d", answered);
    if (di.a !== row_t'('{5, 6, 7, 8})) $fatal(1, "a disable: the array became %p", di.a);

    od = new;
    od.y = 9;
    answered = od.randomize();
    if (answered !== 0) $fatal(1, "an ordering: randomize answered %0d", answered);
    if (od.y !== 9) $fatal(1, "an ordering: y became %0d", od.y);

    $display("All checks passed");
  end
endmodule
