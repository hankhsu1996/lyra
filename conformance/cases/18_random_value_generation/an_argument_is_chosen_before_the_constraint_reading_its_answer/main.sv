// A random variable a constraint hands a function is chosen before the other
// random variables of the constraint that reads what the function returns,
// and that constraint is solved once the answer is known (LRM 18.5.11). An
// ordering the program writes holds beside the one the argument sets (LRM
// 18.5.9). Arguments of functions in a chain are chosen one after another,
// each once the answer it is handed to is known. A constraint
// reading nothing but answers is solved apart, after their arguments, which
// can fail the call: `same` below then holds by chance alone.
typedef struct packed {
  bit [3:0] alu;
  bit [3:0] size;
} opc_t;

class Inner;
  rand opc_t opc;
  rand bit [7:0] tag;

  function bit [7:0] got(opc_t o);
    return 8'(o.alu) + 9;
  endfunction

  constraint own_c { opc.alu != 15; tag == got(opc); }
endclass

class Outer;
  rand Inner in = new;
  rand bit [1:0] c;

  constraint c_c {
    (c == 0) -> in.opc.alu inside {[0:3]};
    (c == 1) -> in.opc.alu inside {[4:7]};
    (c == 2) -> in.opc.alu inside {[8:11]};
    (c == 3) -> in.opc.alu == 12;
    in.opc.alu != 13;
  }
  constraint order_c { solve c before in.opc; }
endclass

class Chain;
  rand bit [3:0] a;
  rand bit [3:0] b;
  rand bit [3:0] e;

  function bit [3:0] plus_one(bit [3:0] v);
    return v + 1;
  endfunction

  function bit [3:0] flipped(bit [3:0] v);
    return v ^ 4'h5;
  endfunction

  constraint k { a == plus_one(b); b == flipped(e); }
endclass

class Forms;
  rand bit [3:0] x;
  rand bit [3:0] y;
  rand bit [3:0] z;
  rand bit m;
  rand bit [3:0] pick[];
  rand bit [3:0] row[3];
  randc bit [2:0] r;
  rand bit [5:0] s;

  function bit [3:0] same(bit [3:0] v);
    return v;
  endfunction

  constraint ranges {
    y inside {[1:7]};
    pick.size() inside {[1:3]};
    row[1] inside {[2:5]};
  }
  // The argument also read as itself, a guard of the constraint reading the
  // answer, a soft constraint, an element of an array whose size the call
  // chooses, an element at a fixed position, and a cyclic variable.
  constraint uses {
    x <= same(y) + y;
    m -> z == same(pick[0]);
    !m -> z == same(row[1]);
    soft s == 6'(same(4'(r))) + 1;
  }
endclass

// A part of what a function returns is known only once the argument is: an
// element, a member, a packed member, a bit, an element of a queue, a set of
// every element, a reduction, a size, and a member of an object. The range of
// `v` leaves each other variable a value for every argument it allows, and
// none for the part of an answer to any other argument.
typedef bit [3:0] pair_t[2];
typedef bit [3:0] queue_t[$];
typedef struct {
  bit [3:0] low;
  bit [3:0] high;
} span_t;

class Box;
  bit [3:0] held;
endclass

class Parts;
  rand bit [3:0] v;
  rand bit [3:0] element;
  rand bit [3:0] member;
  rand bit [3:0] packed_member;
  rand bit single;
  rand bit [3:0] queued;
  rand bit [3:0] in_set;
  rand bit [3:0] summed;
  rand bit [3:0] sized;
  rand bit [3:0] in_object;

  function pair_t pair(bit [3:0] w);
    return '{w, w + 4'd1};
  endfunction
  function queue_t listed(bit [3:0] w);
    if (w < 9) return '{w};
    return '{w, w + 4'd1};
  endfunction
  function span_t span(bit [3:0] w);
    return '{w, w + 4'd1};
  endfunction
  function opc_t opcode(bit [3:0] w);
    return '{w, w + 4'd1};
  endfunction
  function Box box(bit [3:0] w);
    Box made = new;
    made.held = w;
    return made;
  endfunction

  constraint ranges {
    v inside {[9:10]};
    element inside {[10:11]};
    member inside {[10:11]};
    packed_member inside {[10:11]};
    queued inside {[10:11]};
    in_set inside {[9:11]};
    summed inside {3, 5};
    sized inside {[2:3]};
    in_object inside {[9:10]};
  }
  constraint parts {
    element == pair(v)[1];
    member == span(v).high;
    packed_member == opcode(v).size;
    single == opcode(v)[0];
    queued == listed(v)[1];
    in_set inside {pair(v)};
    summed == pair(v).sum();
    sized == listed(v).size();
    in_object == box(v).held;
  }
endclass

// Which object a function finds is known only once the argument is, so until
// then no variable reached through it is named: one read where the function
// finds none for another argument, one a second function is handed, an array a
// uniqueness constraint names, and one an ordering names. `one` holds the
// variables the calls reach for an argument no answer gives.
class Node;
  rand bit [3:0] x;
  rand bit [2:0] y;
  rand bit [3:0] many[2];
endclass

class Reached;
  rand bit k;
  rand bit [3:0] a;
  rand bit [3:0] b;
  rand bit [3:0] c;
  rand bit [3:0] d;
  rand bit e;
  rand Node one = new;
  rand Node two = new;

  function Node found(bit w);
    return w ? two : null;
  endfunction
  function Node picked(bit w);
    return w ? two : one;
  endfunction
  function bit [3:0] plus_one(bit [3:0] w);
    return w + 1;
  endfunction

  constraint ranges {
    k == 1;
    two.x inside {[5:6]};
    two.many[0] == 3;
    two.many[1] == 4;
    a inside {[5:6]};
    b inside {[6:7]};
    c inside {[6:7]};
    d inside {[3:5]};
    one.many[0] == 5;
  }
  constraint reads {
    a == found(k).x;
    b == plus_one(a);
    c == plus_one(picked(k).x);
    one.x == c;
    unique {d, picked(k).many};
  }
  // One value of `y` where `e` is 0 and eight where it is 1, so only the
  // ordering makes the two equally likely. The two orderings are a circle only
  // for the argument no answer gives.
  constraint order {
    !e -> two.y == 0;
    solve e before picked(k).y;
    solve one.y before e;
  }
endclass

// A null handle an argument reads through is an error of the constraint only
// where the operand reading it is evaluated (LRM 11.3.5, 18.5.12).
class Erring;
  Node none;
  rand Node some = new;
  rand bit [3:0] w;
  rand bit [3:0] skipped_x;
  rand bit [3:0] unselected_x;
  rand bit [3:0] met_x;

  function Node at(bit [3:0] from);
    return some;
  endfunction
  function bit [3:0] plus_one(bit [3:0] from);
    return from + 1;
  endfunction

  constraint skipped {
    skipped_x == plus_one(4'(w[0] && !w[0] && at(none.x).x == 1));
  }
  constraint unselected {
    unselected_x == plus_one(w[0] || !w[0] ? 4'd3 : at(none.x).x);
  }
  constraint met { met_x == plus_one(at(none.x).x); }
endclass

class Answers;
  rand bit u;
  rand bit v;

  function bit same(bit w);
    return w;
  endfunction

  constraint k { same(u) == same(v); }
endclass

class Listed;
  function bit [3:0] twice(bit [3:0] v);
    return 2 * v;
  endfunction
endclass

module Top;
  int outer_failed = -1;
  int outer_wrong = -1;
  int chain_failed = -1;
  int chain_wrong = -1;
  int forms_failed = -1;
  int forms_wrong = -1;
  int parts_failed = -1;
  int parts_wrong = -1;
  int reached_failed = -1;
  int reached_wrong = -1;
  int reached_low = -1;
  int unread_error_failed = -1;
  int read_error_answered = -1;
  int answers_held = -1;
  int answers_failed = -1;
  int answers_wrong = -1;
  int listed_failed = -1;
  int listed_wrong = -1;

  initial begin
    Outer o;
    Chain ch;
    Forms f;
    Parts pt;
    Reached re;
    Erring er;
    Answers an;
    Listed l;
    bit [3:0] p;
    bit [3:0] q;
    o = new;
    ch = new;
    f = new;
    pt = new;
    re = new;
    er = new;
    an = new;
    l = new;

    outer_failed = 0;
    outer_wrong = 0;
    repeat (140) begin
      if (o.randomize() with { c != 2; } !== 1) outer_failed++;
      else if (o.c == 2 || o.in.tag !== 8'(o.in.opc.alu) + 9) outer_wrong++;
    end

    chain_failed = 0;
    chain_wrong = 0;
    repeat (100) begin
      if (ch.randomize() !== 1) chain_failed++;
      else if (ch.a !== ch.b + 4'd1 || ch.b !== (ch.e ^ 4'h5)) chain_wrong++;
    end

    forms_failed = 0;
    forms_wrong = 0;
    repeat (100) begin
      if (f.randomize() !== 1) forms_failed++;
      else if (f.x > f.y + f.y || (f.m && f.z !== f.pick[0]) ||
               (!f.m && f.z !== f.row[1]) || f.s !== 6'(f.r) + 1)
        forms_wrong++;
    end

    parts_failed = 0;
    parts_wrong = 0;
    repeat (20) begin
      pt.v = 0;
      if (pt.randomize() !== 1) parts_failed++;
      else if (pt.element !== pt.v + 4'd1 || pt.member !== pt.v + 4'd1 ||
               pt.packed_member !== pt.v + 4'd1 || pt.single === pt.v[0] ||
               pt.queued !== pt.v + 4'd1 ||
               !(pt.in_set inside {pt.v, pt.v + 4'd1}) ||
               pt.summed !== pt.v + pt.v + 4'd1 || pt.sized !== 2 ||
               pt.in_object !== pt.v)
        parts_wrong++;
    end

    reached_failed = 0;
    reached_wrong = 0;
    reached_low = 0;
    repeat (400) begin
      re.k = 0;
      if (re.randomize() !== 1) reached_failed++;
      else begin
        if (re.a !== re.two.x || re.b !== re.a + 4'd1 ||
            re.c !== re.two.x + 4'd1 || re.one.x !== re.c || re.d !== 5 ||
            (!re.e && re.two.y !== 0))
          reached_wrong++;
        if (!re.e) reached_low++;
      end
    end

    er.met.constraint_mode(0);
    unread_error_failed = 0;
    repeat (20)
      if (er.randomize() !== 1 || er.skipped_x !== 1 || er.unselected_x !== 4)
        unread_error_failed++;
    er.met.constraint_mode(1);
    read_error_answered = er.randomize();

    answers_held = 0;
    answers_failed = 0;
    answers_wrong = 0;
    repeat (64) begin
      if (an.randomize() !== 1) answers_failed++;
      else if (an.u !== an.v) answers_wrong++;
      else answers_held++;
    end

    listed_failed = 0;
    listed_wrong = 0;
    repeat (16) begin
      if (std::randomize(p, q) with {
            q inside {[1:7]};
            p == l.twice(q);
          } !== 1)
        listed_failed++;
      else if (p !== 2 * q) listed_wrong++;
    end
  end

  final begin
    if (outer_failed !== 0)
      $fatal(1, "%0d calls ordering a variable before an argument failed",
             outer_failed);
    if (outer_wrong !== 0)
      $fatal(1, "%0d calls broke a constraint beside an argument", outer_wrong);
    if (chain_failed !== 0 || chain_wrong !== 0)
      $fatal(1, "a chain of two calls: %0d failed, %0d broke it", chain_failed,
             chain_wrong);
    if (forms_failed !== 0 || forms_wrong !== 0)
      $fatal(1, "arguments of each form: %0d failed, %0d broke one",
             forms_failed, forms_wrong);
    if (parts_failed !== 0 || parts_wrong !== 0)
      $fatal(1, "parts of an answer: %0d failed, %0d broke one", parts_failed,
             parts_wrong);
    if (reached_failed !== 0 || reached_wrong !== 0)
      $fatal(1, "variables an answer reaches: %0d failed, %0d broke one",
             reached_failed, reached_wrong);
    // 200 of the 400 on average, and 44 were `e` not chosen first.
    if (reached_low < 120 || reached_low > 280)
      $fatal(1, "an ordering through an answer: 0 chosen %0d times of 400",
             reached_low);
    if (unread_error_failed !== 0)
      $fatal(1, "an error no operand reads: %0d calls of 20 are wrong",
             unread_error_failed);
    if (read_error_answered !== 0)
      $fatal(1, "an error an argument reads: randomize answered %0d",
             read_error_answered);
    if (answers_wrong !== 0 || answers_held === 0 || answers_failed === 0)
      $fatal(1, "a constraint of answers alone: %0d held, %0d failed, %0d broke it",
             answers_held, answers_failed, answers_wrong);
    if (listed_failed !== 0 || listed_wrong !== 0)
      $fatal(1, "a listed argument: %0d failed, %0d broke it", listed_failed,
             listed_wrong);
    $display("All checks passed");
  end
endmodule
