// What a function returns is known only once its arguments are chosen (LRM
// 18.5.11), so everything a constraint settles by it is settled by that answer
// and never by the values the variables held before the call: the ranges and
// the weights of a distribution, the size of an array, the element an index
// reads, the entry a key reads, the object a handle names, and whether a soft
// constraint is disabled. Before each call every variable a function reads is
// given a value no answer allows.
class Weighed;
  rand bit [3:0] y;
  rand bit [3:0] one_of;
  rand bit [3:0] ranged;
  rand bit [3:0] weighed;
  rand bit [3:0] preferred;

  function bit [3:0] same(bit [3:0] v);
    return v;
  endfunction

  constraint range { y inside {[1:3]}; }
  constraint distributions {
    one_of dist { same(y) := 1, 9 := 1 };
    ranged dist { [0:same(y)] := 1 };
    weighed dist { 1 := same(y) - y, 2 := same(y) };
    soft preferred dist { same(y) := 1 };
  }
endclass

class Sized;
  rand bit [3:0] y;
  rand int listed[];

  function int count(bit [3:0] v);
    return v + 1;
  endfunction

  constraint sizes { listed.size() == count(y); listed[0] == 1; }
endclass

class Node;
  static bit [3:0] shared = 5;
  rand bit [1:0] x;
  Node next;
  int position = 1;

  function int moved(bit by);
    return position + by;
  endfunction
endclass

class Reached;
  rand bit k;
  rand bit m;
  rand bit [3:0] row[4];
  bit [3:0] named[string];
  rand Node one = new;
  rand Node two = new;
  rand bit [3:0] at_a_member;
  rand bit [3:0] at_an_answer;
  rand bit [3:0] at_a_method;
  rand bit [3:0] at_a_key;
  rand bit [3:0] in_a_static;
  rand bit [3:0] of_a_handle;
  rand bit of_an_argument;

  function new();
    two.next = new;
    named["one"] = 5;
    named["zero"] = 9;
  endfunction

  function Node picked(bit w);
    return w ? two : one;
  endfunction
  function Node found(bit w);
    return w ? two : null;
  endfunction
  function int index(bit w);
    return w ? 2 : 3;
  endfunction
  function string name(bit w);
    return w ? "one" : "zero";
  endfunction
  function bit has(Node n);
    return n != null;
  endfunction

  constraint chosen { k == 1; }
  constraint reads {
    at_a_member == row[picked(k).x];
    at_an_answer == row[index(k)];
    at_a_method == row[found(k).moved(m)];
    at_a_key == named[name(k)];
    in_a_static == found(k).next.shared;
    (found(k).next == null) -> of_a_handle == 1;
    (found(k).next != null) -> of_a_handle == 2;
    of_an_argument == has(found(k).next);
  }
endclass

// The guard of a `disable soft` is an answer, so whether the soft constraint
// stands is not known until its argument is.
class Disabled;
  rand bit [3:0] a;
  rand bit [3:0] y;
  rand bit [3:0] z;

  function bit [3:0] same(bit [3:0] v);
    return v;
  endfunction

  constraint c {
    soft a == 3;
    y == 0;
    (same(y) == 1) -> disable soft a;
    z == same(a);
  }
endclass

// An iteration waits for a size, and its body, once stated, holds for the
// argument beside it.
class Iterated;
  rand bit [3:0] y;
  rand bit [3:0] z;
  rand bit [3:0] listed[];

  function bit [3:0] same(bit [3:0] v);
    return v;
  endfunction

  constraint c {
    listed.size() == 2;
    foreach (listed[i]) y == 3;
    z == same(y);
  }
endclass

// A cyclic variable takes each of its values once in a cycle of four calls (LRM
// 18.4.2) beside an argument the same constraint bounds it by.
class Cyclic;
  randc bit [1:0] r;
  rand bit [3:0] y;
  rand bit [3:0] z;

  function bit [3:0] same(bit [3:0] v);
    return v;
  endfunction

  constraint c { y >= 3; r <= y; z == same(y); }
endclass

module Top;
  int weighed_failed = -1;
  int weighed_wrong = -1;
  int sized_failed = -1;
  int sized_wrong = -1;
  int reached_failed = -1;
  int reached_wrong = -1;
  int disabled_failed = -1;
  int disabled_wrong = -1;
  int iterated_failed = -1;
  int iterated_wrong = -1;
  int cyclic_failed = -1;
  int cyclic_wrong = -1;

  initial begin
    Weighed we;
    Sized si;
    Reached re;
    Disabled di;
    Iterated it;
    Cyclic cy;
    bit [3:0] seen;
    we = new;
    re = new;
    di = new;
    it = new;
    cy = new;

    weighed_failed = 0;
    weighed_wrong = 0;
    repeat (50) begin
      we.y = 12;
      if (we.randomize() !== 1) weighed_failed++;
      else if (!(we.one_of inside {we.y, 4'd9}) || we.ranged > we.y ||
               we.weighed !== 2 || we.preferred !== we.y)
        weighed_wrong++;
    end

    sized_failed = 0;
    sized_wrong = 0;
    repeat (20) begin
      si = new;
      if (si.randomize() !== 1) sized_failed++;
      else if (si.listed.size() !== si.y + 1 || si.listed[0] !== 1)
        sized_wrong++;
    end

    reached_failed = 0;
    reached_wrong = 0;
    repeat (50) begin
      re.k = 0;
      if (re.randomize() !== 1) reached_failed++;
      else if (re.at_a_member !== re.row[re.two.x] ||
               re.at_an_answer !== re.row[2] ||
               re.at_a_method !== re.row[1 + re.m] || re.at_a_key !== 5 ||
               re.in_a_static !== 5 || re.of_a_handle !== 2 ||
               re.of_an_argument !== 1)
        reached_wrong++;
    end

    disabled_failed = 0;
    disabled_wrong = 0;
    repeat (20) begin
      di.y = 5;
      if (di.randomize() !== 1) disabled_failed++;
      else if (di.a !== 3 || di.z !== 3) disabled_wrong++;
    end

    iterated_failed = 0;
    iterated_wrong = 0;
    repeat (20) begin
      it.y = 0;
      if (it.randomize() !== 1) iterated_failed++;
      else if (it.listed.size() !== 2 || it.y !== 3 || it.z !== 3)
        iterated_wrong++;
    end

    cyclic_failed = 0;
    cyclic_wrong = 0;
    repeat (20) begin
      seen = 0;
      repeat (4) begin
        if (cy.randomize() !== 1) cyclic_failed++;
        seen[cy.r] = 1;
      end
      if (seen !== 4'b1111) cyclic_wrong++;
    end
  end

  final begin
    if (weighed_failed !== 0 || weighed_wrong !== 0)
      $fatal(1, "distributions by an answer: %0d failed, %0d broke one",
             weighed_failed, weighed_wrong);
    if (sized_failed !== 0 || sized_wrong !== 0)
      $fatal(1, "a size by an answer: %0d failed, %0d broke it", sized_failed,
             sized_wrong);
    if (reached_failed !== 0 || reached_wrong !== 0)
      $fatal(1, "values read by an answer: %0d failed, %0d broke one",
             reached_failed, reached_wrong);
    if (disabled_failed !== 0 || disabled_wrong !== 0)
      $fatal(1, "a disable an answer turns off: %0d failed, %0d were wrong",
             disabled_failed, disabled_wrong);
    if (iterated_failed !== 0 || iterated_wrong !== 0)
      $fatal(1, "an iteration beside an argument: %0d failed, %0d broke it",
             iterated_failed, iterated_wrong);
    if (cyclic_failed !== 0 || cyclic_wrong !== 0)
      $fatal(1, "a cyclic variable beside an argument: %0d failed, %0d cycles broke",
             cyclic_failed, cyclic_wrong);
    $display("All checks passed");
  end
endmodule
