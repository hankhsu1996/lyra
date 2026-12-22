// The variable a constraint names through a function's answer, or at a position
// a random variable decides, is the one the answer names, whatever the
// variables held before the call: where an ordering names it (LRM 18.5.9),
// where a `disable soft` or the soft constraint it drops names it (LRM
// 18.5.13.2), and where a handle reached at it is compared (LRM 8.4). Before
// each call the deciding variable is given the value no answer allows.
class Node;
  rand bit [2:0] y;
  rand bit [3:0] x;
  Node next;
  int position = 1;

  function int moved(bit by);
    return position + by;
  endfunction
endclass

class Picking;
  rand bit k;
  rand bit [3:0] z;
  rand Node one = new;
  rand Node two = new;

  function bit [3:0] same(bit [3:0] v);
    return v;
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

  constraint chosen { k == 1; }
endclass

// One value of the ordered variable where `e` is 0 and eight where it is 1, so
// only the ordering makes the two values of `e` equally likely.
class OrderedObject extends Picking;
  rand bit e;
  constraint c {
    !e -> two.y == 0;
    solve e before picked(k).y;
    z == same(two.y);
  }
endclass

class OrderedElement extends Picking;
  rand bit e;
  rand bit [2:0] row[4];
  constraint c {
    !e -> row[2] == 0;
    solve e before row[index(k)];
    z == same(row[2]);
  }
endclass

// Uniform over its sixteen values where it is chosen before what depends on it.
class OrderedFirst extends Picking;
  rand bit [3:0] row[4];
  constraint c {
    solve row[found(k).moved(0)] before z;
    row[1] == 0 -> z == 0;
  }
endclass

// A soft constraint a disable drops leaves its variable uniform over eight
// values.
class DroppedObject extends Picking;
  constraint c {
    soft two.y == 3;
    z == same(two.y);
    disable soft picked(k).y;
  }
endclass

class DroppedElement extends Picking;
  rand bit [2:0] row[4];
  constraint c {
    soft row[2] == 3;
    z == same(row[2]);
    disable soft row[index(k)];
  }
endclass

// The soft constraint is the one naming its variable at a chosen position.
class DroppedAtAPosition;
  rand bit i;
  rand Node nodes[2];

  function new();
    foreach (nodes[n]) nodes[n] = new;
    nodes[1].next = nodes[0];
  endfunction

  constraint c {
    i == 1;
    soft nodes[i].y == 5;
    disable soft nodes[1].y;
  }
endclass

class Compared;
  rand bit i;
  rand bit [3:0] a;
  Node nodes[2];

  function new();
    foreach (nodes[n]) nodes[n] = new;
    nodes[1].next = nodes[0];
  endfunction

  constraint c {
    i == 1;
    (nodes[i].next == null) -> a == 1;
    (nodes[i].next != null) -> a == 2;
  }
endclass

module Top;
  int failed = -1;
  int low_object = -1;
  int low_element = -1;
  int zero_first = -1;
  int kept_object = -1;
  int kept_element = -1;
  int kept_at_a_position = -1;
  int compared_wrong = -1;

  initial begin
    OrderedObject oo;
    OrderedElement oe;
    OrderedFirst first;
    DroppedObject dobj;
    DroppedElement delem;
    DroppedAtAPosition dp;
    Compared cm;
    oo = new;
    oe = new;
    first = new;
    dobj = new;
    delem = new;
    dp = new;
    cm = new;

    failed = 0;
    low_object = 0;
    low_element = 0;
    zero_first = 0;
    kept_object = 0;
    kept_element = 0;
    kept_at_a_position = 0;
    compared_wrong = 0;
    repeat (400) begin
      oo.k = 0;
      oe.k = 0;
      first.k = 0;
      dobj.k = 0;
      delem.k = 0;
      dp.i = 0;
      cm.i = 0;
      if (oo.randomize() !== 1) failed++;
      else if (!oo.e) low_object++;
      if (oe.randomize() !== 1) failed++;
      else if (!oe.e) low_element++;
      if (first.randomize() !== 1) failed++;
      else if (first.row[1] == 0) zero_first++;
      if (dobj.randomize() !== 1) failed++;
      else if (dobj.two.y == 3) kept_object++;
      if (delem.randomize() !== 1) failed++;
      else if (delem.row[2] == 3) kept_element++;
      if (dp.randomize() !== 1) failed++;
      else if (dp.nodes[1].y == 5) kept_at_a_position++;
      if (cm.randomize() !== 1) failed++;
      else if (cm.a !== 2) compared_wrong++;
    end
  end

  final begin
    if (failed !== 0) $fatal(1, "%0d calls failed", failed);
    // 200 of the 400 on average, and 44 were `e` not chosen first.
    if (low_object < 120 || low_object > 280 || low_element < 120 ||
        low_element > 280)
      $fatal(1, "an ordering by an answer: 0 chosen %0d and %0d times of 400",
             low_object, low_element);
    // 25 of the 400 on average, and 2 were the element not chosen first.
    if (zero_first < 8 || zero_first > 60)
      $fatal(1, "an element chosen first: 0 chosen %0d times of 400",
             zero_first);
    // 50 of the 400 on average, and all 400 were the soft constraint kept.
    if (kept_object > 120 || kept_element > 120 || kept_at_a_position > 120)
      $fatal(1, "a soft constraint dropped: its value %0d, %0d and %0d times of 400",
             kept_object, kept_element, kept_at_a_position);
    if (compared_wrong !== 0)
      $fatal(1, "a handle at a chosen position: %0d calls of 400 are wrong",
             compared_wrong);
    $display("All checks passed");
  end
endmodule
