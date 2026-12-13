// LRM 18.3 allows an operand that is neither integral nor real only in a
// subexpression that reads no random variable and whose result is integral or
// real, and 18.5.5 and 18.5.6 ask a guard to be integral or real; 8.4 lists no
// test of a class handle's truth. The front end Lyra pins accepts each text
// below all the same. Lyra gives each the meaning it has outside a constraint
// and carries it out as it carries out a function's answer (LRM 18.5.11): the
// program computes the value, or the truth of a condition, after the random
// variables it reads are chosen, and the solver takes it as a state variable.
// A handle read as a condition is true where it is not null, as `h != null`
// is, wherever the condition stands: the condition of `?:`, a guard, a
// constraint of its own, hard or soft. A random unpacked array, listed and
// compared or declared random and handed to a function, is chosen before what
// reads it, and so is a variable choosing which handle is compared or read
// through; what the handle names before that variable is chosen is no part of
// the call, so a null there fails nothing.
module Top;
  typedef int row_t[2];

  class Item;
    bit [3:0] x = 7;
  endclass

  class Holder;
    rand bit [3:0] x;
    rand bit [3:0] a;
    rand bit [3:0] b;
    rand bit [3:0] by_if;
    rand bit [3:0] by_guard;
    rand bit pick;
    rand bit some;
    rand bit by_row;
    row_t row = '{1, 2};
    Item h;
    Item none;

    constraint through_handle {
      a == 1;
      b == 2;
      x == (h ? a : b);
    }
    constraint guarded_by_handle {
      if (h) by_if == 1;
      else by_if == 2;
      h -> by_guard == 3;
      !h -> by_guard == 4;
    }
    constraint chosen_handle { some == ((pick ? h : none) != null); }
    constraint listed_row { by_row == (row == row_t'{1, 2}); }
  endclass

  class Conjunct;
    rand bit [3:0] y;
    Item h;
    constraint held_by_handle {
      h;
      y == 5;
    }
  endclass

  class Preferred;
    rand bit [3:0] y;
    Item h;
    constraint preferred_by_handle {
      soft h;
      y == 6;
    }
  endclass

  class Through;
    rand bit chose;
    rand bit [3:0] v;
    Item h;
    Item none;
    constraint read_through_chosen {
      chose == 1;
      v == (chose ? h : none).x;
    }
  endclass

  class Summed;
    rand bit [3:0] row[2];
    rand bit [7:0] total;

    function bit [7:0] sum(bit [3:0] v[2]);
      return v[0] + v[1];
    endfunction

    constraint rows { total == sum(row); }
  endclass

  initial begin
    Holder held;
    Conjunct c;
    Preferred p;
    Summed s;
    Through t;
    int answered;
    held = new;
    c = new;
    p = new;
    s = new;
    t = new;

    t.h = new;
    t.chose = 0;
    answered = t.randomize();
    if (answered !== 1)
      $fatal(1, "a member through a chosen handle answered %0d", answered);
    if (t.chose !== 1 || t.v !== 7)
      $fatal(1, "a member through a chosen handle chose %0d %0d", t.chose, t.v);

    held.h = new;
    held.x = 0;
    held.by_if = 0;
    held.by_guard = 0;
    answered = held.randomize();
    if (answered !== 1) $fatal(1, "randomize with a handle answered %0d", answered);
    if (held.x !== 1 || held.by_if !== 1 || held.by_guard !== 3)
      $fatal(1, "a handle as a condition chose %0d %0d %0d", held.x,
             held.by_if, held.by_guard);
    repeat (16) begin
      answered = held.randomize();
      if (answered !== 1) $fatal(1, "a chosen handle's randomize answered %0d", answered);
      if (held.some !== held.pick)
        $fatal(1, "a chosen handle compared %0d apart from its choice %0d",
               held.some, held.pick);
    end

    held.h = null;
    held.x = 0;
    held.by_if = 0;
    held.by_guard = 0;
    answered = held.randomize();
    if (answered !== 1) $fatal(1, "randomize with null answered %0d", answered);
    if (held.x !== 2 || held.by_if !== 2 || held.by_guard !== 4)
      $fatal(1, "a null handle as a condition chose %0d %0d %0d", held.x,
             held.by_if, held.by_guard);

    repeat (16) begin
      answered = held.randomize(row, by_row);
      if (answered !== 1) $fatal(1, "the listed array's randomize answered %0d", answered);
      if (held.by_row !== (held.row[0] == 1 && held.row[1] == 2))
        $fatal(1, "a listed array compared %0d apart from its value", held.by_row);
      answered = s.randomize();
      if (answered !== 1) $fatal(1, "the summed randomize answered %0d", answered);
      if (s.total !== s.row[0] + s.row[1])
        $fatal(1, "a function was handed an array apart from its value");
    end

    answered = c.randomize();
    if (answered !== 0)
      $fatal(1, "a constraint of a null handle answered %0d", answered);
    c.h = new;
    answered = c.randomize();
    if (answered !== 1)
      $fatal(1, "a constraint of a handle answered %0d", answered);
    if (c.y !== 5) $fatal(1, "a constraint of a handle chose %0d", c.y);
    p.y = 0;
    answered = p.randomize();
    if (answered !== 1 || p.y !== 6)
      $fatal(1, "a soft constraint of a null handle answered %0d with %0d",
             answered, p.y);
    $display("All checks passed");
  end
endmodule
