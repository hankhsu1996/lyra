// A constraint may name a member through an element of an array of handles at
// an index the call chooses (LRM 18.4), and the element at a position the
// answer may take can be null: one the array holds as null, or one past its
// end, which reads as null (LRM 7.4.5). LRM 8.4 leaves a member reached
// through null indeterminate, and a guard cannot test a position the call has
// not chosen yet (LRM 18.5.12). Lyra gives such a member the value zero, at
// any depth of handles and in a soft constraint too, so an answer may take
// that position where the constraint holds of zero.
module Top;
  class Sub;
    bit [3:0] x = 5;
  endclass

  class Item;
    bit [3:0] x = 5;
    Sub sub;
    function new();
      sub = new;
    endfunction
  endclass

  class HeldNull;
    rand Item items[4];
    rand bit [1:0] k;
    constraint c { items[k].x == 0; }
    function new();
      foreach (items[n]) if (n != 2) items[n] = new;
    endfunction
  endclass

  class PastEnd;
    rand Item items[2];
    rand bit [1:0] k;
    constraint c { items[k].x == 0; }
    function new();
      foreach (items[n]) items[n] = new;
    endfunction
  endclass

  class Deeper;
    rand Item items[4];
    rand bit [1:0] k;
    constraint c { items[k].sub.x == 0; }
    function new();
      foreach (items[n]) items[n] = new;
      items[1].sub = null;
    endfunction
  endclass

  class Preferred;
    rand Item items[4];
    rand bit [1:0] k;
    constraint c { soft items[k].x == 0; }
    function new();
      foreach (items[n]) if (n != 0) items[n] = new;
    endfunction
  endclass

  initial begin
    HeldNull held_null;
    PastEnd past_end;
    Deeper deeper;
    Preferred preferred;
    int answered;
    held_null = new;
    past_end = new;
    deeper = new;
    preferred = new;
    for (int n = 0; n < 10; n++) begin
      answered = held_null.randomize();
      if (answered !== 1) $fatal(1, "a null element's call answered %0d", answered);
      if (held_null.k !== 2) $fatal(1, "a null element's index is %0d", held_null.k);

      answered = past_end.randomize();
      if (answered !== 1) $fatal(1, "a past-end call answered %0d", answered);
      if (past_end.k < 2) $fatal(1, "a past-end index is %0d", past_end.k);

      answered = deeper.randomize();
      if (answered !== 1) $fatal(1, "a null sub-object's call answered %0d", answered);
      if (deeper.k !== 1) $fatal(1, "a null sub-object's index is %0d", deeper.k);

      preferred.k = 0;
      answered = preferred.randomize();
      if (answered !== 1) $fatal(1, "a soft constraint's call answered %0d", answered);
      if (preferred.k !== 0) $fatal(1, "a soft constraint's index is %0d", preferred.k);
    end
    $display("All checks passed");
  end
endmodule
