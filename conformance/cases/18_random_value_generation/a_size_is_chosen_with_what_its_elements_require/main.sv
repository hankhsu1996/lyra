// The size of a random dynamic array or queue is chosen before the elements it
// holds (LRM 18.4), uniformly among the sizes some legal assignment completes
// (LRM 18.5.9). Only a `foreach` or a reduction over the array holds the size
// as a state variable, and only those may fail a call that has an answer (LRM
// 18.5.7.1, 18.5.7.2); what they hold is that size alone, so another size, or
// a variable an ordering puts before something else, is chosen again with the
// elements. Every other constraint reading an element is one the size's choice
// meets: an element at a position the program holds, guarded or not, past the
// elements the array has now or within them, of an integral type or a member
// of a packed structure; the array named in `inside`; the array named in
// `unique`, an array of arrays included, at every level whose size the call
// chooses, and one that is an element of such an array; and an element at a
// position the call chooses. So every call below has an answer and returns
// it. A row of an array of arrays that the answer's size drops is no part of
// the answer, so the call returns one where nothing bounds that row's size. An
// element a function is handed is chosen ahead of the constraints the
// function's result enters (LRM 18.5.11), and with it the size that says
// whether the array holds it, chosen before it, so the function reads what the
// answer's array holds there; a size handed to a function is chosen ahead the
// same way.
module Top;
  function automatic bit [3:0] same(bit [3:0] v);
    return v;
  endfunction

  function automatic bit some(int n);
    return n >= 1;
  endfunction

  typedef struct packed {
    bit [3:0] a;
    bit [3:0] b;
  } pair_t;

  class Contradicted;
    rand bit [3:0] d[];
    constraint c {
      d.size() inside {[1:2]};
      (d.size() == 2) -> (d[0] == 1 && d[0] == 0);
    }
  endclass

  class ContradictedQueue;
    rand bit [3:0] q[$];
    constraint c {
      q.size() inside {[1:2]};
      (q.size() == 2) -> (q[0] == 1 && q[0] == 0);
    }
  endclass

  class PastTheEnd;
    rand bit [3:0] d[];
    constraint c {
      d.size() inside {[1:2]};
      d[1] == 7;
    }
  endclass

  class Guarded;
    rand bit [3:0] d[];
    constraint c {
      d.size() inside {[1:3]};
      if (d.size() > 2) d[2] == 5;
      d[0] != 5;
    }
  endclass

  class Members;
    rand pair_t p[];
    constraint c {
      p.size() inside {[1:2]};
      (p.size() == 2) -> (p[0].a == 1 && p[0].a == 0);
      p[0].b == 3;
    }
  endclass

  class Among;
    rand bit [3:0] d[];
    rand bit [3:0] x;
    constraint c {
      d.size() inside {[0:2]};
      x inside {d};
    }
  endclass

  class Distinct;
    rand bit d[];
    constraint c {
      d.size() inside {[1:3]};
      unique {d};
    }
  endclass

  class Chosen;
    rand bit [3:0] d[];
    rand bit [1:0] k;
    constraint c {
      d.size() inside {[0:4]};
      d[k] == 3;
    }
  endclass

  class Handed;
    rand bit [3:0] d[];
    rand bit [3:0] y;
    constraint c {
      d.size() inside {[2:3]};
      d[2] == 6 || d.size() == 2;
      y == same(d[2]);
    }
  endclass

  class HandedSize;
    rand bit [3:0] d[];
    constraint c {
      d.size() inside {[1:3]};
      some(d.size()) == 1;
    }
  endclass

  class TwoSizes;
    rand bit [1:0] a[];
    rand bit [1:0] b[];
    constraint c {
      a.size() inside {[1:2]};
      b.size() <= a.size();
      foreach (a[i]) a[i] < b.size();
    }
  endclass

  class OrderedBeside;
    rand bit [1:0] d[];
    rand bit [1:0] y;
    rand bit [1:0] z;
    constraint c {
      d.size() inside {[1:2]};
      (y == 0) -> d.size() == 1;
      foreach (d[i]) d[i] < y;
      z != y;
      solve y before z;
    }
  endclass

  class Rows;
    rand bit [3:0] d[][];
    rand bit [3:0] e[1][];
    rand bit f[][];
    constraint c {
      d.size() == 1;
      d[0].size() == 2;
      5 inside {d};
      e[0].size() == 2;
      5 inside {e};
      f.size() == 1;
      f[0].size() inside {[1:3]};
      unique {f};
    }
  endclass

  class Dropped;
    rand bit [3:0] d[][];
    constraint c {
      d.size() inside {[1:2]};
      d[0].size() inside {[0:9]};
      d[1].size() inside {[0:9]};
    }
  endclass

  class UniqueRow;
    rand bit [1:0] f[][3];
    constraint c {
      f.size() inside {[1:2]};
      unique {f[1]};
    }
  endclass

  initial begin
    static Dropped dropped = new;
    static UniqueRow unique_row = new;
    static HandedSize handed_size = new;
    static TwoSizes two_sizes = new;
    static OrderedBeside ordered_beside = new;
    static Rows rows = new;
    static Handed handed = new;
    static Contradicted contradicted = new;
    static ContradictedQueue contradicted_queue = new;
    static PastTheEnd past_the_end = new;
    static Guarded guarded = new;
    static Members members = new;
    static Among among = new;
    static Distinct distinct = new;
    static Chosen chosen = new;
    for (int n = 0; n < 64; n++) begin
      if (contradicted.randomize() !== 1) $fatal(1, "a contradiction failed the call");
      if (contradicted.d.size() !== 1)
        $fatal(1, "a contradicted size became %0d", contradicted.d.size());
      if (contradicted_queue.randomize() !== 1)
        $fatal(1, "a contradiction failed the queue's call");
      if (contradicted_queue.q.size() !== 1)
        $fatal(1, "a contradicted queue became %0d long", contradicted_queue.q.size());

      past_the_end.d.delete();
      if (past_the_end.randomize() !== 1) $fatal(1, "a position past the end failed the call");
      if (past_the_end.d.size() !== 2 || past_the_end.d[1] !== 7)
        $fatal(1, "a position past the end left %p", past_the_end.d);

      if (guarded.randomize() !== 1) $fatal(1, "a guarded position failed the call");
      if (guarded.d.size() > 2 && guarded.d[2] !== 5)
        $fatal(1, "a guarded position left %p", guarded.d);

      if (members.randomize() !== 1) $fatal(1, "a member failed the call");
      if (members.p.size() !== 1 || members.p[0].b !== 3)
        $fatal(1, "a member left %0d elements", members.p.size());

      if (among.randomize() !== 1) $fatal(1, "inside an array failed the call");
      if (!(among.x inside {among.d})) $fatal(1, "%0d is not in %p", among.x, among.d);

      if (distinct.randomize() !== 1) $fatal(1, "unique failed the call");
      if (distinct.d.size() > 2) $fatal(1, "unique left %p", distinct.d);

      if (chosen.randomize() !== 1) $fatal(1, "a chosen position failed the call");
      if (chosen.k >= chosen.d.size() || chosen.d[chosen.k] !== 3)
        $fatal(1, "a chosen position left d[%0d] of %p", chosen.k, chosen.d);

      handed.d.delete();
      if (handed.randomize() !== 1) $fatal(1, "a handed element failed the call");
      if (handed.d.size() == 3 ? (handed.d[2] !== 6 || handed.y !== 6) : handed.y !== 0)
        $fatal(1, "a function was handed %0d beside %p", handed.y, handed.d);

      handed_size.d.delete();
      if (handed_size.randomize() !== 1) $fatal(1, "a handed size failed the call");
      if (handed_size.d.size() < 1) $fatal(1, "a handed size left %p", handed_size.d);

      two_sizes.a = new[2];
      two_sizes.b.delete();
      if (two_sizes.randomize() !== 1) $fatal(1, "a size beside an iterated one failed the call");
      foreach (two_sizes.a[i])
        if (two_sizes.a[i] >= two_sizes.b.size())
          $fatal(1, "%p is not below %0d", two_sizes.a, two_sizes.b.size());

      if (ordered_beside.randomize() !== 1)
        $fatal(1, "an ordered variable beside an iterated size failed the call");
      foreach (ordered_beside.d[i])
        if (ordered_beside.d[i] >= ordered_beside.y)
          $fatal(1, "%p is not below %0d", ordered_beside.d, ordered_beside.y);

      rows.d.delete();
      rows.e[0].delete();
      rows.f.delete();
      if (rows.randomize() !== 1) $fatal(1, "an array of arrays failed the call");
      if (!(5 inside {rows.d}) || !(5 inside {rows.e}))
        $fatal(1, "5 is in neither %p nor %p", rows.d, rows.e);
      if (rows.f[0].size() > 2) $fatal(1, "unique left %p", rows.f);

      dropped.d = new[2];
      if (dropped.randomize() !== 1) $fatal(1, "a dropped row failed the call");
      foreach (dropped.d[i])
        if (dropped.d[i].size() > 9) $fatal(1, "a row became %0d long", dropped.d[i].size());

      unique_row.f.delete();
      if (unique_row.randomize() !== 1) $fatal(1, "unique over a row failed the call");
      if (unique_row.f.size() !== 2 || unique_row.f[1][0] == unique_row.f[1][1] ||
          unique_row.f[1][0] == unique_row.f[1][2] || unique_row.f[1][1] == unique_row.f[1][2])
        $fatal(1, "unique over a row left %p", unique_row.f);
    end
    $display("All checks passed");
  end
endmodule
