// The size of a random dynamic array or queue is solved before a `foreach` or
// a reduction over its elements, with that size held (LRM 18.5.7.1), and
// a set of constraints is their conjunction (LRM 18.5), so a size joined by
// `&&` to a constraint over the elements is a size constraint of its own --
// written alone, under an implication or under an `if` -- and so is one that a
// reduction or a `foreach` reads after (LRM 18.5.7.2). A size no constraint
// reaches but a soft one the answer discards leaves the array as long as it
// was (LRM 18.4), and an expression that mixes a size and the elements in a
// disjunction holds however the call answers it.
module Top;
  class Joined;
    rand bit [3:0] q[$];
    constraint c { q.size() == 4 && q.sum() with (int'(item)) == 9; }
  endclass

  class Apart;
    rand bit [3:0] q[$];
    constraint c { q.size() == 4; q.sum() with (int'(item)) == 9; }
  endclass

  class Implied;
    bit on = 1;
    rand bit [3:0] d[];
    constraint c { on -> (d.size() == 3 && d.sum() with (int'(item)) == 20); }
  endclass

  class Conditioned;
    bit on = 1;
    rand bit [7:0] d[];
    constraint c {
      if (on) d.size() == 5 && d.xor() == 8'h5a;
      else d.size() == 1;
    }
  endclass

  class Iterated;
    rand bit [7:0] d[];
    rand int n;
    constraint c {
      n inside {[2:4]} && d.size() == n;
      foreach (d[i]) d[i] == i + 1;
    }
  endclass

  class Discarded;
    rand bit [3:0] d[];
    rand bit [3:0] x;
    constraint c {
      soft (d.size() == 3 && x == 0);
      x == 1;
    }
  endclass

  class Mixed;
    rand bit [3:0] q[$];
    rand bit [3:0] x;
    constraint c {
      (q.size() == 2 && q.sum() with (int'(item)) == 5) || x == 1;
      q.size() <= 3;
    }
  endclass

  initial begin
    Joined j;
    Apart a;
    Implied im;
    Conditioned co;
    Iterated it;
    Discarded di;
    Mixed mi;
    int answered;
    int sum;
    bit [7:0] parity;

    a = new;
    answered = a.randomize();
    if (answered !== 1) $fatal(1, "apart: randomize answered %0d", answered);
    if (a.q.size() !== 4) $fatal(1, "apart: the queue holds %0d", a.q.size());

    j = new;
    answered = j.randomize();
    if (answered !== 1) $fatal(1, "joined: randomize answered %0d", answered);
    if (j.q.size() !== 4) $fatal(1, "joined: the queue holds %0d", j.q.size());
    sum = 0;
    foreach (j.q[i]) sum += j.q[i];
    if (sum !== 9) $fatal(1, "joined: the elements sum to %0d", sum);

    im = new;
    answered = im.randomize();
    if (answered !== 1) $fatal(1, "implied: randomize answered %0d", answered);
    if (im.d.size() !== 3) $fatal(1, "implied: the array holds %0d", im.d.size());
    sum = 0;
    foreach (im.d[i]) sum += im.d[i];
    if (sum !== 20) $fatal(1, "implied: the elements sum to %0d", sum);

    co = new;
    answered = co.randomize();
    if (answered !== 1) $fatal(1, "conditioned: randomize answered %0d", answered);
    if (co.d.size() !== 5) $fatal(1, "conditioned: the array holds %0d", co.d.size());
    parity = 0;
    foreach (co.d[i]) parity ^= co.d[i];
    if (parity !== 8'h5a) $fatal(1, "conditioned: the elements xor to %h", parity);
    co.on = 0;
    answered = co.randomize();
    if (answered !== 1) $fatal(1, "the else: randomize answered %0d", answered);
    if (co.d.size() !== 1) $fatal(1, "the else: the array holds %0d", co.d.size());

    it = new;
    answered = it.randomize();
    if (answered !== 1) $fatal(1, "iterated: randomize answered %0d", answered);
    if (it.d.size() !== it.n || it.n < 2 || it.n > 4)
      $fatal(1, "iterated: the array holds %0d for n %0d", it.d.size(), it.n);
    foreach (it.d[i]) if (it.d[i] !== i + 1) $fatal(1, "iterated: d[%0d] is %0d", i, it.d[i]);

    di = new;
    di.d = new[2];
    answered = di.randomize();
    if (answered !== 1) $fatal(1, "discarded: randomize answered %0d", answered);
    if (di.x !== 1) $fatal(1, "discarded: x is %0d", di.x);
    if (di.d.size() !== 2) $fatal(1, "discarded: the array was resized to %0d", di.d.size());

    mi = new;
    answered = mi.randomize();
    if (answered !== 1) $fatal(1, "mixed: randomize answered %0d", answered);
    sum = 0;
    foreach (mi.q[i]) sum += mi.q[i];
    if (!((mi.q.size() == 2 && sum == 5) || mi.x == 1))
      $fatal(1, "mixed: the queue holds %0d summing to %0d with x %0d", mi.q.size(), sum, mi.x);

    $display("All checks passed");
  end
endmodule
