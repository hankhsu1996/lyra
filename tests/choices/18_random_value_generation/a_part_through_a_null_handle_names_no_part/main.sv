// An ordering and a `disable soft` name parts of random variables and create
// no constraint (LRM 18.5.9, 18.5.13.2), and the standard does not say what
// one naming a part through a handle that is null does: a null handle names no
// object (LRM 8.4), and LRM 18.5.12 speaks of evaluating a constraint's
// expression. Lyra reads such a name as naming no part, so the ordering orders
// nothing and the disable discards nothing, whether the handle is reached
// before the array the part lies in or past it. A position the part is
// selected at that cannot be evaluated is another matter, which fails the call
// as any evaluation error does.
module Top;
  class Item;
    rand bit [3:0] x;
    rand bit [3:0] a[4];
  endclass

  class Ordered;
    rand Item h;
    rand bit [3:0] y;
    constraint c { solve h.x before y; y < 8; }
  endclass

  class Disabled;
    rand Item h;
    rand bit [3:0] y;
    constraint c { soft y == 2; disable soft h.x; }
  endclass

  class BeforeArray;
    rand Item h;
    rand bit [1:0] k;
    rand bit [3:0] y;
    constraint c {
      solve h.a[k] before y;
      soft y == 5;
      disable soft h.a[k];
    }
  endclass

  class PastArray;
    rand Item items[2];
    rand bit [3:0] y;
    constraint c {
      solve items[1].x before y;
      soft y == 6;
      disable soft items[1].x;
    }
    function new();
      items[0] = new;
    endfunction
  endclass

  initial begin
    Ordered o;
    Disabled d;
    BeforeArray b;
    PastArray pa;
    int answered;

    o = new;
    answered = o.randomize();
    if (answered !== 1) $fatal(1, "an ordering: randomize answered %0d", answered);
    if (!(o.y < 8)) $fatal(1, "an ordering: y is %0d", o.y);

    d = new;
    answered = d.randomize();
    if (answered !== 1) $fatal(1, "a disable: randomize answered %0d", answered);
    if (d.y !== 2) $fatal(1, "a disable discarded y == 2, y is %0d", d.y);

    b = new;
    answered = b.randomize();
    if (answered !== 1) $fatal(1, "a handle before the array: randomize answered %0d", answered);
    if (b.y !== 5) $fatal(1, "a handle before the array: y is %0d", b.y);

    pa = new;
    answered = pa.randomize();
    if (answered !== 1) $fatal(1, "a handle past the array: randomize answered %0d", answered);
    if (pa.y !== 6) $fatal(1, "a handle past the array: y is %0d", pa.y);

    $display("All checks passed");
  end
endmodule
