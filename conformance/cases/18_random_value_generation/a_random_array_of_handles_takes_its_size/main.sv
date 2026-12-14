// The size of a random dynamic array or queue of class handles is the call's
// to choose like any other (LRM 18.4). The call allocates no object: an
// element the array keeps keeps its object, whose random variables are chosen,
// and an element the array gains is null. The objects the call reaches are
// those its elements name under the size it chooses, so an object at a
// position the size drops brings no constraint, even one nothing satisfies.
module Top;
  class Inner;
    rand bit [3:0] v;
    bit broken = 0;
    constraint c { !broken; }
  endclass

  class Outer;
    rand Inner arr[];
    rand Inner que[$];
    int wanted = 3;
    constraint s {
      arr.size() == wanted;
      que.size() == wanted;
    }
  endclass

  initial begin
    static Outer outer = new;
    Inner kept;
    Inner dropped;
    int answered;

    answered = outer.randomize();
    if (answered !== 1) $fatal(1, "growing an array of handles answered %0d", answered);
    if (outer.arr.size() !== 3 || outer.que.size() !== 3)
      $fatal(1, "the arrays hold %0d and %0d", outer.arr.size(), outer.que.size());
    foreach (outer.arr[i]) if (outer.arr[i] != null) $fatal(1, "arr[%0d] was allocated", i);
    foreach (outer.que[i]) if (outer.que[i] != null) $fatal(1, "que[%0d] was allocated", i);

    kept = new;
    dropped = new;
    dropped.broken = 1;
    outer.arr = '{kept, null, dropped};
    outer.que = '{kept, null, dropped};
    outer.wanted = 2;
    kept.v = 0;
    for (int n = 0; n < 16 && kept.v == 0; n++) begin
      answered = outer.randomize();
      if (answered !== 1) $fatal(1, "shrinking an array of handles answered %0d", answered);
    end
    if (outer.arr.size() !== 2 || outer.que.size() !== 2)
      $fatal(1, "the arrays hold %0d and %0d", outer.arr.size(), outer.que.size());
    if (outer.arr[0] !== kept || outer.que[0] !== kept) $fatal(1, "a kept object was replaced");
    if (kept.v == 0) $fatal(1, "a kept object was never randomized");
    $display("All checks passed");
  end
endmodule
