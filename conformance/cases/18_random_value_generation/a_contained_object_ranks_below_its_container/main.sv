// Soft constraints in an object a random handle contains rank below every
// constraint of the object containing it, and among contained objects those
// whose handle is declared later rank higher; an object two handles contain
// ranks with the later one (LRM 18.5.13.1). So of two soft constraints that
// conflict, the container's holds over the contained object's, and a disable
// in the container discards the contained object's (LRM 18.5.13.2), as one
// stated later in a class discards one stated before it.
module Top;
  class Leaf;
    rand bit [3:0] v;
    constraint c { soft v == 5; }
  endclass

  class Outranking;
    rand Leaf leaf;
    constraint c { soft leaf.v == 3; }
    function new();
      leaf = new;
    endfunction
  endclass

  class Dropping;
    rand Leaf leaf;
    constraint c { disable soft leaf.v; }
    function new();
      leaf = new;
    endfunction
  endclass

  class One;
    rand Leaf leaf;
    constraint c { soft leaf.v == 1; }
  endclass

  class Two;
    rand Leaf leaf;
    constraint c { soft leaf.v == 2; }
  endclass

  class OneThenTwo;
    rand One one;
    rand Two two;
    function new(Leaf shared);
      one = new;
      two = new;
      one.leaf = shared;
      two.leaf = shared;
    endfunction
  endclass

  class TwoThenOne;
    rand Two two;
    rand One one;
    function new(Leaf shared);
      one = new;
      two = new;
      one.leaf = shared;
      two.leaf = shared;
    endfunction
  endclass

  int calls;
  int outranked;
  int dropped_five;
  int later_two;
  int later_one;

  initial begin
    Outranking o;
    Dropping d;
    OneThenTwo a;
    TwoThenOne b;
    Leaf first_shared;
    Leaf second_shared;
    o = new;
    d = new;
    first_shared = new;
    second_shared = new;
    a = new(first_shared);
    b = new(second_shared);
    calls = -1;
    outranked = -1;
    dropped_five = -1;
    later_two = -1;
    later_one = -1;

    calls = 0;
    outranked = 0;
    dropped_five = 0;
    later_two = 0;
    later_one = 0;
    for (int n = 0; n < 320; n++) begin
      calls += o.randomize();
      if (o.leaf.v == 3) outranked++;
      calls += d.randomize();
      if (d.leaf.v == 5) dropped_five++;
      calls += a.randomize();
      if (a.one.leaf.v == 2) later_two++;
      calls += b.randomize();
      if (b.one.leaf.v == 1) later_one++;
    end

    if (calls !== 1280) $fatal(1, "%0d of 1280 calls succeeded", calls);
    if (outranked !== 320)
      $fatal(1, "the container's soft held %0d times in 320", outranked);
    // Discarded, v is uniform over 16 values: about 20 of 320.
    if (dropped_five > 60)
      $fatal(1, "the contained soft held %0d times in 320", dropped_five);
    if (later_two !== 320)
      $fatal(1, "the later handle's soft held %0d times in 320", later_two);
    if (later_one !== 320)
      $fatal(1, "the later handle's soft held %0d times in 320", later_one);
    $display("All checks passed");
  end
endmodule
