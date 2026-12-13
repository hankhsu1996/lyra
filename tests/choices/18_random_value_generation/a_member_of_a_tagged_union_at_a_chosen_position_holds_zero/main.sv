// A read of a tagged union's member that its tag does not name is a run-time
// error (LRM 11.9), and a constraint meeting one fails the call, as any error
// its evaluation meets does where nothing guards it (LRM 18.5.12): the call
// answers 0, changes nothing, and the run goes on. A guard keeping the read
// from being evaluated keeps the error from being met. A union the call
// chooses -- an element at a position the call chooses, an operand of `?:`
// whose condition the solver decides -- has no tag a guard can test before the
// answer exists, as a handle at such a position has no object to test. Lyra
// gives such a member the value zero where the tag the answer reaches names
// another, packed or unpacked, in an unpacked or a packed array, and in a soft
// constraint too, so an answer may take that position where the constraint
// holds of zero. A union an operand computed first reads (LRM 18.5.11) is read
// once what chooses it is chosen, with its tag held. A union inside a packed
// structure the call chooses is part of what it chooses (LRM 18.4), directly,
// as an element of a packed array, or as a member of another such union: the
// call chooses its tag, and a member of it names bits of the structure
// whatever the tag held before the call, so a disable names them and a
// function handed the member waits for the structure to be chosen.
module Top;
  typedef union tagged packed {
    bit [3:0] a;
    bit [3:0] b;
  } packed_t;

  typedef union tagged {
    int a;
    int b;
  } unpacked_t;

  typedef union tagged packed {
    packed_t inner;
    bit [3:0] other;
  } outer_t;

  typedef struct packed {
    packed_t u;
    packed_t [1:0] us;
    outer_t o;
  } holder_t;

  function automatic int widened(bit [3:0] v);
    return v;
  endfunction

  class InStructure;
    rand holder_t s;
    constraint c {
      soft s.u.a == 3;
      soft s.us[1].a == 4;
      soft s.o.inner.a == 5;
    }
  endclass

  class Handed;
    rand holder_t s;
    rand int y;
    constraint c {
      s.u.a == 3;
      y == widened(s.u.a);
    }
  endclass

  class InArray;
    packed_t items[4];
    rand bit [1:0] k;
    constraint c { items[k].a == 0; }
    function new();
      foreach (items[n]) items[n] = n == 2 ? tagged b 5 : tagged a 5;
    endfunction
  endclass

  class InPackedArray;
    packed_t [3:0] items;
    rand bit [1:0] k;
    constraint c { items[k].a == 0; }
    function new();
      for (int n = 0; n < 4; n++) items[n] = n == 1 ? tagged b 5 : tagged a 5;
    endfunction
  endclass

  class Unpacked;
    unpacked_t items[4];
    rand bit [1:0] k;
    constraint c { items[k].a == 0; }
    function new();
      foreach (items[n]) items[n] = n == 3 ? tagged b 5 : tagged a 5;
    endfunction
  endclass

  class Selected;
    packed_t first = tagged a 5;
    packed_t second = tagged b 5;
    rand bit pick;
    constraint c { (pick ? first : second).a == 0; }
  endclass

  class Preferred;
    packed_t items[4];
    rand bit [1:0] k;
    constraint c { soft items[k].a == 0; }
    function new();
      foreach (items[n]) items[n] = n == 0 ? tagged b 5 : tagged a 5;
    endfunction
  endclass

  class Held;
    packed_t u = tagged a 6;
    unpacked_t uu = tagged a 11;
    rand bit [3:0] y;
    rand int z;
    constraint c {
      y == u.a;
      z == uu.a;
    }
  endclass

  class Guarded;
    packed_t u = tagged b 7;
    bit use_a;
    rand bit [3:0] y;
    constraint c {
      (use_a && u.a == 2) -> y == 1;
      y == 9;
    }
  endclass

  class ComputedFirst;
    unpacked_t first = tagged a 21;
    unpacked_t second = tagged b 22;
    rand bit pick;
    rand int y;
    constraint c {
      pick == 1;
      y == (pick ? first : second).a;
    }
  endclass

  initial begin
    InArray in_array;
    InPackedArray in_packed_array;
    Unpacked unpacked;
    Selected selected;
    Preferred preferred;
    Held held;
    Guarded guarded;
    ComputedFirst computed_first;
    InStructure in_structure;
    Handed handed;
    packed_t named_a;
    packed_t named_in_array;
    outer_t named_inner;
    int answered;
    int freed;
    int freed_in_array;
    int freed_inner;
    in_array = new;
    in_packed_array = new;
    unpacked = new;
    selected = new;
    preferred = new;
    held = new;
    guarded = new;
    computed_first = new;
    in_structure = new;
    handed = new;
    for (int n = 0; n < 10; n++) begin
      answered = in_array.randomize();
      if (answered !== 1) $fatal(1, "an array's call answered %0d", answered);
      if (in_array.k !== 2) $fatal(1, "an array's index is %0d", in_array.k);

      answered = in_packed_array.randomize();
      if (answered !== 1) $fatal(1, "a packed array's call answered %0d", answered);
      if (in_packed_array.k !== 1)
        $fatal(1, "a packed array's index is %0d", in_packed_array.k);

      answered = unpacked.randomize();
      if (answered !== 1) $fatal(1, "an unpacked union's call answered %0d", answered);
      if (unpacked.k !== 3) $fatal(1, "an unpacked union's index is %0d", unpacked.k);

      answered = selected.randomize();
      if (answered !== 1) $fatal(1, "a selected union's call answered %0d", answered);
      if (selected.pick !== 0) $fatal(1, "a selected union's pick is %0d", selected.pick);

      preferred.k = 3;
      answered = preferred.randomize();
      if (answered !== 1) $fatal(1, "a soft constraint's call answered %0d", answered);
      if (preferred.k !== 0) $fatal(1, "a soft constraint's index is %0d", preferred.k);
    end

    answered = held.randomize();
    if (answered !== 1) $fatal(1, "a held tag's call answered %0d", answered);
    if (held.y !== 6 || held.z !== 11)
      $fatal(1, "a held tag's members read %0d %0d", held.y, held.z);
    held.u = tagged b 6;
    held.y = 3;
    answered = held.randomize();
    if (answered !== 0) $fatal(1, "a packed union against its tag answered %0d", answered);
    if (held.y !== 3) $fatal(1, "a failed call changed y to %0d", held.y);
    held.u = tagged a 6;
    held.uu = tagged b 11;
    held.z = 4;
    answered = held.randomize();
    if (answered !== 0)
      $fatal(1, "an unpacked union against its tag answered %0d", answered);
    if (held.z !== 4) $fatal(1, "a failed call changed z to %0d", held.z);

    guarded.use_a = 0;
    answered = guarded.randomize();
    if (answered !== 1) $fatal(1, "a guarded read answered %0d", answered);
    if (guarded.y !== 9) $fatal(1, "a guarded read chose %0d", guarded.y);
    guarded.use_a = 1;
    answered = guarded.randomize();
    if (answered !== 0) $fatal(1, "an unguarded read answered %0d", answered);

    computed_first.pick = 0;
    answered = computed_first.randomize();
    if (answered !== 1) $fatal(1, "a union computed first answered %0d", answered);
    if (computed_first.y !== 21)
      $fatal(1, "a union computed first read %0d", computed_first.y);

    named_a = tagged a 3;
    named_in_array = tagged a 4;
    named_inner = tagged inner (tagged a 5);
    in_structure.s.u = tagged b 1;
    answered = in_structure.randomize();
    if (answered !== 1) $fatal(1, "a structure's call answered %0d", answered);
    if (in_structure.s.u !== named_a) $fatal(1, "a structure's soft constraint went unmet");
    if (in_structure.s.us[1] !== named_in_array)
      $fatal(1, "a soft constraint through a packed array went unmet");
    if (in_structure.s.o !== named_inner)
      $fatal(1, "a soft constraint through a union in a union went unmet");
    freed = 0;
    freed_in_array = 0;
    freed_inner = 0;
    for (int n = 0; n < 16; n++) begin
      in_structure.s.u = tagged b 1;
      answered = in_structure.randomize() with {
        disable soft s.u.a;
        disable soft s.us[1].a;
        disable soft s.o.inner.a;
      };
      if (answered !== 1) $fatal(1, "a structure's disable answered %0d", answered);
      if (in_structure.s.u !== named_a) freed++;
      if (in_structure.s.us[1] !== named_in_array) freed_in_array++;
      if (in_structure.s.o !== named_inner) freed_inner++;
    end
    if (freed == 0) $fatal(1, "a disable through a structure's union dropped nothing");
    if (freed_in_array == 0) $fatal(1, "a disable through a packed array dropped nothing");
    if (freed_inner == 0) $fatal(1, "a disable through a union in a union dropped nothing");

    handed.s.u = tagged b 1;
    answered = handed.randomize();
    if (answered !== 1) $fatal(1, "a member handed to a function answered %0d", answered);
    if (handed.y !== 3) $fatal(1, "a function handed a member returned %0d", handed.y);
    $display("All checks passed");
  end
endmodule
