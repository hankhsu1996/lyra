// $ in a queue's index names the queue's last element wherever the index is
// written (LRM 7.10), a declaration's initializer (LRM 6.8, 10.5) as much as a
// statement: alone, within an index expression, as a bound of a slice, and in
// an index within an index, where each $ names the last element of the queue it
// indexes. The declaration may stand in a module, a package, an interface, a
// generate block, a class or a block. Each initializer fills the queue it reads
// itself, so nothing here follows from which initializer runs first.
package Shared;
  int values [$];

  function automatic bit filled();
    values = '{1, 2, 3};
    return 1'b1;
  endfunction

  int last = filled() ? values[$] : 0;
endpackage

interface Bus;
  int values [$];

  function automatic bit filled();
    values = '{4, 5};
    return 1'b1;
  endfunction

  int last = filled() ? values[$] : 0;
endinterface

module Top;
  class Held;
    static int values [$];

    static function bit filled();
      values = '{6, 7};
      return 1'b1;
    endfunction

    static int last = filled() ? values[$] : 0;
    int before_last = filled() ? values[$-1] : 0;
  endclass

  Bus bus ();

  int values [$];
  int places [$];

  function automatic bit filled();
    values = '{10, 20, 30, 40};
    places = '{3, 0, 2};
    return 1'b1;
  endfunction

  int last = filled() ? values[$] : 0;
  int before_last = filled() ? values[$-1] : 0;
  int tail [$] = filled() ? values[$-1:$] : values[0:0];
  int through_a_place = filled() ? values[places[$]] : 0;
  int beside_a_place = filled() ? values[$-places[$]] : 0;

  if (1) begin : inner
    int last = filled() ? values[$] : 0;
  end

  int in_a_block = 0;

  initial begin
    static int block_last = filled() ? values[$] : 0;
    in_a_block = block_last;
  end

  final begin
    Held held;
    held = new;
    if (last !== 40) $fatal(1, "last was %0d, expected 40", last);
    if (before_last !== 30)
      $fatal(1, "before_last was %0d, expected 30", before_last);
    if (tail.size() !== 2 || tail[0] !== 30 || tail[1] !== 40)
      $fatal(1, "tail was %p, expected 30 and 40", tail);
    if (through_a_place !== 30)
      $fatal(1, "through_a_place was %0d, expected 30", through_a_place);
    if (beside_a_place !== 20)
      $fatal(1, "beside_a_place was %0d, expected 20", beside_a_place);
    if (inner.last !== 40)
      $fatal(1, "inner.last was %0d, expected 40", inner.last);
    if (in_a_block !== 40)
      $fatal(1, "in_a_block was %0d, expected 40", in_a_block);
    if (Shared::last !== 3)
      $fatal(1, "Shared::last was %0d, expected 3", Shared::last);
    if (bus.last !== 5) $fatal(1, "bus.last was %0d, expected 5", bus.last);
    if (Held::last !== 7)
      $fatal(1, "Held::last was %0d, expected 7", Held::last);
    if (held.before_last !== 6)
      $fatal(1, "held.before_last was %0d, expected 6", held.before_last);
    $display("All checks passed");
  end
endmodule
