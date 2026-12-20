// rand_mode() on an array sets the mode of each of its elements (LRM 18.8),
// and the standard gives the mode of a new element only for a dynamic array or
// a queue a resize grows (LRM 18.4). It says nothing of an entry an
// associative array gains after the call. Lyra keeps the array's own mode for
// such an entry, as the array as a whole was last switched, so an entry added
// after the array was switched off is held, and one added after it was
// switched on again is chosen.
module Top;
  class Table;
    rand bit [7:0] entries[int];
  endclass

  initial begin
    Table t;
    int moved;
    t = new;
    t.entries[1] = 77;
    t.entries.rand_mode(0);
    t.entries[2] = 77;
    if (t.entries[2].rand_mode() !== 0)
      $fatal(1, "an entry added after its array was switched off answered %0d",
             t.entries[2].rand_mode());
    for (int i = 0; i < 4; i++) begin
      void'(t.randomize());
      if (t.entries[1] !== 77 || t.entries[2] !== 77)
        $fatal(1, "an entry of an array switched off was chosen");
    end

    t.entries.rand_mode(1);
    t.entries[3] = 77;
    moved = 0;
    for (int i = 0; i < 4; i++) begin
      void'(t.randomize());
      if (t.entries[3] != 77) moved++;
      t.entries[3] = 77;
    end
    if (moved === 0)
      $fatal(1, "an entry added after its array was switched on was never chosen");
    $display("All checks passed");
  end
endmodule
