// An object a static declaration initializer creates is seeded with the next
// random value of the initialization RNG of the package the declaration occurs
// in (LRM 18.14.1). A package has one such RNG, and a specialization of a class
// it declares is no package of its own (LRM 8.25), so the objects that the
// static properties of several specializations start with, and the one a
// variable of the package does, take values of one RNG after one another: each
// is seeded apart from the others.
package Items;
  class Item;
    rand bit [63:0] low;
    rand bit [63:0] high;
  endclass

  class Kept #(
      type T = int,
      int Tag = 0
  );
    static Item item = new;
  endclass

  Item own = new;
endpackage

module Top;
  import Items::*;

  Item items[5];

  initial begin
    items = '{own, Kept#(int, 0)::item, Kept#(int, 1)::item, Kept#(string, 0)::item,
              Kept#(string, 1)::item};
    foreach (items[i]) if (!items[i].randomize()) $fatal(1, "item %0d failed", i);
    foreach (items[i])
      foreach (items[j])
        if (i < j && items[i].low == items[j].low && items[i].high == items[j].high)
          $fatal(1, "items %0d and %0d were seeded alike", i, j);
    $display("All checks passed");
  end
endmodule
