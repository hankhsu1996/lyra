// A lineage may pass from one specialization to another, through a class that
// is none, and on to a specialization again (LRM 8.13, 8.25). A method runs
// for the specialization that declares it, whichever class of the lineage the
// object is of: the static properties it changes are that specialization's
// (LRM 8.9), and a type parameter it constructs (LRM 8.7), casts toward (LRM
// 8.16) or calls a static method of (LRM 8.23) is the type that one was given.
// An override calling `super` reaches the next one up (LRM 8.15, 8.20), and a
// static property may start with what a static method of another
// specialization returns.
package P;
  class Item;
  endclass

  class Red extends Item;
    static function int code();
      return 1;
    endfunction
  endclass

  class Green extends Item;
    static function int code();
      return 2;
    endfunction
  endclass

  class Blue extends Item;
    static function int code();
      return 3;
    endfunction
  endclass

  class Coded #(type T = Red);
    static function int hundreds();
      return T::code() * 100;
    endfunction
  endclass

  class Store #(type T = Red);
    static int puts;
    static int first = Coded #(T)::hundreds();
    T kept[$];

    function void put(T item);
      puts++;
      kept.push_back(item);
    endfunction

    function bit accepts(Item item);
      T mine;
      return $cast(mine, item);
    endfunction

    function Item make();
      T made = new;
      return made;
    endfunction

    virtual function string path();
      return $sformatf("store%0d", T::code());
    endfunction
  endclass

  class Checked #(type T = Red) extends Store #(T);
    static int checks;

    function void check_and_put(T item);
      checks++;
      super.put(item);
    endfunction

    virtual function string path();
      return {$sformatf("checked%0d.", T::code()), super.path()};
    endfunction
  endclass

  class GreenOnly extends Checked #(Green);
    virtual function string path();
      return {"green.", super.path()};
    endfunction
  endclass

  class Labeled #(type T = Red) extends GreenOnly;
    static int labels;
    T label;

    function void set_label(T value);
      labels++;
      label = value;
    endfunction

    virtual function string path();
      return {$sformatf("labeled%0d.", T::code()), super.path()};
    endfunction
  endclass
endpackage

module Top;
  import P::*;

  int first_red = -1, first_green = -1;
  int puts_red = -1, puts_green = -1;
  int puts_through_labeled = -1;
  int checks_red = -1, checks_green = -1;
  int labels_red = -1, labels_blue = -1;
  int kept_red = -1, kept_blue = -1;
  bit [3:0] accepted = 'x;
  bit [3:0] made = 'x;
  string path_red, path_green, path_labeled_red, path_labeled_blue;

  initial begin
    automatic Red red = new;
    automatic Green green = new;
    automatic Blue blue = new;
    automatic Checked #(Red) of_red = new;
    automatic Checked #(Green) of_green = new;
    automatic Labeled #(Red) labeled_red = new;
    automatic Labeled #(Blue) labeled_blue = new;
    automatic Store #(Red) as_store_red = of_red;
    automatic Store #(Green) as_store_green = of_green;
    automatic Store #(Green) labeled_red_store = labeled_red;
    automatic Store #(Green) labeled_blue_store = labeled_blue;

    of_red.put(red);
    of_red.check_and_put(red);
    of_green.check_and_put(green);
    labeled_red.put(green);
    labeled_red.set_label(red);
    labeled_blue.check_and_put(green);
    labeled_blue.check_and_put(green);
    labeled_blue.set_label(blue);
    labeled_blue.set_label(blue);

    first_red = Store #(Red)::first;
    first_green = Store #(Green)::first;
    puts_red = Store #(Red)::puts;
    puts_green = Store #(Green)::puts;
    puts_through_labeled = Labeled #(Blue)::puts;
    checks_red = Checked #(Red)::checks;
    checks_green = Checked #(Green)::checks;
    labels_red = Labeled #(Red)::labels;
    labels_blue = Labeled #(Blue)::labels;
    kept_red = labeled_red.kept.size();
    kept_blue = labeled_blue.kept.size();
    accepted = {of_red.accepts(red), of_red.accepts(green),
                labeled_blue.accepts(green), labeled_blue.accepts(blue)};
    made = {of_red.accepts(of_red.make()), of_red.accepts(labeled_blue.make()),
            of_green.accepts(labeled_red.make()), of_green.accepts(of_red.make())};
    path_red = as_store_red.path();
    path_green = as_store_green.path();
    path_labeled_red = labeled_red_store.path();
    path_labeled_blue = labeled_blue_store.path();
  end

  final begin
    if (first_red !== 100 || first_green !== 200)
      $fatal(1, "the static properties started with %0d and %0d, expected 100 and 200",
             first_red, first_green);
    if (puts_red !== 2 || puts_green !== 4)
      $fatal(1, "the stores counted %0d and %0d, expected 2 and 4", puts_red, puts_green);
    if (puts_through_labeled !== 4)
      $fatal(1, "the inherited count was %0d, expected 4", puts_through_labeled);
    if (checks_red !== 1 || checks_green !== 3)
      $fatal(1, "the checks counted were %0d and %0d, expected 1 and 3",
             checks_red, checks_green);
    if (labels_red !== 1 || labels_blue !== 2)
      $fatal(1, "the labels counted were %0d and %0d, expected 1 and 2",
             labels_red, labels_blue);
    if (kept_red !== 1 || kept_blue !== 2)
      $fatal(1, "the objects kept %0d and %0d items, expected 1 and 2", kept_red, kept_blue);
    if (accepted !== 4'b1010)
      $fatal(1, "the casts answered %b, expected 1010", accepted);
    if (made !== 4'b1010)
      $fatal(1, "what was constructed was accepted as %b, expected 1010", made);
    if (path_red != "checked1.store1")
      $fatal(1, "the path of the red one was %s", path_red);
    if (path_green != "checked2.store2")
      $fatal(1, "the path of the green one was %s", path_green);
    if (path_labeled_red != "labeled1.green.checked2.store2")
      $fatal(1, "the path of the one labeled red was %s", path_labeled_red);
    if (path_labeled_blue != "labeled3.green.checked2.store2")
      $fatal(1, "the path of the one labeled blue was %s", path_labeled_blue);
    $display("All checks passed");
  end
endmodule
