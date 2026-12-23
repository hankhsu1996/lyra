// A property that is a bounded queue never holds an element past its bound (LRM
// 7.10.5), and a method may write one before the class's own constructor gives
// it its value: called by an argument's default, or by the constructor of the
// class extended, which runs the method of the object's own class (LRM 8.7,
// 8.20). A shallow copy (LRM 8.12) runs no constructor and its properties are
// bounded all the same. So the bound is the property's from the moment the
// object is there, whether the property is the queue itself or a structure or
// an array holding one, and whether the class is a module's, one of a module
// each instance gives another bound, or a package's that another unit extends.
package shapes;
  class Base;
    int first [$:1];
    function new();
      fill();
    endfunction
    virtual function void fill();
      first = '{1, 2, 3};
    endfunction
  endclass
endpackage

module Bounded #(
    int P = 1
);
  class Outer extends shapes::Base;
    int second [$:P];
    static int shared [$:P];
    virtual function void fill();
      first = '{1, 2, 3, 4, 5};
      second = '{1, 2, 3, 4, 5};
      Top.first_seen = first.size();
      Top.second_seen = second.size();
    endfunction
  endclass

  task automatic check();
    automatic Outer made = new;
    automatic Outer copied;
    if (Top.first_seen !== 2 || Top.second_seen !== P + 1)
      $fatal(1, "bounds 1 and %0d held %0d and %0d while constructed", P, Top.first_seen,
             Top.second_seen);
    copied = new made;
    copied.first = '{1, 2, 3, 4, 5};
    copied.second = '{1, 2, 3, 4, 5};
    if (copied.first.size() !== 2 || copied.second.size() !== P + 1)
      $fatal(1, "a copy of bounds 1 and %0d held %0d and %0d", P, copied.first.size(),
             copied.second.size());
    Outer::shared = '{1, 2, 3, 4, 5};
    if (Outer::shared.size() !== P + 1)
      $fatal(1, "a static property of bound %0d held %0d", P, Outer::shared.size());
  endtask
endmodule

module Top;
  int first_seen;
  int second_seen;

  typedef int bounded_q [$:1];
  typedef struct {
    string name = "a name long enough to be kept apart from the string holding it";
    bounded_q held;
  } holder_t;

  class Leaf;
    bounded_q plain;
    bounded_q fixed [2];
    bounded_q dynamic_rows [];
    bounded_q keyed [string];
    bounded_q rows [$];
    holder_t holder;
    holder_t holders [2];
    int unlimited [$];
    int count;

    function new(int c = filled());
      count = c;
    endfunction

    // How many elements each bounded queue holds once written past its bound,
    // a decimal digit for each.
    virtual function int filled();
      plain = '{1, 2, 3};
      fixed[1] = '{1, 2, 3};
      dynamic_rows = new[1];
      dynamic_rows[0] = '{1, 2, 3};
      keyed["a"] = '{1, 2, 3};
      rows.push_back('{1, 2, 3});
      holder.held = '{1, 2, 3};
      holders[1].held = '{1, 2, 3};
      unlimited = '{1, 2, 3};
      return plain.size() * 10000000 + fixed[1].size() * 1000000
          + dynamic_rows[0].size() * 100000 + keyed["a"].size() * 10000
          + rows[$].size() * 1000 + holder.held.size() * 100 + holders[1].held.size() * 10
          + unlimited.size();
    endfunction
  endclass

  Bounded #(1) one ();
  Bounded #(3) three ();

  initial begin
    automatic Leaf leaf = new;
    automatic Leaf copied;
    if (leaf.count !== 22222223)
      $fatal(1, "properties written before the constructor held %0d", leaf.count);
    if (leaf.plain.size() !== 0 || leaf.keyed.size() !== 0 || leaf.unlimited.size() !== 0)
      $fatal(1, "a constructor left what was written before it");
    if (leaf.filled() !== 22222223)
      $fatal(1, "properties written after the constructor held %0d", leaf.filled());

    copied = new leaf;
    if (copied.plain.size() !== 2 || copied.holder.held.size() !== 2
        || copied.holder.name != leaf.holder.name)
      $fatal(1, "a copy held %p", copied.plain);
    if (copied.filled() !== 22222223)
      $fatal(1, "a copy's properties held %0d", copied.filled());

    one.check();
    three.check();
    $display("All checks passed");
  end
endmodule
