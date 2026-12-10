// A shallow copy (LRM 8.12) is an object of the class of the object it
// copies, whatever class the handle names it as: one copied through a handle
// of a class it extends, of an abstract class, or of an interface class it
// implements (LRM 8.26) is of its own class, with the properties of every
// class of its lineage, those declared in a package included. The object is
// allocated with no constructor called and no initializer run. An object of a
// class of instances is of a run-time class (LRM 6.22, 8.25), and its copy is
// of the same one. The handle being copied is evaluated once.
package base_pkg;
  int constructions;
  int initializations;

  function automatic int counted_initial();
    initializations++;
    return 7;
  endfunction

  virtual class Shape;
    int id = counted_initial();
    string tag;
    function new();
      constructions++;
    endfunction
    pure virtual function string kind();
  endclass
endpackage

interface class Named;
  pure virtual function string name();
endclass

class Square extends base_pkg::Shape implements Named;
  int side;
  virtual function string kind();
    return "square";
  endfunction
  virtual function string name();
    return $sformatf("square %0d", side);
  endfunction
  function Square copy_of_this();
    Square made;
    made = new this;
    return made;
  endfunction
endclass

class ColoredSquare extends Square;
  string color;
  virtual function string kind();
    return "colored square";
  endfunction
endclass

class Box #(type T = int);
  T held;
endclass

module Top;
  int calls;
  int marker = 42;
  int checks_done;

  // A class this instance declares is a type of the instance (LRM 6.22).
  class Local;
    static int shared;
    int own;
    function int instance_value();
      return marker;
    endfunction
  endclass

  function automatic base_pkg::Shape counted(base_pkg::Shape s);
    calls++;
    return s;
  endfunction

  function automatic string kind_of(base_pkg::Shape s);
    return s.kind();
  endfunction

  initial begin
    automatic ColoredSquare original = new;
    automatic base_pkg::Shape as_shape;
    automatic Named as_named;
    automatic base_pkg::Shape copied;
    automatic Named copied_named;
    automatic ColoredSquare back;
    automatic int constructions_before;
    automatic int initializations_before;

    original.id = 3;
    original.tag = "t";
    original.side = 4;
    original.color = "red";
    constructions_before = base_pkg::constructions;
    initializations_before = base_pkg::initializations;

    // Through a handle of an abstract class it extends, declared in a package.
    as_shape = original;
    copied = new as_shape;
    if (copied === original) $fatal(1, "the copy is the object it copied");
    if (copied.kind() != "colored square")
      $fatal(1, "a copy through a base handle is a %s", copied.kind());
    if (!$cast(back, copied)) $fatal(1, "a copy through a base handle is not of the object's class");
    if (back.id != 3 || back.tag != "t" || back.side != 4 || back.color != "red")
      $fatal(1, "a copy through a base handle holds id=%0d tag=%s side=%0d color=%s",
             back.id, back.tag, back.side, back.color);

    // Through an interface class handle.
    as_named = original;
    copied_named = new as_named;
    if (copied_named.name() != "square 4")
      $fatal(1, "a copy through an interface class handle answered %s", copied_named.name());
    if (!$cast(back, copied_named)) $fatal(1, "a copy through an interface class handle changed class");
    if (back === original) $fatal(1, "a copy through an interface class handle is the object");

    // Of `this`, in a method.
    back = null;
    if (!$cast(back, original.copy_of_this())) $fatal(1, "a copy of this changed class");
    if (back === original || back.color != "red") $fatal(1, "a copy of this is not a copy");

    // Of a call's result: the call runs once.
    calls = 0;
    copied = new counted(original);
    if (kind_of(copied) != "colored square")
      $fatal(1, "a copy of a call's result is of another class");
    if (calls != 1) $fatal(1, "the copied handle was evaluated %0d times", calls);

    // No constructor and no initializer ran for any of them.
    if (base_pkg::constructions != constructions_before)
      $fatal(1, "a copy ran a constructor");
    if (base_pkg::initializations != initializations_before)
      $fatal(1, "a copy ran a property's initializer");
    checks_done++;
  end

  // A specialization of a parameterized class.
  initial begin
    automatic Box #(string) a = new;
    automatic Box #(string) b;
    a.held = "boxed";
    b = new a;
    if (b.held != "boxed") $fatal(1, "a specialization's copy holds \"%s\"", b.held);
    b.held = "other";
    if (a.held != "boxed") $fatal(1, "writing a specialization's copy wrote its source");
    checks_done++;
  end

  // A class of this instance: the copy reaches the same instance and statics.
  initial begin
    automatic Local a = new;
    automatic Local b;
    a.own = 5;
    Local::shared = 6;
    b = new a;
    if (b.own != 5) $fatal(1, "a copy of a class of an instance holds own=%0d", b.own);
    if (b.instance_value() != 42)
      $fatal(1, "a copy of a class of an instance reached marker=%0d", b.instance_value());
    b.shared = 7;
    if (Local::shared != 7) $fatal(1, "a copy reached another static property");
    checks_done++;
  end

  final begin
    if (checks_done !== 3) $fatal(1, "%0d of 3 groups of checks ran", checks_done);
    $display("All checks passed");
  end
endmodule
