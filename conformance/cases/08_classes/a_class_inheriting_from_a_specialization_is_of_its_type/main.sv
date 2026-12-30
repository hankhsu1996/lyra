// Each specialization of a generic class is a type with static properties of
// its own (LRM 8.25). A class that extends one, directly or through another
// class, is of that type and shares its static properties (LRM 8.9, 8.13), and
// a class that implements a specialization of an interface class, itself or
// through what it extends, is of that one (LRM 8.26.2). So a cast (LRM 8.16)
// of an object of either succeeds toward the specialization it inherits from
// and fails toward another of the same generic class.
package P;
  interface class Named #(type T = int);
    pure virtual function int name();
  endclass

  interface class Wider extends Named #(byte);
  endclass

  class Counter #(type T = int);
    static int made;
    int id;
    function new();
      made++;
      id = made;
    endfunction
    function int own_count();
      return made;
    endfunction
  endclass

  class Child extends Counter #(int);
    static int seen = 5;
  endclass

  class Grandchild extends Child;
  endclass

  class Plain;
    int kept = 9;
  endclass

  class Direct implements Named #(int);
    virtual function int name();
      return 1;
    endfunction
  endclass

  class Below extends Direct;
  endclass

  class Through extends Plain implements Wider;
    virtual function int name();
      return 2;
    endfunction
  endclass
endpackage

module Top;
  import P::*;

  int counted = -1;
  int grandchild_id = -1;
  int counted_apart = -1;
  int seen = -1;
  bit back_to_child = 0;
  bit back_to_grandchild = 0;
  bit direct_is_int = 0;
  bit direct_is_byte = 1;
  bit below_is_int = 0;
  bit through_is_byte = 0;
  bit through_is_int = 1;
  bit plain_is_byte = 1;
  int name_through_interface = -1;

  initial begin
    automatic Child child = new;
    automatic Grandchild grandchild = new;
    automatic Counter #(byte) apart = new;
    automatic Counter #(int) up = grandchild;
    automatic Plain plain = new;
    automatic Direct direct = new;
    automatic Below below = new;
    automatic Through through = new;
    automatic Plain through_as_plain = through;
    automatic Named #(int) of_int;
    automatic Named #(byte) of_byte;

    counted = child.own_count();
    grandchild_id = grandchild.id;
    counted_apart = apart.own_count();
    seen = Grandchild::seen;
    back_to_child = $cast(child, up);
    back_to_grandchild = $cast(grandchild, up);
    direct_is_int = $cast(of_int, direct);
    direct_is_byte = $cast(of_byte, direct);
    below_is_int = $cast(of_int, below);
    through_is_int = $cast(of_int, through_as_plain);
    plain_is_byte = $cast(of_byte, plain);
    through_is_byte = $cast(of_byte, through_as_plain);
    if (through_is_byte) name_through_interface = of_byte.name();
  end

  final begin
    if (counted !== 2)
      $fatal(1, "the inherited count was %0d, expected 2", counted);
    if (grandchild_id !== 2)
      $fatal(1, "the second object was number %0d, expected 2", grandchild_id);
    if (counted_apart !== 1)
      $fatal(1, "the other specialization counted %0d, expected 1", counted_apart);
    if (seen !== 5)
      $fatal(1, "the subclass's own static property was %0d, expected 5", seen);
    if (!back_to_child || !back_to_grandchild)
      $fatal(1, "casts back from the specialization answered %b and %b, expected 1 and 1",
             back_to_child, back_to_grandchild);
    if (!direct_is_int || direct_is_byte)
      $fatal(1, "an implementing class was of the two as %b and %b, expected 1 and 0",
             direct_is_int, direct_is_byte);
    if (!below_is_int)
      $fatal(1, "a class extending an implementing one was not of the interface class");
    if (!through_is_byte || through_is_int)
      $fatal(1, "a class implementing through another was of the two as %b and %b, expected 1 and 0",
             through_is_byte, through_is_int);
    if (plain_is_byte)
      $fatal(1, "a class implementing nothing was of an interface class");
    if (name_through_interface !== 2)
      $fatal(1, "the call through the interface class answered %0d, expected 2",
             name_through_interface);
    $display("All checks passed");
  end
endmodule
