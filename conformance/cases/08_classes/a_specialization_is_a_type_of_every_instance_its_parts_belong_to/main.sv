// A specialization is its generic applied to its parameters, and two are one
// type exactly when every parameter matches (LRM 8.25). A type an instance
// declares is unique to that instance (LRM 6.22), and so is a generic class an
// instance declares (LRM 8.25), so a specialization can be a type of several
// instances at once, none enclosing another: a package generic on types two
// interface ports reach, or a module's own generic on a type its port reaches.
// Each such type has its own static properties (LRM 8.25), initialized before
// any initial procedure starts (LRM 10.5) whether or not an object of it is
// ever made, and so has each class declared inside it; every site naming one
// type reaches the same ones, and a cast toward it accepts only objects of that
// type or of a type extending it (LRM 8.16). A `disable` of a block of one
// type's task ends the block in that type's executions alone (LRM 9.6.2). What
// a specialization holds follows the types it was given, compared as types
// (LRM 6.23), even where two are declared by one declaration, and a covergroup
// it embeds counts values of those types (LRM 19.4). A class declared inside a
// module's class is a type of that module's instance, its static properties
// initialized though nothing names it.
package lib;
  class Root;
  endclass

  interface class Tagged #(type T = int);
    pure virtual function int tag();
  endclass

  class Box #(type T = int) extends Root implements Tagged #(T);
    static int made = 0;
    static int ready = 5;
    static int inner_seen;
    static int finished = 0;
    T item;

    function new();
      made = made + 1;
    endfunction

    virtual function int tag();
      return 1;
    endfunction

    static function int see();
      inner_seen = inner_seen + 1;
      return 1;
    endfunction

    class Inner;
      static int seen = see();
    endclass

    task run(int delay);
      begin : work
        #(delay);
        if (delay == 1) disable work;
        #10 finished = finished + 1;
      end
    endtask
  endclass

  class Counted #(type T = int);
    T item;

    covergroup values;
      coverpoint item;
    endgroup

    function new();
      values = new;
    endfunction
  endclass

  class Wrap #(type T = int) extends Box #(T);
  endclass

  class Pair #(type A = int, type B = int);
    localparam bit SAME = type(A) == type(B);
    static int made = 0;
    A a;
    B b;
    bit [(SAME ? 64 : 32)-1:0] data;

    function new();
      made = made + 1;
    endfunction
  endclass
endpackage

interface Port;
  typedef enum logic [1:0] { B0, B1, B2 } narrow_e;
endinterface

interface Wide;
  typedef enum int { A0, A1 } wide_e;
endinterface

module User (Port p, Port other, Wide q);
  class Cell #(type T = int);
    static int made = 0;
    T item;

    function new();
      made = made + 1;
    endfunction
  endclass

  int nested_seen;

  function automatic int see_nested();
    nested_seen = nested_seen + 1;
    return 1;
  endfunction

  class Outer;
    class Inner;
      static int seen = see_nested();
    endclass
  endclass

  typedef lib::Box #(p.narrow_e) box_t;
  typedef lib::Tagged #(p.narrow_e) tagged_t;

  box_t box;
  lib::Wrap #(p.narrow_e) wrap;
  lib::Pair #(p.narrow_e, q.wide_e) mixed;
  lib::Pair #(p.narrow_e, p.narrow_e) same;
  lib::Pair #(p.narrow_e, other.narrow_e) across;
  lib::Counted #(p.narrow_e) counted;
  Cell #(p.narrow_e) own;
  Cell #(other.narrow_e) own_other;
  int ready_at_start = -1;

  initial begin
    ready_at_start = lib::Box #(other.narrow_e)::ready;
    box = new;
    wrap = new;
    mixed = new;
    same = new;
    across = new;
    counted = new;
    own = new;
    own_other = new;
    box.item = p.B2;
    mixed.a = p.B1;
    mixed.b = q.A1;
    own.item = p.B2;
    counted.item = p.B2;
    counted.values.sample();
  end

  function automatic int is_box(lib::Root r);
    box_t as_box;
    return $cast(as_box, r);
  endfunction

  function automatic int is_tagged(lib::Root r);
    tagged_t as_tagged;
    return $cast(as_tagged, r);
  endfunction

  function automatic int box_made();
    return box_t::made;
  endfunction

  function automatic int cell_made();
    return Cell #(p.narrow_e)::made;
  endfunction

  function automatic int cell_other_made();
    return Cell #(other.narrow_e)::made;
  endfunction

  function automatic int box_inner_seen();
    return box_t::inner_seen;
  endfunction

  function automatic int box_finished();
    return box_t::finished;
  endfunction

  function automatic int same_made();
    return lib::Pair #(p.narrow_e, p.narrow_e)::made;
  endfunction
endmodule

module Top;
  Port pa ();
  Port pb ();
  Wide wa ();
  Wide wb ();

  // ua and uc are bound to one Port, ub to another.
  User ua (.p(pa), .other(pb), .q(wa));
  User ub (.p(pb), .other(pa), .q(wb));
  User uc (.p(pa), .other(pa), .q(wb));

  initial begin
    #1;
    if (ua.ready_at_start !== 5 || ub.ready_at_start !== 5)
      $fatal(1, "a static property is initialized before any procedure");
    // Box made per type: on pa by ua and uc (box and wrap each), on pb by ub.
    if (ua.box_made() !== 4 || uc.box_made() !== 4)
      $fatal(1, "box made through pa was %0d, expected 4", ua.box_made());
    if (ub.box_made() !== 2)
      $fatal(1, "box made through pb was %0d, expected 2", ub.box_made());
    // Each User declares its own generic, so each Cell is a type of its own,
    // and one on the types of two ports is two types where the ports are bound
    // to two instances and one where they are bound to one.
    if (ua.cell_made() !== 1 || ub.cell_made() !== 1)
      $fatal(1, "a module's own generic is a type of each of its instances");
    if (ua.cell_other_made() !== 1 || ub.cell_other_made() !== 1)
      $fatal(1, "a module's own generic on another port's type is another");
    if (uc.cell_made() !== 2 || uc.cell_other_made() !== 2)
      $fatal(1, "two ports bound to one instance name one type");
    if (ua.own.item !== 2) $fatal(1, "own.item was %0d", ua.own.item);
    if (ua.box_inner_seen() !== 1 || ub.box_inner_seen() !== 1)
      $fatal(1, "a class a specialization declares is initialized once each");
    if (ua.nested_seen !== 1 || ub.nested_seen !== 1 || uc.nested_seen !== 1)
      $fatal(1, "a class a module's class declares is initialized once each");
    if (ua.counted.values.get_inst_coverage() <= 0.0)
      $fatal(1, "a covergroup embedded in a type of an instance counts");
    // Pair of pa's type twice is one type, made by ua.same, uc.same and
    // uc.across (whose ports are both bound to pa); pb's is another.
    if (ua.same_made() !== 3 || ub.same_made() !== 1)
      $fatal(1, "a specialization twice on one type is one type per instance");
    if (ua.mixed.a !== 1 || ua.mixed.b !== 1)
      $fatal(1, "a specialization on two ports' types holds both");
    if ($bits(ua.same.data) !== 64 || $bits(ua.across.data) !== 32 ||
        $bits(uc.across.data) !== 64)
      $fatal(1, "what a specialization holds follows its types compared");
    if (ua.is_box(uc.box) !== 1) $fatal(1, "one type named from two sites");
    if (ua.is_box(ub.box) !== 0) $fatal(1, "a box of another instance's type");
    if (ua.is_box(uc.wrap) !== 1) $fatal(1, "a type extending it is accepted");
    if (ub.is_box(ua.wrap) !== 0)
      $fatal(1, "a type extending another instance's box");
    if (ua.is_tagged(uc.box) !== 1)
      $fatal(1, "an interface class of one type named from two sites");
    if (ua.is_tagged(ub.wrap) !== 0)
      $fatal(1, "an interface class of another instance's type");
    // ua's box is of pa's type and ub's of pb's, so the disable in one ends
    // nothing of the other.
    fork
      ua.box.run(1);
      ub.box.run(5);
    join_none
    #30;
    if (ua.box_finished() !== 0 || ub.box_finished() !== 1)
      $fatal(1, "a disable in one type's task ended another type's block");
    $display("All checks passed");
  end
endmodule
