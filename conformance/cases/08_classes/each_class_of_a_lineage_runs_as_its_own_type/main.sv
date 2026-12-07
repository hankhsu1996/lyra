// An object is of one type, and each class of its lineage that an instance
// declares is that instance's own type (LRM 6.22), so the code of each class
// runs as the type it was written in: on an object of a class extending it, a
// base's method reads the static properties of the base's type (LRM 8.9) and
// the scope the base was declared in (LRM 23.9), whichever instance declared
// the class extending it, both while the object is constructed (LRM 8.7) and
// after. A cast toward each type of the lineage accepts the object, and so does
// one toward each interface class it implements, directly or through what that
// interface class extends (LRM 8.16, 8.26.6.3); toward the same declarations of
// another instance it does not.
package roots;
  class Root;
  endclass
endpackage

interface Port (input var int seed);
  interface class Named;
    pure virtual function int name();
  endclass

  interface class Tagged extends Named;
    pure virtual function int tag();
  endclass

  class Base extends roots::Root implements Tagged;
    static int made = 0;
    int seen_in_construction;

    function new(int x);
      made = made + 1;
      seen_in_construction = x;
    endfunction

    function int base_made();
      return made;
    endfunction

    function int base_seed();
      return seed;
    endfunction

    virtual function int name();
      return 1;
    endfunction

    virtual function int tag();
      return 2;
    endfunction
  endclass
endinterface

module User (Port p);
  typedef p.Base base_t;
  typedef p.Tagged tagged_t;
  typedef p.Named named_t;

  int bonus;

  class Mid extends base_t;
    static int made = 0;

    function new(int x);
      super.new(x + base_made());
      made = made + 1;
    endfunction

    function int mid_made();
      return made;
    endfunction

    function int mid_bonus();
      return bonus;
    endfunction
  endclass

  class Leaf extends Mid;
    static int made = 0;

    function new();
      super.new(base_seed());
      made = made + 1;
    endfunction
  endclass

  Mid mid;
  Leaf leaf;

  initial begin
    #1;
    mid = new(0);
    leaf = new();
  end

  function automatic int is_root(roots::Root r);
    roots::Root as_root;
    return $cast(as_root, r);
  endfunction

  function automatic int is_base(roots::Root r);
    base_t as_base;
    return $cast(as_base, r);
  endfunction

  function automatic int is_mid(roots::Root r);
    Mid as_mid;
    return $cast(as_mid, r);
  endfunction

  function automatic int is_leaf(roots::Root r);
    Leaf as_leaf;
    return $cast(as_leaf, r);
  endfunction

  function automatic int is_tagged(roots::Root r);
    tagged_t as_tagged;
    return $cast(as_tagged, r);
  endfunction

  function automatic int is_named(roots::Root r);
    named_t as_named;
    return $cast(as_named, r);
  endfunction
endmodule

module Top;
  Port pa (.seed(10));
  Port pb (.seed(20));

  // ua and uc share pa's Base; ub has pb's. Each User declares its own Mid and
  // Leaf.
  User ua (.p(pa));
  User ub (.p(pb));
  User uc (.p(pa));

  int failures = 0;

  function automatic void check_value(string what, int actual, int expected);
    if (actual !== expected) begin
      $display("%s was %0d, expected %0d", what, actual, expected);
      failures++;
    end
  endfunction

  initial begin
    ua.bonus = 1;
    ub.bonus = 2;
    uc.bonus = 3;
    #2;
    // pa's Base was made four times (by ua and uc, a Mid and a Leaf each), pb's
    // twice; each User's Mid twice and its Leaf once.
    check_value("ua.leaf.base_made", ua.leaf.base_made(), 4);
    check_value("uc.mid.base_made", uc.mid.base_made(), 4);
    check_value("ub.leaf.base_made", ub.leaf.base_made(), 2);
    check_value("ua.leaf.mid_made", ua.leaf.mid_made(), 2);
    check_value("ub.leaf.mid_made", ub.leaf.mid_made(), 2);
    check_value("ua.leaf.base_seed", ua.leaf.base_seed(), 10);
    check_value("ub.leaf.base_seed", ub.leaf.base_seed(), 20);
    check_value("ua.leaf.mid_bonus", ua.leaf.mid_bonus(), 1);
    check_value("ub.leaf.mid_bonus", ub.leaf.mid_bonus(), 2);
    check_value("uc.leaf.mid_bonus", uc.leaf.mid_bonus(), 3);
    // Read during construction: a Leaf hands its base the seed its Base reads,
    // and the Mid adds how many of its Base had been made by then.
    check_value("ub.leaf seen in construction",
                ub.leaf.seen_in_construction, 20 + 1);
    check_value("ub.mid seen in construction", ub.mid.seen_in_construction,
                0 + 0);

    check_value("ua.is_root(ua.leaf)", ua.is_root(ua.leaf), 1);
    check_value("ua.is_base(ua.leaf)", ua.is_base(ua.leaf), 1);
    check_value("ua.is_base(uc.leaf)", ua.is_base(uc.leaf), 1);
    check_value("ua.is_base(ub.leaf)", ua.is_base(ub.leaf), 0);
    check_value("ua.is_mid(ua.leaf)", ua.is_mid(ua.leaf), 1);
    check_value("ua.is_mid(uc.leaf)", ua.is_mid(uc.leaf), 0);
    check_value("ua.is_leaf(ua.leaf)", ua.is_leaf(ua.leaf), 1);
    check_value("ua.is_leaf(ua.mid)", ua.is_leaf(ua.mid), 0);
    check_value("ua.is_tagged(uc.leaf)", ua.is_tagged(uc.leaf), 1);
    check_value("ua.is_tagged(ub.leaf)", ua.is_tagged(ub.leaf), 0);
    check_value("ua.is_named(uc.mid)", ua.is_named(uc.mid), 1);
    check_value("ua.is_named(ub.mid)", ua.is_named(ub.mid), 0);
    check_value("ub.is_named(ub.leaf)", ub.is_named(ub.leaf), 1);

    if (failures != 0) $fatal(1, "%0d checks failed", failures);
    $display("All checks passed");
  end
endmodule
