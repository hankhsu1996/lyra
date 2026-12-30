// A specialization is a type of its own with static properties of its own, and
// inside it a type parameter is the type it was given (LRM 8.25): a `new` of a
// variable of that type makes an object of that class (LRM 8.7), a cast toward
// it accepts that class alone (LRM 8.16), the scope resolution operator reaches
// that class's static members (LRM 8.23), a class extending it extends that
// class, and comparing it with another type compares the type given (LRM
// 6.23). A value parameter is the value given. All of it holds alike for a
// class of a package and for one a module declares, and whichever code names
// the specialization: a procedure, a function of the package, or a static
// method of another of its classes.
package lib;
  virtual class Item;
    pure virtual function string kind();
  endclass

  class A extends Item;
    static int count = 10;
    int pad;

    static function int id();
      return 1;
    endfunction

    virtual function string kind();
      return "A";
    endfunction
  endclass

  class B extends Item;
    static int count = 20;
    string note;

    static function int id();
      return 2;
    endfunction

    virtual function string kind();
      return "B";
    endfunction
  endclass

  class Maker #(type T = A, string Name = "?", int Size = 1);
    static int made = 0;
    static T last;

    static function T make();
      T t;
      t = new;
      made = made + 1;
      last = t;
      return t;
    endfunction

    static function bit is_one(Item x);
      T t;
      return $cast(t, x);
    endfunction

    static function int id();
      return T::id();
    endfunction

    static function int count();
      T::count = T::count + 1;
      return T::count;
    endfunction

    static function bit is_a();
      return type(T) == type(A);
    endfunction

    static function string name();
      return Name;
    endfunction

    static function int total();
      int sum;
      sum = 0;
      for (int i = 1; i <= Size; i = i + 1) sum = sum + i;
      return sum;
    endfunction
  endclass

  class Wrapped #(type T = A) extends T;
    virtual function string kind();
      return {"wrapped ", super.kind()};
    endfunction
  endclass

  function void make_from_the_package();
    void'(Maker #(A, "a", 3)::make());
    void'(Maker #(B, "b", 4)::make());
    void'(Maker #(B, "b", 4)::make());
  endfunction

  class Caller;
    static function string names();
      return {Maker #(A, "a", 3)::name(), Maker #(B, "b", 4)::name()};
    endfunction
  endclass
endpackage

module Top;
  import lib::*;

  class M extends Item;
    static int count = 30;

    static function int id();
      return 3;
    endfunction

    virtual function string kind();
      return "M";
    endfunction
  endclass

  typedef Maker #(A, "a", 3) MakeA;
  typedef Maker #(B, "b", 4) MakeB;
  typedef Maker #(M, "m", 5) MakeM;

  A a;
  B b;
  M m;
  Wrapped #(A) wrapped_a;
  Wrapped #(B) wrapped_b;
  Item item;
  string kinds = "unset", wrapped = "unset", names = "unset", m_name = "unset";
  int made[3] = '{-1, -1, -1};
  int ids[3] = '{-1, -1, -1};
  int counts[3] = '{-1, -1, -1};
  int totals[3] = '{-1, -1, -1};
  logic [8:0] is_one = 'x;
  logic [2:0] is_a = 'x;
  logic keeps_its_own = 'x;

  initial begin
    make_from_the_package();
    a = MakeA::make();
    b = MakeB::make();
    m = MakeM::make();
    kinds = {a.kind(), b.kind(), m.kind()};
    keeps_its_own = MakeA::last == a && MakeB::last == b && MakeM::last == m;
    made = '{MakeA::made, MakeB::made, MakeM::made};
    ids = '{MakeA::id(), MakeB::id(), MakeM::id()};
    counts[0] = MakeA::count();
    counts[1] = MakeB::count();
    counts[2] = MakeM::count();
    totals = '{MakeA::total(), MakeB::total(), MakeM::total()};
    is_a = {MakeA::is_a(), MakeB::is_a(), MakeM::is_a()};
    is_one = {MakeA::is_one(a), MakeA::is_one(b), MakeA::is_one(m),
              MakeB::is_one(a), MakeB::is_one(b), MakeB::is_one(m),
              MakeM::is_one(a), MakeM::is_one(b), MakeM::is_one(m)};
    names = Caller::names();
    m_name = MakeM::name();

    wrapped_a = new;
    wrapped_b = new;
    item = wrapped_a;
    wrapped = item.kind();
    item = wrapped_b;
    wrapped = {wrapped, ", ", item.kind()};
  end

  final begin
    if (kinds != "ABM") $fatal(1, "made '%s', expected 'ABM'", kinds);
    if (keeps_its_own !== 1)
      $fatal(1, "each specialization keeps the last object it made");
    if (made[0] !== 2 || made[1] !== 3 || made[2] !== 1)
      $fatal(1, "counted %p made, expected '{2, 3, 1}", made);
    if (ids[0] !== 1 || ids[1] !== 2 || ids[2] !== 3)
      $fatal(1, "the classes answered %p, expected '{1, 2, 3}", ids);
    if (counts[0] !== 11 || counts[1] !== 21 || counts[2] !== 31)
      $fatal(1, "the classes counted %p, expected '{11, 21, 31}", counts);
    if (A::count !== 11 || B::count !== 21 || M::count !== 31)
      $fatal(1, "the classes hold %0d, %0d and %0d, expected 11, 21 and 31",
             A::count, B::count, M::count);
    if (totals[0] !== 6 || totals[1] !== 10 || totals[2] !== 15)
      $fatal(1, "summed to %p, expected '{6, 10, 15}", totals);
    if (is_a !== 3'b100) $fatal(1, "is_a was %b, expected 100", is_a);
    if (is_one !== 9'b100_010_001)
      $fatal(1, "the casts answered %b, expected 100010001", is_one);
    if (names != "ab" || m_name != "m")
      $fatal(1, "named '%s' and '%s', expected 'ab' and 'm'", names, m_name);
    if (wrapped != "wrapped A, wrapped B")
      $fatal(1, "extending answered '%s', expected 'wrapped A, wrapped B'",
             wrapped);
    $display("All checks passed");
  end
endmodule
