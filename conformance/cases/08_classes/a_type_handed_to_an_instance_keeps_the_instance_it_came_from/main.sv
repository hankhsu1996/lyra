// @top: Top
//
// A type declared in an instance or in a generate block is a type of that one
// alone (LRM 6.22.1, 27.4), and stays so wherever it is handed: to one
// definition instantiated many times, down several levels, as the field of a
// structure (LRM 7.2), or as a type a class of the block names (LRM 23.9). A
// module nested in another names the classes around it the same way (LRM 23.4).
// So an object made there is of the class it was given, and the static
// properties it reaches are those of the instance that declared it (LRM 8.9,
// 8.25), however the ports of the instances around it are bound.
class Reg #(
    type T = int
);
  static int made = 1;
  static int sum = 0;
endclass

class Holder #(
    type T = int
);
  static function int held(T t);
    return t.h.get();
  endfunction
endclass

interface Counts #(
    int N = 0
);
  class C;
    static int count = 0;
    int v = N;

    function new();
      count++;
    endfunction

    function int get();
      return v + 100 * count;
    endfunction
  endclass
endinterface

// Given a type with a handle `h` of a class of another instance, which it makes
// an object of.
module ReadsField #(
    type T = int,
    int expected = 0
);
  T t;
  initial begin
    #1 t.h = new;
    #1;
    if (Reg#(T)::made !== 1) $fatal(1, "%m: made %0d", Reg#(T)::made);
    if (t.h.get() !== expected) $fatal(1, "%m: read %0d, expected %0d", t.h.get(), expected);
    if (Holder#(T)::held(t) !== expected)
      $fatal(1, "%m: held %0d, expected %0d", Holder#(T)::held(t), expected);
  end
endmodule

// Each instance binds its ports differently, the last both to one interface.
module GivesFields #(
    int expected = 0
) (
    Counts p,
    Counts q
);
  typedef p.C P;
  typedef q.C Q;

  typedef struct {Q h;} Holds;
  ReadsField #(Holds, expected) of_structure ();
  initial of_structure.t.h = new;

  if (1) begin : block
    class InBlock;
      Q h = new;
      P other = new;
    endclass
    ReadsField #(InBlock, expected) of_class ();
    initial of_class.t = new;
  end
endmodule

// Given a class with a member `v`, in two instances that share its static sum.
module Leaf #(
    type T = int,
    int expected = 0
);
  T t;
  initial begin
    t = new;
    #1 Reg#(T)::sum += t.v;
    #1;
    if (Reg#(T)::sum !== expected) $fatal(1, "%m: sum %0d, expected %0d", Reg#(T)::sum, expected);
  end
endmodule

module Between #(
    type T = int,
    int expected = 0
);
  Leaf #(T, expected) a ();
  Leaf #(T, expected) b ();
endmodule

module Declares #(
    int N = 1
);
  class C;
    int v = N;
  endclass
  Between #(C, 2 * N) below ();
  for (genvar i = 0; i < 2; i++) begin : loop
    class InLoop;
      int v = 10 * N + i;
    endclass
    Between #(InLoop, 2 * (10 * N + i)) below ();
  end
endmodule

// The structure a virtual interface names stands beside that of its interface.
interface Data;
  typedef struct {int a;} Record;
  Record r;
endinterface

module OverData #(
    type T = int
);
  initial Reg#(T)::made++;
  initial #1 if (Reg#(T)::made !== 2) $fatal(1, "%m: made %0d", Reg#(T)::made);
endmodule

// Given a structure whose field is of a structure another instance declares.
module OverField #(
    type T = int
);
  T t;
  initial Reg#(type (t.field))::sum++;
endmodule

module GivesData #(
    int expected = 0
) (
    Data p,
    Data q
);
  typedef struct {type (q.r) field;} Nests;
  OverField #(Nests) of_field ();
  initial begin
    #1 if (Reg#(type (q.r))::sum !== 1) $fatal(1, "%m: sum %0d", Reg#(type (q.r))::sum);
    if (Reg#(type (p.r))::sum !== expected)
      $fatal(1, "%m: sum %0d, expected %0d", Reg#(type (p.r))::sum, expected);
  end

  if (expected == 0) begin : apart
    OverData #(type (p.r)) of_first ();
    OverData #(type (q.r)) of_second ();
  end
endmodule

// The structure comes from an interface with a port of its own, and the class
// names a type of whatever interface the port of its own interface is bound to.
interface HasStructure (
    Counts under
);
  typedef struct {int v;} Record;
endinterface

interface HasClass (
    Counts under
);
  typedef under.C Named;
  class C;
    typedef Named Under;
  endclass
endinterface

module MakesNamed #(
    type S = int,
    type T = int
);
  typedef T::Under Under;
  S s;
  initial begin
    automatic Under made = new;
    if (Reg#(Under)::made !== 1) $fatal(1, "%m: made %0d", Reg#(Under)::made);
  end
endmodule

module GivesBoth (
    HasStructure p,
    HasStructure q,
    HasClass r
);
  typedef p.Record FromP;
  typedef q.Record FromQ;
  typedef r.C Names;
  MakesNamed #(FromP, Names) beside_p ();
  MakesNamed #(FromQ, Names) beside_q ();
endmodule

module CountsMade #(
    int expected = 0
) (
    Counts p
);
  typedef p.C C;
  initial #1 if (C::count !== expected) $fatal(1, "%m: %0d made", C::count);
endmodule

module Around;
  class C;
    static int hits = 0;
    int v = 7;

    function new();
      hits++;
    endfunction
  endclass

  module Nested;
    module Deeper;
      initial begin
        automatic C c = new;
        #1 if (c.v !== 7 || C::hits !== 4) $fatal(1, "%m: %0d hits", C::hits);
        if (Reg#(C)::made !== 1) $fatal(1, "%m: made %0d", Reg#(C)::made);
      end
    endmodule
    Deeper deeper ();
    initial begin
      automatic C c = new;
      #1 if (c.v !== 7 || C::hits !== 4) $fatal(1, "%m: %0d hits", C::hits);
    end
  endmodule
  Nested first ();
  Nested second ();
endmodule

module Top;
  Counts #(1) one ();
  Counts #(2) two ();
  Counts #(1) alike ();
  Counts #(1) both ();
  // Each makes four objects of the class of `q` and one of that of `p`, so `two`
  // has five, `alike` four and `both` five.
  GivesFields #(502) gives_two (
      one,
      two
  );
  GivesFields #(401) gives_alike (
      two,
      alike
  );
  GivesFields #(501) gives_both (
      both,
      both
  );

  Declares #(1) first ();
  Declares #(1) second ();
  Declares #(2) third ();

  Data data_one ();
  Data data_two ();
  Data data_both ();
  GivesData #(1) gives_one_twice (
      data_both,
      data_both
  );
  GivesData #(0) gives_each (
      data_one,
      data_two
  );

  Counts named ();
  Counts unnamed ();
  HasStructure over_named (named);
  HasStructure over_unnamed (unnamed);
  HasClass names_it (named);
  GivesBoth gives_structure_and_class (
      over_named,
      over_unnamed,
      names_it
  );
  CountsMade #(2) counts_named (named);
  CountsMade #(0) counts_unnamed (unnamed);

  Around around ();
  Around around_again ();

  initial #3 $display("All checks passed");
endmodule
