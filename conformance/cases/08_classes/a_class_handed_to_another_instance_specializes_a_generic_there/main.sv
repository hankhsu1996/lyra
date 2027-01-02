// @top: Top Elsewhere
//
// A class a design element declares is a type of its instance (LRM 6.22), which
// another instance names through an interface port (LRM 25.10) or is given as a
// type parameter (LRM 6.20.3), and so is a structure or an enumeration one
// declares. A specialization over such a type is a type wherever it is named
// (LRM 8.25), so its static properties are initialized before any procedure
// starts (LRM 10.5), both where it is only named and where an object of it is
// made, and once per instance that declares the type.
package P;
  int made[40];
  typedef struct {int a;} Alike;

  function automatic int Make(int id);
    made[id]++;
    return id;
  endfunction

  class Reg #(type T = int, int id = 0);
    static int r = Make(id);
    function int value();
      return r;
    endfunction
  endclass
endpackage

package Q;
  typedef struct {int a;} Alike;
endpackage

interface I;
  class Local;
    function int count();
      return 1;
    endfunction
  endclass

  // Its data types are types of the instance as much (LRM 6.22).
  typedef enum {
    kOne,
    kTwo
  } Choice;
  typedef struct {Local a;} Record;
endinterface

// An interface that names the types of the one bound to its own port.
interface Around (
    I inner
);
  typedef inner.Local Local;
  typedef inner.Choice Choice;
  typedef inner.Record Record;
endinterface

// Names one specialization and makes an object of another and of the class.
module Uses #(
    type T = int,
    int id = 0
);
  P::Reg #(T, id) named;
  P::Reg #(T, id + 1) made = new;
  T given = new;
  initial if (given.count() !== 1) $fatal(1, "form %0d made no object of the class", id);
  initial if (made.value() !== id + 1) $fatal(1, "form %0d read %0d", id + 1, made.value());
endmodule

// The same for a type no object is made of.
module NamesOver #(
    type T = int,
    int id = 0
);
  P::Reg #(T, id) named;
  P::Reg #(T, id + 1) made = new;
  initial if (made.value() !== id + 1) $fatal(1, "form %0d read %0d", id + 1, made.value());
endmodule

module HandsOnOver #(
    type T = int,
    int id = 0
);
  NamesOver #(T, id) low ();
endmodule

module DeclaresData;
  typedef struct {int a;} Record;
  NamesOver #(Record, 29) low ();
endmodule

module DeclaresDataAlike;
  typedef struct {int a;} Record;
  NamesOver #(Record, 29) low ();
endmodule

module HandsOn #(
    type T = int,
    int id = 0
);
  Uses #(T, id) low ();
endmodule

module Declares;
  class Local;
    function int count();
      return 1;
    endfunction
  endclass
  Uses #(Local, 7) low ();
endmodule

module ThroughPort (
    I p
);
  typedef p.Local L;
  P::Reg #(L, 9) named;
  P::Reg #(L, 10) made = new;
  Uses #(L, 11) low ();
endmodule

module ThroughElement (
    I p[2]
);
  typedef p[1].Local L;
  Uses #(L, 13) low ();
endmodule

module ThroughTwoPorts (
    Around p
);
  typedef p.Local L;
  P::Reg #(L, 15) named;
  P::Reg #(L, 16) made = new;
  Uses #(L, 17) low ();
endmodule

// Two modules giving one definition one type, which stands elsewhere from each:
// a class, an enumeration, and a structure holding a handle of the class.
module GivesDirectly (
    I p
);
  typedef p.Local L;
  typedef p.Choice C;
  typedef p.Record R;
  Uses #(L, 21) low ();
  HandsOnOver #(C, 25) over_choice ();
  NamesOver #(R, 27) over_record ();
endmodule

module GivesThroughTwoPorts (
    Around p
);
  typedef p.Local L;
  typedef p.Choice C;
  typedef p.Record R;
  Uses #(L, 21) low ();
  HandsOnOver #(C, 25) over_choice ();
  NamesOver #(R, 27) over_record ();
endmodule

// An interface given a class, which whatever it is bound to names through it.
interface Holds #(
    type T = int
);
endinterface

module ThroughParameter (
    Holds p
);
  typedef p.T L;
  Uses #(L, 23) low ();
endmodule

module Elsewhere;
  class Local;
    function int count();
      return 1;
    endfunction
  endclass
  Holds #(Local) holds ();
endmodule

module Top;
  class Local;
    function int count();
      return 1;
    endfunction
  endclass

  // From an instance around the one naming it: one level, two, out of a
  // generate block, and from two instances of one module.
  Uses #(Local, 1) below ();
  HandsOn #(Local, 3) two_below ();
  if (1) begin : block
    class Local;
      function int count();
        return 1;
      endfunction
    endclass
    Uses #(Local, 5) low ();
  end
  Declares first ();
  Declares second ();

  // From an interface a port is bound to: directly, as an element of an array,
  // through a port of that interface, and as a block's instance.
  I alone ();
  ThroughPort port (alone);
  I several[2] ();
  ThroughElement element (several);
  Around around (alone);
  ThroughTwoPorts ports (around);
  for (genvar i = 0; i < 2; i++) begin : loop
    I each ();
  end
  LoopPort loop_port (loop[1].each);
  GivesDirectly gives (alone);
  GivesThroughTwoPorts gives_through (around);

  // From an instance under another top-level instance (LRM 23.6).
  ThroughParameter through_parameter ($root.Elsewhere.holds);

  // Two structures written alike are two types (LRM 6.22.1), whether two modules
  // declare them, two packages, or the two blocks of a loop.
  DeclaresData data ();
  DeclaresDataAlike data_alike ();
  NamesOver #(P::Alike, 31) of_one_package ();
  NamesOver #(Q::Alike, 31) of_another_package ();
  for (genvar i = 0; i < 2; i++) begin : data_loop
    typedef struct {int a;} Record;
    NamesOver #(Record, 33) low ();
  end

  initial begin
    for (int id = 1; id <= 34; id++) begin
      automatic int expected = (id == 7 || id == 8 || id >= 29) ? 2 : 1;
      if (P::made[id] !== expected)
        $fatal(1, "form %0d was initialized %0d times, expected %0d", id, P::made[id], expected);
    end
  end
  final $display("All checks passed");
endmodule

module LoopPort (
    I p
);
  typedef p.Local L;
  Uses #(L, 19) low ();
endmodule
