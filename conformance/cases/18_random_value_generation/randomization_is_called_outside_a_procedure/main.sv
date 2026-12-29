// randomize() and the queries rand_mode() and constraint_mode() are functions
// (LRM 18.6.1, 18.8, 18.9, 18.12), so a call of one stands wherever an
// expression calls a function: a declaration's initializer in a module, a
// package, an interface or a generate block, and a continuous assignment. The
// constraints a call is given, and the names they read, mean there what they
// mean in a procedure. Each initializer makes the object it calls on where none
// is made yet, so nothing here follows from which initializer runs first.
package Shared;
  int chosen;
  int answered = std::randomize(chosen) with { chosen > 8; chosen < 10; };
endpackage

interface Bus;
  int chosen;
  int answered = std::randomize(chosen) with { chosen == 11; };
endinterface

module Top;
  class Item;
    rand int first;
    rand int second;
    constraint narrow { first > 3; first < 5; }
  endclass

  class Listed;
    rand int first;
    rand int second;
    constraint narrow { second == 7; }
  endclass

  class Modes;
    rand int value;
    constraint positive { value > 0; }
    static constraint below_nine { value < 9; }
  endclass

  Item whole;
  Item limited;
  Listed listed;
  Modes modes;

  function automatic bit made();
    if (whole == null) whole = new;
    if (limited == null) limited = new;
    if (listed == null) listed = new;
    if (modes == null) modes = new;
    return 1'b1;
  endfunction

  localparam int kLimit = 21;

  int whole_answered = made() ? whole.randomize() : -1;
  int limited_answered =
      made() ? limited.randomize() with { second == kLimit; } : -1;
  int listed_answered = made() ? listed.randomize(second) : -1;
  int refused = made() ? limited.randomize() with { first == 9; } : -1;

  int value_mode = made() ? modes.value.rand_mode() : -1;
  int positive_mode = made() ? modes.positive.constraint_mode() : -1;
  int static_mode = made() ? modes.below_nine.constraint_mode() : -1;

  int chosen;
  int answered = std::randomize(chosen) with { chosen > 5; chosen < 7; };

  if (1) begin : inner
    int chosen;
    int answered = std::randomize(chosen) with { chosen == kLimit; };
  end

  int assigned_choice;
  wire [31:0] assigned;
  assign assigned = std::randomize(assigned_choice) with { assigned_choice == 13; };

  Bus bus ();

  initial begin
    #1;
    if (whole_answered !== 1 || whole.first !== 4)
      $fatal(1, "whole answered %0d with %0d", whole_answered, whole.first);
    if (limited_answered !== 1 || limited.first !== 4 || limited.second !== 21)
      $fatal(1, "limited answered %0d with %0d and %0d", limited_answered,
             limited.first, limited.second);
    if (listed_answered !== 1 || listed.first !== 0 || listed.second !== 7)
      $fatal(1, "listed answered %0d with %0d and %0d", listed_answered,
             listed.first, listed.second);
    if (refused !== 0) $fatal(1, "refused answered %0d, expected 0", refused);
    if (value_mode !== 1)
      $fatal(1, "value_mode was %0d, expected 1", value_mode);
    if (positive_mode !== 1)
      $fatal(1, "positive_mode was %0d, expected 1", positive_mode);
    if (static_mode !== 1)
      $fatal(1, "static_mode was %0d, expected 1", static_mode);
    if (answered !== 1 || chosen !== 6)
      $fatal(1, "answered %0d with %0d", answered, chosen);
    if (inner.answered !== 1 || inner.chosen !== 21)
      $fatal(1, "inner answered %0d with %0d", inner.answered, inner.chosen);
    if (assigned !== 1 || assigned_choice !== 13)
      $fatal(1, "assigned was %0d with %0d", assigned, assigned_choice);
    if (Shared::answered !== 1 || Shared::chosen !== 9)
      $fatal(1, "Shared answered %0d with %0d", Shared::answered,
             Shared::chosen);
    if (bus.answered !== 1 || bus.chosen !== 11)
      $fatal(1, "bus answered %0d with %0d", bus.answered, bus.chosen);
    $display("All checks passed");
  end
endmodule
