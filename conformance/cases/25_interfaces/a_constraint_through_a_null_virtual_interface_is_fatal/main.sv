// @reports: error
//
// Reaching a component through a virtual interface that holds null is a fatal
// run-time error (LRM 25.9), and a constraint reaches one as a procedure does.
// A guard the null value makes false keeps the constraint from being created
// (LRM 18.5.12), so a call whose constraints reach through one only under such
// a guard succeeds.
interface Bus;
  int data = 3;
endinterface

module Top;
  class Guarded;
    virtual Bus held;
    rand int x;
    constraint chosen {
      if (held != null) x == held.data;
      else x == 8;
    }
    constraint implied { (held != null && held.data == 3) -> x == 3; }
  endclass

  class Reached;
    virtual Bus held;
    rand int x;
    constraint c { x == held.data; }
  endclass

  Bus bus ();

  initial begin
    Guarded guarded;
    Reached reached;
    int answered;
    #1;
    guarded = new;
    answered = guarded.randomize();
    if (answered !== 1 || guarded.x !== 8)
      $fatal(1, "a guard on null: answered %0d, x %0d", answered, guarded.x);
    guarded.held = bus;
    answered = guarded.randomize();
    if (answered !== 1 || guarded.x !== 3)
      $fatal(1, "a guard on an instance: answered %0d, x %0d", answered, guarded.x);

    reached = new;
    reached.held = bus;
    answered = reached.randomize();
    if (answered !== 1 || reached.x !== 3)
      $fatal(1, "an instance: answered %0d, x %0d", answered, reached.x);
    reached.held = null;
    $display("Ready for the report");
    answered = reached.randomize();
    $display("All checks passed");
  end
endmodule
