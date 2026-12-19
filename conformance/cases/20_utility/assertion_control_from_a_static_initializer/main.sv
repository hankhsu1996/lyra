// A static variable's initializer runs before any procedure starts (LRM 6.8,
// 10.5), and an assertion control task it calls acts on every statement the
// task selects (LRM 20.11): the hierarchy a task selects from is fixed by
// elaboration (LRM 3.12), so no statement waits for its instance to be brought
// up before a task reaches it, whichever initializer runs first.
//
// The initializer calling the task stands in a package, in the compilation
// unit, in a package class's static property, in a static property of a class
// a module declares, in an instance declared before the one it names, in the
// parent of the one it names and in one declared after it. The statement it
// reaches stands in an `always` procedure, in a generate block, in a module's
// task, in a package's function and in a method of a class a module declares.
// A task naming
// no scope reaches all of them, so each initializer naming none selects one
// assertion type or directive no other check uses (LRM Tables 20-6, 20-7).
//
// Every assertion here holds, so each check of one runs its pass statement
// once, and a count of those is how many times it was checked. A port's first
// value may reach its instance before or after the procedure waiting on it
// starts (LRM 4.7), so what time zero runs is not counted.

// Off for concurrent assertions only.
package p;
  function automatic int Off(input int types, input int directives);
    $assertcontrol(4, types, directives);
    return 1;
  endfunction
  int concurrent_off = Off(1, 7);

  int package_covered = 0;
  function automatic void Touch();
    cover (1) package_covered = package_covered + 1;
  endfunction

  // Off for final deferred assertions only.
  class Holder;
    static int final_off = Off(8, 7);
  endclass
endpackage

// Off for observed deferred assertions only.
function automatic int UnitOff();
  $assertcontrol(4, 4);
  return 1;
endfunction
int observed_off = UnitOff();

// Off for simple immediate covers only, which only a method of `Covered`'s
// class below and the package's function hold.
class UnitHolder;
  static int cover_off = p::Off(2, 2);
endclass

// What each kind of statement counts, checked on every change of `go`.
module Checked (
    input var logic go,
    input var logic clk
);
  int immediate = 0;
  int observed = 0;
  int final_deferred = 0;
  int concurrent = 0;
  int in_task = 0;
  always @(go) assert (1) immediate = immediate + 1;
  // A deferred assertion's action is a subroutine call (LRM 16.4).
  function automatic void CountObserved();
    observed = observed + 1;
  endfunction
  function automatic void CountFinal();
    final_deferred = final_deferred + 1;
  endfunction
  always @(go) assert #0 (1) CountObserved();
  always @(go) assert final (1) CountFinal();
  assert property (@(posedge clk) 1) concurrent = concurrent + 1;
  task automatic Check();
    assert (1) in_task = in_task + 1;
  endtask
  always @(go) Check();
  if (1) begin : g
    int in_block = 0;
    always @(go) assert (1) in_block = in_block + 1;
  end
endmodule

// A class a module declares holds its method's statement for the run, beside
// no instance.
module Covered (
    input var logic go
);
  class Counter;
    static int covered = 0;
    static function void Touch();
      cover (1) covered = covered + 1;
    endfunction
  endclass
  always @(go) Counter::Touch();
  always @(go) p::Touch();
  function automatic int Count();
    return Counter::covered;
  endfunction
endmodule

// Turns `Top.ahead` off, and locks `Top.locked` off, from an initializer of
// an instance declared ahead of both.
module Earlier;
  function automatic int OffAhead();
    $assertoff(0, Top.ahead);
    $assertoff(0, Top.locked);
    $assertcontrol(1, 255, 7, 0, Top.locked);
    return 1;
  endfunction
  int done = OffAhead();
endmodule

// Turns `Top.after` off from an initializer of an instance declared after it.
module Later;
  function automatic int OffBehind();
    $assertoff(0, Top.after);
    return 1;
  endfunction
  int done = OffBehind();
endmodule

// Turns `Top.by_class` off from a static property's initializer of a class an
// instance declared ahead of it declares.
module ByClass;
  function automatic int OffByClass();
    $assertoff(0, Top.by_class);
    return 1;
  endfunction
  class Holder;
    static int done = OffByClass();
  endclass
endmodule

module Top;
  logic go = 0;
  logic clk = 0;

  // Turns `child` off from the parent's own initializer.
  function automatic int OffChild();
    $assertoff(0, child);
    return 1;
  endfunction
  int parent_done = OffChild();

  Earlier earlier ();
  ByClass by_class_holder ();
  Checked ahead (.go, .clk);
  Checked locked (.go, .clk);
  Checked child (.go, .clk);
  Checked after (.go, .clk);
  Checked untouched (.go, .clk);
  Checked by_class (.go, .clk);
  Covered covered (.go);
  Later later ();

  // Each check that fails is reported, and the run fails once all are.
  int failed = 0;
  function automatic void Expect(input int got, input int want,
                                 input string what);
    if (got !== want) begin
      $display("%s was checked %0d times, expected %0d", what, got, want);
      failed = failed + 1;
    end
  endfunction

  int untouched_at_zero[3];
  initial begin
    // A Lock keeps what it locks from every change but an Unlock.
    $asserton(0, locked);
    #1 untouched_at_zero = '{untouched.immediate, untouched.in_task,
                             untouched.g.in_block};
    go = ~go;
    clk = 1;
    #1;
    Expect(untouched.immediate - untouched_at_zero[0], 1,
           "an untouched immediate assertion");
    Expect(untouched.in_task - untouched_at_zero[1], 1,
           "an untouched task's assertion");
    Expect(untouched.g.in_block - untouched_at_zero[2], 1,
           "an untouched generate block's assertion");
    Expect(ahead.immediate, 0, "turned off from an earlier instance");
    Expect(ahead.in_task, 0, "a task's turned off from an earlier instance");
    Expect(ahead.g.in_block, 0,
           "a generate block's turned off from an earlier instance");
    Expect(locked.immediate, 0, "locked off from an earlier instance");
    Expect(child.immediate, 0, "turned off from its parent");
    Expect(child.in_task, 0, "a task's turned off from its parent");
    Expect(after.immediate, 0, "turned off from a later instance");
    Expect(by_class.immediate, 0, "turned off from a module class's property");
    Expect(untouched.concurrent, 0, "a concurrent assertion off from a package");
    Expect(untouched.observed, 0,
           "an observed deferred assertion off from the compilation unit");
    Expect(untouched.final_deferred, 0,
           "a final deferred assertion off from a package class");
    Expect(covered.Count(), 0,
           "a module class's cover off from a compilation unit class");
    Expect(p::package_covered, 0,
           "a package function's cover off from a compilation unit class");
    if (failed != 0) $fatal(1, "%0d checks failed", failed);
    $display("All checks passed");
  end
endmodule
