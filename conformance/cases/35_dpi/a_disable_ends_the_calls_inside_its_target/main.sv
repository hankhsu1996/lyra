// @reports-none: error
//
// An execution that is part way through a chain of foreign and exported calls
// is disabled from the target inwards (LRM 35.9). Every exported task below the
// target returns 1 to the foreign code that called it, which is then in the
// disabled state, while a call enclosing the target is not: where the target
// is the exported task itself, it returns 0, its caller is in no disabled
// state, and may call another exported task (LRM 9.6.2). An imported
// subroutine enters the state only as an exported one returns to it, and the
// state is that call's own: another thread in the same C function and the next
// call of it are not in it. A task that disables a block its own caller stands
// in ends the same way.
module Top;
  timeunit 1ns;
  timeprecision 1ns;

  import "DPI-C" context task sleep_in(input int slot, input int n);
  import "DPI-C" context task call_target(input int slot);
  import "DPI-C" context task call_middle(input int slot);
  import "DPI-C" context task call_disabler(input int slot);
  // One decimal digit each: 1 once the exported task returned to the call,
  // whether the call was in the disabled state before that task, what the task
  // returned, and the state after it.
  import "DPI-C" function int observed(input int slot);

  export "DPI-C" task nap;
  export "DPI-C" task target;
  export "DPI-C" task middle;
  export "DPI-C" task disabler;

  int after_middle;

  task automatic nap(input int n);
    #n;
  endtask

  task automatic target(input int n);
    #n;
  endtask

  task automatic middle(input int slot);
    sleep_in(slot, 100);
    after_middle++;
  endtask

  task automatic disabler();
    disable Top.run.own_block;
    #0;
  endtask

  int after_block;
  longint start, took;

  function automatic void check(string what, longint got, longint want);
    if (got !== want) $fatal(1, "%s was %0d, expected %0d", what, got, want);
  endfunction

  initial begin : run
    sleep_in(0, 4);
    check("a call nothing disables", observed(0), 1000);

    start = $time;
    after_block = 0;
    fork
      begin : disabled_block
        sleep_in(1, 50);
        after_block = 1;
      end
      begin
        sleep_in(2, 20);
        took = $time - start;
      end
      begin
        #5;
        disable disabled_block;
      end
    join
    check("the disabled call", observed(1), 1011);
    check("the statement after it", after_block, 0);
    check("the other thread in the same function", observed(2), 1000);
    check("the time it took", took, 20);
    sleep_in(1, 1);
    check("the next call of that function", observed(1), 1000);

    // The target returns at 5, and the call then waits 3 more.
    start = $time;
    fork
      begin
        call_target(3);
        took = $time - start;
      end
      begin
        #5;
        disable target;
      end
    join
    check("the call whose exported task is the target", observed(3), 1000);
    check("the time it took", took, 8);

    fork
      call_middle(4);
      begin
        #5;
        disable middle;
      end
    join
    check("the call inside the target", observed(14), 1011);
    check("the call enclosing the target", observed(4), 1000);
    check("the statement inside the target", after_middle, 0);

    after_block = 0;
    fork
      begin : outer_block
        call_middle(5);
        after_block = 1;
      end
      begin
        #5;
        disable outer_block;
      end
    join
    #1;
    check("the innermost call of a chain", observed(15), 1011);
    check("the outermost call of a chain", observed(5), 1011);
    check("the statement after the chain", after_block, 0);

    begin : own_block
      call_disabler(6);
      after_block = 1;
    end
    #1;
    check("a call whose exported task disables", observed(6), 1011);
    check("the statement after it", after_block, 0);
    $display("All checks passed");
  end
endmodule
