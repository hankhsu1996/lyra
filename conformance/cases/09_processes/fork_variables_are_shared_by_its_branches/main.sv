// A variable declared in the block_item_declaration of a fork-join block is
// initialized when execution enters the block, before any of its processes are
// spawned, so it is one variable each entry makes and every process of that
// entry names (LRM 9.3.2). The lifetime of the block encompasses every process
// it spawns (LRM 6.21), so a process that outlives the parent's wait still
// names that variable. A write by one process is what another of the same
// entry reads, whether the block ends with join, join_any or join_none, in a
// module and in a class task, whatever the variable's type, and two entries of
// one fork in a loop make two variables.
module Top;
  int joined_saw = -1;
  int any_saw = -1;
  int loop_saw[3] = '{-1, -1, -1};
  int function_saw = -1;
  string text_saw = "unset";
  int nested_saw = -1;
  int static_saw = -1;
  int typed_saw = -1;

  class Counter;
    int step = 2;
    int saw = -1;

    task automatic run();
      fork
        automatic int j = 1;
        begin
          #1 j = j + step;
          step = 5;
        end
        begin
          #2 saw = j * 10 + step;
        end
      join
    endtask
  endclass

  task automatic returns_before_a_branch_reads();
    fork
      automatic int j = 1;
      begin
        #1 j = 11;
      end
      begin
        #3 any_saw = j;
      end
    join_any
  endtask

  function automatic void spawns_from_a_function();
    fork
      automatic int j = 1;
      begin
        #1 j = 4;
      end
      begin
        #2 function_saw = j;
      end
    join_none
  endfunction

  initial begin
    automatic Counter counter = new;

    fork
      automatic int j = 1;
      begin
        #1 j = 5;
      end
      begin
        #2 joined_saw = j;
      end
    join

    returns_before_a_branch_reads();

    for (int i = 0; i < 3; i++)
      fork
        automatic int slot = i;
        automatic int k = i;
        begin
          #1 k = k + 10;
        end
        begin
          #2 loop_saw[slot] = k;
        end
      join_none

    spawns_from_a_function();

    fork
      automatic string s = "a";
      begin
        #1 s = {s, "b"};
      end
      begin
        #2 text_saw = s;
      end
    join_none

    fork
      automatic int j = 1;
      begin
        fork
          begin
            #1 j = 6;
          end
        join_none
      end
      begin
        #2 nested_saw = j;
      end
    join_none

    fork
      static int shared_static;
      begin
        #1 shared_static = 9;
      end
      begin
        #2 static_saw = shared_static;
      end
    join

    fork
      automatic event ready;
      automatic int counts[] = new[2];
      automatic Counter made = null;
      begin
        @(ready);
        typed_saw = counts[1] * 10 + made.step;
      end
      begin
        #1 counts[1] = 4;
        made = new;
        ->ready;
      end
    join_none

    counter.run();
    #5;

    if (joined_saw !== 5)
      $fatal(1, "under join a branch saw %0d, expected 5", joined_saw);
    if (any_saw !== 11)
      $fatal(1, "under join_any a branch saw %0d, expected 11", any_saw);
    foreach (loop_saw[n])
      if (loop_saw[n] !== n + 10)
        $fatal(1, "entry %0d of the loop saw %0d, expected %0d", n,
               loop_saw[n], n + 10);
    if (function_saw !== 4)
      $fatal(1, "a function's fork saw %0d, expected 4", function_saw);
    if (text_saw != "ab")
      $fatal(1, "a string of the fork read %s, expected ab", text_saw);
    if (nested_saw !== 6)
      $fatal(1, "an inner fork's write was seen as %0d, expected 6",
             nested_saw);
    if (static_saw !== 9)
      $fatal(1, "a static of the fork read %0d, expected 9", static_saw);
    if (typed_saw !== 42)
      $fatal(1, "the fork's event, array and handle gave %0d, expected 42",
             typed_saw);
    if (counter.saw !== 35)
      $fatal(1, "a class task's fork saw %0d, expected 35", counter.saw);
    $display("All checks passed");
  end
endmodule
