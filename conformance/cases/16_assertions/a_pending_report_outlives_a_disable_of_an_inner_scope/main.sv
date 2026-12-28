// A disable cancels a pending report of a deferred assertion in two cases: it
// names that assertion, by the label that makes a named block of the statement
// (LRM 9.3.5, 16.3), or it names the outermost scope of the procedure. One of a
// task or of any other scope cancels none (LRM 16.4.4), whether or not the
// assertion has a label and whether or not the outermost scope has a name.
//
// A scope is outermost where no other scope of its process is around it, so a
// block inside an unnamed one is not, and neither is a scope of a subroutine
// the process calls. A branch of a fork is a process of its own (LRM 9.3.2), so
// its outermost scope is the branch's.
module Top;
  localparam int Kept = 32;
  localparam int Cleared = 32;

  logic never = 1'b0;
  int reached = 0;
  int kept[Kept];
  int cleared[Cleared];

  function automatic void keep(int which);
    kept[which] = kept[which] + 1;
  endfunction
  function automatic void clear(int which);
    cleared[which] = cleared[which] + 1;
  endfunction
  // An action that is a task may wait, unlike one that is a function.
  task automatic keep_later(int which);
    #1 kept[which] = kept[which] + 1;
  endtask
  task automatic clear_later(int which);
    #1 cleared[which] = cleared[which] + 1;
  endtask

  // Inside a named outermost block, in each form an action has.
  initial begin : outer_0
    begin : inner_0
      assert #0 (never) else keep(0);
      assert final (never) else keep(1);
      assert #0 (never) else keep_later(2);
      assert final (never) else keep_later(3);
      disable inner_0;
    end
    reached = reached + 1;
  end

  // The same with a label.
  initial begin : outer_1
    begin : inner_1
      kept_4: assert #0 (never) else keep(4);
      kept_5: assert final (never) else keep(5);
      disable inner_1;
    end
    reached = reached + 1;
  end

  // Inside an unnamed outermost block, without a label and with one.
  initial begin
    begin : inner_2
      assert #0 (never) else keep(6);
      assert final (never) else keep(7);
      kept_8: assert #0 (never) else keep(8);
      disable inner_2;
    end
    reached = reached + 1;
  end

  // Two scopes deep, where neither is the outermost.
  initial begin
    begin : middle_3
      begin : inner_3
        assert #0 (never) else keep(9);
      end
      disable middle_3;
    end
    reached = reached + 1;
  end

  // The scope of a task, called from a named block and from none.
  task automatic disables_itself(int which);
    assert #0 (never) else keep(which);
    disable disables_itself;
  endtask
  initial begin : outer_4
    disables_itself(10);
    reached = reached + 1;
  end
  initial begin
    disables_itself(11);
    reached = reached + 1;
  end

  // A block of a function, the outermost one the function has.
  function automatic void disables_its_block(int which);
    begin : inner_5
      assert #0 (never) else keep(which);
      disable inner_5;
    end
  endfunction
  initial begin
    disables_its_block(12);
    reached = reached + 1;
  end

  // A block inside an unnamed branch of a fork.
  initial begin : outer_6
    fork
      begin
        begin : inner_6
          assert #0 (never) else keep(13);
          disable inner_6;
        end
        reached = reached + 1;
      end
    join
  end

  // The assertion itself, and beside it one that stays.
  initial begin : outer_7
    cleared_0: assert #0 (never) else clear(0);
    cleared_1: assert final (never) else clear(1);
    cleared_2: assert #0 (never) else clear_later(2);
    cleared_3: assert final (never) else clear_later(3);
    assert #0 (never) else keep(14);
    disable cleared_0;
    disable cleared_1;
    disable cleared_2;
    disable cleared_3;
    reached = reached + 1;
  end
  initial begin
    cleared_4: assert #0 (never) else clear(4);
    kept_15: assert #0 (never) else keep(15);
    disable cleared_4;
    reached = reached + 1;
  end

  // The outermost scope, of every report made inside it: beneath another
  // block, with a label, and in a subroutine.
  function automatic void reports(int which);
    assert #0 (never) else clear(which);
  endfunction
  initial begin : outer_8
    reached = reached + 1;
    begin : inner_8
      assert #0 (never) else clear(5);
      assert final (never) else clear(6);
      cleared_7: assert #0 (never) else clear(7);
    end
    reports(8);
    disable outer_8;
  end

  // One that is not the procedure's whole statement.
  initial if (!never) begin : outer_9
    reached = reached + 1;
    assert #0 (never) else clear(9);
    disable outer_9;
  end

  // The outermost scope of a branch.
  initial begin
    fork
      begin : branch
        reached = reached + 1;
        assert #0 (never) else clear(10);
        disable branch;
      end
    join
  end

  initial begin
    #2;
    if (reached !== 13) $fatal(1, "%0d places reached, expected 13", reached);
    for (int i = 0; i < 16; i++) begin
      if (kept[i] !== 1) $fatal(1, "report %0d made %0d times", i, kept[i]);
    end
    for (int i = 0; i < 11; i++) begin
      if (cleared[i] !== 0) $fatal(1, "cleared report %0d was made", i);
    end
    $display("All checks passed");
  end
endmodule
