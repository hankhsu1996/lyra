// @reports: error line=22 message="in a branch of the outermost block"
// @reports: error line=34 message="in a branch of an inner block"
// @reports: error line=46 message="in a branch of a task"
//
// A pending report of a deferred assertion belongs to the process that executed
// the assertion (LRM 16.4.5), and a disable clears it only where it names the
// assertion or the outermost scope of that process (LRM 16.4.2, 16.4.4). A
// branch of a fork is a process of its own (LRM 9.3.2), so the blocks and the
// task its fork stands in are scopes of the process that forked it and none of
// the branch's: a disable of one ends the branch, as an activity enabled within
// it (LRM 9.6.2), and the branch's report still matures. A disable of the
// branch's own outermost block clears it.
module Top;
  int started = 0;
  int went_on = 0;

  initial begin : procedure_scope
    fork
      begin
        started = started + 1;
        assert final (0)
        else $error("in a branch of the outermost block");
        #1 went_on = 1;
      end
    join_none
    #0 disable procedure_scope;
  end

  initial begin
    begin : inner_block
      fork
        begin
          started = started + 1;
          assert final (0) else $error("in a branch of an inner block");
          #1 went_on = 1;
        end
      join_none
      #0 disable inner_block;
    end
  end

  task automatic forks();
    fork
      begin
        started = started + 1;
        assert final (0) else $error("in a branch of a task");
        #1 went_on = 1;
      end
    join_none
    #0 disable forks;
  endtask
  initial forks();

  initial begin
    fork
      begin : branch
        started = started + 1;
        assert final (0) else $fatal(1, "a cleared report was made");
        #1 went_on = 1;
      end
    join_none
    #0 disable branch;
  end

  // The reports are made as this time step ends (LRM 16.4.1).
  initial begin
    $display("Ready for the report");
    #10;
    if (started !== 4) $fatal(1, "%0d branches started, expected 4", started);
    if (went_on !== 0) $fatal(1, "a branch went on past a disable around it");
    $display("All checks passed");
  end
endmodule
