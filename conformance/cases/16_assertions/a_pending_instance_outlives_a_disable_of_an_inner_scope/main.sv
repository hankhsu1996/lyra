// A disable clears a pending instance of a procedural concurrent assertion in
// two cases: it names that assertion, by the label that makes a named block of
// the statement (LRM 9.3.5), or it names the outermost scope of the procedure.
// One of any other scope clears none (LRM 16.14.6.4), whether or not the
// assertion has a label and whether or not the outermost scope has a name.
module Top;
  logic clk = 1'b0;
  logic never = 1'b0;
  int reached = 0;
  int plain = 0;
  int labelled = 0;
  int outermost_unnamed = 0;
  int beside = 0;
  int cleared = 0;

  default clocking cb @(posedge clk); endclocking

  initial begin : outer_0
    begin : inner_0
      assert property (never) else plain = plain + 1;
      disable inner_0;
    end
    reached = reached + 1;
  end

  initial begin : outer_1
    begin : inner_1
      kept: assert property (never) else labelled = labelled + 1;
      disable inner_1;
    end
    reached = reached + 1;
  end

  initial begin
    begin : inner_2
      assert property (never) else outermost_unnamed = outermost_unnamed + 1;
      disable inner_2;
    end
    reached = reached + 1;
  end

  initial begin
    by_label: assert property (never) else cleared = cleared + 1;
    assert property (never) else beside = beside + 1;
    disable by_label;
    reached = reached + 1;
  end

  initial begin : outer_3
    reached = reached + 1;
    begin : inner_3
      assert property (never) else cleared = cleared + 1;
    end
    disable outer_3;
  end

  // Every instance still pending matures in the time step it was queued in and
  // begins at the clock's next tick (LRM 16.14.6).
  initial begin
    #5 clk = 1'b1;
    #5;
    if (reached !== 5) $fatal(1, "%0d places reached, expected 5", reached);
    if (plain !== 1) $fatal(1, "plain ran %0d times", plain);
    if (labelled !== 1) $fatal(1, "labelled ran %0d times", labelled);
    if (outermost_unnamed !== 1)
      $fatal(1, "outermost_unnamed ran %0d times", outermost_unnamed);
    if (beside !== 1) $fatal(1, "beside ran %0d times", beside);
    if (cleared !== 0) $fatal(1, "%0d cleared instances ran", cleared);
    $display("All checks passed");
  end
endmodule
