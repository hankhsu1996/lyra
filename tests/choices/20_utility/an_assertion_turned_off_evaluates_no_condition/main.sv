// An assertion turned off stops being checked (LRM 20.11), and the standard
// does not say whether an immediate assertion reached while off still
// evaluates its expression, which may call a function that changes state (LRM
// 16.3). Lyra evaluates nothing of it, as a disabled assertion is in C, Java
// and Rust, so a call in its expression is not made: an assertion of any
// directive, simple or deferred (LRM 16.4), turned off by `$assertoff`, by
// `$assertkill` or by `$assertcontrol` naming its type, and the same statement
// once turned back on calls it again.
module Top;
  int calls = 0;
  function automatic bit Called();
    calls = calls + 1;
    return 1;
  endfunction

  task automatic Each();
    assert (Called());
    assume (Called());
    cover (Called());
    assert #0 (Called());
    assume #0 (Called());
    cover #0 (Called());
    assert final (Called());
    assume final (Called());
    cover final (Called());
  endtask

  int failed = 0;
  task automatic Expect(input int want, input string what);
    #1;
    if (calls != want) begin
      $display("%s: %0d calls, expected %0d", what, calls, want);
      failed = failed + 1;
    end
    calls = 0;
  endtask

  initial begin
    Each();
    Expect(9, "on");
    $assertoff;
    Each();
    Expect(0, "off");
    $asserton;
    $assertkill;
    Each();
    Expect(0, "killed");
    $asserton;
    // Off for simple immediate, observed deferred and final deferred.
    $assertcontrol(4, 14);
    Each();
    Expect(0, "off by type");
    $asserton;
    Each();
    Expect(9, "on again");
    if (failed != 0) $fatal(1, "%0d checks failed", failed);
    $display("All checks passed");
  end
endmodule
