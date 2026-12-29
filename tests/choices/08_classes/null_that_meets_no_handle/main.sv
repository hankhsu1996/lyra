// `null` is a value of every handle type, and the type it meets says which. The
// standard says nothing of one that meets none: a condition by itself, a choice
// between two that nothing takes, a comparison, a case or a set of nothing but
// `null`. Lyra reads it as every handle type reads its own `null`: it tests
// false and equals another.
module Top;
  bit null_equals_null, null_differs_from_null;
  int taken;
  int looped;
  int matched;
  bit negated, chosen, inside_nulls, choice_tested;

  initial begin
    taken = 0;
    looped = 0;
    null_equals_null = (null == null);
    null_differs_from_null = 1'b1;
    null_differs_from_null = (null != null);
    if (null) taken = 1;
    if (!null) taken = taken + 2;
    while (null) looped = looped + 1;
    for (; null;) looped = looped + 1;
    do looped = looped + 1; while (null);
    negated = !null;
    chosen = null ? 1'b0 : 1'b1;
    if (taken == 2 ? null : null) taken = 100;
    choice_tested = !(taken == 2 ? null : null);
    inside_nulls = null inside {null};
    matched = 0;
    case (null)
      null: matched = 1;
      default: matched = 2;
    endcase
    wait (!null);
    assert (!null) else $fatal(1, "!null was false in an assertion");
  end

  final begin
    if (null_equals_null !== 1'b1)
      $fatal(1, "null == null was %b, expected 1", null_equals_null);
    if (null_differs_from_null !== 1'b0)
      $fatal(1, "null != null was %b, expected 0", null_differs_from_null);
    if (taken !== 2) $fatal(1, "taken was %0d, expected 2", taken);
    if (looped !== 1) $fatal(1, "looped was %0d, expected 1", looped);
    if (negated !== 1'b1) $fatal(1, "!null was %b, expected 1", negated);
    if (chosen !== 1'b1)
      $fatal(1, "a choice null decides was %b, expected 1", chosen);
    if (choice_tested !== 1'b1)
      $fatal(1, "a negated choice of nulls was %b, expected 1", choice_tested);
    if (inside_nulls !== 1'b1)
      $fatal(1, "null inside {null} was %b, expected 1", inside_nulls);
    if (matched !== 1)
      $fatal(1, "null matched case item %0d, expected 1", matched);
    $display("All checks passed");
  end
endmodule
