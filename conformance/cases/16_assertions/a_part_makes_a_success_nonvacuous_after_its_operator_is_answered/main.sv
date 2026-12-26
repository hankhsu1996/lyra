// Whether a success is nonvacuous is said of the attempt and its parts (LRM
// 16.14.8), and never asks which part gave an operator its answer. So a part
// that is nonvacuous makes the whole so where its operator had its answer
// before it did: `p1 or p2` where `p1` held first, a range decided at one of
// its ticks while the property begun at an earlier one goes on, an implication
// that failed from one end point while another goes on. Each property below is
// joined by `and` with one answered at the sixth tick, so every part has its
// answer when the attempt succeeds.
//
// `$assertvacuousoff` keeps a vacuous success from running its pass statement
// (LRM 20.11), so a name is noted where the success is nonvacuous.
module Top;
  logic clk = 0;
  logic never = 0;
  logic always_on = 1;
  logic from_second = 0;
  logic from_fourth = 0;
  logic between = 0;
  int noted[string];
  int expected = 0;

  always #5 clk = ~clk;
  default clocking @(posedge clk); endclocking

  // Holds at the tick it begins at, vacuously.
  property holds_vacuously;
    never |-> always_on;
  endproperty
  // Holds a tick after the one it begins at, or two, nonvacuously.
  property holds_after_one;
    always_on |=> (from_second |-> always_on);
  endproperty
  property holds_after_two;
    always_on |=> holds_after_one;
  endproperty
  property vacuous_until_the_sixth;
    nexttime [5] holds_vacuously;
  endproperty
  property recursive;
    (holds_vacuously or holds_after_one)
      and (from_fourth or (always_on |=> recursive));
  endproperty

  function automatic void Note(string name);
    noted[name]++;
  endfunction
  function automatic void Failed(string name);
    $fatal(1, "%s failed", name);
  endfunction
  function automatic void ExpectNoted(string name);
    expected++;
    if (!noted.exists(name)) $fatal(1, "%s was called vacuous", name);
    if (noted[name] != 1) $fatal(1, "%s: %0d successes", name, noted[name]);
  endfunction

  initial begin
    $assertvacuousoff(0);

    assert property ((holds_vacuously or holds_after_one)
                     and vacuous_until_the_sixth)
      Note("or, the right side"); else Failed("or, the right side");
    assert property ((holds_after_one or holds_vacuously)
                     and vacuous_until_the_sixth)
      Note("or, the left side"); else Failed("or, the left side");
    assert property ((not ((not holds_vacuously) and holds_after_one))
                     and vacuous_until_the_sixth)
      Note("and"); else Failed("and");
    assert property ((holds_after_one implies (always_on |-> always_on))
                     and vacuous_until_the_sixth)
      Note("implies"); else Failed("implies");
    assert property ((not (always_on [*1:2]
                           |-> not (from_second |-> always_on)))
                     and vacuous_until_the_sixth)
      Note("implication"); else Failed("implication");
    assert property ((not (always [0:1]
                           (if (from_second) (not holds_vacuously)
                            else holds_after_two)))
                     and vacuous_until_the_sixth)
      Note("always"); else Failed("always");
    assert property ((s_eventually [0:1]
                      (if (from_second) holds_vacuously
                       else (not holds_after_two)))
                     and vacuous_until_the_sixth)
      Note("s_eventually"); else Failed("s_eventually");
    assert property ((always [0:1] (holds_vacuously or holds_after_one))
                     and vacuous_until_the_sixth)
      Note("or at each tick of a range");
      else Failed("or at each tick of a range");
    assert property ((holds_after_one until holds_vacuously)
                     and vacuous_until_the_sixth)
      Note("until"); else Failed("until");
    // The condition comes after the operand has its answer, and does not end
    // the evaluation then (LRM 16.12.14).
    assert property ((accept_on (between) (holds_vacuously or holds_after_one))
                     and vacuous_until_the_sixth)
      Note("or under an abort"); else Failed("or under an abort");
    assert property (always_on |=> recursive)
      Note("recursion"); else Failed("recursion");

    // Parts that are nonvacuous where the clause does not ask it of them.
    assert property (((not holds_after_one) implies (always_on |-> always_on))
                     and vacuous_until_the_sixth)
      Note("vacuous: implies, whose left side fails");
      else Failed("implies, whose left side fails");
    assert property ((not (always [0:1]
                           (if (from_second) holds_after_one
                            else (not holds_vacuously))))
                     and vacuous_until_the_sixth)
      Note("vacuous: always, after the tick it fails at");
      else Failed("always, after the tick it fails at");
    assert property ((holds_vacuously until_with holds_after_one)
                     and vacuous_until_the_sixth)
      Note("vacuous: until_with, the right side");
      else Failed("until_with, the right side");
    assert property ((accept_on (between) holds_after_one)
                     and vacuous_until_the_sixth)
      Note("vacuous: an operand its condition ends");
      else Failed("an operand its condition ends");
    assert property ((holds_vacuously
                      or (always_on |=> holds_vacuously))
                     and vacuous_until_the_sixth)
      Note("vacuous: or, neither side"); else Failed("or, neither side");
  end

  // Ticks land at 10k + 5.
  initial begin
    #6 from_second = 1;
    #2 between = 1;
    #20 from_fourth = 1;
    #60;
    ExpectNoted("or, the right side");
    ExpectNoted("or, the left side");
    ExpectNoted("and");
    ExpectNoted("implies");
    ExpectNoted("implication");
    ExpectNoted("always");
    ExpectNoted("s_eventually");
    ExpectNoted("or at each tick of a range");
    ExpectNoted("until");
    ExpectNoted("or under an abort");
    ExpectNoted("recursion");
    foreach (noted[name]) expected--;
    if (expected != 0) $fatal(1, "a vacuous success was called nonvacuous");
    $display("All checks passed");
    $finish;
  end
endmodule
