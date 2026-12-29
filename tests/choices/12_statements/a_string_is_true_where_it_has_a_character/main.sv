// A condition is true where its value is not zero (LRM 12.4), and the standard
// does not say whether a string is one. Lyra takes a string as true where it
// has a character, "0" among them, and false where it is empty, wherever a
// value is tested: a statement's condition, the conditional operator, the
// logical negation, a wait, an event control's guard, an assertion, the `with`
// clause of an array method and a generate construct.
module Top;
  parameter string NAMED = "x";
  parameter string UNNAMED = "";

  string empty, zero, word;
  string late, guard;
  string words[$];
  bit clk;
  int branches, loops, found, waited, guarded, asserted, sampled;
  bit not_empty, not_zero, chosen_empty, chosen_word;
  int generated_named, generated_unnamed;

  if (NAMED) assign generated_named = 1;
  if (UNNAMED) assign generated_unnamed = 1;
  else assign generated_unnamed = 2;

  assert property (@(posedge clk) guard) sampled = sampled + 1;
  else sampled = sampled + 10;

  initial begin
    zero = "0";
    word = "word";
    not_zero = 1;
    chosen_empty = 1;
    if (empty) branches = branches + 1;
    if (zero) branches = branches + 10;
    if (word &&& clk == 0) branches = branches + 100;
    not_empty = !empty;
    not_zero = !zero;
    chosen_empty = empty ? 1 : 0;
    chosen_word = word ? 1 : 0;
    while (word) begin
      word = word.substr(1, word.len() - 1);
      loops = loops + 1;
    end
    assert (zero) asserted = asserted + 1;
    assert (empty) else asserted = asserted + 10;
    words = '{"a", "", "b", ""};
    words = words.find(item) with (item);
    found = words.size();
    #1 clk = 1;
    #1 clk = 0;
    guard = "on";
    late = "now";
    #1 clk = 1;
  end

  initial begin
    wait (late);
    waited = $time;
  end

  initial begin
    @(posedge clk iff guard);
    guarded = $time;
  end

  final begin
    if (branches !== 110) $fatal(1, "branches was %0d, expected 110", branches);
    if (not_empty !== 1) $fatal(1, "!empty was %b, expected 1", not_empty);
    if (not_zero !== 0) $fatal(1, "!\"0\" was %b, expected 0", not_zero);
    if (chosen_empty !== 0)
      $fatal(1, "empty chose %b, expected 0", chosen_empty);
    if (chosen_word !== 1) $fatal(1, "word chose %b, expected 1", chosen_word);
    if (loops !== 4) $fatal(1, "the loop ran %0d times, expected 4", loops);
    if (asserted !== 11) $fatal(1, "asserted was %0d, expected 11", asserted);
    if (found !== 2) $fatal(1, "%0d words were found, expected 2", found);
    if (waited !== 2) $fatal(1, "the wait ended at %0d, expected 2", waited);
    if (guarded !== 3) $fatal(1, "the guard held at %0d, expected 3", guarded);
    if (sampled !== 11) $fatal(1, "sampled was %0d, expected 11", sampled);
    if (generated_named !== 1)
      $fatal(1, "generated_named was %0d, expected 1", generated_named);
    if (generated_unnamed !== 2)
      $fatal(1, "generated_unnamed was %0d, expected 2", generated_unnamed);
    $display("All checks passed");
  end
endmodule
