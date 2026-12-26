// An ordering does not change the solution space (LRM 18.5.9). Where a size a
// `foreach` iterates over (LRM 18.5.7.1) or a function's argument (LRM
// 18.5.11) is solved before the constraint reading it, that size or argument
// is state to the constraint, and a variable ordered before it is not. So a
// call every size and every argument leaves an answer never fails, and a
// variable ordered first takes each value some answer has as often as another.
// Over 3000 calls a value chosen with probability one third falls within 850
// and 1150 in all but a negligible share of runs.
module Top;
  function automatic bit [1:0] same(bit [1:0] value);
    return value;
  endfunction

  class BeforeIteratedSize;
    rand bit [1:0] kind;
    rand bit [1:0] data[];
    constraint c {
      data.size() inside {[1:3]};
      foreach (data[i]) {
        kind != 3;
        data[i] != kind;
      }
      solve kind before data.size();
    }
  endclass

  class BeforeSeveralSizes;
    rand bit [1:0] first, second;
    rand bit [1:0] outer[], inner[];
    constraint c {
      outer.size() inside {[1:2]};
      inner.size() == outer.size();
      foreach (outer[i]) first == second;
      foreach (inner[i]) inner[i] != second;
      solve first before outer.size();
      solve second before inner.size();
    }
  endclass

  class BeforeArgument;
    rand bit [1:0] ordered, argument, answer;
    constraint c {
      answer == same(argument);
      ordered == answer;
      solve ordered before argument;
    }
  endclass

  initial begin
    static BeforeIteratedSize iterated = new;
    static BeforeSeveralSizes several = new;
    static BeforeArgument through = new;
    int kinds[4];
    for (int n = 0; n < 3000; n++) begin
      if (iterated.randomize() !== 1) $fatal(1, "an ordering before an iterated size failed the call");
      foreach (iterated.data[i])
        if (iterated.data[i] === iterated.kind) $fatal(1, "data[%0d] is the kind", i);
      kinds[iterated.kind]++;
    end
    if (kinds[3] !== 0) $fatal(1, "the kind took 3 in %0d calls", kinds[3]);
    for (int kind = 0; kind < 3; kind++)
      if (kinds[kind] < 850 || kinds[kind] > 1150)
        $fatal(1, "the kind was %0d in %0d of 3000 calls", kind, kinds[kind]);

    repeat (100) begin
      if (several.randomize() !== 1) $fatal(1, "orderings before two sizes failed the call");
      if (several.first !== several.second) $fatal(1, "the first is not the second");
      foreach (several.inner[i])
        if (several.inner[i] === several.second) $fatal(1, "inner[%0d] is the second", i);
      if (through.randomize() !== 1) $fatal(1, "an ordering before an argument failed the call");
      if (through.ordered !== through.argument) $fatal(1, "the ordered value is not the answer");
    end
    $display("All checks passed");
  end
endmodule
