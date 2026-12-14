// A variable ordered before an array's size is chosen first, each of its
// values as likely as another where some assignment completes it, however many
// assignments do (LRM 18.5.9, Table 18-2), and an ordering never fails a call
// that has an answer. The size, and what is ordered before it, keep the values
// they were chosen at while the elements are chosen (LRM 18.4). An ordering
// stated in a block before the one constraining the size orders it all the
// same. Over 2000 calls a value chosen with probability one half falls within
// 900 and 1100 in all but a negligible share of runs.
module Top;
  class Sized;
    rand bit kind;
    rand bit [1:0] data[];
    constraint c { data.size() inside {[0:3]}; kind -> data.size() == 0; }
    constraint o { solve kind before data.size(); }
  endclass

  class OrderedFirst;
    rand bit kind;
    rand bit [1:0] data[];
    constraint o { solve kind before data.size(); }
    constraint c { data.size() inside {[1:4]}; kind -> data.size() == 1; }
  endclass

  class Weighted;
    rand bit a;
    rand bit d[];
    constraint c {
      d.size() inside {[1:4]};
      d[0] == a;
      a -> d.size() == 1;
      solve a before d.size();
    }
  endclass

  class Impossible;
    rand bit a;
    rand bit [3:0] d[];
    constraint c {
      d.size() inside {[1:2]};
      a -> d[0] == 5;
      d[0] < 3;
      solve a before d.size();
    }
  endclass

  initial begin
    static Sized sized = new;
    static Weighted weighted = new;
    static Impossible impossible = new;
    static OrderedFirst ordered_first = new;
    int kinds, firsts, ones;
    for (int n = 0; n < 2000; n++) begin
      if (sized.randomize() !== 1) $fatal(1, "an ordered size failed the call");
      if (sized.kind && sized.data.size() !== 0)
        $fatal(1, "kind 1 left %0d elements", sized.data.size());
      kinds += sized.kind;

      ordered_first.data.delete();
      if (ordered_first.randomize() !== 1) $fatal(1, "an ordering stated first failed the call");
      if (ordered_first.kind && ordered_first.data.size() !== 1)
        $fatal(1, "kind 1 left %0d elements", ordered_first.data.size());
      firsts += ordered_first.kind;

      if (weighted.randomize() !== 1) $fatal(1, "an ordered element failed the call");
      if (weighted.d[0] !== weighted.a) $fatal(1, "d[0] is not a");
      ones += weighted.a;

      if (impossible.randomize() !== 1) $fatal(1, "an ordering failed the call");
      if (impossible.a !== 0) $fatal(1, "a took a value nothing completes");
    end
    if (kinds < 900 || kinds > 1100) $fatal(1, "kind was 1 in %0d of 2000 calls", kinds);
    if (firsts < 900 || firsts > 1100)
      $fatal(1, "kind ordered first was 1 in %0d of 2000 calls", firsts);
    if (ones < 900 || ones > 1100) $fatal(1, "a was 1 in %0d of 2000 calls", ones);
    $display("All checks passed");
  end
endmodule
