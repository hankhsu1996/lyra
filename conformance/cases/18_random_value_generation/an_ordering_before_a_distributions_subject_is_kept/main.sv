// `solve s before d` has s chosen first, over the values the constraints leave
// it, and d after it (LRM 18.5.9). A distribution of d weighs the values of d,
// so it says nothing of how often s is 1.
module Top;
  localparam int kDraws = 1000;

  class Ordered;
    rand bit s;
    rand bit [1:0] d;
    constraint c {
      s -> d == 0;
      d dist {0 := 1, 1 := 1, 2 := 1};
      solve s before d;
    }
  endclass

  // Here the subject is what is chosen first, and it is weighed as it is chosen.
  class SubjectFirst;
    rand bit [3:0] d;
    rand bit e;
    constraint c {
      d dist {4'b0000 := 99, [4'b0001:4'b1111] :/ 1};
      e -> d == 0;
      solve d before e;
    }
  endclass

  // The element is chosen after the size of the array holding it (LRM 18.4) and
  // before e, and is weighed as it is chosen.
  class ElementFirst;
    rand bit [1:0] q[];
    rand bit e;
    constraint c {
      q.size() inside {[1:2]};
      q[0] dist {0 := 97, [1:3] :/ 3};
      solve q[0] before e;
    }
  endclass

  // What a function is handed is chosen before its result constrains anything
  // (LRM 18.5.11).
  class ElementHanded;
    rand bit [1:0] q[];
    rand bit [1:0] y;
    function automatic int same(int v);
      return v;
    endfunction
    constraint c {
      q.size() inside {[1:2]};
      q[0] dist {0 := 97, [1:3] :/ 3};
      y == same(int'(q[0]));
    }
  endclass

  initial begin
    Ordered ordered;
    SubjectFirst subject_first;
    ElementFirst element_first;
    ElementHanded element_handed;
    int ones, zeros, first_zeros, handed_zeros;
    ordered = new;
    subject_first = new;
    element_first = new;
    element_handed = new;
    ones = 0;
    zeros = 0;
    first_zeros = 0;
    handed_zeros = 0;
    for (int n = 0; n < kDraws; n++) begin
      if (ordered.randomize() !== 1) $fatal(1, "the ordered call failed");
      if (ordered.s && ordered.d !== 0) $fatal(1, "d was %0d under s", ordered.d);
      if (ordered.d === 3) $fatal(1, "d was a value of no item");
      ones += int'(ordered.s);
      if (subject_first.randomize() !== 1) $fatal(1, "the second call failed");
      if (subject_first.e && subject_first.d !== 0) $fatal(1, "e with d set");
      zeros += int'(subject_first.d == 0);
      if (element_first.randomize() !== 1) $fatal(1, "the element's call failed");
      first_zeros += int'(element_first.q[0] == 0);
      if (element_handed.randomize() !== 1) $fatal(1, "the handed call failed");
      if (element_handed.y !== element_handed.q[0]) $fatal(1, "y is not q[0]");
      handed_zeros += int'(element_handed.q[0] == 0);
    end
    if (first_zeros < 930)
      $fatal(1, "the element was 0 in %0d of %0d", first_zeros, kDraws);
    if (handed_zeros < 930)
      $fatal(1, "the handed one was 0 in %0d of %0d", handed_zeros, kDraws);
    if (ones < 400 || ones > 600) $fatal(1, "s was 1 in %0d of %0d", ones, kDraws);
    if (zeros < 950) $fatal(1, "d was 0 in %0d of %0d", zeros, kDraws);
    $display("All checks passed");
  end
endmodule
