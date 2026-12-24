// A `randc` variable runs through a random permutation of its values and is
// solved before the other random variables (LRM 18.4.2). The standard does not
// say how likely each permutation is. Lyra makes them all as likely, so a new
// object's first value is each one its constraints allow alike, however few
// answers that value leaves the variables solved after it. Here `turn` can be 0
// only beside the size 0, one of the four sizes, and still begins at 0 in one
// new object of four. Drawn after the size, it would be 0 in seven of 64. Over
// 4000 objects the count falls within 830 and 1170 in all but a negligible
// share of runs.
module Top;
  class Sized;
    randc bit [1:0] turn;
    rand bit [7:0] data[];
    constraint c {
      data.size() < 4;
      turn == 0 -> data.size() == 0;
      foreach (data[i]) data[i] == i;
    }
  endclass

  initial begin
    int zeros;
    for (int n = 0; n < 4000; n++) begin
      automatic Sized s = new;
      if (s.randomize() !== 1) $fatal(1, "the call failed");
      if (s.turn == 0) zeros++;
    end
    if (zeros < 830 || zeros > 1170) $fatal(1, "a cycle began at 0 in %0d of 4000", zeros);
    $display("All checks passed");
  end
endmodule
