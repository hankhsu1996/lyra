// @reports-none: warning
//
// A select whose index the call chooses stands for the element at whichever
// position the answer takes (LRM 18.4), and an index whose type is narrower
// than the array's positions can take only some of them: here two signed bits,
// -2 through 1, over a queue of four. The standard says nothing of reports
// while a call states its constraints, and Lyra makes none: the call reads no
// element at a position the index cannot take, and reads a position past the
// end as its default without the report a read or a write there gives the
// running program (LRM 7.10.1).
module Top;
  class Narrow;
    rand bit [3:0] q[$];
    rand bit signed [1:0] k;
    constraint c {
      q.size() == 4;
      q[k] == 5;
    }
  endclass

  initial begin
    Narrow narrow;
    int answered;
    narrow = new;
    for (int n = 0; n < 10; n++) begin
      answered = narrow.randomize();
      if (answered !== 1) $fatal(1, "the call answered %0d", answered);
      if (narrow.k < 0 || narrow.q[narrow.k] !== 5)
        $fatal(1, "q[%0d] holds %0d", narrow.k, narrow.q[narrow.k]);
    end
    $display("All checks passed");
  end
endmodule
