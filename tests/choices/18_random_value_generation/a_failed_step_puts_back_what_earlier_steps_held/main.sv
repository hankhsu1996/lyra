// A size a `foreach` over its array reads is a state variable to it (LRM
// 18.5.7.1), and a variable a function is handed is chosen ahead of the
// constraint the function's result enters (LRM 18.5.11). Lyra chooses each
// such value in a step of its own, before the rest, and holds it: the size
// among those some assignment allows were the `foreach` not iterating yet, so
// here 3 is chosen in about a third of the calls, and the `foreach` then
// cannot hold and the call fails. A call that fails leaves every variable as
// it was, the array's size and the value the function was handed included,
// and calls no `post_randomize` (LRM 18.6.3). An array of arrays is put back
// whole, its own size, each inner size and each element, where one step held
// the outer size and an inner one, both handed to one function.
module Top;
  class Split;
    rand bit [3:0] d[];
    rand bit [3:0] k;
    rand bit [3:0] j;
    int finished;
    function automatic bit [3:0] same(bit [3:0] v);
      return v;
    endfunction
    constraint c {
      d.size() inside {[1:3]};
      j == same(k);
      foreach (d[i]) (i == 2) -> (d[i] == 0 && d[i] == 1);
    }
    function void post_randomize();
      finished++;
    endfunction
  endclass

  class Rows;
    rand bit [3:0] e[][];
    function automatic bit both(int outer, int inner);
      return outer >= 1 && inner >= 1;
    endfunction
    constraint c {
      e.size() inside {[1:2]};
      e[0].size() inside {[1:3]};
      both(e.size(), e[0].size()) == 1;
      foreach (e[i, j]) (j == 2) -> (e[i][j] == 0 && e[i][j] == 1);
    }
  endclass

  initial begin
    static Split split = new;
    static Rows rows = new;
    int failed;
    int finished;
    int rows_failed;
    int rows_answered;
    for (int n = 0; n < 64; n++) begin
      split.d = new[1];
      split.d[0] = 9;
      split.k = 7;
      split.j = 7;
      finished = split.finished;
      if (split.randomize() === 1) begin
        if (split.d.size() > 2 || split.j !== split.k)
          $fatal(1, "a call answered %p with j %0d and k %0d", split.d, split.j, split.k);
        if (split.finished !== finished + 1) $fatal(1, "an answer ran no post_randomize");
      end else begin
        failed++;
        if (split.d.size() !== 1 || split.d[0] !== 9)
          $fatal(1, "a failed call left the array %p", split.d);
        if (split.k !== 7 || split.j !== 7)
          $fatal(1, "a failed call left k %0d and j %0d", split.k, split.j);
        if (split.finished !== finished) $fatal(1, "a failed call ran post_randomize");
      end
    end
    if (failed == 0) $fatal(1, "no call chose the size its foreach cannot hold");
    for (int n = 0; n < 64; n++) begin
      rows.e = new[1];
      rows.e[0] = new[1];
      rows.e[0][0] = 9;
      if (rows.randomize() === 1) begin
        rows_answered++;
        foreach (rows.e[i])
          if (rows.e[i].size() > 2) $fatal(1, "a call answered the rows %p", rows.e);
      end else begin
        rows_failed++;
        if (rows.e.size() !== 1 || rows.e[0].size() !== 1 || rows.e[0][0] !== 9)
          $fatal(1, "a failed call left the rows %p", rows.e);
      end
    end
    if (rows_failed == 0 || rows_answered == 0)
      $fatal(1, "the rows failed %0d calls and answered %0d", rows_failed, rows_answered);
    $display("All checks passed");
  end
endmodule
