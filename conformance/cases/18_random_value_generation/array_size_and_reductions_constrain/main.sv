// The size of a random dynamic array or queue is chosen where a constraint
// names it, before its elements are, and the array is resized to it (LRM
// 18.4, 18.5.7.1); a size may be named in `solve ... before`, every size the
// constraints allow leaves its elements an answer, and a soft constraint on a
// size holds where the hard ones allow it (LRM 18.5.13), at the value a `randc`
// variable it reads takes, which is chosen first (LRM 18.4.2). A reduction of
// an array -- sum(), xor(), with or without a `with` clause naming the element
// and its index -- is an expression over its elements a constraint can hold
// (LRM 18.5.7.2). Where an element is itself an array, the clause reaches its
// elements through `item` as through the array, each a random variable (LRM
// 7.12.4, 18.4), and a function the clause calls on one of them reads it as
// chosen (LRM 18.5.11).
module Top;
  class Arrays;
    rand bit [7:0] data[];
    rand bit [7:0] tail[$];
    rand int count;
    rand bit [3:0] lanes[4];
    rand bit [7:0] preferred[];
    constraint sized {
      data.size() == count;
      count inside {[2:5]};
      foreach (data[i]) data[i] >= 10;
    }
    constraint queued {
      tail.size() > 0;
      tail.size() < 3;
      solve tail.size() before count;
      foreach (tail[i]) tail[i] > 200;
    }
    constraint preferred_size {
      soft preferred.size() == 3;
      soft preferred.size() == 40;
      preferred.size() < 10;
    }
    constraint summed {
      lanes.sum() with (int'(item)) == 30;
      foreach (lanes[i]) lanes[i] > 0;
    }
    constraint weighted {
      data.sum() with (int'(item) * (item.index + 1)) < 1000;
      data.xor() != 0;
    }
    rand bit [3:0] grid[2][3];
    rand int total;
    constraint rows {
      grid.sum() with (int'(item[1])) == 25;
      grid.sum() with (int'(item[2]) * (item.index + 1)) == 9;
      total == grid.sum() with (same(item[0]));
    }
    function int same(bit [3:0] v);
      return v;
    endfunction
  endclass

  // The size follows a cyclic variable, which is chosen before it, through one
  // that equals it.
  class SizedByCycle;
    randc bit [1:0] turn;
    rand bit [1:0] same;
    rand bit [7:0] data[];
    constraint c {
      same == turn;
      soft data.size() == same + 1;
      data.size() < 9;
    }
  endclass

  // A turn that allows one size alone is still one of the cycle.
  class SizeLeavesTheCycle;
    randc bit [1:0] turn;
    rand bit [7:0] data[];
    constraint c {
      data.size() < 4;
      turn == 0 -> data.size() == 0;
      foreach (data[i]) data[i] == i;
    }
  endclass

  int calls;
  int violations;

  initial begin
    Arrays a;
    SizedByCycle s;
    SizeLeavesTheCycle l;
    a = new;
    s = new;
    l = new;
    repeat (8) begin
      if (s.randomize() !== 1) $fatal(1, "a size beside a cycle has no answer");
      if (s.data.size() !== s.turn + 1)
        $fatal(1, "a size was %0d in turn %0d", s.data.size(), s.turn);
    end
    repeat (20) begin
      bit [3:0] turns;
      turns = 0;
      repeat (4) begin
        if (l.randomize() !== 1) $fatal(1, "a size a cycle limits has no answer");
        if (l.turn == 0 && l.data.size() !== 0)
          $fatal(1, "a size was %0d in turn 0", l.data.size());
        turns[l.turn] = 1;
      end
      if (turns !== 4'b1111) $fatal(1, "a cycle beside a size repeated a value");
    end
    calls = -1;
    violations = -1;

    calls = 0;
    violations = 0;
    for (int n = 0; n < 100; n++) begin
      int sum;
      bit [7:0] parity;
      calls += a.randomize();
      if (a.data.size() != a.count) violations++;
      foreach (a.data[i]) if (a.data[i] < 10) violations++;
      if (a.tail.size() < 1 || a.tail.size() > 2) violations++;
      foreach (a.tail[i]) if (a.tail[i] <= 200) violations++;
      sum = 0;
      foreach (a.lanes[i]) begin
        sum += a.lanes[i];
        if (a.lanes[i] == 0) violations++;
      end
      if (sum != 30) violations++;
      parity = 0;
      foreach (a.data[i]) parity ^= a.data[i];
      if (parity == 0) violations++;
      if (a.preferred.size() != 3) violations++;
      if (int'(a.grid[0][1]) + int'(a.grid[1][1]) != 25) violations++;
      if (int'(a.grid[0][2]) + 2 * int'(a.grid[1][2]) != 9) violations++;
      if (a.total != int'(a.grid[0][0]) + int'(a.grid[1][0])) violations++;
    end
  end

  final begin
    if (calls !== 100) $fatal(1, "%0d of 100 calls succeeded", calls);
    if (violations !== 0) $fatal(1, "%0d constraint violations", violations);
    $display("All checks passed");
  end
endmodule
