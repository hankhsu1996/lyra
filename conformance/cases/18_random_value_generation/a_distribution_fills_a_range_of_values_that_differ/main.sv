// A distribution is a set membership as well as weights (LRM 18.5.3), so values
// that must all differ (LRM 18.5.4) and share the items of one leave some items
// no value: once every number of an item is taken, whatever that item weighs,
// what is left lies in the others. A call succeeds exactly where the values
// have a solution (LRM 18.6.3).
module Top;
  class Apart;
    rand bit [31:0] x[32];
    constraint c {
      unique {x};
      foreach (x[i]) x[i] dist {[0:19] :/ 3, [100:119] :/ 1};
    }
  endclass

  // No item runs out before the items it shares numbers with.
  class Overlapping;
    rand bit [63:0] x[30];
    constraint c {
      unique {x};
      foreach (x[i]) x[i] dist {[0:19] :/ 3, [10:29] :/ 1};
    }
  endclass

  // Each number is taken, in a row of items that each reach into the next.
  class Row;
    rand byte x[25];
    constraint c {
      unique {x};
      foreach (x[i])
        x[i] dist {[-10:-1] :/ 3, [-5:4] :/ 1, [0:9] :/ 1, [5:14] :/ 1};
    }
  endclass

  // Values in increasing order fill the first item before they reach the second.
  class Ascending;
    rand bit [7:0] x[24];
    constraint c {
      foreach (x[i]) if (i > 0) x[i-1] < x[i];
      foreach (x[i]) x[i] dist {[0:11] :/ 9, [100:115] :/ 1};
    }
  endclass

  // One number short.
  class Short;
    rand bit [31:0] x[31];
    constraint c {
      unique {x};
      foreach (x[i]) x[i] dist {[0:19] :/ 3, [10:29] :/ 1};
    }
  endclass

  int wrong;

  initial begin
    Apart apart;
    Overlapping overlapping;
    Row row;
    Ascending ascending;
    Short too_many;
    apart = new;
    overlapping = new;
    row = new;
    ascending = new;
    too_many = new;
    wrong = 0;
    repeat (4) begin
      if (apart.randomize() != 1) wrong++;
      foreach (apart.x[i]) begin
        if (!(apart.x[i] inside {[0:19], [100:119]})) wrong++;
        for (int j = 0; j < i; j++) if (apart.x[i] == apart.x[j]) wrong++;
      end
      if (overlapping.randomize() != 1) wrong++;
      foreach (overlapping.x[i]) begin
        if (overlapping.x[i] > 29) wrong++;
        for (int j = 0; j < i; j++)
          if (overlapping.x[i] == overlapping.x[j]) wrong++;
      end
      if (row.randomize() != 1) wrong++;
      foreach (row.x[i]) begin
        if (row.x[i] < -10 || row.x[i] > 14) wrong++;
        for (int j = 0; j < i; j++) if (row.x[i] == row.x[j]) wrong++;
      end
      if (ascending.randomize() != 1) wrong++;
      foreach (ascending.x[i]) begin
        if (!(ascending.x[i] inside {[0:11], [100:115]})) wrong++;
        if (i > 0 && ascending.x[i-1] >= ascending.x[i]) wrong++;
      end
      if (too_many.randomize() != 0) wrong++;
    end
  end

  final begin
    if (wrong !== 0) $fatal(1, "%0d answers were wrong", wrong);
    $display("All checks passed");
  end
endmodule
