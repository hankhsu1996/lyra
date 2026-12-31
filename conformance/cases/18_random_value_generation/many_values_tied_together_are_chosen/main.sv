// A call finds values for every random variable its constraints tie together
// wherever there are some, and fails only where there are none (LRM 18.3,
// 18.6.3), however many it ties at once: shares adding up to a total beside
// values that all differ (LRM 18.5.4), counted loops whose steps divide the way
// they go, entries that each take what a table holds for them and stand in
// order, a value taken from a list the call itself chooses (LRM 11.4.13), a
// product of two values and a third adding up to a number, and most of the
// numbers a width holds each taken once beside products with a limit and values
// that differ in rising order. Values chosen before
// another take each value that one can be chosen beside (LRM 18.5.9).
module Top;
  class Shares;
    rand int share[];
    rand bit [4:0] name[10];
    int total;
    constraint shared {
      share.size() == 20;
      foreach (share[i]) share[i] inside {[10:10000]};
      share.sum() == total;
      unique {name};
    }

    function void check();
      int sum = 0;
      bit [31:0] taken = 0;
      foreach (share[i]) begin
        if (!(share[i] inside {[10:10000]}))
          $fatal(1, "a share is %0d", share[i]);
        sum += share[i];
      end
      if (share.size() != 20 || sum != total)
        $fatal(1, "%0d shares of %0d add up to %0d", share.size(), total, sum);
      foreach (name[i]) begin
        if (taken[name[i]]) $fatal(1, "two names are %0d", name[i]);
        taken[name[i]] = 1;
      end
    endfunction
  endclass

  class Loops;
    rand int first[2], step[2], last[2];
    constraint counted {
      foreach (step[i]) {
        first[i] inside {[-10:10]};
        step[i] inside {[-10:10]};
        last[i] inside {[-20:20]};
        (last[i] - first[i]) % step[i] == 0;
        if (first[i] < last[i]) step[i] > 0;
        else step[i] < 0;
      }
      last[0] != last[1];
    }

    function void check();
      foreach (step[i]) begin
        if (step[i] == 0 || (last[i] - first[i]) % step[i] != 0 ||
            (first[i] < last[i]) != (step[i] > 0))
          $fatal(1, "a loop from %0d to %0d by %0d", first[i], last[i], step[i]);
      end
      if (last[0] == last[1]) $fatal(1, "both loops end at %0d", last[0]);
    endfunction
  endclass

  class Table;
    typedef struct {
      rand bit [27:0] key;
      rand bit [3:0] group;
      rand bit [5:0] rank;
      rand int unsigned pick;
    } entry_t;
    rand entry_t entry[8];
    bit [27:0] pool[16];
    constraint tied {
      foreach (entry[i]) {
        entry[i].pick < 16;
        foreach (pool[j]) entry[i].pick == j -> entry[i].key == pool[j];
        if (i > 0) entry[i].rank >= entry[i-1].rank;
        foreach (entry[j]) if (j < i) {
          entry[i].pick != entry[j].pick;
          !(entry[i].key == entry[j].key && entry[i].group == entry[j].group);
        }
      }
      entry[0].group == entry[1].group;
    }

    function new();
      foreach (pool[j]) pool[j] = 28'(j * 7919 + 13);
    endfunction

    function void check();
      bit [15:0] taken = 0;
      foreach (entry[i]) begin
        if (entry[i].pick >= 16) $fatal(1, "a pick is %0d", entry[i].pick);
        if (entry[i].key != pool[entry[i].pick] || taken[entry[i].pick])
          $fatal(1, "entry %0d holds %p", i, entry[i]);
        if (i > 0 && entry[i].rank < entry[i-1].rank)
          $fatal(1, "entry %0d ranks below the one before it", i);
        taken[entry[i].pick] = 1;
      end
      if (entry[0].group != entry[1].group) $fatal(1, "the groups differ");
    endfunction
  endclass

  class Chosen;
    rand bit [15:0] list[6];
    rand bit [15:0] value, other;
    constraint taken {
      foreach (list[i]) list[i] inside {[16'(i * 100) : 16'(i * 100 + 50)]};
      value inside {list, [900:910]};
      !(other inside {list, value});
      other < 600;
    }

    function void check();
      if (!(value inside {list, [900:910]}))
        $fatal(1, "%0d is not in %p", value, list);
      if (other inside {list, value} || other >= 600)
        $fatal(1, "%0d is in %p or is %0d", other, list, value);
    endfunction
  endclass

  class Scaled;
    rand bit [19:0] each, rest;
    rand bit [7:0] times;
    constraint added { 32'(each) * times + rest == 5_000_000; }

    function void check();
      if (32'(each) * times + rest != 5_000_000)
        $fatal(1, "%0d times %0d and %0d", times, each, rest);
    endfunction
  endclass

  class Placed;
    rand bit [7:0] name[200];
    rand bit [15:0] width[32], height[32];
    rand bit [6:0] start[40];
    constraint apart {
      unique {name};
      unique {width};
      foreach (width[i]) 32'(width[i]) * height[i] <= 100_000;
      unique {start};
      foreach (start[i]) if (i > 0) start[i] >= start[i-1];
    }

    function void check();
      bit [255:0] taken = 0;
      foreach (name[i]) begin
        if (taken[name[i]]) $fatal(1, "two of 200 names are %0d", name[i]);
        taken[name[i]] = 1;
      end
      foreach (width[i]) begin
        if (32'(width[i]) * height[i] > 100_000)
          $fatal(1, "a place is %0d by %0d", width[i], height[i]);
        foreach (width[j]) if (j < i && width[i] == width[j])
          $fatal(1, "two places are %0d wide", width[i]);
      end
      foreach (start[i]) if (i > 0 && start[i] <= start[i-1])
        $fatal(1, "%0d starts after %0d", start[i], start[i-1]);
    endfunction
  endclass

  class Ordered;
    rand bit [31:0] x, y;
    rand bit [1:0] low;
    constraint held {
      x * y >= 32'h8000_0000;
      low != x[1:0];
      solve x, y before low;
    }

    function void check();
      if (x * y < 32'h8000_0000 || low == x[1:0])
        $fatal(1, "%0d, %0d and %0d", x, y, low);
    endfunction
  endclass

  initial begin
    automatic Ordered ordered = new;
    automatic bit [3:0] seen = 0;
    automatic Shares shares = new;
    automatic Loops loops = new;
    automatic Table entries = new;
    automatic Chosen chosen = new;
    automatic Scaled scaled = new;
    automatic Placed placed = new;
    repeat (10) begin
      shares.total = 10000;
      if (!shares.randomize()) $fatal(1, "no shares of 10000");
      shares.check();
      // The least any twenty shares add up to, then less.
      shares.total = 200;
      if (!shares.randomize()) $fatal(1, "no shares of 200");
      shares.check();
      shares.total = 199;
      if (shares.randomize()) $fatal(1, "shares of 199");
      if (!loops.randomize()) $fatal(1, "no loops");
      loops.check();
      if (!entries.randomize()) $fatal(1, "no entries");
      entries.check();
      if (!chosen.randomize()) $fatal(1, "no value of the list");
      chosen.check();
      if (!scaled.randomize()) $fatal(1, "no product and rest");
      scaled.check();
      if (!placed.randomize()) $fatal(1, "no places");
      placed.check();
    end
    // Each is the number about one call in four.
    repeat (200) begin
      if (!ordered.randomize()) $fatal(1, "no product");
      ordered.check();
      seen[ordered.x[1:0]] = 1;
    end
    if (seen != 4'b1111) $fatal(1, "the low bits were only %b", seen);
    $display("All checks passed");
  end
endmodule
