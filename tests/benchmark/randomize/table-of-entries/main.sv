// @measure: run
// @work: call
//
// Each call fills eight entries that each take a key from a pool, no two the
// same one, with ranks in order up to one that differs from call to call, so
// what a call costs is counting values that a table and an order tie at once.
module Top;
  class Table;
    rand int unsigned pick[8];
    rand bit [27:0] key[8];
    rand bit [5:0] rank[8];
    bit [27:0] pool[16];
    bit [5:0] highest;
    constraint tied {
      foreach (pick[i]) {
        pick[i] < 16;
        foreach (pool[j]) pick[i] == j -> key[i] == pool[j];
        if (i > 0) rank[i] >= rank[i-1];
      }
      rank[7] <= highest;
      unique {pick};
    }

    function new();
      foreach (pool[j]) pool[j] = 28'(j * 7919 + 13);
    endfunction
  endclass

  initial begin
    int num_calls;
    int drawn;
    int level;
    automatic Table t = new;

    if (!$value$plusargs("work=%d", num_calls)) num_calls = 1;

    drawn = 0;
    level = 0;
    for (int n = 0; n < num_calls; n++) begin
      t.highest = 6'(20 + n % 40);
      if (t.randomize()) drawn++;
      if (t.rank[0] == t.rank[7]) level++;
    end

    $display("table-of-entries done: drawn=%0d level=%0d", drawn, level);
    $finish;
  end
endmodule
