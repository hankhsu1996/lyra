// @measure: run
// @work: call
//
// Each call fills eight elements no two of which may begin at the same number,
// beside state that differs from call to call and is read only where an element
// is in use, which none may be. The solutions are the same at every call, so
// past the first one this costs seeing that they are.
module Top;
  class Slot;
    rand bit used;
    rand bit marked;
    rand bit [7:0] lo, hi;
    bit allowed;
    bit parity;
    constraint c {
      used -> allowed;
      marked == (used && parity);
      if (used) lo < hi;
    }
  endclass
  class Table;
    rand Slot s[8];
    constraint apart {
      foreach (s[i]) foreach (s[j]) if (j < i) s[i].lo != s[j].lo;
    }
    function new();
      foreach (s[i]) s[i] = new;
    endfunction
  endclass

  initial begin
    int num_calls;
    int drawn;
    int marked;
    automatic Table t = new;

    if (!$value$plusargs("work=%d", num_calls)) num_calls = 1;

    drawn = 0;
    marked = 0;
    for (int n = 0; n < num_calls; n++) begin
      foreach (t.s[i]) t.s[i].parity = n[i];
      if (t.randomize()) drawn++;
      foreach (t.s[i]) if (t.s[i].marked) marked++;
    end

    $display("beside-idle-state done: drawn=%0d marked=%0d", drawn, marked);
    $finish;
  end
endmodule
