// An asynchronous abort settles the attempts under evaluation at the time step
// its condition's sampled value is true at (LRM 16.12.14). One that a `disable
// iff` ended before then has no verdict (LRM 16.12), and neither has one a Kill
// ended, while Off stops new attempts alone and leaves those begun to be
// settled (LRM 20.11).
module Checked #(int N) (input bit clk);
  logic [3:0] v = 0;
  logic unknown = 0;
  int element[4];
  string text = "";
  bit off = 0;
  int failed[string];
  int held = 0;

  default clocking @(posedge clk); endclocking
  sequence nine; ##9 1; endsequence

  function automatic void fails(string form);
    failed[form]++;
    if ($time != 43 && !(form == "unknown" && $time == 44))
      $fatal(1, "%s: failed at %0t", form, $time);
  endfunction

  Killed: assert property (reject_on (v[0]) nine) else fails("killed");
  Off: assert property (reject_on (v[0]) nine) else fails("off");
  assert property (disable iff (off) reject_on (v[0]) nine)
    else fails("disabled");
  assert property (disable iff (v[1]) reject_on (v[0]) nine)
    else fails("not disabled");
  assert property (reject_on (element[N] == 3) nine) else fails("element");
  assert property (reject_on (text == "go") nine) else fails("text");
  // An unknown is not true, and one that becomes 1 is.
  assert property (reject_on (unknown) nine) else fails("unknown");
  cover property (accept_on (v[0]) nine) held++;

  // The clock ticks at 5, 15, 25 and 35. What is written at 42 is sampled
  // true at 43.
  initial begin
    #32 unknown = 'x;
    #10 v[0] = 1;
    element[N] = 3;
    text = "go";
    #1 $assertkill(0, Killed);
    $assertoff(0, Off);
    off = 1;
    unknown = 1;
    v[0] = 0;
    element[N] = 0;
    text = "";
    #1 unknown = 0;
    v[1] = 1;
    #1;
    if (failed.exists("killed")) $fatal(1, "killed: %0d", failed["killed"]);
    if (failed.exists("disabled"))
      $fatal(1, "disabled: %0d", failed["disabled"]);
    if (failed["off"] != 4) $fatal(1, "off: %0d", failed["off"]);
    if (failed["not disabled"] != 4)
      $fatal(1, "not disabled: %0d", failed["not disabled"]);
    if (failed["element"] != 4) $fatal(1, "element: %0d", failed["element"]);
    if (failed["text"] != 4) $fatal(1, "text: %0d", failed["text"]);
    if (failed["unknown"] != 4) $fatal(1, "unknown: %0d", failed["unknown"]);
    if (held != 4) $fatal(1, "cover: %0d", held);
  end
endmodule

module Top;
  bit clk;
  initial repeat (8) #5 clk = !clk;
  Checked #(1) first (clk);
  Checked #(2) second (clk);
  initial #50 $display("All checks passed");
endmodule
