// `$past(e)` is the sampled value of `e` in a time step before the one it is
// read in (LRM 16.9.3), as Annex F.6.2 writes it: the value of `$past(e1, n, e2,
// c)` at one tick is the value of `e1` at the nth tick before. Where `e` holds a
// function call, the sampled value is the function applied to the sampled values
// of its arguments "at the time of the expression evaluation" (LRM 16.5.1), so
// the past value is what the call answered in that earlier step. The two tell
// apart where the function's answer follows what no argument names: a variable
// it reads by its own name, `$time`. A value change function compares the
// sampled value of the same earlier step (LRM 16.9.3).
//
// Where the tick named comes before the first, the answer is the expression
// over the default sampled values of its variables (LRM 16.5.1, 16.9.3), which
// does not say what a function called for it reads by its own name. So a call is
// checked there only while such a variable still holds the value it was
// declared with, and `$time` is not.
package Offsets;
  int offset = 100;
  function automatic int add(int v);
    return v + offset;
  endfunction
endpackage

module Top;
  bit clk;
  bit gate = 1;
  int cnt = 10;
  int factor = 1;
  int q[$] = '{1, 2};
  int checks = 0;
  int failures = 0;

  // What a call answers at each tick, recorded as the tick finds it.
  int added[$];
  int scaled[$];
  int items[$];
  time at[$];

  always #5 clk = !clk;
  // What the functions read changes between ticks, so a tick finds it settled.
  always @(negedge clk) begin
    cnt = cnt + 1;
    Offsets::offset = Offsets::offset + 100;
    factor = factor + 1;
  end

  function automatic int scale(int v);
    return v * factor;
  endfunction

  function automatic int item_sum(int v);
    return q[0] * factor + q[1] * factor + v;
  endfunction

  task automatic check(longint got, longint want, string what);
    checks++;
    if (got !== want) begin
      failures++;
      $display("tick %0d: %s was %0d, expected %0d", added.size(), what, got,
               want);
    end
  endtask

  always @(posedge clk) begin
    added.push_back(Offsets::add(cnt));
    scaled.push_back(scale(cnt));
    items.push_back(item_sum(0));
    at.push_back($time);

    check($past(Offsets::add(cnt)), added.size() > 1 ? added[$-1] : 110,
          "$past of a package function");
    check($past(scale(cnt)), scaled.size() > 1 ? scaled[$-1] : 10,
          "$past of a module function");
    if (scaled.size() != 2)
      check($past(scale(cnt), 2), scaled.size() > 2 ? scaled[$-2] : 10,
            "$past two ticks back");
    check($past(scale(cnt) + 1), (scaled.size() > 1 ? scaled[$-1] : 10) + 1,
          "$past of an operation over a call");
    if (at.size() > 1) check($past($time), at[$-1], "$past($time)");
    // The iterator belongs to the call, so the call within it is made then too.
    check($past(q.sum() with (scale(item))),
          items.size() > 1 ? items[$-1] : 3, "$past of a call per element");
    if (scaled.size() != 2)
      check($past($past(scale(cnt))), scaled.size() > 2 ? scaled[$-2] : 10,
            "$past of $past");
    // Before the first tick it answered 1, which is what it answers there.
    check($changed(scale(1)), added.size() > 1, "$changed of a call");
    check($stable(scale(1)), added.size() == 1, "$stable of a call");
  end

  // An automatic variable is read as it is now whichever tick is named (LRM
  // 16.5.1), and what the static ones held is still the earlier tick's.
  int table_q[2] = '{5, 6};
  function automatic int twice(int v);
    return v * 2;
  endfunction
  always @(negedge clk) table_q[1] = table_q[1] + 1;
  int last_seen = 6;
  always @(posedge clk) begin
    for (int i = 0; i < 2; i++)
      check($past(twice(table_q[i])), i == 0 ? 10 : last_seen * 2,
            "$past of a call over an automatic index");
    last_seen = table_q[1];
  end

  // The same in an assertion, whose clock is the one it samples against.
  int agreed = 0;
  assert property (@(posedge clk) $past(scale(cnt)) == $past(cnt * factor))
    agreed++;
  else begin
    failures++;
    $display("%0t: a call and its operands disagree", $time);
  end

  initial #48 $finish;

  final begin
    // Eleven at each of five ticks, but the three no clause settles.
    if (checks != 5 * 11 - 3)
      $fatal(1, "%0d checks ran, expected %0d", checks, 5 * 11 - 3);
    if (agreed != 5) $fatal(1, "%0d ticks agreed, expected 5", agreed);
    if (failures != 0) $fatal(1, "%0d of %0d checks failed", failures, checks);
    $display("All checks passed");
  end
endmodule
