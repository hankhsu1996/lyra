// A value a statement computes is there for as long as the statement reads it,
// whatever time passes inside the statement and however often a loop runs it:
// one an event expression or a wait condition compares against each time it is
// evaluated (LRM 9.4.2, 9.4.3), one a delay keeps ahead of the assignment it
// controls (LRM 9.4.5), and one kept in a variable over a wait only some passes
// reach. A process that disables a block standing in such a statement (LRM
// 9.6.2) ends the statement with the value it keeps, and the statements after
// the block run as ever.
module Top;
  int tick;
  string word;
  real level;
  logic [199:0] wide;
  string kept;
  real total;
  int passes;
  int entered;

  function automatic string spelled(int i);
    return $sformatf("a string long enough to own storage %0d", i);
  endfunction

  always #1 begin
    tick = tick + 1;
    word = spelled(tick);
    level = tick * 0.5;
  end

  task automatic waits_in_expressions();
    @(word == {spelled(3), ""});
    if (tick !== 3) $fatal(1, "the event came at tick %0d", tick);
    wait (level + 0.25 > 2.5 && word != {spelled(4), ""});
    if (tick !== 5) $fatal(1, "the wait ended at tick %0d", tick);
    kept = #2 {spelled(tick), "!"};
    if (kept != {spelled(5), "!"}) $fatal(1, "kept was %s", kept);
  endtask

  task automatic waits_on_some_passes();
    for (int i = 0; i < 9; i++) begin
      string own = spelled(i);
      real half = i * 0.5;
      logic [199:0] one = 200'(1) << (i * 20);
      if (i % 3 == 1) #1;
      total = total + half + 0.125;
      wide = wide | one;
      if (own != spelled(i)) $fatal(1, "pass %0d kept %s", i, own);
    end
  endtask

  task automatic is_left_while_it_waits(int i);
    begin : one_pass
      real answered;
      string late;
      answered = scaled(2.5, {spelled(i), "?"}, 200'h1_0000_0000_0000_0000_0000);
      if (answered != 2.5 * i) $fatal(1, "answered %f at %0d", answered, i);
      late = #3 {spelled(i), "!"};
      if (late != {spelled(i), "!"}) $fatal(1, "late was %s", late);
      passes = passes + 1;
    end
    entered = entered + 1;
  endtask

  function automatic real scaled(real scale, string named, logic [199:0] mask);
    int at = named.substr(36, 36).atoi();
    if (mask[80] !== 1'b1) $fatal(1, "mask was %h", mask);
    return scale * at;
  endfunction

  initial begin
    wide = '0;
    waits_in_expressions();
    waits_on_some_passes();
    for (int i = 0; i < 6; i++)
      fork
        is_left_while_it_waits(i);
        #1 if (i % 3 == 0) disable is_left_while_it_waits.one_pass;
      join
    if (total != 19.125) $fatal(1, "total was %f, expected 19.125", total);
    if (wide !== 200'h10000100001000010000100001000010000100001)
      $fatal(1, "wide was %h", wide);
    if (passes !== 4) $fatal(1, "%0d passes ended", passes);
    if (entered !== 6) $fatal(1, "went on after %0d blocks", entered);
    $display("All checks passed");
    $finish;
  end
endmodule
