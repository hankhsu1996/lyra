// `$finish` ends the simulation (LRM 20.2), and the final procedures then run
// once each (LRM 9.2.3). A final procedure may enter a named block, disable it
// from inside and go on past it (LRM 9.6.2), and it does so whatever the
// processes the run ended were doing: here one ended the run from inside two
// named blocks, below a chain of calls each inside a block of the same
// function, and another was waiting inside a block.
module Top;
  int ran_on = 0;
  int entered = 0;

  function automatic int guarded(int depth, bit ends_the_run);
    begin : guarded_part
      entered++;
      if (depth > 0) void'(guarded(depth - 1, ends_the_run));
      else if (ends_the_run) $finish;
      else disable guarded_part;
      return 1;
    end
    return 2;
  endfunction

  initial begin : waiting
    #100;
    ran_on++;
  end

  initial begin
    #5;
    begin : around
      begin : last
        void'(guarded(3, 1));
      end
    end
    #1;
    ran_on++;
  end

  int answered;
  int past = 0;
  final begin
    begin : own
      answered = guarded(0, 0);
      if (answered == 2) disable own;
      past = 1;
    end
    if (answered !== 2)
      $fatal(1, "answered was %0d, expected 2", answered);
    if (past !== 0) $fatal(1, "past was %0d, expected 0", past);
    if (ran_on !== 0) $fatal(1, "ran_on was %0d, expected 0", ran_on);
    if (entered !== 5) $fatal(1, "entered was %0d, expected 5", entered);
    $display("All checks passed");
  end
endmodule
