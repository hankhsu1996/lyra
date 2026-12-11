// The standard leaves the order of the processes one change wakes open
// (LRM 4.7), so a process that reads both the changed value and what another
// woken process computes from it may run before that process, read the old
// value, and run again once the new one lands. Lyra runs the processes of one
// instance's code, its generate blocks included, that one change wakes in an
// order where a process that writes a variable runs before a process that
// reads it, so each of the readers here runs once for the change, though every
// one is written before its writer and begins its wait first. The writer is a
// continuous assignment, an `always_comb`, a procedure that writes through a
// function of the module, a continuous assignment to a net, and a pair inside
// a generate block; and the two are apart, the writer in the module and the
// reader in a generate block, and the other way round.
//
// Each reader counts its runs in a variable of its own, through a function, so
// the count is no part of what its `@*` waits for (LRM 9.4.2.2) and no reader
// reads what another writes.
module Top;
  logic a = 0;
  int runs0 = 0, runs1 = 0, runs2 = 0, runs3 = 0, runs4 = 0, runs5 = 0;
  int runs6 = 0;

  function automatic void ran0();
    runs0++;
  endfunction
  function automatic void ran1();
    runs1++;
  endfunction
  function automatic void ran2();
    runs2++;
  endfunction
  function automatic void ran3();
    runs3++;
  endfunction
  function automatic void ran4();
    runs4++;
  endfunction
  function automatic void ran5();
    runs5++;
  endfunction
  function automatic void ran6();
    runs6++;
  endfunction

  logic c0, d0;
  always @* begin
    d0 = c0 ^ a;
    ran0();
  end
  assign c0 = ~a;

  logic c1, d1;
  always @* begin
    d1 = c1 ^ a;
    ran1();
  end
  always_comb c1 = ~a;

  logic c2, d2;
  function automatic void set_c2(logic from);
    c2 = ~from;
  endfunction
  always @* begin
    d2 = c2 ^ a;
    ran2();
  end
  always @* set_c2(a);

  wire c3;
  logic d3;
  always @* begin
    d3 = c3 ^ a;
    ran3();
  end
  assign c3 = ~a;

  if (1) begin : block
    logic c4, d4;
    always @* begin
      d4 = c4 ^ a;
      ran4();
    end
    assign c4 = ~a;
  end

  logic c5;
  if (1) begin : reads_in_block
    logic d5;
    always @* begin
      d5 = c5 ^ a;
      ran5();
    end
  end
  assign c5 = ~a;

  logic c6, d6;
  always @* begin
    d6 = c6 ^ a;
    ran6();
  end
  if (1) begin : writes_in_block
    assign c6 = ~a;
  end

  initial begin
    #1 {runs0, runs1, runs2, runs3, runs4, runs5, runs6} = '0;
    a = 1;
    #1;
    if ({d0, d1, d2, d3, block.d4, reads_in_block.d5, d6} !== 7'b1111111)
      $fatal(1, "the readers computed %b, expected 1111111",
             {d0, d1, d2, d3, block.d4, reads_in_block.d5, d6});
    if ({runs0, runs1, runs2, runs3, runs4, runs5, runs6} != {7{32'sd1}})
      $fatal(1,
             "the readers ran %0d %0d %0d %0d %0d %0d %0d times, expected 1 each",
             runs0, runs1, runs2, runs3, runs4, runs5, runs6);
    $display("All checks passed");
  end
endmodule
