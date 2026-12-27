// N writes in each of three bodies, each through values the write alone uses:
// where the element lies, and which bits of it are written (LRM 7.4.5, 11.5.1).
// Two of the bodies are tasks standing at a wait, one ahead of the writes and
// one in a loop around them, and what a task keeps while it waits is what is
// used after the wait, so a step holds nothing more. The third is a function
// calling itself, which keeps as little for each call it is inside, so a depth
// it returns from does not follow N.
// @built: optimized
// @each-adds: bytes,
// @each-adds: held.most bytes while not ranking at most 1 along llvm
// @each-adds: mir.statements, mir.constants 1, lir.constants 1,
// @each-adds: hir.entries walked, mir.entries walked, lir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  int chosen;
  int elements [300];
  logic [199:0] bits [4];
  int returned;

  task automatic waits_ahead(int at);
    #1;
[[    if (chosen > {i}) begin
      elements[at + {i}] = at;
      bits[at % 4][at +: 8] = 8'(at);
    end|
]]
  endtask

  task automatic waits_in_a_loop(int at);
    forever begin
      #1;
[[      if (chosen > {i}) begin
        elements[at + {i}] = at;
        bits[at % 4][at +: 8] = 8'(at);
      end|
]]
    end
  endtask

  function automatic void calls_itself(int at);
[[    if (chosen > {i}) begin
      elements[at + {i}] = at;
      bits[at % 4][at +: 8] = 8'(at);
    end|
]]
    if (at > 0) calls_itself(at - 1);
    returned++;
  endfunction

  initial begin
    for (int i = 0; i < 100; i++) begin
      fork
        automatic int at = i;
        waits_ahead(at);
        waits_in_a_loop(at);
      join_none
    end
    calls_itself(999);
    if (returned != 1000) $fatal(1, "%0d calls returned", returned);
    #3 $finish;
  end
endmodule
