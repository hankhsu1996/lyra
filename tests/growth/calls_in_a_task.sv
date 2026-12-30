// N calls in the body of a task, each handing a function numbers and answering
// nothing, under a condition of its own. What a call hands over and what it
// answers are the call's alone, so a step adds little more than the call to
// what is built, and nothing to what a task standing at the wait behind them
// holds.
// @built: optimized
// @each-adds: bytes along cpp, bytes at most 64 along llvm,
// @each-adds: held.most bytes while not ranking at most 1 along llvm
// @each-adds: mir.statements 2, mir.constants 1, lir.constants 1
// @each-adds: hir.entries walked, mir.entries walked, lir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  logic [31:0] mem [256];

  function automatic void put(input int at, input logic [31:0] v);
    mem[at & 255] = v;
  endfunction

  task automatic chooses_one(input int chosen, k, input logic [31:0] v);
[[    if (chosen == {i}) put(k + {i}, v);|
]]
    #1;
    mem[k & 255] = v;
  endtask

  initial begin
    for (int i = 0; i < 300; i++) begin
      fork
        automatic int at = i;
        chooses_one(at, at, at);
      join_none
    end
    #2 $finish;
  end
endmodule
