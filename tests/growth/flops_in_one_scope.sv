// N `always_ff` procedures written in one scope, each copying a bit of its own
// at the rise of one clock (LRM 9.2.2.4), so each waits on one part, and one
// procedure that raises the clock at time 1, after which the flops are ranked
// and each makes a nonblocking update (LRM 10.4.2). Each flop is a procedure of
// its own text, so a step adds its body and its record, and the record of what
// it accesses: the bit it reads and the bit it writes. What the run holds for
// each flop is held to a bound: 72 bytes for a process and 48 for each part it
// waits on; 112 for a process that waits for its clock with the others, and 32
// for each variable it reads or writes, which is what lets an edge pass it by;
// and while it is being found which do, what their bodies state they use.
// @each-adds: bytes,
// @each-adds: mir.callables 2, lir.functions 3,
// @each-adds: mir.closures 1, lir.closures 1, mir.captures 2, lir.captures 2,
// @each-adds: mir.constants 7, lir.constants 7, mir.static data 1,
// @each-adds: mir.types 3, lir.types 3
// @each-adds: mir.statements 14
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
// @each-adds: held.bytes after ranking at most 296 along llvm,
// @each-adds: held.most bytes while ranking at most 296 along llvm,
// @each-adds: held.most bytes while not ranking at most 560 along llvm
module Top #(parameter int N = 4);
  logic clk;
  logic [N-1:0] d, q;
[[  always_ff @(posedge clk) q[{i}] <= d[{i}];|
]]
  initial begin
    clk = 0;
    #1 clk = 1;
  end
endmodule
