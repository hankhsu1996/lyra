// N conditional statements of a task and of a function, each making writes that
// fork within one statement: an element of an unpacked array at a chosen index,
// which may be out of range (LRM 7.4.5), bits of a packed value that may lie
// partly outside it (LRM 11.5.1), and a variable something may wait on. A step
// holds a string too, which every way out of its block ends. None of them
// loops, so a step's code never goes back to code before it.
// @each-adds: bytes,
// @each-adds: mir.constants 3, lir.constants 3, mir.static data 2
// @each-adds: mir.statements,
// @each-adds: hir.members read, hir.entries walked, mir.entries walked, lir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  int chosen;
  logic [7:0] elements [64];
  logic [199:0] bits;

  task automatic by_task(int which, int at);
[[    if (which == {i}) begin
      string said;
      said = $sformatf("%0d", at);
      elements[at + {i}] = 8'(said.len());
      bits[at +: 8] = elements[at];
    end|
]]
  endtask

  function automatic void by_function(int which, int at);
[[    if (which == {i}) begin
      string said;
      said = $sformatf("%0d", at);
      elements[at + {i}] = 8'(said.len());
      bits[at +: 8] = elements[at];
    end|
]]
  endfunction

  initial begin
    by_task(chosen, chosen);
    by_function(chosen, chosen);
  end
endmodule
