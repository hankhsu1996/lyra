// N writes of a part of a variable in one body, in a task and in a function: an
// element at a chosen index (LRM 7.4.5), a member of an element (LRM 7.2),
// chosen bits (LRM 11.5.1), and an element read and written by one statement
// (LRM 11.4.1). What each write has to do for whoever waits on the variable is
// the same whatever is written, so a step adds to its body what naming the part
// and the value takes, and no more. A step's writes are four statements of two
// bodies, each standing in the three forms a body may be compiled in.
// @built: optimized
// @each-adds: bytes at most 3500 along llvm, bytes along cpp
// @each-adds: mir.constants, lir.constants
// @each-adds: mir.statements,
// @each-adds: hir.entries walked, mir.entries walked, lir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  typedef struct {
    int low;
    int high;
  } pair_t;

  int chosen;
  int elements [64];
  pair_t pairs [64];
  logic [1023:0] bits;

  task automatic by_task(int at, int value);
[[    elements[at + {i}] = value;
    pairs[at + {i}].high = value;
    bits[at + {i} +: 32] = value;
    elements[at + {i}] += value;|
]]
  endtask

  function automatic void by_function(int at, int value);
[[    elements[at + {i}] = value;
    pairs[at + {i}].high = value;
    bits[at + {i} +: 32] = value;
    elements[at + {i}] += value;|
]]
  endfunction

  initial begin
    by_task(chosen, chosen);
    by_function(chosen, chosen);
  end
endmodule
