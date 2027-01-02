// One module instantiated once per block of a generate loop, each instance
// given a structure and a class the module around the loop declares (LRM 6.20.3).
// N is how many instances of each kind there are.
//
// An instance names the module a type it is given stands in by what it is
// handed, which reads alike in every block, so all of each kind are the one
// body the front end elaborated. A step adds only that the front end's members
// of one more block are read, as loop_of_instances says.
// @each-adds: hir.members read, hir.entries walked
module HoldsData #(parameter type T = int);
  T held;
endmodule

module HoldsObject #(parameter type T = int);
  T held = new;
endmodule

module Top #(parameter int N = 4);
  typedef struct {
    int count;
    logic [3:0] tag;
  } record_t;

  class Local;
  endclass

  for (genvar i = 0; i < N; i += 1) begin : g
    HoldsData #(record_t) data ();
    HoldsObject #(Local) object ();
  end
endmodule
