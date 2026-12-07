// A module declaring N variables of one type, each written once. Foreign code
// may reach every one of them by name (LRM 37.15, 38.15), so each is described
// to the run, by data saying where it lies and which operations of its type
// reach it; the code reaching it is its type's, which the first variable
// already brought. What a variable adds in code is its cell taking the value
// its declaration gives it and the one write the source makes.
// @each-adds: bytes,
// @each-adds: mir.fields 1, lir.members 1, mir.statements 2,
// @each-adds: mir.constants 2, lir.constants 2
// @each-adds: members read
module Top #(parameter int N = 4);
  int [[v{i}|, ]];

  initial begin
    [[v{i} = {i};| ]]
  end
endmodule
