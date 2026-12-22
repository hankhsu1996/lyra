// A generate loop whose blocks each hold an instance of one module handed its
// index, which only what the child's process selects requires a constant of
// (LRM 23.10, 27.4). What the child declares is one class whatever the index,
// so it is one unit, and each index is a body of it: lowered once, compiled
// once, and made by the design root, which states how an object of each body
// is made. Each body is a compiled unit of its own, holding its own code and
// stating the class the unit published, and reads the unit's signature once.
// Its code and the record of where its pieces lie are a module each.
// N is how many blocks the loop counts out.
// @each-adds: bodies 1, files, bytes, hir.lowerings 1, hir.declarations 2,
// @each-adds: mir.classes, mir.constructors, mir.callables, mir.fields,
// @each-adds: mir.constants, mir.types,
// @each-adds: mir.referenced declarations 1,
// @each-adds: lir.classes, lir.constants, lir.definitions, lir.functions,
// @each-adds: lir.members,
// @each-adds: lir.type steps, lir.types, mir.static data
// @each-adds: mir.statements 83
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
// @each-adds: design root.construction records 1, llvm.modules 2
module Child #(parameter int P = 0) (input logic [63:0] d, output logic [63:0] q);
  always_comb q = 64'(d[P:0]);
endmodule

module Top #(parameter int N = 4);
  logic [63:0] a;
  logic [63:0] y [N];
  for (genvar i = 0; i < N; i += 1) begin : g
    Child #(.P(i)) child (.d(a), .q(y[i]));
  end
endmodule
