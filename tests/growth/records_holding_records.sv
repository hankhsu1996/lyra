// A chain of N structures, each holding two members of the one before, so a
// variable of the last holds two to the N ints while its type states N + 1
// structures (LRM 7.2). Every part is an object a reader reaches by name and
// reads, writes, forces and releases (LRM 37.17, 38.15, 38.34), and what lets
// it is code for each structure, never for each part. The C++ path writes each
// structure the design names a file of its own.
// A unit reaching a structure of another unit's declares each of its methods by
// its signature, and with it the types the signature names.
// Each structure's typedef declares one typespec, a datum of the module.
// @each-adds: bytes, mir.callables 3, mir.constants 6, mir.records 1,
// @each-adds: mir.declared records 1, mir.record methods 15, mir.types 15,
// @each-adds: mir.static data 1, lir.definitions 1,
// @each-adds: lir.constants 6, lir.functions 26, lir.records 2,
// @each-adds: lir.type steps 8, lir.types 11
// @each-adds: files 1 along cpp
// @each-adds: mir.statements 74
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  typedef struct {
    int leaf;
  } [[t{i}; typedef struct { t{i} a, b; } |]] top_t;

  top_t held;
endmodule
