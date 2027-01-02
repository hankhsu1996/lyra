// A module declaring a class and N types that each name a specialization of its
// own of a package's parameterized class over it. N is how many there are.
//
// Each specialization is a type of the program, its static properties
// initialized whether or not anything is evaluated that reaches it (LRM 8.25,
// 10.5), so a step adds one run-time class and the module's hold of it, and no
// more. Each is lowered to say that its code is the one they share, as
// package_class_specializations says, and is stated once by the design root.
// @each-adds: bytes, hir.lowerings 1, hir.declarations 3,
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked,
// @each-adds: mir.declared classes 1, mir.fields 1, mir.statements 1,
// @each-adds: mir.static data 3, mir.types 2,
// @each-adds: lir.declared classes 1, lir.definitions 1, lir.members 1,
// @each-adds: design root.unit signatures 1, design root.namespace values 1,
// @each-adds: design root.construction records 1
package p;
  int made;

  class Counted #(type T = int, int id = 0);
    static int cell_ = ++made;
  endclass
endpackage

module Top #(parameter int N = 4);
  class Local;
  endclass

  [[typedef p::Counted #(Local, {i}) counted{i}_t;|
  ]]

  initial if (p::made != N) $fatal(1, "%0d specializations were made", p::made);
endmodule
