// A module declaring a class and N types that each name one specialization of a
// package's parameterized class over it. N is how many types there are.
//
// A specialization is one type however often it is named (LRM 8.25), and a
// name given to a type is no declaration a compile leaves anything for, so a
// step adds one more member of the module to read past.
// @each-adds: hir.members read
package p;
  int made;

  class Counted #(type T = int);
    static int cell_ = ++made;
  endclass
endpackage

module Top #(parameter int N = 4);
  class Local;
  endclass

  [[typedef p::Counted #(Local) counted{i}_t;|
  ]]

  initial if (p::made != 1) $fatal(1, "one specialization was made %0d times", p::made);
endmodule
