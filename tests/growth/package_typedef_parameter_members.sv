// A package declaring a structure of N members, and four modules each taking
// a parameter of the structure's type, all given one value. Each step adds one
// member, which the typespec of the package's typedef states once, as one
// member record (LRM 37.10 detail 1, 37.25); a module's description of its
// parameter names that typespec, so it adds nothing a step, and nothing prints
// the structure, so no unit builds its text. A parameter's value is as wide as
// the structure, and every unit holding one holds its bits; every unit naming
// the structure reads its members.
// @each-adds: bytes, hir.members read, mir.constants 1, lir.constants 1,
// @each-adds: mir.entries walked, lir.entries walked, cpp.entries walked
package p;
  typedef struct packed {[[ logic [7:0] m{i};| ]]} cfg_t;
endpackage

module a import p::*; #(parameter cfg_t pt = '0) (output logic [7:0] q);
  assign q = pt.m0;
endmodule

module b import p::*; #(parameter cfg_t pt = '0) (output logic [7:0] q);
  assign q = pt.m0;
endmodule

module c import p::*; #(parameter cfg_t pt = '0) (output logic [7:0] q);
  assign q = pt.m0;
endmodule

module d import p::*; #(parameter cfg_t pt = '0) (output logic [7:0] q);
  assign q = pt.m0;
endmodule

module Top #(parameter int N = 4);
  localparam p::cfg_t PT = '1;
  logic [7:0] qa, qb, qc, qd;
  a #(.pt(PT)) ua (qa);
  b #(.pt(PT)) ub (qb);
  c #(.pt(PT)) uc (qc);
  d #(.pt(PT)) ud (qd);
  initial #1 if ({qa, qb, qc, qd} !== '1) $fatal(1, "a member read the wrong value");
endmodule
