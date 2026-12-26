// A structure type declared outside the module that randomizes a variable of it
// is random by its members as one declared in the module is (LRM 18.4): a
// member declared rand or randc is chosen, and one declared without a
// qualifier never is. The type may be declared in the compilation-unit scope
// (LRM 3.12.1) or in a package (LRM 26.2), and the variable may be the
// module's own, listed in a scope's call (LRM 18.12), an element of an array
// of such structures, or a property of a class the package declares, chosen
// with the object or listed alone (LRM 18.11).
typedef struct {
  rand bit [7:0] x;
  randc bit [1:0] c;
  bit [7:0] plain;
} unit_cell_t;

package Pkg;
  typedef struct {
    rand bit [7:0] x;
    bit [7:0] plain;
  } cell_t;

  typedef struct {
    rand cell_t inner;
    rand bit [7:0] d[];
  } nest_t;

  class Holder;
    rand cell_t held;
    nest_t lone;
    constraint fixed { held.x == 5; }
  endclass
endpackage

module Top;
  unit_cell_t of_unit;
  Pkg::cell_t of_package;
  Pkg::nest_t nested;
  Pkg::cell_t several[3];

  initial begin
    automatic bit [3:0] seen = 0;
    Pkg::Holder holder;

    of_unit.plain = 1;
    for (int call = 0; call < 4; call++) begin
      if (std::randomize(of_unit) with { of_unit.x == 10 + call; } !== 1)
        $fatal(1, "a call listing a structure of the compilation unit failed");
      if (of_unit.x !== 10 + call || of_unit.plain !== 1)
        $fatal(1, "a structure of the compilation unit chose %0d and %0d",
               of_unit.x, of_unit.plain);
      seen[of_unit.c] = 1;
    end
    if (seen !== 4'b1111) $fatal(1, "a cyclic member repeated a value: %b", seen);

    of_package.plain = 2;
    if (std::randomize(of_package) with { of_package.x == 20; } !== 1)
      $fatal(1, "a call listing a structure of a package failed");
    if (of_package.x !== 20 || of_package.plain !== 2)
      $fatal(1, "a structure of a package chose %0d and %0d", of_package.x,
             of_package.plain);

    nested.inner.plain = 3;
    if (std::randomize(nested) with {
          nested.inner.x == 30;
          nested.d.size() == 2;
          foreach (nested.d[i]) nested.d[i] == 31 + i;
        } !== 1)
      $fatal(1, "a call listing a structure within a structure failed");
    if (nested.inner.x !== 30 || nested.inner.plain !== 3 ||
        nested.d.size() !== 2 || nested.d[0] !== 31 || nested.d[1] !== 32)
      $fatal(1, "a structure within a structure missed its constraint");

    foreach (several[i]) several[i].plain = 4;
    if (std::randomize(several) with { foreach (several[i]) several[i].x == 40 + i; } !== 1)
      $fatal(1, "a call listing an array of structures failed");
    foreach (several[i])
      if (several[i].x !== 40 + i || several[i].plain !== 4)
        $fatal(1, "several[%0d] chose %0d and %0d", i, several[i].x,
               several[i].plain);

    holder = new;
    holder.held.plain = 5;
    if (holder.randomize() !== 1) $fatal(1, "an object's call failed");
    if (holder.held.x !== 5 || holder.held.plain !== 5)
      $fatal(1, "a structure property chose %0d and %0d", holder.held.x,
             holder.held.plain);
    if (holder.randomize(lone) with { lone.inner.x == 6; lone.d.size() == 1; } !== 1)
      $fatal(1, "a call listing a structure property failed");
    if (holder.lone.inner.x !== 6 || holder.lone.d.size() !== 1)
      $fatal(1, "a listed structure property missed its constraint");

    $display("All checks passed");
  end
endmodule
