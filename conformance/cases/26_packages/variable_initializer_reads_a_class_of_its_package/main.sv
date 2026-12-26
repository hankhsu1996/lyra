// A package variable's initializer may name a static property of a class the
// package declares, by the class scope resolution operator (LRM 8.23, 8.9), and
// a static property's initializer may name a variable of the package. Every one
// of them is assigned before any initial or always procedure starts (LRM 10.5,
// 26.2).
//
// The standard orders no static initializer against another, so a read has two
// answers: the value the declaration read assigns, or the default of its type
// (LRM 6.8, Table 6-7).
package pkg;
  int base = 5;

  class Settings;
    static int depth = 30;
    static int above_base = base + 1;
  endclass

  int from_property = Settings::depth + 1;
endpackage

module Top;
  int property_read;
  int variable_read;
  int depth;

  initial begin
    property_read = pkg::from_property;
    variable_read = pkg::Settings::above_base;
    depth = pkg::Settings::depth;
  end

  final begin
    if (property_read !== 31 && property_read !== 1)
      $fatal(1, "property_read was %0d, expected 31 or 1", property_read);
    if (variable_read !== 6 && variable_read !== 1)
      $fatal(1, "variable_read was %0d, expected 6 or 1", variable_read);
    if (depth !== 30) $fatal(1, "depth was %0d, expected 30", depth);
    $display("All checks passed");
  end
endmodule
