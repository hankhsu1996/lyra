// `svGetNameFromScope` answers the fully qualified name of a scope, and
// `svGetScopeFromName` finds a module, program, interface or generate scope by
// its name (LRM Annex H.9.3). A package is a scope an import runs in (LRM Annex
// H.9.2), and the standard says neither how its name is written there nor
// whether a name finds it. Lyra writes it as a full name is written through VPI,
// with the `::` that follows a package's name (LRM 37.10), and finds the package
// by that name and by the package's name alone, so that what one function
// answers the other takes. A compilation unit is written the same way and found
// by no name, since nothing in the source names one.
import "DPI-C" context function string unit_name();
import "DPI-C" context function int unit_found_by_its_name();

package Pk;
  import "DPI-C" context function string package_name();
  import "DPI-C" context function int package_found_by(input string name);
endpackage

package \Pk+ ;
  import "DPI-C" context function string package_name();
  import "DPI-C" context function int package_found_by(input string name);
endpackage

module Top;
  string of_escaped;
  string of_package;
  string of_unit;

  initial begin
    of_package = Pk::package_name();
    of_unit = unit_name();
    if (of_package != "Pk::")
      $fatal(1, "the package's scope is named '%s'", of_package);
    if (of_unit.substr(0, 4) != "$unit" ||
        of_unit.substr(of_unit.len() - 2, of_unit.len() - 1) != "::")
      $fatal(1, "the compilation unit's scope is named '%s'", of_unit);
    if (Pk::package_found_by("Pk::") !== 1)
      $fatal(1, "the package was not found by its full name");
    if (Pk::package_found_by("Pk") !== 1)
      $fatal(1, "the package was not found by its name alone");
    if (Pk::package_found_by("Absent::") !== 0)
      $fatal(1, "a package of no name in the design was found");
    if (Pk::package_found_by("Pk::package_name") !== 0)
      $fatal(1, "a subroutine of the package was found as a scope");
    of_escaped = \Pk+ ::package_name();
    if (of_escaped != "\\Pk+ ::")
      $fatal(1, "the escaped package's scope is named '%s'", of_escaped);
    if (\Pk+ ::package_found_by(of_escaped) !== 1)
      $fatal(1, "the escaped package was not found by its full name");
    if (unit_found_by_its_name() !== 0)
      $fatal(1, "a compilation unit was found by its name");
    $display("All checks passed");
  end
endmodule
