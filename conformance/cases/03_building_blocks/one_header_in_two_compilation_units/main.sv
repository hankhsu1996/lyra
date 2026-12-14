// @compilation-units: separate
//
// What a file includes becomes part of the compilation unit of that file (LRM
// 3.12.1), so two files including one header each declare what it holds in
// their own compilation-unit scope. When each file is a separate compilation
// unit, a declaration in that scope is accessible only within its own file
// (LRM 3.12.1), so the two files hold two variables and two functions, and
// each module counts into its own file's variable.
`include "counter.svh"

module Top;
  Other other();

  initial begin
    count();
    count();
  end

  final begin
    if (calls !== 2) $fatal(1, "Top saw calls = %0d, expected 2", calls);
    $display("All checks passed");
  end
endmodule
