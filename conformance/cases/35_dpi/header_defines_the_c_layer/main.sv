// The header of the DPI C layer defines the scalar values, the canonical forms
// of a packed value, the macros that size and mask one, and the time value, as
// LRM Annex H.10 and Annex I print them. The foreign side checks each and
// answers the number of the first that differs.
module Top;
  import "DPI-C" function int first_difference();

  int difference;

  initial begin
    difference = first_difference();
    if (difference !== 0)
      $fatal(1, "the header's definition %0d differs", difference);
    $display("All checks passed");
  end
endmodule
