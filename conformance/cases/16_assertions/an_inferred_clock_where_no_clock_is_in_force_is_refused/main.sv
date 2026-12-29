// @rejected:
//
// $inferred_clock is the clocking event in force where the property is
// instantiated, and where none is, "an error shall be issued" (LRM 16.14.7).
// The assertion names no clock and no default clocking is declared, so a
// conforming tool rejects this program.
module Top;
  bit asked;

  property holds(event tick = $inferred_clock);
    @(tick) asked;
  endproperty

  assert property (holds);

  initial $display("the program the standard rejects ran with %0d", asked);
endmodule
