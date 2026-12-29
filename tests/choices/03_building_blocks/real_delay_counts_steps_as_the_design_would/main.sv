// A delay is rounded to the time precision before it is used, to one decimal
// place where the unit is 1ns and the precision 100ps (LRM 3.14.1), and a value
// halfway between two steps goes away from zero (LRM 6.12.1). Most decimal
// fractions have no exact real, so 0.15 is held as the real nearest it, a
// little below, and the standard does not say how exactly the steps in it are
// counted. Lyra counts them as the design itself would, multiplying by the
// steps in a unit in the language's own reals and converting to an integer, so
// 0.15 is 1.5 steps and waits two.
module Top;
  timeunit 1ns;
  timeprecision 100ps;

  real held = 0.15;
  realtime after_a_literal;
  realtime after_a_variable;
  realtime after_a_literal_with_its_unit;
  realtime after_a_larger_one;
  realtime after_just_under_halfway;
  logic counted_every_hundredth;

  // Ten waits of 0.2 each, where the lower step would make them 0.1.
  initial begin
    repeat (10) #0.15;
    after_a_literal = $realtime;
  end

  initial begin
    repeat (10) #held;
    after_a_variable = $realtime;
  end

  initial begin
    repeat (10) #0.15ns;
    after_a_literal_with_its_unit = $realtime;
  end

  initial begin
    repeat (10) #1.15;
    after_a_larger_one = $realtime;
  end

  initial begin
    repeat (10) #0.1499;
    after_just_under_halfway = $realtime;
  end

  // Every hundredth up to 9.99, whose halfway values end in 5, each against the
  // steps the design counts for itself.
  initial begin
    automatic real amount;
    automatic realtime began;
    for (int hundredths = 0; hundredths < 1000; hundredths++) begin
      amount = hundredths / 100.0;
      began = $realtime;
      #amount;
      if (int'(($realtime - began) * 10) != int'(amount * 10))
        $fatal(1, "a delay of %0.2f waited %0.1f, expected %0d steps", amount,
               $realtime - began, int'(amount * 10));
    end
    counted_every_hundredth = 1;
  end

  final begin
    if (counted_every_hundredth !== 1)
      $fatal(1, "the delays of every hundredth did not all end");
    if (after_a_literal != 2.0)
      $fatal(1, "after_a_literal was %0.1f, expected 2.0", after_a_literal);
    if (after_a_variable != 2.0)
      $fatal(1, "after_a_variable was %0.1f, expected 2.0", after_a_variable);
    if (after_a_literal_with_its_unit != 2.0)
      $fatal(1, "after_a_literal_with_its_unit was %0.1f, expected 2.0",
             after_a_literal_with_its_unit);
    if (after_a_larger_one != 12.0)
      $fatal(1, "after_a_larger_one was %0.1f, expected 12.0",
             after_a_larger_one);
    if (after_just_under_halfway != 1.0)
      $fatal(1, "after_just_under_halfway was %0.1f, expected 1.0",
             after_just_under_halfway);
    $display("All checks passed");
  end
endmodule
