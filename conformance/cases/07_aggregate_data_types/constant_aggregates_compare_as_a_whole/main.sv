// Aggregate expressions are compared with the equality and inequality
// operators (LRM 11.2.2), and a comparison of parameters is a constant
// expression that answers as the same comparison of variables does. Two arrays
// or structures differ when any one element does, however the others compare.
// The result of == and != is unknown only where the relation is ambiguous (LRM
// 11.4.5), so an element holding x leaves it unknown when the rest agree and
// not when another element differs.
module Top;
  typedef int Pair[2];
  typedef logic [1:0] Bits[2];
  typedef struct {
    logic [1:0] low;
    Pair high;
  } Mixed;

  localparam Pair kOneTwo = '{1, 2};
  localparam Pair kOneThree = '{1, 3};

  localparam Bits kUnknownOne = '{2'bx0, 2'd1};
  localparam Bits kZeroOne = '{2'd0, 2'd1};
  localparam Bits kZeroThree = '{2'd0, 2'd3};

  localparam Mixed kMixed = '{2'bx1, '{1, 2}};
  localparam Mixed kMixedOther = '{2'bx1, '{1, 3}};

  localparam logic kEqual = kOneTwo == kOneThree;
  localparam logic kDiffer = kOneTwo != kOneThree;
  localparam logic kCaseDiffer = kOneTwo !== kOneThree;
  localparam logic kSameDiffer = kOneTwo != kOneTwo;

  localparam logic kAmbiguousEqual = kUnknownOne == kZeroOne;
  localparam logic kAmbiguousDiffer = kUnknownOne != kZeroOne;
  localparam logic kSettledEqual = kUnknownOne == kZeroThree;
  localparam logic kSettledDiffer = kUnknownOne != kZeroThree;

  localparam logic kMixedEqual = kMixed == kMixedOther;
  localparam logic kMixedDiffer = kMixed != kMixedOther;
  localparam logic kMixedCaseSame = kMixed === kMixed;
  localparam logic kMixedCaseDiffer = kMixed !== kMixedOther;

  Bits unknown_one, zero_three;

  task automatic Expect(string what, logic got, logic wanted);
    if (got !== wanted) $fatal(1, "%s was %b, expected %b", what, got, wanted);
  endtask

  initial begin
    Expect("== of arrays differing in one element", kEqual, 1'b0);
    Expect("!= of arrays differing in one element", kDiffer, 1'b1);
    Expect("!== of arrays differing in one element", kCaseDiffer, 1'b1);
    Expect("!= of an array and itself", kSameDiffer, 1'b0);

    Expect("== with an unknown element", kAmbiguousEqual, 1'bx);
    Expect("!= with an unknown element", kAmbiguousDiffer, 1'bx);
    Expect("== with an unknown and a differing element", kSettledEqual, 1'b0);
    Expect("!= with an unknown and a differing element", kSettledDiffer, 1'b1);

    Expect("== of structures", kMixedEqual, 1'b0);
    Expect("!= of structures", kMixedDiffer, 1'b1);
    Expect("=== of a structure and itself", kMixedCaseSame, 1'b1);
    Expect("!== of structures", kMixedCaseDiffer, 1'b1);

    unknown_one = kUnknownOne;
    zero_three = kZeroThree;
    Expect("== of variables", unknown_one == zero_three, kSettledEqual);
    Expect("!= of variables", unknown_one != zero_three, kSettledDiffer);

    $display("All checks passed");
  end
endmodule
