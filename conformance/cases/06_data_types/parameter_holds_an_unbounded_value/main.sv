// `$` assigned to a parameter "does not represent a specific numeric value"
// (LRM 6.20.2.1), and `$isunbounded` says whether a parameter holds it (LRM
// 20.6.3). Whether it does is a constant of each instance, however the
// parameter was given its value, so instances of one module answer apart. Where
// it does, the parameter may still be read as a number by an operand that is
// not evaluated, as in the clause's own example.
package Limits;
  parameter int OPEN = $;
  parameter int CLOSED = 6;
endpackage

class Bounded #(int LIMIT = 1);
  static function bit is_open();
    return $isunbounded(LIMIT);
  endfunction
endclass

module Range #(
    parameter int LOW = 0,
    parameter int HIGH = 0,
    parameter UNTYPED = 1,
    parameter int OPEN_UNLESS_GIVEN = $
);
  localparam bit IS_OPEN = $isunbounded(HIGH);
  localparam int PASSED_ON = HIGH;
  localparam int SIZE =
      $isunbounded(HIGH) || $isunbounded(LOW) ? -1 : HIGH - LOW;

  bit from_initializer = $isunbounded(HIGH);
  int chosen;

  if ($isunbounded(HIGH)) begin : g
    assign chosen = -1;
  end else begin : g
    assign chosen = HIGH;
  end

  function automatic int read_as_a_number();
    int answer = 0;
    if (!$isunbounded(HIGH) && HIGH == 4) answer |= 1;
    if ($isunbounded(HIGH) || HIGH == 4) answer |= 2;
    if (!$isunbounded(HIGH)) answer |= HIGH << 8;
    case ($isunbounded(HIGH))
      1'b0: answer |= HIGH << 16;
      default: answer |= 4;
    endcase
    return answer;
  endfunction
endmodule

module Top;
  localparam int LOCAL_OPEN = $;

  Range left_to_defaults ();
  Range #(2, 4) numbers ();
  Range #(2, $, $, 3) written ();
  Range #(.LOW(1), .HIGH(LOCAL_OPEN), .UNTYPED(Limits::OPEN)) named ();
  Range #(.HIGH(Limits::CLOSED), .UNTYPED(Limits::CLOSED)) closed ();
  // One number and one `$` each, in opposite places.
  Range #($, 5) open_below ();
  Range #(5, $) open_above ();

  `define CHECK(INSTANCE, OPEN, NUMBER, SPAN) \
    if (INSTANCE.IS_OPEN !== OPEN || INSTANCE.from_initializer !== OPEN || \
        $isunbounded(INSTANCE.HIGH) !== OPEN || \
        $isunbounded(INSTANCE.PASSED_ON) !== OPEN) \
      $fatal(1, "%m: whether HIGH of INSTANCE is $ came out wrong"); \
    if (INSTANCE.chosen !== NUMBER) \
      $fatal(1, "a block of INSTANCE chose %0d", INSTANCE.chosen); \
    if (INSTANCE.SIZE !== SPAN) \
      $fatal(1, "the size of INSTANCE is %0d", INSTANCE.SIZE);

  initial begin
    #1;
    `CHECK(left_to_defaults, 1'b0, 0, 0)
    `CHECK(numbers, 1'b0, 4, 2)
    `CHECK(written, 1'b1, -1, -1)
    `CHECK(named, 1'b1, -1, -1)
    `CHECK(closed, 1'b0, 6, 6)
    `CHECK(open_below, 1'b0, 5, -1)
    `CHECK(open_above, 1'b1, -1, -1)
    if ($isunbounded(open_below.LOW) !== 1 || open_above.LOW !== 5)
      $fatal(1, "a lower limit of $ and one of a number");

    if ($isunbounded(left_to_defaults.UNTYPED) !== 0 ||
        $isunbounded(written.UNTYPED) !== 1 ||
        $isunbounded(named.UNTYPED) !== 1 ||
        $isunbounded(closed.UNTYPED) !== 0)
      $fatal(1, "a parameter written with no type");
    if ($isunbounded(left_to_defaults.OPEN_UNLESS_GIVEN) !== 1 ||
        $isunbounded(written.OPEN_UNLESS_GIVEN) !== 0 ||
        written.OPEN_UNLESS_GIVEN !== 3)
      $fatal(1, "a parameter whose default is $");
    if ($isunbounded(LOCAL_OPEN) !== 1 || $isunbounded(Limits::OPEN) !== 1 ||
        $isunbounded(Limits::CLOSED) !== 0)
      $fatal(1, "a parameter of this module or of a package");
    if (Bounded#(LOCAL_OPEN)::is_open() !== 1 ||
        Bounded#($)::is_open() !== 1 || Bounded#(4)::is_open() !== 0 ||
        Bounded#()::is_open() !== 0)
      $fatal(1, "a parameter of a class");
    if ($bits($isunbounded(LOCAL_OPEN)) !== 1)
      $fatal(1, "$isunbounded answers %0d bits",
             $bits($isunbounded(LOCAL_OPEN)));

    if (numbers.read_as_a_number() !== 32'h0004_0403)
      $fatal(1, "a number was read as %h", numbers.read_as_a_number());
    if (written.read_as_a_number() !== 32'h0000_0006)
      $fatal(1, "an unbounded value was read as %h",
             written.read_as_a_number());
    $display("All checks passed");
  end
endmodule
