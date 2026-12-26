// A subroutine attached to a sequence is called at every end point of it (LRM
// 16.11). The text leaves open how often it is where one attempt comes to one
// end point in several ways, and whether a part of a sequence still has end
// points at a tick by which another part has settled what it belongs to.
//
// Lyra calls once for an attempt, a tick and the values the calls read, by
// however many ways the attempt came there, and once for each attempt however
// many have the same values. A part that some tick to come could still have
// made match before a tick is evaluated whole at it, so the order two operands
// are written in says nothing about which of them calls.
module Top;
  localparam int P = 8;

  logic clk = 0, a = 0, b = 0, c = 0;
  int v = 0;
  always #5 clk = ~clk;

  int calls[P][3];
  function automatic void Hit(int p, int x);
    calls[p][x]++;
  endfunction

  default clocking @(posedge clk);
  endclocking

  // Two ways to one end, with one value.
  property p_ways;
    ((a ##1 b) or (a ##[0:1] b), Hit(0, 0)) |-> 1;
  endproperty
  property p_ways_with_values;
    int x;
    (((a, x = 1) ##1 b) or ((a, x = 1) ##[1:2] b), Hit(1, x)) |-> 1;
  endproperty
  // Two ways to one end, with two values.
  property p_two_values;
    int x;
    (((a, x = 1) ##1 b) or ((a, x = 2) ##1 b), Hit(2, x)) |-> 1;
  endproperty
  // Two values where the calls read neither.
  property p_values_unread;
    int x;
    (((a, x = 1) ##1 b) or ((a, x = 2) ##1 b), Hit(3, 0)) ##1 (x > 0) |-> 1;
  endproperty
  // One side of a pair fails at the tick the other calls at.
  property p_left_calls;
    ((b, Hit(4, 0)) and c) |-> 1;
  endproperty
  property p_right_calls;
    (c and (b, Hit(5, 0))) |-> 1;
  endproperty
  // The attempts of two ticks wait for one, with one value.
  property p_shared;
    int x;
    (a, x = v) ##1 b[->1] ##0 (1, Hit(6, x)) |-> 1;
  endproperty
  // The lengths never meet, so no tick can make either side match.
  property p_never_meet;
    ((b, Hit(7, 0)) intersect (b ##1 b)) |-> 1;
  endproperty

  assert property (p_ways);
  assert property (p_ways_with_values);
  assert property (p_two_values);
  assert property (p_values_unread);
  assert property (p_left_calls);
  assert property (p_right_calls);
  assert property (p_shared);
  assert property (p_never_meet);

  function automatic void Expect(int p, int x, int count);
    if (calls[p][x] !== count)
      $fatal(1, "property %0d, value %0d: %0d calls, expected %0d", p, x,
             calls[p][x], count);
  endfunction

  initial begin
    // Two attempts begin with one value, and both see b a tick later.
    a = 1; v = 1; #20;
    a = 0; #10;
    Expect(6, 1, 0);
    b = 1; #10;
    b = 0; #20;
    Expect(0, 0, 0);
    Expect(4, 0, 1);
    Expect(5, 0, 1);
    Expect(6, 1, 2);
    Expect(1, 1, 1);

    a = 1; #10;
    a = 0; b = 1; #10;
    b = 0; #30;
    Expect(0, 0, 1);
    Expect(1, 1, 2);
    Expect(2, 1, 1);
    Expect(2, 2, 1);
    Expect(3, 0, 1);
    Expect(4, 0, 2);
    Expect(5, 0, 2);
    Expect(6, 1, 3);
    Expect(7, 0, 0);
    $display("All checks passed");
    $finish;
  end
endmodule
