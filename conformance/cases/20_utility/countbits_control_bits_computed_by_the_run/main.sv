// A control bit of $countbits may be any expression, so which values are
// counted can depend on what the run computes. As with a constant one, only its
// least significant bit is read, a value named more than once counts as though
// named once, and the list has no stated length (LRM 20.9). The call evaluates
// each of its arguments once.
module Top;
  typedef struct {
    int p;
    logic [3:0] q;
  } pair_t;

  class Counter;
    logic [7:0] value;
    logic control;
    function int count();
      return $countbits(value, control);
    endfunction
  endclass

  logic [7:0] mixed = 8'b1010_01xz;
  logic [3:0] values = 4'bzx10;
  bit [7:0] known = 8'b1010_0100;
  logic [99:0] wide = {1'bz, 1'b1, 34'b0, 1'b1, 62'b0, 1'bx};

  logic c, d;
  logic watched_control = 1'b0;
  wire [31:0] watched;
  assign watched = $countbits(mixed, watched_control);

  int value_calls = 0;
  int control_calls = 0;
  function automatic logic [7:0] next_value();
    value_calls++;
    return mixed;
  endfunction
  function automatic logic next_control(logic answer);
    control_calls++;
    return answer;
  endfunction

  // How many bits of `mixed` hold one of the values `named` has a one for, in
  // the order of `values`.
  function automatic int expected(bit [3:0] named);
    int per_value[4] = '{3, 3, 1, 1};
    expected = 0;
    foreach (per_value[i]) if (named[i]) expected += per_value[i];
  endfunction

  initial begin
    static Counter counter = new;
    static pair_t pair = '{p: 3, q: 4'b1x01};
    static string text = "A";
    static logic [3:0] words[] = '{4'b1100, 4'b000z};
    static bit two_state = 1'b1;
    static logic [1:0] two_bits = 2'b10;
    int n;

    for (int i = 0; i < 4; i++) begin
      c = values[i];
      n = $countbits(mixed, c);
      if (n !== expected(4'b1 << i))
        $fatal(1, "counting %b gave %0d", c, n);
      for (int j = 0; j < 4; j++) begin
        d = values[j];
        n = $countbits(mixed, c, d);
        if (n !== expected((4'b1 << i) | (4'b1 << j)))
          $fatal(1, "counting %b and %b gave %0d", c, d, n);
        n = $countbits(mixed, c, 1'bx, d, 1'bx, c, d);
        if (n !== expected((4'b1 << i) | (4'b1 << j) | 4'b0100))
          $fatal(1, "counting %b, %b and x gave %0d", c, d, n);
      end
    end
    n = $countbits(mixed, values[0], values[1], values[2], values[3]);
    if (n !== 8) $fatal(1, "counting every value gave %0d, expected 8", n);

    n = $countbits(mixed, two_bits);
    if (n !== 3) $fatal(1, "a control of two bits gave %0d, expected 3", n);
    n = $countbits(mixed, two_state);
    if (n !== 3) $fatal(1, "a two-state control gave %0d, expected 3", n);

    c = 1'b0;
    n = $countbits(known, c);
    if (n !== 5) $fatal(1, "zeros of a two-state value: %0d, expected 5", n);
    c = 1'bx;
    n = $countbits(known, c);
    if (n !== 0) $fatal(1, "x in a two-state value: %0d, expected 0", n);
    n = $countbits(wide, c);
    if (n !== 1) $fatal(1, "x in a wide value: %0d, expected 1", n);
    n = $countbits(pair, c);
    if (n !== 1) $fatal(1, "x in a structure: %0d, expected 1", n);
    c = 1'b1;
    n = $countbits(wide, c);
    if (n !== 2) $fatal(1, "ones in a wide value: %0d, expected 2", n);
    n = $countbits(pair, c);
    if (n !== 4) $fatal(1, "ones in a structure: %0d, expected 4", n);
    n = $countbits(text, c);
    if (n !== 2) $fatal(1, "ones in a string: %0d, expected 2", n);
    c = 1'b0;
    n = $countbits(words, c);
    if (n !== 5) $fatal(1, "zeros in an array: %0d, expected 5", n);

    counter.value = 8'b0000_0111;
    counter.control = 1'b1;
    if (counter.count() !== 3)
      $fatal(1, "a control in a class gave %0d, expected 3", counter.count());

    n = $countbits(next_value(), next_control(1'bz), next_control(1'b1));
    if (n !== 4 || value_calls !== 1 || control_calls !== 2)
      $fatal(1, "gave %0d with %0d and %0d calls, expected 4 with 1 and 2", n,
             value_calls, control_calls);

    #1;
    if (watched !== 3) $fatal(1, "watched gave %0d, expected 3", watched);
    watched_control = 1'bz;
    #1;
    if (watched !== 1)
      $fatal(1, "watched after its control changed gave %0d, expected 1",
             watched);
    $display("All checks passed");
  end
endmodule
