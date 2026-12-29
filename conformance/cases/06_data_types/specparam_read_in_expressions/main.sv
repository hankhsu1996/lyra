// A specparam can appear in any expression that is not assigned to a parameter
// and is no range of a declaration (LRM 6.20.5). It is read in the module
// declaring it, whether its body or a specify block declares it. One with no
// range takes the range of its value, and one with a range keeps that range. It
// may be written from parameters and earlier specparams, so instances given
// different parameters each read their own.
module Cell #(
    parameter int N = 3
) (
    input logic a,
    output wire y,
    output int seen
);
  specparam TWICE = N * 2;
  specparam FROM_BOTH = TWICE + N;
  specparam [3:0] NARROW = 18;
  specparam NEGATIVE = -8'sd3;
  specparam SCALE = 1.5;
  specparam SIZED = 12'hABC;
  specify
    specparam IN_BLOCK = 7, FROM_BODY = TWICE + 1;
  endspecify

  int waited = -1;
  assign #TWICE y = a;
  assign seen = TWICE;

  function automatic int doubled(int by = FROM_BOTH);
    return by * 2;
  endfunction

  class Reader;
    function int get();
      return TWICE;
    endfunction
  endclass
  Reader reader = new;

  // A select by a specparam is a constant select (LRM A.8.4), so the block waits
  // for that bit alone (LRM 9.2.2.2.1, 11.5.3).
  specparam CHOSEN = N % 4, BETWEEN = 5:N:20;
  logic [7:0] bits = '0;
  logic picked;
  int runs = 0;
  always_comb begin
    picked = bits[CHOSEN];
    count_run();
  end
  function automatic void count_run();
    runs++;
  endfunction

  for (genvar i = 0; i < 2; ++i) begin : each
    int sum = TWICE + i;
  end

  initial begin
    automatic int total = 0;
    if (TWICE !== N * 2) $fatal(1, "TWICE is %0d", TWICE);
    if (FROM_BOTH !== N * 3) $fatal(1, "FROM_BOTH is %0d", FROM_BOTH);
    if (NARROW !== 2 || $bits(NARROW) != 4)
      $fatal(1, "NARROW is %0d in %0d bits", NARROW, $bits(NARROW));
    if (NEGATIVE !== -3 || $bits(NEGATIVE) != 8)
      $fatal(1, "NEGATIVE is %0d in %0d bits", NEGATIVE, $bits(NEGATIVE));
    if (SCALE != 1.5) $fatal(1, "SCALE is %f", SCALE);
    if (SIZED !== 12'hABC || $bits(SIZED) != 12)
      $fatal(1, "SIZED is %h in %0d bits", SIZED, $bits(SIZED));
    if (IN_BLOCK !== 7) $fatal(1, "IN_BLOCK is %0d", IN_BLOCK);
    if (FROM_BODY !== N * 2 + 1) $fatal(1, "FROM_BODY is %0d", FROM_BODY);
    if (SIZED[7:4] !== 4'hB) $fatal(1, "a part of SIZED is %h", SIZED[7:4]);
    if (doubled() !== N * 6) $fatal(1, "a default is %0d", doubled());
    if (reader.get() !== N * 2)
      $fatal(1, "a class of the module reads %0d", reader.get());
    if (each[1].sum !== N * 2 + 1)
      $fatal(1, "a generate block adds up to %0d", each[1].sum);
    for (int i = 0; i < IN_BLOCK; ++i) total += NARROW;
    if (total !== 14) $fatal(1, "a loop to IN_BLOCK added up to %0d", total);
    if (BETWEEN !== 5 && BETWEEN !== N && BETWEEN !== 20)
      $fatal(1, "BETWEEN is %0d", BETWEEN);
    #TWICE waited = int'($time);
    if (waited !== N * 2) $fatal(1, "a delay of TWICE ended at %0d", waited);
    begin
      automatic int so_far = runs;
      bits[(CHOSEN + 1) % 8] = 1'b1;
      #1;
      if (runs !== so_far) $fatal(1, "a bit it does not read woke the block");
      bits[CHOSEN] = 1'b1;
      #1;
      if (picked !== 1'b1) $fatal(1, "the bit CHOSEN names reads %b", picked);
    end
  end
endmodule

module Top;
  logic a = 1'b1;
  wire y5, y9;
  int seen5, seen9;
  Cell #(.N(5)) five (.a, .y(y5), .seen(seen5));
  Cell #(.N(9)) nine (.a, .y(y9), .seen(seen9));

  initial begin
    #1;
    if (five.TWICE !== 10 || nine.TWICE !== 18)
      $fatal(1, "read by name, TWICE is %0d and %0d", five.TWICE, nine.TWICE);
    if (seen5 !== 10 || seen9 !== 18)
      $fatal(1, "assigned out, TWICE is %0d and %0d", seen5, seen9);
    #10;
    if (y5 !== 1'b1 || y9 === 1'b1)
      $fatal(1, "after 11 units the nets are %b and %b", y5, y9);
    #20;
    if (y9 !== 1'b1) $fatal(1, "after 31 units the slower net is %b", y9);
    $display("All checks passed");
  end
endmodule
