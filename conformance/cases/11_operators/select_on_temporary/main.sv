// A concatenation is an operand, and so is a function call, so a bit-select or
// a part-select addresses the value one of them produces exactly as it
// addresses a named vector. An index or a base need not be constant: only the
// width of an indexed part-select must be (LRM 11.5, 11.5.1). The sampled value
// of a variable is that variable's value, addressed by the range its
// declaration gives it, which need not start at zero (LRM 16.5.1, 16.9.3,
// A.8.4).
module Top;
  logic [7:0] high;
  logic [7:0] low;
  int words[4];

  logic [3:0] concatenated_range;
  logic concatenated_bit;
  logic [3:0] replicated_range;
  logic [3:0] concatenated_indexed;
  int computed_index;
  logic call_result_bit;
  logic [3:0] call_result_range;
  logic [8:1] from_one;
  int top_index;
  logic sampled_bit;
  logic [1:0] sampled_range;

  function automatic logic [7:0] make_packed();
    return 8'hAB;
  endfunction

  initial begin
    high = 8'h3C;
    low = 8'h9A;

    concatenated_range = {high, low}[11:8];
    concatenated_bit = {high, low}[11];
    replicated_range = {2{8'hA5}}[11:8];
    concatenated_indexed = {high, low}[4+:4];

    words[0] = 10;
    words[1] = 20;
    words[2] = 30;
    words[3] = 40;
    computed_index = words[1+1];

    call_result_bit = make_packed()[3];
    call_result_range = make_packed()[7:4];

    from_one = 8'b1000_0001;
    top_index = 8;
    #1;
    sampled_bit = $sampled(from_one)[top_index];
    sampled_range = $sampled(from_one)[8:7];
  end

  final begin
    if (concatenated_range !== 4'hC)
      $fatal(1, "bits 11:8 of 3c9a were %h, expected c", concatenated_range);
    if (concatenated_bit !== 1'b1)
      $fatal(1, "bit 11 of 3c9a was %b, expected 1", concatenated_bit);
    if (replicated_range !== 4'h5)
      $fatal(1, "bits 11:8 of a5a5 were %h, expected 5", replicated_range);
    if (concatenated_indexed !== 4'h9)
      $fatal(1, "bits 7:4 of 3c9a were %h, expected 9", concatenated_indexed);
    if (computed_index !== 30)
      $fatal(1, "the element at a computed index was %0d, expected 30",
             computed_index);
    if (call_result_bit !== 1'b1)
      $fatal(1, "bit 3 of ab was %b, expected 1", call_result_bit);
    if (call_result_range !== 4'hA)
      $fatal(1, "bits 7:4 of ab were %h, expected a", call_result_range);
    if (sampled_bit !== 1'b1 || sampled_range !== 2'b10)
      $fatal(1, "bit 8 and bits 8:7 of a sampled [8:1] were %b and %b, expected 1 and 10",
             sampled_bit, sampled_range);
    $display("All checks passed");
  end
endmodule
