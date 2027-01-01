// Continuous assignments of one module, each of an element of one array from
// the element of another beside it, where each element read is worked out in
// another instance from the element assigned before it. No value rests on
// itself, so the values settle (LRM 10.3.2), however the assignments are named
// by one variable on each side.
module Increment (input logic [7:0] i, output logic [7:0] o);
  assign o = i + 8'd1;
endmodule

module Work (
    input logic [7:0] from [4],
    output logic [7:0] into [4],
    output logic [7:0] sum
);
  assign into[0] = from[0] ^ 8'h01;
  assign into[1] = from[1] ^ 8'h01;
  assign into[2] = from[2] ^ 8'h01;
  assign into[3] = from[3] ^ 8'h01;
  assign sum = into[0] + into[3];
endmodule

module Top;
  logic [7:0] first = 8'h00;
  logic [7:0] from [4];
  logic [7:0] into [4];
  logic [7:0] sum;
  assign from[0] = first;
  Work work (.*);
  Increment one (into[0], from[1]);
  Increment two (into[1], from[2]);
  Increment three (into[2], from[3]);

  initial begin
    for (int i = 0; i < 40; i++) begin
      logic [7:0] each [4];
      logic [7:0] value;
      first = 8'(i * 37 + 1);
      value = first;
      for (int k = 0; k < 4; k++) begin
        each[k] = value ^ 8'h01;
        value = each[k] + 8'd1;
      end
      #1;
      if (into !== each)
        $fatal(1, "from %h: %p, expected %p", first, into, each);
      if (sum !== 8'(each[0] + each[3]))
        $fatal(1, "from %h: the sum was %h", first, sum);
    end
    $display("All checks passed");
  end
endmodule
