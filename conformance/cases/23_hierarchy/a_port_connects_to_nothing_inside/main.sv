// A port may be defined to connect to nothing inside its module (LRM
// 23.2.2.1): an explicit port with no port expression, of any direction, and
// a position a list of ports leaves empty. Nothing crosses it, an instance
// leaves it unconnected by name or by position, and the ports beside it keep
// their own connections.
module Explicit (
    input logic a,
    input .in_spare(),
    output .out_spare(),
    inout .both_spare(),
    output logic y
);
  assign y = ~a;
endmodule

module Position (a, , y);
  input a;
  output y;
  assign y = ~a;
endmodule

module Top;
  logic a = 1'b0;
  wire omitted, empty, by_position;

  Explicit left_out (.a(a), .y(omitted));
  Explicit written_empty (
      .a(a),
      .in_spare(),
      .out_spare(),
      .both_spare(),
      .y(empty)
  );
  Position at_position (a, , by_position);

  logic [2:0] low = 'x;
  logic [2:0] high = 'x;

  initial begin
    #1 low = {omitted, empty, by_position};
    a = 1'b1;
    #1 high = {omitted, empty, by_position};
  end

  final begin
    if (low !== 3'b111) $fatal(1, "the outputs of 0 were %b, expected 111", low);
    if (high !== 3'b000) $fatal(1, "the outputs of 1 were %b, expected 000", high);
    $display("All checks passed");
  end
endmodule
