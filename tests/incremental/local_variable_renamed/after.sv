// @remakes:
//
// A variable one procedure declares, and one its pattern declares (LRM 12.6),
// are each given another name, on the lines they were already written on. A
// name is no part of what the procedure does.

module Renames;
  typedef union tagged { logic [7:0] Some; void None; } maybe_t;
  logic [7:0] held;
  logic [7:0] matched;
  maybe_t given = tagged Some 8'd5;
  initial begin
    automatic logic [7:0] total;
    total = 8'd3;
    held = total;
    case (given) matches
      tagged Some .found : matched = found;
      default : matched = 8'd0;
    endcase
  end
endmodule

module Top;
  Renames renames ();
endmodule
