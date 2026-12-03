// A module path delay is the time a change at the path's source takes to
// reach its destination (LRM 30.4.2, 30.5). A change at 'a' reaches 'y' five
// time units later, so one unit after 'a' rises 'y' still holds 0, and six
// units after it 'y' holds 1. The continuous assignment inside the module
// carries no delay, and the larger of that and the path delay is used
// (LRM 30.6).
module Buffer(input wire a, output wire y);
  assign y = a;
  specify
    (a => y) = 5;
  endspecify
endmodule

module Top;
  logic a;
  wire y;
  bit finished;

  Buffer b(.a(a), .y(y));

  initial begin
    a = 1'b0;
    #10;
    a = 1'b1;
    #1;
    if (y !== 1'b0) $fatal(1, "y was %b at %0t, expected 0", y, $time);
    #5;
    if (y !== 1'b1) $fatal(1, "y was %b at %0t, expected 1", y, $time);
    finished = 1'b1;
  end

  final begin
    if (finished !== 1'b1) $fatal(1, "the checks did not all run");
    $display("All checks passed");
  end
endmodule
