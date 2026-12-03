// Pulse limits, pulse styles and the showcancelled style govern pulses at a
// module path's destination (LRM 30.7). A specify block declaring them and no
// module path delays nothing, so 'y' follows 'a' with no delay, and a pulse
// narrower than any limit the block states still reaches it.
module Buffer(input wire a, output wire y);
  assign y = a;
  specify
    specparam PATHPULSE$a$y = (3, 4);
    specparam PATHPULSE$ = 3;
    pulsestyle_ondetect y;
    showcancelled y;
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
    if (y !== 1'b1) $fatal(1, "y was %b at %0t, expected 1", y, $time);
    a = 1'b0;
    #1;
    if (y !== 1'b0) $fatal(1, "y was %b at %0t, expected 0", y, $time);
    finished = 1'b1;
  end

  final begin
    if (finished !== 1'b1) $fatal(1, "the checks did not all run");
    $display("All checks passed");
  end
endmodule
