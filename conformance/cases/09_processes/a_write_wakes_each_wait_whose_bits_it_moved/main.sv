// An event control on a part of a variable is an event where that part
// changes (LRM 9.4.2), and an edge is a transition of the part's least
// significant bit. So of several waits on bits of one variable, a write wakes
// each wait some of whose bits it changed, once, and no other: where the parts
// lie inside one another, where they overlap, where one crosses from one
// machine word into the next, where two waits name one part, where a process
// waits on a different part each time, and where a part reaches past either
// end of the variable, whose bits there read as x and never change (LRM
// 11.5.1), so an edge of such a bit never occurs. Every procedure counts the
// events of its control, and each write is a step of its own.
module Top;
  logic [95:0] v = '0;

  int low_byte = 0;
  int low_byte_too = 0;
  int low_nibble = 0;
  int straddle = 0;
  int across_words = 0;
  int inner = 0;
  int bit_eight_rises = 0;
  int whole_rises = 0;
  int bytes_waited = 0;
  int past_top = 0;
  int below_bottom = 0;
  int below_bottom_rises = 0;

  always @(v[99:92]) past_top++;
  always @(v[3:-4]) below_bottom++;
  always @(posedge v[3:-4]) below_bottom_rises++;
  always @(v[7:0]) low_byte++;
  always @(v[7:0]) low_byte_too++;
  always @(v[3:0]) low_nibble++;
  always @(v[11:4]) straddle++;
  always @(v[71:60]) across_words++;
  always @(v[94:1]) inner++;
  always @(posedge v[11:8]) bit_eight_rises++;
  always @(posedge v) whole_rises++;

  // Waits on each byte in turn, a different part every time it stops.
  initial
    for (int k = 0; k < 4; k++) begin
      @(v[k*8+:8]);
      bytes_waited++;
    end

  initial begin
    #1 v[2] = 1'b1;
    #1 v[5] = 1'b1;
    #1 v[9:8] = 2'b01;
    #1 v[63:60] = 4'hF;
    #1 v[64] = 1'b1;
    #1 v = '0;
    #1 v[95] = 1'b1;
    #1 v[0] = 1'b1;
    #1 v = v;
    #1 v[16] = 1'b1;
    #1 v[31:24] = 8'hFF;
  end

  final begin
    if (low_byte !== 4) $fatal(1, "low_byte was %0d, expected 4", low_byte);
    if (low_byte_too !== 4)
      $fatal(1, "low_byte_too was %0d, expected 4", low_byte_too);
    if (low_nibble !== 3)
      $fatal(1, "low_nibble was %0d, expected 3", low_nibble);
    if (straddle !== 3) $fatal(1, "straddle was %0d, expected 3", straddle);
    if (across_words !== 3)
      $fatal(1, "across_words was %0d, expected 3", across_words);
    if (inner !== 8) $fatal(1, "inner was %0d, expected 8", inner);
    if (bit_eight_rises !== 1)
      $fatal(1, "bit_eight_rises was %0d, expected 1", bit_eight_rises);
    if (whole_rises !== 1)
      $fatal(1, "whole_rises was %0d, expected 1", whole_rises);
    if (bytes_waited !== 4)
      $fatal(1, "bytes_waited was %0d, expected 4", bytes_waited);
    if (past_top !== 1) $fatal(1, "past_top was %0d, expected 1", past_top);
    if (below_bottom !== 3)
      $fatal(1, "below_bottom was %0d, expected 3", below_bottom);
    if (below_bottom_rises !== 0)
      $fatal(1, "below_bottom_rises was %0d, expected 0", below_bottom_rises);
    $display("All checks passed");
  end
endmodule
