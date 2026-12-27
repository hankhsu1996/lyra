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
//
// A bit moves between any two of its four values, and Table 9-2 says which of
// those moves is an edge: a bit going from x to z changes and is no edge. The
// same holds of a net part of which is driven, and of an element of an array
// written whole through a reference.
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

  logic [3:0] narrow = '0;
  logic [95:0] wide = '0;
  wire [3:0] net;
  assign net[2:1] = {narrow[3], narrow[1]};
  int narrow_changes = 0, narrow_rises = 0, narrow_falls = 0;
  int wide_changes = 0, wide_rises = 0, wide_falls = 0;
  int net_changes = 0, net_rises = 0, net_falls = 0, net_other = 0;
  always @(narrow[1]) narrow_changes++;
  always @(posedge narrow[1]) narrow_rises++;
  always @(negedge narrow[1]) narrow_falls++;
  always @(wide[70]) wide_changes++;
  always @(posedge wide[70]) wide_rises++;
  always @(negedge wide[70]) wide_falls++;
  always @(net[1]) net_changes++;
  always @(posedge net[1]) net_rises++;
  always @(negedge net[1]) net_falls++;
  always @(net[2]) net_other++;

  task automatic move_to(logic value);
    #1 narrow[1] = value;
    wide[70] = value;
  endtask

  initial begin
    #1 {net_changes, net_rises, net_falls, net_other} = '0;
    move_to(1'bx);
    move_to(1'bz);
    move_to(1'b1);
    move_to(1'bz);
    move_to(1'bx);
    move_to(1'b0);
    move_to(1'b0);
    #1 narrow[0] = 1'bx;
    wide[71] = 1'bx;
    wide[69] = 1'bz;
    #1 narrow = 4'b0010;
    wide = '1;
  end

  bit [7:0] bytes[4];
  int element_rises = 0, element_too = 0;
  always @(posedge bytes[2][0]) element_rises++;
  always @(posedge bytes[1][0]) element_too++;

  task automatic write_whole(ref bit [7:0] into[4], input bit [7:0] third);
    #1 into = '{8'h01, 8'h02, third, 8'h03};
  endtask

  initial begin
    write_whole(bytes, 8'h01);
    write_whole(bytes, 8'h03);
    write_whole(bytes, 8'h02);
    write_whole(bytes, 8'h05);
  end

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
    if (narrow_changes !== 7 || narrow_rises !== 3 || narrow_falls !== 2)
      $fatal(1, "a bit had %0d changes, %0d rises and %0d falls, expected 7, 3 and 2",
             narrow_changes, narrow_rises, narrow_falls);
    if (wide_changes !== 7 || wide_rises !== 3 || wide_falls !== 2)
      $fatal(1, "a bit of 96 had %0d changes, %0d rises and %0d falls, expected 7, 3 and 2",
             wide_changes, wide_rises, wide_falls);
    if (net_changes !== 7 || net_rises !== 3 || net_falls !== 2 || net_other !== 0)
      $fatal(1, "a net's bit had %0d changes, %0d rises, %0d falls and its neighbour %0d changes, expected 7, 3, 2 and 0",
             net_changes, net_rises, net_falls, net_other);
    if (element_rises !== 2 || element_too !== 0)
      $fatal(1, "bits of two elements rose %0d and %0d times, expected 2 and 0",
             element_rises, element_too);
    $display("All checks passed");
  end
endmodule
