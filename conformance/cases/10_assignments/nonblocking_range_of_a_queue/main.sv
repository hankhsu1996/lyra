// @rejected:
//
// A stream target's `with` range unpacks into the elements it names (LRM
// 11.4.14.4), and a nonblocking assignment to elements of a dynamically sized
// array, a queue among them, is illegal (LRM 10.4.2), so a conforming tool
// rejects this program, whatever an operand unpacked before it supplies the
// range with.
module Top;
  int count;
  int held[$] = '{1, 2, 3};

  initial begin
    {>> {count, held with [0 +: count]}} <= {32'd1, 32'h9};
    #1;
    $display("the program the standard rejects ran with %0d", held[0]);
  end
endmodule
