// @rejected:
//
// A stream target's `with` range unpacks into the elements it names (LRM
// 11.4.14.4), and a nonblocking assignment to elements of a dynamically sized
// array is illegal (LRM 10.4.2), so a conforming tool rejects this program.
module Top;
  int held[] = '{1, 2, 3};

  initial begin
    {>> {held with [1 +: 1]}} <= 32'h9;
    #1;
    $display("the program the standard rejects ran with %0d", held[1]);
  end
endmodule
