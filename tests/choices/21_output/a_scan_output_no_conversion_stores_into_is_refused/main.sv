// @rejected:
//
// A scan places each result in the variable its output names (LRM 21.3.4.3),
// and the conversions store into an integral, a floating-point or a string
// variable, or an unpacked array of bytes. The clause says the integer
// conversions "shall not be used with any unpacked aggregate data type", and
// no conversion stores into one at all, so the call has no meaning whatever
// its format names. The front end Lyra pins refuses it.
module Top;
  typedef struct {
    int a;
  } pair;

  pair p;

  initial begin
    void'($sscanf("1", "%d", p));
    $display("the program the standard gives no meaning ran");
  end
endmodule
