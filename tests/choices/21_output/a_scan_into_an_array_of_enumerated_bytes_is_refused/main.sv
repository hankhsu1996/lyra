// @rejected:
//
// A scan stores text into "an unpacked array of byte" as a string literal is
// assigned to one (LRM 21.3.4.3, 5.9), and lets the integer conversions, not
// text, read into an enumerated variable. An array whose elements are of an
// enumerated type is no array of bytes, however wide its base type, so no
// conversion stores into it. The front end Lyra pins refuses the call.
module Top;
  typedef enum bit [7:0] {
    kLow,
    kHigh
  } level;

  level levels[4];

  initial begin
    void'($sscanf("ab", "%s", levels));
    $display("the program the standard gives no meaning ran");
  end
endmodule
