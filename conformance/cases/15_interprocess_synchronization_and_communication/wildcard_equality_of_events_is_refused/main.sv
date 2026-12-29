// @rejected:
//
// Only the operators LRM 15.5.5.3 lists are allowed for comparing event
// variables, and wildcard equality is not among them. Table 11-1 gives ==? and
// !=? integral operands, and LRM 11.4.6 adds only class handles, interface
// class handles, chandles and null, so a conforming tool rejects this program.
module Top;
  event done;

  initial begin
    if (done ==? null) $display("the program the standard rejects ran");
    $display("the program the standard rejects ran");
  end
endmodule
