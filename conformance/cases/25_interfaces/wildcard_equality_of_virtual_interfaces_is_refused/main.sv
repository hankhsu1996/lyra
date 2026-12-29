// @rejected:
//
// Only the operations LRM 25.9 lists are directly allowed on a virtual
// interface variable, and wildcard equality is not among them. Table 11-1 gives
// ==? and !=? integral operands, and LRM 11.4.6 adds only class handles,
// interface class handles, chandles and null, so a conforming tool rejects this
// program.
interface Bus;
endinterface

module Top;
  virtual Bus held;

  initial begin
    if (held ==? null) $display("the program the standard rejects ran");
    $display("the program the standard rejects ran");
  end
endmodule
