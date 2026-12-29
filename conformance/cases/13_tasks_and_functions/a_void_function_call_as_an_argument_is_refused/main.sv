// @rejected:
//
// Function calls may be used as expressions unless of type void, which are
// statements (LRM 13.4.1). The call is written where `$display` takes an
// expression, so a conforming tool rejects this program.
module Top;
  int calls;

  function automatic void Count();
    calls = calls + 1;
  endfunction

  initial $display("the program the standard rejects ran with %0d", Count());
endmodule
