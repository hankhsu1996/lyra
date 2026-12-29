// @rejected:
//
// A for-loop goes on until the value of its expression is false (LRM 12.7.1),
// and a call of a void function has no value and is a statement, never an
// expression (LRM 13.4.1), so a conforming tool rejects this program.
module Top;
  int calls;

  function automatic void Count();
    calls = calls + 1;
  endfunction

  initial
    for (int i = 0; Count(); i++)
      $display("the program the standard rejects ran");
endmodule
