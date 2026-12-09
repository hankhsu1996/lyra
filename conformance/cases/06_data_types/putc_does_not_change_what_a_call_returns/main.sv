// @rejected:
//
// `str.putc(j, x)` is semantically equivalent to `str[j] = x` (LRM 6.16.2), and
// the left-hand side of an assignment shall be a variable (LRM 10.4). What a
// function returns is not one, so a conforming tool rejects this program.
module Top;
  string source;

  function automatic string made();
    return source;
  endfunction

  initial begin
    source = "abc";
    made().putc(0, "z");
    $display("the program the standard rejects ran");
  end
endmodule
