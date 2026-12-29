// An empty argument produces a single space character in the display (LRM
// 21.2.1), and $sformatf takes the list of arguments a display task takes (LRM
// 21.3.3), but no clause says what a format specifier the empty argument meets
// writes. Lyra writes the one space whatever the specifier and its field width
// are.
module Top;
  string in_the_middle;
  string at_the_end;
  string with_a_width;
  string left_over;
  string format;

  initial begin
    format = "[%0d|%s|%0d]";
    in_the_middle = $sformatf(format, 1, , 2);
    format = "[%h|%p]";
    at_the_end = $sformatf(format, 8'ha5, );
    format = "[%5d]";
    with_a_width = $sformatf(format, );
    format = "[%0d]";
    left_over = $sformatf(format, 3, );

    if (in_the_middle != "[1| |2]")
      $fatal(1, "in_the_middle was %s, expected [1| |2]", in_the_middle);
    if (at_the_end != "[a5| ]")
      $fatal(1, "at_the_end was %s, expected [a5| ]", at_the_end);
    if (with_a_width != "[ ]")
      $fatal(1, "with_a_width was %s, expected [ ]", with_a_width);
    if (left_over != "[3]")
      $fatal(1, "left_over was %s, expected [3]", left_over);
    $display("All checks passed");
  end
endmodule
