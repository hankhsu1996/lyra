module Top;
  string strength = "%v";
  string wide = "%2147483648b";
  logic a = 1;

  initial begin
    $display($sformatf(strength, a));
    $display($sformatf(wide, a));  // refused: a field width or a precision above 2147483647 in a format string is not yet supported
  end
endmodule
