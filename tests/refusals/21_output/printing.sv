module Top;
  int by_name[string];
  int by_anything[*];
  wire net;

  initial $display("%p %b", by_name, net);
  initial $display("%p %v", by_anything, net);
  initial $display("%2147483648b", net);  // refused: a field width or a precision above 2147483647 in a format string is not yet supported
  initial $display("%.2147483648f", 1.0);  // refused: a field width or a precision above 2147483647 in a format string is not yet supported
endmodule
