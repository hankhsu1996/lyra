module Top;
  int by_name[string];
  int by_anything[*];
  wire net;

  initial $display("%p %b", by_name, net);
  initial $display("%p", by_anything);  // refused: the assignment pattern conversion is not yet supported for an operand holding an associative array with a wildcard index type, whose entries the standard gives no way to enumerate
  initial $display("%v", net);  // refused: the '%v' conversion is not yet supported
endmodule
