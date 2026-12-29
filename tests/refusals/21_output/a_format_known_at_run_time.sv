module Top;
  string binary = "%b";
  string strength = "%v";
  logic a = 1;

  initial begin
    $display($sformatf(binary, a));
    $display($sformatf(strength, a));  // refused: the '%v' conversion is not yet supported
  end
endmodule
