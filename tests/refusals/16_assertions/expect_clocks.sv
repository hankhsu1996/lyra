module Top;
  bit clk;

  function bit ticking();
    return clk;
  endfunction

  initial
    expect (@(posedge clk) 1);
  initial
    expect (@(posedge ticking()) 1);  // refused: an 'expect' whose clocking event calls a function or reads through a handle is not yet supported
endmodule
