module Top;
  initial
    randsequence (main)  // refused: 'randsequence' is not yet supported
      main : first second;
      first : { $display("first"); };
      second : { $display("second"); };
    endsequence
endmodule
