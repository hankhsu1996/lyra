module Top;
  bit [3:0] v, seen;
  covergroup cg;
    coverpoint v;
  endgroup

  function automatic int weight();
    return cg::type_option.weight;  // refused: waiting on an expression that calls this function is not yet supported, because watching a covergroup's options for a change is not yet supported
  endfunction

  initial $display(weight());
  always_comb seen = weight();
endmodule
